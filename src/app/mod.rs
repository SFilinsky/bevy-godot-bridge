pub use crate::app::subsystem::BevyAppSubsystem;
use crate::app::subsystem::{BevyAppHostPlugin, BevyAppIdAllocatorRef};
use crate::scene::registration::{register_level_service_on_entry, scene_services};
use crate::updates::dispatcher::UpdateDispatcher;
use self::pipeline::host::{Frame, Host};
use self::pipeline::{FrameOverlap, Mode, Pipeline};
use bevy::app::App;
use bevy::prelude::State;
use godot::{
    builtin::NodePath,
    classes::{Engine, INode, Node},
    obj::{Base, WithBaseField},
    prelude::{GodotClass, Inherits, godot_api},
};

use crate::app::jobs::ActionQueue;
use crate::import::plugins::IdentitySubsystemPlugin;
use crate::import::subsystems::IdentityRegistry;
use crate::performance::frame_measurements::FrameMeasurements;
use crate::performance::update_snapshot::BevyUpdateSnapshot;
use crate::performance::{WorkCounts, init_performance_tracing};
observe! {
    use crate::performance::allowed;
    use crate::performance::update_history::UpdateHistory;
    use bevy::app::FixedFirst;
    use bevy::prelude::{ResMut, Resource};
    use std::time::Instant;
    use crate::performance::{
        requested,
        startup::{Kind, app_span, attach_app, level_span},
    };
}
use crate::performance::layer::{allocate_app_scope_id, clear_metrics_for_scope, enter_app_scope};
use crate::prelude::*;
use crate::scene::tree::plugins::SceneTreeSubsystemPlugin;
use bevy::DefaultPlugins;
use bevy::prelude::{Fixed, Time, Virtual, World};
use bevy::time::TimeUpdateStrategy;
use bevy_godot4::scene::PackedScenePlugin;
use godot::global::godot_error;
use godot::obj::Singleton;
use godot::prelude::Gd;
use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};
use std::sync::Arc;
use std::sync::atomic::{AtomicI64, Ordering};

observe! {
    #[derive(Default, Resource)]
    struct FixedStepCount(u32);

    fn count_fixed_step(mut count: ResMut<FixedStepCount>) {
        count.0 += 1;
    }
}

const VIRTUAL_TIME_MAX_DELTA_MS: f64 = 50.0;
const BEVY_FIXED_TIMESTEP_HZ: f64 = 8.0;

#[derive(Default, bevy::prelude::Resource)]
struct GodotClock {
    last_usec: Option<u64>,
}

#[derive(Debug)]
/// Explains why the bridge could not find a [`BevyApp`] from a Godot node.
pub enum BevyAppLookupError {
    MissingInParentChain,
    MissingSceneRoot,
    MissingUnderSceneRoot,
    MultipleUnderSceneRoot,
}

impl std::fmt::Display for BevyAppLookupError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            BevyAppLookupError::MissingInParentChain => {
                write!(f, "No BevyApp found in host parent chain")
            }
            BevyAppLookupError::MissingSceneRoot => {
                write!(f, "No SceneRoot found in host parent chain")
            }
            BevyAppLookupError::MissingUnderSceneRoot => {
                write!(f, "No BevyApp found below the resolved SceneRoot")
            }
            BevyAppLookupError::MultipleUnderSceneRoot => {
                write!(f, "Multiple BevyApp nodes found under resolved SceneRoot")
            }
        }
    }
}

/// Godot node that runs one Bevy [`App`].
///
/// Put this node below `SceneRoot` in the Godot scene. A generated app-profile
/// node may wrap it and selects its fixed Bevy setup before this node starts.
/// Other bridge nodes find the closest `BevyApp` through [`Self::resolve`].
/// Each `BevyApp` keeps its own data, entity IDs, and waiting work.
///
/// `BevyApp` decides when Bevy updates. [`InitializationCoordinator`] can wait
/// until Godot has sent startup data, but it does not update Bevy itself.
#[derive(GodotClass)]
#[class(base=Node)]
pub struct BevyApp {
    #[export]
    update_dispatcher: Option<Gd<UpdateDispatcher>>,
    app: Option<Host>,
    mode: Option<Mode>,
    app_builder: Option<fn(&mut App)>,
    app_profile_name: Option<&'static str>,

    #[export]
    node_host: NodePath,

    pub action_queue: ActionQueue,

    next_entity_id: Arc<AtomicI64>,
    performance_scope_id: u64,
    #[cfg(any(
        all(debug_assertions, feature = "dev-observability"),
        feature = "profiled-release"
    ))]
    update_history: UpdateHistory,
    // Scene-authored import nodes must enqueue their startup data before Bevy's
    // first update. This gate is released by InitializationCoordinator after it
    // calls all registered Godot initializers.
    // This is intentionally owned by BevyApp because BevyApp owns app.update().
    // The coordinator may mark readiness, but it must not drive the Bevy loop.
    scene_initialized: bool,
    // The coordinator releases the gate from Godot process. Waiting one more
    // BevyApp process lets deferred Godot listeners subscribe before startup
    // state transitions are emitted.
    startup_process_delay_remaining: u8,

    base: Base<Node>,
}

impl BevyApp {
    pub(crate) fn work_counts(&self) -> Option<WorkCounts> {
        self.get_app()?
            .world()
            .get_resource::<WorkCounts>()
            .cloned()
    }

    pub(crate) fn measurements_for_frame(&self, _frame: u64) -> FrameMeasurements {
        observe! {
            let update = self.update_history.latest()
                .filter(|sample| sample.frame == _frame)
                .map(|sample| sample.timing);
            let delivery = self.update_dispatcher.as_ref()
                .and_then(|dispatcher| dispatcher.bind().delivery_in_frame(_frame));
            return FrameMeasurements { update, delivery };
        }
        #[cfg(not(any(
            all(debug_assertions, feature = "dev-observability"),
            feature = "profiled-release"
        )))]
        FrameMeasurements::default()
    }

    /// Raw update observations for independent readers; absent from production collection.
    pub(crate) fn update_timings(&self, after_sequence: i64) -> Gd<BevyUpdateSnapshot> {
        observe! { return BevyUpdateSnapshot::read(&self.update_history, after_sequence); }
        #[cfg(not(any(
            all(debug_assertions, feature = "dev-observability"),
            feature = "profiled-release"
        )))]
        {
            let _ = after_sequence;
            BevyUpdateSnapshot::unavailable()
        }
    }

    /// Sets the function that creates this node's fixed Bevy setup.
    ///
    /// A generated app-profile node calls this before `BevyApp` enters the
    /// scene tree. Godot scripts should keep using [`Self::resolve`] and do
    /// not need to know which profile selected the setup.
    #[doc(hidden)]
    pub fn set_app_builder(&mut self, app_builder: fn(&mut App), profile_name: &'static str) {
        if self.app.is_some() {
            godot_error!("BevyApp: cannot change the app profile after Bevy has started");
            return;
        }
        if self.app_profile_name == Some(profile_name) {
            return;
        }
        if self.app_builder.is_some() {
            godot_error!("BevyApp: more than one app profile points to this BevyApp");
            return;
        }

        self.app_builder = Some(app_builder);
        self.app_profile_name = Some(profile_name);
    }

    /// Returns Bevy after this Godot node has entered the scene tree.
    #[track_caller]
    pub fn get_app(&self) -> Option<&App> {
        Some(&self.app.as_ref()?.get().app)
    }

    /// Returns mutable access to Bevy after it has been created.
    #[track_caller]
    pub fn get_app_mut(&mut self) -> Option<&mut App> {
        Some(&mut self.app.as_mut()?.get_mut().app)
    }

    /// Returns whether this node currently has a Bevy world to run.
    ///
    /// A Godot node can remain valid after it leaves the scene tree. Bridge
    /// nodes use this check before they access the world from that old node.
    #[doc(hidden)]
    pub fn is_initialized(&self) -> bool {
        self.app.is_some()
    }

    /// Lets Bevy start after Godot has sent its startup data.
    pub fn mark_scene_initialized(&mut self) {
        self.scene_initialized = true;
    }

    /// Lets Bevy start after one more Godot process call.
    ///
    /// This gives Godot listeners time to connect before Bevy sends its first
    /// state changes.
    pub fn mark_scene_initialized_after_process_delay(&mut self) {
        self.mark_scene_initialized();
        self.startup_process_delay_remaining = 1;
    }
}

#[godot_api]
impl BevyApp {
    /// Finds the app for a Godot node, or returns `null` when the scene has no
    /// clear app owner.
    #[func]
    pub fn resolve_or_null(host: Gd<Node>) -> Option<Gd<BevyApp>> {
        Self::resolve(&host).ok()
    }

    /// Let a fixture with processing disabled take the same input batch as
    /// a normal frame, without having to initialize an entire match.
    #[cfg(feature = "bridge-test-api")]
    #[func]
    fn apply_inputs_for_test(&mut self) {
        assert!(!self.app.as_ref().is_some_and(Host::active) && !self.base().is_processing());
        self.apply_pending_actions();
    }

    fn stop_pipeline(&mut self) {
        self.mode = None;
        if let Some(host) = &mut self.app {
            let _scope = enter_app_scope(self.performance_scope_id);
            let Frame { app, pipeline } = host.get_mut();
            if let Some(mut pending) = pipeline.take() {
                pending.finish(app.world_mut(), Engine::singleton().get_process_frames());
                pending.report();
            }
        }
    }

    fn advance_pipeline(&mut self) {
        let frame = Engine::singleton().get_process_frames();
        let _scope = enter_app_scope(self.performance_scope_id);
        let Frame { app, pipeline } = self.app.as_mut().unwrap().get_mut();
        let pipeline = pipeline.as_mut().unwrap();
        if let Some(_work) = pipeline.finish(app.world_mut(), frame) {
            observe! {
                if self.update_history.enabled() {
                    let end = Instant::now();
                    let steps = app.world().resource::<FixedStepCount>().0;
                    self.update_history.finish(end - _work, end, frame, steps);
                }
            }
            app.world_mut().remove_resource::<GodotVisualFrame>();
        }
        // Accept this frame's commands only after the previous update finished.
        self.action_queue.apply(app);
        Self::update_clock(app);
        app.insert_resource(GodotVisualFrame);
        observe! {
            if self.update_history.enabled() {
                app.world_mut().resource_mut::<FixedStepCount>().0 = 0;
            }
        }
        pipeline.begin(app.world_mut(), frame);
        // Delivery can use the completed publication while the next tick runs.
        self.app.as_mut().unwrap().submit();
    }

    fn apply_pending_actions(&mut self) {
        if let Some(app) = self.app.as_mut() {
            self.action_queue.apply(&mut app.get_mut().app);
        }
    }

    fn configure_manual_time(app: &mut App) {
        app.init_resource::<GodotClock>();
        // We will feed Real time ourselves before every `app.update()`.
        app.insert_resource(TimeUpdateStrategy::ManualDuration(
            std::time::Duration::ZERO,
        ));
        app.insert_resource(Time::<Fixed>::from_hz(BEVY_FIXED_TIMESTEP_HZ));

        let mut virtual_time = app.world_mut().resource_mut::<Time<Virtual>>();

        // Cap virtual time jumps to avoid huge dt after long stalls.
        // ~20 FPS cap for big spikes
        virtual_time.set_max_delta(std::time::Duration::from_millis(
            VIRTUAL_TIME_MAX_DELTA_MS as u64,
        ));
    }

    fn update_clock(app: &mut App) {
        let world = app.world_mut();
        let now_us = godot::classes::Time::singleton().get_ticks_usec();
        let time_scale = scaled_godot_time_scale();
        let mut virtual_time = world.resource_mut::<Time<Virtual>>();
        virtual_time.set_max_delta(std::time::Duration::from_secs_f64(
            VIRTUAL_TIME_MAX_DELTA_MS / 1_000.0 * time_scale.max(1.0),
        ));

        let mut clock = world.resource_mut::<GodotClock>();
        let dt = if let Some(prev) = clock.last_usec {
            let du = (now_us - prev).max(0);
            std::time::Duration::from_micros(du).mul_f64(time_scale)
        } else {
            std::time::Duration::ZERO
        };
        clock.last_usec = Some(now_us);

        *world.resource_mut::<TimeUpdateStrategy>() = TimeUpdateStrategy::ManualDuration(dt);
    }

    fn resolve_via_scene_root(host: &Gd<Node>) -> Result<Gd<BevyApp>, BevyAppLookupError> {
        let Some(scene_root) = SceneRoot::resolve_as_parent(host) else {
            return Err(BevyAppLookupError::MissingSceneRoot);
        };

        // Profiles may wrap the app. Its nearest scene root determines which level owns it.
        observe! {
            let _lookup = level_span(scene_root.instance_id().to_i64(), Kind::Detail, || {
                "find Bevy app".into()
            });
        }
        let mut apps = scene_services::<Self>(&scene_root, host);

        if apps.is_empty() {
            return Err(BevyAppLookupError::MissingUnderSceneRoot);
        }

        if apps.len() > 1 {
            return Err(BevyAppLookupError::MultipleUnderSceneRoot);
        }

        Ok(apps.remove(0))
    }

    fn resolve_as_parent(start: &Gd<Node>) -> Result<Gd<BevyApp>, BevyAppLookupError> {
        let mut cur: Option<Gd<Node>> = Some(start.clone());

        while let Some(node) = cur {
            if let Ok(app) = node.clone().try_cast::<BevyApp>() {
                return Ok(app);
            }
            if node.clone().try_cast::<SceneRoot>().is_ok() {
                break;
            }
            cur = node.get_parent();
        }

        Err(BevyAppLookupError::MissingInParentChain)
    }

    /// Finds the `BevyApp` that belongs to a Godot node.
    ///
    /// It first checks parent nodes. If that fails, it checks the nearest
    /// `SceneRoot`. It returns an error if the scene has no clear answer.
    pub fn resolve<T>(host: &Gd<T>) -> Result<Gd<Self>, BevyAppLookupError>
    where
        T: GodotClass + Inherits<Node>,
    {
        let host_node: Gd<Node> = host.clone().upcast();

        let result = match Self::resolve_as_parent(&host_node) {
            Ok(app) => Ok(app),
            Err(_) => Self::resolve_via_scene_root(&host_node),
        };

        if let Err(err) = &result {
            let host_path = if host_node.is_inside_tree() {
                host_node.get_path().to_string()
            } else {
                "<detached host>".to_string()
            };

            godot_error!(
                "BevyApp::resolve() failed for host '{}': {}",
                host_path,
                err
            );
        }

        result
    }

    /// Read on the scene thread. A view that needs the next tick joins
    /// the next input batch, after that tick's results have been published.
    /// Mutable access is for registering queries. Send changes as commands.
    pub fn read_when_ready(&mut self, read: impl FnOnce(&mut World) + 'static) {
        let Some(host) = &mut self.app else { return };
        if host.needs_publication() {
            self.action_queue.input(read);
        } else {
            read(host.get_mut().app.world_mut());
        }
    }

    /// Capture values now and apply them in submission order before the next update.
    /// Conversion stays on the Godot thread, so snapshots may own Godot values.
    pub fn enqueue_input(&mut self, input: impl FnOnce(&mut World) + 'static) {
        self.action_queue.input(input);
    }

    /// Runs a closure with mutable access to this Bevy world's data.
    ///
    /// Use this only for bridge setup. Normal game code should run in Bevy
    /// systems instead of changing the world from a Godot callback.
    #[track_caller]
    pub fn with_world_mut<F>(&mut self, f: F)
    where
        F: FnOnce(&mut World),
    {
        let performance_scope_id = self.performance_scope_id;
        let app = self
            .get_app_mut()
            .expect("BevyApp is not initialized: get_app_mut() returned None in with_world_mut");
        // Keep work started by a Godot callback attached to this level's app.
        let _scope_guard = enter_app_scope(performance_scope_id);
        let world = app.world_mut();
        f(world);
    }

    /// Makes an ID that is unique inside this `BevyApp`.
    pub fn alloc_entity_id(&mut self) -> i64 {
        self.next_entity_id.fetch_add(1, Ordering::Relaxed)
    }

    /// Returns the performance ID used for this `BevyApp`.
    pub fn performance_scope_id(&self) -> u64 {
        self.performance_scope_id
    }

    /// Returns the Godot node that receives nodes created by Bevy.
    pub fn resolve_node_host(&self) -> Gd<Node> {
        if self.node_host.is_empty() {
            return self.base().clone().upcast();
        }

        let Some(node) = self.base().get_node_or_null(&self.node_host) else {
            return self.base().clone().upcast();
        };

        match node.try_cast::<Node>() {
            Ok(node) => node,
            Err(_) => self.base().clone().upcast(),
        }
    }
}

fn scaled_godot_time_scale() -> f64 {
    let engine = Engine::singleton();
    let time_scale = engine.get_time_scale();
    if time_scale.is_finite() && time_scale >= 0.0 {
        time_scale
    } else {
        0.0
    }
}

#[godot_api]
impl INode for BevyApp {
    fn init(base: Base<Self::Base>) -> Self {
        register_level_service_on_entry(&base);
        Self {
            app: None,
            mode: None,
            update_dispatcher: None,
            app_builder: None,
            app_profile_name: None,
            node_host: NodePath::default(),
            action_queue: ActionQueue::default(),
            next_entity_id: Arc::new(AtomicI64::new(1)),
            performance_scope_id: allocate_app_scope_id(),
            #[cfg(any(
                all(debug_assertions, feature = "dev-observability"),
                feature = "profiled-release"
            ))]
            update_history: UpdateHistory::new(false),
            scene_initialized: false,
            startup_process_delay_remaining: 0,
            base,
        }
    }
    fn enter_tree(&mut self) {
        if godot::classes::Engine::singleton().is_editor_hint() {
            return;
        }

        // A separate Godot callback runs after this app; it is not part of app.update().
        let Some(mut delivery) = self.update_dispatcher.clone() else {
            godot_error!("BevyApp: author an UpdateDispatcher child and assign update_dispatcher");
            return;
        };
        let host = self.base().clone();
        let deliveries = host
            .get_children()
            .iter_shared()
            .filter(|child| child.clone().try_cast::<UpdateDispatcher>().is_ok())
            .count();
        if delivery.get_parent().as_ref() != Some(&host) || deliveries != 1 {
            godot_error!("BevyApp: update_dispatcher must reference its only delivery child");
            return;
        }
        delivery.bind_mut().configure(
            self.performance_scope_id,
            self.base().get_process_priority().saturating_add(1),
        );
        init_performance_tracing();
        observe! { self.update_history = UpdateHistory::new(allowed()); }
        observe! {
            if requested() {
                if let Some(root) = SceneRoot::resolve_as_parent(&self.base().clone().upcast::<Node>()) {
                    attach_app(self.performance_scope_id, root.instance_id().to_i64());
                }
            }
            let _setup = app_span(self.performance_scope_id, "construct Bevy app");
        }

        let mut app = App::new();

        app.add_plugins(DefaultPlugins)
            .add_plugins(PackedScenePlugin)
            .add_plugins(SceneTreeSubsystemPlugin)
            .add_plugins(IdentitySubsystemPlugin)
            .add_plugins(BevyAppHostPlugin::with_host(
                self.base().clone().upcast(),
                self.resolve_node_host(),
            ))
            .insert_non_send(BevyAppIdAllocatorRef::new(self.next_entity_id.clone()));
        app.world_mut().resource_mut::<IdentityRegistry>().allocator =
            BevyAppIdAllocatorRef::new(self.next_entity_id.clone());

        let Some(app_builder) = self.app_builder else {
            godot_error!(
                "BevyApp: add one generated app-profile node and connect its BevyApp property"
            );
            return;
        };
        // Features can register names when their plugins are built.
        observe! {
            if self.update_history.enabled() {
                app.init_resource::<WorkCounts>();
            }
        }
        app_builder(&mut app);

        // .add_plugins(GodotSignalsPlugin)
        // .add_plugins(GodotInputEventPlugin);

        Self::configure_manual_time(&mut app);
        observe! {
            if self.update_history.enabled() {
                app.init_resource::<FixedStepCount>().add_systems(FixedFirst, count_fixed_step);
            }
        }

        #[cfg(feature = "assets")]
        app.add_plugins(crate::scene::assets::GodotAssetsPlugin);

        if app.world().contains_resource::<FrameOverlap>() {
            self.mode = Mode::requested();
        }
        self.app = Some(Host::new(app));

        self.apply_pending_actions();

        // Scenes without an InitializationCoordinator keep the old standalone
        // behavior: Bevy starts ticking as soon as BevyApp is ready.
        if !InitializationCoordinator::exists_for(&self.base().clone().upcast::<Node>()) {
            self.mark_scene_initialized();
        }
    }

    fn exit_tree(&mut self) {
        self.stop_pipeline();
        self.action_queue = ActionQueue::default();
        // A node can leave and later re-enter the tree. Drop this run's world
        // so the saved fixed profile can create a new app on the next entry.
        self.app = None;
        if let Some(delivery) = self.update_dispatcher.as_mut() {
            delivery.bind_mut().clear();
        }
        clear_metrics_for_scope(self.performance_scope_id);
        self.scene_initialized = false;
        self.startup_process_delay_remaining = 0;
    }

    fn process(&mut self, _delta_seconds: f64) {
        if godot::classes::Engine::singleton().is_editor_hint() {
            return;
        }

        // Parent nodes process before children in Godot. Without this guard,
        // BevyApp can tick before InitializationCoordinator has called scene
        // initializers, so gameplay systems can observe an empty startup world.
        if !self.scene_initialized {
            return;
        }
        if self.startup_process_delay_remaining > 0 {
            self.startup_process_delay_remaining -= 1;
            return;
        }

        if self.app.as_ref().is_some_and(Host::active) {
            if let Err(error) = catch_unwind(AssertUnwindSafe(|| self.advance_pipeline())) {
                self.app = None;
                resume_unwind(error);
            }
            return;
        }

        self.apply_pending_actions();

        if let Some(host) = self.app.as_mut() {
            let Frame { app, pipeline } = host.get_mut();
            Self::update_clock(app);

            app.insert_resource(GodotVisualFrame);
            let _scope_guard = enter_app_scope(self.performance_scope_id);
            observe! { let _update = app_span(self.performance_scope_id, "Bevy update"); }
            // Measure the outer update once; nested systems must not inflate its total.
            observe! {
                // Count every fixed step, including several steps in one outer update.
                if self.update_history.enabled() {
                    app.world_mut().resource_mut::<FixedStepCount>().0 = 0;
                }
                let update_started = self.update_history.begin();
            }
            if let Err(e) = catch_unwind(AssertUnwindSafe(|| app.update())) {
                self.app = None;

                eprintln!("bevy app update panicked");
                resume_unwind(e);
            }
            observe! {
                if let Some(started) = update_started {
                    let ended = Instant::now();
                    let fixed_steps = app.world().resource::<FixedStepCount>().0;
                    let frame = Engine::singleton().get_process_frames();
                    self.update_history.finish(started, ended, frame, fixed_steps);
                }
            }
            app.world_mut().remove_resource::<GodotVisualFrame>();
            // Initialize the level and its fixed schedules before lending the
            // world. Scene setup can span several updates and gameplay ticks.
            if let Some(mode) = self.mode
                && app.world().get_resource::<State<BevyLifecycleState>>()
                    .is_none_or(|phase| *phase.get() == BevyLifecycleState::Playing)
            {
                match Pipeline::ready(app) {
                    Ok(true) => *pipeline = Some(Pipeline::new(app.world(), self.performance_scope_id, mode)),
                    Ok(false) => return,
                    Err(reason) => {
                        self.mode = None;
                        godot_error!("Frame overlap disabled: {reason}");
                    }
                }
            }
        }
    }

    fn physics_process(&mut self, _delta_seconds: f64) {
        // if godot::classes::Engine::singleton().is_editor_hint() {
        //     return;
        // }
        //
        // self.apply_pending_actions();
        //
        // if let Some(app) = self.app.as_mut() {
        //
        //     Self::update_clock(app);
        //
        //     app.insert_resource(GodotPhysicsFrame);
        //     if let Err(e) = catch_unwind(AssertUnwindSafe(|| app.update())) {
        //         self.app = None;
        //
        //         eprintln!("bevy app update panicked");
        //         resume_unwind(e);
        //     }
        //     app.world_mut().remove_resource::<GodotPhysicsFrame>();
        // }
    }
}

pub(crate) mod initialization;
pub(crate) mod jobs;
pub(crate) mod lifecycle;
pub(crate) mod pipeline;
pub(crate) mod scheduling;
pub(crate) mod subsystem;
