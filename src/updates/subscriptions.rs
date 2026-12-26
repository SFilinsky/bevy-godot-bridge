//! Read changed values once per feature, then send plain values to authored views.
//!
//! A feature supplies its reader and argument conversion. The shared batch owns
//! changed IDs, subscriptions, reusable value buffers and cancellation. No game
//! feature names or presentation rules belong here.

use std::any::{Any, TypeId};
use std::cell::{Cell, RefCell};
use std::collections::{HashMap, HashSet};
use std::mem::take;
use std::rc::{Rc, Weak};

use godot::builtin::{Array, Variant};
use godot::classes::{IRefCounted, Node, RefCounted};
use godot::global::godot_error;
use godot::obj::{Base, Gd, NewGd};
use godot::prelude::{GodotClass, godot_api};
use godot_apis::updates::{Receiver, UpdatePayload, UpdateReceiver};

use crate::entities::metadata::EntityMeta;
use crate::updates::dispatcher::ExportChangeSource;
observe! {
    use std::time::Instant;
    use godot::classes::{Engine, Time};
    use godot::obj::Singleton;
    use crate::performance::layer::record_detail_duration_for_current_scope;
}

/// Changed IDs and the first publication time stay together until a batch takes them.
#[derive(Default)]
pub(crate) struct PendingValues {
    ids: Vec<i64>,
    since: Option<(u64, u64)>,
}

impl PendingValues {
    pub(crate) fn push(&mut self, id: i64) {
        observe! {
            if self.ids.is_empty() {
                self.since = Some((Time::singleton().get_ticks_usec(), Engine::singleton().get_process_frames()));
            }
        }
        self.ids.push(id);
    }
}

/// A reader's prepared value, gathered before any Godot callback runs.
/// Native consumers can use small copies; object readers share read-only published values.
pub trait ExportValue: UpdatePayload {
    /// Plain feature name used in profiling rows.
    const NAME: &'static str;
}

// Events have a single list of listeners. Values have one list per entity.
// A prepared view has no list to clean up until it receives an entity.
#[derive(Default)]
enum Cleanup {
    #[default]
    Detached,
    Stream(Rc<Cell<bool>>),
    Entity(Rc<RefCell<Vec<i64>>>, i64),
}

/// Cancel this view's subscription when its authored owner leaves the tree.
#[derive(GodotClass)]
#[class(base=RefCounted)]
pub struct UpdateSubscription {
    active: Rc<Cell<bool>>,
    cleanup: Cleanup,
    keep_alive: Option<Rc<dyn Any>>,
    base: Base<RefCounted>,
}

#[godot_api]
impl IRefCounted for UpdateSubscription {
    fn init(base: Base<RefCounted>) -> Self {
        Self {
            active: Rc::new(Cell::new(true)),
            cleanup: Cleanup::Detached,
            keep_alive: None,
            base,
        }
    }
}

#[godot_api]
impl UpdateSubscription {
    /// Safe to call repeatedly, including from another callback in this batch.
    #[func]
    pub fn cancel(&self) {
        if !self.active.replace(false) {
            return;
        }
        match &self.cleanup {
            Cleanup::Detached => {}
            Cleanup::Stream(pending) => pending.set(true),
            Cleanup::Entity(queue, id) => queue.borrow_mut().push(*id),
        }
    }
}

impl UpdateSubscription {
    pub(crate) fn retain_source(&mut self, source: Rc<dyn Any>, pending: Rc<Cell<bool>>) {
        self.cleanup = Cleanup::Stream(pending);
        self.keep_alive = Some(source);
    }
}

impl Drop for UpdateSubscription {
    fn drop(&mut self) {
        self.cancel();
    }
}

type AttachPrepared = Box<dyn FnOnce(Gd<EntityMeta>) -> Option<Gd<UpdateSubscription>>>;

/// Owns a validated receiver until a prepared view receives its entity.
#[derive(GodotClass)]
#[class(init, base=RefCounted)]
pub struct PreparedUpdateSubscription {
    attach: Option<AttachPrepared>,
    base: Base<RefCounted>,
}

#[godot_api]
impl PreparedUpdateSubscription {
    #[func]
    fn bind_entity(&mut self, entity: Gd<EntityMeta>) -> Option<Gd<UpdateSubscription>> {
        self.attach.take()?(entity)
    }
}

/// One conversion per value, shared by every script listener in delivery order.
#[derive(Default)]
pub(super) struct CallbackArguments {
    values: Option<Array<Variant>>,
    ready: bool,
}

impl CallbackArguments {
    pub(super) fn deliver<T: ExportValue>(
        &mut self,
        owner: &Gd<Node>,
        bindings: &[Binding<T>],
        value: &T,
    ) -> bool {
        self.ready = false;
        for binding in bindings {
            if !owner.is_instance_valid() || !owner.is_inside_tree() {
                return false;
            }
            binding.send(value, self);
        }
        true
    }

    fn for_value<T: ExportValue>(&mut self, value: &T) -> &Array<Variant> {
        let values = self.values.get_or_insert_with(Array::new);
        if !self.ready {
            value.write_arguments(values);
            self.ready = true;
        }
        values
    }
}

#[derive(Clone)]
pub(crate) struct Binding<T: ExportValue> {
    owner: Gd<Node>,
    entity: Option<Gd<EntityMeta>>,
    consumer: Receiver<T>,
    active: Rc<Cell<bool>>,
}

impl<T: ExportValue> Binding<T> {
    pub(crate) fn cancel(&self) {
        self.active.set(false);
    }
    pub(crate) fn subscribe(
        owner: Gd<Node>,
        entity: Option<Gd<EntityMeta>>,
        receiver: Gd<UpdateReceiver>,
    ) -> Option<(Self, Gd<UpdateSubscription>)> {
        // Validate destination types before retaining any subscription state.
        let consumer = match receiver.bind().resolve::<T>() {
            Ok(consumer) => consumer,
            Err(error) => {
                godot_error!("Cannot subscribe to {}: {}", T::NAME, error);
                return None;
            }
        };
        let subscription = UpdateSubscription::new_gd();
        let active = subscription.bind().active.clone();
        Some((
            Self {
                owner,
                entity,
                consumer,
                active,
            },
            subscription,
        ))
    }

    fn send(&self, value: &T, arguments: &mut CallbackArguments) {
        // Earlier receivers may have removed a scene or cancelled this connection.
        if !self.is_active() {
            return;
        }
        match &self.consumer {
            Receiver::Callback(callback) => {
                callback.callv(arguments.for_value(value));
            }
            Receiver::Native(receive) => receive(value.clone().into_fields()),
        }
    }

    pub(crate) fn is_active(&self) -> bool {
        self.active.get()
            && self.owner.is_instance_valid()
            && self.owner.is_inside_tree()
            && self
                .entity
                .as_ref()
                .is_none_or(|entity| entity.is_instance_valid() && entity.bind().accepts_updates())
            && self.consumer.is_valid()
    }
}

/// One reader and compact pending-value buffer per feature in one Bevy app.
pub struct ExportValueBatch<T: ExportValue> {
    cancelled: Rc<RefCell<Vec<i64>>>,
    changed_list: Rc<RefCell<PendingValues>>,
    binding_map: RefCell<HashMap<i64, Vec<Binding<T>>>>,
    value_list: RefCell<Vec<(i64, T)>>,
    callbacks: RefCell<Vec<Binding<T>>>,
    seen_set: RefCell<HashSet<i64>>,
    read: Box<dyn Fn(i64) -> Option<T>>,
}

impl<T: ExportValue> ExportValueBatch<T> {
    /// The source list is a union: changing several inputs reads an entity once.
    pub fn new(
        source_list: &[Gd<ExportChangeSource>],
        read: impl Fn(i64) -> Option<T> + 'static,
    ) -> Self {
        let changed_list = Rc::new(RefCell::new(PendingValues::default()));
        for source in source_list {
            source.clone().bind_mut().watch_native(&changed_list);
        }
        Self {
            cancelled: Rc::default(),
            changed_list,
            binding_map: RefCell::new(HashMap::new()),
            value_list: RefCell::new(Vec::new()),
            callbacks: RefCell::default(),
            seen_set: RefCell::new(HashSet::new()),
            read: Box::new(read),
        }
    }

    /// Connect either destination through the same lifetime and initial-value rules.
    pub fn subscribe(
        &self,
        owner: Gd<Node>,
        entity: Gd<EntityMeta>,
        receiver: Gd<UpdateReceiver>,
    ) -> Option<Gd<UpdateSubscription>> {
        let entity_id = entity.bind().entity_id;
        self.subscribe_for(owner, entity_id, Some(entity), receiver)
    }

    /// Level services can observe an ID without requiring a visual EntityMeta node.
    pub fn subscribe_for(
        &self,
        owner: Gd<Node>,
        entity_id: i64,
        entity: Option<Gd<EntityMeta>>,
        receiver: Gd<UpdateReceiver>,
    ) -> Option<Gd<UpdateSubscription>> {
        let (binding, mut subscription) = Binding::subscribe(owner, entity, receiver)?;
        self.insert_binding(entity_id, binding, &mut subscription);
        Some(subscription)
    }

    pub(crate) fn prepare_subscription(
        self: &Rc<Self>,
        owner: Gd<Node>,
        receiver: Gd<UpdateReceiver>,
    ) -> Option<Gd<PreparedUpdateSubscription>> {
        let (mut binding, mut subscription) = Binding::subscribe(owner, None, receiver)?;
        let batch = self.clone();
        let mut prepared = PreparedUpdateSubscription::new_gd();
        prepared.bind_mut().attach = Some(Box::new(move |entity| {
            let id = entity.bind().entity_id;
            binding.entity = Some(entity);
            if !binding.is_active() || !batch.reads_entity(id) {
                return None;
            }
            batch.insert_binding(id, binding, &mut subscription);
            Some(subscription)
        }));
        Some(prepared)
    }

    fn insert_binding(
        &self,
        entity_id: i64,
        binding: Binding<T>,
        subscription: &mut Gd<UpdateSubscription>,
    ) {
        subscription.bind_mut().cleanup = Cleanup::Entity(self.cancelled.clone(), entity_id);
        self.binding_map
            .borrow_mut()
            .entry(entity_id)
            .or_default()
            .push(binding);
        self.changed_list.borrow_mut().push(entity_id);
    }

    pub(crate) fn reads_entity(&self, id: i64) -> bool {
        (self.read)(id).is_some()
    }
}

pub(crate) trait ValueDelivery {
    fn pending(&self) -> bool;
    fn pending_since(&self) -> Option<(u64, u64)> {
        None
    }
    fn subscriber_count(&self, _: i64) -> usize {
        0
    }
    fn deliver(&self, delivery_owner: &Gd<Node>);
}

impl<T: ExportValue> ValueDelivery for ExportValueBatch<T> {
    fn pending(&self) -> bool {
        !self.cancelled.borrow().is_empty() || !self.changed_list.borrow().ids.is_empty()
    }

    fn pending_since(&self) -> Option<(u64, u64)> {
        self.changed_list.borrow().since
    }
    fn subscriber_count(&self, entity_id: i64) -> usize {
        self.binding_map
            .borrow()
            .get(&entity_id)
            .map_or(0, |bindings| {
                bindings
                    .iter()
                    .filter(|binding| binding.is_active())
                    .count()
            })
    }

    fn deliver(&self, delivery_owner: &Gd<Node>) {
        observe! { let read_started = Instant::now(); }
        // Gather once before callbacks, which may change registrations or unload scenes.
        let mut changed_list = {
            let mut pending = self.changed_list.borrow_mut();
            pending.since = None;
            take(&mut pending.ids)
        };
        let mut value_list = self.value_list.take();
        {
            let mut seen_set = self.seen_set.borrow_mut();
            let mut binding_map = self.binding_map.borrow_mut();
            // Dropping a callback may cancel another listener. Leave those
            // cancellations in the queue for the next delivery.
            let mut cancelled = self.cancelled.take();
            let single = cancelled.len() + changed_list.len() == 1;
            let mut prune = |id| {
                let Some(list) = binding_map.get_mut(&id) else {
                    return false;
                };
                list.retain(Binding::is_active);
                if list.is_empty() {
                    binding_map.remove(&id);
                    return false;
                }
                true
            };
            for entity_id in changed_list.drain(..) {
                if (single || seen_set.insert(entity_id))
                    && prune(entity_id)
                    && let Some(value) = (self.read)(entity_id)
                {
                    value_list.push((entity_id, value));
                }
            }
            // Cancellation alone must never publish an unchanged value.
            for id in cancelled.drain(..) {
                if single || seen_set.insert(id) {
                    prune(id);
                }
            }
            seen_set.clear();
            if self.cancelled.borrow().is_empty() {
                self.cancelled.replace(cancelled);
            }
        }
        observe! {
            record_detail_duration_for_current_scope(&format!("Godot values: read {}", T::NAME), read_started.elapsed());
            let apply_started = Instant::now();
        }
        // Copy only the callbacks for one entity. Cancellation flags remain live.
        let mut callback_list = self.callbacks.take();
        let mut argument_list = CallbackArguments::default();
        for (entity_id, value) in value_list.drain(..) {
            if !delivery_owner.is_instance_valid() || !delivery_owner.is_inside_tree() {
                break;
            }
            {
                let binding_map = self.binding_map.borrow();
                if let Some(binding_list) = binding_map.get(&entity_id) {
                    // send checks each listener immediately before calling it.
                    callback_list.extend_from_slice(binding_list);
                }
            }
            let live = argument_list.deliver(delivery_owner, &callback_list, &value);
            callback_list.clear();
            if !live {
                break;
            }
        }
        self.callbacks.replace(callback_list);
        // Registration during callbacks may have added initial values for next frame.
        let mut pending = self.changed_list.borrow_mut();
        if pending.ids.is_empty() {
            pending.ids = changed_list;
        }
        drop(pending);
        self.value_list.replace(value_list);
        observe! {
            record_detail_duration_for_current_scope(&format!("Godot values: apply {}", T::NAME), apply_started.elapsed());
        }
    }
}

#[derive(Default)]
pub(crate) struct ValueBatchRegistry {
    typed_map: HashMap<TypeId, Rc<dyn Any>>,
    delivery_list: Vec<Weak<dyn ValueDelivery>>,
}

impl ValueBatchRegistry {
    pub(crate) fn get<T: ExportValue>(&self) -> Option<Rc<ExportValueBatch<T>>> {
        self.typed_map.get(&TypeId::of::<T>()).map(|batch| {
            batch
                .clone()
                .downcast::<ExportValueBatch<T>>()
                .unwrap_or_else(|_| unreachable!("type key matches batch"))
        })
    }

    pub(crate) fn get_or_insert<T: ExportValue>(
        &mut self,
        create: impl FnOnce() -> ExportValueBatch<T>,
    ) -> Rc<ExportValueBatch<T>> {
        if let Some(batch) = self.get::<T>() {
            return batch;
        }
        let batch = Rc::new(create());
        self.typed_map.insert(TypeId::of::<T>(), batch.clone());
        let delivery: Rc<dyn ValueDelivery> = batch.clone();
        self.delivery_list.push(Rc::downgrade(&delivery));
        batch
    }

    fn live(&self) -> impl Iterator<Item = Rc<dyn ValueDelivery>> + '_ {
        self.delivery_list.iter().filter_map(Weak::upgrade)
    }

    pub(crate) fn pending(&self) -> bool {
        self.live().any(|batch| batch.pending())
    }
    pub(crate) fn pending_since(&self) -> Option<(u64, u64)> {
        self.live().filter_map(|batch| batch.pending_since()).min()
    }
    pub(crate) fn subscriber_count(&self, entity_id: i64) -> usize {
        self.live()
            .map(|batch| batch.subscriber_count(entity_id))
            .sum()
    }
    pub(crate) fn register(&mut self, delivery: Rc<dyn ValueDelivery>) {
        self.delivery_list.retain(|entry| entry.strong_count() > 0);
        self.delivery_list.push(Rc::downgrade(&delivery));
    }
    pub(crate) fn deliveries(&mut self) -> Vec<Rc<dyn ValueDelivery>> {
        self.delivery_list.retain(|entry| entry.strong_count() > 0);
        self.live().collect()
    }
}
