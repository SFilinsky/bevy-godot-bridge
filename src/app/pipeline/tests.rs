use super::{Mode, Pipeline};
use super::host::{Frame, Host};
use bevy::ecs::schedule::ApplyDeferred;
use bevy::app::{App, FixedFirst, FixedLast, FixedPostUpdate, FixedPreUpdate, FixedUpdate, First, Last, Update};
use bevy::prelude::{NonSend, Res, ResMut, Resource, Time};
use bevy::time::{Fixed, TimePlugin, TimeUpdateStrategy};
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::rc::Rc;
use std::thread::{self, ThreadId};
use std::time::Duration;

#[derive(Default, Resource)]
struct Sequence {
    order: Vec<(&'static str, Duration)>,
    threads: Vec<ThreadId>,
}

fn fixture() -> App {
    let mut app = App::new();
    app.add_plugins(TimePlugin)
        .insert_resource(Time::<Fixed>::from_hz(8.0))
        .insert_resource(TimeUpdateStrategy::ManualDuration(Duration::ZERO))
        .insert_non_send(Rc::new(thread::current().id()))
        .init_resource::<Sequence>();
    macro_rules! record {
        ($stage:ident) => {
            app.add_systems($stage, |time: Res<Time>, mut log: ResMut<Sequence>, owner: NonSend<Rc<ThreadId>>| {
                assert_eq!(**owner, thread::current().id());
                log.order.push((stringify!($stage), time.elapsed()));
            });
        };
    }
    record!(First);
    record!(FixedFirst);
    record!(FixedPreUpdate);
    record!(FixedPostUpdate);
    record!(FixedLast);
    record!(Update);
    record!(Last);
    app.add_systems(FixedUpdate, |time: Res<Time>, mut log: ResMut<Sequence>| {
        log.order.push(("tick", time.elapsed()));
        log.threads.push(thread::current().id());
    });
    app.update();
    app
}

fn replay(mode: Option<Mode>) -> Sequence {
    let mut app = fixture();
    let mut pipeline = mode.map(|m| Pipeline::new(app.world(), 9, m));
    // Include empty, regular, catch-up and skipped-draw updates.
    for (i, ms) in [5, 120, 0, 250, 125, 12, 113].into_iter().enumerate() {
        let frame = i as u64;
        let delta = Duration::from_millis(ms);
        app.insert_resource(TimeUpdateStrategy::ManualDuration(delta));
        if let Some(p) = pipeline.as_mut() {
            p.begin(app.world_mut(), frame);
            if i != 4 {
                p.submit(app.world_mut());
                p.submit(app.world_mut());
                p.collect(app.world_mut());
            }
            assert!(p.finish(app.world_mut(), frame + 1).is_some());
            assert!(p.finish(app.world_mut(), frame + 1).is_none());
        } else {
            app.update();
        }
    }
    app.world_mut().remove_resource::<Sequence>().unwrap()
}

#[test]
fn same_clock_and_order_with_or_without_draws() {
    let reference = replay(None);
    let inline = replay(Some(Mode::Inline));
    let parallel = replay(Some(Mode::Parallel));
    assert_eq!(reference.order, inline.order);
    assert_eq!(reference.order, parallel.order);
    let host = thread::current().id();
    assert_eq!(parallel.threads.len(), 5);
    assert_ne!(parallel.threads[0], host);
    assert_eq!(parallel.threads[1..4], [host; 3]);
    assert_eq!(parallel.threads[4], parallel.threads[0]);
}

#[test]
fn a_late_result_is_measured_and_consumed_exactly_once() {
    let mut app = fixture();
    app.add_systems(FixedUpdate, || thread::sleep(Duration::from_millis(20)));
    app.insert_resource(TimeUpdateStrategy::ManualDuration(Duration::from_millis(125)));
    let mut p = Pipeline::new(app.world(), 0, Mode::Parallel);
    p.begin(app.world_mut(), 1);
    p.submit(app.world_mut());
    p.finish(app.world_mut(), 2);
    assert_eq!((p.submitted, p.completed, p.waits), (1, 1, 1));
    assert!(p.max_wait > Duration::ZERO);
    assert_eq!(app.world().resource::<Sequence>().threads.len(), 1);
}

#[test]
fn failure_returns_the_world_to_the_host_without_retry() {
    let mut app = fixture();
    app.add_systems(FixedUpdate, || { panic!("deliberate test failure"); });
    let id = app.world().id();
    app.insert_resource(TimeUpdateStrategy::ManualDuration(Duration::from_millis(125)));
    let mut p = Pipeline::new(app.world(), 0, Mode::Parallel);
    p.begin(app.world_mut(), 1);
    p.submit(app.world_mut());
    assert!(catch_unwind(AssertUnwindSafe(|| p.finish(app.world_mut(), 2))).is_err());
    assert_eq!(app.world().id(), id);
    assert!(!p.busy());
}

#[test]
fn first_host_query_collects_once_and_repeated_submissions_do_not_restart() {
    let mut host = Host::new(fixture());
    let Frame { app, pipeline } = host.get_mut();
    let id = app.world().id();
    app.insert_resource(TimeUpdateStrategy::ManualDuration(Duration::from_millis(125)));
    let active = pipeline.insert(Pipeline::new(app.world(), 9, Mode::Parallel));
    active.begin(app.world_mut(), 10);
    host.submit();
    host.submit();
    assert!(host.needs_publication());
    assert_eq!(host.get().app.world().id(), id);
    assert!(host.needs_publication());
    host.submit();
    assert_eq!(host.get().app.world().resource::<Sequence>().threads.len(), 1);
    let Frame { app, pipeline } = host.get_mut();
    let active = pipeline.as_mut().unwrap();
    active.finish(app.world_mut(), 11);
    assert_eq!((active.submitted, active.completed), (1, 1));
    assert!(!host.needs_publication());
}

#[test]
fn catch_up_requires_publication_even_without_a_worker() {
    let mut host = Host::new(fixture());
    for (frame, elapsed, pending) in [(1, 0, false), (2, 250, true)] {
        let Frame { app, pipeline } = host.get_mut();
        app.insert_resource(TimeUpdateStrategy::ManualDuration(Duration::from_millis(elapsed)));
        let active = pipeline.get_or_insert_with(|| Pipeline::new(app.world(), 9, Mode::Inline));
        active.begin(app.world_mut(), frame);
        assert_eq!(host.needs_publication(), pending);
        let Frame { app, pipeline } = host.get_mut();
        pipeline.as_mut().unwrap().finish(app.world_mut(), frame + 1);
        assert!(!host.needs_publication());
    }
}

#[test]
fn host_only_fixed_system_prevents_activation() {
    let mut app = fixture();
    app.add_systems(FixedUpdate, |_: NonSend<Rc<ThreadId>>| {});
    app.insert_resource(TimeUpdateStrategy::ManualDuration(Duration::from_millis(125)));
    app.update();
    assert!(Pipeline::ready(&app).unwrap_err().contains("needs the scene thread"));
}

#[test]
fn separate_matches_can_stop_with_a_request_in_flight() {
    let mut left = Host::new(fixture());
    let mut right = Host::new(fixture());
    let left_id = left.get().app.world().id();
    for (scope, host) in [(7, &mut left), (8, &mut right)] {
        let Frame { app, pipeline } = host.get_mut();
        app.insert_resource(TimeUpdateStrategy::ManualDuration(Duration::from_millis(125)));
        let active = pipeline.insert(Pipeline::new(app.world(), scope, Mode::Parallel));
        active.begin(app.world_mut(), 1);
        host.submit();
    }
    drop(left);
    assert_ne!(right.get().app.world().id(), left_id);
    assert_eq!(right.get().app.world().resource::<Sequence>().threads.len(), 1);
    let Frame { app, pipeline } = right.get_mut();
    pipeline.as_mut().unwrap().finish(app.world_mut(), 2);
    drop(right);
}

#[test]
fn command_flush_markers_do_not_require_the_scene_thread() {
    let mut app = fixture();
    app.add_systems(FixedUpdate, ApplyDeferred);
    app.insert_resource(TimeUpdateStrategy::ManualDuration(Duration::from_millis(125)));
    app.update();
    assert_eq!(Pipeline::ready(&app), Ok(true));
}
