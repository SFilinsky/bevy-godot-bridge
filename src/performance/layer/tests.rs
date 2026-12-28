use super::subscriber::TimingSubscriber;
use super::{
    AppScopeId, SpanInfo, allocate_app_scope_id, begin_benchmark_capture_for_scope,
    benchmark_capture_phase_key_for_scope, clear_benchmark_capture_gameplay_phase_for_scope,
    clear_metrics_for_scope, drain_benchmark_capture_for_scope, enter_app_scope,
    get_sorted_metrics_for_scope, record_sample, record_system_duration, sample_counters,
    set_benchmark_capture_gameplay_phase_for_scope,
};
use std::thread::spawn;
use std::time::Instant;
use tracing::{info_span, subscriber::with_default};

fn record(scope: AppScopeId, seconds: f64) {
    record_system_duration(
        scope,
        "move",
        SpanInfo {
            is_system: true,
            ..Default::default()
        },
        seconds,
        Instant::now(),
    );
}

#[test]
fn repeat_phases_and_restart_keep_live_totals_separate_from_samples() {
    let scope = allocate_app_scope_id();
    let other = allocate_app_scope_id();
    begin_benchmark_capture_for_scope(scope, 1.);
    record(scope, 1.);
    record(other, 10.);
    assert!(benchmark_capture_phase_key_for_scope(scope).is_none());
    for (phase, duration) in [("March", 2.), ("Fight", 3.), ("March", 4.)] {
        set_benchmark_capture_gameplay_phase_for_scope(scope, phase);
        record(scope, duration);
    }
    clear_benchmark_capture_gameplay_phase_for_scope(scope);
    record(scope, 0.5);
    let rows = drain_benchmark_capture_for_scope(scope);
    assert_eq!(rows.len(), 3);
    let unassigned = rows
        .iter()
        .find(|row| row.phase_key.gameplay_phase_name.is_none())
        .unwrap();
    assert_eq!(unassigned.sample_list.len(), 2);
    let march = rows
        .iter()
        .find(|r| r.phase_key.gameplay_phase_name.as_deref() == Some("March"))
        .unwrap();
    assert_eq!(
        march
            .sample_list
            .iter()
            .map(|s| s.duration_seconds)
            .collect::<Vec<_>>(),
        [2., 4.]
    );
    assert!(drain_benchmark_capture_for_scope(scope).is_empty());
    begin_benchmark_capture_for_scope(scope, 1.);
    record(scope, 5.);
    begin_benchmark_capture_for_scope(scope, 1.);
    record(scope, 6.);
    let rows = drain_benchmark_capture_for_scope(scope);
    assert_eq!(rows.len(), 1);
    assert_eq!(rows[0].sample_list.len(), 1);
    assert_eq!(rows[0].sample_list[0].duration_seconds, 6.);
    assert_eq!(get_sorted_metrics_for_scope(scope)[0].calls, 7);
    clear_metrics_for_scope(scope);
    assert!(get_sorted_metrics_for_scope(scope).is_empty());
    assert_eq!(get_sorted_metrics_for_scope(other)[0].last, 10.);
    clear_metrics_for_scope(other);
}
#[test]
fn cached_index_cannot_mix_apps_or_survive_a_reassigned_row() {
    let a = allocate_app_scope_id();
    let b = allocate_app_scope_id();
    let info = SpanInfo {
        is_system: true,
        ..Default::default()
    };
    let index = record_sample(a, "attack", info, 1., Instant::now(), None);
    record(b, 2.);
    let other = record_sample(b, "attack", info, 3., Instant::now(), Some(index));
    assert_ne!(other, index);
    assert_eq!(
        record_sample(b, "attack", info, 4., Instant::now(), Some(other)),
        other
    );
    let rows = get_sorted_metrics_for_scope(b);
    assert_eq!(rows.len(), 2);
    assert_eq!(rows.iter().find(|r| r.name == "attack").unwrap().calls, 2);
    assert_eq!(rows.iter().find(|r| r.name == "move").unwrap().last, 2.);
    clear_metrics_for_scope(a);
    record(a, 2.);
    let fresh = record_sample(a, "attack", info, 5., Instant::now(), Some(index));
    assert_ne!(fresh.generation, index.generation);
    assert_eq!(get_sorted_metrics_for_scope(a).len(), 2);
    clear_metrics_for_scope(a);
    clear_metrics_for_scope(b);
}

#[test]
fn cloned_nested_and_reused_spans_keep_all_samples() {
    let scope = allocate_app_scope_id();
    let _scope = enter_app_scope(scope);
    begin_benchmark_capture_for_scope(scope, 1.0);
    with_default(TimingSubscriber::default(), || {
        let ignored = info_span!("check_conditions", name = "move");
        assert!(ignored.is_disabled());
        let schedule = info_span!("schedule", name = "FixedUpdate");
        let _schedule = schedule.enter();
        let system = info_span!("system", name = "test_move");
        let clone = system.clone();
        let first_id = system.id();
        {
            let _first = system.enter();
            let _second = clone.enter();
            let worker = clone.clone();
            spawn(move || {
                let _entered = worker.enter();
            })
            .join()
            .unwrap();
        }
        drop(system);
        clone.in_scope(|| {});
        drop(clone);
        let next = info_span!("system", name = "test_territory");
        assert_eq!(next.id(), first_id);
        next.in_scope(|| {});
        info_span!("system", name = "Main::run_main").in_scope(|| {});
    });
    let rows = drain_benchmark_capture_for_scope(scope);
    assert_eq!(rows.len(), 3);
    let movement = rows.iter().find(|r| r.name == "test_move").unwrap();
    assert_eq!(movement.sample_list.len(), 4);
    assert!(movement.is_system);
    assert_eq!(
        rows.iter()
            .find(|r| r.name == "test_territory")
            .unwrap()
            .sample_list
            .len(),
        1
    );
    assert!(
        !rows
            .iter()
            .find(|r| r.name == "FixedUpdate")
            .unwrap()
            .is_system
    );
    clear_metrics_for_scope(scope);
}

#[test]
fn counter_samples_keep_their_own_totals_and_reset_names_with_the_table() {
    let scope = allocate_app_scope_id();
    record(scope, 0.125);
    let first = sample_counters(scope, 0, 0);
    assert_eq!(first.new_names, ["move"]);
    assert_eq!(first.kinds, [1]);
    assert_eq!(first.recent_ms[0], [125.0]);

    record(scope, 0.25);
    record_system_duration(
        scope,
        "update",
        SpanInfo { is_schedule: true, ..Default::default() },
        0.5,
        Instant::now(),
    );
    let next = sample_counters(scope, first.generation, 1);
    assert_eq!(next.new_names, ["update"]);
    assert_eq!(next.kinds, [1, 2]);
    assert_eq!(next.calls, [2, 1]);
    assert_eq!(next.total_ms, [375.0, 500.0]);
    assert_eq!(first.total_ms, [125.0]);

    clear_metrics_for_scope(scope);
    assert!(sample_counters(scope, next.generation, 2).calls.is_empty());
    record(scope, 1.0);
    let restarted = sample_counters(scope, next.generation, 2);
    assert_eq!(restarted.new_names, ["move"]);
    assert_eq!(restarted.calls, [1]);
    clear_metrics_for_scope(scope);
}

#[test]
fn existing_names_keep_their_slot_when_the_classification_changes() {
    let scope = allocate_app_scope_id();
    record(scope, 0.125);
    let first = sample_counters(scope, 0, 0);
    record_system_duration(
        scope,
        "move",
        SpanInfo {
            is_schedule: true,
            ..Default::default()
        },
        0.25,
        Instant::now(),
    );
    let next = sample_counters(scope, first.generation, 1);
    assert!(next.new_names.is_empty());
    assert_eq!(next.kinds, [2]);
    assert_eq!(next.calls, [2]);
    assert_eq!(first.kinds, [1]);
    clear_metrics_for_scope(scope);
}

#[test]
fn readers_switching_apps_replace_names_even_for_equal_table_sizes() {
    let left = allocate_app_scope_id();
    let right = allocate_app_scope_id();
    record(left, 1.0);
    record(right, 0.5);
    let first = sample_counters(left, 0, 0);
    let second = sample_counters(right, first.generation, 1);
    assert_ne!(first.generation, second.generation);
    assert_eq!(second.new_names, ["move"]);
    assert_eq!(second.total_ms, [500.0]);
    clear_metrics_for_scope(left);
    clear_metrics_for_scope(right);
}
