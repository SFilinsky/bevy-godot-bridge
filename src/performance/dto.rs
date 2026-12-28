//! Godot objects for reading Bevy system timings.

use super::allowed;
use super::work_counts::{PerformanceWorkCounter, PerformanceWorkWindow, WorkCounts};
use crate::app::BevyApp;
use crate::performance::update_snapshot::BevyUpdateSnapshot;
use godot::builtin::{Array, GString, PackedByteArray, PackedFloat64Array, PackedInt64Array, PackedStringArray, VarDictionary};
use godot::classes::{INode, Node};
use godot::obj::{Base, Gd, NewGd};
use godot::prelude::*;
use std::collections::BTreeMap;

use crate::performance::layer::{
    AppScopeId, GLOBAL_APP_SCOPE_ID, SystemMetricsEntry, get_sorted_metrics,
    get_sorted_metrics_for_scope, sample_counters,
};
use bevy_godot4::prelude::bridge_dto;

/// One system's timings, ready for Godot.
#[bridge_dto(SystemPerformanceEntryDto)]
#[derive(Debug)]
pub struct SystemPerformanceEntrySnapshot {
    /// Name (Bevy span `name` field).
    #[var]
    pub name: GString,

    /// Last execution time (milliseconds).
    #[var]
    pub last_ms: f64,

    /// Overall average time (milliseconds) across entire runtime.
    #[var]
    pub avg_ms: f64,

    /// Recent averages (milliseconds, EWMA approximations).
    #[var]
    pub avg_1s_ms: f64,
    #[var]
    pub avg_5s_ms: f64,
    #[var]
    pub avg_30s_ms: f64,

    /// Maximum execution time observed (milliseconds).
    #[var]
    pub max_ms: f64,

    /// Number of times the span has run.
    #[var]
    pub calls: i64,

    /// True if this entry represents a system.
    #[var]
    pub is_system: bool,
}

impl From<SystemMetricsEntry> for Gd<SystemPerformanceEntryDto> {
    fn from(e: SystemMetricsEntry) -> Self {
        let mut dto = SystemPerformanceEntryDto::new_gd();
        {
            let mut b = dto.bind_mut();
            b.name = GString::from(&e.name);
            b.last_ms = e.last * 1_000.0;
            b.avg_ms = e.avg * 1_000.0;
            b.avg_1s_ms = e.avg_1s * 1_000.0;
            b.avg_5s_ms = e.avg_5s * 1_000.0;
            b.avg_30s_ms = e.avg_30s * 1_000.0;
            b.max_ms = e.max * 1_000.0;
            b.calls = e.calls.min(i64::MAX as u64) as i64;
            b.is_system = e.is_system;
        }
        dto
    }
}

/// Godot-accessible entry point for querying Bevy system performance.
#[derive(GodotClass)]
#[class(base = Node)]
pub struct PerformanceMetrics {
    /// Refresh interval in seconds. Set to 0 or less to disable automatic signals.
    #[export]
    refresh_interval_sec: f64,

    time_accum: f64,
    bevy_app: Option<Gd<BevyApp>>,
    scope_id: AppScopeId,
    counter_generation: u64,
    counter_names: PackedStringArray,
    work_counts: Option<WorkCounts>,
    godot_counter_map: BTreeMap<(String, String), Gd<PerformanceWorkCounter>>,

    #[base]
    base: Base<Node>,
}

impl PerformanceMetrics {
    pub fn resolve(host: &Gd<Node>) -> Option<Gd<PerformanceMetrics>> {
        let Ok(app) = crate::app::BevyApp::resolve(host) else {
            return None;
        };

        app.try_get_node_as::<PerformanceMetrics>("PerformanceMetrics")
    }
}

#[godot_api]
impl INode for PerformanceMetrics {
    fn init(base: Base<Node>) -> Self {
        Self {
            refresh_interval_sec: 0.25,
            time_accum: 0.0,
            bevy_app: None,
            scope_id: GLOBAL_APP_SCOPE_ID,
            counter_generation: 0,
            counter_names: PackedStringArray::new(),
            work_counts: None,
            godot_counter_map: BTreeMap::new(),
            base,
        }
    }

    fn enter_tree(&mut self) {
        if !allowed() {
            return;
        }
        let host = self.base().clone().upcast::<Node>();
        self.bevy_app = BevyApp::resolve(&host).ok();
        if let Some(app) = &self.bevy_app {
            let app = app.bind();
            self.scope_id = app.performance_scope_id();
            self.work_counts = app.work_counts();
        }
    }

    fn exit_tree(&mut self) {
        self.bevy_app = None;
        self.scope_id = GLOBAL_APP_SCOPE_ID;
        self.counter_names.clear();
        self.counter_generation = 0;
        self.work_counts = None;
        self.godot_counter_map.clear();
    }

    fn ready(&mut self) {
        if !allowed() {
            self.base_mut().set_process(false);
        }
    }

    fn process(&mut self, delta_seconds: f64) {
        if self.refresh_interval_sec <= 0.0 {
            return;
        }

        self.time_accum += delta_seconds;
        if self.time_accum < self.refresh_interval_sec {
            return;
        }

        self.time_accum = 0.0;
        self.emit_metrics_update();
    }
}

#[godot_api]
impl PerformanceMetrics {
    /// Read complete-update observations after a sequence number without consuming them.
    #[func]
    pub fn get_update_timings(&self, after_sequence: i64) -> Gd<BevyUpdateSnapshot> {
        self.bevy_app
            .as_ref()
            .map_or_else(BevyUpdateSnapshot::unavailable, |app| {
                app.bind().update_timings(after_sequence)
            })
    }

    /// Timings observed on the requested Godot process frame. Missing keys mean unavailable.
    #[func]
    fn get_frame_measurements(&self, process_frame: i64) -> VarDictionary {
        self.bevy_app
            .as_ref()
            .map(|app| {
                app.bind()
                    .measurements_for_frame(process_frame.max(0) as u64)
                    .to_dictionary()
            })
            .unwrap_or_default()
    }

    /// Register or reuse a named Godot counter for this app. Keep the handle and add in batches.
    #[func]
    fn work_counter(
        &mut self,
        feature: GString,
        operation: GString,
    ) -> Option<Gd<PerformanceWorkCounter>> {
        let counts = self.work_counts.as_ref()?;
        let key = (feature.to_string(), operation.to_string());
        let counter =
            self.godot_counter_map
                .entry(key)
                .or_insert_with_key(|(feature, operation)| {
                    PerformanceWorkCounter::new(counts.godot_counter(feature, operation))
                });
        Some(counter.clone())
    }

    /// Take a baseline for one report. A disabled recorder has no baseline.
    #[func]
    fn start_work_count_window(&self) -> Option<Gd<PerformanceWorkWindow>> {
        self.work_counts
            .as_ref()
            .map(|counts| PerformanceWorkWindow::new(counts.window()))
    }

    /// Freeze one table for background reporting. Packed arrays own their
    /// contents, so a later frame cannot change a writer's snapshot.
    #[func]
    fn capture_counters(&mut self) -> VarDictionary {
        let sample = sample_counters(self.scope_id, self.counter_generation, self.counter_names.len());
        if self.counter_generation != sample.generation {
            self.counter_names.clear();
            self.counter_generation = sample.generation;
        }
        for name in sample.new_names {
            self.counter_names.push(&GString::from(&name));
        }
        let mut result = VarDictionary::new();
        result.set("names", &self.counter_names);
        result.set("kinds", &PackedByteArray::from(sample.kinds.as_slice()));
        result.set("calls", &PackedInt64Array::from(sample.calls.as_slice()));
        result.set("total_ms", &PackedFloat64Array::from(sample.total_ms.as_slice()));
        for (key, values) in ["a1", "a5", "a30"].into_iter().zip(sample.recent_ms) {
            result.set(key, &PackedFloat64Array::from(values.as_slice()));
        }
        result
    }

    fn build_metrics_snapshot(&self) -> Array<Gd<SystemPerformanceEntryDto>> {
        let mut arr: Array<Gd<SystemPerformanceEntryDto>> = Array::new();
        for entry in get_sorted_metrics_for_scope(self.scope_id) {
            arr.push(&Gd::<SystemPerformanceEntryDto>::from(entry));
        }
        arr
    }

    /// Returns an Array[SystemPerformanceEntryDto], with schedules first then systems.
    #[func]
    pub fn get_metrics(&self) -> Array<Gd<SystemPerformanceEntryDto>> {
        self.build_metrics_snapshot()
    }

    #[func]
    pub fn refresh_now(&mut self) {
        self.emit_metrics_update();
    }

    pub fn configure_refresh_interval_sec(&mut self, value: f64) {
        self.refresh_interval_sec = value;
        self.time_accum = 0.0;
    }

    fn emit_metrics_update(&mut self) {
        let entries = self.build_metrics_snapshot();
        self.signals().metrics_updated().emit(&entries);
    }

    /// Returns timings not linked to a particular Godot-hosted Bevy app.
    #[func]
    pub fn get_global_metrics(&self) -> Array<Gd<SystemPerformanceEntryDto>> {
        let mut arr: Array<Gd<SystemPerformanceEntryDto>> = Array::new();
        for entry in get_sorted_metrics() {
            arr.push(&Gd::<SystemPerformanceEntryDto>::from(entry));
        }
        arr
    }

    #[func]
    pub fn resolve_or_null(host: Gd<Node>) -> Option<Gd<PerformanceMetrics>> {
        Self::resolve(&host)
    }

    #[signal]
    fn metrics_updated(entries: Array<Gd<SystemPerformanceEntryDto>>);
}
