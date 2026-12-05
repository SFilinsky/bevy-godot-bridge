//! Godot objects for reading Bevy system timings.

use super::allowed;
use super::work_counts::{PerformanceWorkCounter, PerformanceWorkWindow, WorkCounts};
use crate::app::BevyApp;
use crate::performance::update_snapshot::BevyUpdateSnapshot;
use godot::builtin::{Array, GString, VarDictionary};
use godot::classes::{INode, Node};
use godot::obj::{Base, Gd, NewGd};
use godot::prelude::*;
use std::collections::BTreeMap;

use crate::performance::layer::{
    AppScopeId, GLOBAL_APP_SCOPE_ID, SystemMetricsEntry, get_sorted_metrics,
    get_sorted_metrics_for_scope,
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
            work_counts: None,
            godot_counter_map: BTreeMap::new(),
            base,
        }
    }

    fn enter_tree(&mut self) {
        if allowed() {
            let host = self.base().clone().upcast::<Node>();
            self.work_counts = BevyApp::resolve(&host)
                .ok()
                .and_then(|app| app.bind().work_counts());
        }
    }

    fn exit_tree(&mut self) {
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
    fn resolve_scope_id(&self) -> AppScopeId {
        let host = self.base().clone().upcast::<Node>();
        let Ok(app) = crate::app::BevyApp::resolve(&host) else {
            return GLOBAL_APP_SCOPE_ID;
        };

        app.bind().performance_scope_id()
    }

    /// Read complete-update observations after a sequence number without consuming them.
    #[func]
    pub fn get_update_timings(&self, after_sequence: i64) -> Gd<BevyUpdateSnapshot> {
        let host = self.base().clone().upcast::<Node>();
        match BevyApp::resolve(&host) {
            Ok(app) => app.bind().update_timings(after_sequence),
            Err(_) => BevyUpdateSnapshot::unavailable(),
        }
    }

    /// Timings observed on the requested Godot process frame. Missing keys mean unavailable.
    #[func]
    fn get_frame_measurements(&self, process_frame: u64) -> VarDictionary {
        let host = self.base().clone().upcast::<Node>();
        BevyApp::resolve(&host)
            .map(|app| {
                app.bind()
                    .measurements_for_frame(process_frame)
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

    fn build_metrics_snapshot(&self) -> Array<Gd<SystemPerformanceEntryDto>> {
        let scope_id = self.resolve_scope_id();
        let mut arr: Array<Gd<SystemPerformanceEntryDto>> = Array::new();
        for entry in get_sorted_metrics_for_scope(scope_id) {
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
