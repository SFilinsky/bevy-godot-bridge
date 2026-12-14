//! Godot-facing benchmark capture coordinator.

use super::metric_summary::MetricSummary;
use super::work_counts::{WorkRow, WorkWindow};
use super::{allowed, requested};
use crate::app::BevyApp;
use std::time::Instant;
observe! {
    use super::layer::measure_for_scope;
    use super::measurement_gate::collecting;
    use super::memory::{MemoryReport, Window};
    use super::startup::take_memory_window;
    use super::startup::{action_accepted, complete, load_span, marker, prepare_load, read};
    use super::startup_summary::Summary;
    use godot::classes::Os;
}
use super::benchmark_frames::{BenchmarkFrameReport, FrameCapture, FrameSamples, FrameTiming};
use super::benchmark_output_handlers::{BenchmarkOutputHandler, YamlBenchmarkOutputHandler};
use super::dto::{PerformanceMetrics, SystemPerformanceEntryDto};
use super::layer::{
    AppScopeId, BenchmarkInvocationSample, BenchmarkPhaseKey, BenchmarkSystemSamples,
    GLOBAL_APP_SCOPE_ID, begin_benchmark_capture_for_scope, benchmark_capture_phase_key_for_scope,
    drain_benchmark_capture_for_scope, set_benchmark_capture_gameplay_phase_for_scope,
    set_benchmark_capture_phase_for_scope, set_benchmark_capture_time_scale_for_scope,
    with_benchmark_capture_phase_key,
};
use godot::builtin::{Array, GString};
use godot::classes::{DisplayServer, Engine, INode, Node, ProjectSettings};
use godot::global::{Error, godot_error, godot_print};
use godot::obj::{Base, Gd};
use godot::prelude::*;
use std::collections::BTreeMap;
use std::env;
use std::fs;
use std::mem::take;
use std::path::PathBuf;

const DEFAULT_REPORT_PATH: &str = "res://logs/benchmarks/benchmark_report.yml";
const OUTPUT_FILE_ENV_VAR: &str = "EQUILIBRIA_BENCHMARK_OUTPUT_FILE";
const TIME_SCALE_ENV_VAR: &str = "EQUILIBRIA_BENCHMARK_TIME_SCALE";
pub(crate) struct BenchmarkSystemReportStats {
    pub(crate) included_in_cpu_total: bool,
    pub(crate) name: String,
    pub(crate) calls: usize,
    pub(crate) summary: MetricSummary,
    pub(crate) max_1s_average_ms: f64,
    pub(crate) max_5s_average_ms: f64,
    pub(crate) max_10s_average_ms: f64,
    pub(crate) share_of_total_percent: f64,
}

impl BenchmarkSystemReportStats {
    fn from_samples(samples: &BenchmarkSystemSamples, cpu_time_total_ms: f64) -> Self {
        let duration_ms_list: Vec<f64> = samples
            .sample_list
            .iter()
            .map(|sample| sample.duration_seconds * 1_000.0)
            .collect();
        let summary = MetricSummary::from_sample_list(duration_ms_list);
        let share_of_total_percent =
            if cpu_time_total_ms > 0.0 && samples.is_system && !samples.is_detail {
                summary.total_ms / cpu_time_total_ms * 100.0
            } else {
                0.0
            };

        Self {
            included_in_cpu_total: samples.is_system && !samples.is_detail,
            name: samples.name.clone(),
            calls: samples.sample_list.len(),
            summary,
            max_1s_average_ms: max_average_in_window_ms(&samples.sample_list, 1.0),
            max_5s_average_ms: max_average_in_window_ms(&samples.sample_list, 5.0),
            max_10s_average_ms: max_average_in_window_ms(&samples.sample_list, 10.0),
            share_of_total_percent,
        }
    }
}

pub(crate) struct BenchmarkReport {
    #[cfg(any(
        all(debug_assertions, feature = "dev-observability"),
        feature = "profiled-release"
    ))]
    pub(crate) startup: Option<Summary>,
    #[cfg(any(
        all(debug_assertions, feature = "dev-observability"),
        feature = "profiled-release"
    ))]
    pub(crate) memory: Option<MemoryReport>,
    pub(crate) scene_id: String,
    pub(crate) duration_seconds: f64,
    pub(crate) configured_duration_seconds: f64,
    pub(crate) time_scale: f64,
    pub(crate) display: &'static str,
    pub(crate) frames: BenchmarkFrameReport,
    pub(crate) work_rows: Option<Vec<WorkRow>>,
    pub(crate) cpu_time_total_ms: f64,
    pub(crate) metrics_refresh_count: u64,
    pub(crate) refresh_interval_seconds: f64,
    pub(crate) phase_report_list: Vec<BenchmarkPhaseReport>,
}

pub(crate) struct BenchmarkAggregateReport {
    pub(crate) frames: BenchmarkFrameReport,
    pub(crate) cpu_time_total_ms: f64,
    pub(crate) system_stat_list: Vec<BenchmarkSystemReportStats>,
}

pub(crate) struct BenchmarkPhaseReport {
    pub(crate) phase_name: String,
    pub(crate) gameplay_state_report_list: Vec<BenchmarkGameplayStateReport>,
}

pub(crate) struct BenchmarkGameplayStateReport {
    pub(crate) phase_name: String,
    pub(crate) aggregate: BenchmarkAggregateReport,
}

/// Godot node that records Bevy system metrics and writes a benchmark report.
///
/// The node is intended to live under `BevyApp` next to `PerformanceMetrics`.
/// Benchmark scenes configure it through exported properties and can listen for
/// `benchmark_finished` when they want to unmount the scene themselves.
#[derive(GodotClass)]
#[class(base = Node)]
pub struct BenchmarkSceneDirector {
    #[export]
    scene_id: GString,

    /// Positive values finish a timed benchmark; zero records until explicitly stopped.
    #[export]
    duration_seconds: f64,

    #[export]
    refresh_interval_sec: f64,

    #[export]
    output_file_path: GString,

    #[export]
    quit_on_finish: bool,

    #[export]
    time_scale: f64,

    #[export]
    start_on_ready: bool,

    #[export]
    require_measurement_request: bool,

    #[export]
    initial_phase_name: GString,

    #[cfg(any(
        all(debug_assertions, feature = "dev-observability"),
        feature = "profiled-release"
    ))]
    memory_window: Option<Window>,
    metrics: Option<Gd<PerformanceMetrics>>,
    elapsed_seconds: f64,
    bevy_app: Option<Gd<BevyApp>>,
    work_window: Option<WorkWindow>,
    previous_frame_start: Option<(Instant, usize, u64)>,
    captured_frames: FrameCapture,
    metrics_refresh_count: u64,
    is_running: bool,
    is_capture_running: bool,
    is_finished: bool,
    is_metrics_connected: bool,
    performance_scope_id: AppScopeId,
    previous_time_scale: Option<f64>,
    output_handler_list: Vec<Box<dyn BenchmarkOutputHandler>>,

    #[base]
    base: Base<Node>,
}

impl BenchmarkSceneDirector {
    pub fn resolve(host: &Gd<Node>) -> Option<Gd<BenchmarkSceneDirector>> {
        let Ok(app) = crate::app::BevyApp::resolve(host) else {
            return None;
        };

        app.try_get_node_as::<BenchmarkSceneDirector>("BenchmarkSceneDirector")
    }
}

#[godot_api]
impl INode for BenchmarkSceneDirector {
    fn init(base: Base<Node>) -> Self {
        Self {
            scene_id: "benchmark_scene".into(),
            duration_seconds: 5.0,
            refresh_interval_sec: 0.25,
            output_file_path: DEFAULT_REPORT_PATH.into(),
            quit_on_finish: false,
            time_scale: 1.0,
            start_on_ready: false,
            require_measurement_request: false,
            initial_phase_name: "Loading".into(),
            #[cfg(any(
                all(debug_assertions, feature = "dev-observability"),
                feature = "profiled-release"
            ))]
            memory_window: None,
            metrics: None,
            elapsed_seconds: 0.0,
            bevy_app: None,
            work_window: None,
            previous_frame_start: None,
            captured_frames: FrameCapture::default(),
            metrics_refresh_count: 0,
            is_running: false,
            is_capture_running: false,
            is_finished: false,
            is_metrics_connected: false,
            performance_scope_id: GLOBAL_APP_SCOPE_ID,
            previous_time_scale: None,
            output_handler_list: vec![Box::new(YamlBenchmarkOutputHandler)],
            base,
        }
    }

    fn ready(&mut self) {
        if !self.permitted() {
            self.base_mut().set_process(false);
            return;
        }
        self.apply_environment_overrides();
        if let Some(mut tree) = self.base().get_tree_or_null() {
            let callback = self.base().callable("_record_frame_interval");
            tree.connect("process_frame", &callback);
        }
        self.start_capture();
        if self.start_on_ready {
            self.start();
        }
    }

    fn process(&mut self, delta_seconds: f64) {
        if !self.is_running || self.is_finished {
            return;
        }

        observe! {
            // Synthetic profiles can start directly, without any player-ready signal.
            if !self.require_measurement_request && self.elapsed_seconds == 0.0 {
                self.mark_memory_ready("first benchmark frame");
            }
        }
        self.elapsed_seconds += delta_seconds;
        // Session capture has no deadline; timed benchmarks retain their configured limit.
        if self.duration_seconds > 0.0 && self.elapsed_seconds >= self.duration_seconds {
            self.finish();
        }
    }

    fn exit_tree(&mut self) {
        if self.is_running && !self.is_finished {
            self.finish();
        }
        self.is_capture_running = false;
        self.bevy_app = None;
        if let Some(mut tree) = self.base().get_tree_or_null() {
            let callback = self.base().callable("_record_frame_interval");
            if tree.is_connected("process_frame", &callback) {
                tree.disconnect("process_frame", &callback);
            }
        }
        observe! { self.memory_window = None; }
    }
}

#[godot_api]
impl BenchmarkSceneDirector {
    #[func]
    pub fn start(&mut self) {
        if !self.permitted() {
            return;
        }
        self.apply_time_scale();
        self.metrics = self.resolve_metrics();
        self.connect_metrics_source();
        self.performance_scope_id = self.resolve_performance_scope_id();
        self.restart_capture();
        set_benchmark_capture_time_scale_for_scope(
            self.performance_scope_id,
            sanitized_time_scale(self.time_scale),
        );

        if let Some(mut metrics) = self.metrics.as_ref().cloned() {
            metrics
                .bind_mut()
                .configure_refresh_interval_sec(self.refresh_interval_sec);
        }

        self.elapsed_seconds = 0.0;
        self.bevy_app = BevyApp::resolve(&self.base().clone()).ok();
        self.work_window = self
            .bevy_app
            .as_ref()
            .and_then(|app| app.bind().work_counts())
            .map(|counts| counts.window());
        self.previous_frame_start = None;
        self.captured_frames = FrameCapture::default();
        self.metrics_refresh_count = 0;
        self.is_running = true;
        self.is_finished = false;
    }

    #[func]
    pub fn finish_now(&mut self) {
        if !self.permitted() || self.is_finished {
            return;
        }

        self.finish();
    }

    #[func]
    fn measurement_allowed() -> bool {
        allowed()
    }

    #[func]
    fn startup_requested() -> bool {
        requested()
    }

    #[func]
    fn prepare_measured_load() {
        observe! {
            if requested() {
                prepare_load();
            }
        }
    }

    /// Runs a synchronous load step exactly once, including with recording disabled.
    #[func]
    fn measure_load_step(_name: GString, work: Callable) -> Variant {
        observe! { let _step = load_span(|| _name.to_string()); }
        work.callv(&Array::<Variant>::new())
    }

    #[func]
    fn measure_step(&self, _name: GString, work: Callable) -> Variant {
        observe! {
            if collecting() {
                return measure_for_scope(self.performance_scope_id, &_name.to_string(), || {
                    work.callv(&Array::<Variant>::new())
                });
            }
        }
        work.callv(&Array::<Variant>::new())
    }

    #[func]
    fn startup_marker(&self, _name: GString) {
        observe! { marker(self.performance_scope_id, &_name.to_string()); }
    }

    #[func]
    fn startup_ready(&mut self, _drawn: bool) {
        observe! {
            let endpoint = if _drawn {
                "ready frame drawn"
            } else {
                "ready (headless)"
            };
            self.mark_memory_ready(endpoint);
        }
    }

    #[func]
    fn first_action_accepted(&self) {
        observe! { action_accepted(self.performance_scope_id); }
    }

    #[func]
    pub fn output_path(&self) -> GString {
        self.output_file_path.clone()
    }

    #[func]
    pub fn resolve_or_null(host: Gd<Node>) -> Option<Gd<BenchmarkSceneDirector>> {
        Self::resolve(&host)
    }

    /// Close the previous loop before Godot calls this loop's nodes.
    #[func]
    fn _record_frame_interval(&mut self) {
        if !self.is_running || self.is_finished {
            return;
        }
        let now = Instant::now();
        let phase_index = with_benchmark_capture_phase_key(self.performance_scope_id, |phase| {
            self.captured_frames.phase_index(phase)
        })
        .unwrap_or_else(|| {
            let phase =
                BenchmarkPhaseKey::from_lifecycle_phase_name(self.initial_phase_name.to_string());
            self.captured_frames.phase_index(&phase)
        });
        let process_frame = Engine::singleton().get_process_frames();
        let previous = self
            .previous_frame_start
            .replace((now, phase_index, process_frame));

        if let Some((started, phase_index, process_frame)) = previous {
            // Measurements belong to the interval that just ended, even if an app skipped a frame.
            let measurements = self
                .bevy_app
                .as_ref()
                .map(|app| app.bind().measurements_for_frame(process_frame))
                .unwrap_or_default();
            self.captured_frames.record(
                phase_index,
                FrameTiming {
                    process_frame,
                    wall_ms: now.duration_since(started).as_secs_f64() * 1_000.0,
                    measurements,
                },
            );
        }
    }

    #[func]
    fn _on_metrics_updated(&mut self, _entries: Array<Gd<SystemPerformanceEntryDto>>) {
        if !self.is_running || self.is_finished {
            return;
        }

        self.metrics_refresh_count += 1;
    }

    fn resolve_metrics(&mut self) -> Option<Gd<PerformanceMetrics>> {
        let host = self.base().clone().upcast::<Node>();
        PerformanceMetrics::resolve(&host)
    }

    fn resolve_performance_scope_id(&self) -> AppScopeId {
        let host = self.base().clone().upcast::<Node>();
        let Ok(app) = crate::app::BevyApp::resolve(&host) else {
            return GLOBAL_APP_SCOPE_ID;
        };

        app.bind().performance_scope_id()
    }

    fn permitted(&self) -> bool {
        allowed() && (!self.require_measurement_request || requested())
    }

    fn apply_environment_overrides(&mut self) {
        if let Ok(output_file_path) = env::var(OUTPUT_FILE_ENV_VAR) {
            if !output_file_path.is_empty() {
                self.output_file_path = output_file_path.as_str().into();
            }
        }

        if let Ok(time_scale) = env::var(TIME_SCALE_ENV_VAR) {
            if let Ok(parsed_time_scale) = time_scale.parse::<f64>() {
                self.time_scale = parsed_time_scale;
            }
        }
    }

    fn connect_metrics_source(&mut self) {
        if self.is_metrics_connected {
            return;
        }

        let Some(metrics) = self.metrics.as_ref().cloned() else {
            godot_error!(
                "BenchmarkSceneDirector: failed to resolve PerformanceMetrics; benchmark report will be empty"
            );
            return;
        };

        let callback = self.base().callable("_on_metrics_updated");
        let mut metrics_node = metrics.upcast::<Node>();
        let error = metrics_node.connect("metrics_updated", &callback);
        if error != Error::OK {
            godot_error!(
                "BenchmarkSceneDirector: failed to connect metrics_updated signal: {:?}",
                error
            );
            return;
        }

        self.is_metrics_connected = true;
    }

    fn finish(&mut self) {
        self.is_running = false;
        self.is_capture_running = false;
        self.is_finished = true;
        self.restore_time_scale();

        let report = self.build_report();
        let output_path = self.global_output_path();
        let success = match self.write_report(&output_path, &report) {
            Ok(()) => {
                godot_print!(
                    "BenchmarkSceneDirector: report written to {}",
                    output_path.display()
                );
                true
            }
            Err(error) => {
                godot_error!(
                    "BenchmarkSceneDirector: failed to write report to {}: {}",
                    output_path.display(),
                    error
                );
                false
            }
        };

        self.signals().benchmark_finished().emit(
            &GString::from(output_path.to_string_lossy().as_ref()),
            success,
        );

        if self.quit_on_finish {
            if let Some(mut tree) = self.base().get_tree_or_null() {
                tree.quit();
            }
        }
    }

    fn global_output_path(&self) -> PathBuf {
        let path = self.output_file_path.to_string();
        if !path.starts_with("res://") && !path.starts_with("user://") {
            return PathBuf::from(path);
        }

        let project_settings = ProjectSettings::singleton();
        PathBuf::from(
            project_settings
                .globalize_path(&self.output_file_path)
                .to_string(),
        )
    }

    fn write_report(&self, output_path: &PathBuf, report: &BenchmarkReport) -> std::io::Result<()> {
        if let Some(parent_path) = output_path.parent() {
            fs::create_dir_all(parent_path)?;
        }

        for output_handler in &self.output_handler_list {
            output_handler.write_report(output_path, report)?;
        }

        Ok(())
    }

    fn build_report(&mut self) -> BenchmarkReport {
        observe! { let memory = self.memory_window.take().map(Window::finish); }
        let captured_system_sample_list =
            drain_benchmark_capture_for_scope(self.performance_scope_id);
        let captured_frames = take(&mut self.captured_frames);
        let frames = captured_frames.report();
        let cpu_time_total_ms = captured_system_sample_list
            .iter()
            .filter(|samples| samples.is_system && !samples.is_detail)
            .flat_map(|samples| samples.sample_list.iter())
            .map(|sample| sample.duration_seconds * 1_000.0)
            .sum::<f64>();
        let phase_report_list =
            build_phase_report_list(&captured_system_sample_list, &captured_frames);

        BenchmarkReport {
            #[cfg(any(
                all(debug_assertions, feature = "dev-observability"),
                feature = "profiled-release"
            ))]
            startup: read(self.performance_scope_id, Summary::from_recording),
            #[cfg(any(
                all(debug_assertions, feature = "dev-observability"),
                feature = "profiled-release"
            ))]
            memory,
            scene_id: self.scene_id.to_string(),
            duration_seconds: self.elapsed_seconds,
            configured_duration_seconds: self.duration_seconds,
            time_scale: sanitized_time_scale(self.time_scale),
            display: if DisplayServer::singleton().get_name() == GString::from("headless") {
                "headless"
            } else {
                "rendered"
            },
            frames,
            work_rows: self.work_window.take().map(|window| window.rows()),
            cpu_time_total_ms,
            metrics_refresh_count: self.metrics_refresh_count,
            refresh_interval_seconds: self.refresh_interval_sec,
            phase_report_list,
        }
    }

    #[signal]
    fn benchmark_finished(output_file_path: GString, success: bool);

    fn apply_time_scale(&mut self) {
        let mut engine = Engine::singleton();
        if self.previous_time_scale.is_none() {
            self.previous_time_scale = Some(engine.get_time_scale());
        }

        engine.set_time_scale(sanitized_time_scale(self.time_scale));
    }

    fn restore_time_scale(&mut self) {
        let Some(previous_time_scale) = self.previous_time_scale.take() else {
            return;
        };

        Engine::singleton().set_time_scale(previous_time_scale);
    }

    #[cfg(any(
        all(debug_assertions, feature = "dev-observability"),
        feature = "profiled-release"
    ))]
    fn mark_memory_ready(&mut self, endpoint: &'static str) {
        if let Some(memory) = self
            .memory_window
            .as_mut()
            .and_then(|window| window.mark_ready(Os::singleton().get_static_memory_usage()))
        {
            complete(self.performance_scope_id, endpoint, memory);
        }
    }

    fn start_capture(&mut self) {
        if self.is_capture_running {
            return;
        }

        self.performance_scope_id = self.resolve_performance_scope_id();
        observe! {
            self.memory_window.get_or_insert_with(|| {
                take_memory_window(self.performance_scope_id).unwrap_or_else(|| {
                    let already_ready = read(self.performance_scope_id, |recording| {
                        recording.endpoint.is_some()
                    })
                    .unwrap_or(false);
                    Window::start(already_ready)
                })
            });
        }
        begin_benchmark_capture_for_scope(self.performance_scope_id, 1.0);
        set_benchmark_capture_phase_for_scope(
            self.performance_scope_id,
            self.initial_phase_name.to_string(),
        );
        self.is_capture_running = true;
    }

    fn restart_capture(&mut self) {
        // Starting after a warmup clears its samples. The match can already
        // be running, so carry that state into the new recording.
        let gameplay_phase = self.current_phase_key().gameplay_phase_name;
        self.is_capture_running = false;
        self.start_capture();
        if let Some(gameplay_phase) = gameplay_phase {
            set_benchmark_capture_gameplay_phase_for_scope(
                self.performance_scope_id,
                gameplay_phase,
            );
        }
    }

    fn current_phase_key(&self) -> BenchmarkPhaseKey {
        benchmark_capture_phase_key_for_scope(self.performance_scope_id).unwrap_or_else(|| {
            BenchmarkPhaseKey::from_lifecycle_phase_name(self.initial_phase_name.to_string())
        })
    }
}

#[derive(Default)]
struct PhaseSamples<'a> {
    systems: Vec<&'a BenchmarkSystemSamples>,
    frames: Vec<&'a FrameSamples>,
}

fn build_phase_report_list(
    captured_system_sample_list: &[BenchmarkSystemSamples],
    captured_frames: &FrameCapture,
) -> Vec<BenchmarkPhaseReport> {
    let mut lifecycle: BTreeMap<&str, BTreeMap<&str, PhaseSamples<'_>>> = BTreeMap::new();
    for samples in captured_system_sample_list
        .iter()
        .filter(|samples| samples.is_system)
    {
        let (phase, state) = phase_names(&samples.phase_key);
        lifecycle
            .entry(phase)
            .or_default()
            .entry(state)
            .or_default()
            .systems
            .push(samples);
    }
    for (key, frames) in captured_frames.phase_samples() {
        let (phase, state) = phase_names(key);
        lifecycle
            .entry(phase)
            .or_default()
            .entry(state)
            .or_default()
            .frames
            .push(frames);
    }

    let mut reports = lifecycle
        .into_iter()
        .map(|(phase, states)| {
            let mut gameplay_state_report_list: Vec<_> = states
                .into_iter()
                .map(|(state, samples)| BenchmarkGameplayStateReport {
                    phase_name: state.to_owned(),
                    aggregate: build_aggregate_report(samples),
                })
                .collect();
            gameplay_state_report_list
                .sort_by_key(|report| benchmark_gameplay_state_report_order(&report.phase_name));
            BenchmarkPhaseReport {
                phase_name: phase.to_owned(),
                gameplay_state_report_list,
            }
        })
        .collect::<Vec<_>>();
    reports.sort_by_key(|report| benchmark_phase_report_order(&report.phase_name));
    reports
}

fn phase_names(key: &BenchmarkPhaseKey) -> (&str, &str) {
    (
        &key.lifecycle_phase_name,
        key.gameplay_phase_name.as_deref().unwrap_or("Unassigned"),
    )
}

fn build_aggregate_report(samples: PhaseSamples<'_>) -> BenchmarkAggregateReport {
    let frames = BenchmarkFrameReport::from_groups(samples.frames.into_iter());
    let cpu_time_total_ms = samples
        .systems
        .iter()
        .filter(|samples| !samples.is_detail)
        .flat_map(|samples| samples.sample_list.iter())
        .map(|sample| sample.duration_seconds * 1_000.0)
        .sum::<f64>();
    let mut system_stat_list = samples
        .systems
        .into_iter()
        .map(|samples| BenchmarkSystemReportStats::from_samples(samples, cpu_time_total_ms))
        .collect::<Vec<_>>();
    sort_system_stat_list(&mut system_stat_list);

    BenchmarkAggregateReport {
        frames,
        cpu_time_total_ms,
        system_stat_list,
    }
}

fn sort_system_stat_list(system_stat_list: &mut [BenchmarkSystemReportStats]) {
    system_stat_list.sort_by(|a, b| {
        b.summary
            .p99_ms
            .partial_cmp(&a.summary.p99_ms)
            .unwrap_or(std::cmp::Ordering::Equal)
            .then_with(|| {
                b.summary
                    .total_ms
                    .partial_cmp(&a.summary.total_ms)
                    .unwrap_or(std::cmp::Ordering::Equal)
            })
            .then_with(|| a.name.cmp(&b.name))
    });
}

fn benchmark_phase_report_order(phase_name: &str) -> usize {
    match phase_name {
        "Loading" => 0,
        "Initialization" => 1,
        "Playing" => 2,
        _ => 3,
    }
}

fn benchmark_gameplay_state_report_order(phase_name: &str) -> usize {
    match phase_name {
        "Paused" => 0,
        "Running" => 1,
        _ => 2,
    }
}

fn sanitized_time_scale(time_scale: f64) -> f64 {
    if time_scale.is_finite() && time_scale > 0.0 {
        time_scale
    } else {
        1.0
    }
}

fn max_average_in_window_ms(sample_list: &[BenchmarkInvocationSample], window_seconds: f64) -> f64 {
    if sample_list.is_empty() {
        return 0.0;
    }

    let mut sorted_sample_list = sample_list.to_vec();
    sorted_sample_list.sort_by(|a, b| {
        a.at_seconds
            .partial_cmp(&b.at_seconds)
            .unwrap_or(std::cmp::Ordering::Equal)
    });

    let Some(last_sample) = sorted_sample_list.last() else {
        return 0.0;
    };

    let last_sample_at_seconds = last_sample.at_seconds;
    if last_sample_at_seconds - sorted_sample_list[0].at_seconds < window_seconds {
        return 0.0;
    }

    let mut right = 0usize;
    let mut duration_sum_ms = 0.0;
    let mut max_average_ms = 0.0;

    for left in 0..sorted_sample_list.len() {
        let window_start_seconds = sorted_sample_list[left].at_seconds;
        let window_end_seconds = window_start_seconds + window_seconds;

        if window_end_seconds > last_sample_at_seconds {
            break;
        }

        while right < sorted_sample_list.len()
            && sorted_sample_list[right].at_seconds <= window_end_seconds
        {
            duration_sum_ms += sorted_sample_list[right].duration_seconds * 1_000.0;
            right += 1;
        }

        let sample_count = right - left;
        if sample_count > 0 {
            max_average_ms = f64::max(max_average_ms, duration_sum_ms / sample_count as f64);
        }

        duration_sum_ms -= sorted_sample_list[left].duration_seconds * 1_000.0;
    }

    max_average_ms
}

#[cfg(test)]
mod tests {
    use super::{PhaseSamples, build_aggregate_report, build_phase_report_list};
    use crate::performance::benchmark_frames::{FrameCapture, FrameTiming};
    use crate::performance::frame_measurements::{DeliveryTiming, FrameMeasurements, UpdateTiming};
    use crate::performance::layer::{
        BenchmarkInvocationSample, BenchmarkPhaseKey, BenchmarkSystemSamples,
    };

    fn sample(name: &str, milliseconds: f64, is_detail: bool) -> BenchmarkSystemSamples {
        BenchmarkSystemSamples {
            phase_key: BenchmarkPhaseKey {
                lifecycle_phase_name: "Playing".to_owned(),
                gameplay_phase_name: Some("Running".to_owned()),
            },
            name: name.to_owned(),
            is_system: true,
            is_detail,
            sample_list: vec![BenchmarkInvocationSample {
                at_seconds: 1.0,
                duration_seconds: milliseconds / 1_000.0,
            }],
        }
    }

    #[test]
    fn recurring_simulation_stalls_are_visible_in_frame_and_update_costs() {
        let frames = (0..80).map(|index| {
            let ran_fixed_simulation = index % 8 == 7;
            FrameTiming {
                process_frame: index,
                wall_ms: if ran_fixed_simulation { 38.0 } else { 2.0 },
                measurements: FrameMeasurements {
                    update: Some(UpdateTiming {
                        milliseconds: if ran_fixed_simulation { 35.0 } else { 0.1 },
                        fixed_steps: if ran_fixed_simulation { 2 } else { 0 },
                    }),
                    delivery: Some(DeliveryTiming {
                        milliseconds: 2.0,
                        queue_wait_usec: 1800,
                    }),
                },
            }
        });
        // Interleave phases so the overall slow list must combine retained details.
        let mut capture = FrameCapture::default();
        let loading = capture.phase_index(&BenchmarkPhaseKey::from_lifecycle_phase_name("Loading"));
        let playing = capture.phase_index(&BenchmarkPhaseKey::from_lifecycle_phase_name("Playing"));
        for frame in frames {
            let phase = if frame.process_frame < 40 {
                loading
            } else {
                playing
            };
            capture.record(phase, frame);
        }
        // An opened phase without a completed frame cannot add a row.
        capture.phase_index(&BenchmarkPhaseKey::from_lifecycle_phase_name(
            "Initialization",
        ));
        let phases = build_phase_report_list(&[], &capture);
        assert_eq!(phases.len(), 2);
        for phase in phases {
            let frames = &phase.gameplay_state_report_list[0].aggregate.frames;
            assert_eq!(frames.all.count, 40);
            assert_eq!(frames.all.over_budget[0], 5);
        }

        let report = capture.report();
        assert_eq!(report.all.over_budget[..2], [10, 10]);
        assert_eq!(report.all.summary.p95_ms, 38.0);
        assert_eq!(report.with_fixed_simulation.count, 10);
        assert_eq!(report.without_fixed_simulation.count, 70);
        assert_eq!(report.without_fixed_simulation.summary.p99_ms, 2.0);
        assert_eq!(report.fixed_update_summary.p95_ms, 35.0);
        let slowest = &report.slowest_frame_list[0];
        assert_eq!(report.slowest_frame_list.len(), 10);
        assert_eq!(slowest.process_frame, 7);
        assert_eq!(slowest.measurements.update.unwrap().fixed_steps, 2);
        assert_eq!(slowest.measurements.delivery.unwrap().queue_wait_usec, 1800);
    }

    #[test]
    fn missing_bevy_sample_still_counts_as_a_slow_frame() {
        let mut capture = FrameCapture::default();
        let phase = capture.phase_index(&BenchmarkPhaseKey::from_lifecycle_phase_name("Playing"));
        capture.record(
            phase,
            FrameTiming {
                process_frame: 1,
                wall_ms: 60.0,
                measurements: FrameMeasurements::default(),
            },
        );
        let report = capture.report();
        assert_eq!(report.all.over_budget[2], 1);
        assert_eq!(report.without_observed_update, 1);
        assert_eq!(report.without_fixed_simulation.count, 0);
        assert_eq!(report.fixed_update_count, 0);
    }

    #[test]
    fn nested_delivery_details_remain_visible_without_increasing_the_total() {
        // The two inner operations occupy the same ten milliseconds as delivery.
        let sample_list = vec![
            sample("delivery", 10.0, false),
            sample("read values", 3.0, true),
            sample("apply values", 7.0, true),
        ];
        let report = build_aggregate_report(PhaseSamples {
            systems: sample_list.iter().collect(),
            frames: Vec::new(),
        });
        assert_eq!(report.cpu_time_total_ms, 10.0);
        assert_eq!(report.system_stat_list.len(), 3);
        for row in &report.system_stat_list {
            let independent = row.name == "delivery";
            assert_eq!(row.included_in_cpu_total, independent);
            assert_eq!(
                row.share_of_total_percent,
                if independent { 100.0 } else { 0.0 }
            );
        }
    }

    #[test]
    fn phase_totals_keep_independent_work_and_exclude_its_details() {
        // Collection and later delivery are separate work; reads belong to delivery.
        let sample_list = vec![
            sample("collection", 2.0, false),
            sample("delivery", 10.0, false),
            sample("read values", 3.0, true),
            sample("apply values", 7.0, true),
        ];
        let report_list = build_phase_report_list(&sample_list, &FrameCapture::default());
        assert_eq!(report_list.len(), 1);
        assert_eq!(
            report_list[0].gameplay_state_report_list[0]
                .aggregate
                .cpu_time_total_ms,
            12.0
        );
    }

    #[test]
    fn work_without_a_gameplay_state_is_not_hidden_by_named_states() {
        let mut initial = sample("before state assignment", 2.0, false);
        initial.phase_key.gameplay_phase_name = None;
        let report_list = build_phase_report_list(
            &[initial, sample("delivery", 10.0, false)],
            &FrameCapture::default(),
        );
        let phase = &report_list[0];
        let visible_total: f64 = phase
            .gameplay_state_report_list
            .iter()
            .map(|state| state.aggregate.cpu_time_total_ms)
            .sum();
        assert_eq!(visible_total, 12.0);
        assert!(
            phase
                .gameplay_state_report_list
                .iter()
                .any(|state| state.phase_name == "Unassigned")
        );
    }
}
