//! The code that collects system timings for each Bevy app.

mod subscriber;
use subscriber::TimingSubscriber;

use super::measurement_gate::{collecting, enable_collection};
observe! { use super::startup::{detail, marker, system}; }
use std::collections::HashMap;
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::{Duration, Instant};

use dashmap::DashMap;
use once_cell::sync::Lazy;
use std::{fmt::Debug, mem::take};
use tracing::field::{Field, Visit};
use tracing::{Id, Subscriber, span::Attributes, subscriber::set_global_default};
use tracing_subscriber::{
    layer::{Context, Layer},
    registry::LookupSpan,
};

#[derive(Clone, Copy, Debug, Default)]
struct SpanInfo {
    /// True if this span represents an individual system execution.
    is_system: bool,
    /// True when this is a part of a system already measured elsewhere.
    is_detail: bool,
    /// True if this span represents a schedule execution.
    is_schedule: bool,
}

#[derive(Default)]
struct KindVisitor {
    name: Option<String>,
}

struct SystemSpan {
    name: String,
    info: SpanInfo,
    started: Option<(Instant, AppScopeId)>,
    row: Option<RowIndex>,
}

impl Visit for KindVisitor {
    fn record_str(&mut self, field: &Field, value: &str) {
        if field.name() == "name" {
            self.name = Some(value.to_string());
        }
    }

    fn record_debug(&mut self, field: &Field, value: &dyn Debug) {
        if field.name() == "name" {
            self.name = Some(format!("{value:?}"));
        }
    }
}

/// Timings collected for one Bevy schedule or system.
#[derive(Debug, Clone, Default)]
pub struct SystemMetrics {
    /// How long the most recent run took (seconds).
    pub last: f64,
    /// Total accumulated time (seconds).
    pub total: f64,
    /// Maximum observed execution time (seconds).
    pub max: f64,
    /// Number of times the item has run.
    pub calls: u64,

    /// Recent averages (seconds). Newer samples affect these more than older ones.
    pub ewma_1s: f64,
    pub ewma_5s: f64,
    pub ewma_30s: f64,

    /// Timestamp of the last sample update.
    pub last_seen: Option<Instant>,
}

/// Timings in a form that a UI can display.
#[derive(Debug, Clone)]
pub struct SystemMetricsEntry {
    pub name: String,
    pub last: f64,
    pub avg: f64,
    pub max: f64,
    pub calls: u64,

    /// Recent averages (seconds)
    pub avg_1s: f64,
    pub avg_5s: f64,
    pub avg_30s: f64,

    /// True if this entry represents a system.
    pub is_system: bool,
    /// True if this entry represents a schedule.
    pub is_schedule: bool,
}

/// Identifies the timings that belong to one Bevy app in a Godot scene.
pub type AppScopeId = u64;

/// Use when a feature batches many small timings into its existing metric.
pub fn measurements_enabled() -> bool {
    collecting()
}

pub struct MeasurementTimer(Option<Instant>);

impl MeasurementTimer {
    #[inline]
    pub fn start() -> Self {
        Self(measurements_enabled().then(Instant::now))
    }
    #[inline]
    pub fn elapsed(&self) -> Duration {
        self.0.map(|start| start.elapsed()).unwrap_or_default()
    }
}

/// Times a synchronous step inside a Bevy update. Runs the work once in every build.
#[inline]
pub fn measure_work<T>(_name: &'static str, work: impl FnOnce() -> T) -> T {
    observe! {
        if collecting() {
            return measure_for_scope(CURRENT_APP_SCOPE_ID.load(Ordering::Relaxed), _name, work);
        }
    }
    work()
}

observe! {
    pub(super) fn measure_for_scope<T>(id: AppScopeId, name: &str, work: impl FnOnce() -> T) -> T {
        if !collecting() {
            return work();
        }
        let start = Instant::now();
        let result = work();
        let end = Instant::now();
        detail(id, name, start, end);
        let info = SpanInfo {
            is_system: true,
            is_detail: true,
            is_schedule: false,
        };
        record_system_duration(id, name, info, (end - start).as_secs_f64(), end);
        result
    }
}
/// Timings recorded when there is no active Godot-hosted Bevy app.
pub const GLOBAL_APP_SCOPE_ID: AppScopeId = 0;

static NEXT_APP_SCOPE_ID: AtomicU64 = AtomicU64::new(1);
static CURRENT_APP_SCOPE_ID: AtomicU64 = AtomicU64::new(GLOBAL_APP_SCOPE_ID);

// A sample updates both the live display and the recording. Keep them together
// so a worker takes one lock and borrows the labels already stored for this app.
#[derive(Default)]
struct AppTimings {
    generation: Generation,
    indices: HashMap<String, usize>,
    metrics: Vec<TimingRow>,
    clock: Option<BenchmarkCaptureClock>,
    phase: Option<BenchmarkPhaseKey>,
    phases: Vec<BenchmarkPhaseKey>,
    phase_index: Option<usize>,
}

// The same span can run in another app or after its timing table was cleared.
// A new table gets a new identity so a cached row never needs a string comparison.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
struct Generation(u64);

impl Default for Generation {
    fn default() -> Self {
        static NEXT: AtomicU64 = AtomicU64::new(1);
        Self(NEXT.fetch_add(1, Ordering::Relaxed))
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
struct RowIndex {
    generation: Generation,
    index: usize,
}

#[derive(Default)]
struct TimingRow {
    name: String,
    live: SystemMetrics,
    kind: SpanInfo,
    // Use the short phase index while recording. Expand the labels only for the report.
    samples: Vec<(SpanInfo, Vec<BenchmarkInvocationSample>)>,
}

impl AppTimings {
    fn row_index(&mut self, name: &str, previous: Option<RowIndex>) -> usize {
        if let Some(row) = previous
            && row.generation == self.generation
        {
            return row.index;
        }
        if let Some(&index) = self.indices.get(name) {
            return index;
        }
        let index = self.metrics.len();
        self.metrics.push(TimingRow {
            name: name.to_owned(),
            ..Default::default()
        });
        self.indices.insert(name.to_owned(), index);
        index
    }

    fn set_phase(&mut self, phase: Option<BenchmarkPhaseKey>) {
        self.phase = phase;
        self.phase_index = None;
    }

    fn set_gameplay(&mut self, name: Option<String>) {
        if self.phase.is_none() && name.is_none() {
            return;
        }
        self.phase
            .get_or_insert_with(BenchmarkPhaseKey::unassigned)
            .gameplay_phase_name = name;
        self.phase_index = None;
    }

    fn reset_capture(&mut self) {
        self.set_phase(None);
        self.phases.clear();
        for row in &mut self.metrics {
            row.samples.clear();
        }
    }

    fn current_phase(&mut self) -> usize {
        if let Some(index) = self.phase_index {
            return index;
        }
        let label = self
            .phase
            .clone()
            .unwrap_or_else(BenchmarkPhaseKey::unassigned);
        let index = self
            .phases
            .iter()
            .position(|p| *p == label)
            .unwrap_or_else(|| {
                self.phases.push(label);
                self.phases.len() - 1
            });
        self.phase_index = Some(index);
        index
    }
}

static TIMINGS: Lazy<DashMap<AppScopeId, AppTimings>> = Lazy::new(DashMap::new);

const UNASSIGNED_BENCHMARK_PHASE_NAME: &str = "Unassigned";

/// Adds one timing measured by game code to the active Bevy app.
///
/// When no Bevy app is active, the timing goes into the global timing list.
/// Use this when a small piece of work runs many times. Measure those calls in
/// your code, add one combined result here, and avoid making the measurement
/// noticeably change the work being measured.
pub fn record_system_duration_for_current_scope(name: &str, duration: Duration) {
    if !collecting() {
        return;
    }
    let scope_id = CURRENT_APP_SCOPE_ID.load(Ordering::Relaxed);
    record_system_duration(
        scope_id,
        name,
        SpanInfo {
            is_system: true,
            is_detail: false,
            is_schedule: false,
        },
        duration.as_secs_f64(),
        Instant::now(),
    );
}

/// Adds a timing detail that is already included in a surrounding system.
///
/// Benchmark reports keep this row for inspection, but do not add it to the
/// measured work total. Use it for work already timed by a surrounding Bevy
/// system or Godot delivery call. Independent work uses the system recorder.
pub fn record_detail_duration_for_current_scope(name: &str, duration: Duration) {
    if !collecting() {
        return;
    }
    let scope_id = CURRENT_APP_SCOPE_ID.load(Ordering::Relaxed);
    record_system_duration(
        scope_id,
        name,
        SpanInfo {
            is_system: true,
            is_detail: true,
            is_schedule: false,
        },
        duration.as_secs_f64(),
        Instant::now(),
    );
}

/// One timing sample captured while a benchmark recording is active.
#[derive(Debug, Clone)]
pub struct BenchmarkInvocationSample {
    pub at_seconds: f64,
    pub duration_seconds: f64,
}

/// Labels a benchmark sample with the current bridge step and optional game step.
#[derive(Debug, Clone, Eq, PartialEq, Hash)]
pub struct BenchmarkPhaseKey {
    pub lifecycle_phase_name: String,
    pub gameplay_phase_name: Option<String>,
}

impl BenchmarkPhaseKey {
    /// Creates labels with only the current bridge step.
    pub fn from_lifecycle_phase_name(phase_name: impl Into<String>) -> Self {
        Self {
            lifecycle_phase_name: phase_name.into(),
            gameplay_phase_name: None,
        }
    }

    fn unassigned() -> Self {
        Self::from_lifecycle_phase_name(UNASSIGNED_BENCHMARK_PHASE_NAME)
    }
}

#[derive(Debug, Clone)]
struct BenchmarkCaptureClock {
    last_at: Instant,
    elapsed_seconds: f64,
    time_scale: f64,
}

/// Captured timing samples for one system within one benchmark phase.
#[derive(Debug, Clone)]
pub struct BenchmarkSystemSamples {
    pub phase_key: BenchmarkPhaseKey,
    pub name: String,
    pub is_system: bool,
    /// True when this timing is included in another system's full duration.
    pub is_detail: bool,
    pub sample_list: Vec<BenchmarkInvocationSample>,
}

/// Creates a new timing group for a Bevy app hosted by Godot.
pub fn allocate_app_scope_id() -> AppScopeId {
    NEXT_APP_SCOPE_ID.fetch_add(1, Ordering::Relaxed)
}

/// Removes every timing collected for one Bevy app.
///
/// Call this when the app's world is dropped. If the same Godot node later
/// creates a new world, its performance view starts with only the new run.
pub fn clear_metrics_for_scope(scope_id: AppScopeId) {
    TIMINGS.remove(&scope_id);
}

/// Restores the previously active global timing group when dropped.
pub struct AppScopeGuard {
    prev_scope_id: AppScopeId,
}

impl Drop for AppScopeGuard {
    fn drop(&mut self) {
        CURRENT_APP_SCOPE_ID.store(self.prev_scope_id, Ordering::Relaxed);
    }
}

/// Makes one timing group active for all recorded timings until the returned
/// value is dropped. Do not overlap these guards from different threads.
pub fn enter_app_scope(scope_id: AppScopeId) -> AppScopeGuard {
    let prev_scope_id = CURRENT_APP_SCOPE_ID.swap(scope_id, Ordering::Relaxed);
    AppScopeGuard { prev_scope_id }
}

/// Removes older samples and starts recording a benchmark for one Bevy app.
pub fn begin_benchmark_capture_for_scope(scope_id: AppScopeId, time_scale: f64) {
    let mut app = TIMINGS.entry(scope_id).or_default();
    app.reset_capture();
    app.clock = Some(BenchmarkCaptureClock {
        last_at: Instant::now(),
        elapsed_seconds: 0.0,
        time_scale: BenchmarkCaptureClock::scale(time_scale),
    });
}

/// Labels new benchmark samples with the current bridge step.
pub fn set_benchmark_capture_phase_for_current_scope(phase_name: impl Into<String>) {
    if !collecting() {
        return;
    }
    let phase_name = phase_name.into();
    observe! { marker(CURRENT_APP_SCOPE_ID.load(Ordering::Relaxed), &phase_name); }
    let scope_id = CURRENT_APP_SCOPE_ID.load(Ordering::Relaxed);
    set_benchmark_capture_phase_for_scope(scope_id, phase_name);
}

/// Labels new benchmark samples for one Bevy app with the current bridge step.
pub fn set_benchmark_capture_phase_for_scope(scope_id: AppScopeId, phase_name: impl Into<String>) {
    if !collecting() {
        return;
    }
    let mut app = TIMINGS.entry(scope_id).or_default();
    app.set_phase(Some(BenchmarkPhaseKey::from_lifecycle_phase_name(
        phase_name,
    )));
}

/// Labels new benchmark samples with the current game step.
pub fn set_benchmark_capture_gameplay_phase_for_current_scope(phase_name: impl Into<String>) {
    if !collecting() {
        return;
    }
    let scope_id = CURRENT_APP_SCOPE_ID.load(Ordering::Relaxed);
    set_benchmark_capture_gameplay_phase_for_scope(scope_id, phase_name);
}

/// Labels new benchmark samples for one Bevy app with the current game step.
pub fn set_benchmark_capture_gameplay_phase_for_scope(
    scope_id: AppScopeId,
    phase_name: impl Into<String>,
) {
    let mut app = TIMINGS.entry(scope_id).or_default();
    app.set_gameplay(Some(phase_name.into()));
}

/// Removes the game-step label from new benchmark samples.
pub fn clear_benchmark_capture_gameplay_phase_for_current_scope() {
    if !collecting() {
        return;
    }
    let scope_id = CURRENT_APP_SCOPE_ID.load(Ordering::Relaxed);
    clear_benchmark_capture_gameplay_phase_for_scope(scope_id);
}

/// Removes the game-step label from new samples for one Bevy app.
pub fn clear_benchmark_capture_gameplay_phase_for_scope(scope_id: AppScopeId) {
    if let Some(mut app) = TIMINGS.get_mut(&scope_id) {
        app.set_gameplay(None);
    }
}

/// Changes the elapsed-time scale used while recording one Bevy app.
pub fn set_benchmark_capture_time_scale_for_scope(scope_id: AppScopeId, time_scale: f64) {
    let Some(mut app) = TIMINGS.get_mut(&scope_id) else {
        return;
    };
    let Some(clock) = &mut app.clock else {
        return;
    };
    let now = Instant::now();
    clock.advance(now);
    clock.time_scale = BenchmarkCaptureClock::scale(time_scale);
}

/// Returns the labels currently used for one Bevy app's benchmark samples.
pub fn benchmark_capture_phase_key_for_scope(scope_id: AppScopeId) -> Option<BenchmarkPhaseKey> {
    with_benchmark_capture_phase_key(scope_id, Clone::clone)
}

pub(crate) fn with_benchmark_capture_phase_key<T>(
    scope_id: AppScopeId,
    read: impl FnOnce(&BenchmarkPhaseKey) -> T,
) -> Option<T> {
    let app = TIMINGS.get(&scope_id)?;
    app.phase.as_ref().map(read)
}

/// Returns and clears all benchmark samples for one Bevy app.
pub fn drain_benchmark_capture_for_scope(scope_id: AppScopeId) -> Vec<BenchmarkSystemSamples> {
    let Some(mut app) = TIMINGS.get_mut(&scope_id) else {
        return Vec::new();
    };
    app.clock = None;
    app.set_phase(None);
    let phases = take(&mut app.phases);
    let mut rows = Vec::new();
    for row in &mut app.metrics {
        for (phase_key, (info, sample_list)) in phases.iter().zip(row.samples.drain(..)) {
            if sample_list.is_empty() {
                continue;
            }
            rows.push(BenchmarkSystemSamples {
                phase_key: phase_key.clone(),
                name: row.name.clone(),
                is_system: info.is_system,
                is_detail: info.is_detail,
                sample_list,
            });
        }
    }
    rows
}

impl BenchmarkCaptureClock {
    fn advance(&mut self, now: Instant) -> f64 {
        let delta_seconds = now
            .checked_duration_since(self.last_at)
            .map(|duration| duration.as_secs_f64())
            .unwrap_or_default();
        self.elapsed_seconds += delta_seconds * self.time_scale;
        self.last_at = now;
        self.elapsed_seconds
    }

    fn scale(time_scale: f64) -> f64 {
        if time_scale.is_finite() && time_scale > 0.0 {
            time_scale
        } else {
            1.0
        }
    }
}

/// Starts collecting Bevy system timings.
///
/// Call this before creating or running a Bevy [`App`]. Calling it again does
/// nothing.
pub fn init_performance_tracing() {
    if !enable_collection() {
        return;
    }
    static INSTALLED: Lazy<()> = Lazy::new(|| {
        // Reject unrelated spans before Bevy builds their fields, including a formatted
        // system name for every condition check. Other subscribers can still use our public layer.
        let subscriber = TimingSubscriber::default();
        if let Err(err) = set_global_default(subscriber) {
            eprintln!(
                "Failed to install performance tracing layer: {err}. \
                 This usually means a global tracing subscriber was already set \
                 (for example, by Bevy's `bevy_log` feature via `LogPlugin`). \
                 To use this layer, disable `bevy_log` and configure your own \
                 tracing subscriber that includes `SystemPerformanceLayer`."
            );
        }
    });

    Lazy::force(&INSTALLED);
}

/// Returns timings ready for a UI.
///
/// Schedules keep a fixed order. Systems are listed from slowest to fastest,
/// using their most recent run.
pub fn get_grouped_metrics_for_scope(
    scope_id: AppScopeId,
) -> (Vec<SystemMetricsEntry>, Vec<SystemMetricsEntry>) {
    let mut schedules: Vec<SystemMetricsEntry> = Vec::new();
    let mut systems: Vec<SystemMetricsEntry> = Vec::new();

    let Some(app) = TIMINGS.get(&scope_id) else {
        return (schedules, systems);
    };
    for row in &app.metrics {
        let m = &row.live;
        let info = &row.kind;
        let e = SystemMetricsEntry {
            name: row.name.clone(),
            last: m.last,
            avg: if m.calls > 0 {
                m.total / m.calls as f64
            } else {
                0.0
            },
            max: m.max,
            calls: m.calls,
            avg_1s: m.ewma_1s,
            avg_5s: m.ewma_5s,
            avg_30s: m.ewma_30s,
            is_system: info.is_system,
            is_schedule: info.is_schedule,
        };

        if e.is_schedule {
            schedules.push(e);
        } else if e.is_system {
            systems.push(e);
        }
    }

    // Keep schedule order stable-ish here; UI does the final fixed ordering.
    schedules.sort_by(|a, b| a.name.cmp(&b.name));
    systems.sort_by(|a, b| b.last.partial_cmp(&a.last).unwrap());

    (schedules, systems)
}

/// A complete counter sample for the match recorder. Row names are append-only
/// within a table. Copy new names only, and release the lock before calling Godot.
#[derive(Default)]
pub(super) struct CounterSample {
    pub generation: u64,
    pub new_names: Vec<String>,
    pub kinds: Vec<u8>,
    pub calls: Vec<i64>,
    pub total_ms: Vec<f64>,
    pub recent_ms: [Vec<f64>; 3],
}

pub(super) fn sample_counters(scope: AppScopeId, generation: u64, known: usize) -> CounterSample {
    let Some(app) = TIMINGS.get(&scope) else {
        return CounterSample::default();
    };
    let count = app.metrics.len();
    let mut sample = CounterSample {
        generation: app.generation.0,
        kinds: Vec::with_capacity(count),
        calls: Vec::with_capacity(count),
        total_ms: Vec::with_capacity(count),
        recent_ms: [Vec::with_capacity(count), Vec::with_capacity(count), Vec::with_capacity(count)],
        ..CounterSample::default()
    };
    let first = if generation == sample.generation { known } else { 0 };
    sample.new_names.extend(app.metrics[first..].iter().map(|row| row.name.clone()));
    for row in &app.metrics {
        let m = &row.live;
        // Match the UI's system and schedule filters. Keep indices stable even
        // for an unclassified span, which the reader will skip.
        sample.kinds.push(if row.kind.is_system { 1 } else if row.kind.is_schedule { 2 } else { 0 });
        sample.calls.push(m.calls.min(i64::MAX as u64) as i64);
        sample.total_ms.push(m.total * 1000.0);
        sample.recent_ms[0].push(m.ewma_1s * 1000.0);
        sample.recent_ms[1].push(m.ewma_5s * 1000.0);
        sample.recent_ms[2].push(m.ewma_30s * 1000.0);
    }
    sample
}

/// Returns timings not linked to a Godot-hosted Bevy app.
pub fn get_sorted_metrics() -> Vec<SystemMetricsEntry> {
    get_sorted_metrics_for_scope(GLOBAL_APP_SCOPE_ID)
}

/// Returns one Bevy app's timings, with schedules before systems.
pub fn get_sorted_metrics_for_scope(scope_id: AppScopeId) -> Vec<SystemMetricsEntry> {
    let (mut schedules, mut systems) = get_grouped_metrics_for_scope(scope_id);
    schedules.append(&mut systems);
    schedules
}

/// Internal tracing hook that records Bevy system timings.
///
/// It keeps timings for systems and schedules, using their recorded names. It
/// ignores everything else, including Bevy's internal scheduler helpers: those
/// helpers do not identify a useful piece of game code to improve.
pub struct SystemPerformanceLayer;

impl SystemPerformanceLayer {
    #[inline]
    fn ewma_update(prev: f64, sample: f64, dt: f64, tau: f64) -> f64 {
        let alpha = 1.0 - (-dt / tau).exp();
        prev + alpha * (sample - prev)
    }

    #[inline]
    fn update_ewmas(metrics: &mut SystemMetrics, sample: f64, now: Instant) {
        let Some(last_seen) = metrics.last_seen else {
            metrics.ewma_1s = sample;
            metrics.ewma_5s = sample;
            metrics.ewma_30s = sample;
            metrics.last_seen = Some(now);
            return;
        };

        let dt = (now - last_seen).as_secs_f64().max(0.0);
        metrics.ewma_1s = Self::ewma_update(metrics.ewma_1s, sample, dt, 1.0);
        metrics.ewma_5s = Self::ewma_update(metrics.ewma_5s, sample, dt, 5.0);
        metrics.ewma_30s = Self::ewma_update(metrics.ewma_30s, sample, dt, 30.0);
        metrics.last_seen = Some(now);
    }

    /// Returns whether this is a Bevy scheduler helper, not a useful system to show.
    #[inline]
    fn is_internal_schedule_facilitator_system(name: &str) -> bool {
        // Known schedule labels (if a "system" is named exactly like a schedule, ignore it).
        const SCHEDULE_LABELS: &[&str] = &[
            "Main",
            "PreStartup",
            "Startup",
            "PostStartup",
            "First",
            "PreUpdate",
            "RunFixedMainLoop",
            "FixedMain",
            "FixedFirst",
            "FixedPreUpdate",
            "FixedUpdate",
            "FixedPostUpdate",
            "FixedLast",
            "Update",
            "SpawnScene",
            "PostUpdate",
            "Last",
            // Optional / feature-dependent, but harmless:
            "StateTransition",
        ];
        if SCHEDULE_LABELS.iter().any(|s| *s == name) {
            return true;
        }

        // Exact matches or obvious suffixes. These are Bevy’s schedule runner systems.
        // (They often appear in traces as “systems” but aren’t where you optimize.)
        const EXACT: &[&str] = &["Main::run_main", "FixedMain::run_fixed_main"];
        if EXACT.iter().any(|s| *s == name) {
            return true;
        }

        // Substring matches for common patterns
        // (names may be fully qualified paths depending on Bevy version/features)
        if name.contains("::run_main") {
            return true;
        }
        if name.contains("::run_fixed_main") {
            return true;
        }
        if name.contains("RunFixedMainLoop") && name.contains("run") {
            return true;
        }

        false
    }
}

fn record_system_duration(
    scope_id: AppScopeId,
    key: &str,
    info: SpanInfo,
    elapsed: f64,
    now: Instant,
) {
    record_sample(scope_id, key, info, elapsed, now, None);
}

fn record_sample(
    scope_id: AppScopeId,
    key: &str,
    info: SpanInfo,
    elapsed: f64,
    now: Instant,
    previous: Option<RowIndex>,
) -> RowIndex {
    let mut app = TIMINGS
        .get_mut(&scope_id)
        .unwrap_or_else(|| TIMINGS.entry(scope_id).or_default());
    let recording = if let Some(clock) = &mut app.clock {
        let at_seconds = clock.advance(now);
        Some((app.current_phase(), at_seconds))
    } else {
        None
    };
    let index = app.row_index(key, previous);
    let row = &mut app.metrics[index];
    row.kind = info;
    let metrics = &mut row.live;
    metrics.last = elapsed;
    metrics.total += elapsed;
    metrics.calls += 1;
    metrics.max = metrics.max.max(elapsed);

    SystemPerformanceLayer::update_ewmas(metrics, elapsed, now);

    if let Some((index, at_seconds)) = recording {
        if row.samples.len() <= index {
            row.samples.resize_with(index + 1, Default::default);
        }
        let (kind, list) = &mut row.samples[index];
        *kind = info;
        list.push(BenchmarkInvocationSample {
            at_seconds,
            duration_seconds: elapsed,
        });
    }
    RowIndex {
        generation: app.generation,
        index,
    }
}

impl<S> Layer<S> for SystemPerformanceLayer
where
    S: Subscriber + for<'a> LookupSpan<'a>,
{
    fn on_new_span(&self, attrs: &Attributes<'_>, id: &Id, ctx: Context<'_, S>) {
        let Some(span) = ctx.span(id) else {
            return;
        };

        if let Some(timer) = classify(attrs) {
            span.extensions_mut().insert(timer);
        }
    }

    fn on_enter(&self, id: &Id, ctx: Context<'_, S>) {
        if let Some(span) = ctx.span(id)
            && let Some(timer) = span.extensions_mut().get_mut::<SystemSpan>()
        {
            timer.started = Some((Instant::now(), CURRENT_APP_SCOPE_ID.load(Ordering::Relaxed)));
        }
    }

    fn on_exit(&self, id: &Id, ctx: Context<'_, S>) {
        let Some(span) = ctx.span(id) else {
            return;
        };
        let mut ext = span.extensions_mut();
        let Some(timer) = ext.get_mut::<SystemSpan>() else {
            return;
        };
        let Some((start, scope_id)) = timer.started.take() else {
            return;
        };
        timer.finish(start, scope_id, Instant::now());
    }
}

impl SystemSpan {
    fn finish(&mut self, start: Instant, scope_id: AppScopeId, now: Instant) {
        observe! { system(scope_id, &self.name, start, now, self.info.is_system); }
        self.row = Some(record_sample(
            scope_id,
            &self.name,
            self.info,
            (now - start).as_secs_f64(),
            now,
            self.row,
        ));
    }
}

fn classify(attrs: &Attributes<'_>) -> Option<SystemSpan> {
    let is_system = attrs.metadata().name() == "system";
    let is_schedule = attrs.metadata().name() == "schedule";
    if !is_system && !is_schedule {
        return None;
    }
    let mut visitor = KindVisitor::default();
    attrs.record(&mut visitor);
    let name = visitor.name?;
    if is_system && SystemPerformanceLayer::is_internal_schedule_facilitator_system(&name) {
        return None;
    }
    Some(SystemSpan {
        name,
        info: SpanInfo {
            is_system,
            is_schedule,
            is_detail: false,
        },
        started: None,
        row: None,
    })
}

#[cfg(test)]
mod tests;
