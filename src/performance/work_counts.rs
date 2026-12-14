//! Features name the work they do. Reports read counts for the same window as the timings.
use bevy::prelude::Resource;
use godot::builtin::{Array, VarDictionary};
use godot::obj::Gd;
use godot::prelude::{GodotClass, godot_api};
use std::collections::BTreeMap;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex, PoisonError};

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Source {
    Rust,
    Godot,
}

impl Source {
    fn label(self) -> &'static str {
        match self {
            Self::Rust => "rust",
            Self::Godot => "godot",
        }
    }
}

#[derive(Clone, PartialEq, Eq, PartialOrd, Ord)]
struct WorkKey {
    feature: String,
    operation: String,
    source: Source,
}

/// A named count shared by every caller that registers the same work in one app.
#[derive(Clone)]
pub struct WorkCounter(Arc<AtomicU64>);

impl WorkCounter {
    /// Record a batch after the work it represents is known.
    pub fn add(&self, count: u64) {
        self.0.fetch_add(count, Ordering::Relaxed);
    }
}

#[derive(Clone, Default, Resource)]
pub struct WorkCounts {
    totals: Arc<Mutex<BTreeMap<WorkKey, WorkCounter>>>,
}

impl WorkCounts {
    /// Register the count once during feature setup and keep the returned handle.
    pub fn rust_counter(&self, feature: &str, operation: &str) -> WorkCounter {
        self.counter(feature, operation, Source::Rust)
    }

    pub(crate) fn godot_counter(&self, feature: &str, operation: &str) -> WorkCounter {
        self.counter(feature, operation, Source::Godot)
    }

    fn counter(&self, feature: &str, operation: &str, source: Source) -> WorkCounter {
        let key = WorkKey {
            feature: feature.to_owned(),
            operation: operation.to_owned(),
            source,
        };
        let mut totals = self.totals.lock().unwrap_or_else(PoisonError::into_inner);
        totals
            .entry(key)
            .or_insert_with(|| WorkCounter(Arc::new(AtomicU64::new(0))))
            .clone()
    }

    pub(crate) fn window(&self) -> WorkWindow {
        WorkWindow {
            counts: self.clone(),
            start: self.snapshot(),
        }
    }

    fn snapshot(&self) -> BTreeMap<WorkKey, u64> {
        self.totals
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .iter()
            .map(|(key, count)| (key.clone(), count.0.load(Ordering::Relaxed)))
            .collect()
    }
}

pub(crate) struct WorkWindow {
    counts: WorkCounts,
    start: BTreeMap<WorkKey, u64>,
}

pub(crate) struct WorkRow {
    pub feature: String,
    pub operation: String,
    pub source: &'static str,
    pub count: u64,
}

impl WorkWindow {
    pub fn rows(&self) -> Vec<WorkRow> {
        let totals = self
            .counts
            .totals
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        // Counters can be registered during a window, but never removed.
        // Walk the sorted starting keys once instead of copying the totals map.
        let mut start = self.start.iter().peekable();
        totals
            .iter()
            .map(|(key, counter)| {
                let captured = start
                    .next_if(|(start_key, _)| *start_key == key)
                    .map_or(0, |(_, count)| *count);
                WorkRow {
                    feature: key.feature.clone(),
                    operation: key.operation.clone(),
                    source: key.source.label(),
                    count: counter.0.load(Ordering::Relaxed).wrapping_sub(captured),
                }
            })
            .collect()
    }
}

/// A Godot feature keeps this handle so each update only adds to the count.
#[derive(GodotClass)]
#[class(no_init, base = RefCounted)]
pub(crate) struct PerformanceWorkCounter {
    counter: WorkCounter,
}

impl PerformanceWorkCounter {
    pub fn new(counter: WorkCounter) -> Gd<Self> {
        Gd::from_object(Self { counter })
    }
}

#[godot_api]
impl PerformanceWorkCounter {
    #[func]
    fn add(&self, count: i64) {
        if let Ok(count) = u64::try_from(count) {
            self.counter.add(count);
        }
    }
}

/// An independent baseline for a report or playtest window.
#[derive(GodotClass)]
#[class(no_init, base = RefCounted)]
pub(crate) struct PerformanceWorkWindow {
    window: WorkWindow,
}

impl PerformanceWorkWindow {
    pub fn new(window: WorkWindow) -> Gd<Self> {
        Gd::from_object(Self { window })
    }
}

#[godot_api]
impl PerformanceWorkWindow {
    #[func]
    fn rows(&self) -> Array<VarDictionary> {
        self.window
            .rows()
            .into_iter()
            .map(|count| {
                let mut row = VarDictionary::new();
                row.set("feature", count.feature);
                row.set("operation", count.operation);
                row.set("source", count.source);
                row.set("count", i64::try_from(count.count).unwrap_or(i64::MAX));
                row
            })
            .collect()
    }
}

#[cfg(test)]
mod tests {
    use super::WorkCounts;

    #[test]
    fn reports_window_deltas_for_both_sides_and_counters_registered_during_capture() {
        let counts = WorkCounts::default();
        let rust = counts.rust_counter("health", "updates");
        rust.add(10);
        let window = counts.window();
        let godot = counts.godot_counter("health", "updates");
        counts.rust_counter("health", "updates").add(3);
        godot.add(8);
        let other_match = WorkCounts::default();
        other_match.rust_counter("health", "updates").add(20);
        let rows = window.rows();
        assert_eq!(rows.len(), 2);
        assert_eq!((rows[0].source, rows[0].count), ("rust", 3));
        assert_eq!((rows[1].source, rows[1].count), ("godot", 8));
        assert_eq!(counts.window().rows()[0].count, 0);
    }

    #[test]
    fn report_keeps_order_and_start_values_when_counters_arrive_between_saved_keys() {
        let counts = WorkCounts::default();
        let middle = counts.rust_counter("b", "updates");
        middle.add(7);
        let last = counts.rust_counter("d", "updates");
        last.add(9);
        let window = counts.window();

        counts.rust_counter("a", "updates").add(1);
        middle.add(2);
        counts.rust_counter("c", "updates").add(3);
        last.add(4);

        let rows: Vec<_> = window
            .rows()
            .into_iter()
            .map(|row| (row.feature, row.count))
            .collect();
        assert_eq!(
            rows,
            [
                ("a".into(), 1),
                ("b".into(), 2),
                ("c".into(), 3),
                ("d".into(), 4)
            ]
        );
    }
}
