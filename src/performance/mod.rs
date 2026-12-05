//! Tools for measuring how long Bevy systems take to run.
//!
//! Turn on Bevy's `trace` feature, then call [`init_performance_tracing`] before
//! creating the Bevy app. The bridge records timings for Bevy's own systems,
//! your systems, and systems added by plugins. Godot can read the results to
//! show them in a debug panel or overlay.
//!
//! These tools collect numbers only. Your game decides which timings are good
//! enough.
//!
//! Benchmarks measure complete Godot loop intervals. When the measured Bevy app
//! ran during an interval, the report shows whether that update ran any fixed
//! simulation steps. The cost of the whole update is timed once, even when it
//! runs several steps. Report readers can compare frame stalls with Bevy costs.
//!
//! A report's `cpu_time_total_ms` sums recorded independent work, not every CPU
//! task in the process. Use the detail recorder for work already included in
//! another timer. Details remain visible with `included_in_cpu_total: false`;
//! never add them to their surrounding timer again.

pub(crate) mod frame_measurements;
mod measurement_gate;
pub(crate) mod update_snapshot;
observe! { pub(crate) mod update_history; }
pub(crate) use measurement_gate::{allowed, requested};
observe! {
    pub(crate) mod startup;
    mod memory;
    mod startup_summary;
}
mod benchmark;
mod benchmark_frames;
mod benchmark_output_handlers;
pub mod dto;
pub mod layer;
mod metric_summary;
mod ui;
mod work_counts;

pub use layer::init_performance_tracing;
pub use work_counts::{WorkCounter, WorkCounts};
