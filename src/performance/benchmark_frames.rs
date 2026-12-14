//! Keep exact frame durations and full details for the slowest frames in each phase.
use super::frame_measurements::FrameMeasurements;
use super::layer::BenchmarkPhaseKey;
use super::metric_summary::MetricSummary;
use std::collections::HashMap;

const SLOWEST_FRAME_COUNT: usize = 10;
pub(crate) const FRAME_BUDGET_LIST: [(&str, f64); 4] = [
    ("over_16_67_ms", 16.67),
    ("over_33_33_ms", 33.33),
    ("over_50_ms", 50.0),
    ("over_100_ms", 100.0),
];

#[derive(Clone, Copy)]
pub(crate) struct FrameTiming {
    pub(crate) process_frame: u64,
    pub(crate) wall_ms: f64,
    pub(crate) measurements: FrameMeasurements,
}

#[derive(Default)]
pub(super) struct FrameCapture {
    phase_index_map: HashMap<BenchmarkPhaseKey, usize>,
    phase_list: Vec<FrameSamples>,
}

impl FrameCapture {
    pub fn phase_index(&mut self, phase: &BenchmarkPhaseKey) -> usize {
        if let Some(&index) = self.phase_index_map.get(phase) {
            return index;
        }
        let index = self.phase_list.len();
        self.phase_index_map.insert(phase.clone(), index);
        self.phase_list.push(FrameSamples::default());
        index
    }

    pub fn record(&mut self, phase_index: usize, frame: FrameTiming) {
        self.phase_list[phase_index].record(frame);
    }

    pub fn report(&self) -> BenchmarkFrameReport {
        BenchmarkFrameReport::from_groups(self.phase_list.iter())
    }

    pub fn phase_samples(&self) -> impl Iterator<Item = (&BenchmarkPhaseKey, &FrameSamples)> {
        self.phase_index_map.iter().filter_map(|(phase, &index)| {
            let samples = &self.phase_list[index];
            (!samples.slowest_frames.is_empty()).then_some((phase, samples))
        })
    }
}

#[derive(Default)]
pub(super) struct FrameSamples {
    stepped_frame_ms: Vec<f64>,
    other_frame_ms: Vec<f64>,
    unobserved_frame_ms: Vec<f64>,
    stepped_update_ms: Vec<f64>,
    slowest_frames: Vec<FrameTiming>,
}

impl FrameSamples {
    fn record(&mut self, frame: FrameTiming) {
        match frame.measurements.update {
            Some(update) if update.fixed_steps > 0 => {
                self.stepped_frame_ms.push(frame.wall_ms);
                self.stepped_update_ms.push(update.milliseconds);
            }
            Some(_) => self.other_frame_ms.push(frame.wall_ms),
            None => self.unobserved_frame_ms.push(frame.wall_ms),
        }
        retain_slow_frame(&mut self.slowest_frames, frame);
    }
}

fn retain_slow_frame(frames: &mut Vec<FrameTiming>, frame: FrameTiming) {
    // When timings tie, prefer the earlier frame so combining phases gives the same answer.
    let index = frames.partition_point(|current| {
        current.wall_ms > frame.wall_ms
            || (current.wall_ms == frame.wall_ms && current.process_frame < frame.process_frame)
    });
    if index < SLOWEST_FRAME_COUNT {
        frames.insert(index, frame);
        frames.truncate(SLOWEST_FRAME_COUNT);
    }
}

pub(crate) struct FramePacing {
    pub(crate) count: usize,
    pub(crate) summary: MetricSummary,
    pub(crate) over_budget: [usize; 4],
}

impl FramePacing {
    fn from_intervals(mut intervals: Vec<f64>) -> Self {
        intervals.sort_unstable_by(f64::total_cmp);
        let count = intervals.len();
        Self {
            count,
            summary: MetricSummary::from_sorted(&intervals),
            over_budget: FRAME_BUDGET_LIST
                .map(|(_, budget)| count - intervals.partition_point(|&ms| ms <= budget)),
        }
    }
}

pub(crate) struct BenchmarkFrameReport {
    pub(crate) all: FramePacing,
    pub(crate) with_fixed_simulation: FramePacing,
    pub(crate) without_fixed_simulation: FramePacing,
    pub(crate) fixed_update_count: usize,
    pub(crate) fixed_update_summary: MetricSummary,
    pub(crate) without_observed_update: usize,
    pub(crate) slowest_frame_list: Vec<FrameTiming>,
}

impl BenchmarkFrameReport {
    pub(super) fn from_groups<'a>(groups: impl Iterator<Item = &'a FrameSamples>) -> Self {
        let mut stepped = Vec::new();
        let mut other = Vec::new();
        let mut unobserved = Vec::new();
        let mut updates = Vec::new();
        let mut slowest_frame_list = Vec::new();
        for group in groups {
            stepped.extend_from_slice(&group.stepped_frame_ms);
            other.extend_from_slice(&group.other_frame_ms);
            unobserved.extend_from_slice(&group.unobserved_frame_ms);
            updates.extend_from_slice(&group.stepped_update_ms);
            for &frame in &group.slowest_frames {
                retain_slow_frame(&mut slowest_frame_list, frame);
            }
        }

        // Calculate combined percentiles from the underlying durations.
        let without_observed_update = unobserved.len();
        let all = stepped
            .iter()
            .chain(&other)
            .copied()
            .chain(unobserved)
            .collect();
        Self {
            all: FramePacing::from_intervals(all),
            with_fixed_simulation: FramePacing::from_intervals(stepped),
            without_fixed_simulation: FramePacing::from_intervals(other),
            fixed_update_count: updates.len(),
            fixed_update_summary: MetricSummary::from_sample_list(updates),
            without_observed_update,
            slowest_frame_list,
        }
    }
}
