//! Bounded raw observations of complete Bevy updates, kept independently per app.
use super::frame_measurements::UpdateTiming;
use std::collections::VecDeque;
use std::time::Instant;

const CAPACITY: usize = 32_768;
const RETENTION_SECONDS: f64 = 30.0;

#[derive(Clone, Copy)]
pub(crate) struct Sample {
    pub sequence: u64,
    pub end_seconds: f64,
    pub frame: u64,
    pub timing: UpdateTiming,
}

pub(crate) struct UpdateHistory {
    origin: Instant,
    enabled: bool,
    sequence: u64,
    retained_since_seconds: f64,
    sample_list: VecDeque<Sample>,
}

impl UpdateHistory {
    pub fn new(enabled: bool) -> Self {
        Self {
            origin: Instant::now(),
            enabled,
            sequence: 0,
            retained_since_seconds: 0.0,
            sample_list: VecDeque::new(),
        }
    }

    pub fn begin(&self) -> Option<Instant> {
        self.enabled.then(Instant::now)
    }

    pub fn finish(&mut self, started: Instant, ended: Instant, frame: u64, fixed_steps: u32) {
        self.record(
            ended.duration_since(self.origin).as_secs_f64(),
            frame,
            UpdateTiming {
                milliseconds: ended.duration_since(started).as_secs_f64() * 1000.0,
                fixed_steps,
            },
        );
    }

    pub fn enabled(&self) -> bool {
        self.enabled
    }

    pub fn now_seconds(&self) -> f64 {
        self.origin.elapsed().as_secs_f64()
    }
    pub fn retained_since_seconds(&self) -> f64 {
        self.retained_since_seconds
    }

    pub fn latest(&self) -> Option<Sample> {
        self.sample_list.back().copied()
    }

    pub fn samples_after(&self, sequence: u64) -> impl Iterator<Item = Sample> + '_ {
        // Sequences stay consecutive when the history drops samples from its front.
        let skip = self.sample_list.front().map_or(0, |first| {
            sequence.saturating_sub(first.sequence - 1)
        });
        let start = skip.min(self.sample_list.len() as u64) as usize;
        self.sample_list.range(start..).copied()
    }

    fn record(&mut self, end_seconds: f64, frame: u64, timing: UpdateTiming) {
        // Drop expired entries before allocating, and cap pathological uncapped runs.
        while self
            .sample_list
            .front()
            .is_some_and(|s| s.end_seconds <= end_seconds - RETENTION_SECONDS)
            || self.sample_list.len() >= CAPACITY
        {
            if let Some(sample) = self.sample_list.pop_front() {
                self.retained_since_seconds = sample.end_seconds;
            }
        }
        self.sequence += 1;
        self.sample_list.push_back(Sample {
            sequence: self.sequence,
            end_seconds,
            frame,
            timing,
        });
    }
}

#[cfg(test)]
mod tests {
    use super::{CAPACITY, UpdateHistory};
    use crate::performance::frame_measurements::UpdateTiming;

    fn timing(milliseconds: f64, fixed_steps: u32) -> UpdateTiming {
        UpdateTiming {
            milliseconds,
            fixed_steps,
        }
    }

    #[test]
    fn retains_boundary_and_sequences_without_adding_nested_work() {
        let mut history = UpdateHistory::new(true);
        history.record(1.0, 1, timing(5.0, 1));
        history.record(30.0, 800, timing(2.0, 0));
        history.record(31.0, 850, timing(3.0, 2));
        let samples: Vec<_> = history.samples_after(1).collect();
        assert_eq!(samples.len(), 2);
        assert_eq!(samples[0].sequence, 2);
        assert_eq!(samples[0].timing.fixed_steps, 0);
        assert_eq!(samples[1].frame, 850);
        assert_eq!(samples[1].timing.milliseconds, 3.0);
        assert_eq!(history.latest().unwrap().timing.fixed_steps, 2);
    }

    #[test]
    fn bounds_memory_and_exposes_sequence_gap() {
        let mut history = UpdateHistory::new(true);
        for _ in 0..CAPACITY + 4 {
            history.record(1.0, 1, timing(0.1, 0));
        }
        assert_eq!(history.samples_after(0).count(), CAPACITY);
        assert_eq!(history.samples_after(0).next().unwrap().sequence, 5);
        assert_eq!(history.samples_after(4).count(), CAPACITY);
        assert_eq!(history.samples_after(5).next().unwrap().sequence, 6);
        assert_eq!(history.samples_after(u64::MAX).count(), 0);
    }

    #[test]
    fn disabled_source_does_not_measure() {
        let history = UpdateHistory::new(false);
        assert!(history.begin().is_none());
        assert_eq!(history.samples_after(0).count(), 0);
    }
}
