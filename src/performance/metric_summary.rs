//! Compute exact duration statistics for detailed benchmark reports.
#[derive(Default)]
pub(crate) struct MetricSummary {
    pub(crate) total_ms: f64,
    pub(crate) average_ms: f64,
    pub(crate) min_ms: f64,
    pub(crate) max_ms: f64,
    pub(crate) p50_ms: f64,
    pub(crate) p90_ms: f64,
    pub(crate) p95_ms: f64,
    pub(crate) p99_ms: f64,
}

impl MetricSummary {
    pub(super) fn from_sample_list(mut samples: Vec<f64>) -> Self {
        samples.sort_unstable_by(f64::total_cmp);
        Self::from_sorted(&samples)
    }

    pub(super) fn from_sorted(samples: &[f64]) -> Self {
        if samples.is_empty() {
            return Self::default();
        }

        let total_ms = samples.iter().sum::<f64>();
        Self {
            total_ms,
            average_ms: total_ms / samples.len() as f64,
            min_ms: samples[0],
            max_ms: samples[samples.len() - 1],
            p50_ms: percentile_from_sorted_sample_list(samples, 0.50),
            p90_ms: percentile_from_sorted_sample_list(samples, 0.90),
            p95_ms: percentile_from_sorted_sample_list(samples, 0.95),
            p99_ms: percentile_from_sorted_sample_list(samples, 0.99),
        }
    }
}

fn percentile_from_sorted_sample_list(sorted_sample_list: &[f64], percentile: f64) -> f64 {
    if sorted_sample_list.is_empty() {
        return 0.0;
    }

    let last_index = sorted_sample_list.len() - 1;
    let clamped_percentile = percentile.clamp(0.0, 1.0);
    let index = (clamped_percentile * last_index as f64).round() as usize;
    sorted_sample_list[index]
}
