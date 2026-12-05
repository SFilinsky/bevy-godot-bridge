observe! {
    use crate::performance::startup_summary::Summary;
    mod memory_yaml;
}
use super::BenchmarkOutputHandler;
use crate::performance::benchmark::{
    BenchmarkAggregateReport, BenchmarkFrameReport, BenchmarkGameplayStateReport,
    BenchmarkPhaseReport, BenchmarkReport, BenchmarkSystemReportStats, FramePacing, FrameTiming,
};
use crate::performance::work_counts::WorkRow;
use std::fs;
use std::path::Path;

pub(in crate::performance) struct YamlBenchmarkOutputHandler;

impl BenchmarkOutputHandler for YamlBenchmarkOutputHandler {
    fn write_report(&self, output_path: &Path, report: &BenchmarkReport) -> std::io::Result<()> {
        if let Some(parent) = output_path.parent() {
            fs::create_dir_all(parent)?;
        }

        fs::write(output_path, build_yaml_report(report))
    }
}

fn build_yaml_report(report_data: &BenchmarkReport) -> String {
    let mut report = String::new();
    report.push_str("schema: 3\nbenchmark:\n");
    report.push_str("  cpu_time_scope: recorded_non_overlapping_work\n");
    report.push_str(&format!(
        "  scene_id: \"{}\"\n",
        yaml_escape(&report_data.scene_id)
    ));
    report.push_str(&format!(
        "  duration_seconds: {:.3}\n",
        report_data.duration_seconds
    ));
    report.push_str(&format!(
        "  configured_duration_seconds: {:.3}\n",
        report_data.configured_duration_seconds
    ));
    report.push_str(&format!("  time_scale: {:.3}\n", report_data.time_scale));
    report.push_str(&format!("  display: {}\n", report_data.display));
    write_frame_report(&mut report, &report_data.frames, "  ");
    write_work_counts(&mut report, report_data.work_rows.as_deref());
    report.push_str(&format!(
        "  cpu_time_total_ms: {:.6}\n",
        report_data.cpu_time_total_ms
    ));
    report.push_str(&format!(
        "  metrics_refresh_count: {}\n",
        report_data.metrics_refresh_count
    ));
    report.push_str(&format!(
        "  refresh_interval_seconds: {:.3}\n",
        report_data.refresh_interval_seconds
    ));
    observe! {
        if let Some(startup) = &report_data.startup {
            write_startup(&mut report, startup);
        } else {
            report.push_str("startup:\n  endpoint: \"capture not requested before level entry\"\n");
        }
    }
    observe! {
        if let Some(memory) = &report_data.memory {
            memory_yaml::write_memory(&mut report, memory);
        }
    }
    report.push_str("phases:\n");

    for phase_report in &report_data.phase_report_list {
        write_phase_report(&mut report, phase_report);
    }

    report
}

observe! {
    fn write_startup(out: &mut String, startup: &Summary) {
        use std::fmt::Write;
        let _ = writeln!(
            out,
            "startup:\n  origin: \"{}\"\n  endpoint: \"{}\"\n  elapsed_ms: {:.3}\n  dropped_samples: {}\n  observed_threads: {}",
            startup.origin,
            startup.endpoint.unwrap_or("incomplete"),
            startup.last_ms,
            startup.dropped,
            startup.threads
        );
        if let Some(action) = startup.first_action_ms {
            let _ = writeln!(out, "  first_action_accepted_ms: {action:.3}");
        }
        if let Some(memory) = startup.memory {
            // Godot release templates can return zero when allocator tracking is unavailable.
            if memory.godot_static > 0 {
                let _ = writeln!(
                    out,
                    "  godot_static_bytes_at_ready: {}",
                    memory.godot_static
                );
            }
            if let Some(bytes) = memory.resident {
                let _ = writeln!(out, "  resident_bytes_at_ready: {bytes}");
            }
            if let Some(bytes) = memory.private_commit {
                let _ = writeln!(out, "  private_commit_bytes_at_ready: {bytes}");
            }
        }
        for (name, rows) in [
            ("stages", &startup.stages),
            ("top_contributors", &startup.contributors),
        ] {
            if rows.is_empty() {
                let _ = writeln!(out, "  {name}: []");
                continue;
            }
            let _ = writeln!(out, "  {name}:");
            for row in rows {
                let _ = writeln!(
                    out,
                    "    - name: \"{}\"\n      first_ms: {:.3}\n      last_end_ms: {:.3}\n      total_work_ms: {:.3}\n      calls: {}",
                    yaml_escape(&row.name),
                    row.first_ms,
                    row.end_ms,
                    row.work_ms,
                    row.calls
                );
                if let Some(owner) = &row.within {
                    let _ = writeln!(out, "      within: \"{}\"", yaml_escape(owner));
                }
            }
        }
    }
}

fn write_phase_report(report: &mut String, phase_report: &BenchmarkPhaseReport) {
    report.push_str(&format!(
        "  - name: \"{}\"\n",
        yaml_escape(&phase_report.phase_name)
    ));

    if !phase_report.gameplay_state_report_list.is_empty() {
        report.push_str("    gameplay_states:\n");
        for gameplay_state_report in &phase_report.gameplay_state_report_list {
            write_gameplay_state_report(report, gameplay_state_report);
        }
        return;
    }

    write_aggregate_report(report, &phase_report.aggregate, "    ");
    report.push_str("    systems:\n");

    for system in &phase_report.aggregate.system_stat_list {
        write_system_report(report, system, "      ");
    }
}

fn write_gameplay_state_report(
    report: &mut String,
    gameplay_state_report: &BenchmarkGameplayStateReport,
) {
    report.push_str(&format!(
        "      - name: \"{}\"\n",
        yaml_escape(&gameplay_state_report.phase_name)
    ));
    write_aggregate_report(report, &gameplay_state_report.aggregate, "        ");
    report.push_str("        systems:\n");

    for system in &gameplay_state_report.aggregate.system_stat_list {
        write_system_report(report, system, "          ");
    }
}

fn write_aggregate_report(report: &mut String, aggregate: &BenchmarkAggregateReport, indent: &str) {
    write_frame_report(report, &aggregate.frames, indent);
    report.push_str(&format!(
        "{indent}cpu_time_total_ms: {:.6}\n",
        aggregate.cpu_time_total_ms
    ));
}

fn write_work_counts(report: &mut String, rows: Option<&[WorkRow]>) {
    match rows {
        None => report.push_str("  work_counts: null\n"),
        Some([]) => report.push_str("  work_counts: []\n"),
        Some(rows) => {
            report.push_str("  work_counts:\n");
            for row in rows {
                report.push_str(&format!(
                    "    - feature: \"{}\"\n      operation: \"{}\"\n      source: {}\n      count: {}\n",
                    yaml_escape(&row.feature), yaml_escape(&row.operation), row.source, row.count,
                ));
            }
        }
    }
}

fn write_frame_report(report: &mut String, frames: &BenchmarkFrameReport, indent: &str) {
    write_frame_pacing(report, &frames.all, indent);
    report.push_str(&format!(
        "{indent}frames_without_observed_bevy_update: {}\n",
        frames.without_observed_update
    ));

    let nested_indent = format!("{indent}  ");
    report.push_str(&format!("{indent}frames_with_fixed_simulation:\n"));
    write_frame_pacing(report, &frames.with_fixed_simulation, &nested_indent);
    report.push_str(&format!("{indent}frames_without_fixed_simulation:\n"));
    write_frame_pacing(report, &frames.without_fixed_simulation, &nested_indent);
    report.push_str(&format!("{indent}bevy_updates_with_fixed_simulation:\n"));
    let updates = &frames.fixed_simulation_update_cost;
    report.push_str(&format!("{nested_indent}count: {}\n", updates.count));
    write_tail(report, updates, &nested_indent, "update");
    if frames.slowest_frame_list.is_empty() {
        report.push_str(&format!("{indent}slowest_frames: []\n"));
        return;
    }
    report.push_str(&format!("{indent}slowest_frames:\n"));
    for frame in &frames.slowest_frame_list {
        write_slow_frame(report, frame, &nested_indent);
    }
}

fn write_slow_frame(report: &mut String, frame: &FrameTiming, indent: &str) {
    report.push_str(&format!(
        "{indent}- process_frame: {}\n{indent}  frame_ms: {:.6}\n",
        frame.process_frame, frame.wall_ms,
    ));
    let update = frame.measurements.update;
    let delivery = frame.measurements.delivery;
    let steps = update.map_or_else(|| "null".to_owned(), |value| value.fixed_steps.to_string());
    report.push_str(&format!("{indent}  fixed_steps: {steps}\n"));
    for (name, milliseconds) in [
        ("bevy_update_ms", update.map(|value| value.milliseconds)),
        (
            "godot_delivery_ms",
            delivery.map(|value| value.milliseconds),
        ),
        (
            "delivery_queue_wait_ms",
            delivery.map(|value| value.queue_wait_usec as f64 / 1000.0),
        ),
    ] {
        let value = milliseconds.map_or_else(|| "null".to_owned(), |value| format!("{value:.6}"));
        report.push_str(&format!("{indent}  {name}: {value}\n"));
    }
}

fn write_frame_pacing(report: &mut String, pacing: &FramePacing, indent: &str) {
    report.push_str(&format!(
        "{indent}frames_total: {}\n{indent}wall_seconds: {:.3}\n",
        pacing.count,
        pacing.summary.total_ms / 1_000.0
    ));
    write_tail(report, pacing, indent, "frame");
    report.push_str(&format!("{indent}frames_over_budget:\n"));
    for (key, over_budget) in [
        ("over_16_67_ms", pacing.over_budget.over_16_67_ms),
        ("over_33_33_ms", pacing.over_budget.over_33_33_ms),
        ("over_50_ms", pacing.over_budget.over_50_ms),
        ("over_100_ms", pacing.over_budget.over_100_ms),
    ] {
        let percent = if pacing.count == 0 {
            "null".to_owned()
        } else {
            format!("{:.3}", 100.0 * over_budget as f64 / pacing.count as f64)
        };
        report.push_str(&format!(
            "{indent}  {key}: {over_budget}\n{indent}  percent_{key}: {percent}\n"
        ));
    }
}

fn write_tail(report: &mut String, pacing: &FramePacing, indent: &str, sample_name: &str) {
    for (stat, milliseconds) in [
        ("p95", pacing.summary.p95_ms),
        ("p99", pacing.summary.p99_ms),
        ("max", pacing.summary.max_ms),
    ] {
        let value = if pacing.count == 0 {
            "null".to_owned()
        } else {
            format!("{milliseconds:.6}")
        };
        report.push_str(&format!("{indent}{stat}_{sample_name}_ms: {value}\n"));
    }
}

fn write_system_report(report: &mut String, system: &BenchmarkSystemReportStats, indent: &str) {
    let field_indent = format!("{indent}  ");
    report.push_str(&format!(
        "{indent}- name: \"{}\"\n",
        yaml_escape(&system.name)
    ));
    report.push_str(&format!("{field_indent}calls: {}\n", system.calls));
    report.push_str(&format!(
        "{field_indent}included_in_cpu_total: {}\n",
        system.included_in_cpu_total
    ));
    report.push_str(&format!(
        "{field_indent}total_ms: {:.6}\n",
        system.summary.total_ms
    ));
    report.push_str(&format!(
        "{field_indent}average_ms: {:.6}\n",
        system.summary.average_ms
    ));
    report.push_str(&format!(
        "{field_indent}min_ms: {:.6}\n",
        system.summary.min_ms
    ));
    report.push_str(&format!(
        "{field_indent}max_ms: {:.6}\n",
        system.summary.max_ms
    ));
    report.push_str(&format!(
        "{field_indent}p50_ms: {:.6}\n",
        system.summary.p50_ms
    ));
    report.push_str(&format!(
        "{field_indent}p90_ms: {:.6}\n",
        system.summary.p90_ms
    ));
    report.push_str(&format!(
        "{field_indent}p95_ms: {:.6}\n",
        system.summary.p95_ms
    ));
    report.push_str(&format!(
        "{field_indent}p99_ms: {:.6}\n",
        system.summary.p99_ms
    ));
    report.push_str(&format!(
        "{field_indent}max_1s_average_ms: {:.6}\n",
        system.max_1s_average_ms
    ));
    report.push_str(&format!(
        "{field_indent}max_5s_average_ms: {:.6}\n",
        system.max_5s_average_ms
    ));
    report.push_str(&format!(
        "{field_indent}max_10s_average_ms: {:.6}\n",
        system.max_10s_average_ms
    ));
    report.push_str(&format!(
        "{field_indent}share_of_total_percent: {:.6}\n",
        system.share_of_total_percent
    ));
}

fn yaml_escape(value: &impl ToString) -> String {
    value
        .to_string()
        .replace('\\', "\\\\")
        .replace('"', "\\\"")
        .replace('\n', "\\n")
        .replace('\r', "\\r")
        .replace('\t', "\\t")
}

#[cfg(test)]
mod tests {
    use super::write_system_report;
    use crate::performance::benchmark::{BenchmarkSystemReportStats, MetricSummary};

    #[test]
    fn saved_rows_say_whether_their_time_is_included_in_the_total() {
        for included in [false, true] {
            let row = BenchmarkSystemReportStats {
                included_in_cpu_total: included,
                name: "delivery timing".to_owned(),
                calls: 1,
                summary: MetricSummary::default(),
                max_1s_average_ms: 0.0,
                max_5s_average_ms: 0.0,
                max_10s_average_ms: 0.0,
                share_of_total_percent: 0.0,
            };
            let mut output = String::new();
            write_system_report(&mut output, &row, "");
            assert!(output.contains(&format!("included_in_cpu_total: {included}\n")));
        }
    }
}
