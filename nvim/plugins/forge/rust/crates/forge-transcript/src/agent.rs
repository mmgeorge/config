//! Labels shared by live and saved child rows.

use crate::heading::{HeadingDisplay, HeadingMeasurements};
use forge_buffer::width::LayoutWidth;

pub mod summary;

/// Identify the child displayed in place of the parent history.
pub struct SelectedChild {
    pub parent_id: forge_provider_api::ExchangeId,
    pub key: forge_exchange::agent::ChildHistoryKey,
}

/// Child inspection data borrowed from the owning session record.
pub struct ChildView<'a> {
    pub id: String,
    pub parent_exchange_id: &'a forge_provider_api::ExchangeId,
    pub name: &'a str,
    pub model: Option<String>,
    pub task: Option<&'a str>,
    pub state: forge_exchange::agent::AgentState,
    /// Time of the last event when provider updates are unavailable.
    pub unavailable_at_ms: Option<i64>,
    pub exchanges: &'a [forge_exchange::Exchange],
}

/// Format a child agent's heading using the reported model.
pub fn child_heading(name: &str, model: Option<&str>, state: &str) -> String {
    match model {
        Some(model) => format!("Agent {name} · {model} · {state}"),
        None => format!("Agent {name} · {state}"),
    }
}

/// Format the aggregate heading for a parent's child exchanges.
pub fn totals_label(
    totals: &forge_exchange::agent::AgentTotals,
    running_count: u64,
    display: HeadingDisplay,
) -> String {
    summary_label(totals, running_count, 0, 0, display)
}

/// A provider may close a thread or stop reporting it without a confirmed outcome.
pub fn summary_label(
    totals: &forge_exchange::agent::AgentTotals,
    running_count: u64,
    closed: u64,
    incomplete: u64,
    display: HeadingDisplay,
) -> String {
    let completed = totals.agent_completed_count;
    let failed = totals.agent_failed_count;
    let cancelled = totals.agent_cancelled_count;
    let interrupted = totals.agent_interrupted_count;
    let mut label = String::from("Agents");
    if let Some(completed) = completed {
        let settled_total = [
            completed,
            failed.unwrap_or_default(),
            cancelled.unwrap_or_default(),
            interrupted.unwrap_or_default(),
        ]
        .into_iter()
        .sum::<u64>();
        if failed.unwrap_or_default() == 0
            && cancelled.unwrap_or_default() == 0
            && interrupted.unwrap_or_default() == 0
            && running_count == 0
            && closed == 0
            && incomplete == 0
        {
            label.push_str(&format!(" · ✓ {completed}/{settled_total}"));
        } else {
            if completed > 0 {
                label.push_str(&format!(" · ✓ {completed}"));
            }
            for (count, status) in [
                (failed.unwrap_or_default(), "failed"),
                (cancelled.unwrap_or_default(), "cancelled"),
                (interrupted.unwrap_or_default(), "interrupted"),
                (running_count, "running"),
                (closed, "closed"),
                (incomplete, "incomplete"),
            ] {
                if count > 0 {
                    label.push_str(&format!(" · {count} {status}"));
                }
            }
        }
    } else if running_count > 0 {
        label.push_str(&format!(" · {running_count} running"));
    }
    let mut sections = Vec::new();
    if let Some(elapsed) = totals.agent_elapsed_ms {
        sections.push(crate::duration::duration_label(elapsed));
    }
    if let Some(files) = totals.agent_file_changed_count.and_then(crate::heading::agent_file_label) {
        sections.push(files);
    }
    if let (Some(total), Some(successful)) =
        (totals.agent_tool_count, totals.agent_tool_success_count)
        && total > 0
    {
        let mut tools = format!("{successful}/{total} tools");
        if let Some(denied) = totals.agent_tool_denial_count.filter(|count| *count > 0) {
            tools.push_str(&format!(" · {denied} denied"));
        }
        if let Some(duration) = totals.agent_tool_duration_ms {
            tools.push_str(&format!(" · {}", crate::duration::duration_label(duration)));
        }
        sections.push(tools);
    }
    if display.token_usage {
        let usage = forge_provider_api::usage::TokenUsage {
            input: totals.agent_token_input_count,
            cached_input: totals.agent_token_cached_input_count,
            reasoning: None,
            output: totals.agent_token_output_count,
        };
        if let Some(tokens) = crate::heading::response_token_label(&usage, None) {
            sections.push(tokens.replace(" -> ", " → "));
        }
    }
    if !sections.is_empty() {
        label.push_str(" · ");
        label.push_str(&sections.join(" │ "));
    }
    label
}

/// One child's display columns before section-wide alignment.
pub struct AgentResultRow {
    marker: &'static str,
    elapsed: Option<String>,
    name: String,
    model: Option<String>,
    metrics: [Option<String>; 6],
}

impl AgentResultRow {
    /// Build the result columns for a native child using its task name.
    pub fn new(
        name: &str,
        profile_model: Option<String>,
        status: &str,
        totals: &forge_exchange::agent::AgentTotals,
        line_counts: Option<(u64, u64)>,
        display: HeadingDisplay,
    ) -> Self {
        let tools = crate::heading::ToolTally {
            total: totals.agent_tool_count.unwrap_or_default() as usize,
            successful: totals.agent_tool_success_count.unwrap_or_default() as usize,
            denied: totals.agent_tool_denial_count.unwrap_or_default() as usize,
        };
        let usage = forge_provider_api::usage::TokenUsage {
            input: totals.agent_token_input_count,
            cached_input: totals.agent_token_cached_input_count,
            reasoning: None,
            output: totals.agent_token_output_count,
        };
        let mut files = totals.agent_file_changed_count.and_then(crate::heading::agent_file_label);
        if let (Some(label), Some((added, deleted))) = (&mut files, line_counts) {
            label.push_str(&format!(" +{added} -{deleted}"));
        }
        Self {
            marker: match status {
                "completed" => "✓",
                "failed" | "cancelled" => "✗",
                _ => "◐",
            },
            elapsed: totals.agent_elapsed_ms.map(crate::duration::duration_label),
            name: name.to_owned(),
            model: profile_model,
            metrics: result_metrics(
                &HeadingMeasurements {
                    elapsed_ms: totals.agent_elapsed_ms,
                    tools,
                    tool_duration_ms: totals.agent_tool_duration_ms,
                    usage,
                    output_tokens: None,
                    estimated_model_active_ms: 0,
                    context_before: None,
                    context_after: None,
                },
                display,
                files,
                (status != "completed").then(|| status.to_owned()),
            ),
        }
    }
}

/// Align agent result rows by display cells using the widest value in each column.
pub fn aligned_agent_results(
    rows: &[AgentResultRow],
    width: LayoutWidth<'_>,
) -> crate::error::Result<Vec<String>> {
    let mut columns = [0usize; 9];
    let model_present = rows.iter().any(|row| row.model.is_some());
    for row in rows {
        for (index, value) in [
            row.elapsed.as_deref(),
            Some(row.name.as_str()),
            row.model.as_deref(),
        ]
        .into_iter()
        .enumerate()
        {
            if let Some(value) = value {
                columns[index] = columns[index].max(width.cells(value, 0)?);
            }
        }
        for (index, metric) in row.metrics.iter().enumerate() {
            if let Some(metric) = metric {
                columns[index + 3] = columns[index + 3].max(width.cells(metric, 0)?);
            }
        }
    }
    rows.iter()
        .map(|row| -> crate::error::Result<String> {
            let elapsed = align_field(row.elapsed.as_deref(), columns[0], true, width)?;
            let name = align_field(Some(&row.name), columns[1], false, width)?;
            let mut label = format!("{} {name}", row.marker);
            if model_present {
                label.push_str(" · ");
                label.push_str(&align_field(
                    row.model.as_deref(),
                    columns[2],
                    false,
                    width,
                )?);
            }
            if row.elapsed.is_some() {
                label.push_str(" · ");
                label.push_str(&elapsed);
            }
            for (index, metric) in row.metrics.iter().enumerate() {
                if metric.is_none() {
                    continue;
                }
                label.push_str(" · ");
                label.push_str(&align_field(
                    metric.as_deref(),
                    columns[index + 3],
                    matches!(index, 0 | 1 | 4),
                    width,
                )?);
            }
            Ok(label.trim_end().to_owned())
        })
        .collect::<crate::error::Result<Vec<_>>>()
}

fn align_field(
    value: Option<&str>,
    width: usize,
    right: bool,
    layout: LayoutWidth<'_>,
) -> crate::error::Result<String> {
    let Some(value) = value else {
        return Ok(" ".repeat(width));
    };
    let cells = layout.cells(value, 0)?;
    let padding = width.saturating_sub(cells);
    Ok(if right {
        format!("{}{value}", " ".repeat(padding))
    } else {
        format!("{value}{}", " ".repeat(padding))
    })
}

fn result_metrics(
    measurements: &HeadingMeasurements,
    display: HeadingDisplay,
    files: Option<String>,
    detail: Option<String>,
) -> [Option<String>; 6] {
    let speed = crate::heading::response_speed(
        measurements.output_tokens,
        measurements.estimated_model_active_ms,
    );
    [
        crate::heading::tool_count_label(measurements.tools, None),
        (measurements.tools.total > 0)
            .then_some(measurements.tool_duration_ms)
            .flatten()
            .map(crate::duration::duration_label),
        display
            .token_usage
            .then(|| crate::heading::response_token_label(&measurements.usage, speed))
            .flatten(),
        display
            .context_growth
            .then(|| {
                crate::heading::context_growth_label(
                    measurements.context_before,
                    measurements.context_after,
                )
            })
            .flatten(),
        files,
        detail,
    ]
}
