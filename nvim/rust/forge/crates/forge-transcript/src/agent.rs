//! Labels shared by live and saved child rows.
use forge_exchange::{ExchangeState, agent::AgentSelection};
use forge_provider_api::ServiceTier;

use crate::heading::{HeadingDisplay, HeadingMeasurements};
use forge_buffer::width::LayoutWidth;

/// Show only the model and thinking level observed for this child.
pub fn observed_heading_text(name: &str, model: Option<&str>, state: &str) -> String {
    match model {
        Some(model) => format!("Agent {name} · {model} · {state}"),
        None => format!("Agent {name} · {state}"),
    }
}

/// Format a child's resolved speed icon before its model.
pub fn agent_model_label(selection: &AgentSelection) -> String {
    AgentModel::Live(selection).label()
}

/// Format a live or saved assignment with the child's display number and model.
pub fn agent_reference_label(name: &str, model: Option<AgentModel<'_>>, resumed: bool) -> String {
    let action = if resumed { "Resumed" } else { "Spawned" };
    let mut label = match numbered_name(name) {
        Some((profile, number)) => format!("◇ {action} {profile} #{number}"),
        None => format!("◇ {action} {name}"),
    };
    if let Some(model) = model {
        label.push_str(" · ");
        label.push_str(&model.label());
    }
    label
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
            label.push_str(&format!(" · {completed}/{settled_total} completed"));
        } else {
            for (count, status) in [
                (completed, "completed"),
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
    if let Some(files) = totals.agent_file_changed_count.filter(|count| *count > 0) {
        let noun = if files == 1 { "file" } else { "files" };
        sections.push(format!("{files} {noun} changed"));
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
    number: String,
    name: String,
    model: Option<String>,
    metrics: [Option<String>; 6],
}

impl AgentResultRow {
    /// Native paths can end in a number that belongs to the name.
    pub fn observed(
        number: usize,
        name: &str,
        model: Option<String>,
        status: &str,
        totals: &forge_exchange::agent::AgentTotals,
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
        Self {
            marker: match status {
                "completed" => "✓",
                "failed" | "cancelled" => "✗",
                _ => "◐",
            },
            elapsed: totals.agent_elapsed_ms.map(crate::duration::duration_label),
            number: format!("#{number}"),
            name: name.to_owned(),
            model,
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
                totals.agent_file_changed_count,
                Some(status.to_owned()),
            ),
        }
    }
}

/// Align agent result rows by display cells using the widest value in each column.
pub fn aligned_agent_results(
    rows: &[AgentResultRow],
    width: LayoutWidth<'_>,
) -> crate::error::Result<Vec<String>> {
    let mut columns = [0usize; 10];
    let mut metric_present = [false; 6];
    let model_present = rows.iter().any(|row| row.model.is_some());
    for row in rows {
        for (index, value) in [
            row.elapsed.as_deref(),
            Some(row.number.as_str()),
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
                metric_present[index] = true;
                columns[index + 4] = columns[index + 4].max(width.cells(metric, 0)?);
            }
        }
    }
    rows.iter()
        .map(|row| -> crate::error::Result<String> {
            let elapsed = align_field(row.elapsed.as_deref(), columns[0], true, width)?;
            let number = align_field(Some(&row.number), columns[1], true, width)?;
            let name = align_field(Some(&row.name), columns[2], false, width)?;
            let mut label = format!("{} {elapsed} · {number} {name}", row.marker);
            if model_present {
                label.push_str(" · ");
                label.push_str(&align_field(
                    row.model.as_deref(),
                    columns[3],
                    false,
                    width,
                )?);
            }
            for (index, metric) in row.metrics.iter().enumerate() {
                if !metric_present[index] {
                    continue;
                }
                label.push_str(" · ");
                label.push_str(&align_field(
                    metric.as_deref(),
                    columns[index + 4],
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

pub enum AgentModel<'a> {
    Live(&'a AgentSelection),
    Saved { model: &'a str, tier: ServiceTier },
}

impl AgentModel<'_> {
    /// Format the selected model with its speed icon.
    fn label(self) -> String {
        let (model, tier) = match self {
            Self::Live(selection) => (selection.model.as_str(), selection.service_tier),
            Self::Saved { model, tier } => (model, tier),
        };
        let speed = match tier {
            ServiceTier::Standard => "",
            ServiceTier::Fast => "󱐌 ",
            ServiceTier::Ultrafast => "󱐋 ",
        };
        format!("{speed}{model}")
    }
}

/// Facts recorded for a child result, independent of the parent's display preferences.
pub struct AgentResult<'a> {
    pub state: ExchangeState,
    pub name: &'a str,
    pub number: usize,
    pub model: Option<AgentModel<'a>>,
    pub changed_files: Option<u64>,
    pub error: Option<&'a str>,
}

impl AgentResult<'_> {
    /// Build the outcome, identity and metric columns for one result.
    pub fn row(
        self,
        measurements: &HeadingMeasurements,
        display: HeadingDisplay,
    ) -> AgentResultRow {
        let model = self.model.map(AgentModel::label);
        let elapsed = measurements.elapsed_ms.map(crate::duration::duration_label);
        let (name, number) = numbered_name(self.name).unwrap_or((self.name, self.number));
        let detail = self.error
            .filter(|error| !error.trim().is_empty())
            .map(|error| format!("— {}", error.replace(['\n', '\r'], " ")));
        let metrics = result_metrics(measurements, display, self.changed_files, detail);
        AgentResultRow {
            marker: agent_result_marker(self.state),
            elapsed,
            number: format!("#{number}"),
            name: name.to_owned(),
            model,
            metrics,
        }
    }
}

fn result_metrics(
    measurements: &HeadingMeasurements,
    display: HeadingDisplay,
    changed_files: Option<u64>,
    detail: Option<String>,
) -> [Option<String>; 6] {
    let speed = crate::heading::response_speed(
        measurements.output_tokens,
        measurements.estimated_model_active_ms,
    );
    let files = changed_files
        .and_then(crate::heading::agent_file_label);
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

/// Split the generated ordinal while preserving hyphens within profile names.
fn numbered_name(name: &str) -> Option<(&str, usize)> {
    let (prefix, suffix) = name.rsplit_once('-')?;
    let number = suffix.parse().ok()?;
    (!prefix.is_empty() && number > 0).then_some((prefix, number))
}

fn agent_result_marker(state: ExchangeState) -> &'static str {
    match state {
        ExchangeState::Queued | ExchangeState::Running | ExchangeState::Finalizing => "◐",
        ExchangeState::Complete => "✓",
        ExchangeState::Cancelled | ExchangeState::Interrupted | ExchangeState::Failed => "✗",
    }
}
