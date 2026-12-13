use std::ops::Range;

use forge_diff::patch::PatchStats;
use forge_exchange::ExchangeState;

use crate::transcript::TranscriptRenderer;
use anyhow::Result;
use forge_buffer::{
    block::{BufferBlock, Decoration, TextPosition, TextRange},
    identity::BlockId,
    width::{LayoutWidth, WidthProfile},
};

/// Borrow the viewport rules at the width of a retained heading.
pub fn heading_width<'profile>(
    width: &'profile WidthProfile,
    previous: &BufferBlock,
) -> LayoutWidth<'profile> {
    LayoutWidth::from(width).inset(
        previous
            .metadata
            .layout
            .as_ref()
            .map_or(0, |layout| layout.indent.saturating_sub(2)),
    )
}

/// File changes occupy different positions on exchange and child result rows.
pub enum HeadingFiles {
    /// No file tally is available.
    None,
    /// Workspace line counts beside elapsed time.
    Workspace(PatchStats),
    /// Child file count after the metrics.
    Agent { changed: u64 },
}

/// Measurements of an exchange's activity and response.
#[derive(Debug, serde::Deserialize, serde::Serialize)]
pub struct HeadingMeasurements {
    /// Measured exchange activity time.
    pub elapsed_ms: Option<u64>,
    /// Counts of displayed tool calls.
    pub tools: ToolTally,
    /// Union of known tool execution intervals.
    pub tool_duration_ms: Option<u64>,
    /// Input totals and output for the provider work covered by response timing.
    pub usage: forge_provider_api::usage::TokenUsage,
    /// Output count available for the model-active estimate.
    pub output_tokens: Option<u64>,
    /// Estimated model-active duration across the exchange.
    pub estimated_model_active_ms: u64,
    /// Context size before the exchange's first started turn.
    pub context_before: Option<u64>,
    /// Context size after the exchange's last started turn.
    pub context_after: Option<u64>,
}

/// Which optional metric sections an exchange heading shows.
///
/// Both flags are global display settings. The default shows token usage and hides context
/// growth, matching the defaults of `show_token_usage` and `show_context_growth`.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct HeadingDisplay {
    pub token_usage: bool,
    pub context_growth: bool,
}

impl HeadingDisplay {
    /// Show tokens and hide context growth unless the corresponding setting overrides it.
    pub fn from_settings(token_usage: Option<bool>, context_growth: Option<bool>) -> Self {
        Self {
            token_usage: token_usage.unwrap_or(true),
            context_growth: context_growth.unwrap_or(false),
        }
    }
}

impl Default for HeadingDisplay {
    fn default() -> Self {
        Self::from_settings(None, None)
    }
}

/// Count a set of tool calls the way every tool summary reports them.
#[derive(Clone, Copy, Debug, Default, serde::Deserialize, serde::Serialize)]
pub struct ToolTally {
    pub successful: usize,
    pub denied: usize,
    pub total: usize,
}

impl From<forge_exchange::ToolCounter> for ToolTally {
    fn from(counter: forge_exchange::ToolCounter) -> Self {
        Self {
            successful: counter.completed,
            denied: counter.denied,
            total: counter.total,
        }
    }
}

/// Unwrapped heading and file highlights in UTF-8 byte offsets.
pub struct HeadingText {
    /// Complete heading including lifecycle and measurements.
    pub text: String,
    /// File count highlights before wrapping.
    pub spans: Vec<(Range<usize>, &'static str)>,
}

impl HeadingText {
    /// Wrap a heading and project file count spans onto the resulting rows.
    pub fn render(
        self,
        width: LayoutWidth<'_>,
        id: BlockId,
        finished: bool,
    ) -> Result<BufferBlock> {
        let Self {
            text,
            spans: count_spans,
        } = self;
        let mut block = activity_heading_block(width, id, &text, finished)?;
        if !count_spans.is_empty() {
            // Plain wrapping retains source bytes and inserts only the continuation indentation.
            let continuation_indent = 2.min(width.columns() - 1);
            let mut offset = 0;
            for (row, text) in block.text.wire_rows().iter().enumerate() {
                let indent = if row == 0 { 0 } else { continuation_indent };
                let end = offset + text.len() - indent;
                for (range, capture) in &count_spans {
                    let start = offset.max(range.start);
                    let finish = end.min(range.end);
                    if start < finish {
                        block.metadata.decoration.push(Decoration {
                            range: TextRange {
                                start: TextPosition {
                                    row,
                                    column: indent + start - offset,
                                },
                                end: TextPosition {
                                    row,
                                    column: indent + finish - offset,
                                },
                            },
                            capture: (*capture).into(),
                            priority: 110,
                        });
                    }
                }
                offset = end;
            }
        }
        Ok(block)
    }
}

fn activity_heading_block(
    width: LayoutWidth<'_>,
    id: BlockId,
    summary: &str,
    finished: bool,
) -> Result<BufferBlock> {
    let mut block = TranscriptRenderer::new(width)?.literal(id, summary, 2)?;
    let capture = if finished {
        "ForgeHarnessThought"
    } else {
        "ForgeHarnessThinking"
    };
    block.metadata.decoration.push(Decoration {
        range: TextRange {
            start: TextPosition { row: 0, column: 0 },
            end: TextPosition {
                row: block.text.row_count(),
                column: 0,
            },
        },
        capture: capture.into(),
        priority: 100,
    });
    TranscriptRenderer::heading_marker(&mut block, capture);
    Ok(block)
}

/// Append visible sections to the adapter's lifecycle or identity prefix.
pub fn compose_heading(
    prefix: String,
    measurements: &HeadingMeasurements,
    files: HeadingFiles,
    display: HeadingDisplay,
    finalization_error: Option<&str>,
) -> HeadingText {
    let mut text = prefix;
    let mut spans = Vec::new();
    if let HeadingFiles::Workspace(changes) = files
        && changes.file_count > 0
    {
        let noun = if changes.file_count == 1 {
            "file"
        } else {
            "files"
        };
        text.push_str(&format!(" │ {} {noun} ·", changes.file_count));
        for (count, capture) in [
            (format!("+{}", changes.additions), "ForgeAddRange"),
            (format!("-{}", changes.deletions), "ForgeDeleteRange"),
        ] {
            text.push(' ');
            let start = text.len();
            text.push_str(&count);
            spans.push((start..text.len(), capture));
        }
    }
    let mut append = |label: Option<String>| {
        if let Some(label) = label {
            text.push_str(" │ ");
            text.push_str(&label);
        }
    };
    append(tool_count_label(
        measurements.tools,
        measurements.tool_duration_ms,
    ));
    if display.token_usage {
        let speed = response_speed(
            measurements.output_tokens,
            measurements.estimated_model_active_ms,
        );
        append(response_token_label(&measurements.usage, speed));
    }
    if display.context_growth {
        append(context_growth_label(
            measurements.context_before,
            measurements.context_after,
        ));
    }
    if let HeadingFiles::Agent { changed } = files {
        append(agent_file_label(changed));
    }
    if let Some(error) = finalization_error {
        text.push_str(&format!(" — {}", error.replace(['\n', '\r'], " ")));
    }
    HeadingText { text, spans }
}

/// Format `successful/total tools`, the denied count when any, and the tool duration when known.
///
/// Durations use the same formatter as the Tools group label, so a heading and its group never
/// disagree on units or spacing.
pub fn tool_count_label(tally: ToolTally, tool_ms: Option<u64>) -> Option<String> {
    (tally.total > 0).then(|| tool_tally_label(tally, tool_ms, " tools"))
}

/// The one formatter behind every tool summary: `successful/total{noun}`, then the denied
/// count when any, then the occupied duration when known. The Thought heading and its Tools
/// group differ only in `noun`, so their counts and durations cannot drift apart.
pub fn tool_tally_label(tally: ToolTally, tool_ms: Option<u64>, noun: &str) -> String {
    let mut label = format!("{}/{}{noun}", tally.successful, tally.total);
    if tally.denied > 0 {
        label.push_str(&format!(" · ({} denied)", tally.denied));
    }
    if let Some(duration) = tool_ms {
        label.push_str(&format!(" · {}", crate::duration::duration_label(duration)));
    }
    label
}

/// Abbreviate token counts in headings and compaction rows.
pub fn token_display(tokens: u64) -> String {
    match tokens {
        tokens if tokens >= 1000 => format!("{:.1}k", tokens as f64 / 1000.0),
        tokens => tokens.to_string(),
    }
}

/// Format a child file count only when the child edited workspace files.
fn agent_file_label(changed: u64) -> Option<String> {
    (changed > 0).then(|| {
        let noun = if changed == 1 { "file" } else { "files" };
        format!("{changed} {noun} changed")
    })
}

/// Format `ctx before → after` when both context sizes are known.
fn context_growth_label(before: Option<u64>, after: Option<u64>) -> Option<String> {
    Some(format!(
        "ctx {} → {}",
        token_display(before?),
        token_display(after?)
    ))
}

/// Keep throughput visible when the provider omits individual token counts.
fn response_token_label(
    usage: &forge_provider_api::usage::TokenUsage,
    speed: Option<String>,
) -> Option<String> {
    match (token_usage_label(usage), speed) {
        (Some(usage), Some(speed)) => Some(format!("{usage} · {speed}")),
        (Some(text), None) | (None, Some(text)) => Some(text),
        (None, None) => None,
    }
}

/// Format measured output per second for the completed turns.
pub fn response_speed(output: Option<u64>, duration: u64) -> Option<String> {
    forge_exchange::metrics::timing::tokens_per_second(output, duration)
        .map(|rate| format!("{rate:.0} tps"))
}

/// Format token expenditure as `input (N% cached) -> output`, omitting unavailable counts.
fn token_usage_label(usage: &forge_provider_api::usage::TokenUsage) -> Option<String> {
    let input = usage.input.map(|input| {
        let mut label = token_display(input);
        // Input sums every request in the exchange, so a bare percentage beside it reads
        // as context fill; name it as the cached share of that input.
        if let Some(percent) = usage.cached_percent() {
            label.push_str(&format!(" ({percent}% cached)"));
        }
        label
    });
    match (input, usage.output) {
        (Some(input), Some(output)) => Some(format!("{input} -> {}", token_display(output))),
        (Some(input), None) => Some(format!("in {input}")),
        (None, Some(output)) => Some(format!("out {}", token_display(output))),
        (None, None) => None,
    }
}

/// Distinguish workspace history from the preserved execution outcome.
pub fn history_prefix(disposition: forge_exchange::HistoryDisposition) -> &'static str {
    match disposition {
        forge_exchange::HistoryDisposition::Current => "",
        forge_exchange::HistoryDisposition::RolledBack => "Rolled back · ",
        forge_exchange::HistoryDisposition::Superseded => "Superseded · ",
    }
}

/// Label an exchange whose result is being saved. A cancelled exchange reads as cancelled
/// already, because the reader is not shown the interval its settlement takes.
fn finalization_label(outcome: Option<forge_exchange::ExchangeOutcome>) -> &'static str {
    if outcome == Some(forge_exchange::ExchangeOutcome::Cancelled) {
        "Cancelled"
    } else {
        "Saving exchange"
    }
}

pub fn exchange_lifecycle_label(
    state: ExchangeState,
    outcome: Option<forge_exchange::ExchangeOutcome>,
) -> Option<&'static str> {
    match state {
        ExchangeState::Queued => Some("Starting"),
        ExchangeState::Finalizing => Some(finalization_label(outcome)),
        ExchangeState::Failed => Some("Failed"),
        ExchangeState::Cancelled => Some("Cancelled"),
        ExchangeState::Interrupted => Some("Interrupted"),
        ExchangeState::Running | ExchangeState::Complete => None,
    }
}

/// Render the Thought heading from the facts committed with an exchange.
pub fn settled_exchange_heading(
    width: &WidthProfile,
    id: BlockId,
    state: ExchangeState,
    measurements: &HeadingMeasurements,
    heading_display: HeadingDisplay,
) -> Result<BufferBlock> {
    let outcome = forge_exchange::ExchangeOutcome::try_from(state).ok();
    let label = exchange_lifecycle_label(state, outcome).unwrap_or(if outcome.is_some() {
        "Thought"
    } else {
        "Thinking"
    });
    let mut summary = format!("● {label}");
    if let Some(elapsed_ms) = measurements.elapsed_ms {
        summary.push(' ');
        summary.push_str(&crate::duration::elapsed_label(elapsed_ms / 1000));
    }
    let heading = compose_heading(
        summary,
        measurements,
        HeadingFiles::None,
        heading_display,
        None,
    );
    heading.render(width.into(), id, outcome.is_some())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Keep byte offsets and section separators valid when counts are missing.
    #[test]
    fn speed_only_workspace_heading_marks_utf8_ranges_and_flattens_errors() {
        let measurements = HeadingMeasurements {
            elapsed_ms: None,
            tools: ToolTally::default(),
            tool_duration_ms: None,
            usage: Default::default(),
            output_tokens: Some(60),
            estimated_model_active_ms: 2_000,
            context_before: None,
            context_after: Some(0),
        };
        let heading = compose_heading(
            "◇ 調査".into(),
            &measurements,
            HeadingFiles::Workspace(PatchStats {
                file_count: 1,
                additions: 23,
                deletions: 8,
            }),
            HeadingDisplay::from_settings(None, Some(true)),
            Some("save\nfailed"),
        );
        assert_eq!(
            heading.text,
            "◇ 調査 │ 1 file · +23 -8 │ 30 tps — save failed"
        );
        let highlights: Vec<_> = heading
            .spans
            .iter()
            .map(|(range, capture)| (&heading.text[range.clone()], *capture))
            .collect();
        assert_eq!(
            highlights,
            [("+23", "ForgeAddRange"), ("-8", "ForgeDeleteRange")]
        );
        let hidden = compose_heading(
            "✓ Ran".into(),
            &measurements,
            HeadingFiles::Agent { changed: 1 },
            HeadingDisplay::from_settings(Some(false), Some(true)),
            None,
        );
        assert_eq!(hidden.text, "✓ Ran │ 1 file changed");
    }
}
