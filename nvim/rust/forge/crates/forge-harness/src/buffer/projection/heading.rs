use std::ops::Range;

use forge_diff::patch::PatchStats;

use crate::exchange::{Exchange, ToolClock};

/// File changes occupy different positions on exchange and child result rows.
pub(crate) enum HeadingFiles {
    /// No file tally is available.
    None,
    /// Workspace line counts beside elapsed time.
    Workspace(PatchStats),
    /// Child file count after the metrics.
    Agent { changed: u64 },
}

/// Measurements of an exchange's activity and response.
#[derive(Debug, serde::Deserialize, serde::Serialize)]
pub(crate) struct HeadingMeasurements {
    /// Measured exchange activity time.
    pub(crate) elapsed_ms: Option<u64>,
    /// Counts of displayed tool calls.
    pub(crate) tools: ToolTally,
    /// Union of known tool execution intervals.
    pub(crate) tool_duration_ms: Option<u64>,
    /// Input totals and output for the provider work covered by response timing.
    pub(crate) usage: crate::provider::usage::TokenUsage,
    /// Output count available for the model-active estimate.
    pub(crate) output_tokens: Option<u64>,
    /// Estimated model-active duration across the exchange.
    pub(crate) estimated_model_active_ms: u64,
    /// Context size before the exchange's first started turn.
    pub(crate) context_before: Option<u64>,
    /// Context size after the exchange's last started turn.
    pub(crate) context_after: Option<u64>,
}

impl HeadingMeasurements {
    /// Sample the section clock and tool intervals at the same instant.
    pub(super) fn live(exchange: &Exchange, clock: &ToolClock, now_ms: i64) -> Self {
        let (context_before, context_after) = exchange.context_endpoints();
        let mut usage = exchange.usage();
        usage.output = exchange.metrics.reported_output_tokens;
        let (output_tokens, estimated_model_active_ms) = exchange.model_throughput_measurement();
        Self {
            elapsed_ms: Some(clock.elapsed(now_ms)),
            tools: exchange.tool_counter.into(),
            tool_duration_ms: exchange.tool_duration_index().elapsed(clock.instant(now_ms)),
            usage,
            output_tokens,
            estimated_model_active_ms,
            context_before,
            context_after,
        }
    }
}

/// Which optional metric sections an exchange heading shows.
///
/// Both flags are global display settings. The default shows token usage and hides context
/// growth, matching the defaults of `show_token_usage` and `show_context_growth`.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) struct HeadingDisplay {
    pub(crate) token_usage: bool,
    pub(crate) context_growth: bool,
}

impl HeadingDisplay {
    /// Show tokens and hide context growth unless the corresponding setting overrides it.
    pub(crate) fn from_settings(token_usage: Option<bool>, context_growth: Option<bool>) -> Self {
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
pub(crate) struct ToolTally {
    pub(crate) successful: usize,
    pub(crate) denied: usize,
    pub(crate) total: usize,
}

impl From<crate::exchange::ToolCounter> for ToolTally {
    fn from(counter: crate::exchange::ToolCounter) -> Self {
        Self {
            successful: counter.completed,
            denied: counter.denied,
            total: counter.total,
        }
    }
}

/// Unwrapped heading and file highlights in UTF-8 byte offsets.
pub(crate) struct HeadingText {
    /// Complete heading including lifecycle and measurements.
    pub(crate) text: String,
    /// File count highlights before wrapping.
    pub(super) spans: Vec<(Range<usize>, &'static str)>,
}

/// Append visible sections to the adapter's lifecycle or identity prefix.
pub(crate) fn compose_heading(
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
    append(tool_count_label(measurements.tools, measurements.tool_duration_ms));
    if display.token_usage {
        let speed = response_speed(measurements.output_tokens, measurements.estimated_model_active_ms);
        append(response_token_label(&measurements.usage, speed));
    }
    if display.context_growth {
        append(context_growth_label(measurements.context_before, measurements.context_after));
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
pub(crate) fn tool_count_label(tally: ToolTally, tool_ms: Option<u64>) -> Option<String> {
    (tally.total > 0).then(|| tool_tally_label(tally, tool_ms, " tools"))
}

/// The one formatter behind every tool summary: `successful/total{noun}`, then the denied
/// count when any, then the occupied duration when known. The Thought heading and its Tools
/// group differ only in `noun`, so their counts and durations cannot drift apart.
pub(super) fn tool_tally_label(tally: ToolTally, tool_ms: Option<u64>, noun: &str) -> String {
    let mut label = format!("{}/{}{noun}", tally.successful, tally.total);
    if tally.denied > 0 {
        label.push_str(&format!(" · ({} denied)", tally.denied));
    }
    if let Some(duration) = tool_ms {
        label.push_str(&format!(" · {}", crate::buffer::duration::duration_label(duration)));
    }
    label
}

/// Format throughput from the same normally completed turns that supplied the active time.
pub(in crate::buffer) fn exchange_speed(interaction: &Exchange) -> Option<String> {
    let (output, duration) = interaction.model_throughput_measurement();
    response_speed(output, duration)
}

/// Abbreviate token counts in headings and compaction rows.
pub(super) fn token_display(tokens: u64) -> String {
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
    usage: &crate::provider::usage::TokenUsage,
    speed: Option<String>,
) -> Option<String> {
    match (token_usage_label(usage), speed) {
        (Some(usage), Some(speed)) => Some(format!("{usage} · {speed}")),
        (Some(text), None) | (None, Some(text)) => Some(text),
        (None, None) => None,
    }
}

/// Format measured output per second for the completed turns.
fn response_speed(output: Option<u64>, duration: u64) -> Option<String> {
    crate::exchange::metrics::timing::tokens_per_second(output, duration)
        .map(|rate| format!("{rate:.0} tps"))
}

/// Format token expenditure as `input (N% cached) -> output`, omitting unavailable counts.
fn token_usage_label(usage: &crate::provider::usage::TokenUsage) -> Option<String> {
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
            HeadingFiles::Workspace(PatchStats { file_count: 1, additions: 23, deletions: 8 }),
            HeadingDisplay::from_settings(None, Some(true)),
            Some("save\nfailed"),
        );
        assert_eq!(heading.text, "◇ 調査 │ 1 file · +23 -8 │ 30 tps — save failed");
        let highlights: Vec<_> = heading.spans.iter()
            .map(|(range, capture)| (&heading.text[range.clone()], *capture))
            .collect();
        assert_eq!(highlights, [("+23", "ForgeAddRange"), ("-8", "ForgeDeleteRange")]);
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
