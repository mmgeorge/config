use forge_buffer::block::{BufferBlock, Decoration, LiveClock, TextPosition, TextRange};
use forge_buffer::check_display::file_bullet;
use forge_buffer::text::BufferText;
use forge_buffer::width::{LayoutWidth, WidthProfile};
use forge_checks::adapter_result::AdapterProgress;
use forge_checks::config::CheckState;
use forge_checks::results::{TestPhase, TestProgress};
use forge_exchange::ExchangeClock;
use serde::Serialize;

use crate::duration::elapsed_label;
use crate::error::Result;

use super::rows::{decorate_status_hint, status_spinner, wrapped_position};

/// One selected command within the current check run.
#[derive(Clone, Debug, Eq, PartialEq, Serialize)]
pub struct CheckCommandActivity {
    /// Configured check name with a non-filter selector label, or normalized command text.
    pub title: String,
    /// Explicit filter selector, displayed separately so status can clip it first.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub filter: Option<String>,
    /// Count of explicitly selected items when several were requested.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub selection: Option<String>,
    /// Full path of an explicit file selector, for width-aware display.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub file: Option<String>,
    /// Command execution interval used by the status timer.
    pub started_at_ms: Option<i64>,
    /// Terminal execution boundary, which freezes the displayed duration.
    pub completed_at_ms: Option<i64>,
    /// Recorded lifecycle, including queued, completed, and unsuccessful commands.
    pub state: CheckState,
    /// Latest message with terminal escapes, diagnostic borders, and source excerpts removed.
    pub output_line: Option<String>,
    /// Structured progress from the active adapter contract.
    pub progress: Option<AdapterProgress>,
}

impl CheckCommandActivity {
    /// Get elapsed execution time when the command has started.
    pub fn elapsed_ms(&self, now_ms: i64) -> Option<u64> {
        self.started_at_ms.map(|started| {
            self.completed_at_ms
                .unwrap_or(now_ms)
                .saturating_sub(started)
                .max(0) as u64
        })
    }
}

/// Check progress reported by the session.
pub struct StatusChecks<Commands> {
    /// Clock of the first running check, absent while every check is queued.
    pub clock: Option<ExchangeClock>,
    /// Counts of finished and selected checks.
    pub counts: (usize, usize),
    /// Selected commands in display order.
    pub commands: Commands,
}

struct CheckRows {
    physical: Vec<String>,
    spinners: Vec<Decoration>,
    next_source_row: usize,
}

impl CheckRows {
    fn append_heading(
        &mut self,
        block: &mut BufferBlock,
        width: &WidthProfile,
        start: usize,
        heading: RenderedCheckHeading,
    ) -> Result<()> {
        let wrapped = width.wrap_plain(&heading.text, 0)?;
        let physical_row = start + self.physical.len();
        for (column, end, capture) in heading.diagnostics {
            let row = self.next_source_row;
            block.metadata.decoration.push(Decoration {
                range: TextRange {
                    start: TextPosition { row, column },
                    end: TextPosition { row, column: end },
                },
                capture: capture.into(),
                priority: 110,
            });
        }
        if heading.running
            && let Some((offset, column)) = wrapped.iter().enumerate().find_map(|(row, text)| {
                text.find('⠋').map(|column| (row, column))
            })
        {
            self.spinners
                .push(status_spinner(physical_row + offset, column, "⠋"));
        }
        if let Some((started_at_ms, anchor)) = heading.clock {
            let (offset, column) = wrapped_position(&wrapped, anchor);
            block.metadata.clocks.push(LiveClock {
                row: physical_row + offset,
                column,
                started_at_ms: Some(started_at_ms),
                base_elapsed_ms: 0,
                countdown_to_ms: None,
                prefix: " · ".into(),
                suffix: String::new(),
                width: None,
                capture: "ForgeStatusHint".into(),
            });
        }
        self.physical.extend(wrapped);
        self.next_source_row += 1;
        Ok(())
    }
}

struct RenderedCheckHeading {
    text: String,
    running: bool,
    clock: Option<(i64, usize)>,
    diagnostics: Vec<(usize, usize, &'static str)>,
}

struct CheckProgress {
    leading: Vec<String>,
    target: Option<String>,
    trailing: Vec<(String, Option<&'static str>)>,
    show_output: bool,
}

impl CheckProgress {
    fn new(command: &CheckCommandActivity) -> Self {
        let mut progress = Self {
            leading: command.selection.iter().cloned().collect(),
            target: None,
            trailing: Vec::new(),
            show_output: true,
        };
        let running = command.state == CheckState::Running;
        let Some(activity) = &command.progress else {
            return progress;
        };
        match activity {
            AdapterProgress::Tests(tests) => progress.add_tests(tests, command.state),
            AdapterProgress::Diagnostics(diagnostics) if running => {
                if diagnostics.phase.is_some() {
                    progress.target = append_phase(
                        &mut progress.leading,
                        diagnostics.phase,
                        diagnostics.message.as_deref(),
                    );
                }
                if let Some(total) = diagnostics.targets_total {
                    let finished = diagnostics.targets_finished;
                    progress
                        .trailing
                        .push((format!("{finished}/{total} targets"), None));
                }
            }
            AdapterProgress::Diagnostics(_) | AdapterProgress::Format(_) => {}
        }
        if running {
            progress.add_findings(activity);
        }
        progress
    }

    fn add_tests(&mut self, tests: &TestProgress, state: CheckState) {
        let running = state == CheckState::Running;
        let failed_cases = state == CheckState::Failed && tests.failed > 0;
        if let Some(total) = tests.total.filter(|_| {
            !matches!(tests.phase, Some(TestPhase::Build | TestPhase::Check))
                && (running || failed_cases)
        }) {
            self.leading.push(format!(
                "{}/{} tests · {} failed",
                tests.finished, total, tests.failed
            ));
            self.show_output = false;
        } else if running {
            self.show_output = tests.phase != Some(TestPhase::Run);
            self.target = append_phase(&mut self.leading, tests.phase, tests.message.as_deref());
        }
    }

    fn add_findings(&mut self, activity: &AdapterProgress) {
        let (errors, warnings) = match activity {
            AdapterProgress::Tests(tests) => (tests.errors, tests.warnings),
            AdapterProgress::Diagnostics(diagnostics) => (diagnostics.errors, diagnostics.warnings),
            AdapterProgress::Format(format) => (format.errors, format.warnings),
        };
        for (count, icon, capture) in [
            (errors, "", "ForgeStatusError"),
            (warnings, "", "ForgeStatusWarning"),
        ] {
            if count > 0 {
                self.trailing
                    .push((format!("{icon} {count}"), Some(capture)));
            }
        }
        if let AdapterProgress::Format(format) = activity
            && (format.total.is_some() || format.reported > 0)
        {
            let files = format.total.map_or_else(
                || format!("{} file outcomes", format.reported),
                |total| format!("{}/{total} files", format.reported),
            );
            self.trailing
                .push((format!("{files} · {} unformatted", format.unformatted), None));
        }
    }

    fn output(&self, command: &CheckCommandActivity) -> Option<String> {
        if !self.show_output
            || matches!(
                command.state,
                CheckState::Pending | CheckState::Passed | CheckState::Skipped
            )
        {
            return None;
        }
        let output = command.output_line.as_deref()?;
        let visible = self.target.as_deref() == Some(output)
            || self.leading.iter().map(String::as_str)
                .chain(self.trailing.iter().map(|(label, _)| label.as_str()))
                .any(|detail| {
                    detail == output
                        || detail
                            .strip_suffix(output)
                            .is_some_and(|prefix| prefix.ends_with(" · "))
                });
        (!visible).then(|| one_line_check_text(output))
    }
}

struct CheckStatusRow<'source> {
    prefix: &'source str,
    filter: Option<&'source str>,
    details: &'source str,
    trailing: &'source str,
    target: Option<&'source str>,
    output: Option<&'source str>,
}

/// Render selected commands in request order, including one bullet row for each file selector.
pub(super) fn append_checks<'a>(
    block: &mut BufferBlock,
    width: &WidthProfile,
    commands: impl Iterator<Item = &'a CheckCommandActivity>,
    last_group: bool,
    now_ms: i64,
    live_clocks: bool,
) -> Result<()> {
    let mut commands = commands.peekable();
    if commands.peek().is_none() {
        return Ok(());
    }
    let start = block.text.row_count();
    let mut rows = CheckRows {
        physical: Vec::new(),
        spinners: Vec::new(),
        next_source_row: start,
    };
    while let Some(command) = commands.next() {
        let last = last_group && commands.peek().is_none();
        let heading = render_heading(command, width, last, now_ms, live_clocks)?;
        rows.append_heading(block, width, start, heading)?;
        if let Some(path) = &command.file {
            let stem = if last { "  " } else { "│ " };
            let layout = LayoutWidth::from(width);
            let bullet = file_bullet(layout.inset(layout.cells(stem, 0)?), path)?;
            rows.physical
                .extend(width.wrap_plain(&format!("{stem}{bullet}"), 0)?);
            rows.next_source_row += 1;
        }
    }
    let mut text = block.text.wire_rows();
    text.extend(rows.physical.iter().map(String::as_str));
    block.text = BufferText::from_rows(text)?;
    // Keep diagnostic captures ahead of spinner overlays in the published block.
    block.metadata.decoration.extend(rows.spinners);
    decorate_status_hint(block, start);
    Ok(())
}

fn render_heading(
    command: &CheckCommandActivity,
    width: &WidthProfile,
    last: bool,
    now_ms: i64,
    live_clocks: bool,
) -> Result<RenderedCheckHeading> {
    let (marker, outcome) = check_marker(command.state);
    let running = command.state == CheckState::Running;
    let live_started = command.started_at_ms.filter(|_| running && live_clocks);
    let elapsed = if live_started.is_some() {
        String::new()
    } else {
        command
            .elapsed_ms(now_ms)
            .map_or_else(String::new, |elapsed| {
                format!(" · {}", elapsed_label(elapsed / 1000))
            })
    };
    let details = CheckProgress::new(command);
    let branch = if last { "└" } else { "├" };
    let prefix = format!("{branch} {marker} {}", one_line_check_text(&command.title));
    let filter = command.filter.as_deref().map(one_line_check_text);
    let leading: String = details
        .leading
        .iter()
        .map(|detail| format!(" · {detail}"))
        .collect();
    let trailing: String = details
        .trailing
        .iter()
        .map(|(label, _)| format!(" · {label}"))
        .collect();
    let output = details.output(command);
    let layout = live_started.map(|_| WidthProfile {
        columns: width.columns.saturating_sub(7).max(16),
        ..width.clone()
    });
    let (text, anchor) = check_status_row_with_anchor(
        layout.as_ref().unwrap_or(width),
        CheckStatusRow {
            prefix: &prefix,
            filter: filter.as_deref(),
            details: &format!("{elapsed}{outcome}{leading}"),
            trailing: &trailing,
            target: details.target.as_deref(),
            output: output.as_deref(),
        },
    )?;
    let diagnostics = details
        .trailing
        .into_iter()
        .filter_map(|(label, capture)| {
            let capture = capture?;
            let column = text.find(&label)?;
            Some((column, column + label.len(), capture))
        })
        .collect();
    Ok(RenderedCheckHeading {
        text,
        running,
        clock: live_started.map(|started| (started, anchor)),
        diagnostics,
    })
}

fn check_marker(state: CheckState) -> (&'static str, &'static str) {
    match state {
        CheckState::Pending => ("○", " · queued"),
        CheckState::Running => ("⠋", ""),
        CheckState::Passed => ("✓", " · passed"),
        CheckState::Failed => ("✗", " · failed"),
        CheckState::Blocked => ("!", " · blocked"),
        CheckState::Interrupted => ("!", " · interrupted"),
        CheckState::Skipped => ("−", " · skipped"),
        CheckState::ConfigurationError => ("✗", " · configuration error"),
        CheckState::ExecutionError => ("✗", " · execution error"),
        CheckState::Stale => ("!", " · stale"),
        CheckState::Stopped => ("!", " · stopped"),
    }
}

/// Fit one check heading to a physical row and return the byte offset immediately after the
/// command title and optional filter, where the live elapsed clock attaches.
fn check_status_row_with_anchor(
    width: &WidthProfile,
    row: CheckStatusRow<'_>,
) -> Result<(String, usize)> {
    let CheckStatusRow {
        prefix,
        filter,
        details,
        trailing,
        target,
        output,
    } = row;
    let display_cells = |text: &str| LayoutWidth::from(width).cells(text, 0);
    let render = |filter: Option<&str>, target: Option<&str>, output: Option<&str>| {
        let mut line = prefix.to_owned();
        if let Some(filter) = filter {
            line.push_str(" · filter ");
            line.push_str(filter);
        }
        let anchor = line.len();
        line.push_str(details);
        if let Some(target) = target {
            line.push_str(" · ");
            line.push_str(target);
        }
        line.push_str(trailing);
        if let Some(output) = output {
            line.push_str(" · ");
            line.push_str(output);
        }
        (line, anchor)
    };
    let (full, anchor) = render(filter, target, output);
    if display_cells(&full)? <= width.columns {
        return Ok((full, anchor));
    }

    if let Some(filter) = filter {
        let (without_filter, _) = render(None, target, output);
        let filter_prefix = " · filter ";
        let occupied = display_cells(&without_filter)? + display_cells(filter_prefix)?;
        if occupied < width.columns {
            let available = width.columns - occupied;
            let clipped = LayoutWidth::from(width)
                .inset(width.columns.saturating_sub(available))
                .clip_plain(filter, "…")?;
            if !clipped.is_empty() {
                let (candidate, candidate_anchor) = render(Some(&clipped), target, output);
                if display_cells(&candidate)? <= width.columns {
                    return Ok((candidate, candidate_anchor));
                }
            }
        }
    }

    let (fixed, fixed_anchor) = render(None, None, None);
    let fixed_cells = display_cells(&fixed)?;
    if fixed_cells >= width.columns {
        let clipped = width.clip_plain(&fixed, "…")?;
        let anchor = if clipped.len() >= fixed_anchor && clipped.is_char_boundary(fixed_anchor) {
            fixed_anchor
        } else {
            clipped.len()
        };
        return Ok((clipped, anchor));
    }

    let separator_cells = display_cells(" · ")?;
    let target_separator = if target.is_some() {
        separator_cells
    } else {
        Default::default()
    };
    let output_separator = if output.is_some() {
        separator_cells
    } else {
        Default::default()
    };
    let flexible_cells = width
        .columns
        .saturating_sub(fixed_cells + target_separator + output_separator);
    let fitted_target = target
        .filter(|_| flexible_cells > 0)
        .map(|target| {
            LayoutWidth::from(width)
                .inset(width.columns.saturating_sub(flexible_cells))
                .clip_plain(target, "…")
        })
        .transpose()?;
    let used_target = fitted_target
        .as_deref()
        .map(display_cells)
        .transpose()?
        .unwrap_or_default();
    let remaining = flexible_cells.saturating_sub(used_target);
    let fitted_output = output
        .filter(|_| remaining > 0)
        .map(|output| {
            LayoutWidth::from(width)
                .inset(width.columns.saturating_sub(remaining))
                .clip_plain(output, "…")
        })
        .transpose()?;
    Ok(render(
        None,
        fitted_target.as_deref(),
        fitted_output.as_deref(),
    ))
}

fn one_line_check_text(text: &str) -> String {
    text.split_whitespace().collect::<Vec<_>>().join(" ")
}

/// Keep compiler phase labels consistent across test and diagnostic adapters.
fn append_phase(
    details: &mut Vec<String>,
    phase: Option<forge_checks::results::TestPhase>,
    message: Option<&str>,
) -> Option<String> {
    let label = match phase {
        Some(TestPhase::Build) => "Building",
        Some(TestPhase::Check) => "Checking",
        Some(TestPhase::Discover) => "Discovering tests",
        Some(TestPhase::Run) => "Running tests",
        None => "Preparing tests",
    };
    details.push(label.into());
    if phase == Some(TestPhase::Run) {
        return None;
    }
    let message = message.map(str::trim)?;
    if message.is_empty() || message.starts_with("{\"") {
        return None;
    }
    Some(one_line_check_text(message))
}

#[cfg(test)]
mod tests {
    use forge_buffer::width::{LayoutWidth, WidthProfile};

    use super::{CheckStatusRow, check_status_row_with_anchor};
    use crate::error::Result;

    // Check filter clipping before target and diagnostic columns on the private width
    // allocator. The service cannot isolate that priority from asynchronous clock updates.
    #[test]
    fn running_check_filter_is_clipped_before_required_status_details() -> Result<()> {
        let width = WidthProfile {
            columns: 114,
            ..WidthProfile::default()
        };
        let row = check_status_row_with_anchor(
            &width,
            CheckStatusRow {
                prefix: "└ ⠋ rust-test",
                filter: Some("parent_report_keeps_child_failure_and_both_shutdown_attempts"),
                details: " · 11s · Building",
                target: Some("forge-provider-antigravity"),
                trailing: " ·  20 ·  4",
                output: None,
            },
        )?
        .0;
        assert!(row.contains("filter parent_report_"));
        assert!(row.ends_with("·  20 ·  4"), "{row}");
        assert!(row.contains("forge-provider-antigravity"), "{row}");
        assert!(LayoutWidth::from(&width).cells(&row, 0)? <= width.columns);
        Ok(())
    }
}
