use crate::error::{Result, ensure};
use forge_buffer::block::{
    BufferBlock, Decoration, LiveClock, StatusHint, StatusPresentation, TargetRange, TextPosition,
    TextRange,
};
use forge_buffer::document::BufferDocument;
use forge_buffer::identity::{BlockId, DocumentId, DocumentRevision, TargetId};
use forge_buffer::patch::BufferSnapshot;
use forge_buffer::text::BufferText;
use forge_buffer::width::{LayoutWidth, WidthProfile};
use forge_markdown::markdown::MarkdownRenderer;

use super::check_display::file_bullet;
use super::projection::TranscriptAction;
use super::transcript::TranscriptRenderer;
use crate::checks::{CheckState, CheckStatus};
use crate::session::state_machine::{ExecutionStatus, SessionPhase, WorkflowActivity};
use crate::timeline::StatusAgent;
use forge_transcript::duration::elapsed_label;

/// Complete status replacement, source removal, or an unrelated transcript update.
#[derive(Default)]
pub(super) enum StatusProjection {
    #[default]
    Unchanged,
    Replace {
        source: String,
        rendered: Box<RenderedStatus>,
    },
    Remove {
        source: String,
    },
}

impl StatusProjection {
    pub fn render(
        entry: &crate::timeline::TimelineEntry,
        width: &WidthProfile,
        now_ms: i64,
    ) -> Result<Self> {
        let Some(view) = StatusView::from_entry(entry) else {
            return Ok(Self::Unchanged);
        };
        Ok(Self::Replace {
            source: view.id.to_owned(),
            rendered: Box::new(view.render(width, now_ms)?),
        })
    }
}

pub(super) const STAGING_BLOCK: &str = "harness:staging";

/// Independent status sections in visual order.
#[derive(Default, PartialEq, Eq)]
struct StatusSlots {
    staging: Option<BufferBlock>,
    todos: Option<BufferBlock>,
    phase: Option<BufferBlock>,
}

/// Native status and action targets retired with their parent presentation.
pub(super) struct StatusDocument {
    id: DocumentId,
    document: BufferDocument,
    slots: StatusSlots,
    source: Option<String>,
    action: Option<(TargetId, TranscriptAction)>,
}

impl StatusDocument {
    pub fn new(parent: &DocumentId) -> Result<Self> {
        let id = DocumentId(format!("{}:status", parent.0));
        Ok(Self {
            document: BufferDocument::new(id.clone(), Vec::new())?,
            id,
            slots: StatusSlots::default(),
            source: None,
            action: None,
        })
    }

    pub fn snapshot(&self) -> BufferSnapshot {
        self.document.snapshot()
    }

    pub fn revision(&self) -> DocumentRevision {
        self.document.revision()
    }

    pub fn id(&self) -> &DocumentId {
        &self.id
    }

    pub fn apply(&mut self, projection: StatusProjection) -> Result<()> {
        let (source, rendered) = match projection {
            StatusProjection::Unchanged => return Ok(()),
            StatusProjection::Remove { source } => return self.remove(&source),
            StatusProjection::Replace { source, rendered } => (source, rendered),
        };
        self.set_phase(rendered.block)?;
        self.source = Some(source);
        self.action = rendered.action;
        Ok(())
    }

    pub fn clear(&mut self) -> Result<()> {
        self.set_phase(None)?;
        self.source = None;
        self.action = None;
        Ok(())
    }

    /// Update only the input rows and their adjacent separator.
    pub fn set_staging(&mut self, staging: Option<BufferBlock>) -> Result<()> {
        ensure!(
            staging
                .as_ref()
                .is_none_or(|block| block.id.0 == STAGING_BLOCK),
            "staging has the wrong block identity"
        );
        self.compose(StatusSlots {
            staging,
            todos: self.slots.todos.clone(),
            phase: self.slots.phase.clone(),
        })
    }

    /// Keep one physical row per todo so the spinner overlay keeps its byte offsets
    /// when the editor wraps long rows at a narrow window width.
    pub fn set_todos(&mut self, todos: &[forge_provider_api::Todo]) -> Result<()> {
        use forge_provider_api::TodoStatus;

        let block = if todos.is_empty() {
            None
        } else {
            let mut rows = vec!["Todos".to_owned()];
            let mut decoration = Vec::new();
            for todo in todos {
                let marker = match todo.status {
                    TodoStatus::Pending => "○",
                    TodoStatus::InProgress => {
                        decoration.push(status_spinner(rows.len(), 0, "◐"));
                        "◐"
                    }
                    TodoStatus::Completed => "✓",
                };
                rows.push(format!("{marker} {}", todo.text.replace(['\r', '\n'], " ")));
            }
            let mut block = BufferBlock {
                id: BlockId("harness:todos".into()),
                text: BufferText::from_rows(rows)?,
                metadata: Default::default(),
            };
            block.metadata.decoration = decoration;
            Some(block)
        };
        self.compose(StatusSlots {
            staging: self.slots.staging.clone(),
            todos: block,
            phase: self.slots.phase.clone(),
        })
    }

    /// Preserve input and todo rows across phase changes.
    fn set_phase(&mut self, phase: Option<BufferBlock>) -> Result<()> {
        self.compose(StatusSlots {
            staging: self.slots.staging.clone(),
            todos: self.slots.todos.clone(),
            phase,
        })
    }

    /// Commit occupied slots in order with one gap between neighboring blocks.
    fn compose(&mut self, slots: StatusSlots) -> Result<()> {
        if self.slots == slots {
            return Ok(());
        }
        let mut blocks = Vec::new();
        let mut previous = None;
        for (name, block) in [
            ("staging", &slots.staging),
            ("todos", &slots.todos),
            ("phase", &slots.phase),
        ] {
            let Some(block) = block else { continue };
            if let Some(previous) = previous {
                blocks.push(BufferBlock {
                    id: BlockId(format!("{}:{previous}-gap", self.id.0)),
                    text: BufferText::from_rows([""])?,
                    metadata: Default::default(),
                });
            }
            blocks.push(block.clone());
            previous = Some(name);
        }
        self.document.edit(0..self.document.block_count(), blocks)?;
        self.slots = slots;
        Ok(())
    }

    pub fn remove(&mut self, source: &str) -> Result<()> {
        if self.source.as_deref() == Some(source) {
            self.clear()?;
        }
        Ok(())
    }

    pub fn action(
        &self,
        document: &DocumentId,
        revision: DocumentRevision,
        target: &TargetId,
    ) -> Result<TranscriptAction> {
        ensure!(
            *document == self.id && revision == self.document.revision(),
            "status document revision changed"
        );
        let (current, action) = self.action.as_ref().ok_or_else(|| {
            crate::error::HarnessError::Rejected("status is not actionable".to_owned())
        })?;
        ensure!(current == target, "status action changed");
        Ok(action.clone())
    }
}

/// Main workflow status and independent check progress for one live session.
pub(super) struct StatusView<'source> {
    /// Stable status block identity in the session presentation.
    pub id: &'source str,
    /// Provider or plan phase, unaffected by background check updates.
    pub status: &'source SessionPhase,
    /// Unfinished managed child exchanges across this session, in delegation order.
    pub agents: &'source [StatusAgent],
    /// Whether the current reasoning preview is visible.
    pub status_thoughts: bool,
    /// Running and queued checks without their retained logs or history.
    pub checks: Option<&'source CheckStatus>,
}

impl<'source> StatusView<'source> {
    pub(super) fn from_entry(entry: &'source crate::timeline::TimelineEntry) -> Option<Self> {
        let crate::timeline::TimelineEntry::Status {
            id,
            status,
            agents,
            status_thoughts,
            checks,
            ..
        } = entry
        else {
            return None;
        };
        Some(Self {
            id,
            status,
            agents,
            status_thoughts: *status_thoughts,
            checks: checks.as_ref(),
        })
    }

    /// Render status and side activity in one block so timers and layout commit atomically.
    pub fn render(&self, width: &WidthProfile, now_ms: i64) -> Result<RenderedStatus> {
        self.render_rows(width, now_ms, None)
    }

    /// An inline discussion has no separate timeline heading for the exchange's tools.
    pub(super) fn render_rows(
        &self,
        width: &WidthProfile,
        now_ms: i64,
        inline_tools: Option<forge_transcript::heading::ToolTally>,
    ) -> Result<RenderedStatus> {
        let Self {
            id,
            status,
            agents,
            status_thoughts,
            checks,
        } = *self;
        let idle = matches!(status, SessionPhase::Idle);
        if idle && checks.is_none() && agents.is_empty() {
            return Ok(RenderedStatus {
                block: None,
                action: None,
            });
        }
        let live_clocks = inline_tools.is_none();
        let standalone_checks = checks.filter(|_| idle);
        // An idle root with only running children has no phase of its own to report, so the
        // agents heading takes the primary row, as the check heading does for idle checks.
        let delegating = idle && checks.is_none();
        let (mut text, primary_clock) = if let Some(checks) = standalone_checks {
            match checks.first_running() {
                Some(run) if live_clocks && run.started_at_ms.is_some() => (
                    "Working".into(),
                    Some(LiveClock {
                        row: 0,
                        column: "Working".len(),
                        started_at_ms: run.started_at_ms,
                        base_elapsed_ms: run.duration_ms,
                        countdown_to_ms: None,
                        prefix: " · ".into(),
                        suffix: String::new(),
                        width: None,
                        capture: "ForgeTimelineStatus".into(),
                    }),
                ),
                Some(run) => (
                    format!("Working · {}", elapsed_label(run.elapsed_ms(now_ms) / 1000)),
                    None,
                ),
                None => ("Checks queued".into(), None),
            }
        } else if delegating {
            (agents_heading(agents), None)
        } else {
            primary_text_with_clock(status, now_ms, live_clocks)
        };
        if let Some(tools) = inline_tools
            && matches!(status, SessionPhase::Working { .. })
        {
            text.push_str(" · ");
            text.push_str(&forge_transcript::heading::tool_tally_label(
                tools, None, " tools",
            ));
        }
        if let Some((finished, total)) = checks
            .map(CheckStatus::counts)
            .filter(|(_, total)| *total > 0)
        {
            text = format!("{text} · {finished}/{total} checks finished");
        }
        // Both phases keep the status area's height until the interrupted exchange settles.
        let stopping = matches!(
            status,
            SessionPhase::Stopping { .. }
                | SessionPhase::Finalizing {
                    outcome: Some(crate::exchange::ExchangeOutcome::Cancelled),
                    ..
                }
        );
        let mut block =
            TranscriptRenderer::new(width)?.literal(BlockId(id.to_owned()), &text, 0)?;
        if let Some(mut clock) = primary_clock {
            let (row, column) = map_wrapped_offset(&block.text.wire_rows(), 0, clock.column);
            clock.row = row;
            clock.column = column;
            block.metadata.clocks.push(clock);
        }
        block.metadata.status = Some(StatusPresentation {
            row: 0,
            animated: idle || status.animated(),
            handoff: matches!(
                status,
                SessionPhase::Working {
                    activity: WorkflowActivity::HandingOff,
                    ..
                }
            ),
            stopping,
            hint: if idle {
                Some(StatusHint::Working)
            } else {
                match status {
                    SessionPhase::Working { .. }
                    | SessionPhase::RetryingPlanGeneration { .. }
                    | SessionPhase::RetryingProvider { .. }
                    | SessionPhase::WaitingForAgent { .. } => Some(StatusHint::Working),
                    SessionPhase::AwaitingInput { .. } => Some(StatusHint::Question),
                    SessionPhase::AwaitingApproval { .. } => Some(StatusHint::Permission),
                    SessionPhase::AwaitingPlanReview { .. } => Some(StatusHint::Review),
                    _ => None,
                }
            },
        });
        let action = bind_action(&mut block, id, status);
        if let Some(checks) = checks {
            append_checks(
                &mut block,
                width,
                checks,
                agents.is_empty(),
                now_ms,
                live_clocks,
            )?;
        }
        if !agents.is_empty() {
            // The primary row already names running agents when the root is idle or waiting for
            // them, so only a root with other work introduces the branch with its own heading. A
            // stopping root lists its children as a waiting one does: a heading added by the
            // interrupt made the status one row taller just before the children left it.
            let heading = !delegating
                && !stopping
                && (checks.is_some() || !matches!(status, SessionPhase::WaitingForAgent { .. }));
            append_agents(&mut block, agents, heading, now_ms, width, live_clocks)?;
        }
        if status_thoughts
            && let SessionPhase::Working {
                reasoning_summary: Some(summary),
                ..
            } = status
        {
            append_reasoning_preview(&mut block, summary, width, inline_tools.is_some())?;
        }
        Ok(RenderedStatus {
            block: Some(block),
            action,
        })
    }
}

/// Map a byte offset in unwrapped text onto wrapped physical rows with uniform continuation indent.
fn map_wrapped_offset(rows: &[&str], continuation_indent: usize, byte_offset: usize) -> (usize, usize) {
    let mut consumed = 0;
    for (row_index, row) in rows.iter().enumerate() {
        let indent = if row_index == 0 {
            0
        } else {
            continuation_indent.min(row.len())
        };
        let row_bytes = row.len().saturating_sub(indent);
        if byte_offset <= consumed + row_bytes {
            let column = indent + (byte_offset - consumed);
            if row.is_char_boundary(column) {
                return (row_index, column);
            }
        }
        consumed += row_bytes;
    }
    let last = rows.len().saturating_sub(1);
    (last, rows.get(last).map_or(0, |row| row.len()))
}

/// Status rows and their optional plan-review action.
pub(super) struct RenderedStatus {
    /// Complete status block, including independent check progress.
    pub block: Option<BufferBlock>,
    /// Action owned by the primary status line.
    pub action: Option<(TargetId, TranscriptAction)>,
}

/// Mark a running status glyph for the editor's animated overlay.
fn status_spinner(row: usize, column: usize, marker: &str) -> Decoration {
    Decoration {
        range: TextRange {
            start: TextPosition { row, column },
            end: TextPosition {
                row,
                column: column + marker.len(),
            },
        },
        capture: "ForgeTimelineStatusSpinner".into(),
        priority: 110,
    }
}

fn primary_text_with_clock(
    status: &SessionPhase,
    now_ms: i64,
    live_clocks: bool,
) -> (String, Option<LiveClock>) {
    match status {
        SessionPhase::Idle => ("Idle".into(), None),
        SessionPhase::Paused { waiting: None } => ("Paused".into(), None),
        SessionPhase::Paused {
            waiting: Some(crate::session::state_machine::PausedWait::PlanReview { .. }),
        } => ("Paused · plan review waits · /task resume".into(), None),
        SessionPhase::Blocked { reason } => (
            format!("Blocked · {reason} · /task resume · /task clear"),
            None,
        ),
        // The reader is not shown the interval a collection takes: a cancelled turn reads as
        // stopped at once, and a turn stopped to run again keeps reading as work.
        SessionPhase::Stopping {
            collection,
            cancelled,
        } => (
            match collection.overdue_label() {
                Some(overdue) => overdue.into(),
                None if *cancelled => "Stopped".into(),
                None => "Working".into(),
            },
            None,
        ),
        SessionPhase::Compacting { started_at_ms, .. } => {
            if live_clocks {
                (
                    "Compacting".into(),
                    Some(LiveClock {
                        row: 0,
                        column: "Compacting".len(),
                        started_at_ms: Some(*started_at_ms),
                        base_elapsed_ms: 0,
                        countdown_to_ms: None,
                        prefix: " · ".into(),
                        suffix: String::new(),
                        width: None,
                        capture: "ForgeTimelineStatus".into(),
                    }),
                )
            } else {
                let elapsed_seconds = status.elapsed_ms(now_ms) / 1_000;
                (
                    format!("Compacting · {}", elapsed_label(elapsed_seconds)),
                    None,
                )
            }
        }
        SessionPhase::Finalizing { outcome, error, .. } => {
            let label = finalization_label(*outcome);
            (
                error
                    .as_ref()
                    .map_or_else(|| label.into(), |error| format!("{label} failed · {error}")),
                None,
            )
        }
        // The hand-off has no clock of its own; its successor publishes the first one.
        SessionPhase::Working {
            activity: WorkflowActivity::HandingOff,
            ..
        } => (WorkflowActivity::HandingOff.active_label().into(), None),
        SessionPhase::Working {
            started_at_ms,
            duration_ms,
            activity,
            execution,
            ..
        } => {
            if live_clocks && let Some(started_at_ms) = *started_at_ms {
                let phase = activity.active_label();
                let text = working_status_text_live(*activity, execution.as_deref());
                (
                    text,
                    Some(LiveClock {
                        row: 0,
                        column: phase.len(),
                        started_at_ms: Some(started_at_ms),
                        base_elapsed_ms: *duration_ms,
                        countdown_to_ms: None,
                        prefix: " · ".into(),
                        suffix: String::new(),
                        width: None,
                        capture: "ForgeTimelineStatus".into(),
                    }),
                )
            } else {
                let elapsed_seconds = status.elapsed_ms(now_ms) / 1_000;
                (
                    working_status_text(elapsed_seconds, *activity, execution.as_deref()),
                    None,
                )
            }
        }
        SessionPhase::AwaitingInput { .. } => ("Waiting for your answer".into(), None),
        SessionPhase::AwaitingApproval { .. } => ("Waiting for your approval".into(), None),
        SessionPhase::AwaitingPlanReview { revision, .. } => (
            format!("Waiting for plan review · revision {revision}"),
            None,
        ),
        SessionPhase::RetryingPlanGeneration {
            started_at_ms,
            duration_ms,
            activity,
            ..
        } => {
            let phase = activity.active_label();
            if live_clocks && let Some(started_at_ms) = *started_at_ms {
                (
                    phase.into(),
                    Some(LiveClock {
                        row: 0,
                        column: phase.len(),
                        started_at_ms: Some(started_at_ms),
                        base_elapsed_ms: *duration_ms,
                        countdown_to_ms: None,
                        prefix: " · ".into(),
                        suffix: String::new(),
                        width: None,
                        capture: "ForgeTimelineStatus".into(),
                    }),
                )
            } else {
                let elapsed = status.elapsed_ms(now_ms) / 1_000;
                (format!("{phase} · {}", elapsed_label(elapsed)), None)
            }
        }
        SessionPhase::RetryingProvider { retry, activity } => {
            let label = format!(
                "{} · retry {}/{}",
                activity.active_label(),
                retry.attempt,
                retry.max_attempts
            );
            match retry.retry_at_ms {
                Some(deadline) if live_clocks => {
                    let column = label.len();
                    (
                        label,
                        Some(LiveClock {
                            row: 0,
                            column,
                            started_at_ms: None,
                            base_elapsed_ms: 0,
                            countdown_to_ms: Some(deadline),
                            prefix: " · retrying in ".into(),
                            suffix: String::new(),
                            width: None,
                            capture: "ForgeTimelineStatus".into(),
                        }),
                    )
                }
                Some(deadline) => (
                    format!(
                        "{label} · retrying in {}s",
                        (deadline.saturating_sub(now_ms).max(0) as u64).div_ceil(1000)
                    ),
                    None,
                ),
                None => (label, None),
            }
        }
        SessionPhase::PlanningFailed { reason, .. } => {
            (format!("Planning stopped · {reason}"), None)
        }
        SessionPhase::WaitingForAgent { agent_count: 0 } => ("Working".into(), None),
        SessionPhase::WaitingForAgent { agent_count: 1 } => {
            ("Working · 1 agent running".into(), None)
        }
        SessionPhase::WaitingForAgent { agent_count } => {
            (format!("Working · {agent_count} agents running"), None)
        }
    }
}

fn bind_action(
    block: &mut BufferBlock,
    id: &str,
    status: &SessionPhase,
) -> Option<(TargetId, TranscriptAction)> {
    let mut action = None;
    if let SessionPhase::AwaitingPlanReview { plan_id, .. } = status {
        block.metadata.decoration.push(Decoration {
            range: TextRange {
                start: TextPosition { row: 0, column: 0 },
                end: TextPosition {
                    row: block.text.row_count(),
                    column: 0,
                },
            },
            capture: "ForgeTimelineStatus".into(),
            priority: 100,
        });
        let target = TargetId(format!("{id}:review-plan"));
        block.metadata.target.push(TargetRange {
            id: target.clone(),
            range: TextRange {
                start: TextPosition { row: 0, column: 0 },
                end: TextPosition {
                    row: block.text.row_count(),
                    column: 0,
                },
            },
        });
        action = Some((
            target,
            TranscriptAction::Plan {
                plan_id: plan_id.clone(),
                revision: None,
            },
        ));
    } else if matches!(
        status,
        SessionPhase::Working { .. } | SessionPhase::AwaitingInput { .. }
    ) {
        let role = if matches!(status, SessionPhase::Working { .. }) {
            "working"
        } else {
            "question"
        };
        block.metadata.target.push(TargetRange {
            id: TargetId(format!("{id}:{role}")),
            range: TextRange {
                start: TextPosition { row: 0, column: 0 },
                end: TextPosition {
                    row: block.text.row_count(),
                    column: 0,
                },
            },
        });
    }
    action
}

/// Render selected commands with live progress and failure causes on their heading rows.
///
/// File selectors reserve a bullet from the start, independently of command progress.
struct CheckStatusRow<'source> {
    prefix: &'source str,
    filter: Option<&'source str>,
    details: &'source str,
    trailing: &'source str,
    target: Option<&'source str>,
    output: Option<&'source str>,
}

/// Fit one check heading to a physical row, shortening its filter before other details.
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

fn append_checks(
    block: &mut BufferBlock,
    width: &WidthProfile,
    checks: &CheckStatus,
    last_group: bool,
    now_ms: i64,
    live_clocks: bool,
) -> Result<()> {
    use crate::checks::adapter::{AdapterProgress, events::TestPhase};

    let mut commands = checks.commands().peekable();
    if commands.peek().is_none() {
        return Ok(());
    }
    let mut lines = Vec::new();
    let mut running_rows = Vec::new();
    let mut running_clocks = Vec::<(usize, usize, i64)>::new();
    let mut diagnostic_decorations = Vec::new();
    while let Some(command) = commands.next() {
        let last = last_group && commands.peek().is_none();
        let branch = if last { "└" } else { "├" };
        let (marker, outcome) = match command.state {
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
        };
        let running = command.state == CheckState::Running;
        let live_started = if running && live_clocks {
            command.started_at_ms
        } else {
            None
        };
        let elapsed = if live_started.is_some() {
            String::new()
        } else {
            command
                .elapsed_ms(now_ms)
                .map_or_else(String::new, |elapsed| {
                    format!(" · {}", elapsed_label(elapsed / 1000))
                })
        };
        if running {
            running_rows.push(lines.len());
        }
        let mut details = Vec::new();
        let mut trailing_details = Vec::new();
        if let Some(selection) = &command.selection {
            details.push(selection.clone());
        }
        let mut target = None;
        let mut show_output = true;
        if let Some(AdapterProgress::Tests(tests)) = &command.progress {
            let failed_cases = command.state == CheckState::Failed && tests.failed > 0;
            if let Some(total) = tests.total.filter(|_| {
                !matches!(tests.phase, Some(TestPhase::Build | TestPhase::Check))
                    && (running || failed_cases)
            }) {
                details.push(format!(
                    "{}/{} tests · {} failed",
                    tests.finished, total, tests.failed
                ));
                show_output = false;
            } else if running {
                show_output = tests.phase != Some(TestPhase::Run);
                target = append_phase(&mut details, tests.phase, tests.message.as_deref());
            }
        }
        if running {
            if let Some(AdapterProgress::Diagnostics(diagnostics)) = &command.progress {
                if diagnostics.phase.is_some() {
                    target = append_phase(
                        &mut details,
                        diagnostics.phase,
                        diagnostics.message.as_deref(),
                    );
                }
                if let Some(total) = diagnostics.targets_total {
                    trailing_details
                        .push(format!("{}/{total} targets", diagnostics.targets_finished));
                }
            }
            if let Some(progress) = &command.progress {
                let (errors, warnings) = match progress {
                    AdapterProgress::Tests(tests) => (tests.errors, tests.warnings),
                    AdapterProgress::Diagnostics(diagnostics) => {
                        (diagnostics.errors, diagnostics.warnings)
                    }
                    AdapterProgress::Format(format) => (format.errors, format.warnings),
                };
                for (count, icon, capture) in [
                    (errors, "", "ForgeStatusError"),
                    (warnings, "", "ForgeStatusWarning"),
                ] {
                    if count > 0 {
                        let label = format!("{icon} {count}");
                        diagnostic_decorations.push((lines.len(), label.clone(), capture));
                        trailing_details.push(label);
                    }
                }
            }
            if let Some(AdapterProgress::Format(format)) = &command.progress
                && (format.total.is_some() || format.reported > 0)
            {
                let files = format.total.map_or_else(
                    || format!("{} file outcomes", format.reported),
                    |total| format!("{}/{total} files", format.reported),
                );
                trailing_details.push(format!("{files} · {} unformatted", format.unformatted));
            }
        }
        let output = if show_output
            && !matches!(
                command.state,
                CheckState::Pending | CheckState::Passed | CheckState::Skipped
            )
            && let Some(output_line) = &command.output_line
            && !details.iter().any(|detail| {
                detail == output_line || detail.ends_with(&format!(" · {output_line}"))
            })
            && target.as_deref() != Some(output_line.as_str())
            && !trailing_details.iter().any(|detail| {
                detail == output_line || detail.ends_with(&format!(" · {output_line}"))
            }) {
            Some(one_line_check_text(output_line))
        } else {
            None
        };
        let details: String = details
            .iter()
            .map(|detail| format!(" · {detail}"))
            .collect();
        let trailing_details: String = trailing_details
            .iter()
            .map(|detail| format!(" · {detail}"))
            .collect();
        let row_width = if live_started.is_some() {
            WidthProfile {
                columns: width.columns.saturating_sub(7).max(16),
                ..width.clone()
            }
        } else {
            width.clone()
        };
        let (line, clock_anchor) = check_status_row_with_anchor(
            &row_width,
            CheckStatusRow {
                prefix: &format!("{branch} {marker} {}", one_line_check_text(&command.title)),
                filter: command
                    .filter
                    .as_deref()
                    .map(one_line_check_text)
                    .as_deref(),
                details: &format!("{elapsed}{outcome}{details}"),
                trailing: &trailing_details,
                target: target.as_deref(),
                output: output.as_deref(),
            },
        )?;
        if let Some(started_at_ms) = live_started {
            running_clocks.push((lines.len(), clock_anchor, started_at_ms));
        }
        for (row, label, capture) in diagnostic_decorations
            .iter()
            .filter(|(row, _, _)| *row == lines.len())
        {
            if let Some(column) = line.find(label) {
                block.metadata.decoration.push(Decoration {
                    range: TextRange {
                        start: TextPosition {
                            row: block.text.row_count() + *row,
                            column,
                        },
                        end: TextPosition {
                            row: block.text.row_count() + *row,
                            column: column + label.len(),
                        },
                    },
                    capture: (*capture).into(),
                    priority: 110,
                });
            }
        }
        lines.push(line);
        if let Some(path) = &command.file {
            let stem = if last { "  " } else { "│ " };
            let layout = LayoutWidth::from(width);
            let bullet = file_bullet(layout.inset(layout.cells(stem, 0)?), path)?;
            lines.push(format!("{stem}{bullet}"));
        }
    }
    let rendered = TranscriptRenderer::new(width)?.literal(
        BlockId(format!("{}:checks", block.id.0)),
        &lines.join("\n"),
        0,
    )?;
    let start = block.text.row_count();
    let mut rendered_row = start;
    for (source_row, line) in lines.iter().enumerate() {
        let wrapped = width.wrap_plain(line, 0)?;
        if running_rows.contains(&source_row) {
            for (offset, row) in wrapped.iter().enumerate() {
                if let Some(column) = row.find('⠋') {
                    block.metadata.decoration.push(status_spinner(
                        rendered_row + offset,
                        column,
                        "⠋",
                    ));
                    break;
                }
            }
        }
        if let Some(&(_, anchor_bytes, started_at_ms)) = running_clocks
            .iter()
            .find(|(row, _, _)| *row == source_row)
        {
            let wrapped_refs = wrapped.iter().map(String::as_str).collect::<Vec<_>>();
            let (offset, column) = map_wrapped_offset(&wrapped_refs, 0, anchor_bytes);
            block.metadata.clocks.push(LiveClock {
                row: rendered_row + offset,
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
        rendered_row += wrapped.len();
    }
    let mut rows = block.text.wire_rows();
    rows.extend(rendered.text.wire_rows());
    block.text = BufferText::from_rows(rows)?;
    block.metadata.decoration.push(Decoration {
        range: TextRange {
            start: TextPosition {
                row: start,
                column: 0,
            },
            end: TextPosition {
                row: block.text.row_count(),
                column: 0,
            },
        },
        capture: "ForgeStatusHint".into(),
        priority: 100,
    });
    Ok(())
}

/// Count running children for the agents branch heading.
fn agents_heading(agents: &[StatusAgent]) -> String {
    format!("Agents · {} running", agents.len())
}

/// Keep compiler phase labels consistent across test and diagnostic adapters.
fn append_phase(
    details: &mut Vec<String>,
    phase: Option<forge_checks::results::TestPhase>,
    message: Option<&str>,
) -> Option<String> {
    use forge_checks::results::TestPhase;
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
    Some(message.split_whitespace().collect::<Vec<_>>().join(" "))
}

/// Group live children by profile and model, keeping their activity in aligned status rows.
fn append_agents(
    block: &mut BufferBlock,
    agents: &[StatusAgent],
    heading: bool,
    now_ms: i64,
    width: &WidthProfile,
    live_clocks: bool,
) -> Result<()> {
    struct DisplayAgent<'agent> {
        agent: &'agent StatusAgent,
        profile: &'agent str,
        number: usize,
        model: &'agent str,
        elapsed: String,
        live_clock: Option<(i64, u64)>,
        tools: String,
        thought: Option<(BufferBlock, String)>,
    }

    let mut rows = block
        .text
        .wire_rows()
        .into_iter()
        .map(str::to_owned)
        .collect::<Vec<_>>();
    let start = rows.len();
    let mut display_agents = Vec::with_capacity(agents.len());
    for agent in agents {
        let (profile, number) = agent.display_identity();
        let live_clock = if live_clocks && !agent.starting {
            match agent.clock {
                crate::exchange::ExchangeClock::Running {
                    elapsed_ms,
                    started_at_ms,
                } => Some((started_at_ms, elapsed_ms)),
                crate::exchange::ExchangeClock::Paused { .. } => None,
            }
        } else {
            None
        };
        let elapsed = if agent.starting {
            "starting".to_owned()
        } else if live_clock.is_some() {
            String::new()
        } else {
            elapsed_label(agent.elapsed_ms(now_ms) / 1000)
        };
        let tools = format!("{}/{}", agent.tool_completed, agent.tool_total);
        let thought = agent
            .reasoning_summary
            .as_deref()
            .map(|summary| {
                MarkdownRenderer::styled_sentence(
                    BlockId(format!(
                        "{}:agent:{}:thought",
                        block.id.0, agent.exchange_id
                    )),
                    reasoning_preview_source(summary),
                    width,
                )
            })
            .transpose()?
            .flatten()
            .map(|thought| {
                let text = thought
                    .block
                    .text
                    .row(0)
                    .expect("styled sentence has one row")
                    .to_owned();
                (thought.block, text)
            });
        display_agents.push(DisplayAgent {
            agent,
            profile,
            number,
            model: agent.model_label.as_deref().unwrap_or(""),
            elapsed,
            live_clock,
            tools,
            thought,
        });
    }

    let single_agent = display_agents.len() == 1;
    let mut groups = Vec::<(usize, String, String, Vec<usize>)>::new();
    for (index, display) in display_agents.iter().enumerate() {
        let model = display.model.to_owned();
        let group = groups.iter_mut().find(|group| {
            group.0 == display.agent.depth && group.1 == display.profile && group.2 == model
        });
        if let Some(group) = group {
            group.3.push(index);
        } else {
            groups.push((
                display.agent.depth,
                display.profile.to_owned(),
                model,
                vec![index],
            ));
        }
    }

    if heading && !single_agent {
        rows.push(format!("└ {}", agents_heading(agents)));
    }

    let number_width = display_agents
        .iter()
        .map(|agent| width.cells(&format!("#{}", agent.number), 0))
        .collect::<std::result::Result<Vec<_>, _>>()?
        .into_iter()
        .max()
        .unwrap_or_default();
    let elapsed_width = display_agents
        .iter()
        .map(|agent| {
            if agent.live_clock.is_some() {
                Ok(4)
            } else {
                width.cells(&agent.elapsed, 0)
            }
        })
        .collect::<std::result::Result<Vec<_>, _>>()?
        .into_iter()
        .max()
        .unwrap_or_default();
    let tools_width = display_agents
        .iter()
        .map(|agent| width.cells(&agent.tools, 0))
        .collect::<std::result::Result<Vec<_>, _>>()?
        .into_iter()
        .max()
        .unwrap_or_default();
    let has_thoughts = display_agents.iter().any(|agent| agent.thought.is_some());
    let mut fixed_prefix = String::from("◐  ");
    fixed_prefix.push_str(&" ".repeat(number_width));
    fixed_prefix.push(' ');
    fixed_prefix.push_str(&" ".repeat(elapsed_width));
    fixed_prefix.push_str(" · ");
    fixed_prefix.push_str(&" ".repeat(tools_width));
    let fixed_width = width.cells(&fixed_prefix, 0)?;
    let deepest_group = groups.iter().map(|group| group.0).max().unwrap_or_default();
    let row_indent = deepest_group.saturating_mul(2) + 4;
    let available_width = width.columns.saturating_sub(row_indent);
    let two_column_width = available_width.saturating_sub(4) / 2;
    let use_two_columns = !single_agent && fixed_width <= two_column_width;
    let thought_widths = if use_two_columns && has_thoughts {
        let flexible = available_width.saturating_sub(fixed_width * 2 + 4);
        let widest_left_thought = groups
            .iter()
            .flat_map(|group| group.3.iter().step_by(2))
            .filter_map(|index| {
                display_agents[*index]
                    .thought
                    .as_ref()
                    .map(|(_, text)| text)
            })
            .map(|thought| width.cells(thought, 0))
            .collect::<std::result::Result<Vec<_>, _>>()?
            .into_iter()
            .max()
            .unwrap_or_default();
        let preview_space = flexible.saturating_sub(6);
        if preview_space == 0 {
            (0, 0)
        } else {
            let left = widest_left_thought.min(preview_space / 2);
            (left, preview_space - left)
        }
    } else if !single_agent && !use_two_columns && has_thoughts {
        (available_width.saturating_sub(fixed_width + 3), 0)
    } else {
        (0, 0)
    };
    if single_agent {
        let agent = &mut display_agents[0];
        let depth = agent.agent.depth;
        let row_number = rows.len();
        let mut row = format!(
            "{}└ ◐ {} #{}",
            "  ".repeat(depth),
            agent.profile,
            agent.number
        );
        if !agent.model.is_empty() {
            row.push_str(&format!(" · {}", agent.model));
        }
        let reserved_clock_cells = if let Some((started_at_ms, base_elapsed_ms)) = agent.live_clock
        {
            block.metadata.clocks.push(LiveClock {
                row: row_number,
                column: row.len(),
                started_at_ms: Some(started_at_ms),
                base_elapsed_ms,
                countdown_to_ms: None,
                prefix: " · ".into(),
                suffix: String::new(),
                width: None,
                capture: "ForgeStatusHint".into(),
            });
            row.push_str(&format!(" · {}", agent.tools));
            7
        } else {
            row.push_str(&format!(" · {} · {}", agent.elapsed, agent.tools));
            0
        };
        let max_thought_width = width
            .columns
            .saturating_sub(width.cells(&row, 0)? + reserved_clock_cells + 3);
        let separator = agent.thought.is_some() && max_thought_width > 0;
        let thought_column = if separator {
            row.push_str(" · ");
            Some(row.len())
        } else {
            None
        };
        if let (Some((thought, source)), Some(column)) = (agent.thought.take(), thought_column) {
            let preview = append_inline_thought(
                block,
                row_number,
                column,
                thought,
                &source,
                max_thought_width,
                width,
            )?;
            row.push_str(&preview);
        }
        block.metadata.decoration.push(status_spinner(
            row_number,
            row.find('◐').expect("agent row contains its spinner"),
            "◐",
        ));
        rows.push(row);
    } else {
        for (group_index, (depth, profile, model, indexes)) in groups.iter().enumerate() {
            {
                let last = groups[group_index + 1..]
                    .iter()
                    .take_while(|later| later.0 >= *depth)
                    .all(|later| later.0 > *depth);
                let branch = if last { "└" } else { "├" };
                let model_label = if model.is_empty() {
                    profile.clone()
                } else {
                    format!("{profile} · {model}")
                };
                rows.push(format!(
                    "{}{branch} {model_label}",
                    "  ".repeat(*depth + usize::from(heading))
                ));
            }

            for pair in indexes.chunks(if use_two_columns { 2 } else { 1 }) {
                let row_number = rows.len();
                let mut row = "  ".repeat(*depth + 2);
                let left_width =
                    fixed_width + usize::from(thought_widths.0 > 0) * 3 + thought_widths.0;
                let mut left_clock_cells = 0;
                for (side, index) in pair.iter().enumerate() {
                    let agent = &mut display_agents[*index];
                    let preview_width = if side == 0 {
                        thought_widths.0
                    } else {
                        let right_start = (*depth + 2) * 2 + left_width + 4;
                        let visual_cells = width.cells(&row, 0)? + left_clock_cells;
                        row.push_str(&" ".repeat(right_start.saturating_sub(visual_cells)));
                        thought_widths.1
                    };
                    block
                        .metadata
                        .decoration
                        .push(status_spinner(row_number, row.len(), "◐"));
                    if let Some((started_at_ms, base_elapsed_ms)) = agent.live_clock {
                        row.push_str(&format!("◐  {:>number_width$} ", format!("#{}", agent.number)));
                        block.metadata.clocks.push(LiveClock {
                            row: row_number,
                            column: row.len(),
                            started_at_ms: Some(started_at_ms),
                            base_elapsed_ms,
                            countdown_to_ms: None,
                            prefix: String::new(),
                            suffix: String::new(),
                            width: Some(elapsed_width as u8),
                            capture: "ForgeStatusHint".into(),
                        });
                        if side == 0 {
                            left_clock_cells = elapsed_width;
                        }
                        row.push_str(&format!(" · {:>tools_width$}", agent.tools));
                    } else {
                        row.push_str(&format!(
                            "◐  {:>number_width$} {:>elapsed_width$} · {:>tools_width$}",
                            format!("#{}", agent.number),
                            agent.elapsed,
                            agent.tools
                        ));
                    }
                    if preview_width > 0
                        && let Some((thought, source)) = agent.thought.take()
                    {
                        row.push_str(" · ");
                        let preview = append_inline_thought(
                            block,
                            row_number,
                            row.len(),
                            thought,
                            &source,
                            preview_width,
                            width,
                        )?;
                        row.push_str(&preview);
                    }
                }
                rows.push(row);
            }
        }
    }

    block.metadata.decoration.push(Decoration {
        range: TextRange {
            start: TextPosition {
                row: start,
                column: 0,
            },
            end: TextPosition {
                row: rows.len(),
                column: 0,
            },
        },
        capture: "ForgeStatusHint".into(),
        priority: 100,
    });
    block.text = BufferText::from_rows(rows)?;
    Ok(())
}

fn append_inline_thought(
    block: &mut BufferBlock,
    row: usize,
    column: usize,
    mut thought: BufferBlock,
    source: &str,
    max_cells: usize,
    width: &WidthProfile,
) -> Result<String> {
    if max_cells == 0 {
        return Ok(String::new());
    }
    let mut preview_width = width.clone();
    preview_width.columns = max_cells.max(1);
    let preview = preview_width.clip_plain(source, "…")?;
    let retained_bytes = if preview != source && preview.ends_with('…') {
        preview.len() - '…'.len_utf8()
    } else {
        preview.len()
    };
    for decoration in &mut thought.metadata.decoration {
        if decoration.range.start.row == 0 {
            if decoration.range.end.row > 0 {
                decoration.range.end.row = 0;
                decoration.range.end.column = retained_bytes;
            } else {
                decoration.range.end.column = decoration.range.end.column.min(retained_bytes);
            }
        }
    }
    thought.metadata.decoration.retain(|decoration| {
        decoration.range.start.row != 0 || decoration.range.start.column < retained_bytes
    });
    thought.text = BufferText::from_rows(vec![preview.clone()])?;
    place_thought(
        block,
        thought,
        TextPosition { row, column },
        column + preview.len(),
        "ForgeHarnessAgentThought",
    );
    Ok(preview)
}

/// Label the status row while an exchange's result is saved. A cancelled exchange reads as
/// stopped already, because the reader is not shown the interval its settlement takes.
fn finalization_label(exchange_outcome: Option<crate::exchange::ExchangeOutcome>) -> &'static str {
    if exchange_outcome == Some(crate::exchange::ExchangeOutcome::Cancelled) {
        "Stopped"
    } else {
        "Saving exchange"
    }
}

fn append_reasoning_preview(
    block: &mut BufferBlock,
    summary: &str,
    width: &WidthProfile,
    inline: bool,
) -> Result<()> {
    let Some(thought) = MarkdownRenderer::styled_sentence(
        BlockId(format!("{}:thought", block.id.0)),
        reasoning_preview_source(summary),
        width,
    )?
    else {
        return Ok(());
    };
    let row = block.text.row_count();
    let preview = thought
        .block
        .text
        .row(0)
        .expect("styled sentence has one row");
    if inline {
        let mut label = block
            .text
            .row(0)
            .expect("status has a primary row")
            .to_owned();
        label.push_str(" · ");
        let remaining = width.columns.saturating_sub(width.cells(&label, 0)?);
        if remaining == 0 {
            return Ok(());
        }
        let source = preview.to_owned();
        let clipped = append_inline_thought(
            block,
            0,
            label.len(),
            thought.block,
            &source,
            remaining,
            width,
        )?;
        label.push_str(&clipped);
        let mut rows = block.text.wire_rows();
        rows[0] = &label;
        block.text = BufferText::from_rows(rows)?;
        return Ok(());
    }
    let end = preview.len();
    let mut rows = block.text.wire_rows();
    rows.push(preview);
    block.text = BufferText::from_rows(rows)?;
    place_thought(
        block,
        thought.block,
        TextPosition { row, column: 0 },
        end,
        "ForgeHarnessCommentary",
    );
    Ok(())
}

fn reasoning_preview_source(summary: &str) -> &str {
    // Markdown treats an unfinished bold heading as literal text until its closing marker arrives.
    if let Some(heading) = summary.trim_start().strip_prefix("**") {
        let text = heading.strip_suffix('*').unwrap_or(heading);
        if !text.contains(['*', '\r', '\n']) {
            return text;
        }
    }
    summary
}

fn place_thought(
    block: &mut BufferBlock,
    thought: BufferBlock,
    start: TextPosition,
    end_column: usize,
    capture: &str,
) {
    let range = TextRange {
        start,
        end: TextPosition {
            row: start.row,
            column: end_column,
        },
    };
    block.metadata.thought.push(range.clone());
    block.metadata.decoration.push(Decoration {
        range,
        capture: capture.into(),
        priority: 105,
    });
    for mut decoration in thought.metadata.decoration {
        for position in [&mut decoration.range.start, &mut decoration.range.end] {
            position.row += start.row;
            position.column += start.column;
        }
        block.metadata.decoration.push(decoration);
    }
}

fn working_status_text_live(
    activity: WorkflowActivity,
    execution: Option<&ExecutionStatus>,
) -> String {
    let phase = activity.active_label();
    if let Some(execution) = execution.filter(|execution| {
        WorkflowActivity::Implementing == activity && execution.has_comparison()
    }) {
        let count = execution.attention_file_count;
        let attention = if count == 1 {
            "1 file needs attention".into()
        } else if count > 1 {
            format!("{count} files need attention")
        } else {
            "all files matched".into()
        };
        return format!("{phase} · {attention}");
    }
    phase.into()
}

fn working_status_text(
    elapsed_seconds: u64,
    activity: WorkflowActivity,
    execution: Option<&ExecutionStatus>,
) -> String {
    let phase = activity.active_label();
    if let Some(execution) = execution.filter(|execution| {
        WorkflowActivity::Implementing == activity && execution.has_comparison()
    }) {
        let count = execution.attention_file_count;
        let attention = if count == 1 {
            "1 file needs attention".into()
        } else if count > 1 {
            format!("{count} files need attention")
        } else {
            "all files matched".into()
        };
        return format!("{phase} · {} · {attention}", elapsed_label(elapsed_seconds));
    }
    format!("{phase} · {}", elapsed_label(elapsed_seconds))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::checks::CheckActivity;
    use crate::checks::adapter::{
        AdapterProgress, TestSelection,
        events::{TestEvent, TestEventSink, TestPhase},
    };
    use std::path::Path;

    #[test]
    fn discussion_progress_keeps_tools_and_thought_on_the_working_row() -> Result<()> {
        let status = SessionPhase::Working {
            started_at_ms: Some(0),
            duration_ms: 0,
            activity: WorkflowActivity::Working,
            reasoning_summary: Some("**Thinking through the problem*".into()),
            running_tool: None,
            execution: None,
        };
        let view = StatusView {
            id: "discussion:status",
            status: &status,
            agents: &[],
            status_thoughts: true,
            checks: None,
        };
        let tools = forge_transcript::heading::ToolTally {
            successful: 1,
            total: 2,
            denied: 0,
        };
        let width = WidthProfile {
            columns: 80,
            ..WidthProfile::default()
        };
        let block = view.render_rows(&width, 2_000, Some(tools))?.block.unwrap();
        assert_eq!(
            block.text.wire_rows(),
            ["Working · 2s · 1/2 tools · Thinking through the problem"]
        );
        assert_eq!(
            block.metadata.thought[0].start.column,
            "Working · 2s · 1/2 tools · ".len()
        );
        forge_test_support::protocol::assert_matches_recording("discussion-progress.json", &block);
        let narrow = WidthProfile {
            columns: 32,
            ..width
        };
        let clipped = view
            .render_rows(&narrow, 2_000, Some(tools))?
            .block
            .unwrap();
        assert_eq!(
            clipped.text.wire_rows(),
            ["Working · 2s · 1/2 tools · Thin…"]
        );
        Ok(())
    }

    // These recordings need exact render times and private child clocks. A live service
    // cannot reproduce the same elapsed labels and byte offsets across runs.
    /// Preserve each selected lifecycle and record the host payload consumed by the editor.
    #[test]
    fn selected_check_tree_matches_editor_recording() -> Result<()> {
        use crate::checks::{
            CheckCategory, CheckPurpose, CheckRun, CheckSelection, CheckState, CommandCheck,
        };
        use forge_protocol::checks::{CaseAddress, Invocation, Operation, Selector};
        let command =
            |id: &str, state, started_at_ms, completed_at_ms, exit_code, error: Option<&str>| {
                CommandCheck {
                    id: id.into(),
                    command: id.into(),
                    selected: state != CheckState::Skipped,
                    state,
                    started_at_ms,
                    completed_at_ms,
                    exit_code,
                    error: error.map(str::to_owned),
                    evidence: None,
                    reused_from: None,
                    context: None,
                    output_bytes: 0,
                    live_output: Default::default(),
                    preview: String::new(),
                    result: None,
                    adapter_progress: None,
                }
            };
        let mut run: CheckRun = CheckRun {
            id: "run".into(),
            owner: Box::new(crate::timeline::TimelineOwner::session("session")),
            revision: 0,
            context: None,
            lifecycle: Vec::new(),
            shell: forge_checks::CheckShell::System,
            executable: None,
            workspace: ".".into(),
            environment_digest: "fixture".into(),
            started_at_ms: 0,
            completed_at_ms: None,
            cancelled_inputs: None,
            cancelled_run_id: None,
            state: CheckState::Running,
            progress: Default::default(),
            planned_tests: None,
            workspace_identity: None,
            workspace_digest: Default::default(),
            commands: vec![
                command(
                    "format",
                    CheckState::Passed,
                    Some(0),
                    Some(1000),
                    Some(0),
                    None,
                ),
                command(
                    "lint",
                    CheckState::Failed,
                    Some(1000),
                    Some(3000),
                    Some(1),
                    Some("unknown field"),
                ),
                command("tests", CheckState::Running, Some(3000), None, None, None),
                command("build", CheckState::Pending, None, None, None, None),
                command("excluded", CheckState::Skipped, None, None, None, None),
            ],
        };
        run.commands[0].preview = "formatted".into();
        run.commands[2].preview = "Running session tests".into();
        let mut events = TestEventSink::new(TestSelection::default(), Path::new("unused-output"))?;
        events.accept(TestEvent::Phase {
            name: TestPhase::Build,
            message: Some("test targets".into()),
        })?;
        run.commands[2].adapter_progress = Some(AdapterProgress::Tests(events.progress()));
        run.commands[3].context=Some(forge_exchange::checks::model::CheckCommand{
            outcome:None,purpose:CheckPurpose::Verify,preparation:None,operation:None,invocation:None,definition_id:"lua-host-test".into(),name:"Lua host tests".into(),
            area:"tests".into(),reason:"explicit selection".into(),matched_files:Vec::new(),category:CheckCategory::Test,directory:".".into(),
            selection:CheckSelection::Explicit{invocation:Invocation{
                check:"lua-host-test".into(),operation:Operation::Run,
                select:Selector::Case(CaseAddress::Ids{ids:vec!["nvim/lua/forge/tests/integration/views/harness/harness.test.lua::skill_marker_aligns_with_commentary".into()]})
            }},resolved:None,depends_on:Vec::new(),
        });
        let checks = CheckActivity::from_run(&run).unwrap();
        let status = SessionPhase::Working {
            duration_ms: 0,
            started_at_ms: Some(0),
            activity: WorkflowActivity::Working,
            reasoning_summary: Some(
                "Reviewing the remaining diagnostics and checking **界界界** for a complete result"
                    .into(),
            ),
            running_tool: None,
            execution: None,
        };
        let block = StatusView {
            id: "status",
            status: &status,
            agents: &[],
            status_thoughts: true,
            checks: Some(&checks.clone().into()),
        }
        .render(
            &WidthProfile {
                columns: 120,
                ..WidthProfile::default()
            },
            18_000,
        )?
        .block
        .unwrap();
        let document = BufferDocument::new(DocumentId("status-layout:status".into()), vec![block])?;
        forge_test_support::protocol::assert_matches_recording(
            "status-layout.json",
            &document.snapshot(),
        );

        run.commands[3].state = CheckState::Running;
        run.commands[3].started_at_ms = Some(15_000);
        let id = crate::checks::adapter::TestItemId::try_from(
            "nvim/lua/forge/tests/integration/views/harness/harness.test.lua::skill_marker_aligns_with_commentary".to_owned(),
        )?;
        run.commands[3].preview = format!("Running {}", id.as_str());
        let mut cases = TestEventSink::new(TestSelection::default(), Path::new("unused-output"))?;
        cases.accept(TestEvent::Plan {
            cases: vec![id.clone()],
            widened: None,
            items: Vec::new(),
        })?;
        cases.accept(TestEvent::Phase {
            name: TestPhase::Run,
            message: Some(format!("Running {}", id.as_str())),
        })?;
        cases.accept(TestEvent::Finished {
            id,
            status: crate::checks::adapter::events::CaseStatus::Failed,
            duration_ms: None,
            failures: Vec::new(),
        })?;
        run.commands[3].adapter_progress = Some(AdapterProgress::Tests(cases.progress()));
        let checks = CheckActivity::from_run(&run).unwrap();
        let block = StatusView {
            id: "status",
            status: &SessionPhase::Idle,
            agents: &[],
            status_thoughts: false,
            checks: Some(&checks.clone().into()),
        }
        .render(&WidthProfile::default(), 18_000)?
        .block
        .unwrap();
        let rows = block.text.wire_rows();
        let text = rows.join("\n");
        assert_eq!(
            rows.last().copied(),
            Some("└ ⠋ Lua host tests · case · 1 · 1/1 tests · 1 failed"),
        );
        assert!(
            text.contains("├ ⠋ tests · Building · test targets"),
            "{rows:#?}"
        );
        assert!(
            block
                .metadata
                .clocks
                .iter()
                .any(|clock| clock.started_at_ms == Some(15_000) && clock.prefix == " · "),
            "{:#?}",
            block.metadata.clocks
        );
        let markers = block
            .metadata
            .decoration
            .iter()
            .filter(|decoration| decoration.capture == "ForgeTimelineStatusSpinner")
            .collect::<Vec<_>>();
        assert_eq!(markers.len(), 2);
        for marker in markers {
            assert_eq!(
                &rows[marker.range.start.row][marker.range.start.column..marker.range.end.column],
                "⠋"
            );
        }
        run.commands[3].state = CheckState::Failed;
        run.commands[3].completed_at_ms = Some(18_000);
        run.commands[3].error = Some("skill_marker_aligns_with_commentary failed".into());
        run.commands[2].preview = r#"{"reason":"compiler-artifact"}"#.into();
        run.commands[2].adapter_progress = Some(AdapterProgress::Diagnostics(
            forge_checks::results::DiagnosticProgress {
                phase: Some(TestPhase::Check),
                message: Some("forge-protocol".into()),
                targets_total: None,
                targets_finished: 3,
                errors: 1,
                warnings: 2,
            },
        ));
        let checks = CheckActivity::from_run(&run).unwrap();
        let block = StatusView {
            id: "status",
            status: &SessionPhase::Idle,
            agents: &[],
            status_thoughts: false,
            checks: Some(&checks.clone().into()),
        }
        .render(&WidthProfile::default(), 18_000)?
        .block
        .unwrap();
        let rows = block.text.wire_rows();
        assert!(rows.contains(&"├ ⠋ tests · Checking · forge-protocol ·  1 ·  2"));
        assert_eq!(
            rows.last().copied(),
            Some("└ ✗ Lua host tests · case · 1 · 3s · failed · 1/1 tests · 1 failed"),
        );
        let diagnostics = block
            .metadata
            .decoration
            .iter()
            .filter(|decoration| {
                matches!(
                    decoration.capture.as_str(),
                    "ForgeStatusError" | "ForgeStatusWarning"
                )
            })
            .collect::<Vec<_>>();
        assert_eq!(diagnostics.len(), 2);
        for decoration in diagnostics {
            let text = &rows[decoration.range.start.row]
                [decoration.range.start.column..decoration.range.end.column];
            assert!(
                text.starts_with(if decoration.capture == "ForgeStatusError" {
                    " "
                } else {
                    " "
                })
            );
        }
        Ok(())
    }

    /// Clip a long explicit filter while keeping the running target and diagnostic counts visible.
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

    fn running_agent(
        label: &str,
        depth: usize,
        tools: (usize, usize),
        reasoning: Option<&str>,
    ) -> StatusAgent {
        let mut metrics = crate::exchange::ExchangeMetrics::default();
        metrics.timing_complete = true;
        metrics.tool_duration_ms = 2_400;
        StatusAgent {
            exchange_id: format!("{label}:exchange"),
            depth,
            label: label.into(),
            model_label: Some("󱐌 gpt-6-luna".into()),
            starting: false,
            clock: crate::exchange::ExchangeClock::Running {
                elapsed_ms: 0,
                started_at_ms: 1_000,
            },
            tool_timing: metrics.tool_timing(),
            tool_completed: tools.0,
            tool_total: tools.1,
            reasoning_summary: reasoning.map(str::to_owned),
        }
    }

    /// Render running children beside checks with their tool summary and reasoning only.
    #[test]
    fn running_agents_render_tool_summary_and_reasoning() -> Result<()> {
        let agents = vec![
            running_agent(
                "code-explorer-1",
                0,
                (6, 6),
                Some("**Tracing   reservation admission**\n**Checking the queue**"),
            ),
            running_agent("code-explorer-2", 0, (12, 13), None),
            running_agent("nested-reviewer", 1, (0, 0), None),
        ];
        let status = SessionPhase::Working {
            duration_ms: 0,
            started_at_ms: Some(0),
            activity: WorkflowActivity::Working,
            reasoning_summary: Some("Waiting on the explorers. The queue is still running.".into()),
            running_tool: None,
            execution: None,
        };
        let block = StatusView {
            id: "status",
            status: &status,
            agents: &agents,
            status_thoughts: true,
            checks: None,
        }
        .render(
            &WidthProfile {
                columns: 120,
                ..WidthProfile::default()
            },
            44_000,
        )?
        .block
        .unwrap();
        let rows = block.text.wire_rows();
        assert!(
            rows.iter().any(|row| row.contains("◐  #1"))
                && rows.iter().any(|row| row.contains("◐  #2")),
            "{rows:#?}"
        );
        assert!(
            rows.iter().any(|row| row.matches('◐').count() == 2),
            "{rows:#?}"
        );
        assert!(
            rows.iter().all(|row| WidthProfile {
                columns: 120,
                ..WidthProfile::default()
            }
            .cells(row, 0)
            .is_ok_and(|cells| cells <= 120)),
            "{rows:#?}"
        );
        let document = BufferDocument::new(DocumentId("status-agents:status".into()), vec![block])?;
        forge_test_support::protocol::assert_matches_recording(
            "status-agents.json",
            &document.snapshot(),
        );
        Ok(())
    }

    /// Keep one live child on one compact line without an Agents heading.
    #[test]
    fn single_running_agent_uses_compact_identity_and_model_line() -> Result<()> {
        let agents = vec![running_agent(
            "code-writer-1",
            0,
            (14, 15),
            Some("Refactoring error enums"),
        )];
        let status = SessionPhase::Working {
            duration_ms: 0,
            started_at_ms: Some(0),
            activity: WorkflowActivity::Working,
            reasoning_summary: None,
            running_tool: None,
            execution: None,
        };
        let block = StatusView {
            id: "status",
            status: &status,
            agents: &agents,
            status_thoughts: true,
            checks: None,
        }
        .render(&WidthProfile::default(), 44_000)?
        .block
        .unwrap();
        let rows = block.text.wire_rows();
        assert_eq!(rows.len(), 2, "{rows:#?}");
        assert!(
            rows[1].starts_with("└ ◐ code-writer #1 · 󱐌 gpt-6-luna · 14/15 · "),
            "{rows:#?}"
        );
        assert!(
            block
                .metadata
                .clocks
                .iter()
                .any(|clock| clock.row == 1 && clock.started_at_ms == Some(1_000)),
            "{:#?}",
            block.metadata.clocks
        );
        assert!(!rows[1].contains("Agents ·"), "{rows:#?}");
        assert!(
            block
                .metadata
                .decoration
                .iter()
                .any(|decoration| decoration.capture == "ForgeHarnessAgentThought"),
            "{:#?}",
            block.metadata.decoration
        );
        Ok(())
    }

    #[test]
    fn sixteen_agents_fit_eleven_rows_and_keep_their_columns_on_resize() -> Result<()> {
        let agents = (1..=16)
            .map(|number| {
                running_agent(
                    &format!("writer-{number}"),
                    0,
                    (number, 20),
                    Some("Reviewing error handling"),
                )
            })
            .collect::<Vec<_>>();
        let status = SessionPhase::Working {
            duration_ms: 0,
            started_at_ms: Some(0),
            activity: WorkflowActivity::Working,
            reasoning_summary: None,
            running_tool: None,
            execution: None,
        };
        for columns in [120, 68, 50] {
            let width = WidthProfile {
                columns,
                ..WidthProfile::default()
            };
            let block = StatusView {
                id: "status",
                status: &status,
                agents: &agents,
                status_thoughts: true,
                checks: None,
            }
            .render(&width, 44_000)?
            .block
            .unwrap();
            let rows = block.text.wire_rows();
            assert_eq!(rows.len(), 11, "{rows:?}");
            let mut right = None;
            for row in &rows[3..] {
                assert!(width.cells(row, 0)? <= columns, "{row}");
                let (left, _) = row.rsplit_once('◐').unwrap();
                assert!(left.ends_with("    "), "{row}");
                let offset = width.cells(left, 0)?;
                assert_eq!(*right.get_or_insert(offset), offset);
                assert_eq!(row.matches('…').count(), if columns == 68 { 2 } else { 0 });
                assert_eq!(row.contains("Reviewing"), columns == 120);
            }
        }
        Ok(())
    }

    /// Keep every child when the status window forces one-column agent rows.
    #[test]
    fn narrow_agent_status_keeps_all_rows_in_one_column() -> Result<()> {
        let agents = vec![
            running_agent("code-writer-1", 0, (6, 6), None),
            running_agent("code-writer-2", 0, (12, 13), None),
            running_agent("reviewer-1", 0, (4, 5), None),
        ];
        let status = SessionPhase::Working {
            duration_ms: 0,
            started_at_ms: Some(0),
            activity: WorkflowActivity::Working,
            reasoning_summary: None,
            running_tool: None,
            execution: None,
        };
        let width = WidthProfile {
            columns: 32,
            ..WidthProfile::default()
        };
        let block = StatusView {
            id: "status",
            status: &status,
            agents: &agents,
            status_thoughts: false,
            checks: None,
        }
        .render(&width, 44_000)?
        .block
        .unwrap();
        let rows = block.text.wire_rows();
        assert_eq!(
            rows.iter().filter(|row| row.contains('◐')).count(),
            agents.len(),
            "{rows:#?}"
        );
        assert!(
            rows.iter().any(|row| row.contains("#1")) && rows.iter().any(|row| row.contains("#2")),
            "{rows:#?}"
        );
        assert!(
            rows.iter().filter(|row| row.contains('◐')).all(|row| width
                .cells(row, 0)
                .is_ok_and(|cells| cells <= width.columns)),
            "{rows:#?}"
        );
        Ok(())
    }

    /// Keep the rows of `Waiting for agents` when the parent stops, and mark the stop.
    ///
    /// Each frame in which the status changed height re-scrolled the transcript above it. The
    /// stopping row once introduced its children under a second `Agents · N running` heading,
    /// so the interrupt grew the status by one row before each cancelled child shrank it again.
    /// The stopping row now lists the children directly beneath it, as waiting does, and the
    /// `stopping` flag tells the editor to keep the status area's height until the stop settles.
    #[test]
    fn stopping_parent_keeps_the_waiting_rows_and_marks_the_stop() -> Result<()> {
        let agents = vec![
            running_agent("code-explorer-5", 0, (0, 0), None),
            running_agent("code-explorer-6", 0, (0, 0), None),
        ];
        let render = |status: &SessionPhase| -> Result<BufferBlock> {
            Ok(StatusView {
                id: "status",
                status,
                agents: &agents,
                status_thoughts: false,
                checks: None,
            }
            .render(&WidthProfile::default(), 3_000)?
            .block
            .unwrap())
        };
        let waiting = render(&SessionPhase::WaitingForAgent { agent_count: 2 })?;
        let stopping = render(&SessionPhase::Stopping {
            collection: crate::exchange::ExchangeCollection::Pending,
            cancelled: true,
        })?;
        let finalizing = render(&SessionPhase::Finalizing {
            exchange_id: "exchange".into(),
            outcome: Some(crate::exchange::ExchangeOutcome::Cancelled),
            error: None,
        })?;
        let saving = render(&SessionPhase::Finalizing {
            exchange_id: "exchange".into(),
            outcome: Some(crate::exchange::ExchangeOutcome::Complete),
            error: None,
        })?;
        // The recording pins exact labels. Compare the transitions separately to catch
        // a height change or lost child rows when collection starts or finishes.
        assert_eq!(
            waiting.text.wire_rows()[1..],
            stopping.text.wire_rows()[1..]
        );
        assert_eq!(finalizing.text.wire_rows(), stopping.text.wire_rows());
        let flag = |block: &BufferBlock| block.metadata.status.as_ref().unwrap().stopping;
        assert!(!flag(&waiting));
        assert!(flag(&stopping));
        assert!(flag(&finalizing));
        assert!(!flag(&saving));
        let document =
            BufferDocument::new(DocumentId("status-stopping:status".into()), vec![stopping])?;
        forge_test_support::protocol::assert_matches_recording(
            "status-stopping.json",
            &document.snapshot(),
        );
        Ok(())
    }
}
