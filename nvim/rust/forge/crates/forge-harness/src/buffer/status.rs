use crate::error::{Result, ensure};
use forge_buffer::block::{
    BufferBlock, Decoration, StatusHint, StatusPresentation, TargetRange, TextPosition, TextRange,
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
        let crate::timeline::TimelineEntry::Status {
            id,
            status,
            agents,
            status_thoughts,
            checks,
            ..
        } = entry
        else {
            return Ok(Self::Unchanged);
        };
        Ok(Self::Replace {
            source: id.clone(),
            rendered: Box::new(
                StatusView {
                    id,
                    status,
                    agents,
                    status_thoughts: *status_thoughts,
                    checks: checks.as_ref(),
                }
                .render(width, now_ms)?,
            ),
        })
    }
}

impl StatusProjection {
    /// Record when a running label of a status entry next shows a new value.
    pub fn label_due(
        entry: &crate::timeline::TimelineEntry,
        now_ms: i64,
        due: &mut super::duration::LabelDue,
    ) {
        if let crate::timeline::TimelineEntry::Status {
            id,
            status,
            agents,
            status_thoughts,
            checks,
            ..
        } = entry
        {
            StatusView {
                id,
                status,
                agents,
                status_thoughts: *status_thoughts,
                checks: checks.as_ref(),
            }
            .label_due(now_ms, due);
        }
    }
}

pub(super) const STAGING_BLOCK: &str = "harness:staging";

/// Independent status sections in visual order.
#[derive(Default)]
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
        let (current, action) = self
            .action
            .as_ref()
            .ok_or_else(|| crate::error::HarnessError::Rejected("status is not actionable".to_owned()))?;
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

impl StatusView<'_> {
    /// Render status and side activity in one block so timers and layout commit atomically.
    pub fn render(&self, width: &WidthProfile, now_ms: i64) -> Result<RenderedStatus> {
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
        let standalone_checks = checks.filter(|_| idle);
        // An idle root with only running children has no phase of its own to report, so the
        // agents heading takes the primary row, as the check heading does for idle checks.
        let delegating = idle && checks.is_none();
        let mut text = if let Some(checks) = standalone_checks {
            match checks.first_running() {
                Some(run) => format!("Working · {}", elapsed_label(run.elapsed_ms(now_ms) / 1000)),
                None => "Checks queued".into(),
            }
        } else if delegating {
            agents_heading(agents)
        } else {
            primary_text(status, now_ms)
        };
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
            append_checks(&mut block, width, checks, agents.is_empty(), now_ms)?;
        }
        if !agents.is_empty() {
            // The primary row already names running agents when the root is idle or waiting for
            // them, so only a root with other work introduces the branch with its own heading. A
            // stopping root lists its children as a waiting one does: a heading added by the
            // interrupt made the status one row taller just before the children left it.
            let heading = !delegating
                && !stopping
                && (checks.is_some() || !matches!(status, SessionPhase::WaitingForAgent { .. }));
            append_agents(&mut block, agents, heading, now_ms, width)?;
        }
        if status_thoughts
            && let SessionPhase::Working {
                reasoning_summary: Some(summary),
                ..
            } = status
        {
            append_reasoning_preview(&mut block, summary, width)?;
        }
        Ok(RenderedStatus {
            block: Some(block),
            action,
        })
    }
}

impl StatusView<'_> {
    /// Record the next change of each running clock that `render` formats.
    ///
    /// Each clause names the clock of one label: the primary phase row, the provider retry
    /// countdown, the standalone check clock and running commands, and each child agent with its tools.
    fn label_due(&self, now_ms: i64, due: &mut super::duration::LabelDue) {
        match self.status {
            SessionPhase::Working {
                started_at_ms: Some(_),
                ..
            }
            | SessionPhase::RetryingPlanGeneration {
                started_at_ms: Some(_),
                ..
            }
            | SessionPhase::Compacting { .. } => {
                due.elapsed(now_ms, self.status.elapsed_ms(now_ms));
            }
            SessionPhase::RetryingProvider {
                retry:
                    crate::provider::retry::ProviderRetry {
                        retry_at_ms: Some(deadline),
                        ..
                    },
                ..
            } => due.countdown(now_ms, *deadline),
            _ => {}
        }
        if let Some(checks) = self.checks {
            if matches!(self.status, SessionPhase::Idle)
                && let Some(run) = checks
                    .first_running()
                    .filter(|run| run.started_at_ms.is_some())
            {
                due.elapsed(now_ms, run.elapsed_ms(now_ms));
            }
            for command in checks.commands() {
                if command.state == CheckState::Running
                    && let Some(elapsed) = command.elapsed_ms(now_ms)
                {
                    due.elapsed(now_ms, elapsed);
                }
            }
        }
        for agent in self.agents {
            if agent.starting {
                continue;
            }
            due.elapsed(now_ms, agent.elapsed_ms(now_ms));
            if let Some(tool_ms) = agent.tool_ms(now_ms) {
                due.elapsed(now_ms, tool_ms);
            }
        }
    }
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

fn primary_text(status: &SessionPhase, now_ms: i64) -> String {
    match status {
        SessionPhase::Idle => "Idle".into(),
        SessionPhase::Paused { waiting: None } => "Paused".into(),
        SessionPhase::Paused {
            waiting: Some(crate::session::state_machine::PausedWait::PlanReview { .. }),
        } => "Paused · plan review waits · /task resume".into(),
        SessionPhase::Blocked { reason } => {
            format!("Blocked · {reason} · /task resume · /task clear")
        }
        SessionPhase::PreparingFork => "Preparing fork · copying the source conversation".into(),
        // The reader is not shown the interval a collection takes: a cancelled turn reads as
        // stopped at once, and a turn stopped to run again keeps reading as work.
        SessionPhase::Stopping {
            collection,
            cancelled,
        } => match collection.overdue_label() {
            Some(overdue) => overdue.into(),
            None if *cancelled => "Stopped".into(),
            None => "Working".into(),
        },
        SessionPhase::Compacting { .. } => {
            let elapsed_seconds = status.elapsed_ms(now_ms) / 1_000;
            format!("Compacting · {}", elapsed_label(elapsed_seconds))
        }
        SessionPhase::Finalizing { outcome, error, .. } => {
            let label = finalization_label(*outcome);
            error
                .as_ref()
                .map_or_else(|| label.into(), |error| format!("{label} failed · {error}"))
        }
        // The hand-off has no clock of its own; its successor publishes the first one.
        SessionPhase::Working {
            activity: WorkflowActivity::HandingOff,
            ..
        } => WorkflowActivity::HandingOff.active_label().into(),
        SessionPhase::Working {
            activity,
            execution,
            ..
        } => {
            let elapsed_seconds = status.elapsed_ms(now_ms) / 1_000;
            working_status_text(elapsed_seconds, *activity, execution.as_deref())
        }
        SessionPhase::AwaitingInput { .. } => "Waiting for your answer".into(),
        SessionPhase::AwaitingApproval { .. } => "Waiting for your approval".into(),
        SessionPhase::AwaitingPlanReview { revision, .. } => {
            format!("Waiting for plan review · revision {revision}")
        }
        SessionPhase::RetryingPlanGeneration { activity, .. } => {
            let elapsed = status.elapsed_ms(now_ms) / 1_000;
            format!("{} · {}", activity.active_label(), elapsed_label(elapsed))
        }
        SessionPhase::RetryingProvider { retry, activity } => {
            let label = format!(
                "{} · retry {}/{}",
                activity.active_label(),
                retry.attempt,
                retry.max_attempts
            );
            match retry.retry_at_ms {
                Some(deadline) => format!(
                    "{label} · retrying in {}s",
                    (deadline.saturating_sub(now_ms).max(0) as u64).div_ceil(1000)
                ),
                None => label,
            }
        }
        SessionPhase::PlanningFailed { reason, .. } => {
            format!("Planning stopped · {reason}")
        }
        SessionPhase::WaitingForAgent { agent_count: 0 } => "Working".into(),
        SessionPhase::WaitingForAgent { agent_count: 1 } => "Working · 1 agent running".into(),
        SessionPhase::WaitingForAgent { agent_count } => {
            format!("Working · {agent_count} agents running")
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
fn append_checks(
    block: &mut BufferBlock,
    width: &WidthProfile,
    checks: &CheckStatus,
    last_group: bool,
    now_ms: i64,
) -> Result<()> {
    use crate::checks::adapter::{AdapterProgress, events::TestPhase};

    let mut commands = checks.commands().peekable();
    if commands.peek().is_none() {
        return Ok(());
    }
    let mut lines = Vec::new();
    let mut running_rows = Vec::new();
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
        let elapsed = command
            .elapsed_ms(now_ms)
            .map_or_else(String::new, |elapsed| {
                format!(" · {}", elapsed_label(elapsed / 1000))
            });
        let running = command.state == CheckState::Running;
        if running {
            running_rows.push(lines.len());
        }
        let mut details = Vec::new();
        if let Some(selection) = &command.selection {
            details.push(selection.clone());
        }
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
                append_phase(&mut details, tests.phase, tests.message.as_deref());
            }
        }
        if running {
            if let Some(AdapterProgress::Diagnostics(diagnostics)) = &command.progress {
                if diagnostics.phase.is_some() {
                    append_phase(
                        &mut details,
                        diagnostics.phase,
                        diagnostics.message.as_deref(),
                    );
                }
                if let Some(total) = diagnostics.targets_total {
                    details.push(format!("{}/{total} targets", diagnostics.targets_finished));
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
                for (count, label) in [(errors, "error"), (warnings, "warning")] {
                    if count > 0 {
                        let suffix = if count == 1 { "" } else { "s" };
                        details.push(format!("{count} {label}{suffix}"));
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
                details.push(format!("{files} · {} unformatted", format.unformatted));
            }
        }
        if show_output
            && !matches!(
                command.state,
                CheckState::Pending | CheckState::Passed | CheckState::Skipped
            )
            && let Some(output_line) = &command.output_line
            && !details.iter().any(|detail| {
                detail == output_line || detail.ends_with(&format!(" · {output_line}"))
            })
        {
            details.push(output_line.clone());
        }
        let details: String = details
            .iter()
            .map(|detail| format!(" · {detail}"))
            .collect();
        lines.push(format!(
            "{branch} {marker} {}{elapsed}{outcome}{details}",
            command.title
        ));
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
) {
    use forge_checks::results::TestPhase;
    let label = match phase {
        Some(TestPhase::Build) => "Building",
        Some(TestPhase::Check) => "Checking",
        Some(TestPhase::Discover) => "Discovering tests",
        Some(TestPhase::Run) => "Running tests",
        None => "Preparing tests",
    };
    details.push(label.into());
    if phase != Some(TestPhase::Run)
        && let Some(message) = message.map(str::trim)
        && !message.is_empty()
        && !message.starts_with("{\"")
    {
        details.push(message.split_whitespace().collect::<Vec<_>>().join(" "));
    }
}

/// Render one row per unfinished child: elapsed time, identity, tool progress, and reasoning.
///
/// Rows stay unwrapped so the spinner and reasoning columns keep exact byte positions; the
/// editor clips each row carrying a reasoning segment to its window. The reasoning segment uses
/// its own capture so the editor never merges a child's thought into the root preview.
fn append_agents(
    block: &mut BufferBlock,
    agents: &[StatusAgent],
    heading: bool,
    now_ms: i64,
    width: &WidthProfile,
) -> Result<()> {
    let mut rows = block
        .text
        .wire_rows()
        .into_iter()
        .map(str::to_owned)
        .collect::<Vec<_>>();
    let start = rows.len();
    let root = if heading {
        rows.push(format!("└ {}", agents_heading(agents)));
        "  "
    } else {
        ""
    };
    for (index, agent) in agents.iter().enumerate() {
        let last = agents[index + 1..]
            .iter()
            .take_while(|later| later.depth >= agent.depth)
            .all(|later| later.depth > agent.depth);
        let branch = if last { "└" } else { "├" };
        let indent = "  ".repeat(agent.depth);
        let elapsed = if agent.starting {
            "starting".to_owned()
        } else {
            elapsed_label(agent.elapsed_ms(now_ms) / 1000)
        };
        let prefix = format!("{root}{indent}{branch} ");
        let mut row = format!("{prefix}⠋ {elapsed} · {}", agent.label);
        if let Some(model) = &agent.model_label {
            row.push_str(&format!(" · {model}"));
        }
        if let Some(tools) = forge_transcript::heading::tool_count_label(
            forge_transcript::heading::ToolTally {
                successful: agent.tool_completed,
                total: agent.tool_total,
                ..Default::default()
            },
            agent.tool_ms(now_ms),
        ) {
            row.push_str(&format!(" · {tools}"));
        }
        let spinner = prefix.len();
        block
            .metadata
            .decoration
            .push(status_spinner(rows.len(), spinner, "⠋"));
        if let Some(summary) = &agent.reasoning_summary
            && let Some(thought) = MarkdownRenderer::styled_sentence(
                BlockId(format!(
                    "{}:agent:{}:thought",
                    block.id.0, agent.exchange_id
                )),
                summary,
                width,
            )?
        {
            row.push_str(" · ");
            let column = row.len();
            row.push_str(
                thought
                    .block
                    .text
                    .row(0)
                    .expect("styled sentence has one row"),
            );
            place_thought(
                block,
                thought.block,
                TextPosition {
                    row: rows.len(),
                    column,
                },
                row.len(),
                "ForgeHarnessAgentThought",
            );
        }
        rows.push(row);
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
) -> Result<()> {
    let Some(thought) = MarkdownRenderer::styled_sentence(
        BlockId(format!("{}:thought", block.id.0)),
        summary,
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

fn working_status_text(
    elapsed_seconds: u64,
    activity: WorkflowActivity,
    execution: Option<&ExecutionStatus>,
) -> String {
    let phase = activity.active_label();
    if let Some(execution) = execution.filter(|execution| {
        WorkflowActivity::Implementing == activity && execution.has_comparison()
    }) {
        let progress = &execution.progress;
        let count = progress
            .missing
            .iter()
            .chain(&progress.different)
            .chain(&progress.unverified)
            .map(|finding| {
                finding
                    .split_once(": ")
                    .map_or(finding.as_str(), |(path, _)| path)
            })
            .collect::<std::collections::BTreeSet<_>>()
            .len();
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
            Some("└ ⠋ Lua host tests · case · 1 · 3s · 1/1 tests · 1 failed"),
        );
        assert!(
            text.contains("├ ⠋ tests · 15s · Building · test targets"),
            "{rows:#?}"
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
        assert!(
            rows.contains(&"├ ⠋ tests · 15s · Checking · forge-protocol · 1 error · 2 warnings")
        );
        assert_eq!(
            rows.last().copied(),
            Some("└ ✗ Lua host tests · case · 1 · 3s · failed · 1/1 tests · 1 failed"),
        );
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
            model_label: Some("gpt-6-luna +".into()),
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
        .render(&WidthProfile::default(), 44_000)?
        .block
        .unwrap();
        let document = BufferDocument::new(DocumentId("status-agents:status".into()), vec![block])?;
        forge_test_support::protocol::assert_matches_recording(
            "status-agents.json",
            &document.snapshot(),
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
