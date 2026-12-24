//! Render the independently revisioned session status.

mod agents;
mod checks;
mod document;
mod reasoning;
mod rows;

use forge_buffer::block::{
    BufferBlock, Decoration, LiveClock, StatusHint, StatusPresentation, TargetRange, TextPosition,
    TextRange,
};
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::width::WidthProfile;
use forge_exchange::state::{ExchangeCollection, ProviderRetry};
use forge_exchange::ExchangeClock;

use crate::blocks::literal;
use crate::duration::elapsed_label;
use crate::error::Result;
use crate::heading::{ToolTally, tool_tally_label};

use self::agents::{agents_heading, append_agents};
use self::checks::append_checks;
use self::reasoning::append_reasoning_preview;
use self::rows::wrapped_position;

pub use self::agents::StatusAgent;
pub use self::checks::{CheckCommandActivity, StatusChecks};
pub use self::document::{StatusChange, StatusDocument};

/// The phase facts required to format status.
pub enum StatusPhase<'a> {
    /// No work in the root session.
    Idle,
    /// Paused task and whether a plan review waits for it.
    Paused {
        /// Whether a submitted plan awaits review.
        review_waiting: bool,
    },
    /// Cause preventing automatic task continuation.
    Blocked(&'a str),
    /// Turn collection with its user-visible cancellation and overdue state.
    Stopping {
        /// Whether the session cancelled the turn.
        cancelled: bool,
        /// Current state of provider collection.
        collection: ExchangeCollection,
    },
    /// Compaction start time.
    Compacting(i64),
    /// Collection outcome and any failure while recording it.
    Finalizing {
        /// Whether the exchange was cancelled.
        cancelled: bool,
        /// Failure reported while saving the exchange.
        error: Option<&'a str>,
    },
    /// Running work, including handoff before an execution clock starts.
    Working {
        /// User-facing work label.
        label: &'static str,
        /// Queued work replacing a finished turn.
        handoff: bool,
        /// Work elapsed time and current interval.
        clock: ExchangeClock,
        /// File count from recorded comparison evidence.
        attention_files: Option<usize>,
        /// Latest reasoning when previews are enabled.
        reasoning_summary: Option<&'a str>,
    },
    /// Question awaiting an answer.
    AwaitingInput,
    /// Permission awaiting an approval.
    AwaitingApproval,
    /// Plan revision awaiting review.
    AwaitingPlanReview(u32),
    /// Active retry of a plan-generation turn.
    RetryingPlan {
        /// User-facing work label.
        label: &'static str,
        /// Retained work time and current interval.
        clock: ExchangeClock,
    },
    /// Provider retry attempt and optional deadline.
    RetryingProvider {
        /// User-facing work label.
        label: &'static str,
        /// Provider attempt and deadline.
        retry: &'a ProviderRetry,
    },
    /// Cause that halted plan generation.
    PlanningFailed(&'a str),
    /// Number of children still running.
    WaitingForAgent(usize),
}

impl StatusPhase<'_> {
    fn presentation(&self, animated: bool) -> StatusPresentation {
        let hint = match self {
            Self::Idle
            | Self::Working { .. }
            | Self::RetryingPlan { .. }
            | Self::RetryingProvider { .. }
            | Self::WaitingForAgent(_) => Some(StatusHint::Working),
            Self::AwaitingInput => Some(StatusHint::Question),
            Self::AwaitingApproval => Some(StatusHint::Permission),
            Self::AwaitingPlanReview(_) => Some(StatusHint::Review),
            Self::Paused { .. }
            | Self::Blocked(_)
            | Self::Stopping { .. }
            | Self::Compacting(_)
            | Self::Finalizing { .. }
            | Self::PlanningFailed(_) => None,
        };
        StatusPresentation {
            row: 0,
            animated: matches!(self, Self::Idle) || animated,
            handoff: matches!(self, Self::Working { handoff: true, .. }),
            stopping: self.is_stopping(),
            hint,
        }
    }

    fn is_stopping(&self) -> bool {
        // Keep the status area's height until the interrupted exchange settles.
        matches!(self, Self::Stopping { .. } | Self::Finalizing { cancelled: true, .. })
    }
}

/// One status frame's borrowed session facts.
pub struct StatusView<'a, Commands> {
    /// Stable block identity.
    pub id: &'a str,
    /// Root workflow phase.
    pub phase: StatusPhase<'a>,
    /// Whether the root phase is active.
    pub animated: bool,
    /// Unfinished child exchanges in delegation order.
    pub agents: &'a [StatusAgent],
    /// Current check progress, if any.
    pub checks: Option<StatusChecks<Commands>>,
}

impl<'a, Commands> StatusView<'a, Commands>
where
    Commands: Iterator<Item = &'a CheckCommandActivity>,
{
    /// Render status, checks and agents in one block.
    pub fn render(
        self,
        width: &WidthProfile,
        now_ms: i64,
        inline_tools: Option<ToolTally>,
    ) -> Result<Option<BufferBlock>> {
        let idle = matches!(self.phase, StatusPhase::Idle);
        let has_checks = self.checks.is_some();
        if idle && !has_checks && self.agents.is_empty() {
            return Ok(None);
        }
        let live_clocks = inline_tools.is_none();
        let mut block = self.render_primary(width, now_ms, inline_tools)?;
        if let Some(checks) = self.checks {
            append_checks(
                &mut block,
                width,
                checks.commands,
                self.agents.is_empty(),
                now_ms,
                live_clocks,
            )?;
        }
        if !self.agents.is_empty() {
            // When the primary row names the running agents, omit the branch heading.
            // Stopping also keeps the branch at its current height until collection settles.
            let heading = (!idle || has_checks)
                && !self.phase.is_stopping()
                && (has_checks || !matches!(self.phase, StatusPhase::WaitingForAgent(_)));
            append_agents(&mut block, self.agents, heading, now_ms, width, live_clocks)?;
        }
        if let StatusPhase::Working {
            reasoning_summary: Some(summary),
            ..
        } = self.phase
        {
            append_reasoning_preview(&mut block, summary, width, !live_clocks)?;
        }
        Ok(Some(block))
    }

    fn render_primary(
        &self,
        width: &WidthProfile,
        now_ms: i64,
        inline_tools: Option<ToolTally>,
    ) -> Result<BufferBlock> {
        let (text, clock) = self.primary_label(now_ms, inline_tools);
        let mut block = literal(width, BlockId(self.id.to_owned()), &text, 0)?;
        if let Some(mut clock) = clock {
            (clock.row, clock.column) = wrapped_position(&block.text.wire_rows(), clock.column);
            block.metadata.clocks.push(clock);
        }
        block.metadata.status = Some(self.phase.presentation(self.animated));
        decorate_phase(&mut block, self.id, &self.phase);
        Ok(block)
    }

    fn primary_label(
        &self,
        now_ms: i64,
        inline_tools: Option<ToolTally>,
    ) -> (String, Option<LiveClock>) {
        let live_clocks = inline_tools.is_none();
        let (mut text, primary_clock) = if matches!(self.phase, StatusPhase::Idle) {
            match &self.checks {
                Some(checks) => checks.clock.map_or_else(
                    || ("Checks queued".into(), None),
                    |clock| elapsed_status("Working", clock, now_ms, live_clocks),
                ),
                None => (agents_heading(self.agents), None),
            }
        } else {
            primary_text_with_clock(&self.phase, now_ms, live_clocks)
        };
        if let Some(tools) = inline_tools
            && matches!(self.phase, StatusPhase::Working { .. })
        {
            text.push_str(" · ");
            text.push_str(&tool_tally_label(tools, None, " tools"));
        }
        if let Some((finished, total)) = self.checks.as_ref().map(|checks| checks.counts)
            && total > 0
        {
            text.push_str(&format!(" · {finished}/{total} checks finished"));
        }
        (text, primary_clock)
    }
}

fn primary_text_with_clock(
    status: &StatusPhase<'_>,
    now_ms: i64,
    live_clocks: bool,
) -> (String, Option<LiveClock>) {
    match *status {
        StatusPhase::Idle => ("Idle".into(), None),
        StatusPhase::Paused {
            review_waiting: false,
        } => ("Paused".into(), None),
        StatusPhase::Paused {
            review_waiting: true,
        } => ("Paused · plan review waits · /task resume".into(), None),
        StatusPhase::Blocked(reason) => (
            format!("Blocked · {reason} · /task resume · /task clear"),
            None,
        ),
        StatusPhase::Stopping {
            cancelled,
            collection,
        } => (
            collection
                .overdue_label()
                .unwrap_or(if cancelled { "Stopped" } else { "Working" })
                .into(),
            None,
        ),
        StatusPhase::Compacting(started_at_ms) => elapsed_status(
            "Compacting",
            ExchangeClock::Running {
                elapsed_ms: 0,
                started_at_ms,
            },
            now_ms,
            live_clocks,
        ),
        StatusPhase::Finalizing { cancelled, error } => {
            let label = if cancelled {
                "Stopped"
            } else {
                "Saving exchange"
            };
            (
                error.map_or_else(|| label.into(), |error| format!("{label} failed · {error}")),
                None,
            )
        }
        StatusPhase::Working {
            label,
            handoff: true,
            ..
        } => (label.into(), None),
        StatusPhase::Working {
            label,
            clock,
            attention_files,
            ..
        } => {
            let (mut text, clock) = elapsed_status(label, clock, now_ms, live_clocks);
            if let Some(count) = attention_files {
                let attention = match count {
                    0 => "all files matched".into(),
                    1 => "1 file needs attention".into(),
                    count => format!("{count} files need attention"),
                };
                text.push_str(" · ");
                text.push_str(&attention);
            }
            (text, clock)
        }
        StatusPhase::AwaitingInput => ("Waiting for your answer".into(), None),
        StatusPhase::AwaitingApproval => ("Waiting for your approval".into(), None),
        StatusPhase::AwaitingPlanReview(revision) => (
            format!("Waiting for plan review · revision {revision}"),
            None,
        ),
        StatusPhase::RetryingPlan { label, clock } => {
            elapsed_status(label, clock, now_ms, live_clocks)
        }
        StatusPhase::RetryingProvider { label, retry } => {
            let label = format!("{label} · retry {}/{}", retry.attempt, retry.max_attempts);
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
        StatusPhase::PlanningFailed(reason) => (format!("Planning stopped · {reason}"), None),
        StatusPhase::WaitingForAgent(0) => ("Working".into(), None),
        StatusPhase::WaitingForAgent(1) => ("Working · 1 agent running".into(), None),
        StatusPhase::WaitingForAgent(count) => (format!("Working · {count} agents running"), None),
    }
}

fn elapsed_status(
    label: &str,
    clock: ExchangeClock,
    now_ms: i64,
    live: bool,
) -> (String, Option<LiveClock>) {
    if live
        && let ExchangeClock::Running {
            elapsed_ms,
            started_at_ms,
        } = clock
    {
        return (
            label.into(),
            Some(LiveClock {
                row: 0,
                column: label.len(),
                started_at_ms: Some(started_at_ms),
                base_elapsed_ms: elapsed_ms,
                countdown_to_ms: None,
                prefix: " · ".into(),
                suffix: String::new(),
                width: None,
                capture: "ForgeTimelineStatus".into(),
            }),
        );
    }
    (
        format!("{label} · {}", elapsed_label(clock.elapsed(now_ms) / 1_000)),
        None,
    )
}

fn decorate_phase(block: &mut BufferBlock, id: &str, status: &StatusPhase<'_>) {
    let range = TextRange {
        start: TextPosition { row: 0, column: 0 },
        end: TextPosition {
            row: block.text.row_count(),
            column: 0,
        },
    };
    if matches!(status, StatusPhase::AwaitingPlanReview(_)) {
        block.metadata.decoration.push(Decoration {
            range,
            capture: "ForgeTimelineStatus".into(),
            priority: 100,
        });
        return;
    }
    let role = match status {
        StatusPhase::Working { .. } => "working",
        StatusPhase::AwaitingInput => "question",
        _ => return,
    };
    block.metadata.target.push(TargetRange {
        id: TargetId(format!("{id}:{role}")),
        range,
    });
}
