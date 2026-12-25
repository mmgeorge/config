use std::sync::Arc;

use serde::{Deserialize, Serialize};

use forge_plan::SemanticProgress;
use crate::plan::{PlanExecutionRecord, PlanRecord, PlanState};
use crate::session::PlanQuestionSource;
use crate::session::{Exchange, ExchangeActivity, ExchangeState};

/// The work currently shown in the timeline status.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum WorkflowActivity {
    Working,
    /// A finished turn's queued successor is about to start. Status shows the work continuing,
    /// and the editor reads the hand-off to leave the finished exchange where it is.
    HandingOff,
    /// A finished Implement turn's check run is reserved but has no record yet. Status keeps
    /// reading `Working` until the check count and rows are published together, so entering
    /// Check changes the status height once.
    ChecksStarting,
    Planning,
    Revising,
    Implementing,
    Checking,
    Goal,
}

impl WorkflowActivity {
    /// Label an active exchange and its live status with the same activity.
    pub fn active_label(self) -> &'static str {
        match self {
            Self::Working
            | Self::HandingOff
            | Self::ChecksStarting
            | Self::Checking
            | Self::Goal => "Working",
            Self::Planning => "Planning",
            Self::Revising => "Revising plan",
            Self::Implementing => "Implementing",
        }
    }
}

/// A decision that waits for the user while its task is paused.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum PausedWait {
    /// A submitted plan revision awaits review.
    PlanReview { plan_id: String, revision: u32 },
}

impl SessionPhase {
    /// Keep the transition between two exchanges visible to the editor.
    pub(crate) fn is_handoff(&self) -> bool {
        matches!(self, Self::Working { activity: WorkflowActivity::HandingOff, .. })
    }

    /// Keep the exchange working while background jobs can still finish.
    pub(crate) fn working_between_turns(exchange: Option<&Exchange>) -> Self {
        Self::Working {
            started_at_ms: None,
            duration_ms: exchange.map_or(0, Exchange::duration_ms),
            activity: WorkflowActivity::Working,
            reasoning_summary: None,
            running_tool: None,
            execution: None,
        }
    }

    /// Pause the task this phase belongs to, keeping a plan review that waits for the user.
    ///
    /// Only a phase in which nothing runs yields. A turn still stopping keeps that phase,
    /// because its pause has not taken effect and showing Paused first would flash before
    /// Stopping returns. A turn that runs while the task is paused, such as an ordinary prompt
    /// in a session whose plan a restart paused, keeps its own phase, so the status row shows
    /// its elapsed time and interrupt key instead of a pause that describes only the task.
    pub(crate) fn paused(self) -> Self {
        let waiting = match self {
            running @ (Self::Stopping { .. }
            | Self::Compacting { .. }
            | Self::Finalizing { .. }
            | Self::Working { .. }
            | Self::AwaitingApproval { .. }
            | Self::AwaitingInput {
                exchange_id: Some(_),
                ..
            }
            | Self::RetryingPlanGeneration { .. }
            | Self::RetryingProvider { .. }
            | Self::WaitingForAgent { .. }) => return running,
            Self::AwaitingPlanReview { plan_id, revision } => {
                Some(PausedWait::PlanReview { plan_id, revision })
            }
            Self::Paused { waiting } => waiting,
            _ => None,
        };
        Self::Paused { waiting }
    }

    /// Name a blocked task's cause in place of an idle phase.
    ///
    /// Only an idle phase yields: a turn still stopping or finalizing, or queued input handing
    /// off to its turn, describes what happens next better than the block it replaces.
    pub(crate) fn blocked_by(self, task: Option<&crate::task::Task>) -> Self {
        match (
            self,
            task.and_then(crate::task::Task::blocked_cause),
        ) {
            (Self::Idle, Some(reason)) => Self::Blocked { reason },
            (phase, _) => phase,
        }
    }
}

/// Represents the authoritative workflow phase exposed to one session timeline.
#[derive(Clone, Debug, Deserialize, Default, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum SessionPhase {
    #[default]
    Idle,
    /// The task is paused; `waiting` names a decision that still waits for the user, so the
    /// status can say what resuming leads to.
    Paused {
        #[serde(skip_serializing_if = "Option::is_none")]
        waiting: Option<PausedWait>,
    },
    /// A Goal or Execute task stopped continuing on its own; `reason` says why, so the status
    /// can name it beside the commands that resume or end the task.
    Blocked {
        reason: String,
    },
    /// The owner is collecting the exchange's turn. The status never names this interval:
    /// it reads as stopped when the turn was cancelled and as work when the turn runs again.
    Stopping {
        collection: crate::session::ExchangeCollection,
        /// The turn was cancelled, as opposed to stopped so that it can run again.
        cancelled: bool,
    },
    Compacting {
        started_at_ms: i64,
        /// A turn of an unfinished exchange waits for this compaction: the turn it stopped runs
        /// again, or a running turn continues, once it ends. A compaction between turns, such as
        /// one while a plan waits in review, holds no turn.
        turn_waiting: bool,
    },
    Finalizing {
        exchange_id: String,
        outcome: Option<crate::session::ExchangeOutcome>,
        error: Option<String>,
    },
    Working {
        /// Accumulated execution intervals, excluding user waits.
        duration_ms: u64,
        /// Current execution interval, absent while processing a settled provider result.
        started_at_ms: Option<i64>,
        activity: WorkflowActivity,
        reasoning_summary: Option<String>,
        /// The newest running root tool, with a count when other calls overlap it.
        #[serde(skip_serializing_if = "Option::is_none")]
        running_tool: Option<String>,
        execution: Option<Box<ExecutionStatus>>,
    },
    AwaitingInput {
        #[serde(rename = "owner")]
        source: PlanQuestionSource,
        plan_id: Option<String>,
        exchange_id: Option<String>,
    },
    AwaitingPlanReview {
        plan_id: String,
        revision: u32,
    },
    AwaitingApproval {
        /// Exchange whose permission request owns the wait.
        exchange_id: String,
    },
    RetryingPlanGeneration {
        plan_id: String,
        turn: u32,
        max_turn: u32,
        /// Accumulated execution intervals retained across planning continuations.
        duration_ms: u64,
        /// Current execution interval, excluding approval and question waits.
        started_at_ms: Option<i64>,
        activity: WorkflowActivity,
    },
    RetryingProvider {
        retry: crate::session::provider::retry::ProviderRetry,
        activity: WorkflowActivity,
    },
    PlanningFailed {
        plan_id: String,
        turn_count: u32,
        reason: String,
    },
    WaitingForAgent {
        agent_count: usize,
    },
}

#[derive(Clone, Debug, Deserialize, Serialize)]
/// Retains compact comparison counts for notifications and shared evidence for local view.
pub struct ExecutionStatus {
    /// Execution identity used to preserve detail folds across progress updates.
    pub id: String,
    /// Monotonic comparison revision carried from the execution record.
    #[serde(default)]
    pub comparison_revision: u64,
    /// Whether the latest comparison recorded matched, mismatched, or unverified evidence.
    #[serde(default)]
    pub has_comparison: bool,
    /// Distinct files with missing, different, or unverified comparison findings.
    #[serde(default)]
    pub attention_file_count: usize,
    /// Shared comparison detail for local transcript view; omitted from wire notifications.
    #[serde(skip)]
    pub progress: Option<Arc<SemanticProgress>>,
}

impl PartialEq for ExecutionStatus {
    fn eq(&self, other: &Self) -> bool {
        self.id == other.id
            && self.comparison_revision == other.comparison_revision
            && self.has_comparison == other.has_comparison
            && self.attention_file_count == other.attention_file_count
            && match (&self.progress, &other.progress) {
                (Some(left), Some(right)) => Arc::ptr_eq(left, right) || left == right,
                (None, None) => true,
                _ => false,
            }
    }
}

impl Eq for ExecutionStatus {}

impl ExecutionStatus {
    /// Build a slim execution status from a comparison snapshot.
    pub fn new(id: String, comparison_revision: u64, progress: SemanticProgress) -> Self {
        let has_comparison = progress_has_comparison(&progress);
        let attention_file_count = if has_comparison {
            attention_file_count(&progress)
        } else {
            0
        };
        Self {
            id,
            comparison_revision,
            has_comparison,
            attention_file_count,
            progress: has_comparison.then(|| Arc::new(progress)),
        }
    }

    /// Build a slim execution status from an execution record.
    pub fn from_record(record: &PlanExecutionRecord) -> Self {
        let has_comparison = progress_has_comparison(&record.progress);
        let attention_file_count = if has_comparison {
            attention_file_count(&record.progress)
        } else {
            0
        };
        Self {
            id: record.id.clone(),
            comparison_revision: record.scanned_draft_version,
            has_comparison,
            attention_file_count,
            progress: has_comparison.then(|| Arc::new(record.progress.clone())),
        }
    }

    /// Reports recorded comparison evidence without treating an empty result as running work.
    pub(crate) fn has_comparison(&self) -> bool {
        self.has_comparison
    }
}

fn progress_has_comparison(progress: &SemanticProgress) -> bool {
    !progress.matched.is_empty()
        || !progress.missing.is_empty()
        || !progress.different.is_empty()
        || !progress.unverified.is_empty()
        || !progress.declaration_changes.is_empty()
}

fn attention_file_count(progress: &SemanticProgress) -> usize {
    progress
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
        .len()
}

impl SessionPhase {
    /// Attach implementation progress to a working status or show the paused task.
    pub(crate) fn apply_execution(&mut self, record: &PlanExecutionRecord) {
        if let Self::Working { execution, .. } = self {
            *execution = Some(Box::new(ExecutionStatus::from_record(record)));
            return;
        }
        if matches!(self, Self::Idle)
            && record.state == crate::plan::PlanExecutionState::Paused
        {
            *self = Self::Paused { waiting: None };
        }
    }

    /// Resolve the session status from its current plan and exchange.
    pub fn resolve(active_plan: Option<&PlanRecord>, exchange: Option<&Exchange>) -> Self {
        if let Some((collection, cancelled)) = exchange.and_then(|exchange| {
            exchange
                .collection
                .map(|collection| (collection, exchange.cancellation_requested))
        }) {
            return Self::Stopping {
                collection,
                cancelled,
            };
        }
        if let Some(exchange) = exchange
            && let Some(started_at_ms) = exchange.compaction_started_at_ms()
        {
            return Self::Compacting {
                started_at_ms,
                turn_waiting: !exchange.is_finished(),
            };
        }
        match exchange.map(Exchange::activity) {
            Some(ExchangeActivity::Paused) => return Self::Paused { waiting: None },
            Some(ExchangeActivity::AwaitingApproval) => {
                return Self::AwaitingApproval {
                    exchange_id: exchange.unwrap().id.clone(),
                };
            }
            Some(ExchangeActivity::Compacting { started_at_ms }) => {
                return Self::Compacting {
                    started_at_ms,
                    turn_waiting: true,
                };
            }
            Some(ExchangeActivity::WaitingForAgent) => {
                return Self::WaitingForAgent { agent_count: 0 };
            }
            _ => {}
        }
        let executing = exchange.is_some_and(|exchange| {
            exchange.state() == ExchangeState::Running
                && exchange.execution_started_at_ms().is_some()
        });
        if let Some(exchange) =
            exchange.filter(|exchange| exchange.state() == ExchangeState::Finalizing)
        {
            return Self::Finalizing {
                exchange_id: exchange.id.clone(),
                outcome: exchange.finalization_outcome(),
                error: exchange.finalization_error.clone(),
            };
        }
        if let Some(plan) = active_plan.filter(|plan| plan.state == PlanState::Failed) {
            return Self::PlanningFailed {
                plan_id: plan.id.clone(),
                turn_count: plan.generation.budget.turn_count,
                reason: if plan.generation.budget.turn_count
                    >= plan.generation.budget.max_turn_count
                {
                    "continuation limit reached"
                } else if plan.generation.budget.consecutive_no_progress
                    >= plan.generation.budget.max_consecutive_no_progress
                {
                    "no progress limit reached"
                } else {
                    "planning could not finish"
                }
                .into(),
            };
        }
        if !executing
            && let Some(plan) = active_plan
            && let Some(source) = plan_question_source(plan)
        {
            return Self::AwaitingInput {
                source,
                plan_id: Some(plan.id.clone()),
                exchange_id: None,
            };
        }
        // A tool can wait on a session question without recording it on the exchange.
        if let Some(exchange) = exchange.filter(|exchange| {
            exchange.state() == ExchangeState::Running
                && (exchange.activity() == ExchangeActivity::AwaitingInput
                    || !executing
                        && (exchange.awaiting_input() || exchange.elicitation().is_some()))
        }) {
            return Self::AwaitingInput {
                source: PlanQuestionSource::Interaction,
                plan_id: None,
                exchange_id: Some(exchange.id.clone()),
            };
        }
        if let Some(plan) =
            active_plan.filter(|plan| !executing && plan.state == PlanState::AwaitingReview)
        {
            return Self::AwaitingPlanReview {
                plan_id: plan.id.clone(),
                revision: plan.model_revision,
            };
        }
        if let Some(exchange) =
            exchange.filter(|exchange| exchange.activity() == ExchangeActivity::Active)
            && let Some(retry) = &exchange.provider_retry
        {
            return Self::RetryingProvider {
                retry: retry.clone(),
                activity: WorkflowActivity::Working,
            };
        }
        if let Some(exchange) = exchange.filter(|exchange| exchange.activity() == ExchangeActivity::Active) {
            return Self::Working {
                started_at_ms: exchange.execution_started_at_ms(),
                duration_ms: exchange.duration_ms(),
                activity: WorkflowActivity::Working,
                reasoning_summary: exchange.latest_reasoning_summary().map(str::to_owned),
                running_tool: exchange.running_tool_label(),
                execution: None,
            };
        }
        Self::Idle
    }

    /// Selects animation from lifecycle ownership rather than text or clock presence.
    pub(crate) fn animated(&self) -> bool {
        matches!(
            self,
            Self::Working { .. }
                | Self::RetryingPlanGeneration { .. }
                | Self::RetryingProvider { .. }
                | Self::Compacting { .. }
                | Self::WaitingForAgent { .. }
                | Self::Stopping {
                    collection: crate::session::ExchangeCollection::Pending
                        | crate::session::ExchangeCollection::Settling,
                    cancelled: false,
                }
        ) || matches!(
            self,
            // A cancelled exchange reads as stopped while its result is saved.
            Self::Finalizing { error: None, outcome, .. }
                if *outcome != Some(crate::session::ExchangeOutcome::Cancelled)
        )
    }
}

fn plan_question_source(plan: &PlanRecord) -> Option<PlanQuestionSource> {
    if plan
        .review_questions()
        .is_some_and(|questions| questions.has_pending_decisions())
    {
        return Some(PlanQuestionSource::PlanReview);
    }
    plan.elicitation.as_ref().map(|_| PlanQuestionSource::Plan)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn execution_status_skips_progress_on_wire_and_shares_arc_on_clone() {
        let progress = SemanticProgress {
            matched: vec!["src/alpha.rs".into()],
            missing: vec!["src/beta.rs: missing entry".into()],
            different: vec![
                "src/beta.rs: signature differs".into(),
                "src/gamma.rs: body differs".into(),
            ],
            unverified: vec!["src/delta.rs: parse error".into()],
            ..Default::default()
        };
        let status = ExecutionStatus::new("exec-1".into(), 4, progress);
        assert!(status.has_comparison());
        assert_eq!(status.comparison_revision, 4);
        assert_eq!(status.attention_file_count, 3);

        let cloned = status.clone();
        assert_eq!(status, cloned);
        assert!(Arc::ptr_eq(
            status.progress.as_ref().unwrap(),
            cloned.progress.as_ref().unwrap()
        ));

        let phase = SessionPhase::Working {
            duration_ms: 1_000,
            started_at_ms: Some(0),
            activity: WorkflowActivity::Implementing,
            reasoning_summary: None,
            running_tool: None,
            execution: Some(Box::new(status)),
        };
        let encoded = serde_json::to_string(&phase).expect("serialize working phase");
        assert!(!encoded.contains("src/beta.rs"));
        assert!(!encoded.contains("progress"));
        assert!(encoded.contains("\"attention_file_count\":3"));
        assert!(encoded.contains("\"comparison_revision\":4"));
        assert!(encoded.contains("\"has_comparison\":true"));

        let decoded: SessionPhase =
            serde_json::from_str(&encoded).expect("deserialize working phase");
        let SessionPhase::Working {
            execution: Some(decoded_exec),
            ..
        } = decoded
        else {
            panic!("expected working phase with execution");
        };
        assert_eq!(decoded_exec.id, "exec-1");
        assert_eq!(decoded_exec.comparison_revision, 4);
        assert!(decoded_exec.has_comparison);
        assert_eq!(decoded_exec.attention_file_count, 3);
        assert!(decoded_exec.progress.is_none());
    }

    #[test]
    fn execution_status_equality_detects_progress_content_changes() {
        let first = ExecutionStatus::new(
            "exec-1".into(),
            1,
            SemanticProgress {
                different: vec!["src/alpha.rs: mismatch A".into()],
                ..Default::default()
            },
        );
        let second = ExecutionStatus::new(
            "exec-1".into(),
            1,
            SemanticProgress {
                different: vec!["src/alpha.rs: mismatch B".into()],
                ..Default::default()
            },
        );
        assert_ne!(first, second);
    }
}
