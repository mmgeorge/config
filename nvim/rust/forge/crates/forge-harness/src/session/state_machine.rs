use std::sync::Arc;

use serde::{Deserialize, Serialize};

use crate::{
    broker::ElicitationOwner,
    exchange::{ActiveWait, Exchange, ExchangeActivity, ExchangeState},
    plan::{PlanExecutionRecord, PlanRecord, PlanState, execution::SemanticProgress},
};

/// Represents the user-visible work class rendered by the timeline status.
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

    /// Label an exchange whose activity finished.
    pub fn completed_label(self) -> &'static str {
        match self {
            Self::Working | Self::HandingOff | Self::ChecksStarting | Self::Goal => "Thought",
            Self::Planning | Self::Revising => "Planned",
            Self::Implementing => "Implemented",
            Self::Checking => "Checked",
        }
    }

    /// Name the task phase independently of its transition.
    pub fn lifecycle_label(self) -> &'static str {
        match self {
            Self::Working | Self::HandingOff => "Work",
            Self::Planning => "Planning",
            Self::Revising => "Plan revision",
            Self::Implementing => "Plan implementation",
            Self::Checking | Self::ChecksStarting => "Checks",
            Self::Goal => "Goal",
        }
    }

    /// Render a persisted task lifecycle event.
    pub fn event(self, action: LifecycleAction) -> String {
        format!("{} {}", self.lifecycle_label(), action.label())
    }

    /// Keeps historical exchanges independent of the session's active task.
    pub fn from_exchange(_exchange: &Exchange) -> Self {
        Self::Working
    }
}

#[derive(Clone, Copy)]
/// Distinguishes entry, automatic continuation, and explicit resumption.
pub enum LifecycleAction {
    Started,
    Continued,
    Resumed,
}

impl LifecycleAction {
    fn label(self) -> &'static str {
        match self {
            Self::Started => "started",
            Self::Continued => "continued",
            Self::Resumed => "resumed",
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
    /// Keep the exchange working while its background owners can still deliver results.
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
        match (self, task.and_then(crate::task::Task::blocked_cause)) {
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
        collection: crate::exchange::ExchangeCollection,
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
        outcome: Option<crate::exchange::ExchangeOutcome>,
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
        owner: ElicitationOwner,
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
        retry: crate::provider::retry::ProviderRetry,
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
/// Retains compact comparison counts for notifications and shared evidence for local projection.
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
    /// Shared comparison detail for local transcript projection; omitted from wire notifications.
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
            comparison_revision: record.observed_document_version,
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

#[derive(Clone, Debug)]
pub(crate) struct PlanStatus {
    pub id: String,
    pub state: PlanState,
    pub model_revision: u32,
    pub review_questions_pending: bool,
    pub elicitation: bool,
    pub generation: crate::plan::PlanGeneration,
}

impl From<&PlanRecord> for PlanStatus {
    fn from(plan: &PlanRecord) -> Self {
        Self {
            id: plan.id.clone(),
            state: plan.state,
            model_revision: plan.model_revision,
            review_questions_pending: plan
                .review_questions()
                .is_some_and(|questions| questions.has_pending_decisions()),
            elicitation: plan.elicitation.is_some(),
            generation: plan.generation.clone(),
        }
    }
}

impl SessionPhase {
    /// Project execution progress only when the phase displays it.
    pub(crate) fn apply_execution(&mut self, record: &PlanExecutionRecord) {
        if let Self::Working { execution, .. } = self {
            *execution = Some(Box::new(ExecutionStatus::from_record(record)));
            return;
        }
        if matches!(self, Self::Idle) && record.state == crate::plan::PlanExecutionState::Paused {
            *self = Self::Paused { waiting: None };
        }
    }

    /// Resolve one deterministic workflow phase from the session's durable owners.
    pub fn resolve(
        active_plan: Option<&PlanRecord>,
        active_wait: Option<&ActiveWait>,
        exchange: Option<&Exchange>,
    ) -> Self {
        Self::resolve_status(
            active_plan.map(PlanStatus::from).as_ref(),
            active_wait,
            exchange,
        )
    }

    pub(crate) fn resolve_status(
        active_plan: Option<&PlanStatus>,
        active_wait: Option<&ActiveWait>,
        exchange: Option<&Exchange>,
    ) -> Self {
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
        let active_wait = active_wait.filter(|wait| {
            exchange.is_some_and(|exchange| {
                exchange.id == wait.exchange_id
                    && matches!(
                        exchange.activity(),
                        ExchangeActivity::Active | ExchangeActivity::WaitingForAgent
                    )
            })
        });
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
                return Self::WaitingForAgent {
                    agent_count: active_wait.map_or(0, |wait| wait.agent_count),
                };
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
        if let Some(plan) = active_plan
            .filter(|plan| !executing && (plan.review_questions_pending || plan.elicitation))
        {
            return Self::AwaitingInput {
                owner: if plan.review_questions_pending {
                    ElicitationOwner::PlanReview
                } else {
                    ElicitationOwner::Plan
                },
                plan_id: Some(plan.id.clone()),
                exchange_id: None,
            };
        }
        // A tool waiting for the user's answer pauses the exchange's clock and reads as
        // `AwaitingInput`; the question lives in the question controller rather than on the
        // exchange, so without the activity the phase fell through to idle while it waited.
        if let Some(exchange) = exchange.filter(|exchange| {
            exchange.state() == ExchangeState::Running
                && (exchange.activity() == ExchangeActivity::AwaitingInput
                    || !executing
                        && (exchange.awaiting_input() || exchange.elicitation().is_some()))
        }) {
            return Self::AwaitingInput {
                owner: ElicitationOwner::Interaction,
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
                activity: WorkflowActivity::from_exchange(exchange),
            };
        }
        let working = exchange
            .filter(|exchange| exchange.activity() == ExchangeActivity::Active)
            .map(|exchange| {
                let activity = WorkflowActivity::from_exchange(exchange);
                (
                    exchange.execution_started_at_ms(),
                    exchange.duration_ms(),
                    activity,
                    exchange.latest_reasoning_summary().map(str::to_owned),
                    exchange.running_tool_label(),
                )
            });
        if let Some(wait) = active_wait {
            return Self::WaitingForAgent {
                agent_count: wait.agent_count,
            };
        }
        if let (
            Some(plan),
            Some((
                started_at_ms,
                duration_ms,
                activity @ (WorkflowActivity::Planning | WorkflowActivity::Revising),
                _,
                _,
            )),
        ) = (
            active_plan.filter(|plan| {
                matches!(plan.state, PlanState::Generating | PlanState::Revising)
                    && plan.generation.budget.turn_count > 0
            }),
            working.as_ref(),
        ) {
            return Self::RetryingPlanGeneration {
                plan_id: plan.id.clone(),
                turn: plan.generation.budget.turn_count + 1,
                max_turn: plan.generation.budget.max_turn_count,
                started_at_ms: *started_at_ms,
                duration_ms: *duration_ms,
                activity: *activity,
            };
        }
        if let Some((started_at_ms, duration_ms, activity, reasoning, running_tool)) = working {
            return Self::Working {
                started_at_ms,
                duration_ms,
                activity,
                reasoning_summary: reasoning,
                running_tool,
                execution: None,
            };
        }
        Self::Idle
    }

    /// Computes elapsed time from recorded intervals without inventing a running clock.
    pub(crate) fn elapsed_ms(&self, now_ms: i64) -> u64 {
        match self {
            Self::Working {
                duration_ms,
                started_at_ms,
                ..
            }
            | Self::RetryingPlanGeneration {
                duration_ms,
                started_at_ms,
                ..
            } => duration_ms.saturating_add(
                started_at_ms.map_or(0, |started| now_ms.saturating_sub(started).max(0) as u64),
            ),
            Self::Compacting { started_at_ms, .. } => {
                now_ms.saturating_sub(*started_at_ms).max(0) as u64
            }
            _ => 0,
        }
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
                    collection: crate::exchange::ExchangeCollection::Pending
                        | crate::exchange::ExchangeCollection::Settling,
                    cancelled: false,
                }
        ) || matches!(
            self,
            // A cancelled exchange reads as stopped while its result is saved.
            Self::Finalizing { error: None, outcome, .. }
                if *outcome != Some(crate::exchange::ExchangeOutcome::Cancelled)
        )
    }

    /// Selects periodic text refresh only when elapsed time can advance.
    pub(crate) fn ticking(&self) -> bool {
        matches!(
            self,
            Self::Working {
                started_at_ms: Some(_),
                ..
            } | Self::RetryingPlanGeneration {
                started_at_ms: Some(_),
                ..
            } | Self::Compacting { .. }
                | Self::RetryingProvider {
                    retry: crate::provider::retry::ProviderRetry {
                        retry_at_ms: Some(_),
                        ..
                    },
                    ..
                }
        )
    }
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
