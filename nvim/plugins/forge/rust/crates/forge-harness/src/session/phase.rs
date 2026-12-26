use serde::{Deserialize, Serialize};

use crate::plan::{PlanRecord, PlanState};
use crate::session::{Exchange, ExchangeActivity, ExchangeState};

/// The work currently shown in the timeline status.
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
        matches!(
            self,
            Self::Working {
                handing_off: true,
                ..
            }
        )
    }

    /// Keep the exchange working while background jobs can still finish.
    pub(crate) fn working_between_turns(exchange: Option<&Exchange>) -> Self {
        Self::Working {
            started_at_ms: None,
            duration_ms: exchange.map_or(0, Exchange::duration_ms),
            handing_off: false,
            reasoning_summary: None,
            running_tool: None,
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
            | Self::RetryingProvider { .. }) => return running,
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
        /// A finished turn's queued successor is about to start. Status shows the work continuing,
        /// and the editor reads the hand-off to leave the finished exchange where it is.
        handing_off: bool,
        reasoning_summary: Option<String>,
        /// The newest running root tool, with a count when other calls overlap it.
        #[serde(skip_serializing_if = "Option::is_none")]
        running_tool: Option<String>,
    },
    AwaitingInput {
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
    RetryingProvider {
        retry: crate::session::provider::retry::ProviderRetry,
    },
    PlanningFailed {
        plan_id: String,
        turn_count: u32,
        reason: String,
    },
}

impl SessionPhase {
    /// Resolve the session status from its current plan and exchange.
    pub(crate) fn resolve(active_plan: Option<&PlanRecord>, exchange: Option<&Exchange>) -> Self {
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
            && plan
                .review_questions()
                .is_some_and(|questions| questions.has_pending_decisions())
        {
            return Self::AwaitingInput {
                plan_id: Some(plan.id.clone()),
                exchange_id: None,
            };
        }
        // A tool can wait on a session question without recording it on the exchange.
        if let Some(exchange) = exchange.filter(|exchange| {
            exchange.state() == ExchangeState::Running
                && (exchange.activity() == ExchangeActivity::AwaitingInput
                    || !executing && exchange.awaiting_input())
        }) {
            return Self::AwaitingInput {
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
            };
        }
        if let Some(exchange) =
            exchange.filter(|exchange| exchange.activity() == ExchangeActivity::Active)
        {
            return Self::Working {
                started_at_ms: exchange.execution_started_at_ms(),
                duration_ms: exchange.duration_ms(),
                handing_off: false,
                reasoning_summary: exchange.latest_reasoning_summary().map(str::to_owned),
                running_tool: exchange.running_tool_label(),
            };
        }
        Self::Idle
    }

    /// Selects animation from lifecycle ownership rather than text or clock presence.
    pub(crate) fn animated(&self) -> bool {
        matches!(
            self,
            Self::Working { .. }
                | Self::RetryingProvider { .. }
                | Self::Compacting { .. }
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
