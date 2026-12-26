use crate::{ExchangeAnchor, SemanticProgress};
use serde::{Deserialize, Serialize};

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
/// Separates execution suspension from its preserved phase.
pub enum PlanExecutionState {
    Active,
    Complete,
    Paused,
    Stalled,
    Blocked,
    Cancelled,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
/// Audits revision decisions independently from phase transitions.
pub struct ExecutionRevision {
    pub revision: u32,
    pub reason: String,
    pub approval: String,
    pub recorded_at_ms: i64,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
/// Describes a durable execution event for the native timeline.
pub enum PlanExecutionLifecycleEvent {
    Completed {
        title: String,
    },
    Review {
        title: String,
        revision: u32,
        state: PlanExecutionState,
    },
}

impl PlanExecutionLifecycleEvent {
    /// Format the transcript heading for an implementation event.
    pub fn heading(&self) -> String {
        match self {
            Self::Review {
                title, revision, ..
            } => format!("{title} · revision {revision}"),
            Self::Completed { title } => format!("Plan complete: {title}"),
        }
    }
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
/// Positions an execution event within its owning exchange.
pub struct PlanExecutionLifecycleRecord {
    pub anchor: Option<ExchangeAnchor>,
    pub sequence: u64,
    pub occurred_at_ms: i64,
    #[serde(flatten)]
    pub event: PlanExecutionLifecycleEvent,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
/// Owns an accepted design through implementation and settlement.
pub struct PlanExecutionRecord {
    pub id: String,
    pub session_id: String,
    pub plan_id: String,
    pub baseline_checkpoint: Option<String>,
    pub state: PlanExecutionState,
    pub original_revision: u32,
    pub revision: u32,
    pub generation: u64,
    /// Retain the manual actions associated with this accepted revision.
    pub manual_verification: Vec<String>,
    pub implementation_report: Option<super::implementation_report::ImplementationReportRef>,
    pub lifecycle: Vec<PlanExecutionLifecycleRecord>,
    pub findings: Vec<String>,
    /// Comparison saved with the completion, empty while the execution is unfinished.
    pub progress: SemanticProgress,
    pub revision_history: Vec<ExecutionRevision>,
    /// Carries accepted reviewer notes into initial, resumed, and live review responses.
    pub approval_comments: Vec<String>,
    pub pending_revision_reason: Option<String>,
    pub resume_after_review: bool,
    pub created_at_ms: i64,
    pub completed_at_ms: Option<i64>,
}

impl PlanExecutionRecord {
    /// Describe the work bound to the accepted semantic contract.
    pub fn instructions(&self) -> String {
        "Implement the accepted revision in the project workspace. Run validation only \
         through check_run using saved definitions from check_definition_list (shown in /checks). \
         The accepted revision's effective check selections, planned cases, and manual actions \
         define the required verification. Do not treat older revisions, checkpoint summaries, \
         or suggested commands as additional requirements. Fix required check \
         failures and report what you ran or did not run. Once the accepted work and its \
         required verification are ready, write implementation.md and call plan_complete with no arguments. \
         Use the report to describe what changed and any important implementation decisions. \
         Harness records deviations from the accepted plan in the implementation report. \
         Report any blocker the tool returns. If the contract should change, edit the supplied \
         plan directory and call plan_submit with a reason. The current revision still applies \
         until the amendment is accepted."
            .into()
    }

    /// Append an event at the execution's current causal position.
    pub fn append_lifecycle(
        &mut self,
        anchor: ExchangeAnchor,
        occurred_at_ms: i64,
        event: PlanExecutionLifecycleEvent,
    ) {
        let sequence = self
            .lifecycle
            .last()
            .map_or(1, |record| record.sequence + 1);
        self.lifecycle.push(PlanExecutionLifecycleRecord {
            anchor: Some(anchor),
            sequence,
            occurred_at_ms,
            event,
        });
    }
}
