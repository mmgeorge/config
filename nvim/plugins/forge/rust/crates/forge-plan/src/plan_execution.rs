use crate::{ExchangeAnchor, SemanticProgress};
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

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
    Failed {
        title: String,
        reason: String,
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
            Self::Failed { title, reason } => format!(
                "Plan failed: {title} — {}",
                reason.replace(['\n', '\r'], " ")
            ),
        }
    }
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
/// Positions an execution event within its owning exchange.
pub struct PlanExecutionLifecycleRecord {
    pub anchor: Option<ExchangeAnchor>,
    pub sequence: u64,
    pub after_exchange_id: Option<String>,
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
    #[serde(default)]
    pub manual_verification: Vec<String>,
    #[serde(default)]
    pub implementation_report: Option<super::implementation_report::ImplementationReportRef>,
    pub planning_provider_session_id: Option<String>,
    pub execution_provider_session_id: Option<String>,
    pub lifecycle: Vec<PlanExecutionLifecycleRecord>,
    pub findings: Vec<String>,
    pub progress: SemanticProgress,
    pub revision_history: Vec<ExecutionRevision>,
    #[serde(default)]
    /// Carries accepted reviewer notes into initial, resumed, and live review responses.
    pub approval_comments: Vec<String>,
    pub pending_revision_reason: Option<String>,
    pub resume_after_review: bool,
    /// File digests from the most recent implementation scan.
    #[serde(rename = "observed_source")]
    pub scanned_sources: BTreeMap<String, String>,
    /// Workspace checkpoint linked to the implementation.
    #[serde(default, rename = "observed_checkpoint")]
    pub workspace_checkpoint: Option<String>,
    /// Working draft version used by the most recent implementation scan.
    #[serde(default, rename = "observed_document_version")]
    pub scanned_draft_version: u64,
    pub created_at_ms: i64,
    pub completed_at_ms: Option<i64>,
}

#[derive(Clone, Debug, serde::Serialize, serde::Deserialize, Eq, PartialEq)]
pub struct ExecutionStatus {
    pub status: PlanExecutionState,
    pub revision: u32,
    pub generation: u64,
    pub findings: Vec<String>,
    pub instructions: String,
}

impl PlanExecutionRecord {
    /// Read the committed state, findings, and implementation instructions.
    pub fn status_response(&self) -> ExecutionStatus {
        ExecutionStatus {
            status: self.state,
            revision: self.revision,
            generation: self.generation,
            findings: self.findings.clone(),
            instructions: self.instructions(),
        }
    }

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
            after_exchange_id: None,
            occurred_at_ms,
            event,
        });
    }
}
