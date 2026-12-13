use super::ExchangeAnchor;
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
/// Retains source identities and comparison findings without claiming behavioral proof.
pub struct SemanticProgress {
    pub matched: Vec<String>,
    pub missing: Vec<String>,
    pub different: Vec<String>,
    pub unverified: Vec<String>,
    pub warning: Vec<String>,
    pub source_digest: BTreeMap<String, String>,
    #[serde(default)]
    pub declaration_changes: Vec<DeclarationMismatch>,
}

impl SemanticProgress {
    /// Report whether every comparable planned file satisfies the accepted target.
    pub fn conforms(&self) -> bool {
        self.missing.is_empty() && self.different.is_empty() && self.unverified.is_empty()
    }

    /// Return corrective findings without presenting warnings as mismatches.
    pub fn findings(&self) -> Vec<String> {
        self.missing
            .iter()
            .map(|path| format!("{path}: missing planned file"))
            .chain(self.different.iter().cloned())
            .chain(self.unverified.iter().cloned())
            .collect()
    }
}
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

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
/// States whether a manual check, or the Verify phase as a whole, passed, failed, or could not run.
pub enum VerificationStatus {
    Passed,
    Failed,
    Blocked,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
/// Holds a submitted Verify report: one result per manual check, the defects found, and the
/// overall status Harness derives from them.
pub struct VerificationReport {
    pub status: VerificationStatus,
    #[serde(default)]
    pub manual_checks: Vec<ManualCheckResult>,
    /// Cites the evidence behind the findings.
    #[serde(default)]
    pub observed_in: Vec<String>,
    #[serde(default)]
    pub findings: Vec<String>,
    #[serde(default)]
    pub reason: Option<String>,
    #[serde(default)]
    pub reuse_reason: Option<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
/// Records one accepted manual check, what the agent observed, and where it observed it.
pub struct ManualCheckResult {
    /// Holds the accepted manual check text from `## Manual checks`.
    pub label: String,
    pub status: VerificationStatus,
    /// Describes what the agent observed while performing the check.
    pub note: String,
    /// Cites the tool results and passed checks that show the result.
    #[serde(default)]
    pub observed_in: Vec<String>,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
/// Retains an accepted-to-observed declaration patch at verification time.
pub struct DeclarationMismatch {
    pub path: String,
    pub name: String,
    pub diff: String,
    pub finding: String,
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
    /// Format the transcript headline for an execution observation.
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
use serde_json::Value;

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
    pub observed_source: BTreeMap<String, String>,
    #[serde(default)]
    pub observed_checkpoint: Option<String>,
    #[serde(default)]
    pub observed_document_version: u64,
    pub created_at_ms: i64,
    pub completed_at_ms: Option<i64>,
}

impl PlanExecutionRecord {
    /// Describe the committed state and its next legal operation.
    pub fn response(&self) -> Value {
        serde_json::to_value(self.status_response()).expect("serialize execution status")
    }

    /// Embed the committed status in a control receipt without re-encoding it first.
    pub fn status_response(&self) -> impl serde::Serialize + '_ {
        #[derive(serde::Serialize)]
        struct ExecutionStatus<'a> {
            status: &'a PlanExecutionState,
            revision: u32,
            generation: u64,
            findings: &'a [String],
            instructions: String,
        }
        ExecutionStatus {
            status: &self.state,
            revision: self.revision,
            generation: self.generation,
            findings: &self.findings,
            instructions: self.instructions(),
        }
    }

    /// Describe the work bound to the accepted semantic contract.
    pub fn instructions(&self) -> String {
        "Implement the accepted revision in the project workspace. Run validation only \
         through check_run using saved definitions from check_definition_list (shown in /checks). \
         The accepted revision's effective check selections, planned cases, and manual actions \
         define the required verification. Do not treat older revisions, checkpoint summaries, \
         or suggested commands as additional completion requirements. Fix required check \
         failures and report what you ran or did not run. Once the accepted work and its \
         required verification are ready, write implementation.md and call plan_complete with no arguments. \
         Fix unintended differences. Explain intentional deviations by calling plan_complete again \
         with the returned IDs grouped by reason. You may edit the report before retrying. \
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
