use super::{DeclarationDesign, ExchangeAnchor, PlanDocument};
use anyhow::{Context, Result, ensure};
use serde::{Deserialize, Serialize};
use serde_json::{Value, json};
use std::collections::{BTreeMap, BTreeSet};
use std::path::Path;
use tokio::sync::{mpsc, oneshot};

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

impl VerificationReport {
    /// Iterate every evidence ID the report cites, from its findings and its manual checks.
    pub(crate) fn cited(&self) -> impl Iterator<Item = &String> {
        self.observed_in.iter().chain(
            self.manual_checks
                .iter()
                .flat_map(|check| &check.observed_in),
        )
    }
}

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

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
/// Retains an accepted-to-observed declaration patch at verification time.
pub struct DeclarationMismatch {
    pub path: String,
    pub name: String,
    pub diff: String,
    pub finding: String,
}

impl SemanticProgress {
    /// Compare every captured target against fresh implementation projections.
    pub fn scan(design: &DeclarationDesign, workspace: &Path) -> Result<Self> {
        Self::scan_sources(design, workspace, |path| {
            super::workspace_source(workspace, path)
        })
    }

    /// Compare accepted paths using a single caller-owned source snapshot.
    pub(crate) fn scan_sources(
        design: &DeclarationDesign,
        workspace: &Path,
        source_at: impl Fn(&str) -> Result<Option<String>>,
    ) -> Result<Self> {
        let parsed = design.parsed()?;
        let mut progress = Self::default();
        for path in design
            .baseline
            .keys()
            .chain(parsed.proposed.keys())
            .cloned()
            .collect::<BTreeSet<_>>()
        {
            let expected = parsed.proposed.get(&path);
            let source = match source_at(&path) {
                Ok(source) => source,
                Err(error) => {
                    progress.unverified.push(format!("{path}: {error:#}"));
                    continue;
                }
            };
            progress.source_digest.insert(
                path.clone(),
                source.as_ref().map_or_else(
                    || "absent".into(),
                    |source| super::digest(source.as_bytes()),
                ),
            );
            match (expected, source) {
                (None, None) => progress.matched.push(path),
                (None, Some(_)) => progress
                    .different
                    .push(format!("{path}: planned deletion still exists")),
                (Some(expected), None) => {
                    progress
                        .declaration_changes
                        .push(super::conformance::declaration_mismatch(
                            &path,
                            "Missing file",
                            expected,
                            "",
                            "missing planned file",
                        )?);
                    progress.missing.push(path);
                }
                (Some(expected), Some(source)) => {
                    match super::conformance::inspect_sources(
                        workspace, &path, expected, &source, &source_at,
                    ) {
                        Ok((differences, changes)) => {
                            progress.declaration_changes.extend(changes);
                            if differences.is_empty() {
                                progress.matched.push(path);
                            } else {
                                progress.different.extend(
                                    differences
                                        .into_iter()
                                        .map(|difference| format!("{path}: {difference}")),
                                );
                            }
                        }
                        Err(error) => progress.unverified.push(format!("{path}: {error:#}")),
                    }
                }
            }
        }
        Ok(progress)
    }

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

#[derive(Clone, Debug, Deserialize, Serialize)]
/// Audits revision decisions independently from phase transitions.
pub struct ExecutionRevision {
    pub revision: u32,
    pub reason: String,
    pub approval: String,
    pub recorded_at_ms: i64,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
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
    pub(crate) fn heading(&self) -> String {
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

#[derive(Clone, Debug, Deserialize, Serialize)]
/// Positions an execution event within its owning exchange.
pub struct PlanExecutionLifecycleRecord {
    pub anchor: Option<ExchangeAnchor>,
    pub sequence: u64,
    pub after_exchange_id: Option<String>,
    pub occurred_at_ms: i64,
    #[serde(flatten)]
    pub event: PlanExecutionLifecycleEvent,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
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
        json!({"status":self.state,"revision":self.revision,
            "generation":self.generation,"findings":self.findings,"instructions":self.instructions()})
    }

    /// Describe the work bound to the accepted semantic contract.
    pub fn instructions(&self) -> String {
        "Implement the accepted revision in the project workspace. Run validation only \
         through check_run using saved definitions from check_definition_list (shown in /checks). \
         The accepted revision's effective check selections, planned cases, and manual actions \
         define the required verification. Do not treat older revisions, checkpoint summaries, \
         or suggested commands as additional completion requirements. Fix required check \
         failures and report what you ran or did not run. Once the accepted work and its \
         required verification are ready, call plan_complete even if no files needed changing. \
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

/// Carries an execution control operation back to the broker that owns persistence.
pub enum ExecutionOperation {
    Complete {
        summary: String,
    },
    Submit {
        baseline: Box<PlanDocument>,
        document: Box<PlanDocument>,
        reason: String,
        resolution_remaining: std::time::Duration,
    },
}

/// Associates one broker request with the execution generation captured at turn start.
pub struct ExecutionControl {
    pub(crate) task_permit: crate::task::TaskPermit,
    /// Identify the authenticated invocation that requested the operation.
    pub(crate) scope: crate::provider::InvocationScope,
    pub execution_id: String,
    pub generation: u64,
    pub operation: ExecutionOperation,
    pub response: oneshot::Sender<Result<Value>>,
}

#[derive(Clone)]
/// Restricts provider execution controls to their admitted broker turn.
pub struct ExecutionControlSender {
    pub(crate) task_controller: std::sync::Arc<crate::task::SessionTaskController>,
    pub(crate) task_permit: crate::task::TaskPermit,
    pub execution_id: String,
    pub generation: u64,
    pub sender: mpsc::Sender<ExecutionControl>,
}

impl std::fmt::Debug for ExecutionControlSender {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("ExecutionControlSender")
            .field("execution_id", &self.execution_id)
            .field("generation", &self.generation)
            .finish_non_exhaustive()
    }
}

impl ExecutionControlSender {
    /// Await a committed broker result before acknowledging the provider's request.
    pub async fn send(
        &self,
        scope: &crate::provider::InvocationScope,
        operation: ExecutionOperation,
    ) -> Result<Value> {
        let task_permit = self
            .task_controller
            .admit_dispatched(crate::task::TaskKind::Implement, &self.task_permit)?;
        let task = self
            .task_controller
            .current()?
            .context("execution task was cleared")?;
        task_permit.validate(Some(&task))?;
        let crate::task::WorkflowSnapshot::Implement { execution } = task.workflow.clone() else {
            return Err(crate::task::StaleTask.into());
        };
        if execution.record.id != self.execution_id
            || execution.record.generation != self.generation
        {
            return Err(crate::task::StaleTask.into());
        }
        let (response, receive) = oneshot::channel();
        self.sender
            .send(ExecutionControl {
                task_permit,
                scope: scope.clone(),
                execution_id: self.execution_id.clone(),
                generation: self.generation,
                operation,
                response,
            })
            .await
            .context("execution control owner closed")?;
        receive
            .await
            .context("execution control owner dropped its response")?
    }
}

#[cfg(test)]
mod tests {

    use super::*;

    #[test]
    fn semantic_scan_detects_source_configuration_deletions_and_parse_failure() {
        let workspace = tempfile::tempdir().unwrap();
        let design = DeclarationDesign::scratch(BTreeMap::from([
            ("main.rs".into(), "fn run();\n".into()),
            ("config.json".into(), "{\"enabled\":true}\n".into()),
        ]))
        .unwrap();
        assert_eq!(
            SemanticProgress::scan(&design, workspace.path())
                .unwrap()
                .missing
                .len(),
            2
        );
        std::fs::write(workspace.path().join("main.rs"), "fn run() {}\n").unwrap();
        std::fs::write(workspace.path().join("config.json"), "{\"enabled\":true}\n").unwrap();
        assert!(
            SemanticProgress::scan(&design, workspace.path())
                .unwrap()
                .conforms()
        );
        std::fs::write(workspace.path().join("main.rs"), "fn run( broken").unwrap();
        assert_eq!(
            SemanticProgress::scan(&design, workspace.path())
                .unwrap()
                .unverified
                .len(),
            1
        );
        std::fs::write(
            workspace.path().join("config.json"),
            "{\"enabled\":false}\n",
        )
        .unwrap();
        assert_eq!(
            SemanticProgress::scan(&design, workspace.path())
                .unwrap()
                .different
                .len(),
            1
        );
    }
}
