use crate::error::{Context, Result, ensure};

use crate::history::HistoryStore;
use crate::task::validate_execution_update;
use crate::session::Exchange;
use crate::plan::{
    ExchangeAnchor, PlanExecutionLifecycleEvent, PlanExecutionRecord, PlanExecutionState,
    ExecutionRevision, PlanPrompt, PlanRecord, PlanState,
};

use super::SessionTasks;
use crate::task::{SubmittedApproval, TaskPermit, TaskRevision, TaskSnapshot, WorkflowSnapshot};

/// Commit a proposed execution revision and its artifact under one task revision.
pub(crate) struct ExecutionAmendment<'exchange> {
    pub record: PlanExecutionRecord,
    pub plan: PlanRecord,
    pub exchange: &'exchange Exchange,
    pub scope: &'exchange crate::session::provider::InvocationScope,
    pub artifact: &'exchange crate::session::ArtifactChange,
}

/// Identify who approved a submitted execution amendment.
pub(crate) enum ExecutionRevisionApproval {
    Automatic,
    Manual { comment: Option<String> },
}

impl SessionTasks {
    /// Submit a revision under the current task's acceptance policy.
    pub(crate) fn submit_execution_amendment(
        &self,
        store: &mut HistoryStore,
        permit: &TaskPermit,
        amendment: ExecutionAmendment<'_>,
        now_ms: i64,
    ) -> Result<(PlanExecutionRecord, bool)> {
        let ExecutionAmendment {
            mut record,
            plan,
            exchange,
            scope,
            artifact,
        } = amendment;
        self.update_with_records(store, permit, now_ms, |task| {
            let WorkflowSnapshot::Implement { execution } = &mut task.workflow else {
                crate::error::bail!("execution amendment requires the current execution task");
            };
            validate_execution_update(&execution.record, &record)?;
            task.submitted_approval = if task.auto_accept_plan
                && plan.manual_changes.is_empty()
                && plan.unplaced_review_comments.is_empty()
            {
                Some(SubmittedApproval {
                    scope: scope.clone(),
                    digest: plan.review_digest.clone().context("review digest is missing")?,
                })
            } else {
                None
            };
            record.append_lifecycle(
                ExchangeAnchor::capture(exchange),
                now_ms,
                PlanExecutionLifecycleEvent::Review {
                    title: "Plan revision awaiting review".into(),
                    revision: plan.model_revision,
                    state: record.state,
                },
            );
            execution.record = record.clone();
            let records = crate::history::TaskRecords {
                plan: vec![plan],
                plan_amendment: Some(crate::history::PlanAmendmentHistory {
                    turn_id: scope.turn_id.as_str(),
                    artifact,
                    execution_id: record.id.clone(),
                    lifecycle: record
                        .lifecycle
                        .last()
                        .cloned()
                        .expect("appended review lifecycle"),
                }),
                borrowed_exchange: Some(exchange),
                ..Default::default()
            };
            Ok(((record, task.submitted_approval.is_some()), records))
        })
    }
}

impl TaskSnapshot {
    /// Adopt a submitted amendment and record its handoff in the same task update.
    pub(crate) fn accept_execution_revision(
        &mut self,
        plan: &mut PlanRecord,
        digest: String,
        manual_verification: Vec<String>,
        approval: ExecutionRevisionApproval,
        anchor: Option<ExchangeAnchor>,
        now_ms: i64,
    ) -> Result<()> {
        let WorkflowSnapshot::Implement { execution } = &mut self.workflow else {
            crate::error::bail!("revision acceptance requires the current execution task");
        };
        let record = &mut execution.record;
        ensure!(
            record.plan_id == plan.id
                && plan.state == PlanState::AwaitingReview
                && plan.model_revision > record.revision,
            "execution revision is no longer awaiting acceptance"
        );
        let reason = record
            .pending_revision_reason
            .take()
            .context("submitted revision reason is missing")?;
        let resume_after_review = std::mem::take(&mut record.resume_after_review);
        let (approval, title, edits, resume) = match approval {
            ExecutionRevisionApproval::Automatic => (
                "automatic",
                "Plan revision accepted (auto)",
                Vec::new(),
                resume_after_review,
            ),
            ExecutionRevisionApproval::Manual { comment } => {
                // Manual review settles a separately committed submission.
                if record.state == PlanExecutionState::Paused {
                    execution.budget.reset();
                }
                record.generation += 1;
                plan.user_revision += 1;
                if let Some(comment) = comment {
                    record.approval_comments.push(comment);
                }
                (
                    "user",
                    "Plan revision accepted",
                    plan.manual_changes.clone(),
                    true,
                )
            }
        };
        // Bind implementation work to the accepted artifact and retire prior evidence.
        plan.accepted_digest = Some(digest);
        plan.accepted_revision = Some(plan.model_revision);
        plan.state = PlanState::Accepted;
        plan.review = None;
        record.revision = plan.model_revision;
        record.manual_verification = manual_verification;
        record.revision_history.push(ExecutionRevision {
            revision: record.revision,
            reason,
            approval: approval.into(),
            recorded_at_ms: now_ms,
        });
        record.progress = Default::default();
        record.findings.clear();
        if resume {
            record.state = PlanExecutionState::Active;
        }
        if let Some(anchor) = anchor {
            record.append_lifecycle(
                anchor,
                now_ms,
                PlanExecutionLifecycleEvent::Review {
                    title: title.into(),
                    revision: record.revision,
                    state: record.state,
                },
            );
        }

        // Adoption consumes the approval, including when a reviewer accepts a failed submission.
        self.submitted_approval = None;
        self.turn_revision = TaskRevision::fresh();
        if resume {
            self.request_resume_entry(PlanPrompt::accepted(plan.model_revision, edits), now_ms)?;
        }
        Ok(())
    }
}
