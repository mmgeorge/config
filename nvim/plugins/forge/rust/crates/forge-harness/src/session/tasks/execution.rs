use crate::error::{Context, Result, ensure};

use crate::history::SqliteStore;
use crate::session::Exchange;
use crate::session::planning::{
    ExchangeAnchor, PlanExecutionLifecycleEvent, PlanExecutionRecord, PlanExecutionState,
    PlanPrompt, PlanRecord, PlanState, execution::ExecutionRevision,
};

use super::{
    SessionTaskController, SubmittedApproval, TaskPermit, TaskRevision, TaskSnapshot,
    WorkflowSnapshot,
};

/// Distinguish phase evidence from a contract revision requiring acceptance.
pub(crate) enum ExecutionSettlementKind<'exchange> {
    PhaseFinished {
        turn_id: &'exchange str,
        report: Option<&'exchange crate::session::ExchangeNode>,
    },
    RevisionSubmitted {
        scope: &'exchange crate::session::provider::InvocationScope,
        artifact: &'exchange crate::session::ArtifactChange,
    },
}

/// Carry prepared artifacts into one controller-owned acceptance decision.
pub(crate) struct ExecutionSettlement<'exchange> {
    pub record: PlanExecutionRecord,
    pub plan: PlanRecord,
    pub exchange: &'exchange Exchange,
    pub kind: ExecutionSettlementKind<'exchange>,
    pub title: String,
    pub terminal_request: Option<String>,
}

/// Identify who approved a submitted execution amendment.
pub(crate) enum ExecutionRevisionApproval {
    Automatic,
    Manual { comment: Option<String> },
}

impl SessionTaskController {
    /// Settle provider work under the same transaction as current acceptance policy.
    pub(crate) fn settle_execution(
        &self,
        store: &mut SqliteStore,
        permit: &TaskPermit,
        settlement: ExecutionSettlement<'_>,
        now_ms: i64,
    ) -> Result<PlanExecutionRecord> {
        let ExecutionSettlement {
            mut record,
            plan,
            exchange,
            kind,
            title,
            terminal_request,
        } = settlement;

        self.settle_with_effects(store, permit, now_ms, true, |task| {
            let (phase_completion, amendment_source, implementation_report) = match kind {
                ExecutionSettlementKind::PhaseFinished { turn_id, report } => (
                    true,
                    None,
                    report.map(|node| crate::history::ImplementationReportHistory {
                        exchange,
                        turn_id,
                        node,
                    }),
                ),
                ExecutionSettlementKind::RevisionSubmitted { scope, artifact } => {
                    (false, Some((scope, artifact)), None)
                }
            };
            let WorkflowSnapshot::Implement {
                execution: previous,
            } = &task.workflow
            else {
                crate::error::bail!("execution settlement requires the current execution task");
            };
            // Acceptance policy and its artifact decision must share the revision-fenced commit.
            super::controller::validate_execution_update(&previous.record, &record)?;
            let WorkflowSnapshot::Implement { execution } = &mut task.workflow else {
                unreachable!()
            };
            let anchor = ExchangeAnchor::capture(exchange);
            if let Some((scope, _)) = amendment_source {
                task.submitted_approval = if task.auto_accept_plan
                    && plan.manual_changes.is_empty()
                    && plan.unplaced_review_comments.is_empty()
                {
                    Some(SubmittedApproval {
                        scope: scope.clone(),
                        digest: plan
                            .review_digest
                            .clone()
                            .context("review digest is missing")?,
                    })
                } else {
                    None
                };
            }
            if !phase_completion || record.state == PlanExecutionState::Complete {
                let event = if phase_completion {
                    PlanExecutionLifecycleEvent::Completed {
                        title: plan.title.clone(),
                    }
                } else {
                    PlanExecutionLifecycleEvent::Review {
                        title,
                        revision: plan.model_revision,
                        state: record.state,
                    }
                };
                record.append_lifecycle(anchor, now_ms, event);
            }
            execution.record = record.clone();
            if phase_completion && record.state == PlanExecutionState::Active {
                // A successful phase can leave model work pending. Let exchange close choose
                // its successor using workspace evidence from every turn in the exchange.
                super::close::exchange_progress_record(task, &exchange.id, false, None);
            }
            let plan_amendment = if let Some((scope, artifact)) = amendment_source {
                Some(crate::history::PlanAmendmentHistory {
                    turn_id: scope.turn_id.as_str(),
                    artifact,
                    execution_id: record.id.clone(),
                    lifecycle: record
                        .lifecycle
                        .last()
                        .cloned()
                        .context("amendment has no review lifecycle")?,
                })
            } else {
                None
            };
            let effects = crate::history::TaskEffects {
                terminal_commit: terminal_request.map(|id| crate::history::TerminalCommit {
                    id,
                    result: crate::history::TerminalResult::Execution(record.status_response()),
                }),
                plan: vec![plan],
                plan_amendment,
                implementation_report,
                borrowed_exchange: Some(exchange),
                ..Default::default()
            };
            Ok((record, effects))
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
                    execution.continuation.reset();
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
        self.observation_revision = TaskRevision::fresh();
        if resume {
            self.request_resume_entry(PlanPrompt::accepted(plan.model_revision, edits), now_ms)?;
        }
        Ok(())
    }
}
