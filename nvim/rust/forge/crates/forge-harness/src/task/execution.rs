use anyhow::{Context, Result, ensure};

use crate::exchange::Exchange;
use crate::plan::{
    ExchangeAnchor, PlanExecutionLifecycleEvent, PlanExecutionRecord, PlanExecutionState,
    PlanLifecycleKind, PlanLifecycleRecord, PlanPrompt, PlanRecord, PlanState,
    execution::ExecutionRevision,
};
use crate::storage::SqliteStore;

use super::{SessionTaskController, TaskPermit, TaskRevision, TaskSnapshot, WorkflowSnapshot};

/// Distinguish phase evidence from a contract revision requiring acceptance.
pub(crate) enum ExecutionSettlementKind<'exchange> {
    PhaseFinished {
        turn_id: &'exchange str,
        report: Option<&'exchange crate::exchange::ExchangeNode>,
    },
    RevisionSubmitted {
        manual_verification: Vec<String>,
        turn_id: &'exchange str,
        artifact: &'exchange crate::exchange::ArtifactChange,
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
            mut plan,
            exchange,
            kind,
            title,
            terminal_request,
        } = settlement;
        let indexed = store.uses_event_history();
        self.settle_with_effects(store, permit, now_ms, true, |task| {
            let (phase_completion, revised_manual, amendment_source, implementation_report) =
                match kind {
                    ExecutionSettlementKind::PhaseFinished { turn_id, report } => (
                        true,
                        None,
                        None,
                        report.filter(|_| indexed).map(|node| {
                            crate::storage::ImplementationReportHistory {
                                exchange_id: &exchange.id,
                                turn_id,
                                node,
                            }
                        }),
                    ),
                    ExecutionSettlementKind::RevisionSubmitted {
                        manual_verification,
                        turn_id,
                        artifact,
                    } => (
                        false,
                        Some(manual_verification),
                        Some((turn_id, artifact)),
                        None,
                    ),
                };
            let WorkflowSnapshot::Implement {
                execution: previous,
            } = &task.workflow
            else {
                anyhow::bail!("execution settlement requires the current execution task");
            };
            // Acceptance policy and its artifact decision must share the revision-fenced commit.
            super::controller::validate_execution_update(&previous.record, &record)?;
            let WorkflowSnapshot::Implement { execution } = &mut task.workflow else {
                unreachable!()
            };
            let anchor = ExchangeAnchor::capture(exchange);
            let mut lifecycle = Vec::new();
            if let Some(manual_verification) = revised_manual.filter(|_| task.auto_accept_plan) {
                let digest = plan
                    .review_digest
                    .clone()
                    .context("review digest is missing")?;
                execution.record = record;
                task.accept_execution_revision(
                    &mut plan,
                    digest,
                    manual_verification,
                    ExecutionRevisionApproval::Automatic,
                    Some(anchor.clone()),
                    now_ms,
                )?;
                if indexed {
                    lifecycle.push(PlanLifecycleRecord {
                        title: plan.title.clone(),
                        anchor: Some(anchor),
                        id: uuid::Uuid::new_v4().to_string(),
                        session_id: plan.session_id.clone(),
                        plan_id: plan.id.clone(),
                        kind: PlanLifecycleKind::Accepted,
                        model_revision: plan.model_revision,
                        user_revision: plan.user_revision,
                        overall_comment: None,
                        annotation: Vec::new(),
                        question: None,
                        answer: None,
                        created_at_ms: now_ms,
                    });
                }
            } else {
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
                execution.record = record;
            }
            let WorkflowSnapshot::Implement { execution } = &task.workflow else {
                unreachable!()
            };
            let record = execution.record.clone();
            if phase_completion && record.state == PlanExecutionState::Active {
                // A successful phase can leave model work pending. Let exchange close choose
                // its successor using workspace evidence from every turn in the exchange.
                super::close::retain_progress(task, &exchange.id, false, None);
            }
            let plan_amendment = if indexed && let Some((turn_id, artifact)) = amendment_source {
                Some(crate::storage::PlanAmendmentHistory {
                    turn_id,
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
            let effects = crate::storage::TaskEffects {
                terminal_commit: terminal_request.map(|id| crate::storage::TerminalCommit {
                    id,
                    result: record.response(),
                }),
                plan: vec![plan],
                lifecycle,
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
            anyhow::bail!("revision acceptance requires the current execution task");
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
        let (approval, title, edits, review_exchange) = match approval {
            ExecutionRevisionApproval::Automatic => (
                "automatic",
                "Plan revision accepted (auto)",
                Vec::new(),
                None,
            ),
            ExecutionRevisionApproval::Manual { comment } => {
                // Manual review settles a separately committed submission.
                record.generation += 1;
                plan.user_revision += 1;
                if let Some(comment) = comment {
                    record.approval_comments.push(comment);
                }
                (
                    "user",
                    "Plan revision accepted",
                    plan.manual_changes.clone(),
                    anchor.as_ref().map(|anchor| anchor.exchange_id.clone()),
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
        let resume = std::mem::take(&mut record.resume_after_review);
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

        // The submitting turn may settle its exchange after the amendment becomes current.
        self.observation_revision = TaskRevision::fresh();
        if resume {
            self.request_resume_entry(PlanPrompt::accepted(plan.model_revision, edits), now_ms)?;
            if let Some(entry) = self.entry.as_mut() {
                entry.review_exchange = review_exchange;
            }
        }
        Ok(())
    }
}
