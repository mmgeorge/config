use crate::error::{Context, Result, ensure};
use crate::exchange::command::ExchangeContinuationAuthority as _;
use rusqlite::{Connection, TransactionBehavior};
use serde::{Deserialize, Serialize};

use crate::{
    plan::{
        PlanAudit, PlanDeviation, PlanElicitation, PlanExecutionRecord, PlanFileStore,
        PlanGeneration, PlanLifecycleRecord, PlanQuestionLedger, PlanRecord, PlanResolutionRecord,
        PlanReview, PlanViolation,
    },
    storage::SqliteStore,
    task::{Task, WorkflowSnapshot},
    timeline::{SessionEventKind, SessionEventRecord},
};

use super::super::{configuration, notice};
use super::{PlanRow, frozen_version, get, list, write};

/// Retain the review and recovery facts that the indexed plan row does not own.
#[derive(Deserialize, Serialize)]
struct PlanRuntime {
    request: String,
    model_revision: u32,
    user_revision: u32,
    manual_changes: Vec<forge_provider_api::forge::PlanEdit>,
    unplaced_review_comments: Vec<String>,
    review_digest: Option<String>,
    accepted_digest: Option<String>,
    elicitation: Option<PlanElicitation>,
    review: Option<PlanReview>,
    question_ledger: PlanQuestionLedger,
    generation: PlanGeneration,
    validation_warning: Vec<PlanViolation>,
    created_at_ms: i64,
    updated_at_ms: i64,
}

use forge_harness_storage::plan::runtime::{
    self as records, AUDIT, DEVIATION, PlanEvidence, RESOLUTION, plan_runtime, write_evidence,
};
impl From<&PlanRecord> for PlanRuntime {
    fn from(record: &PlanRecord) -> Self {
        Self {
            request: record.request.clone(),
            model_revision: record.model_revision,
            user_revision: record.user_revision,
            manual_changes: record.manual_changes.clone(),
            unplaced_review_comments: record.unplaced_review_comments.clone(),
            review_digest: record.review_digest.clone(),
            accepted_digest: record.accepted_digest.clone(),
            elicitation: record.elicitation.clone(),
            review: record.review.clone(),
            question_ledger: record.question_ledger.clone(),
            generation: record.generation.clone(),
            validation_warning: record.validation_warning.clone(),
            created_at_ms: record.created_at_ms,
            updated_at_ms: record.updated_at_ms,
        }
    }
}

impl SqliteStore {
    /// Keep plan files under the same disposable directory as this history handle.
    pub(in crate::storage) fn event_plan_files(&self) -> Result<PlanFileStore> {
        PlanFileStore::with_state(
            self.data_root.clone(),
            std::path::PathBuf::new(),
            crate::storage::state::directory(&self.data_root),
            crate::storage::state::StateLease::open(&self.data_root)?,
        )
    }

    /// Read the task slot without losing the exact stored predecessor used by the task fence.
    pub(in crate::storage) fn event_task_payload(
        connection: &Connection,
        id: &str,
    ) -> Result<Option<String>> {
        records::task_payload(connection, id).map_err(crate::HarnessError::from)
    }

    /// Validate and write the task slot in the transaction holding its dependent effects.
    pub(in crate::storage) fn event_task_commit(
        connection: &Connection,
        session_id: &str,
        previous_payload: Option<&str>,
        active: Option<&Task>,
        now_ms: i64,
    ) -> Result<Option<String>> {
        if let Some(task) = active {
            let owner = match &task.workflow {
                WorkflowSnapshot::Goal { .. } => None,
                WorkflowSnapshot::Plan { plan } => Some(plan.artifact.session_id.as_str()),
                WorkflowSnapshot::Implement { execution } => {
                    Some(execution.record.session_id.as_str())
                }
            };
            ensure!(
                owner.is_none_or(|owner| owner == session_id),
                "active task has no owned plan"
            );
        }
        let payload = active.map(crate::codec::to_string).transpose()?;
        let updated = records::commit_task(
            connection,
            session_id,
            payload.as_deref(),
            previous_payload,
            now_ms,
        )?;
        if updated == 0 {
            configuration::ensure_no_pending_effect(connection, session_id)?;
            Self::event_task_payload(connection, session_id)?;
            crate::error::bail!("task changed during artifact preparation");
        }
        Ok(payload)
    }

    /// Check a captured continuation against the indexed exchange and review state.
    pub(in crate::storage) fn event_validate_task_continuation(
        connection: &Connection,
        files: &PlanFileStore,
        session_id: &str,
        request: &crate::exchange::command::WorkflowContinuationRequest,
        task: Option<&Task>,
    ) -> Result<()> {
        use crate::exchange::command::{
            QuestionWorkflow, TaskCommandFailure, WorkflowContinuationTarget,
        };

        let load_exchange = |id: &str| -> Result<crate::exchange::Exchange> {
            let latest = records::latest_exchange(connection, session_id)?;
            ensure!(
                latest.as_deref() == Some(id),
                "continuation source is no longer current"
            );
            super::super::exchange::hydrate::load(connection, id, None, false)?
                .context("continuation exchange is unavailable")
        };
        let plan = |id: &str| -> Result<PlanRecord> {
            Self::event_plan_read(connection, files, id)?
                .filter(|record| record.session_id == session_id)
                .ok_or_else(|| TaskCommandFailure::PlanMissing.into())
        };
        match &request.target {
            WorkflowContinuationTarget::Exchange(selection) => {
                selection.validate(&load_exchange(selection.id().as_str())?, task)?;
            }
            WorkflowContinuationTarget::Plan(selection) => selection.validate_target(task)?,
            WorkflowContinuationTarget::Questions(selection) => match &selection.workflow {
                QuestionWorkflow::Exchange(source) => {
                    let exchange = load_exchange(source.id().as_str())?;
                    source.validate(&exchange, task)?;
                    selection
                        .questions
                        .validate(exchange.elicitation().ok_or(TaskCommandFailure::Changed)?)?;
                }
                QuestionWorkflow::PlanReview(source) => {
                    source.validate_target(task)?;
                    let plan = plan(source.source().id().as_str())?;
                    selection
                        .questions
                        .validate(&plan.review.ok_or(TaskCommandFailure::Changed)?.elicitation)?;
                }
                QuestionWorkflow::Plan {
                    source,
                    task: selected,
                } => {
                    selected.validate(task)?;
                    let plan = plan(source.id().as_str())?;
                    source.validate(&plan)?;
                    selection.questions.validate(
                        plan.elicitation
                            .as_ref()
                            .ok_or(TaskCommandFailure::Changed)?,
                    )?;
                }
            },
        }
        Ok(())
    }

    /// Commit indexed plan metadata, review state, and typed lifecycle evidence together.
    pub(in crate::storage) fn event_plan_write(
        connection: &Connection,
        files: &PlanFileStore,
        record: &PlanRecord,
        lifecycle: &[PlanLifecycleRecord],
    ) -> Result<PlanRecord> {
        let expected = get(connection, &record.id)?;
        let prior_runtime = expected
            .as_ref()
            .map(|row| plan_runtime(connection, row))
            .transpose()?;
        Self::write_plan_from_predecessor(
            connection,
            files,
            record,
            lifecycle,
            expected,
            prior_runtime,
            None,
        )
    }

    /// Save a live plan using review facts published by its owning task.
    pub(in crate::storage) fn event_plan_write_prepared(
        connection: &Connection,
        files: &PlanFileStore,
        record: &PlanRecord,
        lifecycle: &[PlanLifecycleRecord],
        predecessor: &PlanRecord,
    ) -> Result<PlanRecord> {
        Self::write_plan_from_predecessor(
            connection,
            files,
            record,
            lifecycle,
            Some(PlanRow::from(predecessor)),
            Some(PlanRuntime::from(predecessor)),
            predecessor.submitted_version,
        )
    }

    fn write_plan_from_predecessor(
        connection: &Connection,
        files: &PlanFileStore,
        record: &PlanRecord,
        lifecycle: &[PlanLifecycleRecord],
        expected: Option<PlanRow>,
        prior_runtime: Option<PlanRuntime>,
        expected_document_version: Option<u64>,
    ) -> Result<PlanRecord> {
        let mut record = record.clone();
        if let Some(previous) = &expected {
            preserve_review_state(&mut record, previous.state, prior_runtime);
        }
        write(
            connection,
            files,
            expected.as_ref(),
            expected_document_version,
            &record,
            lifecycle,
        )?;
        records::save_runtime(
            connection,
            &record.id,
            &record.session_id,
            &PlanRuntime::from(&record),
        )?;
        Ok(record)
    }

    /// Rebuild the plan from its indexed metadata and committed review facts.
    pub(in crate::storage) fn event_plan_read(
        connection: &Connection,
        files: &PlanFileStore,
        id: &str,
    ) -> Result<Option<PlanRecord>> {
        get(connection, id)?
            .map(|row| project(connection, files, row))
            .transpose()
    }

    /// Load one indexed plan for existing review and execution APIs.
    pub(in crate::storage) fn event_plan_load(&self, id: &str) -> Result<Option<PlanRecord>> {
        let files = self.event_plan_files()?;
        self.read_snapshot(|| Self::event_plan_read(&self.connection, &files, id))
    }

    /// List plans and their retained review facts from one session snapshot.
    pub(in crate::storage) fn event_plan_list(&self, session_id: &str) -> Result<Vec<PlanRecord>> {
        let files = self.event_plan_files()?;
        self.read_snapshot(|| {
            let mut plans = list(&self.connection, session_id)?
                .into_iter()
                .map(|row| project(&self.connection, &files, row))
                .collect::<Result<Vec<_>>>()?;
            plans.sort_by_key(|plan| plan.created_at_ms);
            Ok(plans)
        })
    }

    /// Retract an unused plan while keeping active task authority intact.
    pub(in crate::storage) fn event_plan_delete(&mut self, id: &str) -> Result<()> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let Some(row) = get(&transaction, id)? else {
            return Ok(());
        };
        let task: Option<Task> = Self::event_task_payload(&transaction, &row.session_id)?
            .as_deref()
            .map(crate::codec::from_str)
            .transpose()?;
        ensure!(
            !task.as_ref().is_some_and(|task| match &task.workflow {
                WorkflowSnapshot::Goal { .. } => false,
                WorkflowSnapshot::Plan { plan } => plan.artifact.id == id,
                WorkflowSnapshot::Implement { execution } => execution.record.plan_id == id,
            }),
            "cannot retract the active task's plan"
        );
        records::delete(&transaction, id)?;
        transaction.commit()?;
        self.publish_admission(&row.session_id)
    }

    /// Save an independently updated plan through the existing artifact recovery journal.
    pub(in crate::storage) fn event_plan_save(&mut self, record: &PlanRecord) -> Result<()> {
        let files = self.event_plan_files()?;
        let claimed = files.claim_plan_artifacts(record)?;
        let saved = (|| -> Result<()> {
            let transaction = self
                .connection
                .transaction_with_behavior(TransactionBehavior::Immediate)?;
            Self::event_plan_write(&transaction, &files, record, &[])?;
            transaction.commit()?;
            Ok(())
        })();
        if claimed && let Some(committed) = self.event_plan_load(&record.id)? {
            files.reconcile_plan_artifacts(&committed)?;
        }
        saved?;
        self.publish_admission(&record.session_id)
    }

    /// Append an independently recorded plan lifecycle operation.
    pub(in crate::storage) fn event_plan_save_lifecycle(
        &mut self,
        record: &PlanLifecycleRecord,
    ) -> Result<()> {
        let files = self.event_plan_files()?;
        let admission = self.session_admission(&record.session_id)?;
        let runtime = admission.runtime()?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        Self::event_plan_append_lifecycle(
            &transaction,
            &files,
            record,
            runtime
                .active_plan
                .as_deref()
                .filter(|plan| plan.id == record.plan_id),
        )?;
        transaction.commit()?;
        admission.publish_plan_lifecycle(record)
    }

    /// Append lifecycle evidence in the caller's plan or task transaction.
    pub(in crate::storage) fn event_plan_append_lifecycle(
        connection: &Connection,
        files: &PlanFileStore,
        record: &PlanLifecycleRecord,
        resident: Option<&PlanRecord>,
    ) -> Result<()> {
        let plan = plan_effect_owner(connection, &record.plan_id, resident)?;
        forge_harness_storage::plan::append_lifecycle(
            connection,
            files.settings_root(),
            &plan,
            record,
        )
        .map_err(crate::HarnessError::from)
    }

    pub(in crate::storage) fn event_plan_append_submission(
        connection: &Connection,
        files: &PlanFileStore,
        submission: &crate::storage::PlanSubmissionHistory<'_>,
        resident: Option<&PlanRecord>,
    ) -> Result<()> {
        let plan = plan_effect_owner(connection, &submission.lifecycle.plan_id, resident)?;
        forge_harness_storage::plan::append_submission(
            connection,
            files.settings_root(),
            &plan,
            submission,
        )
        .map_err(crate::HarnessError::from)
    }

    /// Locate the exchange that submitted the exact revision selected for approval.
    pub(crate) fn plan_submission_notice_owner(
        &self,
        session_id: &str,
        selection: &crate::exchange::command::PlanSelection,
    ) -> Result<Option<crate::timeline::TimelineOwner>> {
        records::submission_owner(
            &self.connection,
            session_id,
            selection.id().as_str(),
            selection.model_revision(),
        )
        .map_err(crate::HarnessError::from)
    }

    pub(in crate::storage) fn event_plan_append_amendment(
        connection: &Connection,
        files: &PlanFileStore,
        execution: &PlanExecutionRecord,
        amendment: &crate::storage::PlanAmendmentHistory<'_>,
        resident: Option<&PlanRecord>,
    ) -> Result<()> {
        let plan = plan_effect_owner(connection, &execution.plan_id, resident)?;
        forge_harness_storage::plan::append_amendment(
            connection,
            files.settings_root(),
            &plan,
            execution,
            amendment,
        )
        .map_err(crate::HarnessError::from)
    }

    /// Read plan lifecycle operations in their committed order.
    pub(in crate::storage) fn event_plan_lifecycle(
        &self,
        session_id: &str,
    ) -> Result<Vec<PlanLifecycleRecord>> {
        records::lifecycle(&self.connection, session_id).map_err(crate::HarnessError::from)
    }

    /// Load the current planning input notices once when attaching the owner.
    pub(in crate::storage) fn event_plan_input_lifecycle(
        &self,
        plan: &PlanRecord,
    ) -> Result<crate::storage::admission::ResidentPlanLifecycle> {
        let latest = |kind, user_revision| {
            records::latest_input(
                &self.connection,
                &plan.session_id,
                &plan.id,
                plan.model_revision,
                kind,
                user_revision,
            )
        };
        Ok(crate::storage::admission::ResidentPlanLifecycle {
            revision_request: latest(
                notice::PlanNotice::RevisionRequested,
                Some(plan.user_revision),
            )?,
            question_withdrawal: latest(notice::PlanNotice::QuestionWithdrawn, None)?,
        })
    }

    /// Bind an unanchored review decision to the exchange admitted in this transaction.
    pub(in crate::storage) fn event_plan_anchor_revision(
        transaction: &rusqlite::Transaction<'_>,
        exchange: &crate::exchange::Exchange,
        decision: &str,
    ) -> Result<()> {
        let anchor = crate::plan::ExchangeAnchor::capture(exchange);
        records::anchor_revision(
            transaction,
            &exchange.session_id,
            &exchange.id,
            decision,
            &anchor,
        )
        .map_err(crate::HarnessError::from)
    }

    /// Find the current plan revision request before it receives an exchange anchor.
    pub(in crate::storage) fn event_unanchored_revision(
        &self,
        session_id: &str,
        id: &str,
    ) -> Result<Option<String>> {
        let Some(record) = self
            .event_plan_load(id)?
            .filter(|record| record.session_id == session_id)
        else {
            return Ok(None);
        };
        records::unanchored_revision(&self.connection, session_id, id, record.user_revision)
            .map_err(crate::HarnessError::from)
    }

    /// Commit task-owned timeline evidence with the task slot that produced it.
    pub(in crate::storage) fn event_task_timeline(
        connection: &Connection,
        event: &SessionEventRecord,
    ) -> Result<()> {
        notice::record_task_row(connection, None, event).map_err(crate::HarnessError::from)
    }

    /// Update the addressed notice with a terminal receipt's committed disposition.
    pub(in crate::storage) fn refresh_event_terminal_notice(
        connection: &Connection,
        session_id: &str,
        request_id: &str,
        disposition: &crate::storage::TerminalDisposition,
    ) -> Result<Option<SessionEventKind>> {
        let detail = match disposition {
            crate::storage::TerminalDisposition::Committed {
                result:
                    crate::storage::TerminalResult::ApprovedExecution {
                        execution_started: false,
                        ..
                    },
            } if request_id.starts_with("plan_acceptance:") => None,
            crate::storage::TerminalDisposition::Committed { .. } => {
                Some(SessionEventKind::TaskAdvancement {
                    message: "Approved plan entered execution".into(),
                })
            }
            crate::storage::TerminalDisposition::Rejected { reason } => {
                Some(SessionEventKind::TaskAdvancement {
                    message: format!("Execution did not start: {reason}"),
                })
            }
            crate::storage::TerminalDisposition::Pending => return Ok(None),
        };
        let item_id = format!("{session_id}:terminal:{request_id}");
        notice::apply_task_row_disposition(
            connection,
            session_id,
            &item_id,
            crate::provider::retry::now_ms(),
            detail.as_ref(),
        )?;
        Ok(detail)
    }

    /// Get the recorded owner of a terminal request's transcript notice.
    pub(crate) fn task_terminal_notice_owner(
        &self,
        session_id: &str,
        request_id: &str,
    ) -> Result<Option<crate::timeline::TimelineOwner>> {
        records::terminal_owner(&self.connection, session_id, request_id)
            .map_err(crate::HarnessError::from)
    }

    /// Read task timeline records from the session's saved notice rows.
    pub(in crate::storage) fn event_task_timeline_list(
        &self,
        session_id: &str,
    ) -> Result<Vec<SessionEventRecord>> {
        notice::task_rows(&self.connection, session_id, None).map_err(crate::HarnessError::from)
    }

    /// Read committed task notices for one addressed settled exchange.
    pub(crate) fn settled_task_notices(
        &self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<Vec<SessionEventRecord>> {
        notice::task_rows(
            &self.connection,
            session_id,
            Some(super::super::admission::row_id(exchange_id)?),
        )
        .map_err(crate::HarnessError::from)
    }

    /// Read one committed task event by its stable session-scoped identity.
    pub(in crate::storage) fn event_task_timeline_get(
        &self,
        session_id: &str,
        id: &str,
    ) -> Result<Option<SessionEventRecord>> {
        notice::task_row(&self.connection, session_id, id).map_err(crate::HarnessError::from)
    }

    /// Retire the task's unanswered questions and their queued replies.
    pub(in crate::storage) fn event_retire_owned_task_questions(
        connection: &Connection,
        session_id: &str,
        task_id: &str,
        now_ms: i64,
    ) -> Result<crate::storage::question::RetiredTaskQuestions> {
        let interactions = super::super::question::interaction::retire_task(
            connection, session_id, task_id, now_ms,
        )?;
        let mut exchanges =
            crate::question::retire_event_task(connection, session_id, task_id, now_ms)?;
        exchanges.extend(interactions.iter().cloned());
        Ok(crate::storage::question::RetiredTaskQuestions {
            exchanges,
            interactions,
        })
    }

    /// Save one accepted-plan execution after an explicit workflow operation.
    pub fn save_plan_execution(&mut self, execution: &PlanExecutionRecord) -> Result<()> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let previous = super::execution_record::get(&transaction, &execution.id)?;
        super::execution_record::commit(&transaction, execution, previous.as_ref())?;
        transaction.commit()?;
        self.publish_admission(&execution.session_id)
    }

    /// Read the execution evidence for one stable run ID.
    pub(in crate::storage) fn plan_execution_load(
        &self,
        id: &str,
    ) -> Result<Option<PlanExecutionRecord>> {
        super::execution_record::get(&self.connection, id).map_err(crate::HarnessError::from)
    }

    /// List the session's executions in creation order.
    pub(in crate::storage) fn plan_execution_list(
        &self,
        session_id: &str,
    ) -> Result<Vec<PlanExecutionRecord>> {
        super::execution_record::list(&self.connection, session_id)
            .map_err(crate::HarnessError::from)
    }

    /// Retain the deviation and its latest disposition under its original plan.
    pub(in crate::storage) fn event_plan_deviation_save(
        &mut self,
        session: &str,
        record: &PlanDeviation,
    ) -> Result<()> {
        self.event_plan_evidence_save(session, PlanEvidence::from(record))
    }

    /// Commit an approved deviation with the execution revision it permits.
    pub(in crate::storage) fn event_plan_transition_save(
        &mut self,
        deviation: &PlanDeviation,
        execution: &PlanExecutionRecord,
    ) -> Result<()> {
        ensure!(
            deviation.plan_id == execution.plan_id && deviation.execution_id == execution.id,
            "plan deviation does not own the selected execution"
        );
        let evidence = PlanEvidence::from(deviation);
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let previous = super::execution_record::get(&transaction, &execution.id)?
            .filter(|record| record.session_id == execution.session_id)
            .context("plan evidence has no owned execution")?;
        super::execution_record::commit(&transaction, execution, Some(&previous))?;
        write_evidence(&transaction, evidence)?;
        transaction.commit()?;
        self.publish_admission(&execution.session_id)
    }

    /// List the latest deviation records in their original admission order.
    pub(in crate::storage) fn event_plan_deviation_list(
        &self,
        session: &str,
    ) -> Result<Vec<PlanDeviation>> {
        records::evidence_list(&self.connection, session, DEVIATION)
            .map_err(crate::HarnessError::from)
    }

    /// Retain the final audit under the owning plan and execution.
    pub(in crate::storage) fn event_plan_audit_save(
        &mut self,
        session: &str,
        record: &PlanAudit,
    ) -> Result<()> {
        self.event_plan_evidence_save(
            session,
            PlanEvidence {
                kind: AUDIT,
                id: &record.id,
                plan_id: &record.plan_id,
                execution_id: &record.execution_id,
                record,
            },
        )
    }

    /// List the latest audit records in their original admission order.
    pub(in crate::storage) fn event_plan_audit_list(
        &self,
        session: &str,
    ) -> Result<Vec<PlanAudit>> {
        records::evidence_list(&self.connection, session, AUDIT).map_err(crate::HarnessError::from)
    }

    /// Retain terminal resolution evidence under the owning plan and execution.
    pub(in crate::storage) fn event_plan_resolution_save(
        &mut self,
        record: &PlanResolutionRecord,
    ) -> Result<()> {
        self.event_plan_evidence_save(
            &record.session_id,
            PlanEvidence {
                kind: RESOLUTION,
                id: &record.id,
                plan_id: &record.plan_id,
                execution_id: &record.execution_id,
                record,
            },
        )
    }

    /// List the latest resolution records in their original admission order.
    pub(in crate::storage) fn event_plan_resolution_list(
        &self,
        session: &str,
    ) -> Result<Vec<PlanResolutionRecord>> {
        records::evidence_list(&self.connection, session, RESOLUTION)
            .map_err(crate::HarnessError::from)
    }

    fn event_plan_evidence_save(
        &mut self,
        session: &str,
        evidence: PlanEvidence<'_, impl Serialize>,
    ) -> Result<()> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        ensure!(
            get(&transaction, evidence.plan_id)?.is_some_and(|plan| plan.session_id == session),
            "plan evidence has no owned plan"
        );
        write_evidence(&transaction, evidence)?;
        Ok(transaction.commit()?)
    }

    /// Retain a task's captured checkpoint in its domain transaction.
    pub(in crate::storage) fn event_task_checkpoint(
        connection: &Connection,
        objects: &crate::storage::objects::ObjectStore,
        checkpoint: &crate::checkpoint::CheckpointRecord,
        _now_ms: i64,
    ) -> Result<()> {
        super::super::artifact::checkpoint_put(connection, objects, checkpoint)?;
        Ok(())
    }
}

fn preserve_review_state(
    record: &mut PlanRecord,
    previous_state: crate::plan::PlanState,
    previous: Option<PlanRuntime>,
) {
    let Some(previous) = previous else { return };
    let withdrawals: Vec<_> = previous
        .question_ledger
        .resolution
        .into_iter()
        .filter(|resolution| resolution.kind == crate::plan::PlanQuestionResolutionKind::Withdrawn)
        .collect();
    let retired = |elicitation: &PlanElicitation| {
        elicitation.question_set.questions.iter().any(|question| {
            withdrawals
                .iter()
                .any(|resolution| resolution.question_id == question.id)
        })
    };
    if record.elicitation.as_ref().is_some_and(retired) {
        record.elicitation = None;
        if record.state == crate::plan::PlanState::AwaitingInput {
            record.state = previous_state;
        }
    } else {
        preserve_answers(record.elicitation.as_mut(), previous.elicitation);
    }
    if record
        .review
        .as_ref()
        .is_some_and(|review| retired(&review.elicitation))
    {
        record.review = None;
    } else {
        preserve_answers(
            record.review.as_mut().map(|review| &mut review.elicitation),
            previous.review.map(|review| review.elicitation),
        );
    }
    for resolution in withdrawals {
        if let Some(incoming) = record
            .question_ledger
            .resolution
            .iter_mut()
            .find(|incoming| incoming.question_id == resolution.question_id)
        {
            *incoming = resolution;
        } else {
            record.question_ledger.resolution.push(resolution);
        }
    }
}

fn preserve_answers(current: Option<&mut PlanElicitation>, previous: Option<PlanElicitation>) {
    if let (Some(current), Some(previous)) = (current, previous)
        && current.question_set.id == previous.question_set.id
        && current.revision == previous.revision
        && current.answer_revision < previous.answer_revision
    {
        *current = previous;
    }
}

fn project(connection: &Connection, files: &PlanFileStore, row: PlanRow) -> Result<PlanRecord> {
    let runtime: PlanRuntime = plan_runtime(connection, &row)?;
    let submitted_version = row
        .submitted_revision
        .map(|revision| {
            frozen_version(connection, &row, revision)?
                .context("submitted plan has no frozen revision")
        })
        .transpose()?;
    Ok(PlanRecord {
        working_path: files
            .working_path(&row.session_id, &row.id)
            .to_string_lossy()
            .into_owned(),
        id: row.id,
        session_id: row.session_id,
        title: row.title,
        state: row.state,
        document_version: row.draft_revision,
        accepted_revision: row.accepted_revision,
        submitted_version,
        request: runtime.request,
        model_revision: runtime.model_revision,
        user_revision: runtime.user_revision,
        manual_changes: runtime.manual_changes,
        unplaced_review_comments: runtime.unplaced_review_comments,
        review_digest: runtime.review_digest,
        accepted_digest: runtime.accepted_digest,
        elicitation: runtime.elicitation,
        review: runtime.review,
        question_ledger: runtime.question_ledger,
        generation: runtime.generation,
        validation_warning: runtime.validation_warning,
        created_at_ms: runtime.created_at_ms,
        updated_at_ms: runtime.updated_at_ms,
    })
}

fn plan_effect_owner(
    connection: &Connection,
    id: &str,
    resident: Option<&PlanRecord>,
) -> Result<PlanRow> {
    if let Some(plan) = resident {
        ensure!(plan.id == id, "plan effect uses the wrong resident owner");
        return Ok(PlanRow::from(plan));
    }
    get(connection, id)?.context("plan effect has no retained plan")
}
