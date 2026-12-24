use crate::clock::{Clock as _, SystemClock};
use crate::error::{Context, Result, ensure};
use rusqlite::{Connection, TransactionBehavior};
use serde::{Deserialize, Serialize};

use crate::{
    history::HistoryStore,
    session::planning::{
        PlanAudit, PlanDeviation, PlanElicitation, PlanExecutionRecord, PlanFileStore,
        PlanGeneration, PlanLifecycleRecord, PlanQuestionLedger, PlanRecord, PlanResolutionRecord,
        PlanReview, PlanViolation,
    },
    session::tasks::{Task, WorkflowSnapshot},
    session::timeline::{SessionEventKind, SessionEventRecord},
};

use super::super::{configuration, notice};
use super::write;
use forge_history::plan::{
    PlanRow, execution_record,
    record::{SavedPlan, metadata},
};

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

use forge_history::plan::runtime::{
    self as records, AUDIT, DEVIATION, PlanEvidence, RESOLUTION, write_evidence,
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

impl HistoryStore {
    /// Keep plan files under the same disposable directory as this history handle.
    pub(in crate::history) fn plan_files(&self) -> Result<PlanFileStore> {
        PlanFileStore::with_state(
            self.data_root.clone(),
            std::path::PathBuf::new(),
            crate::history::state::directory(&self.data_root),
            crate::history::state::StateLease::open(&self.data_root)?,
        )
    }

    /// Read the task slot without losing the exact stored predecessor used by the task fence.
    pub(in crate::history) fn read_task_payload(
        connection: &Connection,
        id: &str,
    ) -> Result<Option<String>> {
        records::task_payload(connection, id).map_err(crate::HarnessError::from)
    }

    /// Validate and write the task slot in the transaction holding its dependent effects.
    pub(in crate::history) fn write_task_row(
        connection: &Connection,
        session_id: &str,
        previous_payload: Option<&str>,
        active: Option<&Task>,
        now_ms: i64,
    ) -> Result<Option<String>> {
        if let Some(task) = active {
            let task_session = match &task.workflow {
                WorkflowSnapshot::Goal { .. } => None,
                WorkflowSnapshot::Plan { plan } => Some(plan.artifact.session_id.as_str()),
                WorkflowSnapshot::Implement { execution } => {
                    Some(execution.record.session_id.as_str())
                }
            };
            ensure!(
                task_session.is_none_or(|task_session| task_session == session_id),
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
            configuration::ensure_no_pending_settings(connection, session_id)?;
            Self::read_task_payload(connection, session_id)?;
            crate::error::bail!("task changed during artifact preparation");
        }
        Ok(payload)
    }

    /// Check a captured continuation against the indexed exchange and review state.
    pub(in crate::history) fn validate_task_continuation(
        connection: &Connection,
        files: &PlanFileStore,
        session_id: &str,
        request: &crate::session::command::WorkflowContinuationRequest,
        task: Option<&Task>,
    ) -> Result<()> {
        use crate::session::command::{
            QuestionWorkflow, TaskCommandError, WorkflowContinuationTarget,
        };

        let load_exchange = |id: &str| -> Result<crate::session::Exchange> {
            let latest = records::latest_exchange(connection, session_id)?;
            ensure!(
                latest.as_deref() == Some(id),
                "continuation source is no longer current"
            );
            forge_history::exchange::load(connection, id, None, false)?
                .context("continuation exchange is unavailable")
        };
        let plan = |id: &str| -> Result<PlanRecord> {
            Self::read_plan(connection, files, id)?
                .filter(|record| record.session_id == session_id)
                .ok_or_else(|| TaskCommandError::PlanMissing.into())
        };
        match &request.target {
            WorkflowContinuationTarget::Plan(selection) => selection.validate_target(task)?,
            WorkflowContinuationTarget::Questions(selection) => match &selection.workflow {
                QuestionWorkflow::Exchange(source) => {
                    let exchange = load_exchange(source.id.as_str())?;
                    crate::session::command::validate_question_exchange(source, &exchange, task)?;
                    selection
                        .questions
                        .validate(exchange.elicitation().ok_or(TaskCommandError::Changed)?)?;
                }
                QuestionWorkflow::PlanReview(source) => {
                    source.validate_target(task)?;
                    let plan = plan(source.source().id().as_str())?;
                    selection
                        .questions
                        .validate(&plan.review.ok_or(TaskCommandError::Changed)?.elicitation)?;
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
                            .ok_or(TaskCommandError::Changed)?,
                    )?;
                }
            },
        }
        Ok(())
    }

    /// Commit indexed plan metadata, review state, and typed lifecycle evidence together.
    pub(in crate::history) fn write_plan(
        connection: &Connection,
        files: &PlanFileStore,
        record: &PlanRecord,
        lifecycle: &[PlanLifecycleRecord],
    ) -> Result<PlanRecord> {
        let previous = SavedPlan::load(connection, &record.id)?;
        Self::write_plan_from_predecessor(connection, files, record, lifecycle, previous)
    }

    /// Save a live plan using review facts published by its owning task.
    pub(in crate::history) fn write_prepared_plan(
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
            Some(SavedPlan {
                metadata: PlanRow::from(predecessor),
                runtime: PlanRuntime::from(predecessor),
                submitted_version: predecessor.submitted_version,
            }),
        )
    }

    fn write_plan_from_predecessor(
        connection: &Connection,
        files: &PlanFileStore,
        record: &PlanRecord,
        lifecycle: &[PlanLifecycleRecord],
        previous: Option<SavedPlan<PlanRuntime>>,
    ) -> Result<PlanRecord> {
        let mut record = record.clone();
        let submitted_version = previous.as_ref().and_then(|plan| plan.submitted_version);
        let expected = previous.map(|plan| {
            preserve_review_state(&mut record, plan.metadata.state, plan.runtime);
            plan.metadata
        });
        write(
            connection,
            files,
            expected.as_ref(),
            submitted_version,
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
    pub(in crate::history) fn read_plan(
        connection: &Connection,
        files: &PlanFileStore,
        id: &str,
    ) -> Result<Option<PlanRecord>> {
        Ok(SavedPlan::load(connection, id)?.map(|plan| plan_record(files, plan)))
    }

    /// Load a plan by stable Harness identifier.
    pub fn load_plan(&self, id: &str) -> Result<Option<PlanRecord>> {
        let files = self.plan_files()?;
        self.read_snapshot(|| Self::read_plan(&self.connection, &files, id))
    }

    /// Load every plan artifact for one session in creation order.
    pub fn list_plan(&self, session_id: &str) -> Result<Vec<PlanRecord>> {
        let files = self.plan_files()?;
        self.read_snapshot(|| {
            let mut plans: Vec<_> = SavedPlan::list(&self.connection, session_id)?
                .into_iter()
                .map(|plan| plan_record(&files, plan))
                .collect();
            plans.sort_by_key(|plan| plan.created_at_ms);
            Ok(plans)
        })
    }

    /// Remove one retracted canonical plan record.
    pub fn delete_plan(&mut self, id: &str) -> Result<()> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let Some(row) = metadata(&transaction, id)? else {
            return Ok(());
        };
        let task: Option<Task> = Self::read_task_payload(&transaction, &row.session_id)?
            .as_deref()
            .map(crate::codec::from_str)
            .transpose()?;
        ensure!(
            task.as_ref().and_then(Task::plan_id) != Some(id),
            "cannot remove the active task's plan"
        );
        records::delete(&transaction, id)?;
        transaction.commit()?;
        self.refresh_session_cache(&row.session_id)
    }

    /// Write a plan lifecycle record.
    pub fn save_plan(&mut self, record: &PlanRecord) -> Result<()> {
        let files = self.plan_files()?;
        let claimed = files.claim_plan_artifacts(record)?;
        let saved = (|| -> Result<()> {
            let transaction = self
                .connection
                .transaction_with_behavior(TransactionBehavior::Immediate)?;
            Self::write_plan(&transaction, &files, record, &[])?;
            transaction.commit()?;
            Ok(())
        })();
        if claimed && let Some(committed) = self.load_plan(&record.id)? {
            files.reconcile_plan_artifacts(&committed)?;
        }
        saved?;
        self.refresh_session_cache(&record.session_id)
    }

    /// Write one immutable plan lifecycle event.
    pub fn save_plan_lifecycle(&mut self, record: &PlanLifecycleRecord) -> Result<()> {
        let files = self.plan_files()?;
        let cache = self.session_cache(&record.session_id)?;
        let runtime = cache.runtime()?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        Self::append_plan_lifecycle(
            &transaction,
            &files,
            record,
            runtime
                .active_plan()
                .filter(|plan| plan.id == record.plan_id),
        )?;
        transaction.commit()?;
        cache.publish_plan_lifecycle(record)
    }

    /// Append lifecycle evidence in the caller's plan or task transaction.
    pub(in crate::history) fn append_plan_lifecycle(
        connection: &Connection,
        files: &PlanFileStore,
        record: &PlanLifecycleRecord,
        cached_plan: Option<&PlanRecord>,
    ) -> Result<()> {
        let plan = plan_row_for_write(connection, &record.plan_id, cached_plan)?;
        forge_history::plan::append_lifecycle(connection, files.settings_root(), &plan, record)
            .map_err(crate::HarnessError::from)
    }

    pub(in crate::history) fn append_plan_submission(
        connection: &Connection,
        files: &PlanFileStore,
        submission: &crate::history::PlanSubmissionHistory<'_>,
        cached_plan: Option<&PlanRecord>,
    ) -> Result<()> {
        let plan = plan_row_for_write(connection, &submission.lifecycle.plan_id, cached_plan)?;
        forge_history::plan::append_submission(connection, files.settings_root(), &plan, submission)
            .map_err(crate::HarnessError::from)
    }

    /// Locate the exchange that submitted the exact revision selected for approval.
    pub(crate) fn plan_submission_placement(
        &self,
        session_id: &str,
        selection: &crate::session::command::PlanSelection,
    ) -> Result<Option<forge_exchange::timeline::TimelinePlacement>> {
        records::submission_placement(
            &self.connection,
            session_id,
            selection.id().as_str(),
            selection.model_revision(),
        )
        .map_err(crate::HarnessError::from)
    }

    pub(in crate::history) fn append_plan_amendment(
        connection: &Connection,
        files: &PlanFileStore,
        execution: &PlanExecutionRecord,
        amendment: &crate::history::PlanAmendmentHistory<'_>,
        cached_plan: Option<&PlanRecord>,
    ) -> Result<()> {
        let plan = plan_row_for_write(connection, &execution.plan_id, cached_plan)?;
        forge_history::plan::append_amendment(
            connection,
            files.settings_root(),
            &plan,
            execution,
            amendment,
        )
        .map_err(crate::HarnessError::from)
    }

    /// Load plan lifecycle events in their insertion order.
    pub fn list_plan_lifecycle(&self, session_id: &str) -> Result<Vec<PlanLifecycleRecord>> {
        records::lifecycle(&self.connection, session_id).map_err(crate::HarnessError::from)
    }

    /// Load the current planning input notices once when attaching the owner.
    pub(in crate::history) fn load_plan_input_notices(
        &self,
        plan: &PlanRecord,
    ) -> Result<crate::history::session_cache::PlanNotices> {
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
        Ok(crate::history::session_cache::PlanNotices {
            revision_request: latest(
                notice::PlanNotice::RevisionRequested,
                Some(plan.user_revision),
            )?,
            question_withdrawal: latest(notice::PlanNotice::QuestionWithdrawn, None)?,
        })
    }

    /// Bind an unanchored review decision to the exchange admitted in this transaction.
    pub(in crate::history) fn anchor_plan_revision(
        transaction: &rusqlite::Transaction<'_>,
        exchange: &crate::session::Exchange,
        decision: &str,
    ) -> Result<()> {
        let anchor = crate::session::planning::ExchangeAnchor::capture(exchange);
        records::anchor_revision(
            transaction,
            &exchange.session_id,
            &exchange.id,
            decision,
            &anchor,
        )
        .map_err(crate::HarnessError::from)
    }

    /// Find the current change request if admission has not yet assigned it an exchange.
    pub(crate) fn unanchored_revision_request(
        &self,
        session_id: &str,
        id: &str,
    ) -> Result<Option<String>> {
        let Some(record) = self
            .load_plan(id)?
            .filter(|record| record.session_id == session_id)
        else {
            return Ok(None);
        };
        records::unanchored_revision(&self.connection, session_id, id, record.user_revision)
            .map_err(crate::HarnessError::from)
    }

    /// Commit task-owned timeline evidence with the task slot that produced it.
    pub(in crate::history) fn write_task_notice(
        connection: &Connection,
        event: &SessionEventRecord,
    ) -> Result<()> {
        notice::record_task_row(connection, event).map_err(crate::HarnessError::from)
    }

    /// Update the addressed notice with a terminal receipt's committed disposition.
    pub(in crate::history) fn refresh_terminal_notice(
        connection: &Connection,
        session_id: &str,
        request_id: &str,
        disposition: &crate::history::TerminalDisposition,
    ) -> Result<Option<SessionEventKind>> {
        let detail = match disposition {
            crate::history::TerminalDisposition::Committed {
                result:
                    crate::history::TerminalResult::ApprovedExecution {
                        execution_started: false,
                        ..
                    },
            } if request_id.starts_with("plan_acceptance:") => None,
            crate::history::TerminalDisposition::Committed { .. } => {
                Some(SessionEventKind::TaskAdvancement {
                    message: "Approved plan entered execution".into(),
                })
            }
            crate::history::TerminalDisposition::Rejected { reason } => {
                Some(SessionEventKind::TaskAdvancement {
                    message: format!("Execution did not start: {reason}"),
                })
            }
            crate::history::TerminalDisposition::Pending => return Ok(None),
        };
        let item_id = format!("{session_id}:terminal:{request_id}");
        notice::apply_task_row_disposition(
            connection,
            session_id,
            &item_id,
            SystemClock.now_ms(),
            detail.as_ref(),
        )?;
        Ok(detail)
    }

    /// Get the recorded owner of a terminal request's transcript notice.
    pub(crate) fn terminal_request_placement(
        &self,
        session_id: &str,
        request_id: &str,
    ) -> Result<Option<forge_exchange::timeline::TimelinePlacement>> {
        records::terminal_placement(&self.connection, session_id, request_id)
            .map_err(crate::HarnessError::from)
    }

    /// Load session-level timeline events in their insertion order.
    pub fn list_session_event(&self, session_id: &str) -> Result<Vec<SessionEventRecord>> {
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
            Some(forge_history::identity::row_id(exchange_id)?),
        )
        .map_err(crate::HarnessError::from)
    }

    /// Read one committed task event by its stable session-scoped identity.
    pub(in crate::history) fn read_task_notice(
        &self,
        session_id: &str,
        id: &str,
    ) -> Result<Option<SessionEventRecord>> {
        notice::task_row(&self.connection, session_id, id).map_err(crate::HarnessError::from)
    }

    /// Retire the task's unanswered questions and their queued replies.
    pub(in crate::history) fn retire_task_questions(
        connection: &Connection,
        session_id: &str,
        task_id: &str,
        now_ms: i64,
    ) -> Result<crate::history::question::RetiredTaskQuestions> {
        let interactions = super::super::question::interaction::retire_task(
            connection, session_id, task_id, now_ms,
        )?;
        let mut exchanges = forge_history::question::retire_task_questions(connection, session_id, task_id)?;
        exchanges.extend(interactions.iter().cloned());
        Ok(crate::history::question::RetiredTaskQuestions {
            exchanges,
            interactions,
        })
    }

    /// Save one accepted-plan execution after an explicit workflow operation.
    pub fn save_plan_execution(&mut self, execution: &PlanExecutionRecord) -> Result<()> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        let previous = execution_record::get(&transaction, &execution.id)?;
        execution_record::commit(&transaction, execution, previous.as_ref())?;
        transaction.commit()?;
        self.refresh_session_cache(&execution.session_id)
    }

    /// Load one accepted-plan execution by stable identifier.
    pub fn load_plan_execution(&self, id: &str) -> Result<Option<PlanExecutionRecord>> {
        execution_record::get(&self.connection, id).map_err(crate::HarnessError::from)
    }

    /// Load every accepted-plan execution for one session.
    pub fn list_plan_execution(&self, session_id: &str) -> Result<Vec<PlanExecutionRecord>> {
        execution_record::list(&self.connection, session_id)
            .map_err(crate::HarnessError::from)
    }

    /// Write one execution-time plan deviation.
    pub fn save_plan_deviation(&mut self, session: &str, record: &PlanDeviation) -> Result<()> {
        self.save_plan_evidence(session, PlanEvidence::from(record))
    }

    /// Load every plan deviation for one session in chronological order.
    pub fn list_plan_deviation(&self, session: &str) -> Result<Vec<PlanDeviation>> {
        records::evidence_list(&self.connection, session, DEVIATION)
            .map_err(crate::HarnessError::from)
    }

    /// Write one final accepted-plan audit.
    pub fn save_plan_audit(&mut self, session: &str, record: &PlanAudit) -> Result<()> {
        self.save_plan_evidence(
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

    /// Load every plan audit for one session in chronological order.
    pub fn list_plan_audit(&self, session: &str) -> Result<Vec<PlanAudit>> {
        records::evidence_list(&self.connection, session, AUDIT).map_err(crate::HarnessError::from)
    }

    /// Write one chronological terminal plan resolution.
    pub fn save_plan_resolution(&mut self, record: &PlanResolutionRecord) -> Result<()> {
        self.save_plan_evidence(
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

    /// Load every terminal plan resolution for one session in chronological order.
    pub fn list_plan_resolution(&self, session: &str) -> Result<Vec<PlanResolutionRecord>> {
        records::evidence_list(&self.connection, session, RESOLUTION)
            .map_err(crate::HarnessError::from)
    }

    fn save_plan_evidence(
        &mut self,
        session: &str,
        evidence: PlanEvidence<'_, impl Serialize>,
    ) -> Result<()> {
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        ensure!(
            metadata(&transaction, evidence.plan_id)?.is_some_and(|plan| plan.session_id == session),
            "plan evidence has no owned plan"
        );
        write_evidence(&transaction, evidence)?;
        Ok(transaction.commit()?)
    }

    /// Retain a task's captured checkpoint in its domain transaction.
    pub(in crate::history) fn save_task_checkpoint(
        connection: &Connection,
        objects: &crate::history::objects::ObjectStore,
        checkpoint: &crate::session::checkpoints::CheckpointRecord,
        _now_ms: i64,
    ) -> Result<()> {
        super::super::artifact::checkpoint_put(connection, objects, checkpoint)?;
        Ok(())
    }
}

fn preserve_review_state(
    record: &mut PlanRecord,
    previous_state: crate::session::planning::PlanState,
    previous: PlanRuntime,
) {
    let withdrawals: Vec<_> = previous
        .question_ledger
        .resolution
        .into_iter()
        .filter(|resolution| {
            resolution.kind == crate::session::planning::PlanQuestionResolutionKind::Withdrawn
        })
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
        if record.state == crate::session::planning::PlanState::AwaitingInput {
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

fn plan_record(files: &PlanFileStore, plan: SavedPlan<PlanRuntime>) -> PlanRecord {
    let SavedPlan { metadata: row, runtime, submitted_version } = plan;
    PlanRecord {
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
    }
}

fn plan_row_for_write(
    connection: &Connection,
    id: &str,
    cached_plan: Option<&PlanRecord>,
) -> Result<PlanRow> {
    if let Some(plan) = cached_plan {
        ensure!(plan.id == id, "loaded plan does not match the requested plan");
        return Ok(PlanRow::from(plan));
    }
    metadata(connection, id)?.context("plan is missing from history")
}
