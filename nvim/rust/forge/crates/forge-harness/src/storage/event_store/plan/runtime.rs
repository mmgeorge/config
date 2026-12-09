use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior, params};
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

struct PlanEvidence<'record, Record> {
    kind: &'static str,
    id: &'record str,
    plan_id: &'record str,
    execution_id: &'record str,
    record: &'record Record,
}

const DEVIATION: &str = "plan_deviation";
const AUDIT: &str = "plan_audit";
const RESOLUTION: &str = "plan_resolution";

impl<'record> From<&'record PlanDeviation> for PlanEvidence<'record, PlanDeviation> {
    fn from(record: &'record PlanDeviation) -> Self {
        Self {
            kind: DEVIATION,
            id: &record.id,
            plan_id: &record.plan_id,
            execution_id: &record.execution_id,
            record,
        }
    }
}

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
        connection
            .query_row(
                "SELECT task FROM session WHERE id = ?1 AND deleted = 0",
                [id],
                |row| row.get(0),
            )
            .optional()?
            .context("task session is unavailable")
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
        let updated = connection.execute(
            "UPDATE session SET task = ?2, updated_at_ms = max(updated_at_ms, ?4)
             WHERE id = ?1 AND deleted = 0 AND configuration_operation_json IS NULL AND task IS ?3",
            params![session_id, payload, previous_payload, now_ms,],
        )?;
        if updated == 0 {
            configuration::ensure_no_pending_effect(connection, session_id)?;
            Self::event_task_payload(connection, session_id)?;
            anyhow::bail!("task changed during artifact preparation");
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
            let latest: Option<String> = connection
                .query_row(
                    "SELECT id FROM exchange WHERE session_id = ?1
                   AND retracted_at_ms IS NULL AND history_disposition = 0
                 ORDER BY opened_at_ms DESC, id DESC LIMIT 1",
                    [session_id],
                    |row| super::super::admission::read_id(row, 0),
                )
                .optional()?;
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
        connection.execute(
            "UPDATE plan SET runtime_json = ?3 WHERE id = ?1 AND session_id = ?2",
            params![
                record.id,
                record.session_id,
                crate::codec::to_string(&PlanRuntime::from(&record))?
            ],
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
        transaction.execute("DELETE FROM plan WHERE id = ?1", [id])?;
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
        super::append_lifecycle(connection, files, &plan, record)
    }

    pub(in crate::storage) fn event_plan_append_submission(
        connection: &Connection,
        files: &PlanFileStore,
        submission: &crate::storage::PlanSubmissionHistory<'_>,
        resident: Option<&PlanRecord>,
    ) -> Result<()> {
        let plan = plan_effect_owner(connection, &submission.lifecycle.plan_id, resident)?;
        super::append_submission(connection, files, &plan, submission)
    }

    /// Locate the exchange that submitted the exact revision selected for approval.
    pub(crate) fn plan_submission_notice_owner(
        &self,
        session_id: &str,
        selection: &crate::exchange::command::PlanSelection,
    ) -> Result<Option<crate::timeline::TimelineOwner>> {
        let row: Option<(i64, Option<String>)> = self
            .connection
            .query_row(
                "SELECT notice.exchange_id, json_extract(notice.detail_json, '$.anchor')
             FROM notice JOIN exchange ON exchange.id = notice.exchange_id
             WHERE notice.session_id = ?1 AND notice.plan_id = ?2 AND notice.plan_revision = ?3
               AND notice.kind = 10 AND notice.turn_id IS NOT NULL
               AND exchange.history_disposition = 0 AND exchange.retracted_at_ms IS NULL
             ORDER BY notice.display_at_ms DESC, notice.id DESC LIMIT 1",
                params![
                    session_id,
                    selection.id().as_str(),
                    selection.model_revision()
                ],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )
            .optional()?;
        row.map(|(exchange_id, anchor)| {
            let anchor: Option<crate::plan::ExchangeAnchor> =
                anchor.as_deref().map(crate::codec::from_str).transpose()?;
            Ok(crate::timeline::TimelineOwner::Exchange {
                session_id: session_id.to_owned(),
                exchange_id: exchange_id.to_string(),
                node_count: anchor.map_or(0, |anchor| anchor.node_count),
            })
        })
        .transpose()
    }

    pub(in crate::storage) fn event_plan_append_amendment(
        connection: &Connection,
        files: &PlanFileStore,
        execution: &PlanExecutionRecord,
        amendment: &crate::storage::PlanAmendmentHistory<'_>,
        resident: Option<&PlanRecord>,
    ) -> Result<()> {
        let plan = plan_effect_owner(connection, &execution.plan_id, resident)?;
        super::append_amendment(connection, files, &plan, execution, amendment)
    }

    /// Read plan lifecycle operations in their committed order.
    pub(in crate::storage) fn event_plan_lifecycle(
        &self,
        session_id: &str,
    ) -> Result<Vec<PlanLifecycleRecord>> {
        let mut statement = self.connection.prepare_cached(
            "SELECT coalesce(projected_detail_json, detail_json) FROM notice
             WHERE session_id = ?1 AND plan_id IS NOT NULL AND detail_json IS NOT NULL
               AND kind IN (10, 11, 12, 13, 14, 18, 19, 20)
             ORDER BY id",
        )?;
        statement
            .query_map([session_id], |row| row.get::<_, String>(0))?
            .map(|row| Ok(crate::codec::from_str(&row?)?))
            .collect()
    }

    /// Load the current planning input notices once when attaching the owner.
    pub(in crate::storage) fn event_plan_input_lifecycle(
        &self,
        plan: &PlanRecord,
    ) -> Result<crate::storage::admission::ResidentPlanLifecycle> {
        use super::super::state_code::StateCode;
        let latest = |kind,
                      user_revision: Option<u32>|
         -> Result<Option<std::sync::Arc<PlanLifecycleRecord>>> {
            let detail: Option<String> = self
                .connection
                .query_row(
                    "SELECT detail_json FROM notice
                 WHERE session_id = ?1 AND plan_id = ?2 AND plan_revision = ?3 AND kind = ?4
                   AND detail_json IS NOT NULL
                   AND (?5 IS NULL OR json_extract(detail_json, '$.user_revision') = ?5)
                 ORDER BY id DESC LIMIT 1",
                    params![
                        plan.session_id,
                        plan.id,
                        plan.model_revision,
                        StateCode(kind),
                        user_revision
                    ],
                    |row| row.get(0),
                )
                .optional()?;
            Ok(detail
                .as_deref()
                .map(|detail| crate::codec::from_str(detail).map(std::sync::Arc::new))
                .transpose()?)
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
        let written = transaction.execute(
            "UPDATE notice SET exchange_id = ?3,
                 projected_detail_json = json_set(detail_json, '$.anchor', json(?4))
             WHERE session_id = ?1 AND item_id = ?2 AND exchange_id IS NULL AND kind = 11",
            params![
                exchange.session_id,
                decision,
                exchange.id,
                crate::codec::to_string(&anchor)?
            ],
        )?;
        ensure!(
            written == 1,
            "revision request no longer awaits an exchange"
        );
        Ok(())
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
        Ok(self
            .connection
            .query_row(
                "SELECT item_id FROM notice
             WHERE session_id = ?1 AND plan_id = ?2 AND kind = 11 AND exchange_id IS NULL
               AND json_extract(detail_json, '$.user_revision') = ?3
             ORDER BY display_at_ms DESC, id DESC LIMIT 1",
                params![session_id, id, record.user_revision],
                |row| row.get(0),
            )
            .optional()?)
    }

    /// Commit task-owned timeline evidence with the task slot that produced it.
    pub(in crate::storage) fn event_task_timeline(
        connection: &Connection,
        event: &SessionEventRecord,
    ) -> Result<()> {
        notice::record_task_row(connection, None, event)
    }

    /// Update the addressed notice with a terminal receipt's committed disposition.
    pub(in crate::storage) fn refresh_event_terminal_notice(
        connection: &Connection,
        session_id: &str,
        request_id: &str,
        disposition: &crate::storage::TerminalDisposition,
    ) -> Result<Option<SessionEventKind>> {
        let detail = match disposition {
            crate::storage::TerminalDisposition::Committed { result }
                if request_id.starts_with("plan_acceptance:")
                    && result["execution_started"] == false =>
            {
                None
            }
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
        let item_id = format!("{session_id}:terminal:{request_id}");
        let exchange_id: Option<Option<i64>> = self.connection.query_row(
            "SELECT exchange_id FROM notice WHERE session_id = ?1 AND item_id = ?2 AND kind = 1",
            params![session_id, item_id],
            |row| row.get(0),
        ).optional()?;
        Ok(exchange_id.map(|exchange_id| match exchange_id {
            Some(exchange_id) => crate::timeline::TimelineOwner::Exchange {
                session_id: session_id.to_owned(),
                exchange_id: exchange_id.to_string(),
                node_count: 0,
            },
            None => crate::timeline::TimelineOwner::session(session_id),
        }))
    }

    /// Read task timeline records from the session's saved notice rows.
    pub(in crate::storage) fn event_task_timeline_list(
        &self,
        session_id: &str,
    ) -> Result<Vec<SessionEventRecord>> {
        notice::task_rows(&self.connection, session_id, None)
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
    }

    /// Read one committed task event by its stable session-scoped identity.
    pub(in crate::storage) fn event_task_timeline_get(
        &self,
        session_id: &str,
        id: &str,
    ) -> Result<Option<SessionEventRecord>> {
        notice::task_row(&self.connection, session_id, id)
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
        Self::plan_execution_write(&transaction, execution, previous.as_ref())?;
        transaction.commit()?;
        self.publish_admission(&execution.session_id)
    }

    /// Save an execution and the newly appended notices using the prepared predecessor.
    pub(in crate::storage) fn plan_execution_write(
        connection: &Connection,
        record: &PlanExecutionRecord,
        previous: Option<&PlanExecutionRecord>,
    ) -> Result<()> {
        use super::super::notice::{NoticeKind, NoticeOwner, NoticeRowWrite, StatusNotice};
        use crate::plan::PlanExecutionLifecycleEvent;

        if let Some(previous) = previous {
            ensure!(
                previous.id == record.id
                    && previous.plan_id == record.plan_id
                    && previous.session_id == record.session_id,
                "execution cannot change its owning plan or session"
            );
        }
        super::execution_record::write(connection, record)?;

        // Publish only lifecycle entries added after the prepared predecessor.
        let previous_sequence = previous
            .and_then(|previous| previous.lifecycle.last())
            .map_or(0, |event| event.sequence);
        let first_new = record
            .lifecycle
            .partition_point(|event| event.sequence <= previous_sequence);
        for event in &record.lifecycle[first_new..] {
            let exchange = event
                .anchor
                .as_ref()
                .map(|anchor| anchor.exchange_id.as_str())
                .or(event.after_exchange_id.as_deref());
            let owner = match exchange {
                Some(exchange_id) => NoticeOwner::Exchange {
                    session_id: &record.session_id,
                    exchange_id: super::super::admission::row_id(exchange_id)?,
                    turn_id: None,
                },
                None => NoticeOwner::Session(&record.session_id),
            };
            let status = match event.event {
                PlanExecutionLifecycleEvent::Completed { .. } => StatusNotice::TaskCompleted,
                PlanExecutionLifecycleEvent::Failed { .. }
                | PlanExecutionLifecycleEvent::Review { .. } => StatusNotice::TaskAdvancement,
            };
            let item_id = format!("execution:{}:{}", record.id, event.sequence);
            notice::insert_row(
                connection,
                NoticeRowWrite {
                    owner,
                    item_id: Some(&item_id),
                    detail_json: None,
                    display_at_ms: event.occurred_at_ms,
                    heading: &event.event.heading(),
                    body: None,
                    kind: NoticeKind::Status(status),
                },
            )?;
        }
        Ok(())
    }

    /// Read the execution evidence for one stable run ID.
    pub(in crate::storage) fn plan_execution_load(
        &self,
        id: &str,
    ) -> Result<Option<PlanExecutionRecord>> {
        super::execution_record::get(&self.connection, id)
    }

    /// List the session's executions in creation order.
    pub(in crate::storage) fn plan_execution_list(
        &self,
        session_id: &str,
    ) -> Result<Vec<PlanExecutionRecord>> {
        super::execution_record::list(&self.connection, session_id)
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
        Self::plan_execution_write(&transaction, execution, Some(&previous))?;
        write_evidence(&transaction, evidence)?;
        transaction.commit()?;
        self.publish_admission(&execution.session_id)
    }

    /// List the latest deviation records in their original admission order.
    pub(in crate::storage) fn event_plan_deviation_list(
        &self,
        session: &str,
    ) -> Result<Vec<PlanDeviation>> {
        self.event_plan_evidence_list(session, DEVIATION)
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
        self.event_plan_evidence_list(session, AUDIT)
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
        self.event_plan_evidence_list(session, RESOLUTION)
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

    fn event_plan_evidence_list<Record: serde::de::DeserializeOwned>(
        &self,
        session: &str,
        kind: &str,
    ) -> Result<Vec<Record>> {
        let mut statement = self.connection.prepare_cached(
            "SELECT evidence.value FROM plan
             JOIN plan_execution AS run ON run.plan_id = plan.id
             JOIN json_each(run.evidence_json) AS evidence
             WHERE plan.session_id = ?1 AND evidence.key GLOB (?2 || ':*')
             ORDER BY coalesce(json_extract(evidence.value, '$.created_at_ms'),
                               json_extract(evidence.value, '$.resolved_at_ms')),
                      run.created_at_ms, evidence.id, run.id",
        )?;
        statement
            .query_map(params![session, kind], |row| row.get::<_, String>(0))?
            .map(|row| Ok(crate::codec::from_str(&row?)?))
            .collect()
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

fn write_evidence(
    connection: &Connection,
    evidence: PlanEvidence<'_, impl Serialize>,
) -> Result<()> {
    let key = format!("{}:{}", evidence.kind, evidence.id);
    // Store complete serialized records as values so patching preserves explicit null fields.
    let patch = serde_json::json!({ (key): crate::codec::to_string(evidence.record)? });
    let changed = connection.execute(
        "UPDATE plan_execution SET evidence_json = json_patch(evidence_json, ?3)
         WHERE id = ?1 AND plan_id = ?2",
        params![evidence.execution_id, evidence.plan_id, patch.to_string()],
    )?;
    ensure!(changed == 1, "plan evidence has no owned execution");
    Ok(())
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
    let runtime = plan_runtime(connection, &row)?;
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

fn plan_runtime(connection: &Connection, row: &PlanRow) -> Result<PlanRuntime> {
    let details: String = connection.query_row(
        "SELECT runtime_json FROM plan WHERE id = ?1 AND session_id = ?2",
        params![row.id, row.session_id],
        |row| row.get(0),
    )?;
    crate::codec::from_str(&details).context("decode committed plan review state")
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
