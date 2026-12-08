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

use super::super::{configuration, exchange::ExchangeOwner, exchange_summary, notice, session};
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
    occurred_at_ms: i64,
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
            occurred_at_ms: record.resolved_at_ms.unwrap_or(record.created_at_ms),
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
        active: Option<&Task>,
        now_ms: i64,
    ) -> Result<()> {
        configuration::ensure_no_pending_effect(connection, session_id)?;
        if let Some(task) = active {
            let owner = match &task.workflow {
                WorkflowSnapshot::Goal { .. } => None,
                WorkflowSnapshot::Plan { plan } => {
                    Some((&plan.artifact.session_id, &plan.artifact.id))
                }
                WorkflowSnapshot::Implement { execution } => {
                    Some((&execution.record.session_id, &execution.record.plan_id))
                }
            };
            if let Some((owner, id)) = owner {
                ensure!(
                    owner == session_id
                        && get(connection, id)?.is_some_and(|row| row.session_id == session_id),
                    "active task has no owned plan"
                );
            }
        }
        session::set_task(connection, session_id, active, now_ms)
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
            let latest: Option<String> = connection.query_row(
                "SELECT exchange_id FROM session_event AS opened WHERE session_id = ?1 AND kind = 'exchange_opened'
                 AND NOT EXISTS (SELECT 1 FROM session_event AS retracted
                     WHERE retracted.exchange_id = opened.exchange_id AND retracted.kind = 'exchange_retracted')
                 ORDER BY event_id DESC LIMIT 1",
                [session_id], |row| super::super::admission::read_id(row, 0),
            ).optional()?;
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
        let mut record = record.clone();
        if let Some(previous) = &expected {
            preserve_review_state(
                &mut record,
                previous.state,
                latest(
                    connection,
                    &previous.session_id,
                    &previous.id,
                    "plan_runtime_changed",
                )?,
            );
        }
        write(connection, files, expected.as_ref(), &record, lifecycle)?;
        retain_latest(
            connection,
            &record.session_id,
            &record.id,
            "plan_runtime_changed",
            record.updated_at_ms,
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
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        Self::event_plan_append_lifecycle(&transaction, &files, record)?;
        transaction.commit()?;
        Ok(())
    }

    /// Append lifecycle evidence in the caller's plan or task transaction.
    pub(in crate::storage) fn event_plan_append_lifecycle(
        connection: &Connection,
        files: &PlanFileStore,
        record: &PlanLifecycleRecord,
    ) -> Result<()> {
        let plan =
            get(connection, &record.plan_id)?.context("plan lifecycle has no retained plan")?;
        super::append_lifecycle(connection, files, &plan, record)
    }

    pub(in crate::storage) fn event_plan_append_submission(
        connection: &Connection,
        files: &PlanFileStore,
        submission: &crate::storage::PlanSubmissionHistory<'_>,
    ) -> Result<()> {
        let plan = get(connection, &submission.lifecycle.plan_id)?
            .context("plan submission has no retained plan")?;
        super::append_submission(connection, files, &plan, submission)
    }

    /// Locate the exchange that submitted the exact revision selected for approval.
    pub(crate) fn plan_submission_notice_owner(
        &self,
        session_id: &str,
        selection: &crate::exchange::command::PlanSelection,
    ) -> Result<Option<crate::timeline::TimelineOwner>> {
        let anchor: Option<String> = self
            .connection
            .prepare_cached(
                "SELECT CASE history.kind WHEN 'plan_lifecycle'
                       THEN json_extract(history.details, '$.anchor')
                       ELSE json_extract(history.details, '$.lifecycle.anchor') END
             FROM session_event AS history
             WHERE history.session_id = ?1 AND history.item_id = ?2
               AND history.exchange_id IS NOT NULL AND history.stream_id IS NOT NULL
               AND ((history.kind = 'plan_lifecycle'
                     AND json_extract(history.details, '$.model_revision') = ?3)
                    OR (history.kind = 'plan_amendment_submitted'
                        AND json_extract(history.details, '$.lifecycle.revision') = ?3))
               AND NOT EXISTS (SELECT 1 FROM session_event AS retired
                   WHERE retired.exchange_id = history.exchange_id
                     AND retired.kind IN ('exchange_rolled_back', 'exchange_retracted'))
             ORDER BY history.event_id DESC LIMIT 1",
            )?
            .query_row(
                params![
                    session_id,
                    selection.id().as_str(),
                    selection.model_revision()
                ],
                |row| row.get(0),
            )
            .optional()?;
        anchor
            .map(|anchor| {
                let anchor: crate::plan::ExchangeAnchor = crate::codec::from_str(&anchor)?;
                Ok(crate::timeline::TimelineOwner::Exchange {
                    session_id: session_id.to_owned(),
                    exchange_id: anchor.exchange_id,
                    node_count: anchor.node_count,
                })
            })
            .transpose()
    }

    pub(in crate::storage) fn event_plan_append_amendment(
        connection: &Connection,
        files: &PlanFileStore,
        execution: &PlanExecutionRecord,
        amendment: &crate::storage::PlanAmendmentHistory<'_>,
    ) -> Result<()> {
        let plan =
            get(connection, &execution.plan_id)?.context("plan amendment has no retained plan")?;
        super::append_amendment(connection, files, &plan, execution, amendment)
    }

    /// Read plan lifecycle operations in their committed order.
    pub(in crate::storage) fn event_plan_lifecycle(
        &self,
        session_id: &str,
    ) -> Result<Vec<PlanLifecycleRecord>> {
        let mut statement = self.connection.prepare_cached(
            "SELECT decision.details, anchor.details
             FROM session_event AS decision
             LEFT JOIN session_event AS anchor
               ON anchor.session_id = decision.session_id
                AND anchor.item_id = json_extract(decision.details, '$.id')
                AND anchor.kind = 'plan_revision_anchored'
             WHERE decision.session_id = ?1 AND decision.kind = 'plan_lifecycle'
             ORDER BY decision.event_id",
        )?;
        statement
            .query_map([session_id], |row| {
                Ok((row.get::<_, String>(0)?, row.get::<_, Option<String>>(1)?))
            })?
            .map(|row| {
                let (details, anchor) = row?;
                let mut decision: PlanLifecycleRecord = crate::codec::from_str(&details)?;
                if let Some(anchor) = anchor {
                    decision.anchor = Some(crate::codec::from_str(&anchor)?);
                }
                Ok(decision)
            })
            .collect()
    }

    /// Bind an unanchored review decision to the exchange admitted in this transaction.
    pub(in crate::storage) fn event_plan_anchor_revision(
        transaction: &rusqlite::Transaction<'_>,
        exchange: &crate::exchange::Exchange,
        decision: &str,
    ) -> Result<()> {
        let anchor = crate::plan::ExchangeAnchor::capture(exchange);
        let written = transaction.execute(
            "INSERT INTO session_event (session_id, exchange_id, item_id, kind, occurred_at_ms, details)
             SELECT event.session_id, ?3, ?2, 'plan_revision_anchored', ?4, ?5
             FROM session_event AS event JOIN plan ON plan.id = event.item_id
             WHERE event.session_id = ?1 AND plan.session_id = event.session_id
               AND event.kind = 'plan_lifecycle' AND event.exchange_id IS NULL
               AND json_extract(event.details, '$.id') = ?2
               AND json_extract(event.details, '$.kind') = 'changes_requested'
               AND NOT EXISTS (
                   SELECT 1 FROM session_event AS anchor
                   WHERE anchor.session_id = ?1 AND anchor.item_id = ?2
                     AND anchor.kind = 'plan_revision_anchored'
               )",
            params![exchange.session_id, decision, exchange.id, exchange.created_at_ms, crate::codec::to_string(&anchor)?],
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
        Ok(self.connection.query_row(
            "SELECT json_extract(decision.details, '$.id') FROM session_event AS decision
             WHERE decision.session_id = ?1 AND decision.item_id = ?2 AND decision.kind = 'plan_lifecycle'
               AND json_extract(decision.details, '$.kind') = 'changes_requested'
               AND json_extract(decision.details, '$.user_revision') = ?3 AND decision.exchange_id IS NULL
               AND NOT EXISTS (
                   SELECT 1 FROM session_event AS anchor
                   WHERE anchor.session_id = decision.session_id
                     AND anchor.item_id = json_extract(decision.details, '$.id')
                     AND anchor.kind = 'plan_revision_anchored'
               )
             ORDER BY decision.event_id DESC LIMIT 1",
            params![session_id, id, record.user_revision],
            |row| row.get(0),
        ).optional()?)
    }

    /// Commit task-owned timeline evidence with the task slot that produced it.
    pub(in crate::storage) fn event_task_timeline(
        connection: &Connection,
        event: &SessionEventRecord,
    ) -> Result<()> {
        ensure!(
            event.owner.session_id() == event.session_id,
            "task event crosses session ownership"
        );
        ensure!(
            matches!(
                event.detail,
                SessionEventKind::TaskStarted { .. }
                    | SessionEventKind::TaskFinished { .. }
                    | SessionEventKind::TaskAdvancement { .. }
            ),
            "task transaction has a non-task timeline event"
        );
        let details = crate::codec::to_string(event)?;
        let previous: Option<String> = connection
            .query_row(
                "SELECT details FROM session_event WHERE session_id = ?1 AND item_id = ?2
             AND kind = 'task_timeline' ORDER BY event_id DESC LIMIT 1",
                params![event.session_id, event.id],
                |row| row.get(0),
            )
            .optional()?;
        if let Some(previous) = previous {
            ensure!(
                previous == details,
                "task event disagrees with its committed identity"
            );
        } else {
            let event_id = connection.query_row(
                "INSERT INTO session_event (session_id, exchange_id, kind, item_id, occurred_at_ms, details)
                 VALUES (?1, ?2, 'task_timeline', ?3, ?4, ?5) RETURNING event_id",
                params![event.session_id, event.owner.exchange_id(), event.id, event.created_at_ms, details],
                |row| row.get(0),
            )?;
            notice::record_task(connection, event_id, None, event)?;
            if let Some(exchange_id) = event.owner.exchange_id() {
                exchange_summary::refresh_closed(
                    connection,
                    ExchangeOwner {
                        session_id: &event.session_id,
                        exchange_id,
                    },
                )?;
            }
        }
        Ok(())
    }

    /// Refresh the display of an existing owned notice when its terminal decision arrives.
    pub(in crate::storage) fn refresh_event_terminal_notice(
        connection: &Connection,
        session_id: &str,
        request_id: &str,
    ) -> Result<()> {
        let item_id = format!("{session_id}:terminal:{request_id}");
        let retained: Option<(i64, i64, String)> = connection
            .prepare_cached(
                "SELECT event_id, exchange_id, details FROM session_event
             WHERE session_id = ?1 AND item_id = ?2 AND kind = 'task_timeline'
               AND exchange_id IS NOT NULL",
            )?
            .query_row(params![session_id, item_id], |row| {
                Ok((row.get(0)?, row.get(1)?, row.get(2)?))
            })
            .optional()?;
        if let Some((event_id, exchange_id, details)) = retained {
            let (at_ms, disposition): (i64, String) = connection.query_row(
                "SELECT occurred_at_ms, details FROM session_event WHERE session_id = ?1
                   AND item_id = ?2 AND kind = 'task_terminal_disposition'
                 ORDER BY event_id DESC LIMIT 1",
                params![session_id, request_id],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )?;
            let event: SessionEventRecord = crate::codec::from_str(&details)?;
            let projected = task_notice_detail(
                event.detail,
                request_id,
                Some(crate::codec::from_str(&disposition)?),
            );
            notice::apply_task_disposition(
                connection,
                event_id,
                exchange_id,
                at_ms,
                projected.as_ref(),
            )?;
            exchange_summary::refresh_closed(
                connection,
                ExchangeOwner {
                    session_id,
                    exchange_id: &exchange_id.to_string(),
                },
            )?;
        }
        Ok(())
    }

    /// Get the recorded owner of a terminal request's transcript notice.
    pub(crate) fn task_terminal_notice_owner(
        &self,
        session_id: &str,
        request_id: &str,
    ) -> Result<Option<crate::timeline::TimelineOwner>> {
        let notice: Option<SessionEventRecord> = latest(
            &self.connection,
            session_id,
            &format!("{session_id}:terminal:{request_id}"),
            "task_timeline",
        )?;
        Ok(notice.map(|notice| notice.owner))
    }

    /// Rehydrate task timeline records without replaying their mutations.
    pub(in crate::storage) fn event_task_timeline_list(
        &self,
        session_id: &str,
    ) -> Result<Vec<SessionEventRecord>> {
        let events: Vec<SessionEventRecord> =
            read_events(&self.connection, session_id, "task_timeline")?;
        let mut projected = Vec::with_capacity(events.len());
        for mut event in events {
            project_task_timeline_owner(&self.connection, &mut event)?;
            if let Some(id) = super::super::transcript::task_terminal_id(session_id, &event.id) {
                let disposition = self.terminal_disposition(session_id, id)?;
                let Some(detail) = task_notice_detail(event.detail, id, disposition) else {
                    continue;
                };
                event.detail = detail;
            }
            projected.push(event);
        }
        Ok(projected)
    }

    /// Separate already committed history from notices published by this owner.
    pub(crate) fn task_notice_frontier(&self, session: &str) -> Result<i64> {
        Ok(self
            .connection
            .query_row(
                "SELECT event_id FROM session_event WHERE session_id = ?1
             AND kind IN ('task_timeline', 'task_timeline_retired', 'task_terminal_disposition')
             ORDER BY event_id DESC LIMIT 1",
                [session],
                |row| row.get(0),
            )
            .optional()?
            .unwrap_or_default())
    }

    /// Read live task notices and stable IDs that became invisible during this owner lifetime.
    pub(crate) fn owned_task_notices<'exchange>(
        &self,
        session: &str,
        exchange: &std::collections::HashSet<&'exchange str>,
        after: i64,
    ) -> Result<(Vec<SessionEventRecord>, Vec<String>)> {
        self.read_snapshot(|| {
            let mut ids = std::collections::BTreeSet::new();
            let mut changed = self.connection.prepare_cached(
                "SELECT item_id, kind FROM session_event WHERE session_id = ?1 AND event_id > ?2
                 AND kind IN ('task_timeline', 'task_timeline_retired', 'task_terminal_disposition')",
            )?;
            for row in changed.query_map(params![session, after], |row| {
                Ok((row.get::<_, String>(0)?, row.get::<_, String>(1)?))
            })? {
                let (id, kind) = row?;
                ids.insert(if kind == "task_terminal_disposition" {
                    format!("{session}:terminal:{id}")
                } else {
                    id
                });
            }
            let mut anchored = self.connection.prepare_cached(
                "SELECT item_id FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
                 AND exchange_id IS NOT NULL AND kind = 'task_timeline'",
            )?;
            for exchange in exchange {
                for id in anchored.query_map(params![session, exchange], |row| row.get::<_, String>(0))? {
                    ids.insert(id?);
                }
            }
            let mut read = self.connection.prepare_cached(
                "SELECT details FROM session_event AS notice WHERE session_id = ?1 AND item_id = ?2
                 AND kind = 'task_timeline'
                 AND NOT EXISTS (SELECT 1 FROM session_event AS retired WHERE retired.session_id = notice.session_id
                     AND retired.item_id = notice.item_id AND retired.kind = 'task_timeline_retired')
                 ORDER BY event_id DESC LIMIT 1",
            )?;
            let mut visible = Vec::new();
            let mut retired = Vec::new();
            for id in ids {
                let details: Option<String> = read.query_row(params![session, id], |row| row.get(0)).optional()?;
                let Some(details) = details else {
                    retired.push(id);
                    continue;
                };
                let mut event: SessionEventRecord = crate::codec::from_str(&details)?;
                match event.owner.exchange_id() {
                    Some(id) if !exchange.contains(id) => continue,
                    None if !matches!(
                        &event.detail,
                        SessionEventKind::TaskFinished { outcome }
                            if matches!(outcome.state, crate::task::TaskOutcomeState::Cancelled)
                    ) => continue,
                    _ => {}
                }
                if let Some(request) = super::super::transcript::task_terminal_id(session, &id) {
                    let disposition = self.terminal_disposition(session, request)?;
                    let Some(detail) = task_notice_detail(event.detail, request, disposition) else {
                        retired.push(id);
                        continue;
                    };
                    event.detail = detail;
                }
                visible.push(event);
            }
            let mut saved = self.connection.prepare_cached(
                "SELECT saved.id FROM notice AS saved
                 JOIN session_event AS source ON source.event_id = saved.introduction_event_id
                 WHERE saved.session_id = ?1 AND saved.exchange_id IS NULL
                   AND source.item_id = ?2 AND saved.retired_at_ms IS NOT NULL",
            )?;
            let mut retired_entries = Vec::new();
            for id in retired {
                for notice in saved.query_map(params![session, id], |row| row.get::<_, i64>(0))? {
                    retired_entries.push(format!("notice:{}", notice?));
                }
            }
            Ok((visible, retired_entries))
        })
    }

    /// Read one committed task event by its stable session-scoped identity.
    pub(in crate::storage) fn event_task_timeline_get(
        &self,
        session_id: &str,
        id: &str,
    ) -> Result<Option<SessionEventRecord>> {
        let mut event = latest(&self.connection, session_id, id, "task_timeline")?;
        if let Some(event) = &mut event {
            project_task_timeline_owner(&self.connection, event)?;
        }
        Ok(event)
    }

    /// Retire the task's unanswered questions and their queued replies.
    pub(in crate::storage) fn event_retire_owned_task_questions(
        connection: &Connection,
        session_id: &str,
        task_id: &str,
        now_ms: i64,
    ) -> Result<()> {
        super::super::question::interaction::retire_task(connection, session_id, task_id, now_ms)?;
        crate::question::retire_event_task(connection, session_id, task_id, now_ms)
    }

    /// Persist a task-owned execution projection with the same ownership as its plan.
    pub(in crate::storage) fn event_plan_execution_write(
        connection: &Connection,
        record: &PlanExecutionRecord,
        now_ms: i64,
    ) -> Result<()> {
        use super::super::notice::{
            self, NoticeKind, NoticeOwner, NoticePosition, NoticeWrite, StatusNotice,
        };
        use crate::plan::PlanExecutionLifecycleEvent;

        ensure!(
            get(connection, &record.plan_id)?
                .is_some_and(|plan| plan.session_id == record.session_id),
            "plan execution has no owned plan"
        );
        let kind = "plan_execution_state";
        let last_sequence = connection
            .query_row(
                "SELECT COALESCE(json_extract(details, '$.lifecycle[#-1].sequence'), 0)
             FROM session_event WHERE session_id = ?1 AND item_id = ?2 AND kind = ?3
             ORDER BY event_id DESC LIMIT 1",
                params![record.session_id, record.id, kind],
                |row| row.get::<_, i64>(0),
            )
            .optional()?
            .map(u64::try_from)
            .transpose()?
            .unwrap_or(0);
        retain_latest(
            connection,
            &record.session_id,
            &record.id,
            kind,
            now_ms,
            record,
        )?;
        let mut new_events = record
            .lifecycle
            .iter()
            .filter(|event| event.sequence > last_sequence)
            .peekable();
        if new_events.peek().is_none() {
            return Ok(());
        }
        let source_event_id = connection.query_row(
            "SELECT event_id FROM session_event
             WHERE session_id = ?1 AND item_id = ?2 AND kind = ?3
             ORDER BY event_id DESC LIMIT 1",
            params![record.session_id, record.id, kind],
            |row| row.get(0),
        )?;
        for event in new_events {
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
            notice::insert(
                connection,
                NoticeWrite {
                    owner,
                    position: NoticePosition::at(source_event_id),
                    display_at_ms: event.occurred_at_ms,
                    heading: &event.event.heading(),
                    body: None,
                    kind: NoticeKind::Status(status),
                },
            )?;
        }
        Ok(())
    }

    /// Read the latest execution projection for a stable execution identity.
    pub(in crate::storage) fn event_plan_execution_load(
        &self,
        id: &str,
    ) -> Result<Option<PlanExecutionRecord>> {
        let details: Option<String> = self.connection.query_row(
            "SELECT details FROM session_event WHERE item_id = ?1 AND kind = 'plan_execution_state'
             ORDER BY event_id DESC LIMIT 1",
            [id], |row| row.get(0),
        ).optional()?;
        Ok(details.as_deref().map(crate::codec::from_str).transpose()?)
    }

    /// List the most recent projection of each execution in creation order.
    pub(in crate::storage) fn event_plan_execution_list(
        &self,
        session_id: &str,
    ) -> Result<Vec<PlanExecutionRecord>> {
        let mut statement = self.connection.prepare(
            "SELECT state.details FROM session_event AS state
             JOIN (SELECT min(event_id) AS first, max(event_id) AS last FROM session_event
                   WHERE session_id = ?1 AND kind = 'plan_execution_state' GROUP BY item_id)
                 ON state.event_id = last ORDER BY first",
        )?;
        statement
            .query_map([session_id], |row| row.get::<_, String>(0))?
            .map(|row| Ok(crate::codec::from_str(&row?)?))
            .collect()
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
        let now_ms = evidence.occurred_at_ms;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        write_evidence(&transaction, &execution.session_id, evidence)?;
        Self::event_plan_execution_write(&transaction, execution, now_ms)?;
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
                occurred_at_ms: record.created_at_ms,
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
                occurred_at_ms: record.resolved_at_ms,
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
        write_evidence(&transaction, session, evidence)?;
        Ok(transaction.commit()?)
    }

    fn event_plan_evidence_list<Record: serde::de::DeserializeOwned>(
        &self,
        session: &str,
        kind: &str,
    ) -> Result<Vec<Record>> {
        let mut statement = self.connection.prepare_cached(
            "SELECT current.details FROM session_event AS current
             JOIN (SELECT min(event_id) AS first, max(event_id) AS last FROM session_event
                   WHERE session_id = ?1 AND kind = ?2 GROUP BY item_id)
                 ON current.event_id = last ORDER BY first",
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
        now_ms: i64,
    ) -> Result<()> {
        let id = super::super::artifact::checkpoint_put(connection, objects, checkpoint)?;
        retain_latest(
            connection,
            &checkpoint.session_id,
            &id,
            "task_checkpoint",
            now_ms,
            &id,
        )
    }
}

/// Describe a terminal notice using the disposition visible to the caller.
pub(in crate::storage::event_store) fn task_notice_detail(
    original: SessionEventKind,
    id: &str,
    disposition: Option<crate::storage::TerminalDisposition>,
) -> Option<SessionEventKind> {
    use crate::storage::TerminalDisposition;

    let message = match disposition {
        Some(TerminalDisposition::Committed { result }) => {
            if id.starts_with("plan_acceptance:") && result["execution_started"] == false {
                return None;
            }
            "Approved plan entered execution".into()
        }
        Some(TerminalDisposition::Rejected { reason }) => {
            format!("Execution did not start: {reason}")
        }
        Some(TerminalDisposition::Pending) | None => return Some(original),
    };
    Some(SessionEventKind::TaskAdvancement { message })
}

fn project_task_timeline_owner(
    connection: &Connection,
    event: &mut SessionEventRecord,
) -> Result<()> {
    let rolled_back: Option<String> = connection
        .query_row(
            "SELECT exchange_id FROM session_event WHERE session_id = ?1 AND item_id = ?2
           AND kind = 'task_timeline_retired' ORDER BY event_id LIMIT 1",
            params![event.session_id, event.id],
            |row| super::super::admission::read_id(row, 0),
        )
        .optional()?;
    if let Some(exchange_id) = rolled_back {
        event.owner = crate::timeline::TimelineOwner::Exchange {
            session_id: event.session_id.clone(),
            exchange_id,
            node_count: 0,
        };
    }
    Ok(())
}

fn write_evidence(
    connection: &Connection,
    session: &str,
    evidence: PlanEvidence<'_, impl Serialize>,
) -> Result<()> {
    ensure!(
        get(connection, evidence.plan_id)?.is_some_and(|plan| plan.session_id == session),
        "plan evidence has no owned plan"
    );
    let previous: Option<(String, String, String)> = connection.query_row(
        "SELECT session_id, json_extract(details, '$.plan_id'), json_extract(details, '$.execution_id')
         FROM session_event WHERE item_id = ?1 AND kind = ?2 ORDER BY event_id LIMIT 1",
        params![evidence.id, evidence.kind],
        |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
    ).optional()?;
    if let Some((owner, plan, execution)) = previous {
        ensure!(
            owner == session && plan == evidence.plan_id && execution == evidence.execution_id,
            "plan evidence cannot change its owning session, plan, or execution"
        );
    }
    retain_latest(
        connection,
        session,
        evidence.id,
        evidence.kind,
        evidence.occurred_at_ms,
        evidence.record,
    )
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
    let runtime =
        latest::<PlanRuntime>(connection, &row.session_id, &row.id, "plan_runtime_changed")?
            .context("plan review state is missing")?;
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

fn retain_latest(
    connection: &Connection,
    session: &str,
    id: &str,
    kind: &str,
    now_ms: i64,
    value: &impl Serialize,
) -> Result<()> {
    let details = crate::codec::to_string(value)?;
    let previous: Option<String> = connection
        .query_row(
            "SELECT details FROM session_event WHERE session_id = ?1 AND item_id = ?2 AND kind = ?3
         ORDER BY event_id DESC LIMIT 1",
            params![session, id, kind],
            |row| row.get(0),
        )
        .optional()?;
    if previous.as_deref() != Some(details.as_str()) {
        connection.execute(
            "INSERT INTO session_event (session_id, item_id, kind, occurred_at_ms, details)
             VALUES (?1, ?2, ?3, ?4, ?5)",
            params![session, id, kind, now_ms, details],
        )?;
    }
    Ok(())
}

fn latest<T: serde::de::DeserializeOwned>(
    connection: &Connection,
    session: &str,
    id: &str,
    kind: &str,
) -> Result<Option<T>> {
    let details: Option<String> = connection
        .query_row(
            "SELECT details FROM session_event WHERE session_id = ?1 AND item_id = ?2 AND kind = ?3
         ORDER BY event_id DESC LIMIT 1",
            params![session, id, kind],
            |row| row.get(0),
        )
        .optional()?;
    Ok(details.as_deref().map(crate::codec::from_str).transpose()?)
}

fn read_events<T: serde::de::DeserializeOwned>(
    connection: &Connection,
    session: &str,
    kind: &str,
) -> Result<Vec<T>> {
    let mut statement = connection.prepare_cached(
        "SELECT details FROM session_event WHERE session_id = ?1 AND kind = ?2 ORDER BY event_id",
    )?;
    statement
        .query_map(params![session, kind], |row| row.get::<_, String>(0))?
        .map(|row| Ok(crate::codec::from_str(&row?)?))
        .collect()
}
