use anyhow::{Context, Result, ensure};
use rusqlite::{OptionalExtension, TransactionBehavior, params};

use crate::task::{Task, TaskRevision, WorkflowSnapshot};

use super::SqliteStore;

/// Records that must become visible in the same commit as the session task mutation.
#[derive(Default)]
pub(crate) struct TaskEffects<'exchange> {
    /// Commit the closing exchange before its task effects in the same transaction.
    pub(crate) foreground_close: Option<ForegroundClose<'exchange>>,
    pub terminal_commit: Option<super::TerminalCommit>,
    /// Revalidate captured workflow and question revisions before reserving continuation input.
    pub continuation_guard: Vec<crate::exchange::command::WorkflowContinuationRequest>,
    /// Replace provider/session identity and exact history atomically with task retirement.
    pub rollback: Option<Box<super::ownership::PreparedRollback>>,
    /// Commit task-command evidence in the same transaction as its domain mutation.
    pub owner_task_commit: Option<crate::exchange::journal::TaskCommandCommit>,
    pub plan_guard: Vec<PlanArtifactGuard>,
    /// Captured saved-plan authority revalidated in the task installation transaction.
    pub source_plan: Vec<crate::exchange::command::PlanSourceGuard>,
    pub retire_questions: bool,
    pub plan: Vec<crate::plan::PlanRecord>,
    pub execution: Vec<crate::plan::PlanExecutionRecord>,
    pub lifecycle: Vec<crate::plan::PlanLifecycleRecord>,
    pub plan_submission: Option<PlanSubmissionHistory<'exchange>>,
    pub plan_amendment: Option<PlanAmendmentHistory<'exchange>>,
    pub implementation_report: Option<ImplementationReportHistory<'exchange>>,
    pub event: Vec<crate::timeline::SessionEventRecord>,
    pub exchange: Vec<crate::exchange::Exchange>,
    /// Persist an exchange whose live owner retains it across this commit.
    pub borrowed_exchange: Option<&'exchange crate::exchange::Exchange>,
    pub checkpoint: Vec<crate::checkpoint::CheckpointRecord>,
}

/// Retain the checkpoint and legacy write receipt for an owned close.
pub(crate) struct ForegroundCloseCheckpoint<'exchange> {
    pub(crate) checkpoint: &'exchange crate::checkpoint::CheckpointRecord,
    pub(crate) previous_before: Option<&'exchange str>,
    pub(crate) previous_after: Option<&'exchange str>,
    pub(crate) settlement: Option<crate::exchange::CheckpointSettlement<'exchange>>,
}

pub(crate) struct ForegroundClose<'exchange> {
    exchange: &'exchange crate::exchange::Exchange,
    checkpoint: Option<ForegroundCloseCheckpoint<'exchange>>,
}

impl ForegroundClose<'_> {
    fn pending(&self, connection: &rusqlite::Connection, indexed: bool) -> Result<bool> {
        use crate::exchange::{ExchangeOutcome, ExchangeState};
        let owner = params![self.exchange.id, self.exchange.session_id];
        let (state, closed_at): (String, Option<i64>) = if indexed {
            connection.query_row(
                "SELECT state, (SELECT occurred_at_ms FROM session_event
                    WHERE exchange_id=?1 AND session_id=?2 AND kind='exchange_closed'
                    ORDER BY event_id DESC LIMIT 1)
                 FROM exchange WHERE id=?1 AND session_id=?2",
                owner,
                |row| Ok((row.get(0)?, row.get(1)?)),
            )?
        } else {
            connection.query_row(
                "SELECT json_extract(payload,'$.state'), json_extract(payload,'$.completed_at_ms')
                 FROM exchange_record WHERE id=?1 AND session_id=?2",
                owner,
                |row| Ok((row.get(0)?, row.get(1)?)),
            )?
        };
        let state: ExchangeState = serde_json::from_value(state.into())?;
        if ExchangeOutcome::try_from(state).is_ok() {
            ensure!(
                state == self.exchange.state() && closed_at == self.exchange.completed_at_ms(),
                "task exchange close does not match the retained close"
            );
            return Ok(false);
        }
        ensure!(
            state == ExchangeState::Finalizing,
            "task exchange is not ready to close"
        );
        if indexed {
            let retained_turn: Option<String> = connection.query_row(
                "SELECT request.turn_id FROM session_event AS request
                 WHERE request.exchange_id=?1 AND request.session_id=?2 AND request.kind='turn_requested'
                   AND EXISTS (
                       SELECT 1 FROM session_event AS timing WHERE timing.turn_id=request.turn_id
                         AND timing.kind='turn_timing'
                         AND json_extract(timing.details,'$.native_started_at_ms') IS NOT NULL
                   )
                 ORDER BY request.event_id DESC LIMIT 1",
                owner, |row| row.get(0),
            ).optional()?;
            let closing_turn = self
                .exchange
                .turn
                .last()
                .map(|turn| turn.provider().scope.turn_id.as_str());
            ensure!(
                retained_turn.as_deref() == closing_turn,
                "task exchange close lost its final native turn"
            );
        }
        Ok(true)
    }
}

/// Indexed source content committed with its submitted revision and lifecycle.
pub(crate) struct PlanSubmissionHistory<'exchange> {
    pub(crate) turn_id: &'exchange str,
    pub(crate) lifecycle: &'exchange crate::plan::PlanLifecycleRecord,
    pub(crate) nodes: &'exchange crate::exchange::PlanSubmissionNodes,
}

/// Indexed amendment artifact and review event committed with its execution state.
pub(crate) struct PlanAmendmentHistory<'exchange> {
    pub(crate) turn_id: &'exchange str,
    pub(crate) artifact: &'exchange crate::exchange::ArtifactChange,
    pub(crate) execution_id: String,
    pub(crate) lifecycle: crate::plan::execution::PlanExecutionLifecycleRecord,
}

/// Implementation report placed at the tail of the settled invocation.
pub(crate) struct ImplementationReportHistory<'exchange> {
    pub exchange_id: &'exchange str,
    pub turn_id: &'exchange str,
    pub node: &'exchange crate::exchange::ExchangeNode,
}

pub(crate) struct PlanArtifactGuard {
    pub id: String,
    pub document_version: u64,
    pub review_digest: Option<String>,
}

/// Distinguish an exact mutation contract from attribution across a legal phase handoff.
enum TaskFence<'permit> {
    Revision(Option<&'permit TaskRevision>),
    Observation(&'permit crate::task::TaskPermit),
    /// Exchange close evaluates the current task under the session mutation gate.
    Current,
}

impl TaskFence<'_> {
    fn validate(&self, active: Option<&Task>) -> Result<()> {
        match self {
            Self::Revision(expected) if active.map(|task| &task.revision) != *expected => {
                Err(crate::task::StaleTask.into())
            }
            Self::Observation(permit) => permit.validate_observation(active),
            Self::Revision(_) | Self::Current => Ok(()),
        }
    }
}

/// Revalidate the selected continuation source inside the same transaction as its reservation.
fn validate_continuation_guard(
    transaction: &rusqlite::Transaction<'_>,
    session: &str,
    request: &crate::exchange::command::WorkflowContinuationRequest,
    task: Option<&Task>,
) -> Result<()> {
    use crate::exchange::command::{
        QuestionWorkflow, TaskCommandFailure, WorkflowContinuationTarget,
    };
    let validate_exchange =
        |selection: &crate::exchange::command::ExchangeContinuationSelection,
         questions: Option<&crate::exchange::command::PlanQuestionSetSelection>|
         -> Result<()> {
            let latest: Option<String> = transaction.query_row("SELECT id FROM exchange_record WHERE session_id=?1 AND agent_id=?2 ORDER BY ordinal DESC LIMIT 1", params![session,crate::session::HarnessSession::primary_agent_id(session)], |row| row.get(0)).optional()?;
            ensure!(
                latest.as_deref() == Some(selection.id().as_str()),
                "continuation source is no longer current"
            );
            let payload: String = transaction.query_row(
                "SELECT payload FROM exchange_record WHERE id=?1 AND session_id=?2",
                params![selection.id().as_str(), session],
                |row| row.get(0),
            )?;
            let exchange = super::history_message::decode(transaction, &payload)?;
            selection.validate(&exchange, task)?;
            if let Some(questions) = questions {
                questions.validate(exchange.elicitation().ok_or(TaskCommandFailure::Changed)?)?;
            }
            Ok(())
        };
    match &request.target {
        WorkflowContinuationTarget::Exchange(selection) => validate_exchange(selection, None),
        WorkflowContinuationTarget::Plan(selection) => {
            selection.validate_target(task)?;
            Ok(())
        }
        WorkflowContinuationTarget::Questions(selection) => match &selection.workflow {
            QuestionWorkflow::Exchange(exchange) => {
                validate_exchange(exchange, Some(&selection.questions))
            }
            QuestionWorkflow::PlanReview(source) => {
                source.validate_target(task)?;
                let plan: crate::plan::PlanRecord =
                    read_record(transaction, "plan_record", source.source().id().as_str())?
                        .ok_or(TaskCommandFailure::PlanMissing)?;
                selection.questions.validate(
                    &plan
                        .review
                        .as_ref()
                        .ok_or(TaskCommandFailure::Changed)?
                        .elicitation,
                )?;
                Ok(())
            }
            QuestionWorkflow::Plan {
                source,
                task: selected,
            } => {
                selected.validate(task)?;
                let plan: crate::plan::PlanRecord =
                    read_record(transaction, "plan_record", source.id().as_str())?
                        .ok_or(TaskCommandFailure::PlanMissing)?;
                source.validate(&plan)?;
                selection.questions.validate(
                    plan.elicitation
                        .as_ref()
                        .ok_or(TaskCommandFailure::Changed)?,
                )?;
                Ok(())
            }
        },
    }
}

/// Validate ownership of live task artifacts without interpreting obsolete session formats.
pub(super) fn validate_task(
    connection: &rusqlite::Connection,
    session_id: &str,
    active: &crate::task::Task,
) -> Result<()> {
    match &active.workflow {
        crate::task::WorkflowSnapshot::Goal { .. } => {}
        crate::task::WorkflowSnapshot::Plan { plan } => {
            ensure!(
                plan.artifact.session_id == session_id,
                "active plan belongs to another session"
            );
            let artifact: crate::plan::PlanRecord =
                super::task::read_record(connection, "plan_record", &plan.artifact.id)?
                    .context("active plan artifact is missing")?;
            ensure!(
                artifact.session_id == session_id,
                "active plan artifact belongs to another session"
            );
        }
        crate::task::WorkflowSnapshot::Implement { execution } => {
            ensure!(
                execution.record.session_id == session_id,
                "active execution belongs to another session"
            );
            let artifact: crate::plan::PlanRecord =
                super::task::read_record(connection, "plan_record", &execution.record.plan_id)?
                    .context("active execution plan is missing")?;
            ensure!(
                artifact.session_id == session_id,
                "active execution plan belongs to another session"
            );
            let record: crate::plan::PlanExecutionRecord = super::task::read_record(
                connection,
                "plan_execution_record",
                &execution.record.id,
            )?
            .context("active execution artifact is missing")?;
            ensure!(
                record.session_id == session_id && record.plan_id == artifact.id,
                "active execution artifact has inconsistent ownership"
            );
        }
    }
    Ok(())
}

impl SqliteStore {
    /// Commit the pending task decision together with this exact foreground close.
    pub(crate) fn save_foreground_task_close(
        &mut self,
        exchange: &crate::exchange::Exchange,
        checkpoint: Option<ForegroundCloseCheckpoint<'_>>,
    ) -> Result<Option<crate::task::TaskKind>> {
        self.verify_committed_exchange(exchange)?;
        let now_ms = exchange
            .completed_at_ms()
            .context("task exchange has no close time")?;
        let indexed = self.uses_event_history();
        let close = ForegroundClose {
            exchange,
            checkpoint,
        };
        if !close.pending(&self.connection, indexed)? {
            return Ok(None);
        }
        self.retire_late_tool_streams(&exchange.id);
        let output = self.commit_task_effects_fenced(
            &exchange.session_id,
            TaskFence::Current,
            now_ms,
            |active| {
                let (output, mut effects) =
                    crate::task::settle_automatic_exchange(active, exchange, indexed)?;
                effects.foreground_close = Some(close);
                Ok((output, effects))
            },
        )?;
        self.publish_checkpoint_exchange(exchange)?;
        Ok(output.flatten())
    }

    /// Reads the finalized source boundary before admitting its persisted continuation.
    pub(crate) fn continuation_source_complete(
        &self,
        session_id: &str,
        turn: &crate::task::TaskTurnId,
    ) -> Result<bool> {
        if self.uses_event_history() {
            return self.connection.query_row(
                "SELECT EXISTS(
                    SELECT 1 FROM session_event AS opening
                    JOIN exchange AS work ON work.id = opening.exchange_id AND work.session_id = opening.session_id
                    WHERE opening.session_id = ?1 AND json_extract(opening.details, '$.ordinal') = ?2
                      AND opening.kind = 'exchange_opened' AND work.state = 'complete'
                      AND NOT EXISTS (SELECT 1 FROM session_event AS retracted
                          WHERE retracted.exchange_id = work.id AND retracted.kind = 'exchange_retracted')
                      AND ?3 = (
                        SELECT count(*) FROM session_event AS requested
                        WHERE requested.session_id = ?1 AND requested.exchange_id = work.id AND requested.kind = 'turn_requested'
                          AND EXISTS (SELECT 1 FROM session_event AS timing WHERE timing.turn_id = requested.turn_id
                                     AND timing.kind = 'turn_timing'
                                     AND json_extract(timing.details, '$.native_started_at_ms') IS NOT NULL)
                      )
                )",
                params![session_id, i64::try_from(turn.exchange_ordinal)?, i64::try_from(turn.turn_ordinal)?],
                |row| row.get(0),
            ).context("read indexed task continuation source boundary");
        }
        completed_task_turn(&self.connection, session_id, turn)
            .context("read task continuation source boundary")
    }

    pub(super) fn active_plan_view(
        &self,
        plan_id: &str,
    ) -> Result<Option<crate::plan::PlanRecord>> {
        self.load_payload("SELECT json_extract(s.payload,'$.session.active_task.plan.artifact') FROM plan_record p JOIN session_record s ON s.id=p.session_id WHERE p.id=?1 AND json_extract(s.payload,'$.session.active_task.plan.artifact.id')=p.id", [plan_id])
    }

    pub(super) fn active_execution_view(
        &self,
        execution_id: &str,
    ) -> Result<Option<crate::plan::PlanExecutionRecord>> {
        self.load_payload("SELECT json_extract(s.payload,'$.session.active_task.execution.record') FROM plan_execution_record p JOIN session_record s ON s.id=p.session_id WHERE p.id=?1 AND json_extract(s.payload,'$.session.active_task.execution.record.id')=p.id", [execution_id])
    }

    pub(crate) fn load_active_task(&self, session_id: &str) -> Result<Option<Task>> {
        if self.uses_event_history() {
            return self.event_session_task_load(session_id);
        }
        let payload: Option<String> = self
            .connection
            .query_row(
                "SELECT json_extract(payload,'$.session.active_task') FROM session_record WHERE id=?1 AND json_extract(payload,'$.format_version')=?2",
                params![session_id, super::SESSION_FORMAT_VERSION],
                |row| row.get(0),
            )
            .optional()?
            .context("task session is missing or incompatible")?;
        payload.map(|payload| super::decode(&payload)).transpose()
    }

    /// Commits a task change only while the admitting revision remains current.
    pub(crate) fn commit_task_change<Output>(
        &mut self,
        session_id: &str,
        expected: Option<&TaskRevision>,
        now_ms: i64,
        change: impl FnOnce(&mut Option<Task>) -> Result<Output>,
    ) -> Result<Output> {
        self.commit_task_effects(session_id, expected, now_ms, |task| {
            Ok((change(task)?, TaskEffects::default()))
        })?
        .context("task change unexpectedly reused a command")
    }

    pub(crate) fn commit_task_effects<'exchange, Output>(
        &mut self,
        session_id: &str,
        expected: Option<&TaskRevision>,
        now_ms: i64,
        change: impl FnOnce(&mut Option<Task>) -> Result<(Output, TaskEffects<'exchange>)>,
    ) -> Result<Option<Output>> {
        self.commit_task_effects_fenced(session_id, TaskFence::Revision(expected), now_ms, change)
    }

    /// Count one admitted turn after its own phase transition without weakening mutation fencing.
    pub(crate) fn commit_task_observation<'exchange, Output>(
        &mut self,
        session_id: &str,
        permit: &crate::task::TaskPermit,
        now_ms: i64,
        change: impl FnOnce(&mut Option<Task>) -> Result<(Output, TaskEffects<'exchange>)>,
    ) -> Result<Option<Output>> {
        self.commit_task_effects_fenced(session_id, TaskFence::Observation(permit), now_ms, change)
    }

    /// Commit a task and its effects against an unchanged working document in the same fence.
    pub(crate) fn commit_task_effects_with_document<'exchange, Output>(
        &mut self,
        session_id: &str,
        permit: &crate::task::TaskPermit,
        now_ms: i64,
        document: crate::plan::WorkingDocumentGuard<'_>,
        change: impl FnOnce(&mut Option<Task>) -> Result<(Output, TaskEffects<'exchange>)>,
    ) -> Result<Output> {
        let admission = self.session_admission(session_id)?;
        admission.with_task_mutation(|| {
            permit.validate(admission.runtime()?.active_task.as_ref())?;
            document.commit(session_id, |document| {
                self.commit_task_effects_locked(
                    session_id,
                    TaskFence::Revision(Some(permit.revision())),
                    now_ms,
                    Some(document),
                    |active| {
                        permit.validate(active.as_ref())?;
                        change(active)
                    },
                )?
                .context("document task commit unexpectedly reused a command")
            })
        })
    }

    fn commit_task_effects_fenced<'exchange, Output>(
        &mut self,
        session_id: &str,
        fence: TaskFence<'_>,
        now_ms: i64,
        change: impl FnOnce(&mut Option<Task>) -> Result<(Output, TaskEffects<'exchange>)>,
    ) -> Result<Option<Output>> {
        let admission = self.session_admission(session_id)?;
        admission.with_task_mutation(|| {
            self.commit_task_effects_locked(session_id, fence, now_ms, None, change)
        })
    }

    /// Commit and publish while the session's task mutation gate excludes dependent writes.
    fn commit_task_effects_locked<'exchange, Output>(
        &mut self,
        session_id: &str,
        fence: TaskFence<'_>,
        now_ms: i64,
        document: Option<&crate::plan::WorkingDocumentCommit<'_>>,
        change: impl FnOnce(&mut Option<Task>) -> Result<(Output, TaskEffects<'exchange>)>,
    ) -> Result<Option<Output>> {
        if self.uses_event_history() {
            return self.commit_event_task_effects(session_id, fence, now_ms, document, change);
        }
        let artifacts =
            crate::plan::PlanFileStore::new(self.data_root.clone(), std::path::PathBuf::new())?;
        let mut affected_plans = Vec::new();
        let mut retired_plans = Vec::new();
        let result = (|| {
            let observed_payload: Option<String> = self.connection.query_row(
            "SELECT json_extract(payload,'$.session.active_task') FROM session_record WHERE id=?1 AND json_extract(payload,'$.format_version')=?2",
            params![session_id, super::SESSION_FORMAT_VERSION], |row| row.get(0),
        ).optional()?.context("task session is missing or incompatible")?;
            let mut prepared_active: Option<Task> = observed_payload
                .as_ref()
                .map(|payload| super::decode(payload))
                .transpose()?;
            fence.validate(prepared_active.as_ref())?;
            let (output, mut effects) = change(&mut prepared_active)?;
            // The active planning task also writes its artifact below. Include that
            // implicit effect before sealing files or acquiring SQLite's write lock.
            if let Some(task) = &prepared_active
                && let WorkflowSnapshot::Plan { plan } = &task.workflow
            {
                effects
                    .plan
                    .retain(|artifact| artifact.id != plan.artifact.id);
                effects.plan.push(plan.artifact.clone());
            }
            retired_plans = effects
                .plan
                .iter()
                .filter(|plan| {
                    matches!(
                        plan.state,
                        crate::plan::PlanState::Cancelled | crate::plan::PlanState::Rejected
                    )
                })
                .map(|plan| plan.id.clone())
                .collect();
            for plan in &effects.plan {
                let claimed = match document.filter(|document| document.matches(plan)) {
                    Some(document) => document.claim_artifacts(plan)?,
                    None => artifacts.claim_plan_artifacts(plan)?,
                };
                if claimed {
                    affected_plans.push(plan.id.clone());
                }
            }
            let transaction = self
                .connection
                .transaction_with_behavior(TransactionBehavior::Immediate)?;
            if let Some(close) = &effects.foreground_close {
                if !close.pending(&transaction, false)? {
                    return Ok(None);
                }
                Self::write_legacy_foreground_close(
                    &transaction,
                    close.exchange,
                    close.checkpoint.as_ref(),
                )?;
            }
            Self::ensure_no_configuration_intent(&transaction, session_id)?;
            let payload: Option<String> = transaction
            .query_row(
                "SELECT json_extract(payload,'$.session.active_task') FROM session_record WHERE id=?1 AND json_extract(payload,'$.format_version')=?2",
                params![session_id, super::SESSION_FORMAT_VERSION],
                |row| row.get(0),
            )
            .optional()?
            .context("task session is missing or incompatible")?;
            ensure!(
                payload == observed_payload,
                "task changed during artifact preparation"
            );
            let mut active: Option<Task> =
                payload.map(|payload| super::decode(&payload)).transpose()?;
            fence.validate(active.as_ref())?;
            let previous = std::mem::replace(&mut active, prepared_active);
            if let Some(rollback) = &effects.rollback {
                rollback.apply(&transaction)?;
            }
            for guard in &effects.continuation_guard {
                validate_continuation_guard(&transaction, session_id, guard, previous.as_ref())?;
            }
            for selection in &effects.source_plan {
                let source: crate::plan::PlanRecord =
                    read_record(&transaction, "plan_record", selection.id().as_str())?
                        .ok_or(crate::exchange::command::TaskCommandFailure::PlanMissing)?;
                selection.validate(&source)?;
            }
            for guard in &effects.plan_guard {
                let payload: String = transaction.query_row(
                    "SELECT payload FROM plan_record WHERE id=?1 AND session_id=?2",
                    params![guard.id, session_id],
                    |row| row.get(0),
                )?;
                let artifact: crate::plan::PlanRecord = super::decode(&payload)?;
                ensure!(
                    artifact.document_version == guard.document_version
                        && artifact.review_digest == guard.review_digest,
                    "reviewed plan changed before task commit"
                );
            }
            let entry_changed =
                previous
                    .as_ref()
                    .zip(active.as_ref())
                    .is_some_and(|(previous, current)| {
                        previous.entry.as_ref().map(|entry| &entry.id)
                            != current.entry.as_ref().map(|entry| &entry.id)
                            || previous.kind() != current.kind()
                    });
            let retire_questions =
                effects.retire_questions || entry_changed || previous.is_some() && active.is_none();
            let completed = effects.event.iter().any(|event| matches!(&event.detail,
            crate::timeline::SessionEventKind::TaskFinished { outcome } if matches!(outcome.state, crate::task::TaskOutcomeState::Complete)));
            if !completed
                && let Some(previous) = previous.as_ref()
                && active.as_ref().is_none_or(|current| {
                    current.id != previous.id
                        || current.status() == crate::task::TaskStatus::Cancelled
                })
            {
                crate::question::retire_task(&transaction, session_id, previous.id.as_str())?;
            }
            if retire_questions {
                super::question::retire_task_questions(
                    &transaction,
                    session_id,
                    previous.as_ref(),
                    now_ms,
                )?;
            }
            if let Some(task) = &mut active
                && matches!(&task.workflow, WorkflowSnapshot::Plan { .. })
            {
                task.edit(|draft| {
                    if let WorkflowSnapshot::Plan { plan } = &mut draft.workflow {
                        let mut payload = serde_json::to_value(&plan.artifact)?;
                        payload["schema_version"] =
                            serde_json::json!(crate::plan::PLAN_SCHEMA_VERSION);
                        let preserved = super::question::preserve_answers(
                            &transaction,
                            "plan_record",
                            &plan.artifact.id,
                            super::encode(&payload)?,
                        )?;
                        plan.artifact = super::decode(&preserved)?;
                        let prepared = effects
                            .plan
                            .iter_mut()
                            .find(|artifact| artifact.id == plan.artifact.id)
                            .context(
                                "active plan artifact was not prepared before the transaction",
                            )?;
                        *prepared = plan.artifact.clone();
                    }
                    Ok(())
                })?;
            }
            for checkpoint in &effects.checkpoint {
                ensure!(
                    checkpoint.session_id == session_id,
                    "checkpoint belongs to another session"
                );
                let written = transaction.execute(
                "INSERT INTO checkpoint_record(id,session_id,payload) VALUES(?1,?2,?3) ON CONFLICT(id) DO UPDATE SET payload=excluded.payload WHERE checkpoint_record.session_id=excluded.session_id",
                params![checkpoint.id, session_id, super::encode(checkpoint)?],
            )?;
                ensure!(written == 1, "checkpoint cannot change its owning session");
            }
            for artifact in &effects.plan {
                ensure!(
                    artifact.session_id == session_id,
                    "plan belongs to another session"
                );
                let mut payload = serde_json::to_value(artifact)?;
                payload["schema_version"] = serde_json::json!(crate::plan::PLAN_SCHEMA_VERSION);
                let payload = super::question::preserve_answers(
                    &transaction,
                    "plan_record",
                    &artifact.id,
                    super::encode(&payload)?,
                )?;
                let written = transaction.execute(
                "INSERT INTO plan_record(id,session_id,payload) VALUES(?1,?2,?3) ON CONFLICT(id) DO UPDATE SET payload=excluded.payload WHERE plan_record.session_id=excluded.session_id",
                params![artifact.id, session_id, payload],
            )?;
                ensure!(written == 1, "plan cannot change its owning session");
            }
            if let Some(task) = &active
                && let WorkflowSnapshot::Implement { execution } = &task.workflow
            {
                effects.execution.push(execution.record.clone());
            }
            for record in &effects.execution {
                ensure!(
                    record.session_id == session_id,
                    "execution belongs to another session"
                );
                let mut payload = serde_json::to_value(record)?;
                payload["schema_version"] = serde_json::json!(crate::plan::PLAN_SCHEMA_VERSION);
                let written = transaction.execute(
                "INSERT INTO plan_execution_record(id,session_id,payload) VALUES(?1,?2,?3) ON CONFLICT(id) DO UPDATE SET payload=excluded.payload WHERE plan_execution_record.session_id=excluded.session_id",
                params![record.id, session_id, super::encode(&payload)?],
            )?;
                ensure!(written == 1, "execution cannot change its owning session");
            }
            for lifecycle in &effects.lifecycle {
                ensure!(
                    lifecycle.session_id == session_id,
                    "lifecycle belongs to another session"
                );
                let mut payload = serde_json::to_value(lifecycle)?;
                payload["schema_version"] = serde_json::json!(crate::plan::PLAN_SCHEMA_VERSION);
                let written = transaction.execute(
                "INSERT INTO plan_lifecycle_record(id,session_id,payload) VALUES(?1,?2,?3) ON CONFLICT(id) DO UPDATE SET payload=excluded.payload WHERE plan_lifecycle_record.session_id=excluded.session_id",
                params![lifecycle.id, session_id, super::encode(&payload)?],
            )?;
                ensure!(written == 1, "lifecycle cannot change its owning session");
            }
            for exchange in effects.exchange.iter().chain(effects.borrowed_exchange) {
                ensure!(
                    exchange.session_id == session_id,
                    "exchange belongs to another session"
                );
                let payload = super::question::preserve_answers(
                    &transaction,
                    "exchange_record",
                    &exchange.id,
                    super::tool_output::encode(exchange)?,
                )?;
                let written = transaction.execute(
                    "UPDATE exchange_record SET payload=?3 WHERE id=?1 AND session_id=?2",
                    params![exchange.id, session_id, payload],
                )?;
                ensure!(written == 1, "task effect exchange is missing");
                super::tool_output::synchronize(&transaction, exchange)?;
                super::history_message::synchronize(&transaction, exchange)?;
            }
            for event in &effects.event {
                ensure!(
                    event.session_id == session_id && event.owner.session_id() == session_id,
                    "task event belongs to another session"
                );
                if let Some(exchange_id) = event.owner.exchange_id() {
                    let payload: String = transaction.query_row(
                        "SELECT payload FROM exchange_record WHERE id=?1 AND session_id=?2",
                        params![exchange_id, session_id],
                        |row| row.get(0),
                    )?;
                    let exchange = super::history_message::decode(&transaction, &payload)?;
                    event.owner.validate_exchange(&exchange)?;
                }
                let previous: Option<String> = transaction
                    .query_row(
                        "SELECT payload FROM session_event_record WHERE id=?1",
                        [&event.id],
                        |row| row.get(0),
                    )
                    .optional()?;
                if let Some(previous) = previous {
                    let previous: crate::timeline::SessionEventRecord = super::decode(&previous)?;
                    ensure!(
                        previous.owner == event.owner && previous.session_id == event.session_id,
                        "task event ownership cannot change"
                    );
                }
                let written = transaction.execute(
                "INSERT INTO session_event_record(id,session_id,payload) VALUES(?1,?2,?3) ON CONFLICT(id) DO UPDATE SET payload=excluded.payload WHERE session_event_record.session_id=excluded.session_id",
                params![event.id, session_id, super::encode(event)?],
            )?;
                ensure!(written == 1, "task event cannot change its owning session");
            }
            let encoded = super::encode(&active)?;
            transaction.execute(
            "UPDATE session_record SET updated_at_ms=max(updated_at_ms,?2), payload=json_set(payload,'$.session.active_task',json(?3),'$.session.updated_at_ms',max(updated_at_ms,?2)) WHERE id=?1",
            params![session_id, now_ms, encoded],
        )?;
            if let Some(mut receipt) = effects.terminal_commit {
                // Only the commit that installs an Execute task starts execution. A revision
                // accepted while that task runs keeps the same task, and its own lifecycle row
                // records the acceptance.
                let executing = active.as_ref().is_some_and(|task| {
                    task.kind() == crate::task::TaskKind::Implement
                        && !previous.as_ref().is_some_and(|previous| {
                            previous.id == task.id
                                && previous.kind() == crate::task::TaskKind::Implement
                        })
                });
                if receipt.id.starts_with("plan_acceptance:")
                    && let Some(task) = &active
                    && let Some(result) = receipt.result.as_object_mut()
                {
                    result.insert("execution_task_id".into(), serde_json::json!(task.id));
                }
                super::terminal::commit(&transaction, session_id, receipt, executing)?;
            }
            let command_state = effects
                .owner_task_commit
                .map(|commit| {
                    crate::exchange::journal::commit_task_command(
                        &transaction,
                        &self.data_root,
                        session_id,
                        commit,
                    )
                })
                .transpose()?;
            transaction.commit()?;
            if let Some(state) = command_state {
                state.publish();
            }
            if retire_questions {
                self.refresh_admission_membership(session_id)?;
            } else {
                self.publish_admission(session_id)?;
            }
            Ok(Some(output))
        })();
        // Reconcile only after SQL has committed or its transaction has rolled back.
        for id in affected_plans {
            if let Some(plan) = self.load_plan(&id)? {
                match document.filter(|document| document.matches(&plan)) {
                    Some(document) => document.reconcile(&plan)?,
                    None => artifacts.reconcile_plan_artifacts(&plan)?,
                }
            }
        }
        // A committed cancellation retires the plan's editable tree; the commit already
        // stands, so a removal failure is reported without failing it.
        if result.is_ok() {
            for id in retired_plans {
                if let Err(error) = artifacts.authoring_remove(session_id, &id) {
                    tracing::warn!(target: "forge::plan", session_id, plan_id = %id, error = %format!("{error:#}"), "Cancelled plan workspace was not removed");
                }
            }
        }
        result
    }

    /// Hold the same mutation gate for task authority, review artifacts, and publication.
    fn commit_event_task_effects<'exchange, Output>(
        &mut self,
        session_id: &str,
        fence: TaskFence<'_>,
        now_ms: i64,
        document: Option<&crate::plan::WorkingDocumentCommit<'_>>,
        change: impl FnOnce(&mut Option<Task>) -> Result<(Output, TaskEffects<'exchange>)>,
    ) -> Result<Option<Output>> {
        self.settle_write_behind();
        if let Some(failure) = self.write_behind_failure(session_id) {
            return Err(failure.into());
        }
        let previous_payload = Self::event_task_payload(&self.connection, session_id)?;
        let previous: Option<Task> = previous_payload
            .as_deref()
            .map(crate::codec::from_str)
            .transpose()?;
        fence.validate(previous.as_ref())?;
        let mut active = previous.clone();
        let (output, mut effects) = change(&mut active)?;
        if let Some(rollback) = &effects.rollback {
            rollback.validate_owner(self, session_id)?;
        }
        let interaction_question = effects.continuation_guard.iter().find_map(|guard| {
            use crate::exchange::command::{QuestionWorkflow, WorkflowContinuationTarget};
            if let WorkflowContinuationTarget::Questions(selection) = &guard.target
                && let QuestionWorkflow::Exchange(source) = &selection.workflow
            {
                return Some(source.id().as_str().to_owned());
            }
            None
        });
        let consumes_interaction = matches!(effects.exchange.as_slice(), [exchange]
            if interaction_question.as_deref() == Some(exchange.id.as_str())
                && exchange.session_id == session_id
                && !exchange.awaiting_input() && exchange.elicitation().is_none()
                && matches!(&effects.owner_task_commit,
                    Some(crate::exchange::journal::TaskCommandCommit::WorkflowInput { .. })));
        ensure!(
            interaction_question.is_none() || consumes_interaction,
            "interaction continuation must consume its owning exchange"
        );
        if let Some(task) = &active {
            match &task.workflow {
                WorkflowSnapshot::Goal { .. } => {}
                WorkflowSnapshot::Plan { plan } => {
                    effects.plan.retain(|record| record.id != plan.artifact.id);
                    effects.plan.push(plan.artifact.clone());
                }
                WorkflowSnapshot::Implement { execution } => {
                    effects
                        .execution
                        .retain(|record| record.id != execution.record.id);
                    effects.execution.push(execution.record.clone());
                }
            }
        }
        let artifacts = self.event_plan_files()?;
        let mut claimed = Vec::new();
        let result = (|| -> Result<_> {
            for record in &effects.plan {
                ensure!(
                    record.session_id == session_id,
                    "plan belongs to another session"
                );
                let owns_artifacts = match document.filter(|document| document.matches(record)) {
                    Some(document) => document.claim_artifacts(record)?,
                    None => artifacts.claim_plan_artifacts(record)?,
                };
                if owns_artifacts {
                    claimed.push(record.id.clone());
                }
            }
            let transaction = self
                .connection
                .transaction_with_behavior(TransactionBehavior::Immediate)?;
            if let Some(close) = &effects.foreground_close {
                if !close.pending(&transaction, true)? {
                    return Ok(None);
                }
                Self::write_indexed_foreground_close(
                    &transaction,
                    &self.objects,
                    close.exchange,
                    close.checkpoint.as_ref(),
                )?;
            }
            ensure!(
                Self::event_task_payload(&transaction, session_id)? == previous_payload,
                "task changed during artifact preparation"
            );
            fence.validate(previous.as_ref())?;
            if let Some(rollback) = &effects.rollback {
                rollback.apply(&transaction)?;
            }
            for guard in &effects.continuation_guard {
                Self::event_validate_task_continuation(
                    &transaction,
                    &artifacts,
                    session_id,
                    guard,
                    previous.as_ref(),
                )?;
            }
            if consumes_interaction && let Some(exchange) = interaction_question.as_deref() {
                ensure!(
                    super::event_questions::interaction::consume(
                        &transaction,
                        session_id,
                        exchange,
                        now_ms
                    )?,
                    "interaction question changed before continuation"
                );
            }
            if let Some(report) = &effects.implementation_report {
                super::event_store::record_implementation_report(
                    &transaction,
                    &self.objects,
                    session_id,
                    report,
                    now_ms,
                )?;
            }
            for exchange in effects.exchange.iter().chain(effects.borrowed_exchange) {
                Self::write_event_task_exchange(&transaction, session_id, exchange, now_ms)?;
            }
            for selection in &effects.source_plan {
                let source =
                    Self::event_plan_read(&transaction, &artifacts, selection.id().as_str())?
                        .ok_or(crate::exchange::command::TaskCommandFailure::PlanMissing)?;
                selection.validate(&source)?;
            }
            for guard in &effects.plan_guard {
                let target = Self::event_plan_read(&transaction, &artifacts, &guard.id)?
                    .filter(|target| target.session_id == session_id)
                    .context("reviewed plan is unavailable")?;
                ensure!(
                    target.document_version == guard.document_version
                        && target.review_digest == guard.review_digest,
                    "reviewed plan changed before task commit"
                );
            }
            for record in &effects.plan {
                let lifecycle = effects
                    .lifecycle
                    .iter()
                    .filter(|event| event.plan_id == record.id)
                    .cloned()
                    .collect::<Vec<_>>();
                let saved = Self::event_plan_write(&transaction, &artifacts, record, &lifecycle)?;
                if let Some(task) = &mut active {
                    task.edit(|draft| {
                        if let WorkflowSnapshot::Plan { plan } = &mut draft.workflow
                            && plan.artifact.id == saved.id
                        {
                            plan.artifact = saved;
                        }
                        Ok(())
                    })?;
                }
            }
            for event in effects
                .lifecycle
                .iter()
                .filter(|event| !effects.plan.iter().any(|record| record.id == event.plan_id))
            {
                ensure!(
                    event.session_id == session_id,
                    "plan lifecycle belongs to another session"
                );
                Self::event_plan_append_lifecycle(&transaction, event)?;
            }
            if let Some(submission) = &effects.plan_submission {
                ensure!(
                    submission.lifecycle.session_id == session_id,
                    "plan submission belongs to another session"
                );
                Self::event_plan_append_submission(&transaction, submission)?;
            }
            for record in &effects.execution {
                ensure!(
                    record.session_id == session_id,
                    "execution belongs to another session"
                );
                Self::event_plan_execution_write(&transaction, record, now_ms)?;
            }
            if let Some(amendment) = &effects.plan_amendment {
                let record = effects
                    .execution
                    .iter()
                    .find(|record| record.id == amendment.execution_id)
                    .context("amendment has no execution in this task commit")?;
                Self::event_plan_append_amendment(&transaction, record, amendment)?;
            }
            for checkpoint in &effects.checkpoint {
                ensure!(
                    checkpoint.session_id == session_id,
                    "checkpoint belongs to another session"
                );
                Self::event_task_checkpoint(&transaction, &self.objects, checkpoint, now_ms)?;
            }
            for event in &effects.event {
                ensure!(
                    event.session_id == session_id,
                    "task event belongs to another session"
                );
                Self::event_task_timeline(&transaction, event)?;
            }
            let retire = previous.as_ref().is_some_and(|previous| {
                effects.retire_questions
                    || active.as_ref().is_none_or(|task| {
                        previous.id != task.id
                            || previous.kind() != task.kind()
                            || previous.entry.as_ref().map(|entry| &entry.id)
                                != task.entry.as_ref().map(|entry| &entry.id)
                    })
            });
            if retire && let Some(previous) = &previous {
                Self::event_retire_owned_task_questions(
                    &transaction,
                    session_id,
                    previous.id.as_str(),
                    now_ms,
                )?;
            }
            Self::event_task_commit(&transaction, session_id, active.as_ref(), now_ms)?;
            if let Some(mut receipt) = effects.terminal_commit.take() {
                if receipt.id.starts_with("plan_acceptance:")
                    && let Some(task) = &active
                    && let Some(result) = receipt.result.as_object_mut()
                {
                    let executing = task.kind() == crate::task::TaskKind::Implement
                        && !previous.as_ref().is_some_and(|previous| {
                            previous.id == task.id
                                && previous.kind() == crate::task::TaskKind::Implement
                        });
                    result.insert("execution_task_id".into(), serde_json::json!(task.id));
                    result.insert("execution_started".into(), serde_json::json!(executing));
                }
                super::terminal::commit_indexed(&transaction, session_id, receipt)?;
            }
            let command_state = effects
                .owner_task_commit
                .take()
                .map(|commit| {
                    crate::exchange::journal::commit_task_command(
                        &transaction,
                        &self.data_root,
                        session_id,
                        commit,
                    )
                })
                .transpose()?;
            transaction.commit()?;
            if let Some(state) = command_state {
                state.publish();
            }
            if retire || consumes_interaction || effects.rollback.is_some() {
                self.refresh_admission_membership(session_id)?;
            } else {
                self.publish_admission(session_id)?;
            }
            Ok(Some(output))
        })();
        for id in claimed {
            if let Some(committed) = self.event_plan_load(&id)? {
                match document.filter(|document| document.matches(&committed)) {
                    Some(document) => document.reconcile(&committed)?,
                    None => artifacts.reconcile_plan_artifacts(&committed)?,
                }
            }
        }
        if result.is_ok() {
            for record in &effects.plan {
                if matches!(
                    record.state,
                    crate::plan::PlanState::Cancelled | crate::plan::PlanState::Rejected
                ) && let Err(error) = artifacts.authoring_remove(session_id, &record.id)
                {
                    tracing::warn!(target: "forge::plan", session_id, plan_id = %record.id, error = %format!("{error:#}"),
                        "Cancelled plan workspace was not removed");
                }
            }
        }
        result
    }
}

pub(super) fn recover_active_task(
    connection: &rusqlite::Connection,
    session_id: &str,
    _check_root: &std::path::Path,
) -> Result<()> {
    let payload: Option<String> = connection.query_row(
        "SELECT json_extract(payload,'$.session.active_task') FROM session_record WHERE id=?1",
        [session_id],
        |row| row.get(0),
    )?;
    let Some(active): Option<Task> = payload.map(|payload| super::decode(&payload)).transpose()?
    else {
        return Ok(());
    };
    let active = pause_recovered_task(&active)?;
    if let WorkflowSnapshot::Implement { execution } = &active.workflow {
        let mut payload = serde_json::to_value(&execution.record)?;
        payload["schema_version"] = serde_json::json!(crate::plan::PLAN_SCHEMA_VERSION);
        connection.execute(
            "UPDATE plan_execution_record SET payload=?2 WHERE id=?1 AND session_id=?3",
            params![execution.record.id, super::encode(&payload)?, session_id],
        )?;
    }
    connection.execute("UPDATE session_record SET payload=json_set(payload,'$.session.active_task',json(?2)) WHERE id=?1", params![session_id,super::encode(&active)?])?;
    Ok(())
}

/// Revoke the previous owner's workflow permit and retain its paused task.
pub(super) fn pause_recovered_task(active: &Task) -> Result<Task> {
    let mut draft = active.draft();
    match &mut draft.workflow {
        WorkflowSnapshot::Goal { goal } => {
            if goal.state == crate::goal::GoalState::Active {
                goal.state = crate::goal::GoalState::Paused;
            }
        }
        WorkflowSnapshot::Plan { plan } => {
            // A plan awaiting review runs nothing, so it keeps waiting for the reviewer, as it
            // does after a clean shutdown.
            if !matches!(
                plan.artifact.state,
                crate::plan::PlanState::AwaitingReview
                    | crate::plan::PlanState::Accepted
                    | crate::plan::PlanState::Cancelled
                    | crate::plan::PlanState::Rejected
            ) {
                plan.paused = true;
            }
        }
        WorkflowSnapshot::Implement { execution } => {
            if execution.record.state == crate::plan::PlanExecutionState::Active {
                execution.record.state = crate::plan::PlanExecutionState::Paused;
                execution.record.generation += 1;
            }
        }
    }
    draft.renew(draft.updated_at_ms);
    Ok(Task::try_from(draft)?)
}

fn completed_task_turn(
    connection: &rusqlite::Connection,
    session_id: &str,
    turn: &crate::task::TaskTurnId,
) -> Result<bool> {
    let latest: Option<(i64, String, i64)> = connection
        .query_row(
            "SELECT exchange.ordinal,json_extract(exchange.payload,'$.state'),COUNT(header.turn_id)
         FROM exchange_record AS exchange
         LEFT JOIN exchange_turn_header AS header ON header.exchange_id=exchange.id
         WHERE exchange.session_id=?1 AND exchange.agent_id=?2 AND exchange.ordinal=?3
         GROUP BY exchange.id",
            params![
                session_id,
                crate::session::HarnessSession::primary_agent_id(session_id),
                i64::try_from(turn.exchange_ordinal)?
            ],
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        )
        .optional()?;
    let Some((ordinal, state, turn_count)) = latest else {
        return Ok(false);
    };
    Ok(u64::try_from(ordinal)? == turn.exchange_ordinal
        && state == "complete"
        && usize::try_from(turn_count)? == turn.turn_ordinal)
}

pub(super) fn read_record<Record: serde::de::DeserializeOwned>(
    connection: &rusqlite::Connection,
    table: &str,
    id: &str,
) -> Result<Option<Record>> {
    let payload = connection
        .query_row(
            &format!("SELECT payload FROM {table} WHERE id=?1"),
            [id],
            |row| row.get::<_, String>(0),
        )
        .optional()?;
    payload
        .map(|payload| {
            let value: serde_json::Value = super::decode(&payload)?;
            ensure!(
                value["id"].as_str() == Some(id),
                "selected task record identity is invalid"
            );
            if matches!(table, "plan_record" | "plan_execution_record") {
                ensure!(
                    value["schema_version"].as_u64()
                        == Some(crate::plan::PLAN_SCHEMA_VERSION.into()),
                    "selected task artifact is incompatible"
                );
            }
            Ok(serde_json::from_value(value)?)
        })
        .transpose()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session::{SessionStore, continuation::ContinuationBudget};

    #[test]
    fn indexed_goal_commit_recovers_the_same_task_and_revokes_old_authority() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut owner = SqliteStore::open_event_history(root.path())?;
        let session = super::super::test::session("session", "workspace");
        owner.save_session(&session)?;
        owner.lock_session(&session.id, "owner")?;
        let admission = owner.session_admission(&session.id)?;
        let goal = Task::goal("Finish one goal".into(), ContinuationBudget::default(), 1);
        owner.commit_task_change(&session.id, None, 1, |active| {
            *active = Some(goal.clone());
            Ok(())
        })?;
        assert_eq!(
            admission.runtime()?.active_task.as_ref().unwrap().revision,
            goal.revision
        );
        owner.record_task_terminal_request(
            &session.id,
            "goal-completion",
            Some(&goal.id),
            &"finish",
            None,
        )?;
        drop(admission);
        drop(owner);
        let mut owner = SqliteStore::open_event_history(root.path())?;
        owner.lock_session(&session.id, "replacement-owner")?;
        owner.interrupt_detached_execution(&session.id)?;
        let recovered = owner
            .load_active_task(&session.id)?
            .context("committed goal was lost")?;
        assert_eq!(recovered.id, goal.id);
        assert_eq!(
            recovered.entry.as_ref().map(|entry| &entry.id),
            goal.entry.as_ref().map(|entry| &entry.id)
        );
        assert_ne!(recovered.revision, goal.revision);
        assert_eq!(recovered.status(), crate::task::TaskStatus::Paused);
        assert_eq!(
            owner.pending_terminal_requests(&session.id)?,
            vec![("goal-completion".into(), Some(goal.id.as_str().into()))]
        );
        let stale = owner
            .commit_task_change::<()>(&session.id, Some(&goal.revision), 2, |_| {
                anyhow::bail!("stale task passed the authority fence")
            })
            .unwrap_err();
        assert!(stale.is::<crate::task::StaleTask>());
        owner.commit_task_effects(&session.id, Some(&recovered.revision), 3, |active| {
            *active = None;
            Ok((
                (),
                TaskEffects {
                    terminal_commit: Some(super::super::TerminalCommit {
                        id: "goal-completion".into(),
                        result: serde_json::json!({"state": "complete"}),
                    }),
                    ..Default::default()
                },
            ))
        })?;
        assert!(owner.load_active_task(&session.id)?.is_none());
        assert!(matches!(
            owner.terminal_disposition(&session.id, "goal-completion")?,
            Some(super::super::TerminalDisposition::Committed { .. })
        ));
        Ok(())
    }

    #[test]
    fn indexed_plan_install_publishes_metadata_and_lifecycle_with_its_task() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = SqliteStore::open_event_history(root.path())?;
        let session = super::super::test::session("session", "workspace");
        store.save_session(&session)?;
        store.lock_session(&session.id, "owner")?;
        let plan: crate::plan::PlanRecord = serde_json::from_value(serde_json::json!({
            "id": "plan", "session_id": "session", "request": "Design the change",
            "title": "Owned plan", "state": "generating", "working_path": "working.md",
            "model_revision": 0, "user_revision": 0, "created_at_ms": 1, "updated_at_ms": 1
        }))?;
        let task = Task::plan(plan.clone(), 1)?;
        let lifecycle = crate::plan::PlanLifecycleRecord {
            title: plan.title.clone(),
            anchor: None,
            id: "plan-creation".into(),
            session_id: session.id.clone(),
            plan_id: plan.id.clone(),
            kind: crate::plan::PlanLifecycleKind::Created,
            model_revision: 0,
            user_revision: 0,
            overall_comment: None,
            annotation: Vec::new(),
            question: None,
            answer: None,
            created_at_ms: 1,
        };
        store.commit_task_effects(&session.id, None, 1, |active| {
            *active = Some(task.clone());
            Ok((
                (),
                TaskEffects {
                    lifecycle: vec![lifecycle],
                    ..Default::default()
                },
            ))
        })?;
        assert_eq!(store.load_active_task(&session.id)?.unwrap().id, task.id);
        let retained = store
            .load_plan(&plan.id)?
            .context("plan metadata was lost")?;
        assert_eq!(retained.title, plan.title);
        assert_eq!(
            std::path::PathBuf::from(retained.working_path),
            store
                .event_plan_files()?
                .working_path(&session.id, &plan.id),
        );
        assert_eq!(store.list_plan(&session.id)?.len(), 1);
        let history = store.list_plan_lifecycle(&session.id)?;
        assert_eq!(history.len(), 1);
        assert_eq!(history[0].kind, crate::plan::PlanLifecycleKind::Created);
        assert!(
            !super::super::state::version_directory(root.path(), 106)
                .join("harness.sqlite3")
                .exists()
        );
        Ok(())
    }

    #[test]
    fn task_commit_preserves_unrelated_session_updates_and_rejects_stale_writers() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut owner = SqliteStore::open(root.path())?;
        let mut stale = super::super::test::session("session", "workspace");
        owner.save_session(&stale)?;
        stale = owner.acquire_session_lease(&stale.id, "owner")?;
        let admission = owner.session_admission(&stale.id)?;
        let mut writer = SqliteStore::open(root.path())?;
        let task = Task::goal("Finish".into(), ContinuationBudget::default(), 1);
        owner.commit_task_change(&stale.id, None, 1, |active| {
            *active = Some(task.clone());
            Ok(())
        })?;
        assert_eq!(
            admission.runtime()?.active_task.as_ref().unwrap().revision,
            task.revision
        );
        assert_eq!(
            admission.snapshot()?.task_revision.as_ref(),
            Some(&task.revision)
        );

        stale.model = "updated-model".into();
        if owner.uses_event_history() {
            assert!(writer.save_session(&stale).is_err());
            owner.save_session(&stale)?;
        } else {
            writer.save_session(&stale)?;
        }
        let saved = owner.load_session(&stale.id)?.unwrap();
        assert_eq!(saved.model, "updated-model");
        assert_eq!(saved.active_task.as_ref().unwrap().revision, task.revision);

        stale.effort = "updated-effort".into();
        assert!(writer.save_owned_session(&stale, "owner").is_err());
        owner.save_owned_session(&stale, "owner")?;
        let saved = owner.load_session(&stale.id)?.unwrap();
        assert_eq!(saved.effort, "updated-effort");
        assert_eq!(saved.active_task.as_ref().unwrap().revision, task.revision);

        let replacement = Task::goal("Replacement".into(), ContinuationBudget::default(), 2);
        writer.commit_task_change(&stale.id, Some(&task.revision), 2, |active| {
            *active = Some(replacement.clone());
            Ok(())
        })?;
        assert!(
            owner
                .commit_task_change(&stale.id, Some(&task.revision), 3, |active| {
                    *active = None;
                    Ok(())
                })
                .is_err()
        );
        assert_eq!(
            admission.runtime()?.active_task.as_ref().unwrap().revision,
            replacement.revision
        );
        assert_eq!(
            owner.load_session(&stale.id)?.unwrap().model,
            "updated-model"
        );
        Ok(())
    }
}
