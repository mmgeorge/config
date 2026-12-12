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

/// Retain the checkpoint and settlement for an owned close.
pub(crate) struct ForegroundCloseCheckpoint<'exchange> {
    pub(crate) checkpoint: &'exchange crate::checkpoint::CheckpointRecord,
    pub(crate) previous_before: Option<&'exchange str>,
    pub(crate) previous_after: Option<&'exchange str>,
}

pub(crate) struct ForegroundClose<'exchange> {
    exchange: &'exchange crate::exchange::Exchange,
    checkpoint: Option<ForegroundCloseCheckpoint<'exchange>>,
}

impl ForegroundClose<'_> {
    fn already_retained(&self, connection: &rusqlite::Connection) -> Result<bool> {
        use super::event_store::{admission::row_id, state_code::StateCode};
        let retained = connection
            .query_row(
                "SELECT state, closed_at_ms, closing_checkpoint_id FROM exchange
             WHERE id = ?1 AND session_id = ?2",
                params![row_id(&self.exchange.id)?, self.exchange.session_id],
                |row| {
                    Ok((
                        row.get::<_, StateCode<crate::exchange::ExchangeState>>(0)?,
                        row.get::<_, Option<i64>>(1)?,
                        row.get::<_, Option<String>>(2)?,
                    ))
                },
            )
            .optional()?;
        Ok(
            retained.is_some_and(|(StateCode(state), closed_at, checkpoint)| {
                state == self.exchange.state()
                    && closed_at == self.exchange.completed_at_ms()
                    && checkpoint == self.exchange.checkpoint_after
            }),
        )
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
    pub exchange: &'exchange crate::exchange::Exchange,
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

impl SqliteStore {
    /// Commit the pending task decision together with this exact foreground close.
    pub(crate) fn exchange_close_commit(
        &mut self,
        exchange: &crate::exchange::Exchange,
        checkpoint: Option<ForegroundCloseCheckpoint<'_>>,
        approval: Option<crate::task::ApprovedPlanClose>,
        phase: Option<&crate::task::PreparedPhaseClose>,
    ) -> Result<Option<crate::task::TaskKind>> {
        self.verify_committed_exchange(exchange)?;
        let now_ms = exchange
            .completed_at_ms()
            .context("task exchange has no close time")?;

        let close = ForegroundClose {
            exchange,
            checkpoint,
        };
        let output = self.commit_task_effects_fenced(
            &exchange.session_id,
            TaskFence::Current,
            now_ms,
            |active| {
                let (output, mut effects) = crate::task::task_outcome_apply(
                    active,
                    exchange,
                    close.checkpoint.as_ref().map(|_| {
                        exchange
                            .checkpoint_diff_text
                            .as_deref()
                            .is_some_and(|diff| !diff.is_empty())
                    }),
                    true,
                    approval,
                    phase,
                )?;
                effects.foreground_close = Some(close);
                Ok((output, effects))
            },
        )?;
        if output.is_none() {
            // A prior commit can survive a lost acknowledgement. Restore its task publication.
            self.publish_admission(&exchange.session_id)?;
        }
        self.publish_checkpoint_exchange(exchange)?;
        Ok(output.flatten())
    }

    /// Load the task's retained continuation boundary during owner attachment.
    pub(super) fn read_continuation_source_complete(
        &self,
        session_id: &str,
        turn: &crate::task::TaskTurnId,
    ) -> Result<bool> {
        self.connection
            .query_row(
                "SELECT EXISTS(
                    SELECT 1 FROM exchange AS work
                    WHERE work.session_id = ?1 AND work.id = ?2 AND work.state = ?4
                      AND work.retracted_at_ms IS NULL AND work.history_disposition = 0
                      AND ?3 = (
                        SELECT count(*) FROM turn
                        WHERE turn.exchange_id = work.id AND turn.started_at_ms IS NOT NULL
                      )
                )",
                params![
                    session_id,
                    i64::try_from(turn.exchange_ordinal)?,
                    i64::try_from(turn.turn_ordinal)?,
                    super::event_store::state_code::StateCode(
                        crate::exchange::ExchangeState::Complete
                    )
                ],
                |row| row.get(0),
            )
            .context("read indexed task continuation source boundary")
    }

    pub(crate) fn load_active_task(&self, session_id: &str) -> Result<Option<Task>> {
        self.event_session_task_load(session_id)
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
        self.commit_event_task_effects(session_id, fence, now_ms, document, change)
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
        if let Some(failure) = self.history_write_failure(session_id) {
            return Err(failure.into());
        }
        let admission = self.session_admission(session_id)?;
        let runtime = admission.runtime()?;
        let previous = runtime.active_task.clone();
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
                    let selected = effects
                        .plan
                        .iter()
                        .any(|record| record.id == plan.artifact.id);
                    effects.plan.retain(|record| record.id != plan.artifact.id);
                    if selected
                        || saved_value_changed(runtime.active_plan.as_deref(), &plan.artifact)?
                    {
                        effects.plan.push(plan.artifact.clone());
                    }
                }
                WorkflowSnapshot::Implement { execution } => {
                    let selected = effects
                        .execution
                        .iter()
                        .any(|record| record.id == execution.record.id);
                    effects
                        .execution
                        .retain(|record| record.id != execution.record.id);
                    let predecessor = previous.as_ref().and_then(|task| match &task.workflow {
                        WorkflowSnapshot::Implement { execution } => Some(&execution.record),
                        _ => None,
                    });
                    if selected || saved_value_changed(predecessor, &execution.record)? {
                        effects.execution.push(execution.record.clone());
                    }
                }
            }
        }
        let retiring_task = previous.as_ref().filter(|previous| {
            effects.retire_questions
                || active.as_ref().is_none_or(|task| {
                    previous.id != task.id
                        || previous.kind() != task.kind()
                        || previous.entry.as_ref().map(|entry| &entry.id)
                            != task.entry.as_ref().map(|entry| &entry.id)
                })
        });
        // Open the writer before taking SQLite's transaction lock, which writer startup also needs.
        let question_retirement = if let Some(task) = retiring_task {
            Some((task, self.connection.writer(&self.data_root)?.clone()))
        } else {
            None
        };
        let artifacts = self.event_plan_files()?;
        let mut claimed = Vec::new();
        let mut committed_plans = Vec::new();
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
            if let Some(close) = &effects.foreground_close
                && let Err(error) = Self::write_indexed_foreground_close(
                    &transaction,
                    &self.objects,
                    close.exchange,
                    close.checkpoint.as_ref(),
                )
            {
                // A lost response may repeat the exact close. Drop any staged writes.
                if close.already_retained(&transaction).unwrap_or(false) {
                    return Ok(None);
                }
                return Err(error);
            }
            let rollback_publication = effects
                .rollback
                .as_ref()
                .map(|rollback| rollback.apply(&transaction))
                .transpose()?;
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
                    effects.foreground_close.is_some(),
                )?;
            }
            for exchange in effects.exchange.iter().chain(effects.borrowed_exchange) {
                if consumes_interaction
                    && interaction_question.as_deref() == Some(exchange.id.as_str())
                {
                    continue;
                }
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
                let saved = match runtime
                    .active_plan
                    .as_deref()
                    .filter(|plan| plan.id == record.id)
                {
                    Some(predecessor) => Self::event_plan_write_prepared(
                        &transaction,
                        &artifacts,
                        record,
                        &lifecycle,
                        predecessor,
                    )?,
                    None => Self::event_plan_write(&transaction, &artifacts, record, &lifecycle)?,
                };
                if let Some(task) = &mut active {
                    task.edit(|draft| {
                        if let WorkflowSnapshot::Plan { plan } = &mut draft.workflow
                            && plan.artifact.id == saved.id
                        {
                            plan.artifact = saved.clone();
                        }
                        Ok(())
                    })?;
                }
                committed_plans.push(saved);
            }
            let plan_effect_owner = |id: &str| {
                committed_plans
                    .iter()
                    .find(|plan| plan.id == id)
                    .or_else(|| runtime.active_plan.as_deref().filter(|plan| plan.id == id))
            };
            for event in effects
                .lifecycle
                .iter()
                .filter(|event| !effects.plan.iter().any(|record| record.id == event.plan_id))
            {
                ensure!(
                    event.session_id == session_id,
                    "plan lifecycle belongs to another session"
                );
                Self::event_plan_append_lifecycle(
                    &transaction,
                    &artifacts,
                    event,
                    plan_effect_owner(&event.plan_id),
                )?;
            }
            if let Some(submission) = &effects.plan_submission {
                ensure!(
                    submission.lifecycle.session_id == session_id,
                    "plan submission belongs to another session"
                );
                Self::event_plan_append_submission(
                    &transaction,
                    &artifacts,
                    submission,
                    plan_effect_owner(&submission.lifecycle.plan_id),
                )?;
            }
            for checkpoint in &effects.checkpoint {
                ensure!(
                    checkpoint.session_id == session_id,
                    "checkpoint belongs to another session"
                );
                Self::event_task_checkpoint(&transaction, &self.objects, checkpoint, now_ms)?;
            }
            for record in &effects.execution {
                ensure!(
                    record.session_id == session_id,
                    "execution belongs to another session"
                );
                let predecessor = previous.as_ref().and_then(|task| match &task.workflow {
                    crate::task::WorkflowSnapshot::Implement { execution }
                        if execution.record.id == record.id =>
                    {
                        Some(&execution.record)
                    }
                    _ => None,
                });
                Self::plan_execution_write(&transaction, record, predecessor)?;
            }
            if let Some(amendment) = &effects.plan_amendment {
                let record = effects
                    .execution
                    .iter()
                    .find(|record| record.id == amendment.execution_id)
                    .context("amendment has no execution in this task commit")?;
                Self::event_plan_append_amendment(
                    &transaction,
                    &artifacts,
                    record,
                    amendment,
                    plan_effect_owner(&record.plan_id),
                )?;
            }
            for event in &effects.event {
                ensure!(
                    event.session_id == session_id,
                    "task event belongs to another session"
                );
                Self::event_task_timeline(&transaction, event)?;
            }
            let (retired_questions, question_retirement) =
                if let Some((previous, writer)) = question_retirement {
                    let retired = Self::event_retire_owned_task_questions(
                        &transaction,
                        session_id,
                        previous.id.as_str(),
                        now_ms,
                    )?;
                    // A resume can replace the entry and retire its unanswered questions.
                    // Committed replies belong to the task, even across entry changes.
                    let removed = if active.as_ref().is_some_and(|task| {
                        task.id == previous.id && task.kind() == previous.kind()
                    }) {
                        None
                    } else {
                        Some(crate::question::prepare_task_question_retirement(
                            writer,
                            session_id,
                            previous.id.as_str(),
                            &transaction,
                        )?)
                    };
                    (retired, removed)
                } else {
                    (super::question::RetiredTaskQuestions::default(), None)
                };
            let retired_question_rows = retired_questions.exchanges;
            let active_plan = match active.as_ref().map(|task| &task.workflow) {
                Some(WorkflowSnapshot::Plan { plan }) => {
                    Some(std::sync::Arc::new(plan.artifact.clone()))
                }
                Some(WorkflowSnapshot::Implement { execution }) => {
                    let id = &execution.record.plan_id;
                    if let Some(saved) = committed_plans.iter().find(|plan| &plan.id == id) {
                        Some(std::sync::Arc::new(saved.clone()))
                    } else if let Some(previous) =
                        runtime.active_plan.as_ref().filter(|plan| &plan.id == id)
                    {
                        Some(previous.clone())
                    } else {
                        let plan = Self::event_plan_read(&transaction, &artifacts, id)?
                            .filter(|plan| plan.session_id == session_id)
                            .context("active task has no owned plan")?;
                        Some(std::sync::Arc::new(plan))
                    }
                }
                _ => None,
            };
            let task_payload = Self::event_task_commit(
                &transaction,
                session_id,
                runtime.task_payload.as_deref(),
                active.as_ref(),
                now_ms,
            )?;
            let terminal = if let Some(mut receipt) = effects.terminal_commit.take() {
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
                super::terminal::commit_indexed(&transaction, session_id, receipt)?
            } else {
                None
            };
            let command_state = effects
                .owner_task_commit
                .take()
                .map(|commit| {
                    crate::exchange::journal::commit_task_command(
                        &self.data_root,
                        session_id,
                        commit,
                    )
                })
                .transpose()?;
            let mut question_refreshes = Vec::new();
            if let Some(publication) = &rollback_publication {
                let mut question_sessions: std::collections::BTreeSet<_> = publication
                    .question_sessions
                    .iter()
                    .map(String::as_str)
                    .collect();
                if !retired_question_rows.is_empty() {
                    question_sessions.insert(session_id);
                }
                for session in question_sessions {
                    if let Some(refresh) = crate::question::prepare_snapshot_refresh(
                        &self.data_root,
                        session,
                        &transaction,
                    )? {
                        question_refreshes.push(refresh);
                    }
                }
            } else if !retired_question_rows.is_empty()
                && let Some(previous) = &previous
                && let Some(refresh) = crate::question::prepare_task_retirement_snapshot(
                    &self.data_root,
                    session_id,
                    previous.id.as_str(),
                    &retired_question_rows,
                )?
            {
                question_refreshes.push(refresh);
            }
            let interaction_updates =
                if retired_questions.interactions.is_empty() && !consumes_interaction {
                    None
                } else {
                    let retired = retired_questions.interactions.iter().map(String::as_str);
                    let consumed = interaction_question
                        .as_deref()
                        .filter(|_| consumes_interaction);
                    crate::question::prepare_interaction_questions(
                        &self.data_root,
                        session_id,
                        retired.chain(consumed).map(|id| (id, None)),
                    )?
                };
            transaction.commit()?;
            if let Some(interaction_updates) = interaction_updates {
                interaction_updates.publish();
            }
            if let Some(retirement) = question_retirement {
                retirement.publish();
            }
            if let Some(publication) = rollback_publication {
                self.publish_rollback_input_removal(publication.removed_inputs);
                admission.retire_task_notices(publication.retired_notices)?;
            }
            for refresh in question_refreshes {
                refresh.publish();
            }
            if effects.rollback.is_some() {
                self.refresh_admission_membership(session_id)?;
            }
            for exchange in effects.exchange.iter().chain(effects.borrowed_exchange) {
                self.publish_resident_exchange_membership(exchange)?;
            }
            admission.retire_task_question_gates(&retired_question_rows)?;
            admission.publish_task(
                active,
                super::admission::TaskPlanPublication {
                    active: active_plan,
                    committed: &committed_plans,
                    lifecycle: &effects.lifecycle,
                },
                task_payload,
                &effects.event,
                terminal,
            )?;
            if let Some(state) = command_state {
                state.publish();
            }
            Ok(Some(output))
        })();
        for id in claimed {
            let committed = if matches!(&result, Ok(Some(_))) {
                committed_plans
                    .iter()
                    .find(|record| record.id == id)
                    .cloned()
            } else {
                self.event_plan_load(&id)?
            };
            if let Some(committed) = committed {
                match document.filter(|document| document.matches(&committed)) {
                    Some(document) => document.reconcile(&committed)?,
                    None => artifacts.reconcile_plan_artifacts(&committed)?,
                }
            }
        }
        if result.is_ok() {
            for record in &effects.plan {
                if record.state == crate::plan::PlanState::Rejected
                    && let Err(error) = artifacts.authoring_remove(session_id, &record.id)
                {
                    tracing::warn!(target: "forge::plan", session_id, plan_id = %record.id, error = %format!("{error:#}"),
                        "Rejected plan workspace was not removed");
                }
            }
        }
        result
    }
}

fn saved_value_changed<Record: serde::Serialize>(
    previous: Option<&Record>,
    current: &Record,
) -> Result<bool> {
    match previous {
        Some(previous) => Ok(!crate::codec::json_eq(previous, current)?),
        None => Ok(true),
    }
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
    Task::try_from(draft)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn prepared_task_change_commits_and_publishes_without_sql_reads() -> Result<()> {
        use crate::task::{SessionTaskController, TaskChange, TaskStatus};
        use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

        let (_root, mut store, controller) = SessionTaskController::test_goal();
        let previous = controller.current()?.unwrap();
        store.connection.flush_prepared_statement_cache();
        store
            .connection
            .authorizer(Some(|context: AuthContext<'_>| match context.action {
                AuthAction::Select => Authorization::Deny,
                _ => Authorization::Allow,
            }))?;

        let paused =
            controller.change(&mut store, Some(&previous.revision), TaskChange::Pause, 5)?;
        let paused = paused.context("pause must keep the active task")?;
        assert_eq!(paused.status(), TaskStatus::Paused);
        assert_eq!(controller.current()?.unwrap().revision, paused.revision);
        store
            .connection
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        assert_eq!(
            store.load_active_task("session")?.unwrap().revision,
            paused.revision
        );
        Ok(())
    }
    use crate::session::{SessionStore, continuation::ContinuationBudget};

    #[test]
    fn indexed_goal_commit_recovers_the_same_task_and_revokes_old_authority() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut owner = SqliteStore::open(root.path())?;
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
        let mut owner = SqliteStore::open(root.path())?;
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
        let mut store = SqliteStore::open(root.path())?;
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
        {
            assert!(writer.save_session(&stale).is_err());
            owner.save_session(&stale)?;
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
