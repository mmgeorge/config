use crate::error::{Context, Result, ensure};
use rusqlite::TransactionBehavior;

use crate::task::{Task, TaskRevision, WorkflowSnapshot};

use super::SqliteStore;
use super::admission::{RuntimeSnapshot, SessionAdmission};

/// Record an approved plan before its execution task has been resolved.
#[derive(Clone, Debug, serde::Deserialize, serde::Serialize, Eq, PartialEq)]
pub(crate) struct PlanAcceptance {
    pub(crate) approved: bool,
}

/// Keep the proposed task and its effects tied to the snapshot the mutation validated.
struct PreparedTaskMutation<'exchange> {
    runtime: std::sync::Arc<RuntimeSnapshot>,
    active: Option<Task>,
    effects: TaskEffects<'exchange>,
}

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
    observed_children: &'exchange [super::SettledObservedChild<'exchange>],
}

pub(crate) use forge_harness_storage::plan::{PlanAmendmentHistory, PlanSubmissionHistory};

pub(crate) use forge_harness_storage::exchange::report::ImplementationReportHistory;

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
        self.exchange_close_commit_with_children(exchange, checkpoint, approval, phase, &[])
    }

    /// Commit the pending task decision together with this exact foreground close and observed children.
    pub(crate) fn exchange_close_commit_with_children(
        &mut self,
        exchange: &crate::exchange::Exchange,
        checkpoint: Option<ForegroundCloseCheckpoint<'_>>,
        approval: Option<crate::task::ApprovedPlanClose>,
        phase: Option<&crate::task::PreparedPhaseClose>,
        observed_children: &[super::SettledObservedChild<'_>],
    ) -> Result<Option<crate::task::TaskKind>> {
        self.verify_committed_exchange(exchange)?;
        let now_ms = exchange
            .completed_at_ms()
            .context("task exchange has no close time")?;

        let close = ForegroundClose {
            exchange,
            checkpoint,
            observed_children,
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
        self.clear_deferred_settlement(&exchange.id);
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
        forge_harness_storage::task::continuation_source_complete(
            &self.connection,
            session_id,
            turn,
        )
        .map_err(crate::HarnessError::from)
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
        if let Some(failure) = self.history_write_failure(session_id) {
            return Err(failure.into());
        }
        let admission = self.session_admission(session_id)?;
        let runtime = admission.runtime()?;
        fence.validate(runtime.active_task.as_ref())?;
        let mut active = runtime.active_task.clone();
        let (output, effects) = change(&mut active)?;
        let mutation = PreparedTaskMutation {
            runtime,
            active,
            effects,
        };
        let committed =
            self.commit_event_task_effects(session_id, now_ms, document, &admission, mutation)?;
        Ok(committed.map(|()| output))
    }

    /// Persist and publish under the caller's mutation gate. A replayed close has no new result.
    fn commit_event_task_effects(
        &mut self,
        session_id: &str,
        now_ms: i64,
        document: Option<&crate::plan::WorkingDocumentCommit<'_>>,
        admission: &SessionAdmission,
        mutation: PreparedTaskMutation<'_>,
    ) -> Result<Option<()>> {
        let PreparedTaskMutation {
            runtime,
            mut active,
            mut effects,
        } = mutation;
        let previous = &runtime.active_task;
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
                    if selected || runtime.active_plan.as_deref() != Some(&plan.artifact) {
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
                    if selected || predecessor != Some(&execution.record) {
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
                    &self.data_root,
                    &self.objects,
                    close.exchange,
                    close.checkpoint.as_ref(),
                    &super::event_store::SettlementPayload {
                        observed_children: close.observed_children,
                        deferred_steers: self
                            .deferred_steers
                            .get(&close.exchange.id)
                            .map(Vec::as_slice)
                            .unwrap_or(&[]),
                        restarted_compaction_at: self
                            .restarted_compactions
                            .get(&close.exchange.id)
                            .copied(),
                        diff_revisions: self
                            .deferred_diff_revisions
                            .get(&close.exchange.id)
                            .map(|(stream, revisions)| (stream.as_str(), revisions)),
                    },
                )
            {
                // A lost response may repeat the exact close. Drop any staged writes.
                if forge_harness_storage::task::close_retained(&transaction, close.exchange)
                    .unwrap_or(false)
                {
                    return Ok(None);
                }
                if Self::closing_manifest_unavailable(&error)
                    && !transaction.is_autocommit()
                    && let Err(rollback) = transaction.rollback()
                {
                    return Err(forge_harness_storage::StorageError::RollbackFailure {
                        rollback,
                        source: Box::new(error.into()),
                    }
                    .into());
                }
                return Err(error);
            }
            let rollback_publication = effects
                .rollback
                .as_ref()
                .map(|rollback| {
                    let writer = super::writer::HistoryWriter::started(&self.data_root);
                    rollback.apply(&transaction, writer.as_ref())
                })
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
                Self::write_event_task_exchange(
                    &transaction,
                    &self.data_root,
                    &self.objects,
                    session_id,
                    exchange,
                    &super::event_store::SettlementPayload {
                        observed_children: &[],
                        deferred_steers: self
                            .deferred_steers
                            .get(&exchange.id)
                            .map(Vec::as_slice)
                            .unwrap_or(&[]),
                        restarted_compaction_at: self
                            .restarted_compactions
                            .get(&exchange.id)
                            .copied(),
                        diff_revisions: self
                            .deferred_diff_revisions
                            .get(&exchange.id)
                            .map(|(stream, revisions)| (stream.as_str(), revisions)),
                    },
                    now_ms,
                )?;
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
                forge_harness_storage::plan::execution_record::commit(
                    &transaction,
                    record,
                    predecessor,
                )?;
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
            let task_payload = match Self::event_task_commit(
                &transaction,
                session_id,
                runtime.task_payload.as_deref(),
                active.as_ref(),
                now_ms,
            ) {
                Ok(payload) => payload,
                Err(error) if !effects.checkpoint.is_empty() && !transaction.is_autocommit() => {
                    if let Err(rollback) = transaction.rollback() {
                        return Err(forge_harness_storage::StorageError::RollbackFailure {
                            rollback,
                            source: Box::new(error.into()),
                        }
                        .into());
                    }
                    return Err(crate::HarnessError::TaskProgressRolledBack(Box::new(error)));
                }
                Err(error) => return Err(error),
            };
            let terminal = if let Some(mut receipt) = effects.terminal_commit.take() {
                if receipt.id.starts_with("plan_acceptance:")
                    && let Some(task) = &active
                {
                    let executing = task.kind() == crate::task::TaskKind::Implement
                        && !previous.as_ref().is_some_and(|previous| {
                            previous.id == task.id
                                && previous.kind() == crate::task::TaskKind::Implement
                        });
                    let super::TerminalResult::PlanAcceptance(acceptance) = receipt.result else {
                        crate::error::bail!("expected a plan acceptance receipt");
                    };
                    receipt.result = super::TerminalResult::ApprovedExecution {
                        approved: acceptance.approved,
                        execution_task_id: task.id.clone(),
                        execution_started: executing,
                        revision: None,
                    };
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
                && let Some(previous) = previous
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
            Ok(Some(()))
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
                if record.state == crate::plan::PlanState::Rejected {
                    let _ = artifacts.authoring_remove(session_id, &record.id);
                }
            }
        }
        result
    }
}

/// Keep a detached task paused in memory until the current owner acts on it.
pub(super) fn pause_detached_task(active: &mut Task) -> Result<()> {
    let mut draft = active.draft();
    match &mut draft.workflow {
        WorkflowSnapshot::Goal { goal } if goal.state == crate::goal::GoalState::Active => {
            goal.state = crate::goal::GoalState::Paused;
        }
        WorkflowSnapshot::Plan { plan }
            if !plan.paused
                && !matches!(
                    plan.artifact.state,
                    crate::plan::PlanState::AwaitingReview
                        | crate::plan::PlanState::Accepted
                        | crate::plan::PlanState::Cancelled
                        | crate::plan::PlanState::Rejected
                ) =>
        {
            plan.paused = true;
        }
        WorkflowSnapshot::Implement { execution }
            if execution.record.state == crate::plan::PlanExecutionState::Active =>
        {
            execution.record.state = crate::plan::PlanExecutionState::Paused;
            execution.record.generation += 1;
        }
        _ => return Ok(()),
    }
    draft.renew(draft.updated_at_ms);
    *active = Task::try_from(draft)?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    use crate::session::{SessionStore, continuation::ContinuationBudget};

    #[test]
    fn replacement_owner_projects_a_paused_goal_without_rewriting_it() -> Result<()> {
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
        let admission = owner.session_admission(&session.id)?;
        let recovered = admission
            .runtime()?
            .active_task
            .clone()
            .context("committed goal was lost")?;
        assert_eq!(recovered.id, goal.id);
        assert_eq!(
            recovered.entry.as_ref().map(|entry| &entry.id),
            goal.entry.as_ref().map(|entry| &entry.id)
        );
        assert_ne!(recovered.revision, goal.revision);
        assert_eq!(recovered.status(), crate::task::TaskStatus::Paused);
        let stored = owner
            .load_active_task(&session.id)?
            .context("stored goal was lost")?;
        assert_eq!(stored.revision, goal.revision);
        assert_eq!(stored.status(), crate::task::TaskStatus::Running);
        assert_eq!(
            owner.pending_terminal_requests(&session.id)?,
            vec![("goal-completion".into(), Some(goal.id.as_str().into()))]
        );
        let stale = owner
            .commit_task_change::<()>(&session.id, Some(&goal.revision), 2, |_| {
                crate::error::bail!("stale task passed the authority fence")
            })
            .unwrap_err();
        assert!(matches!(stale.kind(), crate::HarnessError::StaleTask(_)));
        let controller = crate::task::SessionTaskController::new(admission)?;
        controller.change(
            &mut owner,
            Some(&recovered.revision),
            crate::task::TaskChange::Resume,
            3,
        )?;
        let resumed = owner
            .load_active_task(&session.id)?
            .context("resumed goal was lost")?;
        assert_eq!(resumed.id, recovered.id);
        assert_eq!(resumed.status(), crate::task::TaskStatus::Running);
        Ok(())
    }
}
