use std::borrow::Cow;

use crate::error::{Context, Result, ensure};
use forge_exchange::ExchangeState;
use rusqlite::TransactionBehavior;

use crate::task::{Task, TaskRevision, WorkflowSnapshot};

use super::{HistoryStore, question_cache, session_cache::SessionCache};

/// Records that must become visible in the same commit as the session task mutation.
#[derive(Default)]
pub(crate) struct TaskRecords<'exchange> {
    /// Receipt of the plan approval this commit carries out.
    pub(crate) plan_acceptance: Option<String>,
    /// Answered review questions that must still match `source_plan` before commit.
    pub(crate) answered_questions: Option<crate::task_selection::PlanQuestionSetSelection>,
    /// Replace provider/session identity and exact history atomically with task retirement.
    pub(crate) rollback: Option<Box<super::rollback::PreparedRollback>>,
    /// Saved plan selected by the command and checked again before commit.
    pub(crate) source_plan: Option<crate::task_selection::PlanSelection>,
    pub(crate) plan: Vec<crate::plan::PlanRecord>,
    /// Plan files to replace immediately before the commit, and restore if it fails.
    pub(crate) plan_files: Option<crate::plan::PlanFileWrite>,
    pub(crate) execution: Vec<crate::plan::PlanExecutionRecord>,
    pub(crate) lifecycle: Vec<crate::plan::PlanLifecycleRecord>,
    pub(crate) plan_submission: Option<PlanSubmissionHistory<'exchange>>,
    pub(crate) plan_amendment: Option<PlanAmendmentHistory<'exchange>>,
    pub(crate) implementation_report: Option<ImplementationReportHistory<'exchange>>,
    pub(crate) event: Vec<forge_exchange::timeline::SessionEventRecord>,
    /// Exchange to save if it has finished, borrowed when the live session retains it.
    pub(crate) exchange: Option<Cow<'exchange, forge_exchange::Exchange>>,
    pub(crate) checkpoint: Vec<forge_checkpoint::CheckpointRecord>,
}

/// Retain the checkpoint that closes this exchange.
pub(crate) struct ClosingCheckpoint<'exchange> {
    pub(crate) checkpoint: &'exchange forge_checkpoint::CheckpointRecord,
    pub(crate) previous_before: Option<&'exchange str>,
    pub(crate) previous_after: Option<&'exchange str>,
}

pub(crate) struct ExchangeClose<'exchange> {
    exchange: &'exchange forge_exchange::Exchange,
    checkpoint: Option<ClosingCheckpoint<'exchange>>,
    children: &'exchange [forge_history::exchange::agent::AgentRecord<'exchange>],
}

pub(crate) use forge_history::plan::PlanAmendmentHistory;
pub(crate) use forge_history::plan::PlanSubmissionHistory;

pub(crate) use forge_history::exchange::report::ImplementationReportHistory;

/// Distinguish an exact mutation contract from attribution across a legal phase handoff.
pub(crate) enum TaskFence<'permit> {
    Revision(Option<&'permit TaskRevision>),
    Turn(&'permit crate::task::TaskPermit),
    /// Close the exchange and update the current task in the same transaction.
    Close(ExchangeClose<'permit>),
}

impl<'permit> From<Option<&'permit crate::task::TaskPermit>> for TaskFence<'permit> {
    fn from(permit: Option<&'permit crate::task::TaskPermit>) -> Self {
        permit.map_or(Self::Revision(None), Self::Turn)
    }
}

impl TaskFence<'_> {
    fn validate(&self, active: Option<&Task>) -> Result<()> {
        match self {
            Self::Revision(expected) if active.map(|task| &task.revision) != *expected => {
                Err(crate::task::StaleTaskError.into())
            }
            Self::Turn(permit) => permit.validate_turn(active),
            Self::Revision(_) | Self::Close(_) => Ok(()),
        }
    }
}

impl HistoryStore {
    /// Close an exchange with its closing checkpoint, child agents and task decision in one transaction.
    ///
    /// Return `None` when the task is unchanged or an earlier commit already saved this close.
    pub(crate) fn close_exchange<'exchange>(
        &mut self,
        exchange: &forge_exchange::Exchange,
        checkpoint: Option<ClosingCheckpoint<'_>>,
        children: &[forge_history::exchange::agent::AgentRecord<'_>],
        change: impl FnOnce(
            &mut Option<Task>,
            Option<bool>,
        ) -> Result<(
            Option<forge_exchange::task::TaskKind>,
            TaskRecords<'exchange>,
        )>,
    ) -> Result<Option<forge_exchange::task::TaskKind>> {
        self.verify_committed_exchange(exchange)?;
        let now_ms = exchange
            .completed_at_ms()
            .context("task exchange has no close time")?;

        let workspace_changed = checkpoint.as_ref().map(|_| {
            exchange
                .checkpoint_diff_text
                .as_deref()
                .is_some_and(|diff| !diff.is_empty())
        });
        let close = ExchangeClose {
            exchange,
            checkpoint,
            children,
        };
        let cache = self.session_cache(&exchange.session_id)?;
        let output = cache.with_task_mutation(|| {
            self.write_task(
                &cache,
                &exchange.session_id,
                TaskFence::Close(close),
                now_ms,
                |active| change(active, workspace_changed),
                std::convert::identity,
            )
        })?;
        self.pending_settlements.remove(&exchange.id);
        if matches!(
            exchange.state(),
            ExchangeState::Failed | ExchangeState::Cancelled
        ) && let Some(pending) = super::writer::HistoryWriter::started(&self.data_root)
            .and_then(|writer| writer.pending(&exchange.session_id))
        {
            for id in pending.steering_ids(&exchange.id) {
                pending.remove(&id);
            }
        }
        if output.is_none() {
            // A prior commit can survive a lost acknowledgement. Reload its committed task state.
            self.refresh_session_cache(&exchange.session_id)?;
        }
        self.update_exchange_cache(exchange)?;
        Ok(output.flatten())
    }

    /// Commit a task change while its selected revision remains current.
    pub(crate) fn commit_task_change<Output>(
        &mut self,
        session_id: &str,
        expected: Option<&TaskRevision>,
        now_ms: i64,
        change: impl FnOnce(&mut Option<Task>) -> Result<Output>,
    ) -> Result<Output> {
        self.commit_task(session_id, TaskFence::Revision(expected), now_ms, |task| {
            Ok((change(task)?, TaskRecords::default()))
        })
    }

    /// Commit the task and its related records under the captured task condition.
    pub(crate) fn commit_task<'exchange, Output>(
        &mut self,
        session_id: &str,
        fence: TaskFence<'_>,
        now_ms: i64,
        change: impl FnOnce(&mut Option<Task>) -> Result<(Output, TaskRecords<'exchange>)>,
    ) -> Result<Output> {
        self.commit_task_and_publish(session_id, fence, now_ms, change, std::convert::identity)
    }

    /// Apply a change, then publish its result after the task cache reflects the commit.
    pub(crate) fn commit_task_and_publish<'exchange, Staged, Output>(
        &mut self,
        session_id: &str,
        fence: TaskFence<'_>,
        now_ms: i64,
        change: impl FnOnce(&mut Option<Task>) -> Result<(Staged, TaskRecords<'exchange>)>,
        publish: impl FnOnce(Staged) -> Output,
    ) -> Result<Output> {
        let cache = self.session_cache(session_id)?;
        cache.with_task_mutation(|| {
            self.write_task(&cache, session_id, fence, now_ms, change, publish)
                .map(|output| output.expect("only an exchange close can reuse its result"))
        })
    }

    /// Commit under the task mutation gate. A repeated exchange close may reuse its saved result.
    fn write_task<'exchange, Staged, Output>(
        &mut self,
        cache: &SessionCache,
        session_id: &str,
        fence: TaskFence<'_>,
        now_ms: i64,
        change: impl FnOnce(&mut Option<Task>) -> Result<(Staged, TaskRecords<'exchange>)>,
        publish: impl FnOnce(Staged) -> Output,
    ) -> Result<Option<Output>> {
        if let Some(failure) = self.history_write_failure(session_id) {
            return Err(failure.into());
        }
        let runtime = cache.runtime()?;
        fence.validate(runtime.active_task.as_ref())?;
        let close = match &fence {
            TaskFence::Close(close) => Some(close),
            TaskFence::Revision(_) | TaskFence::Turn(_) => None,
        };
        let mut active = runtime.active_task.clone();
        let (output, mut records) = change(&mut active)?;
        // The cached task keeps the checkpoint until this commit succeeds.
        if let Some(checkpoint) = active
            .as_mut()
            .and_then(|task| task.take_unsaved_checkpoint())
        {
            records.checkpoint.push(checkpoint.as_ref().clone());
        }
        let previous = &runtime.active_task;
        if let Some(rollback) = &records.rollback {
            rollback.validate_lease(self, session_id)?;
        }
        if let Some(task) = &active {
            match &task.workflow {
                WorkflowSnapshot::Goal { .. } => {}
                WorkflowSnapshot::Plan { plan } => {
                    let selected = records
                        .plan
                        .iter()
                        .any(|record| record.id == plan.artifact.id);
                    records.plan.retain(|record| record.id != plan.artifact.id);
                    if selected || runtime.active_plan() != Some(&plan.artifact) {
                        records.plan.push(plan.artifact.clone());
                    }
                }
                WorkflowSnapshot::Implement { execution } => {
                    let selected = records
                        .execution
                        .iter()
                        .any(|record| record.id == execution.record.id);
                    records
                        .execution
                        .retain(|record| record.id != execution.record.id);
                    let predecessor = previous.as_ref().and_then(|task| match &task.workflow {
                        WorkflowSnapshot::Implement { execution } => Some(&execution.record),
                        _ => None,
                    });
                    if selected || predecessor != Some(&execution.record) {
                        records.execution.push(execution.record.clone());
                    }
                }
            }
        }
        let retiring_task = previous.as_ref().filter(|previous| {
            active.as_ref().is_none_or(|task| {
                previous.id != task.id
                    || previous.kind() != task.kind()
                    || previous.entry.as_ref().map(|entry| &entry.id)
                        != task.entry.as_ref().map(|entry| &entry.id)
            })
        });
        // A resume can retire unanswered questions, while committed replies still belong to the task.
        let retiring_inputs = retiring_task
            .filter(|previous| {
                active
                    .as_ref()
                    .is_none_or(|task| task.id != previous.id || task.kind() != previous.kind())
            })
            .and_then(|_| super::writer::HistoryWriter::started(&self.data_root))
            .and_then(|writer| writer.pending(session_id));
        let artifacts = self.plan_files()?;
        let mut committed_plans = Vec::new();
        ensure!(
            records
                .plan
                .iter()
                .all(|record| record.session_id == session_id),
            "plan belongs to another session"
        );
        let plan_files = records.plan_files.take();
        // Hold the plan file lock across the transaction so no other writer changes the files.
        let _plan_files_lock = plan_files.as_ref().map(|files| files.lock()).transpose()?;
        let transaction = self
            .connection
            .transaction_with_behavior(TransactionBehavior::Immediate)?;
        if let Some(close) = close
            && let Err(error) = Self::write_checkpoint_and_exchange(
                &transaction,
                &self.session_caches,
                &self.objects,
                close.exchange,
                close.checkpoint.as_ref(),
                &super::PendingSettlement::payload(
                    self.pending_settlements.get(&close.exchange.id),
                    close.children,
                ),
            )
        {
            // SQLite may already have rolled back after a failed statement.
            let rolled_back = if transaction.is_autocommit() {
                drop(transaction);
                Ok(())
            } else {
                transaction.rollback()
            };
            if let Err(rollback) = rolled_back {
                return Err(forge_history::StorageError::RollbackFailure {
                    rollback,
                    source: Box::new(error.into()),
                }
                .into());
            }
            // A caller that lost the first reply can repeat a close that already committed.
            if forge_history::task::close_retained(&self.connection, close.exchange)? {
                return Ok(None);
            }
            return Err(error);
        }
        let rollback_changes = records
            .rollback
            .as_ref()
            .map(|rollback| {
                let writer = super::writer::HistoryWriter::started(&self.data_root);
                rollback.apply(&transaction, writer.as_ref())
            })
            .transpose()?;
        if let Some(report) = &records.implementation_report {
            super::record_implementation_report(
                &transaction,
                &self.objects,
                session_id,
                report,
                now_ms,
                close.is_some(),
            )?;
        }
        if let Some(exchange) = records.exchange.as_deref() {
            Self::write_task_exchange(
                &transaction,
                &self.session_caches,
                &self.objects,
                session_id,
                exchange,
                &super::PendingSettlement::payload(self.pending_settlements.get(&exchange.id), &[]),
            )?;
        }
        if let Some(selection) = &records.source_plan {
            let source = Self::read_plan(&transaction, &artifacts, selection.id().as_str())?
                .ok_or(crate::task_selection::TaskCommandError::PlanMissing)?;
            selection.validate(&source)?;
            if let Some(questions) = &records.answered_questions {
                let review = source
                    .review
                    .as_ref()
                    .ok_or(crate::task_selection::TaskCommandError::Changed)?;
                questions.validate(&review.elicitation)?;
            }
        }
        for record in &records.plan {
            let lifecycle = records
                .lifecycle
                .iter()
                .filter(|event| event.plan_id == record.id)
                .cloned()
                .collect::<Vec<_>>();
            let saved = match runtime.active_plan().filter(|plan| plan.id == record.id) {
                Some(predecessor) => Self::write_prepared_plan(
                    &transaction,
                    &artifacts,
                    record,
                    &lifecycle,
                    predecessor,
                )?,
                None => Self::write_plan(&transaction, &artifacts, record, &lifecycle)?,
            };
            if let Some(task) = &mut active
                && matches!(&task.workflow, WorkflowSnapshot::Plan { plan } if plan.artifact.id == saved.id)
            {
                task.edit(|draft| {
                    if let WorkflowSnapshot::Plan { plan } = &mut draft.workflow {
                        plan.artifact = saved.clone();
                    }
                    Ok(())
                })?;
            }
            committed_plans.push(saved);
        }
        let plan_record = |id: &str| {
            committed_plans
                .iter()
                .find(|plan| plan.id == id)
                .or_else(|| runtime.active_plan().filter(|plan| plan.id == id))
        };
        for event in records
            .lifecycle
            .iter()
            .filter(|event| !records.plan.iter().any(|record| record.id == event.plan_id))
        {
            ensure!(
                event.session_id == session_id,
                "plan lifecycle belongs to another session"
            );
            Self::append_plan_lifecycle(
                &transaction,
                &artifacts,
                event,
                plan_record(&event.plan_id),
            )?;
        }
        if let Some(submission) = &records.plan_submission {
            ensure!(
                submission.lifecycle.session_id == session_id,
                "plan submission belongs to another session"
            );
            Self::append_plan_submission(
                &transaction,
                &artifacts,
                submission,
                plan_record(&submission.lifecycle.plan_id),
            )?;
        }
        for checkpoint in &records.checkpoint {
            ensure!(
                checkpoint.session_id == session_id,
                "checkpoint belongs to another session"
            );
            super::artifact::checkpoint_put(&transaction, &self.objects, checkpoint)?;
        }
        for record in &records.execution {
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
            forge_history::plan::execution_record::commit(&transaction, record, predecessor)?;
        }
        if let Some(amendment) = &records.plan_amendment {
            let record = records
                .execution
                .iter()
                .find(|record| record.id == amendment.execution_id)
                .context("amendment has no execution in this task commit")?;
            Self::append_plan_amendment(
                &transaction,
                &artifacts,
                record,
                amendment,
                plan_record(&record.plan_id),
            )?;
        }
        for event in &records.event {
            ensure!(
                event.session_id == session_id,
                "task event belongs to another session"
            );
            Self::write_task_notice(&transaction, event)?;
        }
        let mut removed_replies = Vec::new();
        let retired_questions = if let Some(previous) = retiring_task {
            let retired =
                Self::retire_task_questions(&transaction, session_id, previous.id.as_str())?;
            if let Some(pending_inputs) = &retiring_inputs {
                use forge_history::pending_messages::PendingSource;
                for message in pending_inputs.snapshot() {
                    if matches!(&message.source, PendingSource::Question(reply)
                        if reply.task_id.as_deref() == Some(previous.id.as_str()))
                    {
                        removed_replies.push(message.id.clone());
                    }
                }
            }
            retired
        } else {
            Default::default()
        };
        let execution_plan = match active.as_ref().map(|task| &task.workflow) {
            Some(WorkflowSnapshot::Implement { execution }) => {
                let id = &execution.record.plan_id;
                if let Some(saved) = committed_plans.iter().find(|plan| &plan.id == id) {
                    Some(std::sync::Arc::new(saved.clone()))
                } else if let Some(previous) = runtime.retain_execution_plan(id) {
                    Some(previous)
                } else {
                    let plan = Self::read_plan(&transaction, &artifacts, id)?
                        .filter(|plan| plan.session_id == session_id)
                        .context("active task has no owned plan")?;
                    Some(std::sync::Arc::new(plan))
                }
            }
            Some(WorkflowSnapshot::Plan { .. } | WorkflowSnapshot::Goal { .. }) | None => None,
        };
        let task_payload = Self::write_task_row(
            &transaction,
            session_id,
            runtime.task_payload.as_deref(),
            active.as_ref(),
            now_ms,
        )?;
        let mut terminal = None;
        if let Some(id) = records.plan_acceptance.take() {
            let task = active.as_ref().context("plan approval requires a task")?;
            let implements =
                |task: &Task| matches!(&task.workflow, WorkflowSnapshot::Implement { .. });
            let result = super::ApprovedExecution {
                execution_task_id: task.id.clone(),
                execution_started: implements(task)
                    && !previous
                        .as_ref()
                        .is_some_and(|previous| previous.id == task.id && implements(previous)),
            };
            terminal = super::terminal::commit_indexed(
                &transaction,
                session_id,
                super::TerminalCommit { id, result },
            )?;
        }
        let mut question_refreshes = Vec::new();
        if let Some(changes) = &rollback_changes {
            let mut question_sessions: std::collections::BTreeSet<_> = changes
                .question_sessions
                .iter()
                .map(String::as_str)
                .collect();
            if !retired_questions.is_empty() {
                question_sessions.insert(session_id);
            }
            for session in question_sessions {
                if let Some(refresh) = question_cache::prepare_snapshot_refresh(
                    &self.session_caches,
                    session,
                    &transaction,
                )? {
                    question_refreshes.push(refresh);
                }
            }
        } else if !retired_questions.is_empty()
            && let Some(previous) = previous
            && let Some(refresh) = question_cache::prepare_task_retirement_snapshot(
                &self.session_caches,
                session_id,
                previous.id.as_str(),
                &retired_questions,
            )?
        {
            question_refreshes.push(refresh);
        }
        if let Some(files) = &plan_files {
            files.write()?;
        }
        if let Err(error) = transaction.commit() {
            let error = crate::HarnessError::from(error);
            return Err(match &plan_files {
                Some(files) => error.after_cleanup(files.restore()),
                None => error,
            });
        }
        if let Some(pending_inputs) = retiring_inputs {
            for id in removed_replies {
                pending_inputs.remove(&id);
            }
        }
        if let Some(changes) = rollback_changes {
            super::rollback::remove_queued_inputs(changes.removed_inputs);
            cache.retire_task_notices(changes.retired_notices)?;
        }
        for refresh in question_refreshes {
            refresh.publish();
        }
        if records.rollback.is_some() {
            self.refresh_cached_exchanges(session_id)?;
        }
        if let Some(exchange) = records.exchange.as_deref() {
            self.update_exchange_cache(exchange)?;
        }
        cache.retire_task_question_gates(&retired_questions)?;
        cache.update_task(
            active,
            super::session_cache::CommittedPlans {
                execution_plan,
                committed: &committed_plans,
                lifecycle: &records.lifecycle,
            },
            task_payload,
            &records.event,
            terminal,
        )?;
        Ok(Some(publish(output)))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    use crate::task::TurnBudget;

    /// SQLite can refuse a commit after the plan files were replaced. Only a private trigger can
    /// force that ordering, and losing the old files would leave a plan that cannot be opened.
    #[test]
    fn failed_commit_restores_plan_files() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = HistoryStore::open(root.path())?;
        let session = super::super::test::session("session", "workspace");
        store.save_session(&session)?;
        store.lock_session(&session.id, "owner")?;
        let _cache = store.session_cache(&session.id)?;
        let files = crate::plan::PlanFileStore::new(root.path(), root.path())?;
        let document = crate::plan::test_fixture("orchard", "Plant an orchard.");
        files.create_working_document("session", "orchard", &document)?;
        let task = Task::plan(crate::plan::fixture_plan("orchard", "Plant an orchard."), 1)?;
        store.commit_task_change("session", None, 1, |active| {
            *active = Some(task.clone());
            Ok(())
        })?;
        let working = files.plan_dir("session", "orchard").join("working.json");
        let submitted = files.submitted_document_path("session", "orchard", 1);
        let original = std::fs::read(&working)?;
        let submit = |store: &mut HistoryStore, files: crate::plan::PlanFileWrite| {
            let fence = TaskFence::Revision(Some(&task.revision));
            store.commit_task("session", fence, 2, |active| {
                active
                    .as_mut()
                    .context("planning task is missing")?
                    .edit(|draft| {
                        if let WorkflowSnapshot::Plan { plan } = &mut draft.workflow {
                            plan.artifact.model_revision = 1;
                            plan.artifact.document_version = 1;
                            plan.artifact.submitted_version = Some(1);
                        }
                        Ok(())
                    })?;
                let records = TaskRecords {
                    plan_files: Some(files),
                    ..Default::default()
                };
                Ok(((), records))
            })
        };

        store.connection.execute_batch(
            "CREATE TEMP TABLE shelf (id INTEGER PRIMARY KEY);
             CREATE TEMP TABLE book (
                 shelf INTEGER REFERENCES shelf (id) DEFERRABLE INITIALLY DEFERRED
             );
             CREATE TEMP TRIGGER orphan_book AFTER UPDATE ON main.plan
             BEGIN INSERT INTO book VALUES (1); END;",
        )?;
        let revision = files.document_revision("session", "orchard", 1, 1)?;
        assert!(submit(&mut store, revision.files).is_err());
        assert_eq!(std::fs::read(&working)?, original);
        assert!(!submitted.exists());
        assert_eq!(store.load_plan("orchard")?.unwrap().model_revision, 0);

        // A change made after the submission was prepared must survive its commit.
        store
            .connection
            .execute_batch("DROP TRIGGER temp.orphan_book")?;
        let revision = files.document_revision("session", "orchard", 1, 1)?;
        std::fs::write(&working, "newer edit")?;
        let error = submit(&mut store, revision.files).unwrap_err();
        assert!(matches!(
            error.kind(),
            crate::HarnessError::WorkingDocumentChangedError(_)
        ));
        assert_eq!(std::fs::read_to_string(&working)?, "newer edit");
        assert!(!submitted.exists());

        std::fs::write(&working, &original)?;
        let revision = files.document_revision("session", "orchard", 1, 1)?;
        submit(&mut store, revision.files)?;
        assert!(submitted.exists());
        assert_eq!(std::fs::read(&working)?, std::fs::read(&submitted)?);
        assert_eq!(store.load_plan("orchard")?.unwrap().model_revision, 1);
        Ok(())
    }

    #[test]
    fn reopening_pauses_a_goal_without_rewriting_it() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = HistoryStore::open(root.path())?;
        let session = super::super::test::session("session", "workspace");
        store.save_session(&session)?;
        store.lock_session(&session.id, "owner")?;
        let cache = store.session_cache(&session.id)?;
        let goal = Task::goal("Finish one goal".into(), TurnBudget::default(), 1);
        store.commit_task_change(&session.id, None, 1, |active| {
            *active = Some(goal.clone());
            Ok(())
        })?;
        assert_eq!(
            cache.runtime()?.active_task.as_ref().unwrap().revision,
            goal.revision
        );
        drop(cache);
        drop(store);
        let mut store = HistoryStore::open(root.path())?;
        store.lock_session(&session.id, "replacement-owner")?;
        let cache = store.session_cache(&session.id)?;
        let recovered = cache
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
        let stored =
            forge_history::session::task::<crate::task::Task>(&store.connection, &session.id)?
                .context("stored goal was lost")?;
        assert_eq!(stored.revision, goal.revision);
        assert_eq!(stored.status(), crate::task::TaskStatus::Running);
        let stale = store
            .commit_task_change::<()>(&session.id, Some(&goal.revision), 2, |_| {
                crate::error::bail!("stale task passed the revision check")
            })
            .unwrap_err();
        assert!(matches!(
            stale.kind(),
            crate::HarnessError::StaleTaskError(_)
        ));
        store.commit_task_change(&session.id, Some(&recovered.revision), 3, |active| {
            active
                .as_mut()
                .context("missing recovered goal")?
                .resume(None, 3)
        })?;
        let resumed =
            forge_history::session::task::<crate::task::Task>(&store.connection, &session.id)?
                .context("resumed goal was lost")?;
        assert_eq!(resumed.id, recovered.id);
        assert_eq!(resumed.status(), crate::task::TaskStatus::Running);
        Ok(())
    }
}
