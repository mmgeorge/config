use crate::error::{Context, Result, ensure};
use rusqlite::TransactionBehavior;

use crate::task::{Task, TaskRevision, WorkflowSnapshot};

use super::{HistoryStore, question_cache, session_cache::SessionCache};

/// Record an approved plan before its execution task has been resolved.
#[derive(Clone, Debug, serde::Deserialize, serde::Serialize, Eq, PartialEq)]
pub(crate) struct PlanAcceptance {
    pub(crate) approved: bool,
}

/// Records that must become visible in the same commit as the session task mutation.
#[derive(Default)]
pub(crate) struct TaskRecords<'exchange> {
    pub terminal_commit: Option<super::TerminalCommit>,
    /// Revalidate the selected workflow and question revisions in the transaction.
    pub workflow: Option<crate::task_selection::WorkflowSelection>,
    /// Replace provider/session identity and exact history atomically with task retirement.
    pub rollback: Option<Box<super::rollback::PreparedRollback>>,
    /// Record whether this continuation clears its selected exchange's waiting questions.
    pub clears_waiting_questions: bool,
    pub plan_guard: Option<PlanArtifactGuard>,
    /// Saved plan selected by the command and checked again before commit.
    pub source_plan: Option<crate::task_selection::PlanSourceGuard>,
    pub plan: Vec<crate::plan::PlanRecord>,
    pub execution: Vec<crate::plan::PlanExecutionRecord>,
    pub lifecycle: Vec<crate::plan::PlanLifecycleRecord>,
    pub plan_submission: Option<PlanSubmissionHistory<'exchange>>,
    pub plan_amendment: Option<PlanAmendmentHistory<'exchange>>,
    pub implementation_report: Option<ImplementationReportHistory<'exchange>>,
    pub event: Vec<forge_exchange::timeline::SessionEventRecord>,
    pub exchange: Option<Box<forge_exchange::Exchange>>,
    /// Persist an exchange retained by the live session.
    pub borrowed_exchange: Option<&'exchange forge_exchange::Exchange>,
    pub checkpoint: Vec<forge_checkpoint::CheckpointRecord>,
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

pub(crate) use forge_history::plan::{PlanAmendmentHistory, PlanSubmissionHistory};

pub(crate) use forge_history::exchange::report::ImplementationReportHistory;

pub(crate) struct PlanArtifactGuard {
    pub id: String,
    pub document_version: u64,
    pub review_digest: Option<String>,
}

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
    /// Close an exchange and save the caller's task transition under the same mutation gate.
    pub(crate) fn exchange_close_commit<'exchange>(
        &mut self,
        exchange: &forge_exchange::Exchange,
        checkpoint: Option<ClosingCheckpoint<'_>>,
        children: &[forge_history::exchange::agent::AgentRecord<'_>],
        change: impl FnOnce(&mut Option<Task>, Option<bool>)
            -> Result<(Option<forge_exchange::task::TaskKind>, TaskRecords<'exchange>)>,
    ) -> Result<Option<forge_exchange::task::TaskKind>> {
        self.verify_committed_exchange(exchange)?;
        let now_ms = exchange
            .completed_at_ms()
            .context("task exchange has no close time")?;

        let workspace_changed = checkpoint.as_ref().map(|_| {
            exchange.checkpoint_diff_text.as_deref().is_some_and(|diff| !diff.is_empty())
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
                None,
                |active| change(active, workspace_changed),
                std::convert::identity,
            )
        })?;
        self.pending_settlements.remove(&exchange.id);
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

    /// Commit a task and its records while the working document stays fixed.
    pub(crate) fn commit_task_document<'exchange, Output>(
        &mut self,
        session_id: &str,
        permit: &crate::task::TaskPermit,
        now_ms: i64,
        document: crate::plan::WorkingDocumentGuard<'_>,
        change: impl FnOnce(&mut Option<Task>) -> Result<(Output, TaskRecords<'exchange>)>,
    ) -> Result<Output> {
        let cache = self.session_cache(session_id)?;
        cache.with_task_mutation(|| {
            permit.validate(cache.runtime()?.active_task.as_ref())?;
            document.commit(session_id, |document| {
                self.write_task(
                    &cache,
                    session_id,
                    TaskFence::Revision(Some(permit.revision())),
                    now_ms,
                    Some(document),
                    |active| {
                        permit.validate(active.as_ref())?;
                        change(active)
                    },
                    std::convert::identity,
                )
                .map(|output| output.expect("task edits always produce a result"))
            })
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
            self.write_task(&cache, session_id, fence, now_ms, None, change, publish)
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
        document: Option<&crate::plan::WorkingDocumentCommit<'_>>,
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
        let previous = &runtime.active_task;
        if let Some(rollback) = &records.rollback {
            rollback.validate_lease(self, session_id)?;
        }
        let answered_exchange = records.workflow.as_ref()
            .filter(|_| records.clears_waiting_questions)
            .and_then(|target| target.question_exchange())
            .map(|source| source.id.as_str());
        if let Some(id) = answered_exchange {
            ensure!(
                records.exchange.as_deref().is_some_and(|exchange| {
                    exchange.id == id && exchange.session_id == session_id
                        && !exchange.awaiting_input() && exchange.elicitation().is_none()
                }),
                "question answers must clear the selected exchange"
            );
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
        let mut claimed = Vec::new();
        let mut committed_plans = Vec::new();
        let result = (|| -> Result<_> {
            for record in &records.plan {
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
                // A lost response may repeat the exact close. Drop any staged writes.
                if forge_history::task::close_retained(&transaction, close.exchange)
                    .unwrap_or(false)
                {
                    return Ok(None);
                }
                if Self::closing_manifest_unavailable(&error)
                    && !transaction.is_autocommit()
                    && let Err(rollback) = transaction.rollback()
                {
                    return Err(forge_history::StorageError::RollbackFailure {
                        rollback,
                        source: Box::new(error.into()),
                    }
                    .into());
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
            if let Some(guard) = &records.workflow {
                Self::validate_workflow_selection(
                    &transaction,
                    &artifacts,
                    session_id,
                    guard,
                    previous.as_ref(),
                )?;
            }
            if let Some(exchange) = answered_exchange {
                ensure!(
                    super::question::interaction::consume(&transaction, session_id, exchange)?,
                    "interaction question changed before continuation"
                );
            }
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
            for exchange in records.exchange.as_deref().into_iter().chain(records.borrowed_exchange) {
                if answered_exchange == Some(exchange.id.as_str()) {
                    continue;
                }
                Self::write_task_exchange(
                    &transaction,
                    &self.session_caches,
                    &self.objects,
                    session_id,
                    exchange,
                    &super::PendingSettlement::payload(
                        self.pending_settlements.get(&exchange.id),
                        &[],
                    ),
                    now_ms,
                )?;
            }
            if let Some(selection) = &records.source_plan {
                let source =
                    Self::read_plan(&transaction, &artifacts, selection.id().as_str())?
                        .ok_or(crate::task_selection::TaskCommandError::PlanMissing)?;
                selection.validate(&source)?;
            }
            if let Some(guard) = &records.plan_guard {
                let target = Self::read_plan(&transaction, &artifacts, &guard.id)?
                    .filter(|target| target.session_id == session_id)
                    .context("reviewed plan is unavailable")?;
                ensure!(
                    target.document_version == guard.document_version
                        && target.review_digest == guard.review_digest,
                    "reviewed plan changed before task commit"
                );
            }
            for record in &records.plan {
                let lifecycle = records
                    .lifecycle
                    .iter()
                    .filter(|event| event.plan_id == record.id)
                    .cloned()
                    .collect::<Vec<_>>();
                let saved = match runtime
                    .active_plan()
                    .filter(|plan| plan.id == record.id)
                {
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
                Self::save_task_checkpoint(&transaction, &self.objects, checkpoint, now_ms)?;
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
                let retired = Self::retire_task_questions(
                    &transaction,
                    session_id,
                    previous.id.as_str(),
                    now_ms,
                )?;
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
            let task_payload = match Self::write_task_row(
                &transaction,
                session_id,
                runtime.task_payload.as_deref(),
                active.as_ref(),
                now_ms,
            ) {
                Ok(payload) => payload,
                Err(error) if !records.checkpoint.is_empty() && !transaction.is_autocommit() => {
                    if let Err(rollback) = transaction.rollback() {
                        return Err(forge_history::StorageError::RollbackFailure {
                            rollback,
                            source: Box::new(error.into()),
                        }
                        .into());
                    }
                    return Err(crate::HarnessError::TaskProgressRolledBack(Box::new(error)));
                }
                Err(error) => return Err(error),
            };
            let terminal = if let Some(mut receipt) = records.terminal_commit.take() {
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
            let mut question_refreshes = Vec::new();
            if let Some(changes) = &rollback_changes {
                let mut question_sessions: std::collections::BTreeSet<_> = changes
                    .question_sessions
                    .iter()
                    .map(String::as_str)
                    .collect();
                if !retired_questions.exchanges.is_empty() {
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
            } else if !retired_questions.exchanges.is_empty()
                && let Some(previous) = previous
                && let Some(refresh) = question_cache::prepare_task_retirement_snapshot(
                    &self.session_caches,
                    session_id,
                    previous.id.as_str(),
                    &retired_questions.exchanges,
                )?
            {
                question_refreshes.push(refresh);
            }
            let interaction_updates =
                if retired_questions.interactions.is_empty() && answered_exchange.is_none() {
                    None
                } else {
                    let retired = retired_questions.interactions.iter().map(String::as_str);
                    question_cache::prepare_interaction_questions(
                        &self.session_caches,
                        session_id,
                        retired.chain(answered_exchange).map(|id| (id, None)),
                    )?
                };
            transaction.commit()?;
            if let Some(interaction_updates) = interaction_updates {
                interaction_updates.publish();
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
            for exchange in records.exchange.as_deref().into_iter().chain(records.borrowed_exchange) {
                self.update_exchange_cache(exchange)?;
            }
            cache.retire_task_question_gates(&retired_questions.exchanges)?;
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
        })();
        for id in claimed {
            let committed = if matches!(&result, Ok(Some(_))) {
                committed_plans
                    .iter()
                    .find(|record| record.id == id)
                    .cloned()
            } else {
                self.load_plan(&id)?
            };
            if let Some(committed) = committed {
                match document.filter(|document| document.matches(&committed)) {
                    Some(document) => document.reconcile(&committed)?,
                    None => artifacts.reconcile_plan_artifacts(&committed)?,
                }
            }
        }
        if result.is_ok() {
            for record in &records.plan {
                if record.state == crate::plan::PlanState::Rejected {
                    let _ = artifacts.authoring_remove(session_id, &record.id);
                }
            }
        }
        result
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    use crate::task::TurnBudget;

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
        store.record_task_terminal_request(
            &session.id,
            "goal-completion",
            Some(&goal.id),
            &"finish",
            None,
        )?;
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
        assert_eq!(
            recovered.status(),
            crate::task::TaskStatus::Paused
        );
        let stored = store
            .load_active_task(&session.id)?
            .context("stored goal was lost")?;
        assert_eq!(stored.revision, goal.revision);
        assert_eq!(stored.status(), crate::task::TaskStatus::Running);
        assert_eq!(
            store.pending_terminal_requests(&session.id)?,
            vec![("goal-completion".into(), Some(goal.id.as_str().into()))]
        );
        let stale = store
            .commit_task_change::<()>(&session.id, Some(&goal.revision), 2, |_| {
                crate::error::bail!("stale task passed the revision check")
            })
            .unwrap_err();
        assert!(matches!(stale.kind(), crate::HarnessError::StaleTaskError(_)));
        store.commit_task_change(&session.id, Some(&recovered.revision), 3, |active| {
            active.as_mut().context("missing recovered goal")?.resume(None, 3)
        })?;
        let resumed = store
            .load_active_task(&session.id)?
            .context("resumed goal was lost")?;
        assert_eq!(resumed.id, recovered.id);
        assert_eq!(resumed.status(), crate::task::TaskStatus::Running);
        Ok(())
    }
}
