use {
  super::{
    HistoryStore,
    live_session::{CommittedSession, TaskPublication, TaskState},
    pending::{PendingRemoval, PendingSource},
    question_cache,
  },
  crate::{
    error::{Context, Result, ensure},
    task::{Task, TaskRevision, WorkflowSnapshot},
  },
  forge_exchange::ExchangeState,
  rusqlite::TransactionBehavior,
  std::borrow::Cow,
};

/// Records that must become visible in the same commit as the session task
/// mutation.
#[derive(Default)]
pub(crate) struct TaskRecords<'exchange> {
  /// Receipt of the plan approval this commit carries out.
  pub(crate) plan_acceptance: Option<String>,
  /// Answered review questions that must still match `source_plan` before
  /// commit.
  pub(crate) answered_questions: Option<crate::task_selection::PlanQuestionSetSelection>,
  /// Replace provider/session identity and exact history atomically with task
  /// retirement.
  pub(crate) rollback: Option<Box<super::rollback::PreparedRollback>>,
  /// Saved plan selected by the command and checked again before commit.
  pub(crate) source_plan: Option<crate::task_selection::PlanSelection>,
  pub(crate) plan: Vec<crate::plan::PlanRecord>,
  /// Plan files to replace immediately before the commit, and restore if it
  /// fails.
  pub(crate) plan_files: Option<crate::plan::PlanFileWrite>,
  pub(crate) execution: Vec<crate::plan::PlanExecutionRecord>,
  pub(crate) lifecycle: Vec<crate::plan::PlanLifecycleRecord>,
  pub(crate) plan_submission: Option<PlanSubmissionHistory<'exchange>>,
  pub(crate) plan_amendment: Option<PlanAmendmentHistory<'exchange>>,
  pub(crate) implementation_report: Option<ImplementationReportHistory<'exchange>>,
  pub(crate) event: Vec<forge_exchange::timeline::SessionEventRecord>,
  /// Exchange to save if it has finished, borrowed when the live session
  /// retains it.
  pub(crate) exchange: Option<Cow<'exchange, forge_exchange::Exchange>>,
  pub(crate) checkpoint: Vec<forge_checkpoint::CheckpointRecord>,
}

impl TaskRecords<'_> {
  fn is_empty(&self) -> bool {
    let Self {
      plan_acceptance,
      answered_questions,
      rollback,
      source_plan,
      plan,
      plan_files,
      execution,
      lifecycle,
      plan_submission,
      plan_amendment,
      implementation_report,
      event,
      exchange,
      checkpoint,
    } = self;
    plan_acceptance.is_none()
      && answered_questions.is_none()
      && rollback.is_none()
      && source_plan.is_none()
      && plan.is_empty()
      && plan_files.is_none()
      && execution.is_empty()
      && lifecycle.is_empty()
      && plan_submission.is_none()
      && plan_amendment.is_none()
      && implementation_report.is_none()
      && event.is_empty()
      && exchange.is_none()
      && checkpoint.is_empty()
  }

  fn include_task_artifacts(&mut self, active: &mut Option<Task>, previous: &TaskState) {
    let Some(task) = active else {
      return;
    };
    // Retain the live task's unsaved checkpoint until the commit succeeds.
    if let Some(checkpoint) = task.take_unsaved_checkpoint() {
      self.checkpoint.push(checkpoint.as_ref().clone());
    }
    match &task.workflow {
      WorkflowSnapshot::Goal { .. } => {},
      WorkflowSnapshot::Plan { plan } => {
        let count = self.plan.len();
        self.plan.retain(|record| record.id != plan.artifact.id);
        if count != self.plan.len() || previous.active_plan() != Some(&plan.artifact) {
          self.plan.push(plan.artifact.clone());
        }
      },
      WorkflowSnapshot::Implement { execution } => {
        let count = self.execution.len();
        self.execution.retain(|record| record.id != execution.record.id);
        let predecessor = previous.task.as_ref().and_then(|task| match &task.workflow {
          WorkflowSnapshot::Implement { execution } => Some(&execution.record),
          _ => None,
        });
        if count != self.execution.len() || predecessor != Some(&execution.record) {
          self.execution.push(execution.record.clone());
        }
      },
    }
  }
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

pub(crate) use forge_history::{
  exchange::report::ImplementationReportHistory,
  plan::{PlanAmendmentHistory, PlanSubmissionHistory},
};

/// Distinguish an exact mutation contract from attribution across a legal phase
/// handoff.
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
      },
      Self::Turn(permit) => permit.validate_turn(active),
      Self::Revision(_) | Self::Close(_) => Ok(()),
    }
  }
}

/// Close an exchange with its closing checkpoint, child agents and task
/// decision in one transaction.
///
/// Return `None` when the task is unchanged or an earlier commit already saved
/// this close.
pub(crate) fn close_exchange<'exchange>(
  store: &mut HistoryStore,
  exchange: &forge_exchange::Exchange,
  checkpoint: Option<ClosingCheckpoint<'_>>,
  children: &[forge_history::exchange::agent::AgentRecord<'_>],
  change: impl FnOnce(
    &mut Option<Task>,
    Option<bool>,
  ) -> Result<(Option<forge_exchange::task::TaskKind>, TaskRecords<'exchange>)>,
) -> Result<Option<forge_exchange::task::TaskKind>> {
  store.verify_committed_exchange(exchange)?;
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
  let session = store.live_session(&exchange.session_id)?;
  let output = session.with_task_mutation(|| {
    let output = write_task(
      &session,
      store,
      TaskFence::Close(close),
      now_ms,
      |active| change(active, workspace_changed),
      std::convert::identity,
    )?;
    store.pending_settlements.remove(&exchange.id);
    if matches!(exchange.state(), ExchangeState::Failed | ExchangeState::Cancelled)
      && let Some(pending) = store.root.started()
        .and_then(|writer| writer.pending(&exchange.session_id))
    {
      for id in pending.steering_ids(&exchange.id) {
        pending.remove(&id, PendingRemoval::Input);
      }
    }
    if output.is_none() {
      // A completed close may have lost its acknowledgement. Keep the reload
      // ordered with other task mutations.
      session.refresh(store, false)?;
    }
    session.update_exchange(exchange)?;
    Ok(output)
  })?;
  Ok(output.flatten())
}

/// Commit under the task mutation gate. A repeated exchange close may reuse its
/// saved result.
pub(super) fn write_task<'exchange, Staged, Output>(
  session: &CommittedSession,
  store: &mut HistoryStore,
  fence: TaskFence<'_>,
  now_ms: i64,
  change: impl FnOnce(&mut Option<Task>) -> Result<(Staged, TaskRecords<'exchange>)>,
  publish: impl FnOnce(Staged) -> Output,
) -> Result<Option<Output>> {
  let session_id = session.session_id();
  if let Some(failure) = store.history_write_failure(session_id) {
    return Err(failure.into());
  }
  let runtime = session.task_state()?;
  fence.validate(runtime.task.as_ref())?;
  let close = match &fence {
    TaskFence::Close(close) => Some(close),
    TaskFence::Revision(_) | TaskFence::Turn(_) => None,
  };
  let mut active = runtime.task.clone();
  let (output, mut records) = change(&mut active)?;
  records.include_task_artifacts(&mut active, &runtime);
  let previous = &runtime.task;
  let retiring_task = previous.as_ref().filter(|previous| {
    active.as_ref().is_none_or(|task| {
      previous.id != task.id
        || previous.kind() != task.kind()
        || previous.entry.as_ref().map(|entry| &entry.id)
          != task.entry.as_ref().map(|entry| &entry.id)
    })
  });
  if close.is_none() && retiring_task.is_none() && records.is_empty() {
    // An unchanged restored task can still differ from its persisted payload.
    // Only an actual task change should write the pause back.
    if unchanged_task(previous.as_ref(), active.as_ref()) {
      return Ok(Some(publish(output)));
    }
    let plan_id = match active.as_ref().map(|task| &task.workflow) {
      Some(WorkflowSnapshot::Implement { execution }) => Some(&execution.record.plan_id),
      _ => None,
    };
    let execution_plan = plan_id.and_then(|id| runtime.retain_execution_plan(id));
    if plan_id.is_none() || execution_plan.is_some() {
      let payload = super::plan::write_task_row(
        &store.connection,
        session_id,
        runtime.task_payload.as_deref(),
        active.as_ref(),
        now_ms,
      )?;
      session.publish_task(TaskPublication {
        active,
        payload,
        execution_plan,
        ..Default::default()
      })?;
      return Ok(Some(publish(output)));
    }
  }
  if let Some(rollback) = &records.rollback {
    rollback.validate_lease(store, session_id)?;
  }
  // A resume can retire unanswered questions, while committed replies still
  // belong to the task.
  let retiring_inputs = retiring_task
    .filter(|previous| {
      active
        .as_ref()
        .is_none_or(|task| task.id != previous.id || task.kind() != previous.kind())
    })
    .and_then(|_| store.root.started())
    .and_then(|writer| writer.pending(session_id));
  let roots = &store.plan_roots;
  let mut committed_plans = Vec::new();
  ensure!(
    records
      .plan
      .iter()
      .all(|record| record.session_id == session_id),
    "plan belongs to another session"
  );
  let plan_files = records.plan_files.take();
  // Hold the plan file lock across the transaction so no other writer changes
  // the files.
  let _plan_files_lock = plan_files.as_ref().map(|files| files.lock()).transpose()?;
  let transaction = store
    .connection
    .transaction_with_behavior(TransactionBehavior::Immediate)?;
  if let Some(close) = close
    && let Err(error) = super::exchange_close::write_checkpoint_and_exchange(
      &transaction,
      &store.root,
      &store.objects,
      close.exchange,
      close.checkpoint.as_ref(),
      &super::PendingSettlement::payload(
        store.pending_settlements.get(&close.exchange.id),
        close.children,
      ),
    )
  {
    // SQLite may already have rolled back after a failed statement.
    let rolled_back = if transaction.is_autocommit() {
      drop(transaction);
      Ok(())
    }
    else {
      transaction.rollback()
    };
    if let Err(rollback) = rolled_back {
      return Err(
        forge_history::StorageError::RollbackFailure {
          rollback,
          source: Box::new(error.into()),
        }
        .into(),
      );
    }
    // A caller that lost the first reply can repeat a close that already
    // committed.
    if forge_history::task::close_retained(&store.connection, close.exchange)? {
      return Ok(None);
    }
    return Err(error);
  }
  let rollback_changes = records
    .rollback
    .as_ref()
    .map(|rollback| {
      let writer = store.root.started();
      rollback.apply(&transaction, writer.as_ref())
    })
    .transpose()?;
  if let Some(report) = &records.implementation_report {
    super::record_implementation_report(
      &transaction,
      &store.objects,
      session_id,
      report,
      now_ms,
      close.is_some(),
    )?;
  }
  if let Some(exchange) = records.exchange.as_deref() {
    super::exchange::writes::write_task_exchange(
      &transaction,
      &store.root,
      &store.objects,
      session_id,
      exchange,
      &super::PendingSettlement::payload(store.pending_settlements.get(&exchange.id), &[]),
    )?;
  }
  if let Some(selection) = &records.source_plan {
    let source = super::plan::read_plan(&transaction, roots, selection.id().as_str())?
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
      Some(predecessor) => {
        super::plan::write_prepared_plan(&transaction, roots, record, &lifecycle, predecessor)?
      },
      None => super::plan::write_plan(&transaction, roots, record, &lifecycle)?,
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
    ensure!(event.session_id == session_id, "plan lifecycle belongs to another session");
    super::plan::append_plan_lifecycle(
      &transaction,
      roots,
      event,
      plan_record(&event.plan_id),
    )?;
  }
  if let Some(submission) = &records.plan_submission {
    ensure!(
      submission.lifecycle.session_id == session_id,
      "plan submission belongs to another session"
    );
    super::plan::append_plan_submission(
      &transaction,
      roots,
      submission,
      plan_record(&submission.lifecycle.plan_id),
    )?;
  }
  for checkpoint in &records.checkpoint {
    ensure!(checkpoint.session_id == session_id, "checkpoint belongs to another session");
    super::artifact::checkpoint_put(&transaction, &store.objects, checkpoint)?;
  }
  for record in &records.execution {
    ensure!(record.session_id == session_id, "execution belongs to another session");
    let predecessor = previous.as_ref().and_then(|task| match &task.workflow {
      crate::task::WorkflowSnapshot::Implement { execution }
        if execution.record.id == record.id =>
      {
        Some(&execution.record)
      },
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
    super::plan::append_plan_amendment(
      &transaction,
      roots,
      record,
      amendment,
      plan_record(&record.plan_id),
    )?;
  }
  for event in &records.event {
    ensure!(event.session_id == session_id, "task event belongs to another session");
    super::plan::write_task_notice(&transaction, event)?;
  }
  let mut removed_replies = Vec::new();
  let retired_questions = if let Some(previous) = retiring_task {
    let retired =
      super::plan::retire_task_questions(&transaction, session_id, previous.id.as_str())?;
    if let Some(pending_inputs) = &retiring_inputs {
      for message in pending_inputs.snapshot(|message| matches!(message.source, PendingSource::Question(_))) {
        if matches!(&message.source, PendingSource::Question(reply)
                    if reply.task_id.as_deref() == Some(previous.id.as_str()))
        {
          removed_replies.push(message.id.clone());
        }
      }
    }
    retired
  }
  else {
    Default::default()
  };
  let execution_plan = match active.as_ref().map(|task| &task.workflow) {
    Some(WorkflowSnapshot::Implement { execution }) => {
      let id = &execution.record.plan_id;
      if let Some(saved) = committed_plans.iter().find(|plan| &plan.id == id) {
        Some(std::sync::Arc::new(saved.clone()))
      }
      else if let Some(previous) = runtime.retain_execution_plan(id) {
        Some(previous)
      }
      else {
        let plan = super::plan::read_plan(&transaction, roots, id)?
          .filter(|plan| plan.session_id == session_id)
          .context("active task has no owned plan")?;
        Some(std::sync::Arc::new(plan))
      }
    },
    Some(WorkflowSnapshot::Plan { .. } | WorkflowSnapshot::Goal { .. }) | None => None,
  };
  let task_payload = super::plan::write_task_row(
    &transaction,
    session_id,
    runtime.task_payload.as_deref(),
    active.as_ref(),
    now_ms,
  )?;
  let mut terminal = None;
  if let Some(id) = records.plan_acceptance.take() {
    let task = active.as_ref().context("plan approval requires a task")?;
    let implements = |task: &Task| matches!(&task.workflow, WorkflowSnapshot::Implement { .. });
    let result = super::ApprovedExecution {
      execution_task_id: task.id.clone(),
      execution_started: implements(task)
        && !previous
          .as_ref()
          .is_some_and(|previous| previous.id == task.id && implements(previous)),
    };
    terminal = super::terminal::commit_indexed(&transaction, session_id, super::TerminalCommit {
      id,
      result,
    })?;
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
      if let Some(refresh) =
        question_cache::prepare_snapshot_refresh(&store.root, session, &transaction)?
      {
        question_refreshes.push(refresh);
      }
    }
  }
  else if !retired_questions.is_empty()
    && let Some(previous) = previous
    && let Some(refresh) = question_cache::prepare_task_retirement_snapshot(
      &store.root,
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
      pending_inputs.remove(&id, PendingRemoval::Input);
    }
  }
  let (retired_exchanges, retired_notices) = if let Some(changes) = rollback_changes {
    super::rollback::remove_queued_inputs(changes.removed_inputs);
    (changes.retired_exchanges, changes.retired_notices)
  }
  else {
    (Vec::new(), Vec::new())
  };
  for refresh in question_refreshes {
    refresh.publish();
  }
  if let Some(exchange) = records.exchange.as_deref() {
    session.update_exchange(exchange)?;
  }
  session.publish_task(TaskPublication {
    active,
    payload: task_payload,
    execution_plan,
    plans: &committed_plans,
    lifecycle: &records.lifecycle,
    notices: &records.event,
    terminal,
    retired_questions,
    retired_exchanges,
    retired_notices,
  })?;
  Ok(Some(publish(output)))
}

fn unchanged_task(previous: Option<&Task>, active: Option<&Task>) -> bool {
  match (previous, active) {
    (None, None) => true,
    (Some(previous), Some(active)) => std::ptr::eq(&**previous, &**active),
    _ => false,
  }
}

#[cfg(test)]
mod tests {
  use {super::*, crate::task::TurnBudget};

  /// SQLite can refuse a commit after the plan files were replaced. Only a
  /// private trigger can force that ordering, and losing the old files would
  /// leave a plan that cannot be opened.
  #[test]
  fn failed_commit_restores_plan_files() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = HistoryStore::open(root.path())?;
    let session = super::super::test::session("session", "workspace");
    store.save_session(&session)?;
    store.lock_session(&session.details.id, "owner")?;
    let live = store.live_session(&session.details.id)?;
    let files = crate::plan::PlanFileStore::new(root.path(), root.path())?;
    let document = crate::plan::test_fixture("orchard", "Plant an orchard.");
    files.create_working_document("session", "orchard", &document)?;
    let task = Task::plan(crate::plan::fixture_plan("orchard", "Plant an orchard."), 1)?;
    live.commit_task(&mut store, TaskFence::Revision(None), 1, |active| {
      *active = Some(task.clone());
      Ok(((), TaskRecords::default()))
    })?;
    let working = files.plan_dir("session", "orchard").join("working.json");
    let submitted = files.submitted_document_path("session", "orchard", 1);
    let original = std::fs::read(&working)?;
    let submit = |store: &mut HistoryStore, files: crate::plan::PlanFileWrite| {
      let fence = TaskFence::Revision(Some(&task.revision));
      live.commit_task(store, fence, 2, |active| {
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
    assert!(matches!(error.kind(), crate::HarnessError::WorkingDocumentChangedError(_)));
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
    store.lock_session(&session.details.id, "owner")?;
    let live = store.live_session(&session.details.id)?;
    let goal = Task::goal("Finish one goal".into(), TurnBudget::default(), 1);
    live.commit_task(&mut store, TaskFence::Revision(None), 1, |active| {
      *active = Some(goal.clone());
      Ok(((), TaskRecords::default()))
    })?;
    assert_eq!(live.task_state()?.task.as_ref().unwrap().revision, goal.revision);
    drop(live);
    drop(store);
    let mut store = HistoryStore::open(root.path())?;
    store.lock_session(&session.details.id, "replacement-owner")?;
    let live = store.live_session(&session.details.id)?;
    let recovered = live
      .task_state()?
      .task
      .clone()
      .context("committed goal was lost")?;
    assert_eq!(recovered.id, goal.id);
    assert_eq!(
      recovered.entry.as_ref().map(|entry| &entry.id),
      goal.entry.as_ref().map(|entry| &entry.id)
    );
    assert_ne!(recovered.revision, goal.revision);
    assert_eq!(recovered.status(), crate::task::TaskStatus::Paused);
    live.commit_task(&mut store, TaskFence::Revision(Some(&recovered.revision)), 2, |_| {
      Ok(((), TaskRecords::default()))
    })?;
    let stored = forge_history::session::task::<crate::task::Task>(&store.connection, &session.details.id)?
      .context("stored goal was lost")?;
    assert_eq!(stored.revision, goal.revision);
    assert_eq!(stored.status(), crate::task::TaskStatus::Running);
    let stale = live
      .commit_task::<()>(&mut store, TaskFence::Revision(Some(&goal.revision)), 2, |_| {
        crate::error::bail!("stale task passed the revision check")
      })
      .unwrap_err();
    assert!(matches!(stale.kind(), crate::HarnessError::StaleTaskError(_)));
    live.commit_task(&mut store, TaskFence::Revision(Some(&recovered.revision)), 3, |active| {
      active
        .as_mut()
        .context("missing recovered goal")?
        .resume(None, 3)?;
      Ok(((), TaskRecords::default()))
    })?;
    let resumed =
      forge_history::session::task::<crate::task::Task>(&store.connection, &session.details.id)?
        .context("resumed goal was lost")?;
    assert_eq!(resumed.id, recovered.id);
    assert_eq!(resumed.status(), crate::task::TaskStatus::Running);
    assert!(!store.plan_roots.state.join("plans").exists());
    Ok(())
  }

  /// Reject a callback captured before task removal even if the same task is
  /// installed again with the same revision. Provider callbacks cannot arrange
  /// that exact sequence through task commands.
  #[test]
  fn task_removal_retires_callback_generation() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = HistoryStore::open(root.path())?;
    let session = super::super::test::session("catalog", "workspace");
    store.save_session(&session)?;
    store.lock_session(&session.details.id, "owner")?;
    let live = store.live_session(&session.details.id)?;
    let goal = Task::goal("Catalog the seeds.".into(), TurnBudget::default(), 1);
    live.commit_task(&mut store, TaskFence::Revision(None), 1, |active| {
      *active = Some(goal.clone());
      Ok(((), TaskRecords::default()))
    })?;
    let (previous, _) = live.callback_snapshot()?;
    live.commit_task(&mut store, TaskFence::Revision(Some(&goal.revision)), 2, |active| {
      *active = None;
      Ok(((), TaskRecords::default()))
    })?;
    let (removed, _) = live.callback_snapshot()?;
    live.commit_task(&mut store, TaskFence::Revision(None), 3, |active| {
      *active = Some(goal.clone());
      Ok(((), TaskRecords::default()))
    })?;
    let (current, _) = live.callback_snapshot()?;
    assert!(previous < removed && removed < current);
    let permit = goal.permit();
    assert!(matches!(
      live.with_task_callback(previous, Some(&permit), || Ok(())).unwrap_err().kind(),
      crate::HarnessError::StaleTaskError(_)
    ));
    live.with_task_callback(current, Some(&permit), || Ok(()))?;
    Ok(())
  }
}
