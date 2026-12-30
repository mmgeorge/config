//! Record and reuse a plan approval independently of its execution turn.

use {
  super::{OperationError, now_ms, refresh_task_notices, rejected},
  crate::{
    history::{
      ApprovedExecution, ReadStore, TerminalDisposition, terminal as terminal_history,
      writer::HistoryWriter,
    },
    session::{
      SessionOutput, ValidatedPlanExecution,
      command::{
        Command, CommandId, PlanExecutionSelection, TaskCommand, TaskCommandError,
        TaskCommandOutcome,
      },
      command_records::{CommandRecords, CommandState},
      tasks::TaskWrite,
      timeline::{SessionEventKind, SessionEventRecord, TimelinePlacement},
      view::SessionView,
    },
    task::Task,
  },
  std::path::Path,
};

/// Find the approval notice affected by committing an execution.
pub(super) fn approval_notice(
  change: &TaskWrite,
  store: &crate::history::HistoryStore,
  session_id: &str,
) -> crate::error::Result<Option<TimelinePlacement>> {
  let TaskWrite::Execution(prepared) = change
  else {
    return Ok(None);
  };
  let Some(receipt) = &prepared.change.records.plan_acceptance
  else {
    return Ok(None);
  };
  pending_notice(store, session_id, receipt)
}

/// Check that the answered review questions are still current before requesting
/// plan approval.
pub(super) fn validate_answers(
  selection: &PlanExecutionSelection,
  data_root: &Path,
) -> Result<(), OperationError> {
  let Some(questions) = selection.questions()
  else {
    return Ok(());
  };
  let store = ReadStore::current(data_root).map_err(OperationError::Domain)?;
  let plan = store
    .load_plan(selection.source().id().as_str())
    .map_err(OperationError::Domain)?
    .ok_or_else(|| rejected(TaskCommandError::PlanMissing))?;
  let review = plan
    .review
    .ok_or_else(|| rejected(TaskCommandError::Changed))?;
  questions.validate(&review.elicitation).map_err(rejected)
}

/// Get the terminal receipt identity shared by approval and execution.
pub(super) fn receipt_id(command_id: &CommandId) -> String {
  format!("plan_acceptance:{}", command_id.as_str())
}

/// Find the implementation that an earlier approval of the same revision
/// started.
///
/// Once that implementation is no longer the current task, the command is a new
/// approval.
pub(super) fn committed(
  command_id: &CommandId,
  selection: &PlanExecutionSelection,
  current: Option<&Task>,
  view: &SessionView,
) -> Result<Option<TaskCommandOutcome>, OperationError> {
  let store = ReadStore::current(&view.data_root).map_err(OperationError::Domain)?;
  let session_id = view.session_id();
  let Some(original) = terminal_history::committed_plan_acceptance(&store, session_id, selection)
    .map_err(OperationError::Domain)?
  else {
    return Ok(None);
  };
  if &original != command_id
    && let Some(record) = view.get::<CommandRecords>().lookup(&original)
    && !matches!(record.state, CommandState::Finished { .. })
  {
    return Err(OperationError::StorageUncommitted);
  }
  let receipt = terminal_history::terminal_disposition(&store, session_id, &receipt_id(&original))
    .map_err(OperationError::Domain)?;
  let Some(TerminalDisposition::Committed {
    result: ApprovedExecution {
      execution_task_id, ..
    },
  }) = receipt
  else {
    return Err(rejected(TaskCommandError::Changed));
  };
  Ok(
    current
      .filter(|task| task.id == execution_task_id)
      .map(|task| TaskCommandOutcome::ExecutionUpdated {
        task: task.selection(),
        source: selection.source().clone(),
      }),
  )
}

/// Save approval and its transcript notice before building the execution task.
pub(super) fn record(
  command_id: &CommandId,
  selection: &PlanExecutionSelection,
  validated: &ValidatedPlanExecution,
  placement: Option<TimelinePlacement>,
  view: &SessionView,
  output: &SessionOutput,
) -> crate::error::Result<()> {
  let mut store = HistoryWriter::lease_for(&view.data_root)?;
  let session_id = view.session_id();
  let id = receipt_id(command_id);
  let (placement, message) = match placement {
    Some(placement) => (
      Some(placement),
      "Plan review decision recorded. Waiting for the planning exchange to close",
    ),
    None => (
      crate::history::plan::plan_submission_placement(&store, session_id, selection.source())?,
      "Plan approved. Execution is waiting to start",
    ),
  };
  let new_notice = terminal_history::terminal_disposition(&store, session_id, &id)?.is_none();
  let exchange = placement
    .as_ref()
    .and_then(TimelinePlacement::exchange_id)
    .map(str::to_owned);
  let event = placement
    .map(|placement| {
      Ok::<_, crate::error::HarnessError>(SessionEventRecord {
        id: format!("{session_id}:terminal:{id}"),
        session_id: session_id.into(),
        placement,
        created_at_ms: now_ms()
          .map_err(|error| crate::error::HarnessError::Rejected(error.diagnostic().to_string()))?,
        detail: SessionEventKind::TaskAdvancement {
          message: message.into(),
        },
      })
    })
    .transpose()?;
  terminal_history::record_plan_acceptance_request(
    &mut store,
    session_id,
    &id,
    selection,
    validated.request(),
    event,
  )?;
  drop(store);
  if new_notice {
    refresh_task_notices(view, output, exchange.into_iter().collect());
  }
  Ok(())
}

/// Preserve a definite failed acceptance instead of leaving its notice waiting.
pub(super) fn reject(
  command_id: &CommandId,
  view: &SessionView,
  output: &SessionOutput,
  reason: &str,
) -> crate::error::Result<()> {
  let mut store = HistoryWriter::lease_for(&view.data_root)?;
  let session_id = view.session_id();
  let id = receipt_id(command_id);
  let placement = pending_notice(&store, session_id, &id)?;
  terminal_history::reject_terminal_request(&mut store, session_id, &id, reason)?;
  drop(store);
  let exchange = placement
    .as_ref()
    .and_then(TimelinePlacement::exchange_id)
    .map(str::to_owned);
  refresh_task_notices(view, output, exchange.into_iter().collect());
  Ok(())
}

/// Find the notice that will change when a pending terminal receipt settles.
fn pending_notice(
  store: &crate::history::HistoryStore,
  session_id: &str,
  receipt: &str,
) -> crate::error::Result<Option<TimelinePlacement>> {
  if matches!(
    terminal_history::terminal_disposition(&store, session_id, receipt)?,
    Some(TerminalDisposition::Pending)
  ) {
    return crate::history::plan::terminal_request_placement(&store, session_id, receipt);
  }
  Ok(None)
}

/// Withdraw an approval that execution definitively refused.
pub(super) fn withdraw_refused(
  command: &Command,
  failure: &TaskCommandError,
  data_root: &Path,
  tasks: &crate::history::live_session::Session,
) -> Result<(), OperationError> {
  if !matches!(
    failure,
    TaskCommandError::CommandRejected { .. } | TaskCommandError::CommandUnavailable
  ) {
    return Ok(());
  }
  let Command::Task(TaskCommand::ExecutePlan(selection)) = command
  else {
    return Ok(());
  };
  let mut store = HistoryWriter::lease_for(data_root).map_err(OperationError::Domain)?;
  tasks
    .withdraw_refused_acceptance(&mut store, selection.source().id().as_str(), now_ms()?)
    .map_err(OperationError::Domain)?;
  Ok(())
}
