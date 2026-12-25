//! Record and reuse a plan approval independently of its execution turn.

use crate::history::{ReadStore, TerminalDisposition, TerminalResult, writer::HistoryWriter};
use crate::session::{
    SessionServices,
    ValidatedPlanExecution,
    command::{
        Command,
        CommandError,
        CommandId,
        CommandOutcome,
        PlanExecutionSelection,
        QuestionWorkflow,
        TaskCommand,
        TaskCommandError,
        TaskCommandOutcome,
        ResumeWorkflowRequest,
        WorkflowSelection,
    },
    command_records::CommandState,
    timeline::{SessionEventKind, SessionEventRecord, TimelinePlacement},
};
use crate::task::{Task, WorkflowSnapshot};

use super::{OperationError, now_ms, rejected};

/// Check review answers before requesting plan approval.
pub(super) fn validate_review_answers(
    request: &ResumeWorkflowRequest,
    current: Option<&Task>,
    services: &SessionServices,
) -> Result<(), OperationError> {
    let WorkflowSelection::Questions(selection) = &request.target else {
        return Ok(());
    };
    let QuestionWorkflow::PlanReview(source) = &selection.workflow else {
        return Ok(());
    };
    source.validate_target(current).map_err(rejected)?;
    let store = ReadStore::current(&services.view.data_root)
        .map_err(|error| OperationError::Domain(error.into()))?;
    let plan = store
        .load_plan(source.source().id().as_str())
        .map_err(OperationError::Domain)?
        .ok_or_else(|| rejected(TaskCommandError::PlanMissing))?;
    source.source().validate(&plan).map_err(rejected)?;
    let review = plan.review.ok_or_else(|| rejected(TaskCommandError::Changed))?;
    selection.questions.validate(&review.elicitation).map_err(rejected)
}

/// Get the terminal receipt identity shared by approval and execution.
pub(super) fn receipt_id(command_id: &CommandId) -> String {
    format!("plan_acceptance:{}", command_id.as_str())
}

/// Reuse a prior command result or reconstruct its task selection from the approval receipt.
pub(super) fn committed(
    command_id: &CommandId,
    selection: &PlanExecutionSelection,
    current: Option<&Task>,
    services: &SessionServices,
) -> Result<Option<Result<TaskCommandOutcome, CommandError>>, OperationError> {
    let store = ReadStore::current(&services.view.data_root)
        .map_err(|error| OperationError::Domain(error.into()))?;
    let session_id = services.view.session_id();
    let Some(original) = store
        .committed_plan_acceptance(session_id, selection)
        .map_err(OperationError::Domain)?
    else {
        return Ok(None);
    };
    let record = services.tasks.commands.lookup(&original);
    let outcome = match record.map(|record| record.state) {
        Some(CommandState::Finished { outcome: Ok(CommandOutcome::Task(outcome)), .. }) => Ok(outcome),
        Some(CommandState::Finished { outcome: Ok(_), .. }) => {
            return Err(rejected(TaskCommandError::Changed));
        }
        Some(CommandState::Finished { outcome: Err(error), .. }) => Err(error),
        Some(_) if &original != command_id => {
            return Err(OperationError::StorageUncommitted);
        }
        Some(_) | None => Ok(approved_execution(&store, session_id, &original, selection, current)?),
    };
    Ok(Some(outcome))
}

/// Save approval and its transcript notice before building the execution task.
pub(super) fn record(
    command_id: &CommandId,
    selection: &PlanExecutionSelection,
    validated: &ValidatedPlanExecution,
    placement: Option<TimelinePlacement>,
    services: &SessionServices,
) -> crate::error::Result<()> {
    let mut store = HistoryWriter::lease_for(&services.view.data_root)?;
    let session_id = services.view.session_id();
    let id = receipt_id(command_id);
    let (placement, message) = match placement {
        Some(placement) => (
            Some(placement),
            "Plan review decision recorded. Waiting for the planning exchange to close",
        ),
        None => (
            store.plan_submission_placement(session_id, selection.source())?,
            "Plan approved. Execution is waiting to start",
        ),
    };
    let new_notice = store.terminal_disposition(session_id, &id)?.is_none();
    let exchange = placement.as_ref().and_then(TimelinePlacement::exchange_id).map(str::to_owned);
    let event = placement
        .map(|placement| {
            Ok::<_, crate::error::HarnessError>(SessionEventRecord {
                id: format!("{session_id}:terminal:{id}"),
                session_id: session_id.into(),
                placement,
                created_at_ms: now_ms().map_err(|error| {
                    crate::error::HarnessError::Rejected(error.diagnostic().to_string())
                })?,
                detail: SessionEventKind::TaskAdvancement { message: message.into() },
            })
        })
        .transpose()?;
    store.record_plan_acceptance_request(session_id, &id, selection, validated.request(), event)?;
    drop(store);
    if new_notice {
        services.refresh_task_notices(exchange.into_iter().collect());
    }
    Ok(())
}

/// Preserve a definite failed acceptance instead of leaving its notice waiting.
pub(super) fn reject(
    command_id: &CommandId,
    services: &SessionServices,
    reason: &str,
) -> crate::error::Result<()> {
    let mut store = HistoryWriter::lease_for(&services.view.data_root)?;
    let session_id = services.view.session_id();
    let id = receipt_id(command_id);
    let placement = pending_notice(&store, session_id, &id)?;
    store.reject_terminal_request(session_id, &id, reason)?;
    drop(store);
    let exchange = placement.as_ref().and_then(TimelinePlacement::exchange_id).map(str::to_owned);
    services.refresh_task_notices(exchange.into_iter().collect());
    Ok(())
}

/// Find the notice that will change when a pending terminal receipt settles.
pub(super) fn pending_notice(
    store: &crate::history::HistoryStore,
    session_id: &str,
    receipt: &str,
) -> crate::error::Result<Option<TimelinePlacement>> {
    if matches!(store.terminal_disposition(session_id, receipt)?, Some(TerminalDisposition::Pending)) {
        return store.terminal_request_placement(session_id, receipt);
    }
    Ok(None)
}

/// Withdraw an approval that execution definitively refused.
pub(super) fn withdraw_refused(
    command: &Command,
    failure: &TaskCommandError,
    services: &SessionServices,
) -> Result<(), OperationError> {
    if !matches!(
        failure,
        TaskCommandError::CommandRejected { .. } | TaskCommandError::CommandUnavailable
    ) {
        return Ok(());
    }
    let selection = match command {
        Command::Task(TaskCommand::ExecutePlan(selection)) => Some(selection),
        Command::ContinueWorkflow(request) => request.execution(),
        _ => None,
    };
    let Some(selection) = selection else {
        return Ok(());
    };
    let mut store = HistoryWriter::lease_for(&services.view.data_root)
        .map_err(|error| OperationError::Domain(error.into()))?;
    services.tasks
        .withdraw_refused_acceptance(&mut store, selection.source().id().as_str(), now_ms()?)
        .map_err(OperationError::Domain)?;
    Ok(())
}

fn approved_execution(
    store: &ReadStore,
    session_id: &str,
    original: &CommandId,
    selection: &PlanExecutionSelection,
    current: Option<&Task>,
) -> Result<TaskCommandOutcome, OperationError> {
    let receipt = store
        .terminal_disposition(session_id, &receipt_id(original))
        .map_err(OperationError::Domain)?;
    let Some(TerminalDisposition::Committed {
        result: TerminalResult::ApprovedExecution { execution_task_id, revision, .. },
    }) = receipt else {
        return Err(rejected(TaskCommandError::Changed));
    };
    let task = current.filter(|task| matches!(
        &task.workflow,
        WorkflowSnapshot::Implement { execution }
            if execution.record.plan_id == selection.source().id().as_str()
                && execution_task_id == task.id
                && revision == Some(execution.record.revision)
    )).ok_or_else(|| rejected(TaskCommandError::Changed))?;
    Ok(TaskCommandOutcome::ExecutionUpdated {
        task: task.selection(),
        source: selection.source().clone(),
    })
}
