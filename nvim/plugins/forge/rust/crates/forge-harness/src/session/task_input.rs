//! Select pending task work from committed task state at the exchange boundary.

use super::services::ExecutionServices;
use crate::session::input::{ScheduleError, questions_block_task_work};

impl From<ScheduleError> for crate::error::HarnessError {
    fn from(error: ScheduleError) -> Self {
        Self::External(Box::new(error))
    }
}
use crate::session::input::{InputIntent, InputMessage, InputPurpose, InputSnapshot, InputUpdate};
use crate::session::tasks::{Task, TaskInputDelivery, TaskNextAction, TaskStatus};

/// Select the task's exact pending instruction, ready for the shared native receipt path.
pub(super) fn pending(
    services: &ExecutionServices,
    task: Option<&Task>,
    input: &InputSnapshot,
) -> Result<Option<InputMessage>, ScheduleError> {
    let Some(task) = task.filter(|task| {
        matches!(task.status(), TaskStatus::Running | TaskStatus::Waiting)
            && task.next_action() == TaskNextAction::Model
    }) else {
        return Ok(None);
    };
    if questions_block_task_work(input, &services.questions)? {
        return Ok(None);
    }
    let (id, instruction, display, purpose) = if let Some(entry) = task
        .entry
        .as_ref()
        .filter(|entry| entry.delivery == TaskInputDelivery::Pending)
    {
        (
            &entry.id,
            &entry.instruction,
            None,
            InputPurpose::TaskEntry {
                revision: task.revision.clone(),
                id: entry.id.clone(),
                start: (!entry.resumed).then(|| crate::session::TaskStart {
                    kind: task.kind(),
                    title: task.title().into(),
                }),
            },
        )
    } else if let Some((turn, continuation)) = task
        .turn
        .as_ref()
        .and_then(|turn| turn.continuation.as_ref().map(|input| (turn, input)))
        .filter(|(_, input)| input.delivery == TaskInputDelivery::Pending)
    {
        if !services
            .observer
            .admission
            .task_source_complete(&turn.id)
            .map_err(ScheduleError::Queue)?
        {
            return Ok(None);
        }
        (
            &continuation.id,
            continuation.work.instruction(),
            continuation.display.as_deref(),
            InputPurpose::TaskContinuation {
                revision: task.revision.clone(),
                id: continuation.id.clone(),
                completed_turn_id: turn.id.clone(),
                reason: continuation.reason.clone(),
            },
        )
    } else {
        return Ok(None);
    };
    let intent = if matches!(&purpose, InputPurpose::TaskEntry { .. })
        && crate::session::planning::PlanPrompt::is_review_decision(instruction)
    {
        InputIntent::Queue
    } else {
        InputIntent::Auto
    };
    Ok(Some(
        InputMessage::queued(crate::session::input::InputDraft {
            id: id.as_str().into(),
            text: display
                .map(str::to_owned)
                .unwrap_or_else(|| instruction.label()),
            purpose,
            attachments: Vec::new(),
            config: None,
            intent,
        })
        .with_turn(instruction.clone()),
    ))
}

/// Prevent interrupted task startup from becoming an automatic readiness resend after recovery.
pub(super) fn restore_delivery(
    services: &ExecutionServices,
) -> crate::error::Result<Option<InputUpdate>> {
    let task = services.tasks.current()?;
    let Some(entry) = task
        .as_ref()
        .and_then(|task| task.entry.as_ref())
        .filter(|entry| entry.delivery == TaskInputDelivery::Pending)
    else {
        return Ok(None);
    };
    if services
        .submissions
        .latest_input(services.observer.session_id(), entry.id.as_str())?
        .is_some()
    {
        return Ok(None);
    }
    let input = services.input.snapshot()?;
    if input.suspended || services.input.resumed_recovery_hold(entry.id.as_str())? {
        return Ok(None);
    }
    services
        .input
        .suspend(true, Some(entry.id.as_str()))
        .map(Some)
}

/// Retire preexisting task copies after receipt recovery. Pending work lives on the task.
pub(super) fn retire_queue_copies(
    services: &ExecutionServices,
) -> Result<Option<InputUpdate>, ScheduleError> {
    let input = services.input.snapshot().map_err(ScheduleError::Queue)?;
    let copies = input
        .messages
        .iter()
        .filter(|message| {
            matches!(
                message.purpose,
                InputPurpose::TaskEntry { .. } | InputPurpose::TaskContinuation { .. }
            ) && crate::session::input::task_input_retirable(message)
        })
        .map(|message| (message.id.clone(), message.revision))
        .collect::<Vec<_>>();
    if copies.is_empty() {
        return Ok(None);
    }
    services
        .input
        .retire_internal_input(&copies)
        .map_err(ScheduleError::Queue)
}
