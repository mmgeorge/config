//! Select pending task work from committed task state at the exchange boundary.

use super::services::SessionServices;
use crate::session::input::{
    InputIntent, InputMessage, InputKind, InputSnapshot, InputUpdate, ScheduleError,
    questions_block_task_work,
};
use crate::session::tasks::{Task, TaskStatus};

impl From<ScheduleError> for crate::error::HarnessError {
    fn from(error: ScheduleError) -> Self {
        Self::External(Box::new(error))
    }
}

/// Select the task's exact pending instruction, ready for the shared native receipt path.
pub(super) fn pending(
    services: &SessionServices,
    task: Option<&Task>,
    input: &InputSnapshot,
) -> Result<Option<InputMessage>, ScheduleError> {
    let Some(task) = task.filter(|task| task.status() == TaskStatus::Running) else {
        return Ok(None);
    };
    if questions_block_task_work(input, &services.observer.questions)? {
        return Ok(None);
    }
    let (id, instruction, display, kind) = if let Some(entry) = task.pending_entry() {
        (
            &entry.id,
            &entry.instruction,
            None,
            InputKind::TaskEntry {
                revision: task.revision.clone(),
                id: entry.id.clone(),
                start: (!entry.resumed).then(|| crate::session::TaskStart {
                    kind: task.kind(),
                    title: task.title().into(),
                }),
            },
        )
    } else if let Some((turn, continuation)) = task.pending_continuation() {
        if !services
            .observer
            .session_cache
            .task_source_complete(turn)
            .map_err(ScheduleError::Queue)?
        {
            return Ok(None);
        }
        (
            &continuation.id,
            continuation.instruction(),
            continuation.display.as_deref(),
            InputKind::TaskContinuation {
                revision: task.revision.clone(),
                id: continuation.id.clone(),
                completed_turn_id: turn.clone(),
                reason: continuation.reason.clone(),
            },
        )
    } else {
        return Ok(None);
    };
    let intent = if matches!(&kind, InputKind::TaskEntry { .. })
        && crate::session::planning::PlanPrompt::is_review_decision(instruction)
    {
        InputIntent::Queue
    } else {
        InputIntent::Auto
    };
    Ok(Some(
        InputMessage::queued(crate::session::input::InputDraft {
            id: id.into(),
            text: display
                .map(str::to_owned)
                .unwrap_or_else(|| instruction.label()),
            kind,
            attachments: Vec::new(),
            config: None,
            intent,
        })
        .with_turn(instruction.clone()),
    ))
}

/// Prevent interrupted task startup from becoming an automatic readiness resend after recovery.
pub(super) fn restore_pending_entry(
    services: &SessionServices,
) -> crate::error::Result<Option<InputUpdate>> {
    let observer = &services.observer;
    let task = services.tasks.current()?;
    let Some(entry) = task.as_ref().and_then(Task::pending_entry) else {
        return Ok(None);
    };
    if services
        .submissions
        .latest_input(observer.session_id(), entry.id.as_str())?
        .is_some()
    {
        return Ok(None);
    }
    let input = observer.input.snapshot()?;
    if input.suspended || observer.input.resumed_recovery_hold(entry.id.as_str())? {
        return Ok(None);
    }
    observer.input
        .suspend(true, Some(entry.id.as_str()))
        .map(Some)
}

/// Retire preexisting task copies after receipt recovery. Pending work lives on the task.
pub(super) fn retire_queue_copies(
    services: &SessionServices,
) -> Result<Option<InputUpdate>, ScheduleError> {
    let input = services.observer.input.snapshot().map_err(ScheduleError::Queue)?;
    let copies = input
        .messages
        .iter()
        .filter(|message| {
            matches!(
                message.kind,
                InputKind::TaskEntry { .. } | InputKind::TaskContinuation { .. }
            ) && crate::session::input::task_input_retirable(message)
        })
        .map(|message| (message.id.clone(), message.revision))
        .collect::<Vec<_>>();
    if copies.is_empty() {
        return Ok(None);
    }
    services
        .observer.input
        .retire_internal_input(&copies)
        .map_err(ScheduleError::Queue)
}
