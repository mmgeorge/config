//! Find the input reserved by a task command and announce concurrent goal replacement.

use crate::session::{
    SessionServices,
    command::{TaskCommandCheckpoint, TaskSynchronizationError},
    input::{InputDraft, InputIntent, InputKind, InputMessage},
    question_input, task_input,
    tasks::{Task, TaskInputId, TaskKind, WorkflowSnapshot},
};

/// Find the unchanged pending input recorded in the task command's checkpoint.
pub(super) fn claim(
    checkpoint: &TaskCommandCheckpoint,
    services: &SessionServices,
) -> Result<InputMessage, TaskSynchronizationError> {
    let current = services
        .tasks
        .current()
        .map_err(|_| TaskSynchronizationError::StateUnavailable)?;
    let input = match checkpoint {
        TaskCommandCheckpoint::InputPending { task, input } => {
            task.validate(current.as_ref())
                .map_err(|_| TaskSynchronizationError::TargetChanged)?;
            if !current.as_ref().is_some_and(|task| has_pending_input(task, input)) {
                return Err(TaskSynchronizationError::TargetChanged);
            }
            input.as_str()
        }
        TaskCommandCheckpoint::WorkflowInputPending { task, input } => {
            match task {
                Some(task) => task
                    .validate(current.as_ref())
                    .map_err(|_| TaskSynchronizationError::TargetChanged)?,
                None if current.is_some() => return Err(TaskSynchronizationError::TargetChanged),
                None => {}
            }
            input.as_str()
        }
        TaskCommandCheckpoint::Control { .. } => unreachable!("finite control never prepares input"),
    };
    let pending = if current.is_none() {
        question_input::pending_explicit_continuation(services)
            .map_err(|_| TaskSynchronizationError::StateUnavailable)?
    } else {
        let snapshot = services
            .observer.input
            .snapshot()
            .map_err(|_| TaskSynchronizationError::StateUnavailable)?;
        task_input::pending(services, current.as_ref(), &snapshot)
            .map_err(|_| TaskSynchronizationError::StateUnavailable)?
    };
    pending
        .filter(|message| message.id.as_str() == input)
        .ok_or(TaskSynchronizationError::InputUnavailable)
}

/// Build the notice steered into the turn that a new task will follow.
///
/// Only a goal that replaces chat or another goal is announced this way: it runs under the same
/// prompt mode, approval mode, and tools as the turn it interrupts. A plan or an implementation
/// needs a different turn envelope, so its entry waits for the next turn without a notice the
/// running turn could not act on.
pub(super) fn goal_notice(task: &Task, replaced: Option<TaskKind>) -> Option<InputMessage> {
    let WorkflowSnapshot::Goal { goal } = &task.workflow else {
        return None;
    };
    if !matches!(replaced, None | Some(TaskKind::Goal)) || task.pending_entry().is_none() {
        return None;
    }
    Some(InputMessage::queued(
        InputDraft {
            id: crate::session::command::InputId::fresh(),
            text: format!(
                "Harness: the user set a new goal while you were working.\n\nNew goal: {}\n\n\
             Bring your current step to a safe stopping point and end this turn. The goal \
             starts in the next turn, and work for the replaced task's completion tools no \
             longer applies.",
                goal.objective
            ),
            kind: InputKind::TaskNotice {
                revision: task.revision.clone(),
            },
            attachments: Vec::new(),
            config: None,
            intent: InputIntent::Auto,
        },
    ))
}

fn has_pending_input(task: &Task, input: &TaskInputId) -> bool {
    task.pending_entry().is_some_and(|entry| &entry.id == input)
        || task.pending_continuation().is_some_and(|(_, continuation)| &continuation.id == input)
}
