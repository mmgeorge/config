//! Find the input reserved by a task command and announce concurrent goal replacement.

use crate::session::{
    SessionServices,
    command::{TaskCommandCheckpoint, TaskSynchronizationError},
    input::{InputDraft, InputIntent, InputKind, InputMessage},
    question_input,
    task_input,
};
use crate::task::{Task, TaskInputId, TaskKind, WorkflowSnapshot};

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
            crate::task_selection::validate(task, current.as_ref())
                .map_err(|_| TaskSynchronizationError::TargetChanged)?;
            if !current.as_ref().is_some_and(|task| has_pending_input(task, input)) {
                return Err(TaskSynchronizationError::TargetChanged);
            }
            input.as_str()
        }
        TaskCommandCheckpoint::WorkflowInputPending { task, input } => {
            crate::task_selection::validate_prior(task.as_ref(), current.as_ref())
                .map_err(|_| TaskSynchronizationError::TargetChanged)?;
            input.as_str()
        }
        TaskCommandCheckpoint::Finished { .. } => unreachable!("the task command finished without an input"),
    };
    let pending = if current.is_none() {
        question_input::reserved_question_input(services)
            .map_err(|_| TaskSynchronizationError::StateUnavailable)?
    } else {
        let snapshot = services
            .view.input
            .snapshot()
            .map_err(|_| TaskSynchronizationError::StateUnavailable)?;
        task_input::pending(services, current.as_ref(), &snapshot)
            .map_err(|_| TaskSynchronizationError::StateUnavailable)?
    };
    pending
        .filter(|message| message.id.as_str() == input)
        .ok_or(TaskSynchronizationError::InputUnavailable)
}

/// Ask a running chat or goal to wrap up before the next goal starts.
/// Plan and implementation turns use different tools and wait for their own prompt.
pub(super) fn goal_change(task: &Task, previous: Option<TaskKind>) -> Option<InputMessage> {
    let WorkflowSnapshot::Goal { goal } = &task.workflow else {
        return None;
    };
    if !matches!(previous, None | Some(TaskKind::Goal)) || task.pending_entry().is_none() {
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
            kind: InputKind::GoalChanged {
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
        || task.pending_follow_up().is_some_and(|(_, follow_up)| &follow_up.id == input)
}
