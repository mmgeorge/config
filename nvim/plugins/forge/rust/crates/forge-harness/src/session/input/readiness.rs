//! Select queued input from committed question and delivery facts without acquiring transport resources.

use crate::session::input::{
    InputDelivery, InputIntent, InputMessage, InputPurpose, InputPurposeExt, InputSnapshot,
};
use crate::session::questions::QuestionController;

/// Tell the scheduler which change can unblock its next run.
#[derive(Clone, Copy)]
pub(crate) enum ScheduleResult {
    /// The session started work and may have more to schedule.
    Started,
    /// An occupied execution-admission permit can wake the scheduler when released.
    /// A free permit alone never proves that a retained native invocation is idle.
    WaitForTurn,
    /// The queue has no eligible task, question, or composer message. Consider deferred checks.
    QueueEmpty,
    /// Another command, gate, ordering permit, or revision prevents admission.
    Waiting,
}

/// Report why a session could not process its next message.
#[derive(Debug, thiserror::Error)]
pub(crate) enum ScheduleError {
    #[error("session owner closed before processing the message")]
    OwnerClosed,
    #[error("message delivery result was not observed")]
    ObservationLost,
    #[error("input admission could not read or commit queue state")]
    Queue(#[source] crate::error::HarnessError),
    #[error("input workflow authority is unavailable")]
    Authority(#[source] crate::session::input::InputAuthorityError),
}

impl ScheduleError {
    /// Get a bounded readiness failure code without exposing receipt or native protocol data.
    pub(crate) fn code(&self) -> &'static str {
        match self {
            Self::OwnerClosed => "input_owner_closed",
            Self::ObservationLost => "input_offer_observation_lost",
            Self::Queue(_) => "input_queue_unavailable",
            Self::Authority(_) => "input_authority_unavailable",
        }
    }
}

/// Determine whether immediate input may bypass a draft waiting for a new turn.
pub(crate) enum InputQueuePolicy {
    /// Preserve order when no active receiver can accept immediate steering.
    Ordered,
    /// Allow immediate input to pass drafts waiting for the active turn or checks.
    AllowSteering,
}

/// Describe the next queued input and the gates that can hold it.
pub(crate) enum PendingInput<'a> {
    /// No unfinished queued input remains; task/check completion may be considered separately.
    Empty,
    /// Delivery evidence, reservations, or required questions block this queue.
    Waiting,
    /// Queued drafts must wait for execution to become available.
    WaitExecution,
    /// The observed queued revision is eligible for owner revalidation, not yet claimed.
    Ready(&'a InputMessage),
}
/// Use the same conditions to display the next turn and to start it.
#[derive(Clone, Copy)]
pub(crate) struct InputReadiness {
    pub checks_running: bool,
    pub has_approval: bool,
    pub has_elicitation: bool,
}

impl InputReadiness {
    pub(crate) fn can_start_turn(self, message: &InputMessage) -> bool {
        let held_for_checks = self.checks_running
            && !message.is_direct_prompt()
            && !matches!(
                message.purpose,
                InputPurpose::CheckResult { .. } | InputPurpose::ChildResults { .. }
            );
        let held_for_answer = message.intent == InputIntent::Queue && self.has_elicitation;
        !(self.has_approval || held_for_checks || held_for_answer)
    }
}

/// Keep automatic task work behind required questions and committed answers still awaiting delivery.
pub(crate) fn questions_block_task_work(
    input: &InputSnapshot,
    questions: &QuestionController,
) -> Result<bool, ScheduleError> {
    Ok(questions
        .snapshot()
        .map_err(ScheduleError::Queue)?
        .required_pending()
        || questions
            .replies_block_work()
            .map_err(ScheduleError::Queue)?
        || input.messages.iter().any(|message| {
            matches!(
                message.purpose,
                InputPurpose::Question { .. } | InputPurpose::QuestionContinuation { .. }
            ) && message.delivery() != InputDelivery::Accepted
        }))
}

/// Select one candidate for queue status and owner intake using the same priority rules.
pub(crate) fn select_pending_input<'a>(
    input: &'a InputSnapshot,
    questions: &QuestionController,
    policy: InputQueuePolicy,
) -> Result<PendingInput<'a>, ScheduleError> {
    if matches!(policy, InputQueuePolicy::AllowSteering) {
        return match input.select_steering() {
            Some(index) => Ok(PendingInput::Ready(&input.messages[index])),
            None if input.suspended => Ok(PendingInput::Waiting),
            None if input.messages.iter().any(|message| {
                !matches!(
                    message.delivery(),
                    InputDelivery::Delivering | InputDelivery::Accepted
                )
            }) =>
            {
                Ok(PendingInput::WaitExecution)
            }
            None => Ok(PendingInput::Empty),
        };
    }
    let questions_block_work = questions_block_task_work(input, questions)?;
    let mut pending = input.messages.iter().filter(|message| {
        !message.is_stop_return()
            && !matches!(
                message.delivery(),
                InputDelivery::Delivering | InputDelivery::Accepted
            )
            && (!input.suspended || message.purpose.runs_while_queue_paused())
    });
    // Open direct input and question work before a task successor. Follow-ups wait for it.
    let Some(mut message) = pending.clone().min_by_key(|message| {
        let queued = message.delivery() == InputDelivery::Queued && message.reservation().is_none();
        if message.is_direct_prompt() && queued
            || matches!(
                message.purpose,
                InputPurpose::Clarification { .. }
                    | InputPurpose::Question { .. }
                    | InputPurpose::QuestionContinuation { .. }
                    | InputPurpose::ExplicitQuestionContinuation { .. }
            )
        {
            0
        } else if queued
            && matches!(
                message.purpose,
                InputPurpose::TaskEntry { .. } | InputPurpose::TaskContinuation { .. }
            )
        {
            1
        } else if message.purpose.is_composer_input() {
            2
        } else {
            3
        }
    }) else {
        return Ok(if input.suspended {
            PendingInput::Waiting
        } else {
            PendingInput::Empty
        });
    };
    if matches!(message.purpose, InputPurpose::QuestionContinuation { .. })
        && questions
            .snapshot()
            .map_err(ScheduleError::Queue)?
            .required_pending()
    {
        return Ok(PendingInput::Waiting);
    }
    if questions_block_work
        && matches!(
            message.purpose,
            InputPurpose::TaskEntry { .. }
                | InputPurpose::TaskContinuation { .. }
                | InputPurpose::CheckResult { .. }
        )
    {
        let Some(next) = pending.find(|message| {
            !matches!(
                message.purpose,
                InputPurpose::TaskEntry { .. }
                    | InputPurpose::TaskContinuation { .. }
                    | InputPurpose::CheckResult { .. }
            )
        }) else {
            return Ok(PendingInput::Waiting);
        };
        message = next;
    }

    if message.delivery() != InputDelivery::Queued || message.reservation().is_some() {
        return Ok(PendingInput::Waiting);
    }
    Ok(PendingInput::Ready(message))
}
/// Report whether a user turn is about to start with no further user action.
///
/// A finished exchange leaves the session idle until the owner claims the next queued message and
/// admits its exchange. This reports that interval: a user message already claimed for its own
/// turn, or the message the scheduler would offer next when `gates` admit it. Queued
/// compaction has its own activity and starts no user turn.
pub(crate) fn successor_turn_pending(
    input: InputSnapshot,
    questions: &QuestionController,
    gates: InputReadiness,
) -> Result<bool, ScheduleError> {
    let claimed = input.messages.iter().any(|message| {
        matches!(message.purpose, InputPurpose::User)
            && message.delivery() == InputDelivery::Delivering
            && message.route() == Some(crate::session::input::InputRoute::Turn)
    });
    if claimed {
        return Ok(true);
    }
    let PendingInput::Ready(selection) = select_pending_input(
        &input,
        questions,
        if gates.checks_running {
            InputQueuePolicy::AllowSteering
        } else {
            InputQueuePolicy::Ordered
        },
    )?
    else {
        return Ok(false);
    };
    Ok(matches!(selection.purpose, InputPurpose::User) && gates.can_start_turn(selection))
}

/// Report the task work the owner will start next from committed task authority.
///
/// Between exchange close and successor admission the session would otherwise read idle.
/// A running task starts its pending model input after its source exchange completes and its
/// admission gates clear. Composer drafts can remain parked while the task continues.
pub(crate) fn task_successor_pending(
    task: Option<&crate::session::tasks::Task>,
    input: &InputSnapshot,
    questions: &QuestionController,
    gates: InputReadiness,
    source_complete: impl FnOnce(&crate::session::tasks::TaskTurnId) -> crate::error::Result<bool>,
) -> Result<bool, ScheduleError> {
    use crate::session::tasks::{TaskInputDelivery, TaskNextAction, TaskStatus};
    let Some(task) = task.filter(|task| task.status() == TaskStatus::Running) else {
        return Ok(false);
    };
    if gates.has_approval || questions_block_task_work(input, questions)? || gates.checks_running {
        return Ok(false);
    }
    if task
        .entry
        .as_ref()
        .is_some_and(|entry| entry.delivery == TaskInputDelivery::Pending)
    {
        return Ok(task.next_action() == TaskNextAction::Model);
    }
    let Some(turn) = task.turn.as_ref().filter(|turn| {
        turn.continuation
            .as_ref()
            .is_some_and(|work| work.delivery == TaskInputDelivery::Pending)
    }) else {
        return Ok(false);
    };
    if task.next_action() != TaskNextAction::Model {
        return Ok(false);
    }
    source_complete(&turn.id).map_err(ScheduleError::Queue)
}
