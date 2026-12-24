//! Select queued input from committed question and send state without acquiring transport resources.

use crate::session::input::{
    InputStatus, InputIntent, InputMessage, InputKind, InputKindExt, InputSnapshot,
};
use crate::session::questions::SessionQuestions;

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
    SessionClosed,
    #[error("message delivery result was not observed")]
    ReplyLost,
    #[error("input admission could not read or commit queue state")]
    Queue(#[source] crate::error::HarnessError),
    #[error("could not verify the queued input")]
    Input(#[source] crate::error::HarnessError),
}

impl ScheduleError {
    /// Get a bounded readiness failure code without exposing receipt or native protocol data.
    pub(crate) fn code(&self) -> &'static str {
        match self {
            Self::SessionClosed => "input_owner_closed",
            Self::ReplyLost => "input_offer_observation_lost",
            Self::Queue(_) => "input_queue_unavailable",
            Self::Input(_) => "input_authority_unavailable",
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
    /// No unfinished queued input remains; task or check results may be considered separately.
    Empty,
    /// An in-flight send, reservation, or required question blocks this queue.
    Waiting,
    /// Queued drafts must wait for execution to become available.
    WaitExecution,
    /// The session may revalidate and claim this queued revision.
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
                message.kind,
                InputKind::CheckResult { .. } | InputKind::ChildResults { .. }
            );
        let held_for_answer = message.intent == InputIntent::Queue && self.has_elicitation;
        !(self.has_approval || held_for_checks || held_for_answer)
    }
}

impl crate::session::services::SessionServices {
    /// Recheck replies and task inputs that could have changed while waiting to send.
    pub(in crate::session) fn can_send(
        &self,
        message: &InputMessage,
        direct: bool,
    ) -> crate::error::Result<bool> {
        use crate::session::questions::{ReplyContext, ReplyDisposition};
        use crate::session::tasks::{TaskInputStatus, TaskStatus};

        let observer = &self.observer;
        let pending = direct && observer.input.pending.contains(message.id.as_str());
        match &message.kind {
            InputKind::Question {
                question_id,
                content_revision,
                task_id,
                reply,
                additional_replies,
                ..
            } => {
                if direct && !pending {
                    return Ok(observer
                        .questions
                        .pending_replies()?
                        .iter()
                        .any(|reply| reply.id == message.id.as_str()));
                }
                if pending && observer.input.pending.awaits_tool_confirmation(message.id.as_str()) {
                    return Ok(false);
                }
                if !direct && (question_id.as_str() != reply.question_id
                    || content_revision.is_some_and(|revision| revision != reply.revision))
                {
                    return Ok(false);
                }
                let task = self.tasks.current()?;
                let (context, required) = if pending {
                    (ReplyContext::Claimed { task: task.as_ref() }, ReplyDisposition::IncludeWithTurn)
                } else {
                    (
                        ReplyContext::Direct { task: task.as_ref(), active_exchange: None },
                        ReplyDisposition::StartTurn,
                    )
                };
                let replies = std::iter::once(reply).chain(additional_replies);
                Ok(observer.questions.reply_disposition(task_id.as_deref(), replies, context)? == required)
            }
            _ if pending => Ok(true),
            InputKind::User | InputKind::Compact => Ok(true),
            InputKind::ChildResults { .. } => Ok(!observer.questions.snapshot().required_pending()),
            // Only the pending list can supply a check result.
            InputKind::CheckResult { .. } => Ok(false),
            InputKind::Clarification { target } => crate::session::input_target::is_current(
                &observer.data_root, observer.session_id(), target, true,
            ),
            InputKind::ExplicitQuestionContinuation { exchange } => {
                if direct && observer.questions.commands.question_continuation()
                    .is_none_or(|input| input.id != message.id)
                {
                    return Ok(false);
                }
                observer.questions.workflow_continuation_is_current(exchange)
            }
            InputKind::QuestionContinuation { exchange_id } => {
                Ok(self.tasks.current()?.is_none() && observer.questions.can_resume_chat(exchange_id)?)
            }
            InputKind::TaskNotice { revision } | InputKind::TaskEntry { revision, .. } => {
                Ok(self.tasks.current()?.is_some_and(|task| {
                    &task.revision == revision
                        && matches!(task.status(), TaskStatus::Running | TaskStatus::Waiting)
                }))
            }
            InputKind::TaskContinuation { revision, id, completed_turn_id, .. } => {
                Ok(self.tasks.current()?.is_some_and(|task| {
                    &task.revision == revision
                        && task.status() == TaskStatus::Running
                        && task.entry_accepted()
                        && task.turn.as_ref().is_some_and(|turn| {
                            &turn.id == completed_turn_id
                                && turn.continuation.as_ref().is_some_and(|input| {
                                    &input.id == id && input.status != TaskInputStatus::Cancelled
                                })
                        })
                }))
            }
        }
    }
}

/// Keep automatic task work behind required questions and committed answers still waiting to send.
pub(crate) fn questions_block_task_work(
    input: &InputSnapshot,
    questions: &SessionQuestions,
) -> Result<bool, ScheduleError> {
    Ok(questions.snapshot().required_pending()
        || questions
            .replies_block_work()
            .map_err(ScheduleError::Queue)?
        || input.messages.iter().any(|message| {
            matches!(
                message.kind,
                InputKind::Question { .. } | InputKind::QuestionContinuation { .. }
            ) && message.status() != InputStatus::Accepted
        }))
}

/// Select one candidate for queue status and owner intake using the same priority rules.
pub(crate) fn select_pending_input<'a>(
    input: &'a InputSnapshot,
    questions: &SessionQuestions,
    policy: InputQueuePolicy,
) -> Result<PendingInput<'a>, ScheduleError> {
    if matches!(policy, InputQueuePolicy::AllowSteering) {
        return match input.select_steering() {
            Some(index) => Ok(PendingInput::Ready(&input.messages[index])),
            None if input.suspended => Ok(PendingInput::Waiting),
            None if input.messages.iter().any(|message| {
                !matches!(
                    message.status(),
                    InputStatus::Sending | InputStatus::Accepted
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
                message.status(),
                InputStatus::Sending | InputStatus::Accepted
            )
            && (!input.suspended || message.kind.runs_while_queue_paused())
    });
    // Open direct input and question work before a task successor. Follow-ups wait for it.
    let Some(mut message) = pending.clone().min_by_key(|message| {
        let queued = message.status() == InputStatus::Queued && message.reservation().is_none();
        if message.is_direct_prompt() && queued
            || matches!(
                message.kind,
                InputKind::Clarification { .. }
                    | InputKind::Question { .. }
                    | InputKind::QuestionContinuation { .. }
                    | InputKind::ExplicitQuestionContinuation { .. }
            )
        {
            0
        } else if queued
            && matches!(
                message.kind,
                InputKind::TaskEntry { .. } | InputKind::TaskContinuation { .. }
            )
        {
            1
        } else if message.kind.is_composer_input() {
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
    if matches!(message.kind, InputKind::QuestionContinuation { .. })
        && questions.snapshot().required_pending()
    {
        return Ok(PendingInput::Waiting);
    }
    if questions_block_work
        && matches!(
            message.kind,
            InputKind::TaskEntry { .. }
                | InputKind::TaskContinuation { .. }
                | InputKind::CheckResult { .. }
        )
    {
        let Some(next) = pending.find(|message| {
            !matches!(
                message.kind,
                InputKind::TaskEntry { .. }
                    | InputKind::TaskContinuation { .. }
                    | InputKind::CheckResult { .. }
            )
        }) else {
            return Ok(PendingInput::Waiting);
        };
        message = next;
    }

    if message.status() != InputStatus::Queued || message.reservation().is_some() {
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
    questions: &SessionQuestions,
    gates: InputReadiness,
) -> Result<bool, ScheduleError> {
    let claimed = input.messages.iter().any(|message| {
        matches!(message.kind, InputKind::User)
            && message.status() == InputStatus::Sending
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
    Ok(matches!(selection.kind, InputKind::User) && gates.can_start_turn(selection))
}

/// Report the task work the owner will start next from committed task authority.
///
/// Between exchange close and successor admission the session would otherwise read idle.
/// A running task starts its pending model input after its source exchange completes and its
/// admission gates clear. Composer drafts can stay paused while the task continues.
pub(crate) fn task_successor_pending(
    task: Option<&crate::session::tasks::Task>,
    input: &InputSnapshot,
    questions: &SessionQuestions,
    gates: InputReadiness,
    source_complete: impl FnOnce(&crate::session::tasks::TaskTurnId) -> crate::error::Result<bool>,
) -> Result<bool, ScheduleError> {
    use crate::session::tasks::TaskStatus;
    let Some(task) = task.filter(|task| task.status() == TaskStatus::Running) else {
        return Ok(false);
    };
    if gates.has_approval || questions_block_task_work(input, questions)? || gates.checks_running {
        return Ok(false);
    }
    if task.pending_entry().is_some() {
        return Ok(true);
    }
    let Some((turn, _)) = task.pending_continuation() else {
        return Ok(false);
    };
    source_complete(turn).map_err(ScheduleError::Queue)
}
