//! Select queued input from committed question and delivery facts without acquiring transport resources.

use crate::{
    input::{
        InputDelivery, InputIntent, InputMessage, InputPurpose, InputSnapshot, SteeringSelection,
    },
    question::QuestionController,
    task::command::SessionCommand,
};

/// Describe delivery progress without giving readiness observers execution capabilities.
#[derive(Clone, Copy)]
pub(crate) enum InputReadiness {
    /// The owner claimed and retained a delivery pipeline.
    Started,
    /// An occupied execution-admission permit can wake the scheduler when released.
    /// A free permit alone never proves that a retained native invocation is idle.
    WaitExecution,
    /// Another command, gate, ordering permit, or revision prevents admission.
    Waiting,
}

/// Distinguish declined readiness from failed durable admission or lost intake observation.
#[derive(Debug, thiserror::Error)]
pub(crate) enum InputOfferError {
    /// An internal completion attempted to settle input that is not its local directive.
    #[error("local input completion does not match a queued task directive")]
    InvalidLocalResult,
    /// Failed owner storage certification blocks any further input mutation.
    #[error("input state cannot be certified after owner storage failure")]
    StateUnavailable,
    #[error("exchange owner closed before input readiness intake")]
    OwnerClosed,
    #[error("input readiness result was not observed")]
    ObservationLost,
    #[error("input admission could not read or commit queue state")]
    Queue(#[source] anyhow::Error),
    #[error("input workflow authority is unavailable")]
    Authority(#[source] crate::input::InputAuthorityError),
}

impl InputOfferError {
    /// Get a bounded readiness failure code without exposing receipt or native protocol data.
    pub(super) fn code(&self) -> &'static str {
        match self {
            Self::InvalidLocalResult => "input_local_result_mismatch",
            Self::StateUnavailable => "input_state_unavailable",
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

/// Describe the next input while preserving blocked drafts and legacy task directives.
pub(crate) enum PendingInput {
    /// No unfinished queued input remains; task/check completion may be considered separately.
    Empty,
    /// Delivery evidence, reservations, or required questions block this queue.
    Waiting,
    /// Queued drafts must wait for execution to become available.
    WaitExecution,
    /// The observed queued revision is eligible for owner revalidation, not yet claimed.
    Ready(PendingInputSelection),
}

/// Keep an observed queued input paired with the directive parsed from that exact revision.
pub(crate) struct PendingInputSelection {
    message: Box<InputMessage>,
    command: Option<Box<SessionCommand>>,
}

impl PendingInputSelection {
    /// Consume the selected observation and its optional legacy directive without reparsing another revision.
    pub(crate) fn into_parts(self) -> (InputMessage, Option<SessionCommand>) {
        (*self.message, self.command.map(|command| *command))
    }
}

/// Hold the session facts that keep a queued message from starting a turn of its own.
///
/// The owner applies these gates when it is offered a message, and the status projection applies
/// them when it predicts that offer, so the two cannot disagree about which message starts.
#[derive(Clone, Copy)]
pub(crate) struct TurnOfferGates {
    pub checks_running: bool,
    pub has_approval: bool,
    pub has_elicitation: bool,
}

impl TurnOfferGates {
    /// Get whether `message` may start its own turn while these facts hold.
    pub(crate) fn admit(self, message: &InputMessage) -> bool {
        let held_for_checks = self.checks_running
            && !message.is_direct_prompt()
            && !matches!(message.purpose, InputPurpose::CheckResult { .. });
        let held_for_answer = message.intent == InputIntent::Queue && self.has_elicitation;
        !(self.has_approval || held_for_checks || held_for_answer)
    }
}

/// Keep automatic task work behind required questions and committed answers still awaiting delivery.
pub(crate) fn questions_block_task_work(
    input: &InputSnapshot,
    questions: &QuestionController,
) -> Result<bool, InputOfferError> {
    Ok(questions
        .snapshot()
        .map_err(InputOfferError::Queue)?
        .required_pending()
        || !questions
            .outbox_for_delivery(false)
            .map_err(InputOfferError::Queue)?
            .is_empty()
        || input.messages.iter().any(|message| {
            matches!(
                message.purpose,
                InputPurpose::Question { .. } | InputPurpose::QuestionContinuation { .. }
            ) && message.delivery() != InputDelivery::Accepted
        }))
}

/// Select one candidate using the same priority rules for owner intake and remaining legacy producers.
pub(crate) fn select_pending_input(
    mut input: InputSnapshot,
    questions: &QuestionController,
    policy: InputQueuePolicy,
) -> Result<PendingInput, InputOfferError> {
    if matches!(policy, InputQueuePolicy::AllowSteering) {
        return match input.select_steering() {
            SteeringSelection::Ready(index) => ready_input(input.messages.swap_remove(index)),
            SteeringSelection::Uncertain => Ok(PendingInput::Waiting),
            SteeringSelection::Empty if input.suspended => Ok(PendingInput::Waiting),
            SteeringSelection::Empty
                if input.messages.iter().any(|message| {
                    !matches!(
                        message.delivery(),
                        InputDelivery::Delivering | InputDelivery::Accepted
                    )
                }) =>
            {
                Ok(PendingInput::WaitExecution)
            }
            SteeringSelection::Empty => Ok(PendingInput::Empty),
        };
    }
    if input
        .messages
        .iter()
        .any(|message| message.delivery() == InputDelivery::Unknown)
    {
        return Ok(PendingInput::Waiting);
    }
    let questions_block_work = questions_block_task_work(&input, questions)?;
    let suspended = input.suspended;
    let mut pending: Vec<_> = input
        .messages
        .into_iter()
        .filter(|message| {
            !message.requires_explicit_stop_recovery()
                && !matches!(
                    message.delivery(),
                    InputDelivery::Delivering | InputDelivery::Accepted
                )
        })
        .collect();
    if suspended {
        pending.retain(|message| message.purpose.runs_while_queue_paused());
        if pending.is_empty() {
            return Ok(PendingInput::Waiting);
        }
    }
    if pending.is_empty() {
        return Ok(PendingInput::Empty);
    }

    // Open direct input and question work before a task successor. Follow-ups wait for it.
    let selected = pending
        .iter()
        .position(|message| {
            (message.is_direct_prompt()
                && message.delivery() == InputDelivery::Queued
                && message.reservation().is_none())
                || matches!(
                    message.purpose,
                    InputPurpose::Clarification { .. }
                        | InputPurpose::Question { .. }
                        | InputPurpose::QuestionContinuation { .. }
                        | InputPurpose::ExplicitQuestionContinuation { .. }
                )
        })
        .or_else(|| {
            pending.iter().position(|message| {
                matches!(
                    message.purpose,
                    InputPurpose::TaskEntry { .. } | InputPurpose::TaskContinuation { .. }
                ) && message.delivery() == InputDelivery::Queued
                    && message.reservation().is_none()
            })
        })
        .or_else(|| {
            pending
                .iter()
                .position(|message| matches!(message.purpose, InputPurpose::User))
        })
        .unwrap_or(0);
    let mut message = pending.remove(selected);
    if matches!(message.purpose, InputPurpose::QuestionContinuation { .. })
        && questions
            .snapshot()
            .map_err(InputOfferError::Queue)?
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
        let Some(position) = pending.iter().position(|message| {
            !matches!(
                message.purpose,
                InputPurpose::TaskEntry { .. }
                    | InputPurpose::TaskContinuation { .. }
                    | InputPurpose::CheckResult { .. }
            )
        }) else {
            return Ok(PendingInput::Waiting);
        };
        message = pending.remove(position);
    }

    if message.delivery() != InputDelivery::Queued || message.reservation().is_some() {
        return Ok(PendingInput::Waiting);
    }
    ready_input(message)
}

fn ready_input(message: InputMessage) -> Result<PendingInput, InputOfferError> {
    let command = SessionCommand::queued_input(&message).map_err(InputOfferError::Queue)?;
    Ok(PendingInput::Ready(PendingInputSelection {
        message: Box::new(message),
        command: command.map(Box::new),
    }))
}

/// Report whether a user turn is about to start with no further user action.
///
/// A finished exchange leaves the session idle until the owner claims the next queued message and
/// admits its exchange. This reports that interval: a user message already claimed for its own
/// turn, or the message the scheduler would offer next when `gates` admit it. A directive that
/// runs as a local command is excluded, because it may start no turn.
pub(crate) fn successor_turn_pending(
    input: InputSnapshot,
    questions: &QuestionController,
    gates: TurnOfferGates,
) -> Result<bool, InputOfferError> {
    let claimed = input.messages.iter().any(|message| {
        matches!(message.purpose, InputPurpose::User)
            && message.delivery() == InputDelivery::Delivering
            && message.route() == Some(crate::input::InputRoute::Turn)
    });
    if claimed {
        return Ok(true);
    }
    let PendingInput::Ready(selection) = select_pending_input(
        input,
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
    let (message, command) = selection.into_parts();
    Ok(command.is_none() && matches!(message.purpose, InputPurpose::User) && gates.admit(&message))
}

/// Name the automatic task work that follows a settled exchange without user action.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum TaskSuccessor {
    /// A task entry or continuation turn for the provider.
    Turn,
}

/// Report the task work the owner will start next from committed task authority.
///
/// Between exchange close and successor admission the session would otherwise read idle.
/// A running task starts its pending model input after its source exchange completes and its
/// admission gates clear. Composer drafts can remain parked while the task continues.
pub(crate) fn task_successor_pending(
    task: Option<&crate::task::Task>,
    input: &InputSnapshot,
    questions: &QuestionController,
    gates: TurnOfferGates,
    source_complete: impl FnOnce(&crate::task::TaskTurnId) -> anyhow::Result<bool>,
) -> Result<Option<TaskSuccessor>, InputOfferError> {
    use crate::task::{TaskInputDelivery, TaskNextAction, TaskStatus};
    let Some(task) = task.filter(|task| task.status() == TaskStatus::Running) else {
        return Ok(None);
    };
    if gates.has_approval
        || questions_block_task_work(input, questions)?
        || input
            .messages
            .iter()
            .any(|message| message.delivery() == InputDelivery::Unknown)
    {
        return Ok(None);
    }
    if task
        .entry
        .as_ref()
        .is_some_and(|entry| entry.delivery == TaskInputDelivery::Pending)
    {
        return Ok(
            (task.next_action() == TaskNextAction::Model && !gates.checks_running)
                .then_some(TaskSuccessor::Turn),
        );
    }
    let Some((turn, _)) = task
        .turn
        .as_ref()
        .and_then(|turn| turn.continuation.as_ref().map(|work| (turn, work)))
        .filter(|(_, work)| work.delivery == TaskInputDelivery::Pending)
    else {
        return Ok(None);
    };
    if task.next_action() != TaskNextAction::Model {
        return Ok(None);
    }
    let successor = TaskSuccessor::Turn;
    if gates.checks_running || !source_complete(&turn.id).map_err(InputOfferError::Queue)? {
        return Ok(None);
    }
    Ok(Some(successor))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn eligible_steer_passes_failed_follow_up() -> anyhow::Result<()> {
        let (root, _store, _tasks) = crate::task::SessionTaskController::test_goal();
        let questions = QuestionController::open(root.path(), "session")?;
        let draft = |id: &str, intent| crate::input::InputDraft {
            id: id.into(),
            text: id.into(),
            purpose: InputPurpose::User,
            intent,
            attachments: Vec::new(),
            config: None,
        };
        let failed = InputMessage::restore_prompt(
            draft("follow-up", InputIntent::Queue),
            2,
            None,
            InputDelivery::Failed,
            None,
            None,
            Some("The previous delivery failed".into()),
        )?;
        let steer = InputMessage::queued(draft("steer", InputIntent::Auto));
        let snapshot = InputSnapshot {
            messages: vec![failed, steer],
            ..Default::default()
        };
        let selected = select_pending_input(snapshot, &questions, InputQueuePolicy::AllowSteering)?;
        assert!(
            matches!(selected, PendingInput::Ready(selected) if selected.message.id == "steer")
        );
        Ok(())
    }

    /// Predict a successor turn only for a message the owner would start without the user.
    ///
    /// A prediction that outlives its turn leaves the status row reading `Working` on a session
    /// that will never start, so every fact that holds a message back must clear it.
    #[test]
    fn successor_turn_is_pending_only_for_a_message_the_owner_would_start() -> anyhow::Result<()> {
        let (root, _store, _tasks) = crate::task::SessionTaskController::test_goal();
        let questions = QuestionController::open(root.path(), "session")?;
        let queued = |intent: InputIntent| {
            InputMessage::queued(crate::input::InputDraft {
                id: "follow-up".into(),
                text: "Continue".into(),
                purpose: InputPurpose::User,
                intent,
                attachments: vec![],
                config: None,
            })
        };
        let snapshot = |intent: InputIntent, suspended: bool| InputSnapshot {
            revision: 1,
            messages: vec![queued(intent)],
            suspended,
            control_revision: 0,
            control_operation_id: None,
        };
        let open = TurnOfferGates {
            checks_running: false,
            has_approval: false,
            has_elicitation: false,
        };
        let pending = |input: InputSnapshot, gates: TurnOfferGates| {
            successor_turn_pending(input, &questions, gates)
        };
        assert!(pending(snapshot(InputIntent::Queue, false), open)?);
        assert!(!pending(snapshot(InputIntent::Queue, true), open)?);
        assert!(pending(
            snapshot(InputIntent::Auto, false),
            TurnOfferGates {
                checks_running: true,
                ..open
            }
        )?);
        assert!(!pending(
            snapshot(InputIntent::Auto, false),
            TurnOfferGates {
                has_approval: true,
                ..open
            }
        )?);
        assert!(!pending(
            snapshot(InputIntent::Queue, false),
            TurnOfferGates {
                has_elicitation: true,
                ..open
            }
        )?);
        assert!(pending(
            snapshot(InputIntent::Auto, false),
            TurnOfferGates {
                has_elicitation: true,
                ..open
            }
        )?);
        assert!(!pending(
            InputSnapshot {
                messages: vec![],
                ..snapshot(InputIntent::Queue, false)
            },
            open
        )?);
        Ok(())
    }

    /// Predict reserved task work only while the owner would start it without the user.
    ///
    /// An Execute task that finished Implement reserves its verification checks with no queued
    /// input, so the status read idle between the turn and the check run. The prediction must
    /// also clear for every fact that holds the work back, or the status would never settle.
    #[test]
    fn task_successor_is_pending_only_for_work_the_owner_would_start() -> anyhow::Result<()> {
        use crate::plan::PlanExecutionRecord;
        use crate::task::{
            Task, TaskContinuation, TaskInputDelivery, TaskInputId, TaskTurn, TaskTurnId, TaskWork,
        };
        let (root, _store, _tasks) = crate::task::SessionTaskController::test_goal();
        let questions = QuestionController::open(root.path(), "session")?;
        let mut record: PlanExecutionRecord = serde_json::from_value(serde_json::json!({
            "id":"execution", "session_id":"session", "plan_id":"accepted-plan",
            "state":"active", "phase":"implement", "original_revision":1,"revision":1,
            "generation":0, "lifecycle":[],"findings":[],
            "progress":crate::plan::execution::SemanticProgress::default(),
            "verification":[],"revision_history":[],"resume_after_review":false,
            "observed_source":{},"observed_document_version":0,"observed_check":[],
            "created_at_ms":1
        }))?;
        record.baseline_checkpoint = Some("captured-before-provider".into());
        let mut task = Task::execute("Check the plan".into(), record, Default::default(), 1)?;
        let completed = TaskTurnId {
            exchange_ordinal: 1,
            turn_ordinal: 1,
        };
        task.edit(|snapshot| {
            if let Some(entry) = snapshot.entry.as_mut() {
                entry.delivery = TaskInputDelivery::Accepted;
            }
            snapshot.turn = Some(TaskTurn {
                id: completed.clone(),
                continuation: Some(TaskContinuation {
                    id: TaskInputId::fresh(),
                    reason: "Run the accepted plan's verification checks".into(),
                    display: None,
                    delivery: TaskInputDelivery::Pending,
                    work: TaskWork::Provider {
                        instruction: crate::plan::PlanPrompt::execution(
                            crate::plan::PlanExecutionPromptKind::Continue,
                        ),
                    },
                }),
            });
            Ok(())
        })?;
        let idle = InputSnapshot {
            revision: 1,
            messages: vec![],
            suspended: false,
            control_revision: 0,
            control_operation_id: None,
        };
        let open = TurnOfferGates {
            checks_running: false,
            has_approval: false,
            has_elicitation: false,
        };
        let successor = |task: &Task, input: &InputSnapshot, gates: TurnOfferGates, complete| {
            task_successor_pending(Some(task), input, &questions, gates, |turn| {
                assert_eq!(turn, &completed);
                Ok(complete)
            })
        };
        assert_eq!(
            successor(&task, &idle, open, true)?,
            Some(TaskSuccessor::Turn)
        );
        // The finished exchange has not completed, so the continuation cannot start yet.
        assert_eq!(successor(&task, &idle, open, false)?, None);
        // A collecting run or a pending approval holds the checks back.
        let running = TurnOfferGates {
            checks_running: true,
            ..open
        };
        assert_eq!(successor(&task, &idle, running, true)?, None);
        let approval = TurnOfferGates {
            has_approval: true,
            ..open
        };
        assert_eq!(successor(&task, &idle, approval, true)?, None);
        let suspended = InputSnapshot {
            suspended: true,
            ..idle.clone()
        };
        assert_eq!(
            successor(&task, &suspended, open, true)?,
            Some(TaskSuccessor::Turn)
        );
        // A queued follow-up waits for a ready successor of the completed exchange.
        let user_waiting = InputSnapshot {
            messages: vec![InputMessage::queued(crate::input::InputDraft {
                id: "follow-up".into(),
                text: "Continue".into(),
                purpose: InputPurpose::User,
                intent: InputIntent::Queue,
                attachments: vec![],
                config: None,
            })],
            ..idle.clone()
        };
        assert_eq!(
            successor(&task, &user_waiting, open, true)?,
            Some(TaskSuccessor::Turn)
        );
        assert_eq!(
            successor(
                &task,
                &InputSnapshot {
                    suspended: true,
                    ..user_waiting
                },
                open,
                true
            )?,
            Some(TaskSuccessor::Turn)
        );
        // Accepted work already started; nothing remains to predict.
        task.edit(|snapshot| {
            if let Some(continuation) = snapshot
                .turn
                .as_mut()
                .and_then(|turn| turn.continuation.as_mut())
            {
                continuation.delivery = TaskInputDelivery::Accepted;
            }
            Ok(())
        })?;
        assert_eq!(successor(&task, &idle, open, true)?, None);
        assert_eq!(
            task_successor_pending(None, &idle, &questions, open, |_| Ok(true))?,
            None
        );
        Ok(())
    }
}
