//! Decide which work may start during the current session step.

use super::*;
use crate::session::state::DispatchStage;
use crate::session::task_command::TaskDeliveryGate;

/// Classify the next queued command for the dispatch hold.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum NextCommand {
    /// The next command cancels the exchange.
    Cancel,
    /// The next command commits only to the input queue: it adds a prompt, resumes delivery, or
    /// edits, releases, or removes queued input.
    QueueOnly,
    /// The next command is any other kind.
    Other,
}

impl NextCommand {
    /// Classify `command` for the dispatch hold and the cleanup hold.
    ///
    /// An input retry is not queue-only, although it ends in a queue commit: before it re-enables
    /// uncertain input it asks the provider whether the earlier send arrived, so it waits for a
    /// provider that is being collected or replaced like any other command.
    pub(super) fn classify(command: &Command) -> Self {
        use crate::session::command::{InputCommand, TaskCommand};
        match command {
            Command::CancelExchange(_) | Command::Task(TaskCommand::Pause(_)) => Self::Cancel,
            Command::Input(
                InputCommand::Submit(_)
                | InputCommand::Compact(_)
                | InputCommand::ResumeDelivery
                | InputCommand::BeginEdit(_)
                | InputCommand::CommitEdit(_)
                | InputCommand::CancelEdit(_)
                | InputCommand::ReleaseInput(_)
                | InputCommand::Remove(_),
            ) => Self::QueueOnly,
            Command::Input(InputCommand::Retry(_))
            | Command::ContinueWorkflow(_)
            | Command::Rollback(_)
            | Command::ConfigureSession(_)
            | Command::CompactContext(_)
            | Command::Task(_) => Self::Other,
        }
    }
}

/// Select a queued command without holding a borrow across dequeue.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(super) enum CommandStart {
    /// Start the first queued command.
    Head,
    /// Interrupt with this exact queued Stop.
    Stop(CommandId),
}

/// Keep the decisions for one phase of the execution loop.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(super) struct Admission {
    /// The next queued turn may start.
    pub(super) start_turn: bool,
    /// The active turn may run its ordinary effects, not only collection.
    pub(super) run_turn_effects: bool,
    /// Question tool callbacks may open.
    pub(super) open_question_tools: bool,
    /// Running automatic checks must stop.
    pub(super) cancel_automatic_checks: bool,
    /// Automatic checks may start or continue.
    pub(super) run_automatic_checks: bool,
    /// A deferred approval timeout may start its turn.
    pub(super) start_approval_timeout: bool,
    /// A queued check tool call may run.
    pub(super) open_check_tools: bool,
    /// A deferred configuration change may be retried.
    pub(super) retry_deferred_configuration: bool,
    /// How task input delivery is admitted.
    pub(super) task_delivery: TaskDeliveryGate,
    /// The owner should request a provider restart because its observation stream closed.
    pub(super) request_restart: bool,
    /// The owner is idle enough for a requested restart to begin.
    pub(super) restart_idle: bool,
    /// Shutdown may finish once no wake is ready.
    pub(super) finish_shutdown: bool,
}

impl Session {
    /// Select one command under the current Stop and execution gates.
    pub(super) fn select_command(
        &self,
        services: &ExecutionServices,
        state: &RunnerState,
        closed: bool,
    ) -> Option<CommandStart> {
        let command = state.command.as_ref();
        let turn = state.foreground.as_ref();
        let binding_lost = services.binding_lost();
        let storage_failed = self.inbox.commands.storage_unavailable();
        let restart_active = self.restart.active();
        let observation_closed = services.observer.session_events().is_closed();
        let head = self
            .inbox
            .commands
            .next_command()
            .map(NextCommand::classify);
        let ready = self.execution_state == ExecutionState::Ready;
        let stop_active_command = !closed && ready && command.is_some_and(ActiveCommand::can_stop);
        let stop = if stop_active_command {
            self.inbox.commands.pending_stop()
        } else if head == Some(NextCommand::Other) && self.execution_state != ExecutionState::Failed
        {
            turn.filter(|turn| {
                matches!(
                    turn.transaction.dispatch_stage(),
                    DispatchStage::Unsent | DispatchStage::InFlight
                ) && !matches!(turn.handoff, TurnDispatch::Lost)
            })
            .and_then(|turn| self.inbox.commands.stop_for(turn.id))
        } else {
            None
        };
        let next = stop.map(|_| NextCommand::Cancel).or(head);
        let commands_waiting = next.is_some();
        let queue_only = matches!(next, Some(NextCommand::QueueOnly | NextCommand::Cancel));
        let failed_rejection =
            self.execution_state == ExecutionState::Failed && command.is_none() && commands_waiting;
        let queue_during_cleanup = command.is_none()
            && !storage_failed
            && queue_only
            && (binding_lost
                || matches!(
                    self.execution_state,
                    ExecutionState::Stopping
                        | ExecutionState::Retiring
                        | ExecutionState::Restarting
                ));
        let ordinary_start = command.is_none()
            && !restart_active
            && !observation_closed
            && !binding_lost
            && !matches!(
                self.execution_state,
                ExecutionState::Stopping | ExecutionState::Retiring
            )
            && (!self
                .inputs
                .prompt
                .as_ref()
                .is_some_and(InputSend::needs_session_control)
                || next == Some(NextCommand::Cancel))
            && next.is_some()
            && turn.is_none_or(|turn| dispatch_allows_command(turn, queue_only));
        if failed_rejection
            || queue_during_cleanup
            || ordinary_start
            || (stop_active_command && stop.is_some() && !storage_failed)
        {
            Some(stop.cloned().map_or(CommandStart::Head, CommandStart::Stop))
        } else {
            None
        }
    }

    /// Evaluate admission from the session's current state.
    pub(super) fn admission(
        &self,
        services: &ExecutionServices,
        state: &RunnerState,
        closed: bool,
    ) -> Admission {
        let command = state.command.as_ref();
        let turn = state.foreground.as_ref();
        let binding_lost = services.binding_lost();
        let storage_failed = self.inbox.commands.storage_unavailable();
        let restart_active = self.restart.active();
        let observation_closed = services.observer.session_events().is_closed();
        let ready = self.execution_state == ExecutionState::Ready;
        let commands_waiting = self.inbox.commands.next_command().is_some();

        let turn_queued = state.staged_turn.is_some();
        let input_active = self.inputs.prompt.is_some();
        let steering_active = !self.inputs.steering.is_empty();
        let command_closes_tools = command.is_some_and(ActiveCommand::closes_tool_admission);
        let command_preserves_checks =
            matches!(command, Some(ActiveCommand::NativeCommand(run)) if run.preserves_checks());
        let effects_closed_by_command = turn.is_some_and(|turn| {
            command.is_some_and(|command| {
                command.closes_tool_admission() && !command.authorizes_foreground(turn.id)
            })
        });
        let automatic_publication_active = state.automatic_publication.is_some();
        let check_tools_queued =
            !state.pending_check_tools.is_empty() || state.check_runs.queued_count() > 0;
        let shutdown_complete = state
            .shutdown
            .as_ref()
            .is_some_and(crate::session::shutdown::OwnerShutdown::complete);
        let shutdown_blocked = !state.retained_rollbacks.is_empty()
            || !self.question_waits.is_idle()
            || !self.question_tools.is_empty();
        // Every rule that waits for background work reads this one definition, so a new kind of
        // job cannot be forgotten by one of them.
        let background_idle = state.tasks.is_idle()
            && state.check_runs.is_empty()
            && state.automatic_checks.is_none()
            && state.automatic_repair.is_none();
        let restart_idle = command.is_none()
            && turn.is_none()
            && (!turn_queued || binding_lost)
            && !input_active
            && !steering_active
            && background_idle;
        let foreground_free = turn.is_none()
            && state.tasks.failed_turns.is_empty()
            && !storage_failed
            && !binding_lost
            && ready;
        // A task's input waits while a stop still settles the work it replaces: admitted then, it
        // found the old exchange still owing collected results and failed at once. A queued
        // prompt does not wait, because a prompt sent after Stop starts while the interrupt may
        // still be outstanding.
        let task_foreground_free = foreground_free && state.tasks.stops.is_empty();
        let automatic_idle = !closed
            && command.is_none()
            && !commands_waiting
            && turn.is_none()
            && !turn_queued
            && !input_active
            && !steering_active
            && !storage_failed
            && !binding_lost
            && ready;
        Admission {
            start_turn: foreground_free && turn_queued,
            run_turn_effects: !closed && !storage_failed && ready && !effects_closed_by_command,
            open_question_tools: !closed
                && !self.inbox.receiver.is_closed()
                && !storage_failed
                && !restart_active
                && !binding_lost
                && ready
                && !command_closes_tools,
            cancel_automatic_checks: !ready || (command_closes_tools && !command_preserves_checks),
            run_automatic_checks: automatic_idle,
            start_approval_timeout: automatic_idle
                && background_idle
                && !automatic_publication_active
                && !check_tools_queued,
            open_check_tools: !closed
                && !storage_failed
                && !binding_lost
                && ready
                && !command_closes_tools,
            retry_deferred_configuration: !closed
                && command.is_none()
                && !binding_lost
                && !commands_waiting,
            task_delivery: if self.execution_state == ExecutionState::Failed {
                TaskDeliveryGate::Unavailable
            } else if task_foreground_free && !input_active && !steering_active && !turn_queued {
                TaskDeliveryGate::Open
            } else {
                TaskDeliveryGate::Waiting
            },
            request_restart: !closed
                && !restart_active
                && !storage_failed
                && self.execution_state != ExecutionState::Failed
                && observation_closed,
            restart_idle,
            finish_shutdown: closed
                && shutdown_complete
                && !restart_active
                && restart_idle
                && !automatic_publication_active
                && !check_tools_queued
                && !shutdown_blocked,
        }
    }
}

fn dispatch_allows_command(turn: &ActiveTurn, queue_only: bool) -> bool {
    // Both the handoff and the native transaction can independently report a lost send.
    if matches!(turn.handoff, TurnDispatch::Lost) {
        return false;
    }
    match turn.transaction.dispatch_stage() {
        DispatchStage::Settled => true,
        DispatchStage::Lost => false,
        DispatchStage::Unsent | DispatchStage::InFlight => queue_only,
    }
}
