//! Decide which work may start during the current session step.

use super::*;
use crate::session::SendStage;
use crate::session::task_command::TaskSendGate;

/// Commands that can interrupt a pending send or change the queue during cleanup.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum NextCommand {
    /// The next command cancels the exchange.
    Cancel,
    /// Change the input queue without contacting the provider.
    QueueOnly,
    /// The next command is any other kind.
    Other,
}

impl NextCommand {
    /// Require the provider for retries because it must confirm whether earlier input arrived.
    fn classify(command: &Command) -> Self {
        use crate::session::command::TaskCommand;
        use crate::session::input::InputAction;
        match command {
            Command::CancelExchange(_) | Command::Task(TaskCommand::Pause(_)) => Self::Cancel,
            Command::Input { action: InputAction::Retry { .. }, .. }
            | Command::ContinueWorkflow(_)
            | Command::Rollback(_)
            | Command::ConfigureSession(_)
            | Command::CompactContext(_)
            | Command::Task(_) => Self::Other,
            Command::Input { .. } => Self::QueueOnly,
        }
    }
}

/// Select a queued command without holding a borrow across dequeue.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(super) enum CommandStart {
    /// Start the first queued command.
    Head,
    /// Interrupt with this exact queued Stop.
    Stop(u64),
}

/// Work allowed until the session, queue or provider next changes.
pub(super) struct AllowedWork {
    /// The next queued turn may start.
    pub(super) start_turn: bool,
    /// The active turn can start new jobs.
    pub(super) start_turn_jobs: bool,
    /// Question tool callbacks may open.
    pub(super) open_question_tools: bool,
    /// A deferred approval timeout may start its turn.
    pub(super) start_approval_timeout: bool,
    /// A queued check tool call may run.
    pub(super) open_check_tools: bool,
    /// A deferred configuration change may be retried.
    pub(super) retry_deferred_configuration: bool,
    /// Whether a task can send its next prompt.
    pub(super) task_send: TaskSendGate,
    /// The provider event stream closed while the session was active.
    pub(super) request_restart: bool,
    /// No work still needs the current provider.
    pub(super) restart_idle: bool,
    /// Shutdown may finish once no wake is ready.
    pub(super) finish_shutdown: bool,
}

impl SessionLoop {
    /// Let Stop interrupt a send while ordinary commands wait.
    pub(super) fn select_command(
        &self,
        services: &SessionServices,
    ) -> Option<CommandStart> {
        let command = self.command.as_ref();
        let turn = self.foreground.as_ref();
        let binding_lost = services.binding_lost();
        let storage_failed = self.queue.commands.storage_unavailable();
        let restart_active = self.restart.active();
        let observation_closed = services.observer.session_events().is_closed();
        let head = self
            .queue
            .commands
            .next_command()
            .map(NextCommand::classify);
        let ready = self.provider_state == ProviderState::Ready;
        let stop_active_command = !self.queue.drained && ready && command.is_some_and(ActiveCommand::can_stop);
        let stop = if stop_active_command {
            self.queue.commands.pending_stop()
        } else if head == Some(NextCommand::Other) && self.provider_state != ProviderState::Failed
        {
            turn.filter(|turn| {
                matches!(
                    turn.transaction.send_stage(),
                    SendStage::Unsent | SendStage::InFlight
                ) && !matches!(turn.handoff, TurnSend::Lost)
            })
            .and_then(|turn| self.queue.commands.stop_for(turn.id))
        } else {
            None
        };
        let next = stop.map(|_| NextCommand::Cancel).or(head);
        let commands_waiting = next.is_some();
        let queue_only = matches!(next, Some(NextCommand::QueueOnly | NextCommand::Cancel));
        let failed_rejection =
            self.provider_state == ProviderState::Failed && command.is_none() && commands_waiting;
        let queue_during_cleanup = command.is_none()
            && !storage_failed
            && queue_only
            && (binding_lost
                || matches!(
                    self.provider_state,
                    ProviderState::Stopping
                        | ProviderState::Retiring
                        | ProviderState::Restarting
                ));
        let ordinary_start = command.is_none()
            && !restart_active
            && !observation_closed
            && !binding_lost
            && !matches!(
                self.provider_state,
                ProviderState::Stopping | ProviderState::Retiring
            )
            && (!self
                .inputs
                .prompt
                .as_ref()
                .is_some_and(InputSend::needs_session_control)
                || next == Some(NextCommand::Cancel))
            && next.is_some()
            && turn.is_none_or(|turn| can_run_during_send(turn, queue_only));
        if failed_rejection
            || queue_during_cleanup
            || ordinary_start
            || (stop_active_command && stop.is_some() && !storage_failed)
        {
            Some(stop.map_or(CommandStart::Head, CommandStart::Stop))
        } else {
            None
        }
    }

    pub(super) fn allowed_work(&self, services: &SessionServices) -> AllowedWork {
        let command = self.command.as_ref();
        let turn = self.foreground.as_ref();
        let binding_lost = services.binding_lost();
        let storage_failed = self.queue.commands.storage_unavailable();
        let restart_active = self.restart.active();
        let observation_closed = services.observer.session_events().is_closed();
        let ready = self.provider_state == ProviderState::Ready;
        let commands_waiting = self.queue.commands.next_command().is_some();

        let turn_queued = self.staged_turn.is_some();
        let input_active = self.inputs.prompt.is_some();
        let steering_active = !self.inputs.steering.is_empty();
        let command_closes_tools = command.is_some_and(ActiveCommand::closes_tool_admission);
        let command_blocks_jobs = turn.is_some_and(|turn| {
            command.is_some_and(|command| {
                command.closes_tool_admission() && !command.authorizes_foreground(turn.id)
            })
        });
        let check_tools_queued =
            !self.pending_checks.is_empty() || self.check_runs.queued_count() > 0;
        let shutdown_complete = self
            .shutdown
            .as_ref()
            .is_some_and(crate::session::shutdown::SessionShutdown::complete);
        let shutdown_blocked = !self.retained_rollbacks.is_empty()
            || !self.question_waits.is_idle()
            || !self.question_tools.is_empty();
        // Every rule that waits for background work reads this one definition, so a new kind of
        // job cannot be forgotten by one of them.
        let background_idle = self.tasks.is_idle() && self.check_runs.is_empty();
        let restart_idle = command.is_none()
            && turn.is_none()
            && (!turn_queued || binding_lost)
            && !input_active
            && !steering_active
            && background_idle;
        let provider_ready = ready && !storage_failed && !binding_lost;
        let tools_allowed = !self.queue.drained && provider_ready && !command_closes_tools;
        let foreground_free = turn.is_none() && self.tasks.failed_turns.is_empty() && provider_ready;
        // A task needs results from the previous exchange. A new prompt may race the interrupt.
        let task_foreground_free = foreground_free && self.tasks.stops.is_empty();
        let automatic_idle = !self.queue.drained
            && command.is_none()
            && !commands_waiting
            && turn.is_none()
            && !turn_queued
            && !input_active
            && !steering_active
            && provider_ready;
        AllowedWork {
            start_turn: foreground_free && turn_queued,
            start_turn_jobs: !self.queue.drained && !storage_failed && ready && !command_blocks_jobs,
            open_question_tools: tools_allowed && !self.queue.receiver.is_closed() && !restart_active,
            start_approval_timeout: automatic_idle && background_idle && !check_tools_queued,
            open_check_tools: tools_allowed,
            retry_deferred_configuration: !self.queue.drained
                && command.is_none()
                && !binding_lost
                && !commands_waiting,
            task_send: if self.provider_state == ProviderState::Failed {
                TaskSendGate::Unavailable
            } else if task_foreground_free && !input_active && !steering_active && !turn_queued {
                TaskSendGate::Open
            } else {
                TaskSendGate::Waiting
            },
            request_restart: !self.queue.drained
                && !restart_active
                && !storage_failed
                && self.provider_state != ProviderState::Failed
                && observation_closed,
            restart_idle,
            finish_shutdown: self.queue.drained
                && shutdown_complete
                && !restart_active
                && restart_idle
                && !check_tools_queued
                && !shutdown_blocked,
        }
    }
}

fn can_run_during_send(turn: &ActiveTurn, queue_only: bool) -> bool {
    // Both the handoff and the native transaction can independently report a lost send.
    if matches!(turn.handoff, TurnSend::Lost) {
        return false;
    }
    match turn.transaction.send_stage() {
        SendStage::Settled => true,
        SendStage::Lost => false,
        SendStage::Unsent | SendStage::InFlight => queue_only,
    }
}
