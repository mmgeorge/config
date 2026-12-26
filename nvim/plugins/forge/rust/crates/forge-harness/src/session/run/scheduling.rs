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
            Command::Input {
                action: InputAction::Retry { .. },
                ..
            }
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
    pub(super) fn select_command(&self, services: &SessionServices) -> Option<CommandStart> {
        let command = self.command.as_ref();
        let turn = self.running_input.as_ref();
        let binding_lost = services.binding_lost();
        let storage_failed = self.queue.commands.storage_unavailable();
        let restart_active = self.provider.restart.active();
        let listener_closed = services.provider_events.current().is_closed();
        let head = self
            .queue
            .commands
            .next_command()
            .map(NextCommand::classify);
        let ready = self.provider.ready();
        let failed = self.provider.failed();
        let stop_active_command =
            !self.queue.drained && ready && command.is_some_and(ActiveCommand::can_stop);
        let stop = if stop_active_command {
            self.queue.commands.pending_stop()
        } else if head == Some(NextCommand::Other) && !failed {
            turn.filter(|turn| {
                matches!(
                    turn.send_stage(&services.view.timeline),
                    SendStage::Unsent | SendStage::InFlight
                )
            })
            .and_then(|turn| self.queue.commands.stop_for(turn.id))
        } else {
            None
        };
        let next = stop.map(|_| NextCommand::Cancel).or(head);
        let commands_waiting = next.is_some();
        let queue_only = matches!(next, Some(NextCommand::QueueOnly | NextCommand::Cancel));
        let failed_rejection = failed && command.is_none() && commands_waiting;
        let queue_during_cleanup = command.is_none()
            && !storage_failed
            && queue_only
            && (binding_lost
                || matches!(
                    self.provider.state,
                    ProviderState::Stopping | ProviderState::Retiring | ProviderState::Restarting
                ));
        let ordinary_start = command.is_none()
            && !restart_active
            && !listener_closed
            && !binding_lost
            && !matches!(
                self.provider.state,
                ProviderState::Stopping | ProviderState::Retiring
            )
            && (!self
                .inputs
                .prompt
                .as_ref()
                .is_some_and(InputSend::blocks_session_changes)
                || next == Some(NextCommand::Cancel))
            && next.is_some()
            && turn.is_none_or(|turn| {
                can_run_during_send(turn.send_stage(&services.view.timeline), queue_only)
            });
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
        let turn = self.running_input.as_ref();
        let binding_lost = services.binding_lost();
        let storage_failed = self.queue.commands.storage_unavailable();
        let restart_active = self.provider.restart.active();
        let listener_closed = services.provider_events.current().is_closed();
        let ready = self.provider.ready();
        let failed = self.provider.failed();
        let commands_waiting = self.queue.commands.next_command().is_some();

        let turn_queued = self.queued_input.is_some();
        let input_active = self.inputs.prompt.is_some();
        let steering_active = !self.inputs.steering.is_empty();
        let command_closes_tools = command.is_some_and(ActiveCommand::closes_tool_admission);
        let command_blocks_jobs = turn.is_some_and(|turn| {
            command.is_some_and(|command| {
                command.closes_tool_admission() && !command.allows_prompt(turn.id)
            })
        });
        let check_tools_queued = self.checks.queued();
        let shutdown_complete = self
            .shutdown
            .as_ref()
            .is_some_and(crate::session::shutdown::SessionShutdown::complete);
        let shutdown_blocked = !self.questions.tools_idle();
        // Every rule that waits for background work reads this one definition, so a new kind of
        // job cannot be forgotten by one of them.
        let background_idle = self.background_idle();
        let restart_idle = command.is_none()
            && turn.is_none()
            && (!turn_queued || binding_lost)
            && !input_active
            && !steering_active
            && background_idle;
        let provider_ready = ready && !storage_failed && !binding_lost;
        let tools_allowed = !self.queue.drained && provider_ready && !command_closes_tools;
        let input_idle = turn.is_none() && self.cleanup.turns.is_empty() && provider_ready;
        // A task needs results from the previous exchange. A new prompt may race the interrupt.
        let task_input_idle = input_idle && self.cleanup.commands.is_empty();
        let automatic_idle = !self.queue.drained
            && command.is_none()
            && !commands_waiting
            && turn.is_none()
            && !turn_queued
            && !input_active
            && !steering_active
            && provider_ready;
        AllowedWork {
            start_turn: input_idle && turn_queued,
            start_turn_jobs: !self.queue.drained
                && !storage_failed
                && ready
                && !command_blocks_jobs,
            open_question_tools: tools_allowed
                && !self.queue.receiver.is_closed()
                && !restart_active,
            start_approval_timeout: automatic_idle && background_idle && !check_tools_queued,
            open_check_tools: tools_allowed,
            retry_deferred_configuration: !self.queue.drained
                && command.is_none()
                && !binding_lost
                && !commands_waiting,
            task_send: if failed {
                TaskSendGate::Unavailable
            } else if task_input_idle && !input_active && !steering_active && !turn_queued {
                TaskSendGate::Open
            } else {
                TaskSendGate::Waiting
            },
            request_restart: !self.queue.drained
                && !restart_active
                && !storage_failed
                && !failed
                && listener_closed,
            restart_idle,
            finish_shutdown: self.queue.drained
                && shutdown_complete
                && !restart_active
                && restart_idle
                && !check_tools_queued
                && !shutdown_blocked,
        }
    }

    /// Commands that collect session work wait for check workers as well as provider work.
    pub(super) fn collection_status(&self) -> TurnStatus {
        // A request can fail after shutdown starts. Its worker must finish before
        // shutdown can close the same exchange.
        if self.shutdown.is_some() && !self.cleanup.turns.is_empty() {
            return TurnStatus::Local;
        }
        self.work_status(!self.checks.runs.is_empty())
    }

    /// Allow prompts to proceed while unrelated checks are running.
    pub(super) fn turn_status(&self) -> TurnStatus {
        self.work_status(false)
    }

    fn work_status(&self, checks_active: bool) -> TurnStatus {
        let scope = match self
            .running_input
            .as_ref()
            .and_then(|input| input.request.as_ref())
            .map_or(Ok(None), InputRequest::invocation_scope)
        {
            Ok(scope) => scope,
            Err(_) => return TurnStatus::Blocked,
        };
        let has_work = self.running_input.is_some()
            || self.queued_input.is_some()
            || !self.inputs.steering.is_empty()
            || !self.cleanup.inputs.is_empty()
            || checks_active;
        if !has_work {
            return TurnStatus::Idle;
        }
        match self.provider.state {
            ProviderState::Ready => scope.map_or(TurnStatus::Local, TurnStatus::Running),
            // Stop collects the request in the background. Wait for outstanding input
            // cleanup before shutdown, even if the provider is already retiring.
            ProviderState::Retiring if self.running_input.is_none() => TurnStatus::Local,
            ProviderState::Stopping
            | ProviderState::Retiring
            | ProviderState::Restarting
            | ProviderState::Failed(_) => TurnStatus::Blocked,
        }
    }

    pub(super) fn background_idle(&self) -> bool {
        self.cleanup.is_idle() && self.checks.runs.is_empty()
    }
}

fn can_run_during_send(send: SendStage, queue_only: bool) -> bool {
    match send {
        SendStage::Settled => true,
        SendStage::Lost => false,
        SendStage::Unsent | SendStage::InFlight => queue_only,
    }
}
