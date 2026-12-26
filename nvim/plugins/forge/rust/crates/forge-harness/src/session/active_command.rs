//! Track the active session command and its next result.

use super::command::{Command, ConfigurationChange, PermissionChange};
use super::command_queue::QueuedCommand;
use super::input_command::{AttachmentAvailability, InputCommandRun};
use super::services::SessionServices;
use super::task_command::{TaskCommandEvent, TaskCommandRun};
use super::turn_command::{TurnCommandEvent, TurnCommandRun};
use super::turn_stop::TurnStatus;

/// Own exactly one caller command while its asynchronous stages progress.
pub(super) enum ActiveCommand {
    /// The task command retains collection, atomic mutation, and journaled input scheduling.
    Task(Box<TaskCommandRun>),
    /// Input admission/editing has a finite preparation and commit boundary.
    Input(InputCommandRun),
    /// The session applies local settings synchronously.
    Configuration(QueuedCommand),
    /// Execution permission changes retain collection, commit, and replacement handoff stages.
    Turn(Box<TurnCommandRun>),
}

impl ActiveCommand {
    /// Identify commands whose pending work can be retired by an explicit Stop.
    pub(super) fn can_stop(&self) -> bool {
        match self {
            Self::Task(run) => run.can_stop(),
            Self::Turn(run) => run.can_stop(),
            _ => false,
        }
    }

    /// Permit a command's exact replacement request without reopening its prior invocation's tool gate.
    pub(super) fn allows_prompt(&self, work: uuid::Uuid) -> bool {
        match self {
            Self::Turn(run) => run.allows_prompt(work),
            Self::Task(_) | Self::Input(_) | Self::Configuration(_) => false,
        }
    }
    /// Close new invocation tools only for stages that require execution quiescence.
    pub(super) fn closes_tool_admission(&self) -> bool {
        match self {
            Self::Turn(run) => run.closes_tool_admission(),
            Self::Task(run) => run.closes_tool_admission(),
            Self::Input(_) | Self::Configuration(_) => false,
        }
    }
    /// Report whether this command is a compaction whose attempt has yet to start.
    pub(super) fn compaction_waiting(&self) -> bool {
        match self {
            Self::Turn(run) => run.compaction_waiting(),
            Self::Task(_) | Self::Input(_) | Self::Configuration(_) => false,
        }
    }

    /// Install the domain stage after the command's active revision commits.
    pub(super) fn start(
        command: QueuedCommand,
        services: &SessionServices,
        has_request: bool,
    ) -> Self {
        match &command.request.command {
            Command::Task(_) => Self::Task(Box::new(TaskCommandRun::start(command, services))),
            Command::Input { .. } => Self::Input(InputCommandRun::start(
                command,
                services.view.input.workspace(),
            )),
            Command::ConfigureSession(ConfigurationChange::Permission(
                PermissionChange::SetCheckEditing { enabled },
            )) => {
                let current = services
                    .view
                    .check_editing
                    .load(std::sync::atomic::Ordering::Acquire);
                if !has_request || *enabled == current {
                    return Self::Configuration(command);
                }
                Self::Turn(Box::new(TurnCommandRun::start(command, services)))
            }
            Command::Rollback(_)
            | Command::CompactContext(_)
            | Command::ConfigureSession(
                ConfigurationChange::Settings(_)
                | ConfigurationChange::Permission(PermissionChange::ExecutionPolicy { .. }),
            ) => Self::Turn(Box::new(TurnCommandRun::start(command, services))),
            Command::ConfigureSession(ConfigurationChange::Permission(
                PermissionChange::ToggleTuiTest,
            )) => Self::Configuration(command),
            Command::CancelExchange(request) if !request.steering.is_empty() => {
                Self::Turn(Box::new(TurnCommandRun::start(command, services)))
            }
            Command::CancelExchange(_) => unreachable!("the session handles Stop directly"),
        }
    }

    /// Get the command so duplicate requests can share its reply.
    pub(super) fn queued_mut(&mut self) -> &mut QueuedCommand {
        match self {
            Self::Task(run) => &mut run.command,
            Self::Input(run) => &mut run.command,
            Self::Configuration(command) => command,
            Self::Turn(run) => &mut run.command,
        }
    }

    /// Find the active request a retry identifies, including input awaiting native handoff.
    pub(super) fn command_for_retry(
        &mut self,
        id: &super::command::CommandId,
    ) -> Option<&mut QueuedCommand> {
        let command = match self {
            Self::Turn(run) => match run.handoff_input.as_mut() {
                Some(input) if input.command.request.id == *id => &mut input.command,
                _ => &mut run.command,
            },
            other => other.queued_mut(),
        };
        (command.request.id == *id).then_some(command)
    }

    /// Apply confirmed dispatch to the task operation awaiting its exact handoff.
    pub(super) fn confirm_input_send(
        &mut self,
        work: uuid::Uuid,
        confirmation: &forge_provider_api::submission::SendConfirmation,
    ) {
        match self {
            Self::Task(run) => run.confirm_input_send(work, confirmation),
            Self::Input(_) | Self::Configuration(_) | Self::Turn(_) => {}
        }
    }

    /// Fail the dispatch wait if its request ends without confirmed transport handoff.
    pub(super) fn input_send_unconfirmed(&mut self, work: uuid::Uuid) {
        match self {
            Self::Task(run) => run.input_send_unconfirmed(work),
            Self::Turn(run) => run.turn_not_started(work),
            Self::Input(_) | Self::Configuration(_) => {}
        }
    }

    /// Fail the dispatch wait with the turn's own cause when it ended before its handoff began.
    pub(super) fn input_send_refused(&mut self, work: uuid::Uuid, cause: String) {
        match self {
            Self::Task(run) => run.input_send_refused(work, cause),
            Self::Turn(run) => run.turn_not_started(work),
            Self::Input(_) | Self::Configuration(_) => {}
        }
    }

    /// Await one fact without blocking the driver's provider event or command intake.
    pub(super) async fn next(
        &mut self,
        status: &TurnStatus,
        collection: &TurnStatus,
        task_send: super::task_command::TaskSendGate,
        steering_active: bool,
    ) -> CommandEvent {
        match self {
            Self::Task(run) => CommandEvent::Task(run.next(collection.clone(), task_send).await),
            Self::Input(run) => CommandEvent::Input(run.next().await),
            Self::Configuration(_) => CommandEvent::Configuration,
            Self::Turn(run) => {
                if let Some(input) = run.handoff_input.as_mut() {
                    return CommandEvent::Input(input.next().await);
                }
                CommandEvent::Turn(run.next(status, collection, steering_active).await)
            }
        }
    }
}

/// Route an identified asynchronous result back to the matching active command stage.
pub(super) enum CommandEvent {
    /// The task command has a correlated collection, commit, or input scheduling fact.
    Task(TaskCommandEvent),
    /// The session can apply the new settings.
    Configuration,
    /// The provider command has a new result.
    Turn(TurnCommandEvent),
    /// Recheck attachments before accepting the input.
    Input(AttachmentAvailability),
}
