//! Keep the active command's typed stage and completion ownership together.

use super::agent_command::{AgentCommandEvent, AgentCommandRun};
use super::command::{Command, CommandFailure, ConfigurationChange, PermissionChange};
use super::input_command::{InputCommandRun, PreparedInput};
use super::native_command::{NativeCommandEvent, NativeCommandRun};
use super::queue::QueuedCommand;
use super::rollback_run::{RollbackEvent, RollbackRun};
use super::services::OwnerServices;
use super::task_command::{TaskCommandEvent, TaskCommandRun};
use super::transition::TurnStatus;

/// Own exactly one caller command while its asynchronous stages progress.
pub(super) enum ActiveCommand {
    /// Child commands retain their finite coordinator operation independently of its response waiters.
    Agent(Box<AgentCommandRun>),
    /// Rollback retains native collection and detached filesystem work.
    Rollback(Box<RollbackRun>),
    /// Task control retains collection, atomic mutation, and journaled input scheduling.
    Task(Box<TaskCommandRun>),
    /// Input admission/editing has a finite preparation and commit boundary.
    Input(InputCommandRun),
    /// Local configuration has a synchronous owner commit boundary.
    Configuration(QueuedCommand),
    /// Execution permission changes retain collection, commit, and replacement handoff stages.
    NativeCommand(Box<NativeCommandRun>),
}

impl ActiveCommand {
    /// Identify commands whose pending work can be retired by an explicit Stop.
    pub(super) fn can_stop(&self) -> bool {
        match self {
            Self::Task(run) => run.can_stop(),
            Self::NativeCommand(run) => run.can_stop(),
            _ => false,
        }
    }

    /// Permit a command's exact replacement foreground without reopening its prior invocation's tool gate.
    pub(super) fn authorizes_foreground(&self, work: uuid::Uuid) -> bool {
        match self {
            Self::NativeCommand(run) => run.authorizes_foreground(work),
            Self::Task(_)
            | Self::Rollback(_)
            | Self::Agent(_)
            | Self::Input(_)
            | Self::Configuration(_) => false,
        }
    }
    /// Transfer owner decisions without exposing the transition's writable state.
    pub(super) fn take_collection_signal(&mut self) -> Option<crate::broker::ForegroundSignal> {
        match self {
            Self::Task(run) => run.take_collection_signal(),
            Self::NativeCommand(run) => run.take_collection_signal(),
            Self::Rollback(run) => run.take_collection_signal(),
            Self::Agent(_) | Self::Input(_) | Self::Configuration(_) => None,
        }
    }
    /// Close new invocation tools only for stages that require execution quiescence.
    pub(super) fn closes_tool_admission(&self) -> bool {
        match self {
            Self::Rollback(run) => run.closes_tool_admission(),
            Self::NativeCommand(run) => run.closes_tool_admission(),
            Self::Task(run) => run.closes_tool_admission(),
            Self::Agent(_) | Self::Input(_) | Self::Configuration(_) => false,
        }
    }
    /// Report whether this command is a compaction whose attempt has yet to start.
    pub(super) fn compaction_waiting(&self) -> bool {
        match self {
            Self::NativeCommand(run) => run.compaction_waiting(),
            Self::Agent(_)
            | Self::Rollback(_)
            | Self::Task(_)
            | Self::Input(_)
            | Self::Configuration(_) => false,
        }
    }

    /// Install the domain stage after the command's active revision commits.
    pub(super) fn start(command: QueuedCommand, services: &OwnerServices) -> Self {
        match &command.record.request.command {
            Command::Agent(_) => Self::Agent(Box::new(AgentCommandRun::start(command, services))),
            Command::Rollback(_) => Self::Rollback(Box::new(RollbackRun::start(command, services))),
            Command::Task(_) | Command::ContinueWorkflow(_) => {
                Self::Task(Box::new(TaskCommandRun::start(command, services)))
            }
            Command::Input(_) => Self::Input(InputCommandRun::start(command, services)),
            Command::CompactContext(_)
            | Command::ConfigureSession(
                ConfigurationChange::Settings(_)
                | ConfigurationChange::Permission(PermissionChange::ExecutionPolicy { .. }),
            ) => Self::NativeCommand(Box::new(NativeCommandRun::start(command, services))),
            Command::ConfigureSession(
                ConfigurationChange::Permission(
                    PermissionChange::SetCheckEditing { .. } | PermissionChange::ToggleTuiTest,
                )
                | ConfigurationChange::CheckPreferences(_)
                | ConfigurationChange::InputTimeouts(_),
            ) => Self::Configuration(command),
            Command::CancelExchange(request) if !request.steering.is_empty() => {
                Self::NativeCommand(Box::new(NativeCommandRun::start(command, services)))
            }
            Command::CancelExchange(_) => unreachable!("Stop commits directly in the owner"),
        }
    }

    /// Get the current command's resolver owner for idempotent observer attachment.
    pub(super) fn queued_mut(&mut self) -> &mut QueuedCommand {
        match self {
            Self::Agent(run) => &mut run.command,
            Self::Rollback(run) => &mut run.command,
            Self::Task(run) => &mut run.command,
            Self::Input(run) => &mut run.command,
            Self::Configuration(command) => command,
            Self::NativeCommand(run) => &mut run.command,
        }
    }

    /// Attach a retry to the exact command, including a submit awaiting handoff.
    pub(super) fn observer_command(
        &mut self,
        id: &super::command::CommandId,
    ) -> &mut QueuedCommand {
        if let Self::NativeCommand(run) = self {
            if let Some(input) = run.handoff_input.as_mut()
                && input.command.record.request.id == *id
            {
                return &mut input.command;
            }
            return &mut run.command;
        }
        self.queued_mut()
    }

    /// Apply confirmed dispatch to the task operation awaiting its exact handoff.
    pub(super) fn observe_dispatch(
        &mut self,
        work: uuid::Uuid,
        confirmation: &forge_provider_api::submission::DispatchConfirmation,
    ) {
        match self {
            Self::Task(run) => run.observe_dispatch(work, confirmation),
            Self::Agent(_)
            | Self::Rollback(_)
            | Self::Input(_)
            | Self::Configuration(_)
            | Self::NativeCommand(_) => {}
        }
    }

    /// Fail the dispatch wait if its foreground ends without confirmed transport handoff.
    pub(super) fn dispatch_lost(&mut self, work: uuid::Uuid) {
        match self {
            Self::Task(run) => run.dispatch_lost(work),
            Self::NativeCommand(run) => run.dispatch_lost(work),
            Self::Agent(_) | Self::Rollback(_) | Self::Input(_) | Self::Configuration(_) => {}
        }
    }

    /// Fail the dispatch wait with the turn's own cause when it ended before its handoff began.
    pub(super) fn dispatch_refused(&mut self, work: uuid::Uuid, cause: String) {
        match self {
            Self::Task(run) => run.dispatch_refused(work, cause),
            Self::NativeCommand(run) => run.dispatch_lost(work),
            Self::Agent(_) | Self::Rollback(_) | Self::Input(_) | Self::Configuration(_) => {}
        }
    }

    /// Await one fact without blocking the driver's provider event or command intake.
    pub(super) async fn next(
        &mut self,
        foreground: &TurnStatus,
        collection: &TurnStatus,
        delivery: super::task_command::TaskDeliveryGate,
        steering_active: bool,
    ) -> CommandEvent {
        match self {
            Self::Agent(run) => CommandEvent::Agent(run.next().await),
            Self::Rollback(run) => CommandEvent::Rollback(run.next(collection.clone()).await),
            Self::Task(run) => CommandEvent::Task(run.next(collection.clone(), delivery).await),
            Self::Input(run) => CommandEvent::Input(run.next().await),
            Self::Configuration(_) => CommandEvent::Configuration,
            Self::NativeCommand(run) => {
                if let Some(input) = run.handoff_input.as_mut() {
                    return CommandEvent::Input(input.next().await);
                }
                // The replacement can adopt a queued steer only after its old delivery settles.
                if steering_active && run.preparing_steering_replacement() {
                    return std::future::pending().await;
                }
                let status = if run.preserves_checks() {
                    foreground
                } else {
                    collection
                };
                CommandEvent::NativeCommand(run.next(status.clone()).await)
            }
        }
    }
}

/// Route an identified asynchronous result back to the matching active command stage.
pub(super) enum CommandEvent {
    /// Child coordinator completion or its nonterminal observation deadline.
    Agent(AgentCommandEvent),
    /// Rollback collection or detached file work produced one retained fact.
    Rollback(RollbackEvent),
    /// Task control has a correlated collection, commit, or input scheduling fact.
    Task(TaskCommandEvent),
    /// A local configuration command is ready for its owner-controlled commit.
    Configuration,
    /// An internal policy transition has new identified evidence.
    NativeCommand(NativeCommandEvent),
    /// Prepared input evidence must be revalidated before committing input state.
    Input(Result<PreparedInput, CommandFailure>),
}
