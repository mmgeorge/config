//! Run the background jobs that must finish before the provider restarts or the session closes.

use super::RunningInput;
use crate::error::Result;
use crate::session::{
    checkpoint_settlement::FinalCheckpointResult,
    command::CommandId,
    failure_action::FailureAction,
    input::send::InputCleanup,
    provider::ProviderError,
    services::{SessionServices, StopResources},
    turn_stop::StoppedWork,
};
use futures_util::FutureExt;
use tokio::task::{JoinError, JoinSet};

#[derive(Default)]
pub(super) struct CleanupJobs {
    /// Work left by turns that ended.
    pub(super) turns: JoinSet<EndedInput>,
    /// Work left by commands that failed or were stopped.
    pub(super) commands: JoinSet<StoppedCommand>,
    /// Work left by input that failed before its turn owned it.
    pub(super) inputs: JoinSet<StoppedInput>,
    /// Exchange to close when a failed restart leaves no turn to resume it.
    pub(super) failed_restart: Option<FailedRestart>,
}

impl CleanupJobs {
    /// Finish a failed command's work in the background.
    pub(super) fn stop_command(
        &mut self,
        command_id: CommandId,
        mut work: StoppedWork,
        services: &SessionServices,
    ) {
        let resources = services.stop_resources();
        self.commands.spawn(async move {
            let result = collect(&mut work, resources).await;
            StoppedCommand {
                command_id,
                work,
                result,
            }
        });
    }

    /// Finish a failed input's work in the background.
    pub(super) fn stop_input(&mut self, mut input: InputCleanup, services: &SessionServices) {
        let resources = services.stop_resources();
        self.inputs.spawn(async move {
            let result = collect(&mut input.work, resources).await;
            StoppedInput { input, result }
        });
    }

    pub(super) fn is_idle(&self) -> bool {
        self.turns.is_empty() && self.commands.is_empty() && self.inputs.is_empty()
    }

    /// Wait for the next finished job. Jobs that finished together arrive in field order.
    pub(super) async fn next(&mut self) -> FinishedCleanup {
        tokio::select! {
            biased;
            Some(ended) = self.turns.join_next() => FinishedCleanup::Turn(ended),
            Some(stopped) = self.commands.join_next() => FinishedCleanup::Command(stopped),
            Some(stopped) = self.inputs.join_next() => FinishedCleanup::Input(stopped),
            else => std::future::pending().await,
        }
    }
}

/// A panicked job reports its join error.
#[allow(
    clippy::large_enum_variant,
    reason = "The session loop consumes each result once without storing it."
)]
pub(super) enum FinishedCleanup {
    Turn(Result<EndedInput, JoinError>),
    Command(Result<StoppedCommand, JoinError>),
    Input(Result<StoppedInput, JoinError>),
}

/// What an ended input left for the session loop to apply.
pub(super) struct EndedInput {
    pub(super) action: FailureAction,
    pub(super) input: Option<RunningInput>,
    pub(super) original: crate::error::HarnessError,
    pub(super) cleanup: Result<(), ProviderError>,
    pub(super) catalog: Option<Box<crate::session::provider::ProviderSessionSettings>>,
    pub(super) updates: Vec<crate::session::updates::SessionUpdate>,
    /// The user pressed Stop, so the caller already has its answer.
    pub(super) stopped: bool,
    /// The stopped exchange's closing workspace, once its capture has finished.
    pub(super) closing_capture: Option<Result<FinalCheckpointResult>>,
    /// The provider thread is closed.
    pub(super) retired: bool,
    /// Why a Stop's native interrupt did not settle, worded for the user.
    pub(super) stop_failure: Option<(&'static str, String)>,
}

pub(super) struct StoppedCommand {
    pub(super) command_id: CommandId,
    pub(super) work: StoppedWork,
    pub(super) result: Result<(), ProviderError>,
}

pub(super) struct StoppedInput {
    pub(super) input: InputCleanup,
    pub(super) result: Result<(), ProviderError>,
}

/// Why the command that planned to restart an exchange could not.
pub(super) struct FailedRestart {
    pub(super) command: CommandId,
    pub(super) reason: Option<String>,
    pub(super) exchange: Option<crate::session::provider::ExchangeId>,
}

impl FailedRestart {
    pub(super) fn new(command: CommandId) -> Self {
        Self {
            command,
            reason: None,
            exchange: None,
        }
    }
}

/// Report a panic as an unknown provider result, so the session restarts the provider.
async fn collect(work: &mut StoppedWork, resources: StopResources) -> Result<(), ProviderError> {
    std::panic::AssertUnwindSafe(work.collect(resources))
        .catch_unwind()
        .await
        .unwrap_or(Err(ProviderError::MutationUnconfirmed))
}
