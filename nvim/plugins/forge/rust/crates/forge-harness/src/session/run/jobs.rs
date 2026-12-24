//! Track asynchronous work until the session can restart or shut down.

use tokio::task::JoinSet;

use super::super::command::CommandId;
use super::super::publication::PublicationError;
use super::super::rollback_run::RollbackRecovery;
use super::{ActiveTurn, CollectedCancellation, CollectedInput, FailedForeground};

/// Own the background jobs whose results the session must collect before it restarts the provider
/// or shuts down.
///
/// `is_idle` is the only definition of "no background job is running", so a new job kind added
/// here is automatically one that restarts and shutdown wait for.
#[derive(Default)]
pub(super) struct RunningTasks {
    /// Collection jobs for turns that failed.
    pub(super) failed_turns: JoinSet<FailedForeground>,
    /// Native collection and host drain jobs for command stops.
    pub(super) stops: JoinSet<CollectedCancellation>,
    /// Recovery jobs for rollback commands.
    pub(super) rollbacks: JoinSet<(CommandId, RollbackRecovery)>,
    /// Response forwarding for turns the session started internally.
    pub(super) reply_jobs: JoinSet<(uuid::Uuid, Result<(), PublicationError>)>,
    /// Native collection and host drain jobs for input delivery stops.
    pub(super) input_stops: JoinSet<CollectedInput>,
}

impl RunningTasks {
    /// Get whether every background job has been collected.
    pub(super) fn is_idle(&self) -> bool {
        let Self {
            failed_turns,
            stops,
            rollbacks,
            reply_jobs,
            input_stops,
        } = self;
        failed_turns.is_empty()
            && stops.is_empty()
            && rollbacks.is_empty()
            && reply_jobs.is_empty()
            && input_stops.is_empty()
    }
}

/// Record work whose failure left provider state unknown, while the restart that replaces its
/// provider generation runs.
pub(super) enum FailedWork {
    /// An idle stream closed without invalidating any queued prompt.
    StreamClosed,
    /// A failed turn's collected runtime, kept so its native handles outlive the old generation.
    Turn(Box<ActiveTurn>),
    /// A stop that could not prove the provider idle, or a collection task that ended without
    /// reporting its result.
    Unknown,
}
