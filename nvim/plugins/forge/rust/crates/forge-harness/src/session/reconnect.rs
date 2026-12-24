//! Pause outgoing session updates until the reconnect response is sent.

use super::publication::{PublicationError, ReconnectLease};
use super::services::SessionServices;

/// Keep the output lease through the response send.
pub(crate) struct ReconnectSnapshot {
    pub(crate) response: ReconnectResponse,
    pub(crate) lease: ReconnectLease,
}

/// Bind the input revision to the notification boundary held by the publication lease.
#[derive(serde::Serialize)]
pub(crate) struct ReconnectResponse {
    #[serde(flatten)]
    pub(crate) snapshot: crate::session::LiveSessionSnapshot,
    pub(crate) input: crate::session::input::InputSnapshot,
    pub(crate) live_publication: super::publication::LivePublication,
}

/// Distinguish bounded reconnect admission from snapshot, storage, and transport-observation failures.
#[derive(Debug, thiserror::Error)]
pub(crate) enum ReconnectError {
    #[error("session is unavailable for reconnect")]
    SessionClosed,
    #[error("session reconnect queue is full")]
    QueueFull,
    #[error("session closed before it could respond to reconnect")]
    ReplyLost,
    #[error("reconnect snapshot could not be captured")]
    Snapshot(#[source] crate::error::HarnessError),
    #[error(transparent)]
    Publication(#[from] PublicationError),
}

impl ReconnectError {
    /// Get a stable transport code without exposing native or storage details.
    pub(crate) fn code(&self) -> &'static str {
        match self {
            Self::SessionClosed => "reconnect_owner_closed",
            Self::QueueFull => "reconnect_queue_full",
            Self::ReplyLost => "reconnect_observation_lost",
            Self::Snapshot(_) => "reconnect_snapshot_unavailable",
            Self::Publication(PublicationError::OutputBusy) => "reconnect_output_busy",
            Self::Publication(PublicationError::ReconnectExpired) => "reconnect_expired",
            Self::Publication(
                PublicationError::IdentityConflict
                | PublicationError::SessionMismatch
                | PublicationError::InvalidEvent
                | PublicationError::InvalidSequence
                | PublicationError::SequenceExhausted
                | PublicationError::Unavailable
                | PublicationError::Codec(_),
            ) => "reconnect_publication_unavailable",
        }
    }
}

/// Capture state at a coherent boundary in the live publication queue.
pub(super) fn capture(
    snapshot: impl FnOnce() -> crate::error::Result<crate::session::LiveSessionSnapshot>,
    services: &SessionServices,
) -> Result<ReconnectSnapshot, ReconnectError> {
    let lease = services.publications.lease_reconnect()?;
    let live_boundary = services.publications.live_boundary();
    let snapshot = snapshot().map_err(ReconnectError::Snapshot)?;
    let input = services
        .observer.input
        .snapshot()
        .map_err(ReconnectError::Snapshot)?;
    let response = ReconnectResponse {
        snapshot,
        input,
        live_publication: live_boundary,
    };
    Ok(ReconnectSnapshot { response, lease })
}
