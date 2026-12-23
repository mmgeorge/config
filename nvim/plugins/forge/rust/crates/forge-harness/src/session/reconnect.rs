//! Capture a coherent owner snapshot while a bounded lease pauses outbound publication.

use super::publication::{PublicationError, PublicationLease};
use super::services::ExecutionServices;

/// Keep response content and its output barrier together until transport reports complete admission.
pub(crate) struct ReconnectSnapshot {
    response: ReconnectResponse,
    confirmation: ReconnectConfirmation,
}

impl ReconnectSnapshot {
    /// Separate the complete RPC payload from its confirmation, which must survive the entire send.
    pub(crate) fn into_parts(self) -> (ReconnectResponse, ReconnectConfirmation) {
        (self.response, self.confirmation)
    }
}

/// Carry the output lease until the reconnect snapshot has been admitted.
pub(crate) struct ReconnectConfirmation {
    lease: PublicationLease,
}

/// Bind the input revision to the notification boundary held by the publication lease.
#[derive(serde::Serialize)]
pub(crate) struct ReconnectResponse {
    #[serde(flatten)]
    pub(crate) snapshot: crate::session::state::LiveSessionSnapshot,
    pub(crate) input: crate::session::input::InputSnapshot,
    pub(crate) live_publication: super::publication::LivePublication,
}

impl ReconnectConfirmation {
    /// Confirm that the admitted response still holds the current output lease.
    pub(super) fn confirm(self, services: &ExecutionServices) -> Result<(), ReconnectError> {
        services.publications.confirm_reconciliation(&self.lease)?;
        Ok(())
    }
}

/// Distinguish bounded reconnect admission from snapshot, storage, and transport-observation failures.
#[derive(Debug, thiserror::Error)]
pub(crate) enum ReconnectError {
    #[error("exchange owner is unavailable for reconnect")]
    OwnerClosed,
    #[error("exchange owner reconnect intake is full")]
    QueueFull,
    #[error("reconnect owner response was not observed")]
    ObservationLost,
    #[error("reconnect snapshot could not be captured")]
    Snapshot(#[source] crate::error::HarnessError),
    #[error(transparent)]
    Publication(#[from] PublicationError),
}

impl ReconnectError {
    /// Get a stable transport code without exposing native or storage details.
    pub(crate) fn code(&self) -> &'static str {
        match self {
            Self::OwnerClosed => "reconnect_owner_closed",
            Self::QueueFull => "reconnect_queue_full",
            Self::ObservationLost => "reconnect_observation_lost",
            Self::Snapshot(_) => "reconnect_snapshot_unavailable",
            Self::Publication(PublicationError::DeliveryInProgress) => "reconnect_output_busy",
            Self::Publication(PublicationError::ReconciliationExpired) => "reconnect_expired",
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
    snapshot: impl FnOnce() -> crate::error::Result<crate::session::state::LiveSessionSnapshot>,
    services: &ExecutionServices,
) -> Result<ReconnectSnapshot, ReconnectError> {
    let lease = services.publications.begin_reconciliation()?;
    let live_boundary = services.publications.live_boundary();
    let snapshot = snapshot().map_err(ReconnectError::Snapshot)?;
    let input = services
        .input
        .snapshot()
        .map_err(ReconnectError::Snapshot)?;
    let response = ReconnectResponse {
        snapshot,
        input,
        live_publication: live_boundary,
    };
    Ok(ReconnectSnapshot {
        response,
        confirmation: ReconnectConfirmation { lease },
    })
}
