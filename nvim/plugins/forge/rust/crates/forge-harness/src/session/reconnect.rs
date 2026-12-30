//! Capture editor state for an ordered reconnect response.

use forge_protocol::{CommandOutput, DeliveryError, outbound};
use tokio::sync::oneshot;
use crate::session::input::SessionInputQueue;
use super::output::OutputError;

/// Deliver a snapshot to the requesting connection before attaching it.
pub(crate) struct ReconnectRequest {
  pub(crate) id: u64,
  pub(crate) transport: outbound::Sender,
  pub(crate) span: tracing::Span,
  pub(crate) completion: oneshot::Sender<Result<(), ReconnectError>>,
}

/// Bind the input revision to the event cursor at snapshot capture.
#[derive(serde::Serialize)]
struct ReconnectResponse {
  #[serde(flatten)]
  snapshot: crate::session::LiveSessionSnapshot,
  input: crate::session::input::InputSnapshot,
  #[serde(rename = "live_publication")]
  event_cursor: crate::protocol::input::EventCursor<uuid::Uuid>,
}

/// Distinguish reconnect admission from snapshot, storage and output failures.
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
  Editor(#[from] OutputError),
  #[error(transparent)]
  Delivery(#[from] DeliveryError),
}

impl ReconnectError {
  /// Get a stable transport code without exposing native or storage details.
  pub(crate) fn code(&self) -> &'static str {
    match self {
      Self::SessionClosed => "reconnect_owner_closed",
      Self::QueueFull => "reconnect_queue_full",
      Self::ReplyLost => "reconnect_observation_lost",
      Self::Snapshot(_) => "reconnect_snapshot_unavailable",
      Self::Editor(OutputError::ReconnectExpired) => "reconnect_expired",
      Self::Editor(
        OutputError::IdentityConflict
        | OutputError::SessionMismatch
        | OutputError::SequenceExhausted
        | OutputError::Unavailable
        | OutputError::Codec(_),
      ) => "reconnect_publication_unavailable",
      Self::Delivery(DeliveryError::Encode(_)) => "result_encoding_failed",
      Self::Delivery(DeliveryError::Send(_)) => "internal_error",
    }
  }
}

/// Capture state at a coherent boundary in the editor event stream.
pub(super) fn capture(
  snapshot: crate::error::Result<crate::session::LiveSessionSnapshot>,
  inputs: &SessionInputQueue,
  event_cursor: crate::protocol::input::EventCursor<uuid::Uuid>,
) -> Result<CommandOutput, ReconnectError> {
  Ok(CommandOutput::encode(ReconnectResponse {
    snapshot: snapshot.map_err(ReconnectError::Snapshot)?,
    input: inputs.snapshot().map_err(ReconnectError::Snapshot)?,
    event_cursor,
  })?)
}
