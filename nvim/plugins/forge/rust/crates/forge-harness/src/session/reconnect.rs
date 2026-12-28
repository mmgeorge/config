//! Pause outgoing session updates until the reconnect response is sent.

use crate::session::input::SessionInputQueue;
use super::{
  output::{OutputError, ReconnectLease},
  SessionView, SessionOutput,
};

/// Keep the output lease through the response send.
pub(crate) struct ReconnectSnapshot {
  pub(crate) response: ReconnectResponse,
  pub(crate) lease: ReconnectLease,
}

/// Bind the input revision to the event cursor held by the reconnect lease.
#[derive(serde::Serialize)]
pub(crate) struct ReconnectResponse {
  #[serde(flatten)]
  pub(crate) snapshot: crate::session::LiveSessionSnapshot,
  pub(crate) input: crate::session::input::InputSnapshot,
  #[serde(rename = "live_publication")]
  pub(crate) event_cursor: crate::protocol::input::EventCursor<uuid::Uuid>,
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
}

impl ReconnectError {
  /// Get a stable transport code without exposing native or storage details.
  pub(crate) fn code(&self) -> &'static str {
    match self {
      Self::SessionClosed => "reconnect_owner_closed",
      Self::QueueFull => "reconnect_queue_full",
      Self::ReplyLost => "reconnect_observation_lost",
      Self::Snapshot(_) => "reconnect_snapshot_unavailable",
      Self::Editor(OutputError::OutputBusy) => "reconnect_output_busy",
      Self::Editor(OutputError::ReconnectExpired) => "reconnect_expired",
      Self::Editor(
        OutputError::IdentityConflict
        | OutputError::SessionMismatch
        | OutputError::SequenceExhausted
        | OutputError::Unavailable
        | OutputError::Codec(_),
      ) => "reconnect_publication_unavailable",
    }
  }
}

/// Capture state at a coherent boundary in the editor event stream.
pub(super) fn capture(
  snapshot: impl FnOnce() -> crate::error::Result<crate::session::LiveSessionSnapshot>,
  view: &SessionView,
  output: &std::sync::Arc<SessionOutput>,
) -> Result<ReconnectSnapshot, ReconnectError> {
  let lease = output.lease_reconnect()?;
  let event_cursor = output.event_cursor();
  let snapshot = snapshot().map_err(ReconnectError::Snapshot)?;
  let input = view
    .get::<SessionInputQueue>()
    .snapshot()
    .map_err(ReconnectError::Snapshot)?;
  let response = ReconnectResponse {
    snapshot,
    input,
    event_cursor,
  };
  Ok(ReconnectSnapshot { response, lease })
}
