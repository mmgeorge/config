//! Send a session snapshot before releasing its output lease.

use super::*;

/// Send current state before attaching the reconnecting editor to live events.
pub(super) async fn respond(
  handle: &SessionHandle,
  request: Request,
  sink: &outbound::Sender,
) -> Result<()> {
  let snapshot = match handle.sender.reconnect_snapshot().await {
    Ok(snapshot) => snapshot,
    Err(error) => {
      CommandOutput::failure(error.code(), error.to_string()).send(request.id, sink).await?;
      return Ok(());
    },
  };
  CommandOutput::encode(snapshot.response)?.send(request.id, sink).await?;
  if let Err(error) = handle
    .services
    .editor
    .confirm_reconnect(&snapshot.lease, Some(sink.clone()))
  {
    tracing::warn!(session_id = handle.services.view.session_id(), %error, "could not confirm editor reconnect");
  }
  Ok(())
}
