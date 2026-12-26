//! Send a session snapshot before releasing its output lease.

use super::*;

/// Send current state before attaching the reconnecting editor to live events.
pub(super) async fn respond(
    handle: &SessionHandle,
    request: Request,
    sink: &MessageSender,
) -> Result<()> {
    let snapshot = match handle.sender.reconnect_snapshot().await {
        Ok(snapshot) => snapshot,
        Err(error) => {
            sink.send_response(Response::failure(
                request.id,
                error.code(),
                error.to_string(),
            ))
            .await?;
            return Ok(());
        }
    };
    let payload = snapshot.response;
    sink.send_response(Response::success(request.id, payload)?)
        .await?;
    if let Err(error) = handle
        .services
        .editor
        .confirm_reconnect(&snapshot.lease, Some(sink.for_events()))
    {
        tracing::warn!(session_id = handle.services.view.session_id(), %error, "could not confirm editor reconnect");
    }
    Ok(())
}
