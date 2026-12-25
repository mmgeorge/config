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
    #[derive(serde::Serialize)]
    struct Acknowledgment<'a> {
        runtime_epoch: &'a str,
    }
    let acknowledgment = SessionEvent::new(
        handle.services.view.session_id().to_owned(),
        forge_protocol::contract::SessionEventName::PublicationConfirmed,
        Acknowledgment {
            runtime_epoch: &payload.snapshot.runtime_epoch,
        },
    )?;
    sink.send_response(Response::success(request.id, payload)?)
        .await?;
    // The response has already completed; a lost confirmation must never produce a second RPC reply.
    let attached = handle.services.editor.confirm_reconnect(
        &snapshot.lease,
        Some(sink.for_events()),
    );
    drop(snapshot.lease);
    let outcome = match attached {
        Ok(()) => sink.send_event(acknowledgment).await.map_err(crate::HarnessError::from),
        Err(error) => Err(error.into()),
    };
    if let Err(error) = outcome {
        tracing::warn!(session_id = handle.services.view.session_id(), %error, "could not confirm editor reconnect");
    }
    Ok(())
}
