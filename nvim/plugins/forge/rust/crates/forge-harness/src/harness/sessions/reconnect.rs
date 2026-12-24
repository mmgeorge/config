//! Send a session snapshot before releasing its output lease.

use super::*;

/// Send the current state before attaching the reconnecting transport to live notifications.
pub(super) async fn respond(
    handle: &SessionHandle,
    request: Request,
    sink: &MessageSender,
) -> Result<()> {
    #[derive(Deserialize)]
    struct Reconnect {
        publication_cursor: Option<std::num::NonZeroU64>,
    }
    let cursor = match request.decode_params::<Option<Reconnect>>() {
        Ok(query) => query
            .and_then(|query| query.publication_cursor)
            .map(std::num::NonZeroU64::get),
        Err(_) => {
            sink.send_response(Response::failure(
                request.id,
                "reconnect_invalid_cursor",
                "Publication cursor must be a positive integer",
            ))
            .await?;
            return Ok(());
        }
    };
    let snapshot = match handle.sender.reconnect_snapshot(cursor).await {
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
        receipt_id: Option<&'a str>,
        after: Option<u64>,
        through: Option<u64>,
        runtime_epoch: &'a str,
    }
    let acknowledgment = SessionEvent::new(
        handle.services.observer.session_id().to_owned(),
        forge_protocol::contract::SessionEventName::PublicationConfirmed,
        Acknowledgment {
            receipt_id: None,
            after: None,
            through: None,
            runtime_epoch: &payload.snapshot.runtime_epoch,
        },
    )?;
    sink.send_response(Response::success(request.id, payload)?)
        .await?;
    // The response has already completed; a lost confirmation must never produce a second RPC reply.
    if handle
        .sender
        .confirm_reconnect_to(snapshot.lease, Some(sink.clone()))
        .await
        .is_err()
    {
        return Ok(());
    }
    let _ = sink.send_event(acknowledgment).await;
    Ok(())
}
