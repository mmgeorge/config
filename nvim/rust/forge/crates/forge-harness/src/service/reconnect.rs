//! Return a coherent owner snapshot before releasing its output lease.

use super::*;

/// Send the current state before attaching the reconnecting transport to live notifications.
pub(super) async fn respond(
    controller: &SessionController,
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
    let snapshot = match controller.exchange_owner.reconnect_snapshot(cursor).await {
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
    let (payload, confirmation) = snapshot.into_parts();
    #[derive(serde::Serialize)]
    struct Acknowledgment<'a> {
        receipt_id: Option<&'a str>,
        after: Option<u64>,
        through: Option<u64>,
        runtime_epoch: &'a str,
    }
    #[derive(serde::Serialize)]
    struct ConfirmationFailure {
        request_id: u64,
        code: &'static str,
    }
    #[derive(serde::Serialize)]
    struct LostAcknowledgment {
        request_id: u64,
        error: String,
    }
    let acknowledgment = SessionEvent::new(
        controller.observer.session_id().to_owned(),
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
    if let Err(error) = controller
        .exchange_owner
        .confirm_reconnect_to(confirmation, Some(sink.clone()))
        .await
    {
        controller.trace.record(
            controller.observer.session_id(),
            "exchange.reconnect.confirmation_failed",
            ConfirmationFailure {
                request_id: request.id,
                code: error.code(),
            },
        );
        return Ok(());
    }
    if let Err(error) = sink.send_event(acknowledgment).await {
        controller.trace.record(
            controller.observer.session_id(),
            "exchange.reconnect.acknowledgment_lost",
            LostAcknowledgment {
                request_id: request.id,
                error: error.to_string(),
            },
        );
    }
    Ok(())
}
