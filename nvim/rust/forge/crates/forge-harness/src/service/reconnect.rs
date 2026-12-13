//! Return a coherent owner snapshot before releasing its output lease.

use super::*;

/// Send the current state before attaching the reconnecting transport to live notifications.
pub(super) async fn respond(
    controller: &SessionController,
    request: Request,
    sink: &MessageSender,
) -> Result<()> {
    let cursor = match request.params.get("publication_cursor") {
        None | Some(Value::Null) => None,
        Some(value) => match value.as_u64().filter(|value| *value > 0) {
            Some(cursor) => Some(cursor),
            None => {
                sink.send_response(Response::failure(
                    request.id,
                    "reconnect_invalid_cursor",
                    "Publication cursor must be a positive integer",
                ))
                .await?;
                return Ok(());
            }
        },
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
    #[derive(serde::Deserialize, Default, serde::Serialize)]
    struct Publication {
        receipt_id: Option<String>,
        after: Option<u64>,
        through: Option<u64>,
    }
    #[derive(serde::Deserialize)]
    struct Snapshot {
        owner_publication: Option<Publication>,
        runtime_epoch: Option<String>,
    }
    #[derive(serde::Serialize)]
    struct Acknowledgment {
        #[serde(flatten)]
        publication: Publication,
        runtime_epoch: Option<String>,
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
    let snapshot = <Snapshot as serde::Deserialize>::deserialize(&payload)?;
    let acknowledgment = serde_json::to_value(Acknowledgment {
        publication: snapshot.owner_publication.unwrap_or_default(),
        runtime_epoch: snapshot.runtime_epoch,
    })?;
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
    if let Err(error) = sink
        .send_event(SessionEvent {
            session_id: controller.observer.session_id().to_owned(),
            event: "publication_confirmed".into(),
            payload: acknowledgment,
        })
        .await
    {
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
