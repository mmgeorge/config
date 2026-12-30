//! Route reconnect requests to ordered session output.

use super::*;
use crate::session::{ReconnectError, ReconnectRequest, session_queue::SessionEvent};

/// Request a snapshot followed by live events on the requesting connection.
pub(super) async fn respond(
  handle: &Session,
  request: Request,
  sink: &outbound::Sender,
) -> Result<()> {
  let (completion, response) = tokio::sync::oneshot::channel();
  let event = SessionEvent::Reconnect(ReconnectRequest {
    id: request.id,
    transport: sink.clone(),
    span: tracing::Span::current(),
    completion,
  });
  let result = match handle.inbox.try_send(event) {
    Ok(()) => response.await.unwrap_or(Err(ReconnectError::ReplyLost)),
    Err(tokio::sync::mpsc::error::TrySendError::Full(_)) => Err(ReconnectError::QueueFull),
    Err(tokio::sync::mpsc::error::TrySendError::Closed(_)) => Err(ReconnectError::SessionClosed),
  };
  match result {
    Ok(()) => Ok(()),
    Err(ReconnectError::Delivery(error)) => Err(error.into()),
    Err(error) => {
      CommandOutput::failure(error.code(), error.to_string()).send(request.id, sink).await?;
      Ok(())
    },
  }
}
