//! Record request and delivery diagnostics for one channel.

use {
  crate::rpc::IncomingRequest,
  forge_protocol::{RpcRequest, credit::Consumption, message::OutboundMessage},
  tracing::Span,
};

pub(super) fn record_read(incoming: &IncomingRequest, bytes: usize) {
  if incoming.request.method == Consumption::METHOD {
    return;
  }
  tracing::trace!(
    target: "forge::record",
    event_name = "ipc.request",
    direction = "incoming",
    request_id = incoming.request.id,
    method = %incoming.request.method,
    session_id = incoming.session_id.as_deref().unwrap_or("global"),
    bytes,
  );
}

pub(super) fn request_span(incoming: &IncomingRequest) -> Span {
  if incoming.request.method == Consumption::METHOD {
    return Span::none();
  }
  tracing::info_span!(
    target: "forge::record",
    "ipc.request",
    request_id = incoming.request.id,
    method = %incoming.request.method,
    session_id = incoming.session_id.as_deref().unwrap_or("global"),
  )
}

pub(super) fn record_established() {
  tracing::info!(
    target: "forge::record",
    event_name = "ipc.connection.established",
    direction = "outgoing",
  );
}

pub(super) fn record_write(message: &OutboundMessage, bytes: usize, encode_us: u128, written: bool) {
  match message {
    OutboundMessage::Response(response) => {
      let code = response.error().map(|error| error.code.as_str());
      log_response(response.id, code, bytes, encode_us, written);
    }
    OutboundMessage::Event(event) => tracing::trace!(
      target: "forge::record",
      event_name = "ipc.notification",
      direction = "outgoing",
      session_id = %event.session_id,
      event = %event.event,
      bytes, encode_us, written,
    ),
    OutboundMessage::RequestEvent(_) | OutboundMessage::DocumentEvent(_) => tracing::trace!(
      target: "forge::record",
      event_name = "ipc.message",
      direction = "outgoing",
      bytes, encode_us, written,
    ),
  }
}

fn log_response(
  request_id: u64,
  error_code: Option<&str>,
  bytes: usize,
  encode_us: u128,
  written: bool,
) {
  if !written {
    tracing::warn!(
      target: "forge::record",
      event_name = "ipc.response.write_failed",
      direction = "outgoing",
      request_id, bytes, encode_us, error_code,
    );
    return;
  }
  if let Some(error_code) = error_code {
    tracing::error!(
      target: "forge::record",
      event_name = "ipc.request.failed",
      direction = "outgoing",
      request_id, bytes, encode_us, error_code,
      succeeded = false,
    );
    return;
  }
  tracing::trace!(
    target: "forge::record",
    event_name = "ipc.response",
    direction = "outgoing",
    request_id, bytes, encode_us,
    succeeded = true,
  );
}
