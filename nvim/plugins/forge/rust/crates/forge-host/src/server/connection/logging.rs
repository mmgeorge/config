//! Record request and delivery diagnostics for one channel.

use {
  crate::rpc::IncomingRequest,
  forge_protocol::{RpcRequest, credit::Consumption, outbound::FrameTrace},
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

pub(super) fn record_write(trace: &FrameTrace, bytes: usize, written: bool) {
  match trace {
    FrameTrace::Response { request_id, span, error_code, part } => span.in_scope(|| {
      log_response(*request_id, error_code.as_deref(), *part, bytes, written);
    }),
    FrameTrace::Notification { session_id, event } if written => {
      tracing::trace!(
          target: "forge::record",
          event_name = "ipc.notification",
          direction = "outgoing",
          session_id,
          event,
          bytes,
      );
    },
    FrameTrace::Other if written => {
      tracing::trace!(
          target: "forge::record",
          event_name = "ipc.message",
          direction = "outgoing",
          bytes,
      );
    },
    FrameTrace::Notification { .. } | FrameTrace::Other => {},
  }
}

fn log_response(
  request_id: u64,
  error_code: Option<&str>,
  part: bool,
  bytes: usize,
  written: bool,
) {
  if !written {
    tracing::warn!(
      target: "forge::record",
      event_name = "ipc.response.write_failed",
      direction = "outgoing",
      request_id, bytes, part, error_code,
    );
    return;
  }
  if let Some(error_code) = error_code {
    tracing::error!(
      target: "forge::record",
      event_name = "ipc.request.failed",
      direction = "outgoing",
      request_id, bytes, error_code,
      succeeded = false,
    );
    return;
  }
  tracing::trace!(
    target: "forge::record",
    event_name = if part { "ipc.response.part" } else { "ipc.response" },
    direction = "outgoing",
    request_id, bytes,
    succeeded = true,
  );
}
