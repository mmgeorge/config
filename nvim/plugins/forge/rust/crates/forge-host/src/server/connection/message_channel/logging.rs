//! Record request and delivery diagnostics for one channel.

use {
  crate::rpc::IncomingRequest,
  forge_protocol::{RpcRequest, credit::Consumption, message::Response, outbound::FrameTrace},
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

pub(in crate::server::connection) fn request_span(incoming: &IncomingRequest) -> Span {
  if incoming.request.method == Consumption::METHOD {
    return Span::none();
  }
  span(incoming.request.id, &incoming.request.method, incoming.session_id.as_deref())
}

pub(super) fn span(id: u64, method: &str, session: Option<&str>) -> Span {
  tracing::info_span!(
    target: "forge::record",
    "ipc.request",
    request_id = id,
    method = %method,
    session_id = session.unwrap_or("global"),
  )
}

pub(super) fn record_write(trace: &FrameTrace, bytes: usize, first: bool, written: bool) {
  match trace {
    FrameTrace::Response { request_id, span, error_code, part } => span.in_scope(|| {
      log_response(*request_id, error_code.as_deref(), *part, bytes, written);
      if first && error_code.is_none() && written {
        tracing::info!(
          target: "forge::record",
          event_name = "ipc.connection.established",
          direction = "outgoing",
        );
      }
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
  if written {
    tracing::trace!(
        target: "forge::record",
        event_name = if part { "ipc.response.part" } else { "ipc.response" },
        direction = "outgoing",
        request_id, bytes, error_code,
        succeeded = error_code.is_none(),
    );
  }
  else {
    tracing::warn!(
        target: "forge::record",
        event_name = "ipc.response.write_failed",
        direction = "outgoing",
        request_id, bytes, part, error_code,
    );
  }
}

pub(super) fn record_failure(response: &Response, event: &'static str) {
  let Some(error) = response.error() else { return };
  tracing::error!(
      target: "forge::record",
      event_name = event,
      request_id = response.id,
      direction = "outgoing",
      error_code = %error.code,
  );
}
