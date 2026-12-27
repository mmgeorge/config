use {
  super::Server,
  crate::error::{Context, Result},
  forge_protocol::{
    credit::ReceiveCredit,
    outbound::{self, FrameTrace, MessageReceiver, MessageSender, RequestTrace},
  },
  std::sync::Arc,
  tokio::{io::{AsyncWrite, AsyncWriteExt}, sync::oneshot, task::JoinHandle},
};

impl Server {
  pub(super) fn start_writer(
    &mut self,
    output: impl AsyncWrite + Unpin + Send + 'static,
    handshake: Vec<u8>,
    initialize_trace: Arc<RequestTrace>,
  ) -> (MessageSender, JoinHandle<Result<()>>) {
    let (sink, stream) = outbound::channel();
    let writer_credit = Arc::clone(&self.credit);
    let (writer_stop, stopped) = oneshot::channel();
    let writer = tokio::spawn(async move {
      tokio::select! {
          result = write_messages(output, stream, writer_credit, handshake, initialize_trace) => result,
          _ = stopped => crate::error::bail!("Forge writer stopped before output drained"),
      }
    });
    self.writer_stop = Some(writer_stop);
    (sink, writer)
  }
}

async fn write_messages<Output: AsyncWrite + Unpin>(
  mut output: Output,
  mut stream: MessageReceiver,
  credit: Arc<ReceiveCredit>,
  handshake: Vec<u8>,
  initialize: Arc<RequestTrace>,
) -> Result<()> {
  let written = write_frame(&mut output, &credit, &handshake).await;
  log_response(
    initialize.request_id,
    Some(&initialize),
    None,
    false,
    handshake.len(),
    written.is_ok(),
  );
  written?;
  tracing::info!(
      target: "forge::record",
      event_name = "ipc.connection.established",
      direction = "outgoing",
      method = "host.initialize",
  );
  while let Some(frame) = stream.recv().await? {
    let bytes = frame.bytes().len();
    let written = write_frame(&mut output, &credit, frame.bytes()).await;
    match frame.trace() {
      FrameTrace::Response {
        request_id,
        request,
        error_code,
        part,
      } => log_response(
        *request_id,
        request.as_deref(),
        error_code.as_deref(),
        *part,
        bytes,
        written.is_ok(),
      ),
      FrameTrace::Notification { session_id, event } if written.is_ok() => {
        tracing::trace!(
            target: "forge::record",
            event_name = "ipc.notification",
            direction = "outgoing",
            session_id,
            event,
            bytes,
        );
      },
      FrameTrace::Other if written.is_ok() => {
        tracing::trace!(
            target: "forge::record",
            event_name = "ipc.message",
            direction = "outgoing",
            bytes,
        );
      },
      FrameTrace::Notification { .. } | FrameTrace::Other => {},
    }
    written?;
    if frame.is_terminal() {
      break;
    }
  }
  Ok(())
}

pub(super) fn log_response(
  request_id: u64,
  request: Option<&RequestTrace>,
  error_code: Option<&str>,
  part: bool,
  bytes: usize,
  written: bool,
) {
  let session_id = request
    .and_then(|request| request.session_id.as_deref())
    .unwrap_or("global");
  let method = request.map(|request| request.method.as_str());
  let elapsed_ms = request.map(|request| request.received.elapsed().as_millis() as u64);
  if written {
    tracing::trace!(
        target: "forge::record",
        event_name = if part { "ipc.response.part" } else { "ipc.response" },
        direction = "outgoing",
        request_id, session_id, method, bytes, elapsed_ms, error_code,
        succeeded = error_code.is_none(),
    );
  }
  else {
    tracing::warn!(
        target: "forge::record",
        event_name = "ipc.response.write_failed",
        direction = "outgoing",
        request_id, session_id, method, bytes, elapsed_ms, part, error_code,
    );
  }
}

async fn write_frame<Output: AsyncWrite + Unpin>(
  output: &mut Output,
  credit: &ReceiveCredit,
  frame: &[u8],
) -> Result<()> {
  credit.reserve(frame.len()).await?;
  output.write_all(frame).await?;
  output.flush().await.context("flush Forge output")
}
