use {
  crate::error::{Context, Result, ensure},
  forge_protocol::{
    MAX_PENDING_FRAMES,
    message::Response,
    outbound::{self, FrameTrace, MessageReceiver, MessageSender, RequestTrace},
  },
  std::{collections::VecDeque, sync::Arc},
  tokio::{io::{AsyncWrite, AsyncWriteExt}, sync::Semaphore, task::JoinHandle},
};

pub(super) struct Writer {
  sink: Option<MessageSender>,
  task: Option<JoinHandle<Result<()>>>,
  window: Arc<Semaphore>,
  rejections: VecDeque<(MessageSender, Response)>,
}

impl Writer {
  /// Queue the first response before any other producer can send or overtake it.
  pub(super) fn start(
    output: impl AsyncWrite + Unpin + Send + 'static,
    first: Response,
    trace: Arc<RequestTrace>,
  ) -> Result<Self> {
    let (sink, stream) = outbound::channel();
    sink.for_request(trace).try_send_control_response(first)?;
    let window = Arc::new(Semaphore::new(MAX_PENDING_FRAMES));
    let task = tokio::spawn(write_messages(output, stream, window.clone()));
    Ok(Self {
      sink: Some(sink),
      task: Some(task),
      window,
      rejections: VecDeque::new(),
    })
  }

  /// Write a single reply and wait for the flush before closing the stream.
  pub(super) async fn send_and_flush(
    mut output: impl AsyncWrite + Unpin,
    response: Response,
    trace: &RequestTrace,
  ) -> Result<()> {
    let bytes = outbound::encode(&response, forge_protocol::MAX_FRAME_BYTES)?;
    let written = write_bytes(&mut output, &bytes).await;
    log_response(
      response.id,
      Some(trace),
      response.error().map(|error| error.code.as_str()),
      false,
      bytes.len(),
      written.is_ok(),
    );
    written
  }

  pub(super) fn sink(&self) -> &MessageSender {
    self.sink.as_ref().expect("requests precede output shutdown")
  }

  pub(super) fn acknowledge(&mut self, frames: usize) -> Result<()> {
    // Only the reader releases permits. Concurrent writes can only increase the outstanding count.
    let outstanding = MAX_PENDING_FRAMES - self.window.available_permits();
    ensure!(frames > 0 && frames <= outstanding, "invalid Forge output acknowledgement");
    self.window.add_permits(frames);
    Ok(())
  }

  pub(super) fn reject(&mut self, response: Response, request: Option<Arc<RequestTrace>>) -> Result<()> {
    // Never block the reader behind replies waiting for editor acknowledgements.
    let sender = match request {
      Some(request) => self.sink().for_request(request),
      None => self.sink().clone(),
    };
    if self.rejections.is_empty() {
      match sender.try_send_control_response(response.clone()) {
        Ok(()) => return Ok(()),
        Err(error) if error.kind() == std::io::ErrorKind::WouldBlock => {}
        Err(error) => return Err(error.into()),
      }
    }
    self.rejections.push_back((sender, response));
    Ok(())
  }

  /// Keep reading acknowledgements while control replies wait for space.
  pub(super) async fn progress(&mut self) -> Result<()> {
    let Some(task) = &mut self.task else {
      return std::future::pending().await;
    };
    tokio::select! {
      result = task => {
        self.task.take();
        self.rejections.clear();
        result.context("Forge writer task failed")?
      }
      sent = send_rejection(&mut self.rejections) => {
        if sent.is_err() {
          self.rejections.clear();
        }
        sent.context("send Forge request rejection")
      }
    }
  }

  pub(super) fn finished(&self) -> bool {
    self.task.is_none()
  }

  pub(super) fn closing(&self) -> bool {
    self.sink.is_none()
  }

  pub(super) fn finish(&mut self) -> Option<MessageSender> {
    if !self.rejections.is_empty() {
      return None;
    }
    self.sink.take()
  }

  pub(super) async fn abort(&mut self) -> Result<()> {
    self.sink.take();
    self.rejections.clear();
    let Some(task) = self.task.take() else { return Ok(()) };
    task.abort();
    let stopped = tokio::time::timeout(std::time::Duration::from_millis(100), task).await
      .context("Forge writer did not stop within its cancellation deadline")?;
    match stopped {
      Err(error) if error.is_cancelled() => Ok(()),
      result => result.context("Forge writer task failed")?,
    }
  }
}

async fn write_messages<Output: AsyncWrite + Unpin>(
  mut output: Output,
  mut stream: MessageReceiver,
  window: Arc<Semaphore>,
) -> Result<()> {
  let mut first = true;
  while let Some(frame) = stream.recv().await? {
    let bytes = frame.bytes().len();
    window.acquire().await.expect("the writer never closes its semaphore").forget();
    let written = write_bytes(&mut output, frame.bytes()).await;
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
    if first {
      first = false;
      if let FrameTrace::Response { request: Some(request), .. } = frame.trace() {
        tracing::info!(
          target: "forge::record",
          event_name = "ipc.connection.established",
          direction = "outgoing",
          method = %request.method,
        );
      }
    }
    if frame.is_terminal() {
      break;
    }
  }
  Ok(())
}

fn log_response(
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

async fn write_bytes(output: &mut (impl AsyncWrite + Unpin), frame: &[u8]) -> Result<()> {
  output.write_all(frame).await?;
  output.flush().await.context("flush Forge output")
}

/// Keep the oldest response queued if another select branch wins before capacity returns.
async fn send_rejection(queue: &mut VecDeque<(MessageSender, Response)>) -> std::io::Result<()> {
  let Some((sender, response)) = queue.front() else {
    return std::future::pending().await;
  };
  sender.send_control_response_wait(response.clone()).await?;
  queue.pop_front();
  Ok(())
}
