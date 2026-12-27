use {
  crate::{
    HostError,
    error::{Context, Result, ensure},
    rpc::{IncomingRequest, ShutdownResult},
  },
  forge_protocol::{
    CommandTask, MAX_PENDING_FRAMES, RpcRequest, credit::Consumption, message::Response,
    outbound::{self, MessageReceiver, MessageSender},
  },
  std::{collections::VecDeque, sync::Arc},
  tokio::{io::AsyncWrite, sync::{Semaphore, oneshot}, task::JoinHandle, time::{Instant, timeout_at}},
  tracing::{Instrument, Span},
  writer::Writer,
};

mod logging;
mod reader;
mod writer;

pub(super) use {logging::request_span, reader::Reader};

/// Own one editor's input, output task and pending control replies.
pub(super) struct MessageChannel {
  reader: Reader,
  sink: MessageSender,
  // Dropping this sender closes both queues even if a service retains a sink.
  close_writer: Option<oneshot::Sender<()>>,
  task: Option<JoinHandle<Result<()>>>,
  window: Arc<Semaphore>,
  rejections: VecDeque<(Span, Response)>,
}

impl MessageChannel {
  pub(super) fn stdio() -> Result<Self> {
    Ok(Self::new(Reader::stdin()?, tokio::io::stdout()))
  }

  pub(super) fn new(reader: Reader, output: impl AsyncWrite + Unpin + Send + 'static) -> Self {
    let (sink, stream) = outbound::channel();
    let window = Arc::new(Semaphore::new(MAX_PENDING_FRAMES));
    let (close_writer, closing) = oneshot::channel();
    let task = tokio::spawn(write_messages(Writer::new(output), stream, window.clone(), closing));
    Self {
      reader,
      sink,
      close_writer: Some(close_writer),
      task: Some(task),
      window,
      rejections: VecDeque::new(),
    }
  }

  /// Read a single request before normal message processing begins.
  pub(super) async fn read(&mut self) -> Result<Option<IncomingRequest>> {
    self.reader.next().await
  }

  pub(super) fn send(&self, request: &IncomingRequest, response: Response) -> Result<()> {
    request_span(request).in_scope(|| {
      logging::record_failure(&response, "ipc.request.failed");
      self.sink.try_send_response(response)
    })?;
    Ok(())
  }

  /// Finish queued writes before leaving startup.
  pub(super) async fn close(&mut self) -> Result<()> {
    self.close_writer.take();
    Self::wait(&mut self.task).await
  }

  pub(super) fn sink(&self) -> &MessageSender {
    &self.sink
  }

  /// Process transport traffic until an application request or EOF arrives.
  pub(super) async fn receive(&mut self) -> Result<Option<IncomingRequest>> {
    loop {
      let request = tokio::select! {
        result = Self::progress(&mut self.task, &mut self.rejections, &self.sink) => {
          result?;
          ensure!(self.task.is_some(), "Forge writer ended before connection shutdown");
          continue;
        }
        error = self.sink.failed() => return Err(error.into()),
        request = self.reader.next() => request,
      };
      let incoming = match request {
        Ok(Some(request)) => request,
        Ok(None) => return Ok(None),
        Err(HostError::Json(error)) => {
          let message = format!("decode Forge request: {error}");
          self.reject(Response::failure(0, "invalid_request", message))?;
          continue;
        },
        Err(error) => return Err(error),
      };
      if let Err(error) = incoming.validate_context() {
        let response = error.failure_response(incoming.request.id);
        request_span(&incoming).in_scope(|| self.reject(response))?;
        continue;
      }
      if incoming.request.method != Consumption::METHOD {
        return Ok(Some(incoming));
      }
      self.acknowledge(incoming.consumed_frames()?)?;
    }
  }

  /// Run a command and deliver its result once, including application failures.
  pub(super) fn execute(
    &self,
    id: u64,
    span: Span,
    handler: CommandTask<HostError>,
  ) -> impl Future<Output = ()> + Send + 'static + use<> {
    let sender = self.sink.clone();
    async move {
      let delivery = match handler.await {
        Ok(output) => output.send(id, &sender).await.map_err(HostError::from),
        Err(error) if error.delivery_failed() => Err(error),
        Err(error) => {
          let response = error.failure_response(id);
          logging::record_failure(&response, "ipc.request.failed");
          sender.send_response(response).await.map_err(HostError::from)
        }
      };
      if let Err(error) = delivery {
        tracing::warn!(
          target: "forge::record",
          event_name = "ipc.response.delivery_failed",
          request_id = id,
          direction = "outgoing",
          %error,
        );
      }
    }.instrument(span)
  }

  pub(super) fn reject_request(&mut self, id: u64, span: Span, error: HostError) -> Result<()> {
    span.in_scope(|| self.reject(error.failure_response(id)))
  }

  pub(super) fn unanswered(&mut self, id: u64, error: tokio::task::JoinError) -> Result<()> {
    let error = HostError::from(error).context(format!("Forge request {id} task failed"));
    let response = error.failure_response(id);
    logging::record_failure(&response, "ipc.request.unanswered");
    self.reject(response)
  }

  /// Keep consuming acknowledgements during cleanup, then send the last reply.
  pub(super) async fn shutdown(
    mut self,
    shutdown_id: Option<u64>,
    deadline: Instant,
    cleanup: impl Future<Output = Result<()>>,
  ) -> Result<()> {
    let mut failures = Vec::new();
    let mut reader_open = shutdown_id.is_some();
    tokio::pin!(cleanup);
    loop {
      tokio::select! {
        stopped = &mut cleanup => {
          failures.extend(stopped.err());
          break;
        }
        io = self.advance_io(&mut reader_open) => failures.extend(io.err()),
      }
    }

    if Instant::now() >= deadline || timeout_at(
      deadline,
      self.flush(shutdown_id, &mut reader_open, &mut failures),
    ).await.is_err() {
      let error = if shutdown_id.is_some() {
        HostError::Rejected(format!(
          "Forge output deadline expired, output close requested: {}",
          self.close_writer.is_none()
        ))
      } else {
        HostError::Deadline { operation: "Forge connection shutdown before output drained after input EOF" }
      };
      failures.push(error);
    }
    failures.extend(self.abort().await.err());
    HostError::combine_all(failures).map_or(Ok(()), Err)
  }

  pub(super) async fn abort(&mut self) -> Result<()> {
    let Some(task) = self.task.take() else { return Ok(()) };
    task.abort();
    let stopped = tokio::time::timeout(std::time::Duration::from_millis(100), task).await
      .context("Forge writer did not stop within its cancellation deadline")?;
    match stopped {
      Err(error) if error.is_cancelled() => Ok(()),
      result => result.context("Forge writer task failed")?,
    }
  }

  fn reject(&mut self, response: Response) -> Result<()> {
    // Never block the reader behind replies waiting for editor acknowledgements.
    if self.rejections.is_empty() {
      match self.sink.try_send_control_response(response.clone()) {
        Ok(()) => return Ok(()),
        Err(error) if error.kind() == std::io::ErrorKind::WouldBlock => {}
        Err(error) => return Err(error.into()),
      }
    }
    self.rejections.push_back((Span::current(), response));
    Ok(())
  }

  fn acknowledge(&mut self, frames: usize) -> Result<()> {
    // Only the reader releases permits. Concurrent writes can only increase the outstanding count.
    let outstanding = MAX_PENDING_FRAMES - self.window.available_permits();
    ensure!(frames > 0 && frames <= outstanding, "invalid Forge output acknowledgement");
    self.window.add_permits(frames);
    Ok(())
  }

  async fn flush(
    &mut self,
    shutdown_id: Option<u64>,
    reader_open: &mut bool,
    failures: &mut Vec<HostError>,
  ) {
    while !self.rejections.is_empty() {
      failures.extend(self.advance_io(reader_open).await.err());
    }
    if let Some(id) = shutdown_id && self.task.is_some() {
      let sent = logging::span(id, ShutdownResult::METHOD, None).in_scope(|| -> Result<()> {
        let response = ShutdownResult::response(id, failures)?;
        Ok(self.sink.try_send_response(response)?)
      });
      failures.extend(sent.err());
    }
    self.close_writer.take();
    while self.task.is_some() {
      failures.extend(self.advance_io(reader_open).await.err());
    }
  }

  /// Wait for writer progress or an acknowledgement that frees output capacity.
  async fn advance_io(&mut self, reader_open: &mut bool) -> Result<()> {
    tokio::select! {
      result = Self::progress(&mut self.task, &mut self.rejections, &self.sink) => result,
      line = self.reader.next(), if *reader_open => {
        *reader_open = false;
        if let Some(request) = line? {
          request.validate_context()?;
          self.acknowledge(request.consumed_frames()?)?;
          *reader_open = true;
        }
        Ok(())
      }
    }
  }

  async fn progress(
    task: &mut Option<JoinHandle<Result<()>>>,
    rejections: &mut VecDeque<(Span, Response)>,
    sink: &MessageSender,
  ) -> Result<()> {
    let Some((span, response)) = rejections.front() else {
      return Self::wait(task).await;
    };
    let send = sink.send_control_response_wait(response.clone()).instrument(span.clone());
    tokio::select! {
      result = Self::wait(task) => {
        rejections.clear();
        result
      }
      result = send => {
        if let Err(error) = result {
          rejections.clear();
          return Err(error.into());
        }
        rejections.pop_front();
        Ok(())
      }
    }
  }

  async fn wait(output: &mut Option<JoinHandle<Result<()>>>) -> Result<()> {
    let Some(task) = output else {
      return std::future::pending().await;
    };
    let result = task.await;
    output.take();
    result.context("Forge writer task failed")?
  }
}

async fn write_messages<Output: AsyncWrite + Unpin>(
  mut writer: Writer<Output>,
  mut stream: MessageReceiver,
  window: Arc<Semaphore>,
  mut closing: oneshot::Receiver<()>,
) -> Result<()> {
  let mut first = true;
  let mut draining = false;
  loop {
    let frame = tokio::select! {
      biased;
      _ = &mut closing, if !draining => {
        stream.close();
        draining = true;
        continue;
      }
      frame = stream.recv() => frame?,
    };
    let Some(frame) = frame else { return Ok(()) };
    let bytes = frame.bytes().len();
    window.acquire().await.expect("the writer never closes its semaphore").forget();
    let written = writer.send(frame.bytes()).await;
    logging::record_write(frame.trace(), bytes, first, written.is_ok());
    written?;
    first = false;
  }
}
