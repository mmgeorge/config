use {
  crate::{
    HostError,
    error::{Context, Result, ensure},
    rpc::IncomingRequest,
  },
  forge_protocol::{
    MAX_PENDING_FRAMES, RpcRequest, credit::Consumption, message::Response,
    outbound::{self, MessageReceiver, MessageSender},
  },
  std::{collections::VecDeque, sync::Arc},
  tokio::{io::AsyncWrite, sync::Semaphore, task::JoinHandle},
  tracing::{Instrument, Span},
  writer::Writer,
};

mod logging;
mod reader;
mod writer;

pub(super) use reader::Reader;

/// Own one editor's input, output task and pending control replies.
pub(super) struct MessageChannel {
  reader: Reader,
  sink: Option<MessageSender>,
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
    let task = tokio::spawn(write_messages(Writer::new(output), stream, window.clone()));
    Self { reader, sink: Some(sink), task: Some(task), window, rejections: VecDeque::new() }
  }

  /// Read a single request before normal message processing begins.
  pub(super) async fn read(&mut self) -> Result<Option<(IncomingRequest, Reply)>> {
    Ok(self.reader.next().await?.map(Reply::pair))
  }

  /// Queue a reply before any other producer has access to the channel.
  pub(super) fn send(&self, reply: &Reply, value: impl serde::Serialize) -> Result<()> {
    let response = Response::success(reply.id, value)?;
    reply.span.in_scope(|| self.sink().try_send_control_response(response))?;
    Ok(())
  }

  pub(super) async fn send_final(&mut self, reply: Reply, response: Response) -> Result<()> {
    reply.span.in_scope(|| {
      logging::record_failure(&response, "ipc.request.failed");
      self.sink().send_terminal_response(response)
    })?;
    Self::wait(&mut self.task).await
  }

  pub(super) fn sink(&self) -> &MessageSender {
    self.sink.as_ref().expect("requests precede output shutdown")
  }

  /// Process transport traffic until an application request or EOF arrives.
  pub(super) async fn receive(&mut self) -> Result<Option<Message>> {
    let sink = self.sink().clone();
    loop {
      let request = tokio::select! {
        result = Self::progress(&mut self.task, &mut self.rejections, Some(&sink)) => {
          result?;
          ensure!(!self.finished(), "Forge writer ended before connection shutdown");
          continue;
        }
        error = sink.failed() => return Err(error.into()),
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
      if incoming.request.method != Consumption::METHOD {
        return Ok(Some(Message { incoming, sender: sink }));
      }
      if let Err(error) = incoming.validate_context() {
        let response = Response::failure(incoming.request.id, "invalid_request", error.diagnostic_message());
        logging::request_span(&incoming).in_scope(|| self.reject(response))?;
        continue;
      }
      self.acknowledge(incoming.consumed_frames()?)?;
    }
  }

  fn reject(&mut self, response: Response) -> Result<()> {
    // Never block the reader behind replies waiting for editor acknowledgements.
    if self.rejections.is_empty() {
      match self.sink().try_send_control_response(response.clone()) {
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

  /// Flush pending replies while the editor continues to acknowledge output.
  pub(super) async fn drain(&mut self, reader_open: &mut bool) -> Result<()> {
    tokio::select! {
      result = Self::progress(&mut self.task, &mut self.rejections, self.sink.as_ref()) => result,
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

  /// Stop accepting new output once all pending control replies are queued.
  pub(super) fn finish(&mut self) -> Option<MessageSender> {
    if !self.rejections.is_empty() {
      return None;
    }
    let sink = self.sink.take()?;
    (!self.finished()).then_some(sink)
  }

  async fn progress(
    task: &mut Option<JoinHandle<Result<()>>>,
    rejections: &mut VecDeque<(Span, Response)>,
    sink: Option<&MessageSender>,
  ) -> Result<()> {
    let Some((span, response)) = rejections.front() else {
      return Self::wait(task).await;
    };
    let sink = sink.expect("pending replies precede shutdown");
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

  pub(super) fn finished(&self) -> bool {
    self.task.is_none()
  }

  pub(super) fn closing(&self) -> bool {
    self.sink.is_none()
  }

  pub(super) async fn abort(&mut self) -> Result<()> {
    self.sink.take();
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
  mut writer: Writer<Output>,
  mut stream: MessageReceiver,
  window: Arc<Semaphore>,
) -> Result<()> {
  let mut first = true;
  while let Some(frame) = stream.recv().await? {
    let bytes = frame.bytes().len();
    window.acquire().await.expect("the writer never closes its semaphore").forget();
    let written = writer.send(frame.bytes()).await;
    logging::record_write(frame.trace(), bytes, first, written.is_ok());
    written?;
    first = false;
    if frame.is_terminal() {
      break;
    }
  }
  Ok(())
}

/// A received request with a sender that can outlive the read loop iteration.
pub(in crate::server) struct Message {
  pub(super) incoming: IncomingRequest,
  pub(in crate::server) sender: MessageSender,
}

impl Message {
  pub(in crate::server) fn is_shutdown(&self) -> bool {
    self.incoming.request.method == "host.shutdown"
  }

  /// Retain only the ID and span for cancellation or shutdown.
  pub(in crate::server) fn pending(&self) -> Reply {
    Reply { id: self.incoming.request.id, span: logging::request_span(&self.incoming) }
  }

  /// Move the request into the router without copying its parameters.
  pub(in crate::server) fn take_request(&mut self) -> IncomingRequest {
    let request = &mut self.incoming.request;
    IncomingRequest {
      session_id: self.incoming.session_id.take(),
      request: forge_protocol::message::Request {
        id: request.id,
        method: std::mem::take(&mut request.method),
        params: request.params.take(),
      },
    }
  }

  /// Only delivery errors escape the request task. Handler errors become replies.
  pub(in crate::server) async fn reply(
    self,
    result: Result<Option<Box<serde_json::value::RawValue>>>,
  ) -> Result<()> {
    let id = self.incoming.request.id;
    let response = match result {
      Ok(Some(value)) => Response::from_encoded(id, value),
      Ok(None) => return Ok(()),
      Err(error) => {
        let response = error.failure_response(id);
        logging::record_failure(&response, "ipc.request.failed");
        response
      },
    };
    self.sender.send_response(response).await?;
    Ok(())
  }
}

/// Keep the RPC ID and its diagnostic scope together across task boundaries.
pub(in crate::server) struct Reply {
  pub(super) id: u64,
  span: Span,
}

impl Reply {
  fn pair(request: IncomingRequest) -> (IncomingRequest, Self) {
    let reply = Self { id: request.request.id, span: logging::request_span(&request) };
    (request, reply)
  }

  pub(super) fn instrument<F: Future>(&self, work: F) -> tracing::instrument::Instrumented<F> {
    work.instrument(self.span.clone())
  }

  pub(super) fn reject(self, channel: &mut MessageChannel, response: Response) -> Result<()> {
    self.span.in_scope(|| channel.reject(response))
  }

  pub(super) fn fail(self, channel: &mut MessageChannel, error: HostError) -> Result<()> {
    let response = error.failure_response(self.id);
    self.reject(channel, response)
  }

  pub(super) fn unanswered(self, channel: &mut MessageChannel, error: HostError) -> Result<()> {
    let response = error.failure_response(self.id);
    self.span.in_scope(|| {
      logging::record_failure(&response, "ipc.request.unanswered");
      channel.reject(response)
    })
  }

  pub(super) fn delivery_failed(self) {
    self.span.in_scope(|| tracing::warn!(
      target: "forge::record",
      event_name = "ipc.response.delivery_failed",
      direction = "outgoing",
    ));
  }

  pub(super) fn send_terminal(&self, sink: MessageSender, response: Response) -> Result<()> {
    self.span.in_scope(|| sink.send_terminal_response(response))?;
    Ok(())
  }
}
