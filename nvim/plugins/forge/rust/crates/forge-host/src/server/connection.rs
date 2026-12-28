use {
  crate::{
    error::{Context, Result},
    router::Router,
    rpc::{HandshakeRequest, HandshakeResponse, IncomingRequest, ServiceConfig},
  },
  forge_protocol::{
    MAX_PENDING_FRAMES, RpcRequest, credit::Consumption, message::Response,
    outbound::{self, MessageSender},
  },
  reader::Reader,
  std::sync::Arc,
  tokio::{
    io::AsyncWrite,
    sync::{Semaphore, mpsc},
    task::JoinSet,
  },
  tracing::{Instrument, Span},
  writer::Writer,
};

mod logging;
mod reader;
#[cfg(test)]
mod tests;
mod writer;

/// Own the client connection, output capacity and background tasks.
pub(super) struct Connection {
  reader: Reader,
  sender: MessageSender,
  capacity: Arc<Semaphore>,
  rejections: mpsc::UnboundedSender<(Response, Span)>,
  tasks: JoinSet<Result<()>>,
}

impl Connection {
  pub(super) fn open() -> Result<Self> {
    Ok(Self::new(Reader::stdin()?, tokio::io::stdout()))
  }

  pub(super) async fn handshake(mut self) -> Result<(Self, ServiceConfig)> {
    let incoming = self.reader.next().await?.context("Forge client closed stdin before the handshake")?;
    let id = incoming.request.id;
    let span = logging::request_span(&incoming);
    match HandshakeRequest::try_from(&incoming) {
      Ok(request) => {
        // Queue the handshake reply before services can publish events.
        let response = Response::success(id, HandshakeResponse::new())?;
        self.sender.send(response).instrument(span.clone()).await?;
        span.in_scope(logging::record_established);
        Ok((self, request.config))
      }
      Err(error) => {
        // Wait for the rejection to reach stdout before the connection drops.
        let response = HandshakeResponse::rejection(id, &error)?;
        self.sender.send(response).instrument(span).await?;
        self.close().await?;
        Err(error)
      }
    }
  }

  pub(super) fn sender(&self) -> &MessageSender {
    &self.sender
  }

  /// Drop the writer and request tasks before services settle accepted writes.
  pub(super) async fn run(mut self, router: &Router) -> Result<()> {
    loop {
      tokio::select! {
        error = self.sender.failed() => return Err(error.into()),
        Some(result) = self.tasks.join_next() => result??,
        incoming = self.reader.next() => {
          let Some(request) = incoming? else { return Ok(()) };
          self.handle(request, router)?;
        }
      }
    }
  }

  fn new(reader: Reader, output: impl AsyncWrite + Unpin + Send + 'static) -> Self {
    let (sender, receiver) = outbound::channel();
    let capacity = Arc::new(Semaphore::new(MAX_PENDING_FRAMES));
    let mut tasks = JoinSet::new();
    let writer = Writer::new(output, receiver, capacity.clone());
    tasks.spawn(writer.run());

    // Preserve rejection order while the reader continues to accept acknowledgements.
    let (rejections, mut pending) = mpsc::unbounded_channel::<(Response, Span)>();
    let replies = sender.clone();
    tasks.spawn(async move {
      while let Some((response, span)) = pending.recv().await {
        replies.send(response).instrument(span).await?;
      }
      Ok(())
    });
    Self { reader, sender, capacity, rejections, tasks }
  }

  /// Drain startup output before any service holds a sender.
  async fn close(mut self) -> Result<()> {
    drop(self.rejections);
    drop(self.sender);
    while let Some(result) = self.tasks.join_next().await {
      result??;
    }
    Ok(())
  }

  fn handle(&mut self, request: IncomingRequest, router: &Router) -> Result<()> {
    // Trace handling and any spawned task under the same request ID.
    let _span = logging::request_span(&request).entered();
    let id = request.request.id;

    // Reject unknown methods and invalid session scopes before dispatch.
    if let Err(error) = request.validate_context() {
      return self.reject(Response::failure(id, error));
    }

    // Trust the client to acknowledge each processed frame once.
    if request.request.method == Consumption::METHOD {
      let frames = request.request.decode_params::<Consumption>()?.frames;
      self.capacity.add_permits(frames);
      return Ok(());
    }

    // Run the command concurrently so the reader can keep accepting requests.
    self.spawn(request, router)
      .or_else(|error| self.reject(Response::failure(id, error)))
  }

  fn reject(&self, response: Response) -> Result<()> {
    self.rejections.send((response, Span::current()))
      .map_err(|_| std::io::Error::from(std::io::ErrorKind::BrokenPipe).into())
  }

  fn spawn(&mut self, request: IncomingRequest, router: &Router) -> Result<()> {
    let task = router.dispatch(request, &self.sender)?;
    self.tasks.spawn(async move {
      task.await;
      Ok(())
    }.in_current_span());
    Ok(())
  }
}
