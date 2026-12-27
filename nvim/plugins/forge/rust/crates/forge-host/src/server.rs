use {
  crate::{
    HostError,
    error::{Context, Result, ensure},
    rpc::{HandshakeRequest, HandshakeResponse},
    services::Services,
  },
  forge_protocol::{RpcRequest, outbound::RequestTrace},
  reader::Reader,
  requests::{RequestFailure, Tasks},
  std::sync::Arc,
  tokio::io::AsyncWrite,
  writer::Writer,
};

mod reader;
mod requests;
mod shutdown;
mod writer;

/// Serve one editor with the process's runtime services.
pub struct Server {
  services: Arc<Services>,
  reader: Reader,
  writer: Writer,
  tasks: Tasks,
}

impl Server {
  /// Serve one editor over standard input and output.
  #[tracing::instrument(
    target = "forge::result",
    level = "info",
    skip_all,
    fields(event_name = "ipc.connection.closed"),
    ret,
    err(level = "error")
  )]
  pub async fn serve() -> Result<()> {
    let Some(server) = Self::new().await?
    else {
      return Ok(());
    };

    server.run().await
  }

  async fn new() -> Result<Option<Self>> {
    let mut reader = Reader::stdin()?;
    let Some((services, writer)) = Self::handshake(&mut reader).await?
    else {
      return Ok(None);
    };

    Ok(Some(Self {
      services,
      reader,
      writer,
      tasks: Tasks::default(),
    }))
  }

  /// A delivered rejection ends startup normally. Transport failures propagate to the caller.
  #[tracing::instrument(skip_all)]
  async fn handshake(reader: &mut Reader) -> Result<Option<(Arc<Services>, Writer)>> {
    let incoming = reader
      .next_request()
      .await?
      .context("Client disconnected before handshake")?;
    ensure!(
      incoming.request.method == HandshakeRequest::METHOD,
      "first Forge request must initialize the host"
    );
    let output = tokio::io::stdout();
    let trace = incoming.trace();
    let request = incoming.validate_context().and_then(|()| HandshakeRequest::try_from(incoming.request));
    let request = match request {
      Ok(request) => request,
      Err(error) => {
        Self::reject_handshake(output, &trace, error).await?;
        return Ok(None);
      }
    };
    Self::connect(Services::new()?, request, trace, output).await
  }

  /// Start the writer only after configuration succeeds. Release workers on either failure path.
  async fn connect(
    mut services: Services,
    request: HandshakeRequest,
    trace: Arc<RequestTrace>,
    output: impl AsyncWrite + Unpin + Send + 'static,
  ) -> Result<Option<(Arc<Services>, Writer)>> {
    let started = match services.configure(request).await {
      Ok(cache) => HandshakeResponse::success(trace.request_id, cache)
        .and_then(|response| Writer::start(output, response, trace))
        .map(Some),
      Err(error) => Self::reject_handshake(output, &trace, error).await.map(|()| None),
    };
    if let Ok(Some(writer)) = started {
      return Ok(Some((services.connect(writer.sink()), writer)));
    }
    services.abort_startup(started.err()).await?;
    Ok(None)
  }

  async fn reject_handshake(
    output: impl AsyncWrite + Unpin,
    trace: &RequestTrace,
    error: HostError,
  ) -> Result<()> {
    let response = HandshakeResponse::rejection(trace.request_id, error)?;
    RequestFailure::log_response(trace, &response, "ipc.request.failed");
    Writer::send_and_flush(output, response, trace).await
  }

  async fn run(mut self) -> Result<()> {
    let ending = self.process_requests().await;
    self.shutdown(ending).await
  }
}

#[cfg(test)]
mod tests;
