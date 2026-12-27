use {
  connection::{CloseMode, Connection},
  crate::{
    HostError,
    error::{Context, Result},
    router::Router,
    rpc::ShutdownResult,
    services::{SHUTDOWN_DEADLINE, Services},
  },
  std::sync::Arc,
  tokio::time::{Instant, timeout_at},
};

mod connection;

/// Serve one editor with the process's runtime services.
pub struct Server {
  services: Arc<Services>,
  router: Router,
  connection: Connection,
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
    let mut connection = Connection::open()?;
    let Some(config) = connection.handshake().await? else { return Ok(()) };
    let services = Services::new(config)?.connect(connection.sender());
    let router = services.router();
    Self { connection, services, router }.run().await
  }

  async fn run(mut self) -> Result<()> {
    let result = self.process_requests().await;
    self.shutdown(result).await
  }

  /// Schedule requests in wire order while completed tasks and queued replies drain.
  async fn process_requests(&mut self) -> Result<Option<u64>> {
    while let Some(request) = self.connection.receive().await? {
      if request.request.method == ShutdownResult::METHOD {
        return Ok(Some(request.request.id));
      }
      self.connection.spawn(request, &self.router)?;
    }
    Ok(None)
  }

  /// A live client can still read replies after closing its input pipe.
  async fn shutdown(self, result: Result<Option<u64>>) -> Result<()> {
    let input = match result {
      Ok(Some(id)) => return self.drain_output(Some(id)).await,
      Ok(None) => Ok(()),
      Err(error) => Err(error),
    };
    if self.services.drain_on_eof() {
      return HostError::combine_results([input, self.drain_output(None).await]);
    }

    let cleanup = self.services.shutdown_after_disconnect();
    let closed = self.connection.close(CloseMode::Disconnected, cleanup).await;
    let input = match input {
      Err(error) if error.is_broken_pipe() => Ok(()),
      result => result,
    };
    HostError::combine_results([closed, input])
  }

  async fn drain_output(self, shutdown_id: Option<u64>) -> Result<()> {
    let deadline = Instant::now() + SHUTDOWN_DEADLINE;
    let cleanup = async {
      let stopped = timeout_at(deadline, self.services.shutdown()).await;
      let services = stopped.context("Forge runtime shutdown deadline expired").and_then(|result| result);
      let events = self.services.finish_events(deadline).await;
      HostError::combine_results([services, events])
    };
    self.connection.close(CloseMode::Drain { shutdown_id, deadline }, cleanup).await
  }
}
