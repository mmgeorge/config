use {
  connection::Connection,
  crate::{
    HostError,
    error::Result,
    router::Router,
    services::Services,
  },
  std::sync::Arc,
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
    let input = self.process_requests().await;
    // The client has gone. Stop output before settling accepted writes.
    drop(self.connection);
    let cleanup = self.services.shutdown().await;
    match input {
      Err(error) if error.is_broken_pipe() => cleanup,
      _ => HostError::combine_results([input, cleanup]),
    }
  }

  async fn process_requests(&mut self) -> Result<()> {
    while let Some(request) = self.connection.receive().await? {
      self.connection.spawn(request, &self.router)?;
    }
    Ok(())
  }
}
