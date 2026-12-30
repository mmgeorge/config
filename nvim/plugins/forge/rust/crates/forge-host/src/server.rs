use {
  connection::Connection,
  crate::{error::Result, router::Router, host::Host},
  std::sync::Arc,
};

mod connection;

/// Serve one editor with the process's runtime services.
pub struct Server {
  host: Arc<Host>,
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
    let (connection, config) = Connection::open()?.handshake().await?;
    let host = Host::new(config)?.connect(connection.sender());
    let router = host.router();
    Self { connection, host, router }.run().await
  }

  async fn run(self) -> Result<()> {
    let result = self.connection.run(&self.router).await;
    self.host.shutdown().await?;
    result
  }
}
