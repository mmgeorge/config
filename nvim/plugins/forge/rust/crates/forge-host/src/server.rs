use {
  connection::{Connection, Reply},
  crate::{error::Result, services::Services},
  std::sync::Arc,
};

mod connection;

/// Serve one editor with the process's runtime services.
pub struct Server {
  services: Arc<Services>,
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
    let Some((connection, services)) = Connection::open().await? else {
      return Ok(());
    };
    let mut server = Self { connection, services };
    let ending = server.process_requests().await;
    server.connection.shutdown(&server.services, ending).await
  }

  /// Schedule requests in wire order while completed tasks and queued replies drain.
  async fn process_requests(&mut self) -> Result<Option<Reply>> {
    while let Some(message) = self.connection.receive().await? {
      if message.is_shutdown() {
        return Ok(Some(message.pending()));
      }
      self.connection.schedule(message, &self.services)?;
    }
    Ok(None)
  }
}
