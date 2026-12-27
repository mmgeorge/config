use {
  connection::{Connection, Reply},
  crate::{error::Result, services::Services},
  std::sync::Arc,
};

mod connection;
mod shutdown;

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
    let mut connection = Connection::open()?;
    let Some(services) = connection.handshake(|request| Services::new(request.config)).await? else {
      return Ok(());
    };
    let services = services.connect(connection.sender());
    let mut server = Self { connection, services };
    let ending = server.process_requests().await;
    server.shutdown(ending).await
  }

  /// Schedule requests in wire order while completed tasks and queued replies drain.
  async fn process_requests(&mut self) -> Result<Option<Reply>> {
    while let Some(mut message) = self.connection.receive().await? {
      if message.is_shutdown() {
        return Ok(Some(message.pending()));
      }
      let reply = message.pending();
      let operation = crate::router::prepare(&self.services, message.take_request());
      let operation = match operation {
        Ok(operation) => operation,
        Err(error) => {
          self.connection.reject(reply, error)?;
          continue;
        }
      };
      let services = Arc::clone(&self.services);
      self.connection.spawn(reply, async move {
        let outcome = crate::router::dispatch(&services, operation, &message.sender).await;
        message.reply(outcome).await
      });
    }
    Ok(None)
  }

  /// Drain replies while the editor can receive them, or settle detached writes.
  async fn shutdown(&mut self, ending: Result<Option<Reply>>) -> Result<()> {
    if !matches!(ending, Ok(Some(_)))
      && let Some(settle) = self.services.detached_shutdown()
    {
      let output = self.connection.abort_output().await;
      let settled = settle.await;
      self.connection.cancel_requests();
      let failure = ending.err().filter(|error| {
        !matches!(error.kind(), crate::HostError::Io(io) if io.kind() == std::io::ErrorKind::BrokenPipe)
      });
      let errors = [output.err(), settled.err(), failure].into_iter().flatten();
      return crate::HostError::combine_all(errors).map_or(Ok(()), Err);
    }
    shutdown::drain(&mut self.connection, &self.services, ending).await
  }
}
