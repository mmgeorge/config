use {
  connection::{Connection, Reply},
  crate::{error::Result, router::Router, services::Services},
  std::sync::Arc,
};

mod connection;
mod shutdown;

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
    let Some(services) = connection.handshake(|request| Services::new(request.config)).await? else {
      return Ok(());
    };
    let services = services.connect(connection.sender());
    let router = services.router();
    let mut server = Self { connection, services, router };
    let ending = server.process_requests().await;
    server.shutdown(ending).await
  }

  /// Schedule requests in wire order while completed tasks and queued replies drain.
  async fn process_requests(&mut self) -> Result<Option<Reply>> {
    while let Some((request, reply)) = self.connection.receive().await? {
      if request.request.method == "host.shutdown" {
        return Ok(Some(reply));
      }
      let handler = self.router.dispatch(request, self.connection.sender().clone());
      self.connection.spawn(reply, handler)?;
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
