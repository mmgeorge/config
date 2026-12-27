use {
  crate::{error::Result, services::Services},
  reader::Reader,
  requests::Tasks,
  std::sync::Arc,
  writer::Writer,
};

mod handshake;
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
    let mut output = tokio::io::stdout();
    let Some(handshake) = handshake::initialize(&mut reader, &mut output).await?
    else {
      return Ok(None);
    };

    let writer = Writer::start(output, handshake.bytes, handshake.trace);
    let services = handshake.services.connect(writer.sink(), handshake.events);

    Ok(Some(Self {
      services,
      reader,
      writer,
      tasks: Tasks::default(),
    }))
  }

  async fn run(mut self) -> Result<()> {
    let ending = self.process_requests().await;
    self.shutdown(ending).await
  }
}

#[cfg(test)]
mod tests;
