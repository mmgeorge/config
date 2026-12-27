use {
  super::CloseMode,
  crate::{
    HostError,
    error::Result,
    rpc::{IncomingRequest, ShutdownResult},
  },
  forge_protocol::{RpcRequest, credit::Consumption, message::Response, outbound::MessageSender},
  tokio::time::Instant,
};

mod logging;
mod reader;
mod writer;

pub(super) use logging::request_span;
pub(super) use reader::Reader;
use writer::Writer;

/// Exchange requests and responses while processing transport acknowledgements.
pub(super) struct MessageChannel {
  reader: Reader,
  pub(super) sender: MessageSender,
  writer: Writer,
  first: bool,
}

impl MessageChannel {
  pub(super) fn open() -> Result<Self> {
    let reader = Reader::stdin()?;
    let (sender, writer) = Writer::start(tokio::io::stdout());
    Ok(Self { reader, sender, writer, first: true })
  }

  pub(super) async fn receive(&mut self) -> Result<Option<IncomingRequest>> {
    // The handshake decoder must report version and context errors to the client.
    if self.first {
      let request = self.reader.next().await?;
      self.first = false;
      return Ok(request);
    }
    loop {
      let request = tokio::select! {
        result = self.writer.wait() => {
          result?;
          return Err(HostError::Rejected("Forge writer ended before connection shutdown".into()));
        }
        error = self.sender.failed() => return Err(error.into()),
        request = self.reader.next() => request,
      };
      let incoming = match request {
        Ok(Some(request)) => request,
        Ok(None) => return Ok(None),
        Err(HostError::Json(error)) => {
          let message = format!("decode Forge request: {error}");
          self.send(Response::failure(0, "invalid_request", message))?;
          continue;
        }
        Err(error) => return Err(error),
      };
      if let Err(error) = incoming.validate_context() {
        request_span(&incoming).in_scope(|| self.send(error.failure_response(incoming.request.id)))?;
      } else if incoming.request.method == Consumption::METHOD {
        self.writer.acknowledge(incoming.consumed_frames()?)?;
      } else {
        return Ok(Some(incoming));
      }
    }
  }

  /// Queue an immediate reply without waiting on the reader for credit.
  pub(super) fn send(&self, response: Response) -> Result<()> {
    self.sender.queue_control_response(response)?;
    Ok(())
  }

  pub(super) async fn close(
    &mut self,
    mode: CloseMode,
    cleanup: impl Future<Output = Result<()>>,
  ) -> Result<()> {
    match mode {
      CloseMode::Rejected => {
        self.writer.close();
        self.writer.wait().await
      }
      CloseMode::Disconnected => HostError::combine_results([self.writer.abort().await, cleanup.await]),
      CloseMode::Drain { shutdown_id, deadline } => self.drain(shutdown_id, deadline, cleanup).await,
    }
  }

  /// Keep reading acknowledgements until both producers and queued writes finish.
  async fn drain(
    &mut self,
    shutdown_id: Option<u64>,
    deadline: Instant,
    cleanup: impl Future<Output = Result<()>>,
  ) -> Result<()> {
    let mut failures = Vec::new();
    let mut reading = shutdown_id.is_some();
    let mut closing = false;
    tokio::pin!(cleanup);
    loop {
      tokio::select! {
        stopped = &mut cleanup, if !closing => {
          failures.extend(stopped.err());
          if let Some(id) = shutdown_id {
            let reply = self.send_shutdown(id, &failures);
            failures.extend(reply.err());
          }
          self.writer.close();
          closing = true;
        }
        result = self.writer.wait_until(deadline, shutdown_id.is_some()), if closing => {
          failures.extend(result.err());
          failures.extend(self.writer.abort().await.err());
          break;
        }
        line = self.reader.next(), if reading => {
          match self.acknowledge(line) {
            Ok(open) => reading = open,
            Err(error) => {
              failures.push(error);
              reading = false;
            }
          }
        }
      }
    }
    HostError::combine_all(failures).map_or(Ok(()), Err)
  }

  fn send_shutdown(&self, id: u64, failures: &[HostError]) -> Result<()> {
    let response = ShutdownResult::response(id, failures)?;
    logging::span(id, ShutdownResult::METHOD, None).in_scope(|| self.sender.try_send_response(response))?;
    Ok(())
  }

  fn acknowledge(&self, line: Result<Option<IncomingRequest>>) -> Result<bool> {
    let Some(request) = line? else { return Ok(false) };
    request.validate_context()?;
    self.writer.acknowledge(request.consumed_frames()?)?;
    Ok(true)
  }
}

#[cfg(test)]
pub(super) fn test_channel(
  reader: Reader,
  output: impl tokio::io::AsyncWrite + Unpin + Send + 'static,
) -> MessageChannel {
  let (sender, writer) = Writer::start(output);
  MessageChannel { reader, sender, writer, first: true }
}
