use {
  crate::{
    HostError,
    error::{Context, Result},
    router::Router,
    rpc::{
      HandshakeRequest, HandshakeResponse, IncomingRequest, ServiceConfig,
      record_failure,
    },
  },
  forge_protocol::{RpcRequest, credit::Consumption, message::Response, outbound::MessageSender},
  reader::Reader,
  tokio_util::task::JoinMap,
  tracing::Instrument,
  writer::Writer,
};

mod logging;
mod reader;
#[cfg(test)]
mod tests;
mod writer;

/// Own the editor's channel and outstanding requests.
pub(super) struct Connection {
  reader: Reader,
  writer: Writer,
  tasks: JoinMap<u64, ()>,
}

impl Connection {
  pub(super) fn open() -> Result<Self> {
    Ok(Self {
      reader: Reader::stdin()?,
      writer: Writer::new(tokio::io::stdout()),
      tasks: JoinMap::new(),
    })
  }

  pub(super) async fn handshake(&mut self) -> Result<ServiceConfig> {
    let incoming = self.reader.next().await?.context("Forge client closed stdin before the handshake")?;
    let request = HandshakeRequest::try_from(&incoming);
    let id = incoming.request.id;
    let response = match &request {
      Ok(_) => Response::success(id, HandshakeResponse::new())?,
      Err(error) => HandshakeResponse::rejection(id, error)?,
    };
    record_failure(&response, "ipc.request.failed");
    self
      .sender()
      .send_control_response(response)
      .instrument(logging::request_span(&incoming))
      .await?;
    if request.is_err() {
      self.writer.flush_rejection().await?;
    }
    Ok(request?.config)
  }

  pub(super) fn sender(&self) -> &MessageSender {
    &self.writer.sender
  }

  /// Drop the writer and request tasks before services settle accepted writes.
  pub(super) async fn run(mut self, router: &Router) -> Result<()> {
    match self.process_requests(router).await {
      Err(error) if error.is_broken_pipe() => Ok(()),
      result => result,
    }
  }

  async fn process_requests(&mut self, router: &Router) -> Result<()> {
    while let Some(request) = self.receive().await? {
      self.spawn(request, router)?;
    }
    Ok(())
  }

  async fn receive(&mut self) -> Result<Option<IncomingRequest>> {
    loop {
      let incoming = tokio::select! {
        Some((id, result)) = self.tasks.join_next() => {
          if let Err(error) = result {
            let response = HostError::from(error).context(format!("Forge request {id} task failed")).failure_response(id);
            record_failure(&response, "ipc.request.unanswered");
            self.writer.reject(response)?;
          }
          continue;
        }
        error = self.writer.sender.failed() => return Err(error.into()),
        _ = self.writer.sender.closed() => return Ok(None),
        line = self.reader.next() => line,
      };
      let request = match incoming {
        Ok(Some(request)) => request,
        Ok(None) => return Ok(None),
        Err(HostError::Json(error)) => {
          self.writer.reject(Response::failure(
            0,
            "invalid_request",
            format!("decode Forge request: {error}"),
          ))?;
          continue;
        },
        Err(error) => return Err(error),
      };
      if let Err(error) = request.validate_context() {
        logging::request_span(&request).in_scope(|| {
          self
            .writer
            .reject(error.failure_response(request.request.id))
        })?;
      }
      else if request.request.method == Consumption::METHOD {
        self.writer.acknowledge(request.consumed_frames()?)?;
      }
      else {
        return Ok(Some(request));
      }
    }
  }

  fn spawn(&mut self, request: IncomingRequest, router: &Router) -> Result<()> {
    let id = request.request.id;
    let span = logging::request_span(&request);
    match router.dispatch(request, self.sender()) {
      Ok(task) => {
        self.tasks.spawn(id, task.instrument(span));
        Ok(())
      },
      Err(error) => span.in_scope(|| self.writer.reject(error.failure_response(id))),
    }
  }
}
