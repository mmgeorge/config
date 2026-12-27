use {
  crate::{
    HostError,
    error::Result,
    router::Router,
    rpc::{HandshakeRequest, HandshakeResponse, IncomingRequest, ServiceConfig},
  },
  forge_protocol::{message::Response, outbound::MessageSender},
  message_channel::MessageChannel,
  tokio::time::{Instant, timeout_at},
  tokio_util::task::JoinMap,
};

mod message_channel;
#[cfg(test)]
mod tests;

pub(super) enum CloseMode {
  Drain { shutdown_id: Option<u64>, deadline: Instant },
  Disconnected,
}

/// Own the editor's channel and outstanding requests.
pub(super) struct Connection {
  channel: MessageChannel,
  tasks: JoinMap<u64, ()>,
}

impl Connection {
  pub(super) fn open() -> Result<Self> {
    Ok(Self {
      channel: MessageChannel::stdio()?,
      tasks: JoinMap::new(),
    })
  }

  /// Return None only when the client closes input before sending a request.
  pub(super) async fn handshake(&mut self) -> Result<Option<ServiceConfig>> {
    let Some(incoming) = self.channel.read().await? else { return Ok(None) };
    let request = HandshakeRequest::try_from(&incoming);
    let id = incoming.request.id;
    let response = match &request {
      Ok(_) => Response::success(id, HandshakeResponse::new())?,
      Err(error) => HandshakeResponse::rejection(id, error)?,
    };
    self.channel.send(&incoming, response)?;
    if request.is_err() {
      self.channel.close().await?;
    }
    Ok(Some(request?.config))
  }

  pub(super) fn sender(&self) -> &MessageSender {
    self.channel.sink()
  }

  pub(super) async fn receive(&mut self) -> Result<Option<IncomingRequest>> {
    loop {
      tokio::select! {
        Some((id, outcome)) = self.tasks.join_next() => {
          if let Err(error) = outcome {
            self.channel.unanswered(id, error)?;
          }
        }
        message = self.channel.receive() => return message,
      }
    }
  }

  pub(super) fn spawn(&mut self, request: IncomingRequest, router: &Router) -> Result<()> {
    let id = request.request.id;
    let span = message_channel::request_span(&request);
    match router.dispatch(request, self.sender()) {
      Ok(handler) => {
        self.tasks.spawn(id, self.channel.execute(id, span, handler));
        Ok(())
      }
      Err(error) => self.channel.reject_request(id, span, error),
    }
  }

  pub(super) async fn close(
    mut self,
    mode: CloseMode,
    cleanup: impl Future<Output = Result<()>>,
  ) -> Result<()> {
    let CloseMode::Drain { shutdown_id, deadline } = mode else {
      let output = self.channel.abort().await;
      // Keep requests alive until accepted writes settle, then drop the task map.
      let settled = cleanup.await;
      return HostError::combine_results([output, settled]);
    };

    let cancelled = timeout_at(deadline, self.tasks.shutdown()).await
      .map_err(|_| HostError::Deadline { operation: "Forge connection cancellation" });
    let closed = self.channel.shutdown(shutdown_id, deadline, cleanup).await;
    HostError::combine_results([cancelled, closed])
  }
}
