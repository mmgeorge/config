use {
  crate::{
    HostError,
    error::Result,
    router::Router,
    rpc::{HandshakeRequest, HandshakeResponse, IncomingRequest, ServiceConfig, record_failure},
  },
  forge_protocol::{message::Response, outbound::MessageSender},
  message_channel::MessageChannel,
  tokio::time::{Instant, timeout_at},
  tokio_util::task::JoinMap,
  tracing::Instrument,
};

mod message_channel;
#[cfg(test)]
mod tests;

pub(super) enum CloseMode {
  Drain { shutdown_id: Option<u64>, deadline: Instant },
  Disconnected,
  Rejected,
}

/// Own the editor's channel and outstanding requests.
pub(super) struct Connection {
  channel: MessageChannel,
  tasks: JoinMap<u64, ()>,
}

impl Connection {
  pub(super) fn open() -> Result<Self> {
    Ok(Self {
      channel: MessageChannel::open()?,
      tasks: JoinMap::new(),
    })
  }

  /// Return None only when the client closes input before sending a request.
  pub(super) async fn handshake(&mut self) -> Result<Option<ServiceConfig>> {
    let Some(incoming) = self.channel.receive().await? else { return Ok(None) };
    let request = HandshakeRequest::try_from(&incoming);
    let id = incoming.request.id;
    let response = match &request {
      Ok(_) => Response::success(id, HandshakeResponse::new())?,
      Err(error) => HandshakeResponse::rejection(id, error)?,
    };
    message_channel::request_span(&incoming).in_scope(|| {
      record_failure(&response, "ipc.request.failed");
      self.channel.send(response)
    })?;
    if request.is_err() {
      self.channel.close(CloseMode::Rejected, std::future::ready(Ok(()))).await?;
    }
    Ok(Some(request?.config))
  }

  pub(super) fn sender(&self) -> &MessageSender {
    &self.channel.sender
  }

  pub(super) async fn receive(&mut self) -> Result<Option<IncomingRequest>> {
    loop {
      tokio::select! {
        Some((id, outcome)) = self.tasks.join_next() => {
          if let Err(error) = outcome {
            let error = HostError::from(error).context(format!("Forge request {id} task failed"));
            let response = error.failure_response(id);
            record_failure(&response, "ipc.request.unanswered");
            self.channel.send(response)?;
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
      Ok(task) => {
        self.tasks.spawn(id, task.instrument(span));
        Ok(())
      }
      Err(error) => span.in_scope(|| self.channel.send(error.failure_response(id))),
    }
  }

  pub(super) async fn close(
    mut self,
    mode: CloseMode,
    cleanup: impl Future<Output = Result<()>>,
  ) -> Result<()> {
    // On disconnect, keep requests alive until accepted writes settle.
    let cancelled = if let CloseMode::Drain { deadline, .. } = mode {
      timeout_at(deadline, self.tasks.shutdown()).await
        .map_err(|_| HostError::Deadline { operation: "Forge connection cancellation" })
    } else {
      Ok(())
    };
    let closed = self.channel.close(mode, cleanup).await;
    HostError::combine_results([cancelled, closed])
  }
}
