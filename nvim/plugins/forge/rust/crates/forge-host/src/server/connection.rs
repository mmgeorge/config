use {
  message_channel::MessageChannel,
  tokio::task::{Id, JoinError, JoinSet},
  crate::{
    HostError,
    error::{Context, Result, ensure},
    rpc::{HandshakeRequest, HandshakeResponse, IncomingRequest, ShutdownResult},
  },
  forge_protocol::{message::Response, outbound::MessageSender},
  std::collections::HashMap,
};

mod message_channel;
#[cfg(test)]
mod tests;

pub(super) use message_channel::Reply;

type TaskOutcome = std::result::Result<(Id, Result<()>), JoinError>;

/// Own the editor's channel and outstanding requests.
pub(super) struct Connection {
  channel: MessageChannel,
  tasks: JoinSet<Result<()>>,
  request_by_task: HashMap<Id, Reply>,
}

impl Connection {
  pub(super) fn open() -> Result<Self> {
    Ok(Self::new(MessageChannel::stdio()?))
  }

  fn new(channel: MessageChannel) -> Self {
    Self { channel, tasks: JoinSet::new(), request_by_task: HashMap::new() }
  }

  pub(super) async fn handshake<T>(
    &mut self,
    initialize: impl FnOnce(HandshakeRequest) -> Result<T>,
  ) -> Result<Option<T>> {
    let Some((incoming, reply)) = self.channel.read().await? else {
      return Ok(None);
    };
    let initialized = match HandshakeRequest::try_from(incoming).and_then(initialize) {
      Ok(value) => value,
      Err(error) => {
        let response = HandshakeResponse::rejection(reply.id, error)?;
        self.channel.send_final(reply, response).await?;
        return Ok(None);
      },
    };
    self.channel.send(&reply, HandshakeResponse::new())?;
    Ok(Some(initialized))
  }

  pub(super) fn sender(&self) -> &MessageSender {
    self.channel.sink()
  }

  pub(super) async fn receive(&mut self) -> Result<Option<(IncomingRequest, Reply)>> {
    loop {
      let (incoming, reply) = tokio::select! {
        joined = self.tasks.join_next_with_id(), if !self.tasks.is_empty() => {
          if let Some(outcome) = joined {
            self.report(outcome)?;
          }
          continue;
        }
        incoming = self.channel.receive() => {
          let Some(message) = incoming? else { return Ok(None) };
          message
        }
      };
      if incoming.request.method == "host.shutdown"
        && let Err(error) = incoming.validate_context()
      {
        let response = Response::failure(reply.id, "invalid_request", error.diagnostic_message());
        reply.reject(&mut self.channel, response)?;
        continue;
      }
      // A client can reuse an ID as soon as it sees the previous reply.
      while let Some(outcome) = self.tasks.try_join_next_with_id() {
        self.report(outcome)?;
      }
      let id = reply.id;
      ensure!(
        !self.request_by_task.values().any(|reply| reply.id == id),
        "duplicate in-flight Forge request id: {id}"
      );
      if incoming.request.method == "host.initialize" {
        let error = incoming.validate_context().err()
          .unwrap_or_else(|| HostError::Rejected("Forge host is already initialized".into()));
        reply.fail(&mut self.channel, error)?;
        continue;
      }
      return Ok(Some((incoming, reply)));
    }
  }

  pub(super) fn spawn(
    &mut self,
    reply: Reply,
    handler: Result<impl Future<Output = Result<()>> + Send + 'static>,
  ) -> Result<()> {
    let handler = match handler {
      Ok(handler) => handler,
      Err(error) => return reply.fail(&mut self.channel, error),
    };
    let id = reply.id;
    let sender = self.sender().clone();
    let task = self.tasks.spawn(reply.instrument(async move {
      Reply::finish_request(id, sender, handler.await).await
    }));
    self.request_by_task.insert(task.id(), reply);
    Ok(())
  }

  fn report(&mut self, outcome: TaskOutcome) -> Result<()> {
    let reply = self.untrack(&outcome)?;
    match outcome {
      Ok((_, Ok(()))) => Ok(()),
      Ok((_, Err(_))) => {
        reply.delivery_failed();
        Ok(())
      },
      Err(error) => {
        let id = reply.id;
        reply.unanswered(&mut self.channel, HostError::from(error)
          .context(format!("Forge request {id} task failed")))
      },
    }
  }

  fn untrack(&mut self, outcome: &TaskOutcome) -> Result<Reply> {
    let id = match outcome {
      Ok((id, _)) => *id,
      Err(error) => error.id(),
    };
    self.request_by_task.remove(&id).context("Forge completed an unregistered request task")
  }

  pub(super) fn pending_ids(&self) -> Vec<u64> {
    let mut ids: Vec<_> = self.request_by_task.values().map(|reply| reply.id).collect();
    ids.sort_unstable();
    ids
  }

  pub(super) fn is_idle(&self) -> bool {
    self.tasks.is_empty()
  }

  pub(super) fn cancel_requests(&mut self) {
    self.tasks.abort_all();
  }

  pub(super) async fn abort_output(&mut self) -> Result<()> {
    self.channel.abort().await
  }

  pub(super) fn closing(&self) -> bool {
    self.channel.closing()
  }

  /// Keep consuming acknowledgements while outstanding requests settle.
  pub(super) async fn progress(&mut self, reader_open: &mut bool) -> Result<()> {
    tokio::select! {
      Some(outcome) = self.tasks.join_next_with_id(), if !self.tasks.is_empty() => {
        let id = self.untrack(&outcome)?.id;
        match outcome {
          Ok((_, result)) => result.map_err(|error| {
            error.context(format!("Forge request {id} failed to deliver its response"))
          }),
          Err(error) => Err(HostError::from(error).context(format!("Forge request {id} task failed"))),
        }
      }
      result = self.channel.drain(reader_open) => result,
    }
  }

  pub(super) fn finish(&mut self, request: Option<&Reply>, failure: &mut Vec<HostError>) -> bool {
    if let Some(sink) = self.channel.finish()
      && let Some(reply) = request
    {
      Self::send_shutdown(sink, reply, failure);
    }
    self.channel.finished()
  }

  fn send_shutdown(sink: MessageSender, reply: &Reply, failure: &mut Vec<HostError>) {
    let request_id = reply.id;
    let response = if failure.is_empty() {
      match Response::success(request_id, ShutdownResult { shutdown: true }) {
        Ok(response) => response,
        Err(error) => {
          failure.push(error.into());
          Response::failure(request_id, "shutdown_incomplete", render_failures(failure))
        },
      }
    }
    else {
      Response::failure(request_id, "shutdown_incomplete", render_failures(failure))
    };
    if let Err(error) = reply.send_terminal(sink, response) {
      failure.push(error);
    }
  }
}

fn render_failures(failures: &[crate::HostError]) -> String {
  failures
    .iter()
    .map(crate::HostError::diagnostic_message)
    .collect::<Vec<_>>()
    .join("\n")
}
