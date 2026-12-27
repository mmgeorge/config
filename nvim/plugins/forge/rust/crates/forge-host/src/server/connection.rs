use {
  message_channel::{Message, MessageChannel},
  forge_harness::session::ordering::SessionOrder,
  tokio::task::{Id, JoinError, JoinSet},
  crate::{
    HostError,
    error::{Context, Result, ensure},
    rpc::{HandshakeRequest, HandshakeResponse, IncomingRequest, ShutdownResult},
    services::Services,
  },
  forge_protocol::message::Response,
  std::{collections::HashMap, sync::Arc},
};

mod message_channel;
mod shutdown;
#[cfg(test)]
mod tests;

pub(super) use message_channel::Reply;

type TaskOutcome = std::result::Result<(Id, Result<()>), JoinError>;

/// Own the editor's channel and outstanding requests.
pub(super) struct Connection {
  channel: MessageChannel,
  tasks: JoinSet<Result<()>>,
  request_by_task: HashMap<Id, Reply>,
  session_order: SessionOrder,
}

impl Connection {
  pub(super) async fn open() -> Result<Option<(Self, Arc<Services>)>> {
    Self::initialize(MessageChannel::stdio()?).await
  }

  async fn initialize(mut channel: MessageChannel) -> Result<Option<(Self, Arc<Services>)>> {
    let Some((incoming, reply)) = channel.read().await? else {
      return Ok(None);
    };
    let services = match Self::handshake(incoming) {
      Ok(services) => services,
      Err(error) => {
        let response = HandshakeResponse::rejection(reply.id, error)?;
        channel.send_final(reply, response).await?;
        return Ok(None);
      },
    };
    channel.send(&reply, HandshakeResponse::new())?;
    let services = services.connect(channel.sink());
    let connection = Self {
      channel,
      tasks: JoinSet::new(),
      request_by_task: HashMap::new(),
      session_order: SessionOrder::default(),
    };
    Ok(Some((connection, services)))
  }

  fn handshake(incoming: IncomingRequest) -> Result<Services> {
    let request = HandshakeRequest::try_from(incoming)?;
    Services::new(request.config)
  }

  pub(super) async fn receive(&mut self) -> Result<Option<Message>> {
    loop {
      let message = tokio::select! {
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
      if message.is_shutdown()
        && let Err(error) = message.incoming.validate_context()
      {
        let reply = message.pending();
        let response = Response::failure(reply.id, "invalid_request", error.diagnostic_message());
        reply.reject(&mut self.channel, response)?;
        continue;
      }
      // A client can reuse an ID as soon as it sees the previous reply.
      while let Some(outcome) = self.tasks.try_join_next_with_id() {
        self.report(outcome)?;
      }
      let id = message.incoming.request.id;
      ensure!(
        !self.request_by_task.values().any(|reply| reply.id == id),
        "duplicate in-flight Forge request id: {id}"
      );
      return Ok(Some(message));
    }
  }

  pub(super) fn schedule(
    &mut self,
    mut message: Message,
    services: &Arc<Services>,
  ) -> Result<()> {
    let reply = message.pending();
    let operation = match crate::router::prepare(services, message.take_request()) {
      Ok(operation) => operation,
      Err(error) => return reply.fail(&mut self.channel, error),
    };
    let ticket = operation.ordered_session().map(|id| self.session_order.ticket(id));
    let services = Arc::clone(services);
    let task = self.tasks.spawn(reply.instrument(async move {
      let route = crate::router::dispatch(&services, operation, &message.sender);
      let outcome = match ticket {
        Some(ticket) => ticket.run(route).await,
        None => route.await,
      };
      message.reply(outcome).await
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

  fn pending_ids(&self) -> Vec<u64> {
    let mut ids: Vec<_> = self.request_by_task.values().map(|reply| reply.id).collect();
    ids.sort_unstable();
    ids
  }

  /// Drain replies while the editor can receive them. Detached writes outlive the pipes.
  pub(super) async fn shutdown(
    &mut self,
    services: &Services,
    ending: Result<Option<Reply>>,
  ) -> Result<()> {
    if !matches!(ending, Ok(Some(_)))
      && let Some(settle) = services.detached_shutdown()
    {
      let output = self.channel.abort().await;
      let settled = settle.await;
      self.tasks.abort_all();
      let failure = ending.err().filter(|error| {
        !matches!(error.kind(), HostError::Io(e) if e.kind() == std::io::ErrorKind::BrokenPipe)
      });
      let errors = [output.err(), settled.err(), failure].into_iter().flatten();
      return HostError::combine_all(errors).map_or(Ok(()), Err);
    }
    shutdown::drain(self, services, ending).await
  }

  fn finish(&mut self, request: Option<&Reply>, failure: &mut Vec<HostError>) {
    let Some(sink) = self.channel.finish() else { return };
    let Some(reply) = request else { return };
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
