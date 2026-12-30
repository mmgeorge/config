//! Drive the service through its public protocol while retaining unrelated
//! frames.
use {
  crate::{
    initialize,
    protocol::input::{ActiveState, GetInput, GetState},
  },
  forge_harness::{
    error::{Context, HarnessError, Result},
    harness::sessions::HarnessService,
    history::HistoryStore,
    protocol::{
      input::{ApplyInput, CancelReceipt, CancelTurn, InputSnapshot},
      session::{InitializeSession, SessionSnapshot},
    },
    session::{
      InitializeRequest,
      provider::mock_response::{MockReply, MockResponseCommand},
      timeline::ViewRequest,
    },
  },
  forge_protocol::{
    CommandTask, Commands, Handler, HostRequest, RequestContext, RpcRequest,
    message::{Request, Response},
    outbound,
  },
  forge_transcript::nodes::{NodeAction, NodeRequest},
  std::{collections::HashMap, sync::Arc},
};

type Handlers = HashMap<&'static str, Handler<HarnessError>>;

/// Send requests over one client connection through the production service
/// router.
pub struct Client {
  pub service: Arc<HarnessService>,
  pub sink: outbound::Sender,
  handlers: Handlers,
  output: outbound::Receiver,
  pending: std::collections::VecDeque<outbound::Message>,
  next_id: u64,
}

/// Open a session over a connection that closes after the reply.
pub async fn open_session(
  host: &Arc<HarnessService>,
  initialize: InitializeRequest,
) -> Result<Response> {
  initialize_once(host, initialize, false).await
}

/// Start shared services over a connection that closes after the reply.
pub async fn initialize_services(
  host: &Arc<HarnessService>,
  initialize: InitializeRequest,
) -> Result<Response> {
  initialize_once(host, initialize, true).await
}

fn handlers(host: &Arc<HarnessService>) -> Handlers {
  let mut handlers = Handlers::new();
  host.clone().register(|method, handler| {
    assert!(handlers.insert(method, handler).is_none(), "duplicate Forge command: {method}");
  });
  handlers
}

async fn initialize_once(
  host: &Arc<HarnessService>,
  initialize: InitializeRequest,
  services_only: bool,
) -> Result<Response> {
  let request = InitializeSession {
    services_only,
    use_saved_provider: false,
    attachment: None,
    initialize,
  };
  Client::new(host).initialize(request).await
}

impl Client {
  /// Open a connection with its own request IDs and pending frames.
  pub fn new(service: &Arc<HarnessService>) -> Self {
    let (sink, output) = outbound::channel();
    Self {
      service: service.clone(),
      sink,
      handlers: handlers(service),
      output,
      pending: Default::default(),
      next_id: 100,
    }
  }

  /// Send a typed editor operation and decode its successful reply.
  pub async fn rpc<R: RpcRequest>(
    &mut self,
    session: Option<&str>,
    request: R,
  ) -> Result<R::Response> {
    self.rpc_as(session, request).await
  }

  /// Send an operation whose reply shape the caller selects through its
  /// parameters.
  pub async fn rpc_as<T: serde::de::DeserializeOwned>(
    &mut self,
    session: Option<&str>,
    request: impl HostRequest,
  ) -> Result<T> {
    let method = request.method();
    let response = self.rpc_response(session, request).await?;
    response
      .decode_result()
      .with_context(|| format!("decode {method} reply"))?
      .with_context(|| format!("{method} failed: {:?}", response.error()))
  }

  /// Retain the envelope for assertions about protocol errors.
  pub async fn rpc_response(
    &mut self,
    session: Option<&str>,
    request: impl HostRequest,
  ) -> Result<Response> {
    let id = self.send_rpc(session, request).await?;
    self.response(id).await
  }

  /// Send a request without draining interleaved notifications or replies.
  pub async fn send_rpc(
    &mut self,
    session: Option<&str>,
    request: impl HostRequest,
  ) -> Result<u64> {
    let request = Request::new(self.next_id, request.method(), request)?;
    self.send_request(session, request).await
  }

  /// Reserve work in request order for concurrent tests and alternate reply sinks.
  pub fn reserve_request(
    &self,
    session: Option<&str>,
    request: Request,
    sink: &outbound::Sender,
  ) -> Result<CommandTask<HarnessError>> {
    let handler = self.handlers.get(request.method.as_str()).context("unknown Forge method")?;
    let context = RequestContext::new(request.id, session.map(str::to_owned), sink.clone());
    handler(context, request)
  }

  async fn send_request(&mut self, session: Option<&str>, request: Request) -> Result<u64> {
    let id = request.id;
    self.next_id += 1;
    self.reserve_request(session, request, &self.sink)?
      .await
      .with_context(|| format!("send request {id}"))?;
    Ok(id)
  }

  /// Begin observing future publications after the caller has drained earlier
  /// replies.
  pub fn discard_buffered_notifications(&mut self) {
    self
      .pending
      .retain(|frame| matches!(frame, outbound::Message::Response(_)));
  }

  /// Observe the next idle publication after a held turn has been released.
  pub async fn wait_for_idle_event(&mut self) -> Result<()> {
    use forge_harness::session::{ActivityPhase, ActivitySnapshot};
    #[derive(serde::Deserialize)]
    struct ActivityChanged {
      activity: ActivitySnapshot,
    }
    self
      .wait_for_event::<ActivityChanged>(|name, update| {
        name == "activity_changed" && update.activity.phase == ActivityPhase::Idle
      })
      .await?;
    Ok(())
  }

  /// Wait for a single-session workflow to finish before loading its exchanges.
  /// An earlier idle event can still be buffered, so check the saved count and
  /// states.
  pub async fn idle_exchanges(
    &mut self,
    store: &HistoryStore,
    session: &str,
    count: usize,
  ) -> Result<Vec<forge_harness::session::Exchange>> {
    loop {
      self.wait_for_idle_event().await?;
      if let Some(exchanges) = crate::finished_exchanges(store, session, count)? {
        return Ok(exchanges);
      }
    }
  }

  pub async fn response(&mut self, id: u64) -> Result<Response> {
    self
      .wait_for_frame(|frame| match frame {
        outbound::Message::Response(response) if response.id == id => Some(response.clone()),
        _ => None,
      })
      .await
  }

  pub async fn frame(&mut self) -> Result<outbound::Message> {
    if let Some(message) = self.pending.pop_front() {
      return Ok(message);
    }
    self.receive().await
  }

  async fn receive(&mut self) -> Result<outbound::Message> {
    let (message, _) = self.output.recv().await.context("service output closed")?;
    Ok(message)
  }

  /// Decode a matching session notification without consuming unrelated replies
  /// or events.
  pub async fn wait_for_event<T: serde::de::DeserializeOwned>(
    &mut self,
    matches: impl Fn(&str, &T) -> bool,
  ) -> Result<T> {
    self
      .wait_for_frame(|frame| {
        let outbound::Message::SessionEvent(event) = frame
        else {
          return None;
        };
        event
          .decode_payload::<T>()
          .ok()
          .filter(|payload| matches(&event.event, payload))
      })
      .await
  }

  /// Preserve interleaved notifications and other replies in wire order.
  async fn wait_for_frame<T>(&mut self, select: impl Fn(&outbound::Message) -> Option<T>) -> Result<T> {
    if let Some((index, selected)) = self
      .pending
      .iter()
      .enumerate()
      .find_map(|(index, message)| select(message).map(|selected| (index, selected)))
    {
      self.pending.remove(index);
      return Ok(selected);
    }
    loop {
      let message = self.receive().await?;
      if let Some(selected) = select(&message) {
        return Ok(selected);
      }
      self.pending.push_back(message);
    }
  }

  /// Initialize the host over this connection and keep its reply for
  /// assertions.
  pub async fn initialize(&mut self, request: InitializeSession) -> Result<Response> {
    self.rpc_response(None, request).await
  }

  /// Open a live mock session with a separate reader for persisted outcomes.
  pub async fn open_session(&mut self, root: &tempfile::TempDir) -> Result<(String, HistoryStore)> {
    crate::checks::empty_config(root)?;
    self.open_with(initialize(root)?).await
  }

  pub async fn open_with(&mut self, options: InitializeRequest) -> Result<(String, HistoryStore)> {
    let data_root = std::path::PathBuf::from(&options.data_root);
    let opened = self
      .initialize(InitializeSession {
        services_only: false,
        use_saved_provider: false,
        attachment: None,
        initialize: options,
      })
      .await?;
    let snapshot: SessionSnapshot = opened.decode_result()?.context("session did not open")?;
    let session = snapshot.session.details.id;
    #[expect(
      clippy::disallowed_methods,
      reason = "observe saved history from an independent reader"
    )]
    let store = HistoryStore::read_only(&data_root)?;
    Ok((session, store))
  }

  /// Keep a real turn active while the client exercises another request.
  pub async fn hold_turn(&mut self, session: &str) -> Result<String> {
    let hold = self.hold(session).await?;
    self.submit(session, "running", "Hold the turn").await?;
    self.wait(session, &hold).await?;
    Ok(hold)
  }

  pub(crate) async fn mock(
    &mut self,
    session: &str,
    command: MockResponseCommand,
  ) -> Result<MockReply> {
    self.rpc(Some(session), command).await
  }

  /// Submit at the revision the client sees after a stop or undo.
  pub async fn submit(&mut self, session: &str, id: &str, text: &str) -> Result<()> {
    let queue = self.rpc(Some(session), GetInput {}).await?;
    let mut request = ApplyInput::submit(id, text)?;
    request.operation.pause_revision = queue.pause_revision;
    let receipt = self.rpc(Some(session), request).await?;
    if let Some(error) = receipt.error {
      forge_harness::bail!("submission failed: {error}")
    }
    Ok(())
  }

  pub async fn stop(&mut self, session: &str, id: &str) -> Result<CancelReceipt> {
    self
      .rpc(Some(session), CancelTurn {
        operation_id: Some(id.into()),
        restore_prompt_if_no_output: Some(true),
      })
      .await
  }

  pub async fn queue(&mut self, session: &str, id: &str, text: &str) -> Result<InputSnapshot> {
    let result = self
      .rpc(Some(session), ApplyInput::queue(id, text)?)
      .await?;
    if let Some(error) = result.error {
      forge_harness::bail!("{error}")
    }
    result.snapshot.context("missing queued input")
  }

  pub async fn state(&mut self, session: &str) -> Result<ActiveState> {
    self.rpc(Some(session), GetState {}).await
  }

  pub fn provider<'a>(&'a mut self, session: &'a str) -> crate::provider::ProviderTurn<'a> {
    crate::provider::ProviderTurn {
      client: self,
      session,
    }
  }

  pub async fn hold(&mut self, session: &str) -> Result<String> {
    let MockReply::Held { id } = self
      .mock(session, MockResponseCommand::Hold {
        mode: None,
        any_session: false,
      })
      .await?
    else {
      forge_harness::bail!("expected a hold")
    };
    Ok(id)
  }

  /// Wait for arrival and return the prompt that reached the provider.
  pub async fn wait(&mut self, session: &str, id: &str) -> Result<String> {
    let MockReply::Pending { prompt, .. } = self
      .mock(session, MockResponseCommand::Wait { id: id.into() })
      .await?
    else {
      forge_harness::bail!("expected a pending provider prompt")
    };
    Ok(prompt)
  }

  pub async fn release(&mut self, session: &str, id: &str) -> Result<()> {
    self
      .mock(session, MockResponseCommand::Release { id: id.into() })
      .await?;
    Ok(())
  }

  /// Dispatch a barrier operation without consuming the intervening editor
  /// events.
  pub async fn send_wait(&mut self, session: &str, id: &str) -> Result<u64> {
    self
      .send_rpc(Some(session), MockResponseCommand::Wait { id: id.into() })
      .await
  }

  pub async fn send_release(&mut self, session: &str, id: &str) -> Result<u64> {
    self
      .send_rpc(Some(session), MockResponseCommand::Release { id: id.into() })
      .await
  }

  pub async fn cancel_turn(&mut self, session: &str) -> Result<CancelReceipt> {
    self.rpc(Some(session), CancelTurn::default()).await
  }

  /// Expand the same folds the editor opens, using each current snapshot's
  /// generation.
  pub async fn transcript(&self, session: &str) -> Result<String> {
    use forge_buffer::{
      identity::{DocumentId, ViewId},
      node::{NodeDisplay, NodeKind},
      patch::BufferSnapshot,
      width::WidthProfile,
    };
    let document = DocumentId("owner-transcript".into());
    let view = ViewId("owner-view".into());
    let width = WidthProfile::default();
    let call = |request| self.service.view(Some(session.to_owned()), request);
    call(ViewRequest::Open {
      document: document.clone(),
      view: view.clone(),
      width: width.clone(),
    })
    .await?;
    let mut opened = std::collections::HashSet::new();
    let mut sequence = 0;
    let text = loop {
      let reply = call(ViewRequest::Snapshot {
        document: document.clone(),
      })
      .await?;
      let snapshot: BufferSnapshot = reply.into_snapshot()?;
      let folded = snapshot
        .block
        .iter()
        .filter_map(|block| block.metadata.node.as_ref())
        .find(|node| {
          matches!(
            node.kind,
            NodeKind::Exchange | NodeKind::Thought | NodeKind::ToolGroup | NodeKind::Tool
          ) && node.display != NodeDisplay::Full
            && opened.insert(node.id.0.clone())
        });
      let Some(node) = folded
      else {
        break snapshot
          .block
          .iter()
          .flat_map(|block| block.text.rows())
          .collect::<Vec<_>>()
          .join("\n");
      };
      sequence += 1;
      call(ViewRequest::Node {
        request: NodeRequest {
          document: document.clone(),
          view: view.clone(),
          sequence,
          node: node.id.0.clone(),
          generation: node.generation,
          action: NodeAction::SetExpansion { expanded: true },
          rows: 64,
          width: width.clone(),
        },
      })
      .await?;
    };
    call(ViewRequest::Close { document }).await?;
    Ok(text)
  }
}
