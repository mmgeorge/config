//! Drive the service through its public protocol while retaining unrelated frames.
use crate::initialize;
use forge_harness::error::{Context, Result};
use forge_harness::history::SqliteStore;
use forge_harness::protocol::input::{
    ApplyInput, CancelReceipt, CancelTurn, GetInput, GetState, InputIntent, InputSnapshot,
};
use forge_harness::session::presentation::session::PresentationRequest;
use forge_harness::session::presentation::{NodeAction, NodeRequest};
use forge_harness::session::provider::mock_response::{MockReply, MockResponseCommand};
use forge_harness::session::state::InitializeRequest;
use forge_harness_service::HarnessService;
use forge_protocol::{
    RpcRequest,
    message::{Message, Request, Response, SessionEvent},
    outbound::{self, MessageReceiver, MessageSender},
};

use std::sync::Arc;

/// Send requests over one client connection through the production service router.
pub struct Client {
    pub service: Arc<HarnessService>,
    pub sink: MessageSender,
    output: MessageReceiver,
    pending: std::collections::VecDeque<Message>,
    next_id: u64,
}

impl Client {
    /// Open an independent channel with its own request IDs and pending frames.
    pub fn observer(&self) -> Self {
        Self::new(&self.service)
    }

    pub fn new(service: &Arc<HarnessService>) -> Self {
        let (sink, output) = outbound::channel();
        Self {
            service: service.clone(),
            sink,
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
        let response = self.rpc_response(session, request).await?;
        response
            .decode_result()
            .with_context(|| format!("decode {} reply", R::METHOD))?
            .with_context(|| format!("{} failed: {:?}", R::METHOD, response.error()))
    }

    /// Retain the envelope for assertions about protocol errors.
    pub async fn rpc_response<R: RpcRequest>(
        &mut self,
        session: Option<&str>,
        request: R,
    ) -> Result<Response> {
        let id = self.send_rpc(session, request).await?;
        self.response(id).await
    }

    /// Dispatch without draining interleaved notifications or replies.
    pub async fn send_rpc<R: RpcRequest>(
        &mut self,
        session: Option<&str>,
        request: R,
    ) -> Result<u64> {
        self.dispatch(session, request.into_request(self.next_id)?)
            .await
    }

    async fn dispatch(&mut self, session: Option<&str>, request: Request) -> Result<u64> {
        let id = request.id;
        self.next_id += 1;
        let method = request.method.clone();
        self.service
            .dispatch(
                session.map(str::to_owned),
                forge_harness::protocol::RuntimeMethod::decode(&request.method)?,
                request,
                &self.sink,
            )
            .await
            .with_context(|| format!("dispatch {method}"))?;
        Ok(id)
    }

    pub fn buffered_events(&self) -> impl Iterator<Item = &SessionEvent> {
        self.pending.iter().filter_map(|message| match message {
            Message::Event(event) => Some(event),
            _ => None,
        })
    }

    /// Begin observing future publications after the caller has drained earlier replies.
    pub fn discard_buffered_notifications(&mut self) {
        self.pending
            .retain(|frame| matches!(frame, Message::Response(_)));
    }

    /// Observe the next idle publication after a held turn has been released.
    pub async fn wait_for_idle_event(&mut self) -> Result<()> {
        use forge_harness::session::{ActivityPhase, ActivitySnapshot};
        #[derive(serde::Deserialize)]
        struct ActivityChanged {
            activity: ActivitySnapshot,
        }
        self.wait_for_event::<ActivityChanged>(|name, update| {
            name == "activity_changed" && update.activity.phase == ActivityPhase::Idle
        })
        .await?;
        Ok(())
    }

    pub async fn response(&mut self, id: u64) -> Result<Response> {
        self.wait_for_frame(|frame| match frame {
            Message::Response(response) if response.id == id => Some(response.clone()),
            _ => None,
        })
        .await
    }

    pub async fn frame(&mut self) -> Result<Message> {
        if let Some(message) = self.pending.pop_front() {
            return Ok(message);
        }
        self.receive().await
    }

    async fn receive(&mut self) -> Result<Message> {
        let frame = self.output.recv().await?.context("service output closed")?;
        Ok(frame.decode()?)
    }

    /// Decode a matching session notification without consuming unrelated replies or events.
    pub async fn wait_for_event<T: serde::de::DeserializeOwned>(
        &mut self,
        matches: impl Fn(&str, &T) -> bool,
    ) -> Result<T> {
        self.wait_for_frame(|frame| {
            let Message::Event(event) = frame else {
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
    async fn wait_for_frame<T>(&mut self, select: impl Fn(&Message) -> Option<T>) -> Result<T> {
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

    /// Open a live mock session with a separate reader for persisted outcomes.
    pub async fn open_session(&self, root: &tempfile::TempDir) -> Result<(String, SqliteStore)> {
        crate::checks::empty_config(root)?;
        self.open_with(initialize(root)?).await
    }

    pub async fn open_with(&self, options: InitializeRequest) -> Result<(String, SqliteStore)> {
        let data_root = std::path::PathBuf::from(&options.data_root);
        let opened = self.service.open_session(1, options).await?;
        let snapshot: forge_harness::protocol::session::SessionSnapshot =
            opened.decode_result()?.context("session did not open")?;
        let session = snapshot.session.id;
        self.service
            .sessions
            .start_provider_session(&session, &self.sink)
            .await?;
        #[expect(
            clippy::disallowed_methods,
            reason = "observe saved history from an independent reader"
        )]
        let store = SqliteStore::read_only(&data_root)?;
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
        let mut request = ApplyInput::submit(id, text, InputIntent::Auto);
        request.operation.control_revision = queue.control_revision;
        let receipt = self.rpc(Some(session), request).await?;
        if let Some(error) = receipt.error {
            forge_harness::bail!("submission failed: {error}")
        }
        Ok(())
    }

    pub async fn stop(&mut self, session: &str, id: &str) -> Result<CancelReceipt> {
        self.rpc(
            Some(session),
            CancelTurn {
                operation_id: Some(id.into()),
                restore_prompt_if_no_output: Some(true),
            },
        )
        .await
    }

    pub async fn queue(&mut self, session: &str, id: &str, text: &str) -> Result<InputSnapshot> {
        let result = self
            .rpc(
                Some(session),
                ApplyInput::submit(id, text, InputIntent::Queue),
            )
            .await?;
        if let Some(error) = result.error {
            forge_harness::bail!("{error}")
        }
        result.snapshot.context("missing queued input")
    }

    pub async fn state(
        &mut self,
        session: &str,
    ) -> Result<forge_harness::protocol::input::ActiveState> {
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
            .mock(
                session,
                MockResponseCommand::Hold {
                    mode: None,
                    any_session: false,
                },
            )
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
        self.mock(session, MockResponseCommand::Release { id: id.into() })
            .await?;
        Ok(())
    }

    /// Dispatch a barrier operation without consuming the intervening editor events.
    pub async fn send_wait(&mut self, session: &str, id: &str) -> Result<u64> {
        self.send_rpc(Some(session), MockResponseCommand::Wait { id: id.into() })
            .await
    }

    pub async fn send_release(&mut self, session: &str, id: &str) -> Result<u64> {
        self.send_rpc(
            Some(session),
            MockResponseCommand::Release { id: id.into() },
        )
        .await
    }

    pub async fn cancel_turn(&mut self, session: &str) -> Result<CancelReceipt> {
        self.rpc(Some(session), CancelTurn::default()).await
    }
    /// Expand the same folds the editor opens, using each current snapshot's generation.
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
        let call = |request| self.service.document(Some(session.to_owned()), request);
        call(PresentationRequest::Open {
            document: document.clone(),
            view: view.clone(),
            width: width.clone(),
        })
        .await?;
        let mut opened = std::collections::HashSet::new();
        let mut sequence = 0;
        let text = loop {
            let reply = call(PresentationRequest::Snapshot {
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
                        NodeKind::Exchange
                            | NodeKind::Thought
                            | NodeKind::ToolGroup
                            | NodeKind::Tool
                    ) && node.display != NodeDisplay::Full
                        && opened.insert(node.id.0.clone())
                });
            let Some(node) = folded else {
                break snapshot
                    .block
                    .iter()
                    .flat_map(|block| block.text.rows())
                    .collect::<Vec<_>>()
                    .join("\n");
            };
            sequence += 1;
            call(PresentationRequest::Node {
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
        call(PresentationRequest::Close { document }).await?;
        Ok(text)
    }
}
