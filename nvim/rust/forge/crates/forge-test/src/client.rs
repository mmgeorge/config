//! Drive the service through its public protocol while retaining unrelated frames.
use crate::initialize;
use anyhow::{Context, Result};
use forge_harness::{
    broker::InitializeRequest, buffer::session::PresentationRequest, storage::SqliteStore,
};
use forge_harness_service::HarnessService;
use forge_protocol::{
    message::Request,
    outbound::{self, MessageReceiver, MessageSender},
};
use serde_json::{Value, json};

use std::sync::Arc;

/// Send requests over one client connection through the production service router.
pub struct Client {
    pub service: Arc<HarnessService>,
    pub sink: MessageSender,
    output: MessageReceiver,
    pending: std::collections::VecDeque<Value>,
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

    /// Read the full response when the test needs to inspect an error or receipt.
    pub async fn request(
        &mut self,
        session: Option<&str>,
        method: &str,
        params: Value,
    ) -> Result<Value> {
        let id = self.send(session, method, params).await?;
        self.response(id).await
    }

    /// Dispatch separately when another request must be sent before reading this reply.
    pub async fn send(
        &mut self,
        session: Option<&str>,
        method: &str,
        params: Value,
    ) -> Result<u64> {
        let id = self.next_id;
        self.next_id += 1;
        self.service
            .dispatch(
                session.map(str::to_owned),
                Request {
                    id,
                    method: method.into(),
                    params,
                },
                &self.sink,
            )
            .await
            .with_context(|| format!("dispatch {method}"))?;
        Ok(id)
    }

    pub fn buffered_frames(&self) -> impl Iterator<Item = &Value> {
        self.pending.iter()
    }

    /// Begin observing future publications after the caller has drained earlier replies.
    pub fn discard_buffered_notifications(&mut self) {
        self.pending.retain(|frame| frame.get("id").is_some());
    }

    pub async fn response(&mut self, id: u64) -> Result<Value> {
        self.wait_for_frame(|message| message["id"] == id).await
    }

    pub async fn frame(&mut self) -> Result<Value> {
        self.wait_for_frame(|_| true).await
    }

    /// Preserve interleaved notifications and other replies in wire order.
    pub async fn wait_for_frame(&mut self, matches: impl Fn(&Value) -> bool) -> Result<Value> {
        if let Some(index) = self.pending.iter().position(&matches) {
            return self.pending.remove(index).context("missing buffered frame");
        }
        loop {
            let frame = self.output.recv().await?.context("service output closed")?;
            let message = serde_json::from_slice(frame.bytes())?;
            if matches(&message) {
                return Ok(message);
            }
            self.pending.push_back(message);
        }
    }

    /// Require a successful response and preserve the diagnostic on failure.
    pub async fn call(
        &mut self,
        session: Option<&str>,
        method: &str,
        params: Value,
    ) -> Result<Value> {
        let mut response = self.request(session, method, params).await?;
        response
            .get_mut("result")
            .map(Value::take)
            .with_context(|| format!("{method} failed: {response}"))
    }
    /// Open a live mock session with a separate reader for persisted outcomes.
    pub async fn open_session(&self, root: &tempfile::TempDir) -> Result<(String, SqliteStore)> {
        std::fs::write(root.path().join(".forge.json"), r#"{"checks":[]}"#)?;
        self.open_with(initialize(root)?).await
    }

    pub async fn open_with(&self, options: InitializeRequest) -> Result<(String, SqliteStore)> {
        let data_root = std::path::PathBuf::from(&options.data_root);
        let opened = self.service.open_session(1, options).await?;
        let session = opened.result().context("session did not open")?["session"]["id"]
            .as_str()
            .context("session identity missing")?;
        self.service
            .sessions
            .start_provider_session(session, &self.sink)
            .await?;
        #[expect(
            clippy::disallowed_methods,
            reason = "observe saved history from an independent reader"
        )]
        let store = SqliteStore::read_only(&data_root)?;
        Ok((session.to_owned(), store))
    }

    /// Keep a real turn active while the client exercises another request.
    pub async fn hold_turn(&mut self, session: &str) -> Result<String> {
        let hold = self.hold(session).await?;
        self.submit(session, "running", "Hold the turn").await?;
        self.wait(session, &hold).await?;
        Ok(hold)
    }

    pub(crate) async fn mock(&mut self, session: &str, command: Value) -> Result<Value> {
        self.call(
            Some(session),
            "session.active.provider.mock_response",
            command,
        )
        .await
    }

    /// Submit at the control revision the client sees after a stop or undo.
    pub async fn submit(&mut self, session: &str, id: &str, text: &str) -> Result<()> {
        let queue = self
            .call(Some(session), "session.active.input.get", json!({}))
            .await?;
        let receipt = self
            .call(
                Some(session),
                "session.active.input.apply",
                json!({
                    "id": id, "control_revision": queue["control_revision"],
                    "action": {"kind":"submit", "message":{
                        "id":id, "text":text, "intent":"auto", "attachments":[]
                    }}
                }),
            )
            .await?;
        anyhow::ensure!(receipt["error"].is_null(), "submission failed: {receipt}");
        Ok(())
    }
    pub async fn stop(&mut self, session: &str, id: &str) -> Result<Value> {
        self.call(
            Some(session),
            "session.active.turn.cancel",
            json!({
                "operation_id": id, "restore_prompt_if_no_output": true
            }),
        )
        .await
    }

    pub async fn queue(&mut self, session: &str, id: &str, text: &str) -> Result<Value> {
        let result = self
            .call(
                Some(session),
                "session.active.input.apply",
                json!({
                    "id":id, "action":{"kind":"submit","message":{
                        "id":id,"text":text,"intent":"queue","attachments":[]
                    }}
                }),
            )
            .await?;
        anyhow::ensure!(result["error"].is_null(), "{result}");
        Ok(result["snapshot"].clone())
    }

    pub async fn state(&mut self, session: &str) -> Result<Value> {
        self.call(Some(session), "session.active.state.get", json!({}))
            .await
    }

    pub fn provider<'a>(&'a mut self, session: &'a str) -> crate::provider::ProviderTurn<'a> {
        crate::provider::ProviderTurn {
            client: self,
            session,
        }
    }

    pub async fn hold(&mut self, session: &str) -> Result<String> {
        let result = self.mock(session, json!({"operation":"hold"})).await?;
        Ok(result["id"].as_str().context("missing hold")?.to_owned())
    }

    pub async fn wait(&mut self, session: &str, id: &str) -> Result<Value> {
        self.mock(session, json!({"operation":"wait","id":id}))
            .await
    }

    pub async fn release(&mut self, session: &str, id: &str) -> Result<()> {
        self.mock(session, json!({"operation":"release","id":id}))
            .await?;
        Ok(())
    }

    /// Dispatch a barrier operation without consuming the intervening editor events.
    pub async fn send_wait(&mut self, session: &str, id: &str) -> Result<u64> {
        self.send(
            Some(session),
            "session.active.provider.mock_response",
            json!({"operation":"wait","id":id}),
        )
        .await
    }

    pub async fn send_release(&mut self, session: &str, id: &str) -> Result<u64> {
        self.send(
            Some(session),
            "session.active.provider.mock_response",
            json!({"operation":"release","id":id}),
        )
        .await
    }

    pub async fn cancel_turn(&mut self, session: &str) -> Result<Value> {
        self.call(Some(session), "session.active.turn.cancel", json!({}))
            .await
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
        let call = |request| {
            self.service
                .document(Some(session.to_owned()), request, &self.sink)
        };
        call(PresentationRequest::Open {
            document: document.clone(),
            view: view.clone(),
            width: width.clone(),
        })
        .await?;
        let mut opened = std::collections::HashSet::new();
        let mut sequence = 0;
        let text = loop {
            let snapshot: BufferSnapshot = serde_json::from_value(
                call(PresentationRequest::Snapshot {
                    document: document.clone(),
                })
                .await?,
            )?;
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
            call(serde_json::from_value(json!({
                "operation":"node", "document":document, "view":view, "sequence":sequence,
                "node":node.id.0, "generation":node.generation, "action":"set_expansion",
                "expanded":true, "rows":64, "width":width,
            }))?)
            .await?;
        };
        call(PresentationRequest::Close { document }).await?;
        Ok(text)
    }
}
