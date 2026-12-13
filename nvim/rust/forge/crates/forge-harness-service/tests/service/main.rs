#![recursion_limit = "256"]

mod cancellation;
mod checks;
mod composer;
mod coordination;
mod history;
mod input;
mod lifecycle;
mod owners;
mod persistence;
mod plan_review;
mod projection;
mod routing;
mod runtime;
mod settings;
mod startup;
mod tasks;
mod workflows;

use anyhow::{Context, Result};
use forge_diff::cache::CacheLimits;
use forge_diff::engine::DiffEngine;
use forge_git::store::RepositoryStore;
use forge_harness::{broker::InitializeRequest, exchange::Exchange, storage::SqliteStore};
use forge_harness_service::HarnessService;
use forge_protocol::{
    message::Request,
    outbound::{self, MessageReceiver, MessageSender},
};
use forge_provider_fixtures::{EventFixtureProvider, RegistrationGuard};
use forge_syntax::syntax::SourceAnalysis;
use serde_json::{Value, json};
use std::sync::Arc;

/// Exercise service routing without a host process or editor connection.
fn service() -> HarnessService {
    let diff = DiffEngine::new(CacheLimits::default(), 1);
    let syntax = SourceAnalysis::new(diff.analysis_pool());
    HarnessService::new(
        forge_provider_fixtures::catalog(),
        Arc::new(RepositoryStore::default()),
        diff,
        syntax,
    )
}

fn initialize(fixture: &tempfile::TempDir) -> Result<InitializeRequest> {
    Ok(serde_json::from_value(json!({
        "workspace":fixture.path(),
        "data_root":fixture.path().join("data"),
        "client_id":"service-test",
        "provider":{"kind":"mock","command":["mock"]},
    }))?)
}

/// Resolve the same mock identity as the service catalog.
fn descriptor() -> forge_provider_api::ProviderDescriptor {
    let catalog = forge_provider_fixtures::catalog();
    catalog
        .descriptor(&catalog.nonselectable_id().unwrap())
        .unwrap()
}

/// Give a scripted provider the default model expected by the test client.
fn install(
    root: &tempfile::TempDir,
    native: Arc<EventFixtureProvider>,
) -> Result<RegistrationGuard> {
    native.with_models(vec![serde_json::from_value(json!({
        "id":"fixture-model", "reasoning":["low","medium","high"],
        "context_window":[], "vision":false, "is_default":true,
    }))?]);
    Ok(forge_provider_fixtures::install(root.path(), native))
}

/// Read the matching response, skipping interleaved publication events.
async fn response_for(
    output: &mut forge_protocol::outbound::MessageReceiver,
    id: u64,
) -> Result<Value> {
    loop {
        let frame = output.recv().await?.context("response stream closed")?;
        let message: Value = serde_json::from_slice(frame.bytes())?;
        if message["id"] == id {
            return Ok(message);
        }
    }
}

/// Send requests over one client connection through the production service router.
struct Client<'a> {
    service: &'a HarnessService,
    sink: MessageSender,
    output: MessageReceiver,
    pending: std::collections::VecDeque<Value>,
    next_id: u64,
}

impl<'a> Client<'a> {
    fn new(service: &'a HarnessService) -> Self {
        let (sink, output) = outbound::channel();
        Self {
            service,
            sink,
            output,
            pending: Default::default(),
            next_id: 100,
        }
    }

    /// Read the full response when the test needs to inspect an error or receipt.
    async fn request(
        &mut self,
        session: Option<&str>,
        method: &str,
        params: Value,
    ) -> Result<Value> {
        let id = self.send(session, method, params).await?;
        self.response(id).await
    }

    /// Dispatch separately when another request must be sent before reading this reply.
    async fn send(&mut self, session: Option<&str>, method: &str, params: Value) -> Result<u64> {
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

    async fn response(&mut self, id: u64) -> Result<Value> {
        self.wait_for_frame(|message| message["id"] == id).await
    }

    async fn frame(&mut self) -> Result<Value> {
        self.wait_for_frame(|_| true).await
    }

    /// Preserve interleaved notifications and other replies in wire order.
    async fn wait_for_frame(&mut self, matches: impl Fn(&Value) -> bool) -> Result<Value> {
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
    async fn call(&mut self, session: Option<&str>, method: &str, params: Value) -> Result<Value> {
        let mut response = self.request(session, method, params).await?;
        response
            .get_mut("result")
            .map(Value::take)
            .with_context(|| format!("{method} failed: {response}"))
    }
    /// Open a live mock session with a separate reader for persisted outcomes.
    async fn open_session(&self, root: &tempfile::TempDir) -> Result<(String, SqliteStore)> {
        std::fs::write(root.path().join(".forge.json"), r#"{"checks":[]}"#)?;
        self.open_with(initialize(root)?).await
    }

    async fn open_with(&self, options: InitializeRequest) -> Result<(String, SqliteStore)> {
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
    async fn hold_turn(&mut self, session: &str) -> Result<Value> {
        let hold = self.mock(session, json!({"operation":"hold"})).await?;
        self.submit(session, "running", "Hold the turn").await?;
        self.mock(session, json!({"operation":"wait","id":hold["id"]}))
            .await?;
        Ok(hold)
    }

    async fn mock(&mut self, session: &str, command: Value) -> Result<Value> {
        self.call(
            Some(session),
            "session.active.provider.mock_response",
            command,
        )
        .await
    }

    /// Submit at the control revision the client sees after a stop or undo.
    async fn submit(&mut self, session: &str, id: &str, text: &str) -> Result<()> {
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
}

/// Wait for the expected exchanges to settle in durable history.
async fn settled(store: &SqliteStore, session: &str, count: usize) -> Result<Vec<Exchange>> {
    loop {
        let exchanges = store.list_exchange(session)?;
        anyhow::ensure!(
            exchanges.len() <= count,
            "expected {count} exchanges, found {}",
            exchanges.len()
        );
        if exchanges.len() == count && exchanges.iter().all(Exchange::is_finished) {
            return Ok(exchanges);
        }
        tokio::task::yield_now().await;
    }
}
