#![recursion_limit = "256"]
//! Application fixtures for the real Forge service and its scripted peers.
pub mod checks;
pub mod client;
pub mod provider;
mod setup;
pub mod storage;
pub use forge_test_support::{diagnostics, git_repository, protocol};
pub use setup::{QueuedInput, Setup, Submission, Test, TestState};
pub mod prelude {
    pub use crate::{
        Test, TestState,
        provider::{MockProvider, step},
    };
    pub use anyhow::Result;
}
use crate::provider::{EventFixtureProvider, MockProvider};
use anyhow::{Context, Result};
use forge_diff::cache::CacheLimits;
use forge_diff::engine::DiffEngine;
use forge_git::store::RepositoryStore;
use forge_harness::{broker::InitializeRequest, exchange::Exchange, storage::SqliteStore};
use forge_harness_service::HarnessService;
use forge_syntax::syntax::SourceAnalysis;
use serde_json::{Value, json};
use std::sync::Arc;

/// Exercise service routing without a host process or editor connection.
pub fn service() -> Arc<HarnessService> {
    service_with(&MockProvider::default())
}

pub fn service_with(providers: &MockProvider) -> Arc<HarnessService> {
    Arc::new(build_service(providers))
}

fn build_service(providers: &MockProvider) -> HarnessService {
    let diff = DiffEngine::new(CacheLimits::default(), 1);
    let syntax = SourceAnalysis::new(diff.analysis_pool());
    HarnessService::new(
        providers.source(),
        Arc::new(RepositoryStore::default()),
        diff,
        syntax,
    )
}

pub fn initialize(fixture: &tempfile::TempDir) -> Result<InitializeRequest> {
    Ok(serde_json::from_value(json!({
        "workspace":fixture.path(),
        "data_root":fixture.path().join("data"),
        "client_id":"service-test",
        "provider":{"kind":"mock","command":["mock"]},
    }))?)
}

/// Resolve the same mock identity as the service catalog.
pub fn descriptor() -> forge_provider_api::ProviderDescriptor {
    let catalog = provider::catalog();
    catalog
        .descriptor(&catalog.nonselectable_id().unwrap())
        .unwrap()
}

/// Give a scripted provider the default model expected by the test client.
pub fn with_models(native: Arc<EventFixtureProvider>) -> Result<Arc<EventFixtureProvider>> {
    native.with_models(vec![model("fixture-model")?]);
    Ok(native)
}

fn model(id: &str) -> Result<forge_provider_api::ProviderModel> {
    Ok(serde_json::from_value(json!({
        "id":id, "reasoning":["low","medium","high"],
        "context_window":[], "vision":false, "is_default":true,
    }))?)
}

/// Read the matching response, skipping interleaved publication events.
pub async fn response_for(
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

/// Wait for the expected exchanges to settle in durable history.
pub async fn settled(store: &SqliteStore, session: &str, count: usize) -> Result<Vec<Exchange>> {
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
