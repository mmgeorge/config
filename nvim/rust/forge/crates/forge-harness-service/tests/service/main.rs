#![recursion_limit = "256"]

mod checks;
mod composer;
mod lifecycle;
mod routing;

use anyhow::{Context, Result};
use forge_diff::cache::CacheLimits;
use forge_diff::engine::DiffEngine;
use forge_git::store::RepositoryStore;
use forge_harness::broker::InitializeRequest;
use forge_harness_service::HarnessService;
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
