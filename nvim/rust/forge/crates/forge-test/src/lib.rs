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
    pub use forge_harness::error::Result;
}
use crate::provider::{EventFixtureProvider, MockProvider};
use forge_git::store::RepositoryStore;
use forge_harness::error::{Context, Result};
use forge_harness::{broker::InitializeRequest, exchange::Exchange, storage::SqliteStore};
use forge_harness_service::HarnessService;
use forge_protocol::message::{Message, Response};
use std::sync::Arc;

/// Exercise service routing without a host process or editor connection.
pub fn service() -> Arc<HarnessService> {
    service_with(&MockProvider::default())
}

pub fn service_with(providers: &MockProvider) -> Arc<HarnessService> {
    Arc::new(build_service(providers))
}

fn build_service(providers: &MockProvider) -> HarnessService {
    let syntax = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits { workers: 1, jobs: 1 })));
    let diff = forge_diff::engine::DiffEngine::new(std::sync::Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())), syntax.clone(), syntax.pool(), 1);
    HarnessService::new(
        providers.source(),
        Arc::new(RepositoryStore::default()),
        diff,
        syntax,
    )
}

pub fn initialize(fixture: &tempfile::TempDir) -> Result<InitializeRequest> {
    let agents = fixture.path().join(".mock/agents");
    std::fs::create_dir_all(&agents)?;
    for name in ["worker","plan-implementor"] {
        let path = agents.join(format!("{name}.md"));
        if !path.exists() {
            std::fs::write(path,format!("---\nname: {name}\ndescription: Process a sample assignment.\n---\nFollow the assignment."))?;
        }
    }
    Ok(InitializeRequest {
        workspace: fixture
            .path()
            .to_str()
            .context("invalid workspace path")?
            .into(),
        data_root: fixture
            .path()
            .join("data")
            .to_str()
            .context("invalid data path")?
            .into(),
        client_id: "service-test".into(),
        provider: forge_provider_api::ProviderLaunch {
            kind: provider::catalog()
                .nonselectable_id()
                .context("missing mock provider")?,
            command: vec!["mock".into()],
        },
        background: false,
        config_dir: None,
        permission_file: None,
        provider_launch_by_provider: Default::default(),
        model: "default".into(),
        effort: "medium".into(),
        session_id: None,
        new_session_name: None,
        goal_max_turns: 20,
    })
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
    native.with_models(vec![model("fixture-model")]);
    Ok(native)
}

/// Create a mock model with the standard reasoning levels.
pub fn model(id: &str) -> forge_provider_api::ProviderModel {
    forge_provider_api::ProviderModel {
        id: id.into(),
        reasoning: ["low", "medium", "high"].map(String::from).into(),
        context_window: Vec::new(),
        service_tiers: Vec::new(),
        vision: false,
        is_default: true,
        default_reasoning: None,
        selected_reasoning: None,
        default_context_window: None,
        selected_context_window: None,
        label: None,
        description: None,
    }
}

/// Read the matching response, skipping interleaved publication events.
pub async fn response_for(
    output: &mut forge_protocol::outbound::MessageReceiver,
    id: u64,
) -> Result<Response> {
    loop {
        let frame = output.recv().await?.context("response stream closed")?;
        if let Message::Response(response) = frame.decode()?
            && response.id == id
        {
            return Ok(response);
        }
    }
}

/// Wait for the expected exchanges to settle in durable history.
pub async fn settled(store: &SqliteStore, session: &str, count: usize) -> Result<Vec<Exchange>> {
    loop {
        let exchanges = store.list_exchange(session)?;
        forge_harness::ensure!(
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
