#![recursion_limit = "256"]
//! Application fixtures for the real Forge service and its scripted peers.
pub mod checks;
pub mod client;
pub mod protocol;
pub mod provider;
mod setup;
pub mod storage;
pub use client::{initialize_services, open_session};
pub use forge_provider_fixtures::{descriptor, model, with_models};
pub use setup::{SessionFixture, TestState};
pub mod prelude {
    pub use crate::provider::{MockProvider, step};
    pub use crate::{SessionFixture, TestState};
    pub use forge_harness::error::Result;
}
use crate::provider::MockProvider;
use forge_git::store::RepositoryStore;
use forge_harness::error::{Context, Result};
use forge_harness::harness::sessions::HarnessHost;
use forge_harness::history::HistoryStore;
use forge_harness::session::Exchange;
use forge_harness::session::InitializeRequest;
use std::sync::Arc;

/// Exercise service routing without a host process or editor connection.
pub fn service() -> Arc<HarnessHost> {
    service_with(&MockProvider::default())
}

pub fn service_with(providers: &MockProvider) -> Arc<HarnessHost> {
    Arc::new(build_service(providers))
}

fn build_service(providers: &MockProvider) -> HarnessHost {
    let syntax = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(
        forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
            workers: 1,
            jobs: 1,
        }),
    ));
    let diff = forge_diff::engine::DiffEngine::new(
        std::sync::Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())),
        syntax.clone(),
        syntax.pool(),
    );
    HarnessHost::new(
        providers.source(),
        Arc::new(RepositoryStore::default()),
        diff,
        syntax,
    )
}

pub fn initialize(fixture: &tempfile::TempDir) -> Result<InitializeRequest> {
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
        config_dir: None,
        source_locations: Default::default(),
        permission_file: None,
        provider_launch_by_provider: Default::default(),
        model: "default".into(),
        effort: "medium".into(),
        session_id: None,
        new_session_name: None,
        goal_max_turns: 20,
    })
}

/// Wait for the expected exchanges to settle in durable history.
pub async fn settled(store: &HistoryStore, session: &str, count: usize) -> Result<Vec<Exchange>> {
    loop {
        if let Some(exchanges) = finished_exchanges(store, session, count)? {
            return Ok(exchanges);
        }
        tokio::task::yield_now().await;
    }
}

fn finished_exchanges(store: &HistoryStore, session: &str, count: usize) -> Result<Option<Vec<Exchange>>> {
    let exchanges = store.list_exchange(session)?;
    forge_harness::ensure!(
        exchanges.len() <= count,
        "expected {count} exchanges, found {}",
        exchanges.len()
    );
    Ok((exchanges.len() == count && exchanges.iter().all(Exchange::is_finished)).then_some(exchanges))
}
