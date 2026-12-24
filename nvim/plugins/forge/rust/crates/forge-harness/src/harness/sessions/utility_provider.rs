//! Reuse temporary provider runtimes for Utility requests.

use super::TextGenerationConfig;
use crate::error::{Context, Result, ensure};
use crate::{
    session::approvals::store::PermissionStore,
    session::provider::{self, TextGeneration},
};
use forge_trace::TraceStore;
use std::{collections::HashMap, path::PathBuf, sync::Arc};
use tokio::sync::Mutex;

/// Keep provider instances and their shutdown jobs for the host's Utility requests.
pub(super) struct UtilityProviders {
    providers: forge_provider_api::registry::ProviderInstanceRegistry,
    state: Mutex<UtilityProviderState>,
}

impl UtilityProviders {
    /// Open an empty pool of Utility providers.
    pub(super) fn new(providers: forge_provider_api::registry::ProviderInstanceRegistry) -> Self {
        Self {
            providers,
            state: Mutex::default(),
        }
    }

    /// Open a temporary session once its input is ready.
    pub(super) async fn generate(
        &self,
        config: &TextGenerationConfig,
        workspace: &str,
        purpose: TextGeneration,
        input: &str,
        cancellation: Option<tokio_util::sync::CancellationToken>,
    ) -> Result<String> {
        let (runtime, model) = self.select(config, workspace).await?;
        runtime
            .provider
            .prepare_text_generation(workspace.to_owned(), purpose, model)?
            .submit(purpose.input(input), cancellation)
            .await
            .with_context(|| {
                let provider = &runtime.provider.descriptor().label;
                if matches!(purpose, TextGeneration::SessionName) {
                    format!("{provider} session naming failed")
                } else {
                    format!("{provider} {} generation failed", purpose.name())
                }
            })
    }

    /// Generate a recap and collect its temporary binding before returning.
    pub(super) async fn recap(
        &self,
        config: &TextGenerationConfig,
        workspace: &str,
        history: &str,
    ) -> Result<String> {
        let (runtime, model) = self.select(config, workspace).await?;
        let output = runtime
            .provider
            .generate_text(workspace.to_owned(), TextGeneration::Recap, model, history)
            .await?;
        TextGeneration::Recap.validate(&output)
    }

    /// Close admission and collect each runtime and its retained jobs.
    pub(super) async fn shutdown(&self) -> Result<()> {
        let mut state = self.state.lock().await;
        state.closed = true;
        let outcomes = futures_util::future::join_all(
            state
                .runtimes
                .iter()
                .map(|(key, runtime)| async move { (key.clone(), runtime.shutdown().await) }),
        )
        .await;
        let mut failures = Vec::new();
        while let Some(collector) = state.retired.last_mut() {
            let result = collector.await.context("join retired utility collector");
            state.retired.pop();
            if let Err(error) = result.and_then(|outcome| outcome) {
                failures.push(format!("retired utility provider: {error:#}"));
            }
        }
        for (key, outcome) in outcomes {
            match outcome {
                Ok(()) => {
                    state.runtimes.remove(&key);
                }
                Err(error) => failures.push(format!("{}: {error:#}", key.provider)),
            }
        }
        ensure!(
            failures.is_empty(),
            "collect Utility providers: {}",
            failures.join("\n")
        );
        Ok(())
    }

    async fn select(
        &self,
        config: &TextGenerationConfig,
        workspace: &str,
    ) -> Result<(Arc<UtilityProvider>, forge_provider_api::ModelSelection)> {
        ensure!(
            !config.model.is_empty() && config.model.len() <= 256,
            "invalid Utility model identity"
        );
        let key = UtilityProviderKey {
            provider: config.provider.kind.clone(),
            command: config.provider.command.clone(),
            data_root: config.data_root.clone(),
            workspace: workspace.to_owned(),
        };
        let model = forge_provider_api::ModelSelection {
            model: Some(config.model.clone()),
            reasoning: config.reasoning_effort.clone().map_or(
                forge_provider_api::ReasoningSelection::Default,
                forge_provider_api::ReasoningSelection::Level,
            ),
            service_tier: config.service_tier,
            ..Default::default()
        };
        let runtime = self
            .state
            .lock()
            .await
            .runtime(self.providers.clone(), &key)?;
        Ok((runtime, model))
    }
}

#[derive(Default)]
struct UtilityProviderState {
    closed: bool,
    runtimes: HashMap<UtilityProviderKey, Arc<UtilityProvider>>,
    retired: Vec<tokio::task::JoinHandle<Result<()>>>,
}

impl UtilityProviderState {
    fn runtime(
        &mut self,
        providers: forge_provider_api::registry::ProviderInstanceRegistry,
        key: &UtilityProviderKey,
    ) -> Result<Arc<UtilityProvider>> {
        ensure!(!self.closed, "Utility providers are shutting down");
        if let Some(runtime) = self.runtimes.get(key)
            && runtime.provider.accepts_new_bindings()
        {
            return Ok(runtime.clone());
        }
        let runtime = Arc::new(UtilityProvider::new(providers, key)?);
        if let Some(retired) = self.runtimes.insert(key.clone(), runtime.clone()) {
            // Drop the old adapter and trace when their work drains. Keep the
            // collector result so host shutdown still observes cleanup failures.
            self.retired
                .push(tokio::spawn(async move { retired.collect().await }));
        }
        Ok(runtime)
    }
}

#[derive(Clone, PartialEq, Eq, Hash)]
struct UtilityProviderKey {
    provider: forge_provider_api::ProviderId,
    command: Vec<String>,
    data_root: PathBuf,
    workspace: String,
}

struct UtilityProvider {
    provider: Arc<provider::Provider>,
    trace: Arc<TraceStore>,
    _permission_directory: tempfile::TempDir,
    collector: Mutex<Option<tokio::task::JoinHandle<Result<()>>>>,
}

impl UtilityProvider {
    fn new(
        providers: forge_provider_api::registry::ProviderInstanceRegistry,
        key: &UtilityProviderKey,
    ) -> Result<Self> {
        let permission_directory = tempfile::tempdir()?;
        let permission_store = PermissionStore::load(
            permission_directory.path().join("permissions.toml"),
            &key.workspace,
        )?;
        let permission = Arc::new(provider::approval::Approvals::new(Arc::new(
            std::sync::RwLock::new(permission_store),
        )));
        let trace = Arc::new(crate::trace::open_workspace(
            &key.data_root,
            &key.workspace,
        )?);
        let provider = provider::Provider::acquire(
            &providers,
            forge_provider_api::registry::ProviderPurpose::Generation,
            provider::ProviderLaunch {
                kind: key.provider.clone(),
                command: key.command.clone(),
            },
            permission,
            key.data_root.clone(),
            std::path::Path::new(&key.workspace),
        )?;
        Ok(Self {
            provider,
            trace,
            _permission_directory: permission_directory,
            collector: Mutex::new(None),
        })
    }
    /// Keep collection independently scheduled and retain its join across host deadlines.
    async fn shutdown(self: &Arc<Self>) -> Result<()> {
        let mut collector = self.collector.lock().await;
        let task = collector.get_or_insert_with(|| {
            let runtime = self.clone();
            tokio::spawn(async move { runtime.collect().await })
        });
        let result = task.await;
        collector.take();
        result.context("join Utility provider collector")?
    }

    async fn collect(&self) -> Result<()> {
        self.provider.shutdown().await?;
        let trace = self.trace.clone();
        tokio::task::spawn_blocking(move || trace.close())
            .await
            .context("join Utility trace collector")??;
        Ok(())
    }
}
