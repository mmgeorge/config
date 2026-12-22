//! Own Utility generation runtimes for the lifetime of the host.

use super::TextGenerationConfig;
use crate::error::{Context, Result, ensure};
use crate::{
    permissions::store::PermissionStore,
    provider::{self, TextGeneration, text_generation::PreparedGeneration},
};
use forge_trace::TraceStore;
use std::{collections::HashMap, path::PathBuf, sync::Arc};
use tokio::sync::Mutex;

pub(super) struct GenerationRuntimes {
    providers: forge_provider_api::registry::ProviderInstanceRegistry,
    state: Mutex<GenerationState>,
}

#[derive(Default)]
struct GenerationState {
    closed: bool,
    runtimes: HashMap<GenerationKey, Arc<GenerationRuntime>>,
    retired: Vec<tokio::task::JoinHandle<Result<()>>>,
}

#[derive(Clone, PartialEq, Eq, Hash)]
struct GenerationKey {
    provider: forge_provider_api::ProviderId,
    command: Vec<String>,
    data_root: PathBuf,
    workspace: String,
}

#[derive(Clone)]
struct GenerationSelection {
    runtime: GenerationKey,
    model: forge_provider_api::ModelSelection,
    purpose: TextGeneration,
}

struct GenerationRuntime {
    provider: Arc<provider::Provider>,
    trace: Arc<TraceStore>,
    _permission_directory: tempfile::TempDir,
    collector: Mutex<Option<tokio::task::JoinHandle<Result<()>>>>,
}

impl GenerationRuntimes {
    /// Share the host catalog across generation selections.
    pub(super) fn new(providers: forge_provider_api::registry::ProviderInstanceRegistry) -> Self {
        Self {
            providers,
            state: Mutex::default(),
        }
    }
    /// Open a temporary conversation only after its input is ready.
    pub(super) async fn generate(
        &self,
        config: &TextGenerationConfig,
        workspace: &str,
        purpose: TextGeneration,
        input: &str,
        cancellation: crate::generation::CancellationToken,
        _request_id: Option<u64>,
    ) -> Result<String> {
        let selection = GenerationSelection::new(config, workspace, purpose)?;
        let runtime = self
            .state
            .lock()
            .await
            .runtime(self.providers.clone(), &selection.runtime)?;
        let prepared = runtime.prepare(&selection)?;
        prepared
            .submit(purpose.input(input), Some(cancellation))
            .await
            .with_context(|| {
                format!(
                    "{} {} generation failed",
                    runtime.provider.descriptor().label,
                    purpose.name()
                )
            })
    }

    /// Open a naming conversation independently of an admitted repository draft.
    pub(super) async fn session_name(
        &self,
        config: &TextGenerationConfig,
        workspace: &str,
        outline: &str,
    ) -> Result<String> {
        let selection = GenerationSelection::new(config, workspace, TextGeneration::SessionName)?;
        let runtime = self
            .state
            .lock()
            .await
            .runtime(self.providers.clone(), &selection.runtime)?;
        runtime
            .prepare(&selection)?
            .submit(selection.purpose.input(outline), None)
            .await
            .with_context(|| {
                format!(
                    "{} session naming failed",
                    runtime.provider.descriptor().label
                )
            })
    }

    /// Generate a recap on a registry-acquired utility owner and collect its binding before returning.
    pub(super) async fn recap(
        &self,
        config: &TextGenerationConfig,
        workspace: &str,
        history: &str,
    ) -> Result<String> {
        let selection = GenerationSelection::new(config, workspace, TextGeneration::Recap)?;
        let runtime = self
            .state
            .lock()
            .await
            .runtime(self.providers.clone(), &selection.runtime)?;
        let output = runtime
            .provider
            .generate_text(
                workspace.to_owned(),
                selection.purpose,
                selection.model,
                history,
            )
            .await?;
        selection.purpose.validate(&output)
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
            "collect repository generation: {}",
            failures.join("\n")
        );
        Ok(())
    }
}

impl GenerationSelection {
    fn new(
        config: &TextGenerationConfig,
        workspace: &str,
        purpose: TextGeneration,
    ) -> Result<Self> {
        ensure!(
            !config.model.is_empty() && config.model.len() <= 256,
            "invalid generation model identity"
        );
        Ok(Self {
            runtime: GenerationKey {
                provider: config.provider.kind.clone(),
                command: config.provider.command.clone(),
                data_root: config.data_root.clone(),
                workspace: workspace.to_owned(),
            },
            model: forge_provider_api::ModelSelection {
                model: Some(config.model.clone()),
                reasoning: config.reasoning_effort.clone().map_or(
                    forge_provider_api::ReasoningSelection::Default,
                    forge_provider_api::ReasoningSelection::Level,
                ),
                service_tier: config.service_tier,
                ..Default::default()
            },
            purpose,
        })
    }
}

impl GenerationState {
    fn runtime(
        &mut self,
        providers: forge_provider_api::registry::ProviderInstanceRegistry,
        key: &GenerationKey,
    ) -> Result<Arc<GenerationRuntime>> {
        ensure!(!self.closed, "Utility generation is shutting down");
        if let Some(runtime) = self.runtimes.get(key)
            && runtime.provider.accepts_new_bindings()
        {
            return Ok(runtime.clone());
        }
        let runtime = Arc::new(GenerationRuntime::new(providers, key)?);
        if let Some(retired) = self.runtimes.insert(key.clone(), runtime.clone()) {
            // Drop the old adapter and trace when their work drains. Keep the
            // collector result so host shutdown still observes cleanup failures.
            self.retired.push(tokio::spawn(async move { retired.collect().await }));
        }
        Ok(runtime)
    }
}

impl GenerationRuntime {
    fn new(
        providers: forge_provider_api::registry::ProviderInstanceRegistry,
        key: &GenerationKey,
    ) -> Result<Self> {
        let permission_directory = tempfile::tempdir()?;
        let permission_store = PermissionStore::load(
            permission_directory.path().join("permissions.toml"),
            &key.workspace,
        )?;
        let permission = Arc::new(provider::approval::PermissionCoordinator::new(Arc::new(
            std::sync::RwLock::new(permission_store),
        )));
        let trace = Arc::new(crate::trace::open_workspace(&key.data_root, &key.workspace)?);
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

    fn prepare(&self, selection: &GenerationSelection) -> Result<PreparedGeneration> {
        self.provider
            .prepare_text_generation(
                selection.runtime.workspace.clone(),
                selection.purpose,
                selection.model.clone(),
            )
            .map_err(Into::into)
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
        result.context("join repository generation runtime collector")?
    }

    async fn collect(&self) -> Result<()> {
        self.provider.shutdown().await?;
        let trace = self.trace.clone();
        tokio::task::spawn_blocking(move || trace.close())
            .await
            .context("join repository generation trace collector")??;
        Ok(())
    }
}
