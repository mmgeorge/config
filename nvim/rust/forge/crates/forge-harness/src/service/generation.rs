//! Own repository generation runtimes for the lifetime of the host.

use super::TextGenerationConfig;
use crate::{
    permissions::store::PermissionStore,
    provider::{self, TextGeneration, text_generation::PreparedGeneration},
};
use anyhow::{Context, Result, ensure};
use forge_trace::TraceStore;
use std::{collections::HashMap, path::PathBuf, sync::Arc};
use tokio::sync::Mutex;
use tracing::{Instrument, instrument::WithSubscriber};

pub(super) struct GenerationRuntimes {
    providers: forge_provider_api::registry::ProviderSource,
    state: Mutex<GenerationState>,
}

#[derive(Default)]
struct GenerationState {
    closed: bool,
    runtimes: HashMap<GenerationKey, Arc<GenerationRuntime>>,
    active: Option<GenerationSelection>,
    spare: Option<PreparedGeneration>,
}

#[derive(Clone, PartialEq, Eq, Hash)]
struct GenerationKey {
    provider: forge_provider_api::ProviderId,
    command: Vec<String>,
    data_root: PathBuf,
    workspace: String,
}

#[derive(Clone, PartialEq, Eq)]
struct GenerationSelection {
    runtime: GenerationKey,
    model: forge_provider_api::ModelSelection,
    purpose: TextGeneration,
}

struct GenerationRuntime {
    provider: provider::Provider,
    trace: Arc<TraceStore>,
    _permission_directory: tempfile::TempDir,
    collector: Mutex<Option<tokio::task::JoinHandle<Result<()>>>>,
}

impl GenerationRuntimes {
    /// Share the host catalog across generation selections.
    pub(super) fn new(providers: forge_provider_api::registry::ProviderSource) -> Self {
        Self {
            providers,
            state: Mutex::default(),
        }
    }
    /// Start preparing the active selection while the repository evidence is collected.
    pub(super) async fn prepare(
        &self,
        config: &TextGenerationConfig,
        workspace: &str,
        purpose: TextGeneration,
        request_id: Option<u64>,
    ) -> Result<()> {
        let selection = GenerationSelection::new(config, workspace, purpose)?;
        let mut state = self.state.lock().await;
        let runtime = state.activate(self.providers.clone(), &selection)?;
        if !state
            .spare
            .as_ref()
            .is_some_and(PreparedGeneration::available)
        {
            state.spare = Some(runtime.prepare(&selection, request_id)?);
        }
        Ok(())
    }

    /// Take the prepared conversation and refill the spare when the claimed binding is ready.
    pub(super) async fn generate(
        &self,
        config: &TextGenerationConfig,
        workspace: &str,
        purpose: TextGeneration,
        input: &str,
        cancellation: crate::generation::CancellationToken,
        request_id: Option<u64>,
    ) -> Result<String> {
        let selection = GenerationSelection::new(config, workspace, purpose)?;
        let (runtime, prepared) = {
            let mut state = self.state.lock().await;
            let runtime = state.activate(self.providers.clone(), &selection)?;
            let prepared = match state.spare.take().filter(PreparedGeneration::available) {
                Some(prepared) => prepared,
                None => runtime.prepare(&selection, request_id)?,
            };
            (runtime, prepared)
        };
        let mut ready = prepared.readiness();
        let (span, dispatch) = runtime.span(&selection, request_id);
        async {
            let refill = async {
                let prepared = tokio::select! {
                    biased;
                    _ = cancellation.cancelled() => return,
                    prepared = ready.wait_for(|ready| *ready) => prepared.is_ok(),
                };
                if !prepared {
                    return;
                }
                let mut state = self.state.lock().await;
                if !state.closed && state.active.as_ref() == Some(&selection) && state.spare.is_none() {
                    match runtime.prepare(&selection, None) {
                        Ok(spare) => state.spare = Some(spare),
                        Err(error) => tracing::debug!(target: "forge::provider", event_name = "isolated.generation.spare_failed", %error),
                    }
                }
            };
            let (result, ()) = tokio::join!(
                prepared.submit(purpose.input(input), Some(cancellation.clone()), request_id),
                refill,
            );
            let result = result.with_context(|| {
                format!("{} {} generation failed", runtime.provider.descriptor().label, purpose.name())
            });
            if let Err(error) = &result {
                tracing::error!(target: "forge::provider", event_name = "isolated.generation.failed", error = %format_args!("{error:#}"));
            }
            result
        }
        .instrument(span)
        .with_subscriber(dispatch)
        .await
    }

    /// Close admission and collect each runtime and its retained jobs.
    pub(super) async fn shutdown(&self) -> Result<()> {
        let mut state = self.state.lock().await;
        state.closed = true;
        state.spare.take();
        let outcomes = futures_util::future::join_all(
            state
                .runtimes
                .iter()
                .map(|(key, runtime)| async move { (key.clone(), runtime.shutdown().await) }),
        )
        .await;
        let mut failures = Vec::new();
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
    fn activate(
        &mut self,
        providers: forge_provider_api::registry::ProviderSource,
        selection: &GenerationSelection,
    ) -> Result<Arc<GenerationRuntime>> {
        ensure!(!self.closed, "repository generation is shutting down");
        let key = &selection.runtime;
        let runtime = match self.runtimes.get(key) {
            Some(runtime) => runtime.clone(),
            None => {
                let runtime = Arc::new(GenerationRuntime::new(providers, key)?);
                self.runtimes.insert(key.clone(), runtime.clone());
                runtime
            }
        };
        if self.active.as_ref() != Some(selection) {
            self.spare.take();
            self.active = Some(selection.clone());
        }
        Ok(runtime)
    }
}

impl GenerationRuntime {
    fn new(
        providers: forge_provider_api::registry::ProviderSource,
        key: &GenerationKey,
    ) -> Result<Self> {
        let permission_directory = tempfile::tempdir()?;
        let permission_store = PermissionStore::load(
            permission_directory.path().join("permissions.json"),
            &key.workspace,
        )?;
        let permission = Arc::new(provider::approval::PermissionCoordinator::new(Arc::new(
            std::sync::RwLock::new(permission_store),
        )));
        let trace = Arc::new(crate::trace::open(&key.data_root)?);
        let native = providers.create(
            provider::ProviderLaunch {
                kind: key.provider.clone(),
                command: key.command.clone(),
            },
            crate::storage::state::directory(&key.data_root),
            forge_provider_api::registry::ProviderPurpose::Generation,
        )?;
        Ok(Self {
            provider: provider::Provider::new(
                providers.catalog(),
                native,
                permission,
                trace.clone(),
                key.data_root.clone(),
            ),
            trace,
            _permission_directory: permission_directory,
            collector: Mutex::new(None),
        })
    }

    fn prepare(
        &self,
        selection: &GenerationSelection,
        request_id: Option<u64>,
    ) -> Result<PreparedGeneration> {
        let (span, dispatch) = self.span(selection, request_id);
        tracing::dispatcher::with_default(&dispatch, || {
            let _entered = span.enter();
            self.provider
                .prepare_text_generation(
                    selection.runtime.workspace.clone(),
                    selection.purpose,
                    selection.model.clone(),
                )
                .map_err(Into::into)
        })
    }

    fn span(
        &self,
        selection: &GenerationSelection,
        request_id: Option<u64>,
    ) -> (tracing::Span, tracing::Dispatch) {
        let dispatch = self.trace.dispatch();
        let generation_id = format!("generation-{}", uuid::Uuid::new_v4());
        let span = tracing::dispatcher::with_default(&dispatch, || {
            tracing::info_span!(
                parent: None,
                "isolated.generation",
                request_id,
                process_id = std::process::id(),
                session_id = generation_id.as_str(),
                method = "repository.generation",
                provider = selection.runtime.provider.as_str()
            )
        });
        (span, dispatch)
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
        self.provider
            .shutdown()
            .with_subscriber(self.trace.dispatch())
            .await?;
        let trace = self.trace.clone();
        tokio::task::spawn_blocking(move || trace.close())
            .await
            .context("join repository generation trace collector")??;
        Ok(())
    }
}
