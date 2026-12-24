//! Share workspace services and provider connections across open sessions.

use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::{Arc, RwLock};

use forge_trace::TraceStore;
use serde::{Deserialize, Serialize};

use crate::error::{Context, Result};
use crate::session::approvals::store::PermissionStore;
use crate::session::provider::approval::Approvals;
use crate::session::provider::{Provider, ProviderError, ProviderId, ProviderLaunch, ProviderRuntime};
use crate::session::tools::origin::OriginSessions;
use crate::workspace::WorkspaceKind;

/// Installation paths reported by the connected client for configuration inspection.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct SourceLocations {
    /// Shared Rust workspace.
    pub forge_rust: Option<PathBuf>,
    /// Editor integration source directory.
    pub editor_source: Option<PathBuf>,
    /// Contributor documentation entry point.
    pub documentation: Option<PathBuf>,
}

/// Initialization state supplied by the editor.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct InitializeRequest {
    /// Selects a tool-free Background conversation when enabled.
    #[serde(default)]
    pub background: bool,
    #[serde(default)]
    /// Locates the Forge configuration directory independently of the workspace.
    pub config_dir: Option<String>,
    /// Informational paths independent of storage and access policy.
    #[serde(default)]
    pub source_locations: SourceLocations,
    pub data_root: String,
    #[serde(default)]
    pub permission_file: Option<String>,
    pub workspace: String,
    pub client_id: String,
    pub provider: ProviderLaunch,
    #[serde(default)]
    /// Supplies launch descriptors for root sessions.
    pub provider_launch_by_provider: HashMap<ProviderId, ProviderLaunch>,
    #[serde(default = "default_model")]
    pub model: String,
    #[serde(default = "default_effort")]
    pub effort: String,
    pub session_id: Option<String>,
    #[serde(default)]
    pub new_session_name: Option<String>,
    #[serde(default = "default_goal_max_turns")]
    pub goal_max_turns: u32,
}

/// Own workspace services and retain provider bridges through their local collection.
pub(crate) struct WorkspaceRuntime {
    pub(super) check_commands: Arc<dyn crate::session::checks::CheckCommandExecutor>,
    pub(crate) provider_instances: forge_provider_api::registry::ProviderInstanceRegistry,
    pub(crate) providers: forge_provider_api::registry::ProviderCatalog,
    pub(crate) lsp: Arc<crate::session::tools::lsp::LspService>,
    /// Weak link from an aside to its origin session.
    pub(crate) origin_sessions: Arc<OriginSessions>,
    pub(super) repositories: Arc<forge_git::store::RepositoryStore>,
    pub(super) diff: Arc<forge_diff::engine::DiffEngine>,
    pub(super) syntax: Arc<forge_syntax::syntax::SourceAnalysis>,
    pub(super) workspace_kind: WorkspaceKind,
    pub(crate) provider_features: crate::settings::ProviderFeatures,
    pub(crate) settings_cache: crate::settings::SettingsCache,
    provider_launch_by_id: HashMap<crate::session::provider::ProviderId, ProviderLaunch>,
    provider_runtimes: std::sync::Mutex<HashMap<ProviderRuntimeKey, Arc<ProviderRuntimeStart>>>,
    retired_runtimes: Arc<std::sync::Mutex<Vec<Arc<ProviderRuntime>>>>,
    data_root: PathBuf,
    pub(crate) permission_store: Arc<RwLock<PermissionStore>>,
    pub(super) trace: Arc<TraceStore>,
}

type ProviderRuntimeStart =
    std::sync::OnceLock<std::result::Result<Arc<ProviderRuntime>, ProviderError>>;

#[derive(Clone, Eq, Hash, PartialEq)]
struct ProviderRuntimeKey {
    provider: crate::session::provider::ProviderId,
    command: Vec<String>,
    scope: ProviderRuntimeScope,
}

#[derive(Clone, Eq, Hash, PartialEq)]
enum ProviderRuntimeScope {
    Discovery(PathBuf),
    Session(forge_provider_api::registry::SessionRuntimeKey),
}

impl WorkspaceRuntime {
    /// Build provider infrastructure for a workspace already resolved by the caller.
    /// Session controllers reuse its workspace, permission scope, and caller-owned analysis engine.
    pub fn initialize(
        instances: impl Into<forge_provider_api::registry::ProviderInstanceRegistry>,
        request: &InitializeRequest,
        workspace_kind: WorkspaceKind,
        repositories: Arc<forge_git::store::RepositoryStore>,
        diff: Arc<forge_diff::engine::DiffEngine>,
        syntax: Arc<forge_syntax::syntax::SourceAnalysis>,
        check_commands: Arc<dyn crate::session::checks::CheckCommandExecutor>,
    ) -> Result<Arc<Self>> {
        let data_root = PathBuf::from(&request.data_root);
        let settings_cache = crate::settings::SettingsCache::new(&data_root)?;
        let workspace = match &workspace_kind {
            WorkspaceKind::Git(path) | WorkspaceKind::Untracked(path) => {
                path.to_string_lossy().into_owned()
            }
        };
        let trace = Arc::new(crate::trace::open_workspace(&data_root, &workspace)?);
        let permission_file = request
            .permission_file
            .as_deref()
            .map(PathBuf::from)
            .unwrap_or_else(|| data_root.join("permissions.toml"));
        let permission_store = Arc::new(RwLock::new(PermissionStore::load(
            permission_file,
            PathBuf::from(&workspace),
        )?));

        let mut provider_launch_by_id = request.provider_launch_by_provider.clone();
        provider_launch_by_id.insert(request.provider.kind.clone(), request.provider.clone());
        let provider_instances = instances.into();
        Ok(Arc::new(Self {
            providers: provider_instances.catalog(),
            provider_instances,
            check_commands,
            lsp: Arc::new(Default::default()),
            origin_sessions: Arc::default(),
            repositories,
            diff,
            syntax,
            workspace_kind,
            provider_features: crate::settings::ProviderFeatures::read_workspace(
                &data_root, &workspace,
            )?
            .1,
            settings_cache,
            provider_launch_by_id,
            provider_runtimes: Default::default(),
            retired_runtimes: Default::default(),
            data_root,
            permission_store,
            trace,
        }))
    }

    /// Resolve a provider launch against the configuration captured by this host.
    pub(crate) fn provider_launch(&self, provider: &str) -> Result<ProviderLaunch> {
        let kind = self.providers.select(provider)?;
        let launch = self
            .provider_launch_by_id
            .get(&kind)
            .cloned()
            .unwrap_or_else(|| ProviderLaunch {
                kind: kind.clone(),
                command: Vec::new(),
            });
        crate::error::ensure!(
            launch.kind == kind,
            "configured launch has a different provider identity"
        );
        Ok(launch)
    }

    pub(super) fn provider_runtime(
        &self,
        launch: &ProviderLaunch,
        session_id: &str,
        previous: Option<&Provider>,
    ) -> Result<Arc<ProviderRuntime>> {
        let workspace = match &self.workspace_kind {
            WorkspaceKind::Git(path) | WorkspaceKind::Untracked(path) => path,
        };
        let configured = self.configured_provider_launch(launch.clone());
        let scope = ProviderRuntimeScope::Session(
            self.provider_instances
                .runtime_key(&configured.kind, session_id),
        );
        self.acquire_runtime(configured, scope, workspace, previous)
    }

    fn acquire_runtime(
        &self,
        configured: ProviderLaunch,
        scope: ProviderRuntimeScope,
        workspace: &std::path::Path,
        previous: Option<&Provider>,
    ) -> Result<Arc<ProviderRuntime>> {
        let purpose = match &scope {
            ProviderRuntimeScope::Discovery(_) => {
                forge_provider_api::registry::ProviderPurpose::Discovery
            }
            ProviderRuntimeScope::Session(_) => {
                forge_provider_api::registry::ProviderPurpose::Session
            }
        };
        let key = ProviderRuntimeKey {
            provider: configured.kind.clone(),
            command: configured.command.clone(),
            scope,
        };
        if let Some(previous) = previous {
            let retired = self
                .retired_runtimes
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            if let Some(runtime) = retired
                .iter()
                .find(|old| std::ptr::eq(old.provider.as_ref(), previous))
            {
                self.collect_drained_runtime(runtime);
            }
        }
        let reservation = {
            let mut runtimes = self
                .provider_runtimes
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            let slot = runtimes.entry(key.clone()).or_default();
            if let Some(Ok(runtime)) = slot.get()
                && !runtime.provider.accepts_new_bindings()
            {
                self.retire_runtime(runtime.clone());
                *slot = Default::default();
            }
            slot.clone()
        };
        let result = reservation.get_or_init(|| {
            let provider = match previous {
                Some(provider) => {
                    provider.replacement(&self.provider_instances, configured, workspace)
                }
                None => Provider::acquire(
                    &self.provider_instances,
                    purpose,
                    configured,
                    Arc::new(Approvals::new(self.permission_store.clone())),
                    self.data_root.clone(),
                    workspace,
                ),
            }?;
            Ok(Arc::new(ProviderRuntime::new(provider, self.trace.clone())))
        });
        match result {
            Ok(runtime) => Ok(runtime.clone()),
            Err(error) => {
                let mut runtimes = self
                    .provider_runtimes
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                if runtimes
                    .get(&key)
                    .is_some_and(|current| Arc::ptr_eq(current, &reservation))
                {
                    runtimes.remove(&key);
                }
                Err(error.clone().into())
            }
        }
    }

    /// Keep the old execution registry available until each sibling has drained its own inbox.
    fn retire_runtime(&self, runtime: Arc<ProviderRuntime>) {
        self.retired_runtimes
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .push(runtime.clone());
        self.collect_drained_runtime(&runtime);
    }

    fn collect_drained_runtime(&self, runtime: &Arc<ProviderRuntime>) {
        if runtime.has_threads() || !runtime.provider.session_lost() {
            return;
        }
        let retained = self.retired_runtimes.clone();
        let runtime = runtime.clone();
        tokio::spawn(async move {
            // Host shutdown joins the same collection and retries failed cleanup.
            if runtime.shutdown().await.is_ok() {
                retained
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .retain(|old| !Arc::ptr_eq(old, &runtime));
            }
        });
    }

    /// Apply the process switches captured during host initialization.
    pub(crate) fn configured_provider_launch(&self, mut launch: ProviderLaunch) -> ProviderLaunch {
        self.provider_features.apply(self.providers, &mut launch);
        launch
    }

    /// Use the captured host switches in its workspace and resolve switches for other workspaces.
    pub(crate) fn configured_provider_launch_for_workspace(
        &self,
        launch: ProviderLaunch,
        workspace: &str,
    ) -> Result<ProviderLaunch> {
        let current = match self.workspace_kind() {
            WorkspaceKind::Git(path) | WorkspaceKind::Untracked(path) => path,
        };
        if current == Path::new(workspace) {
            return Ok(self.configured_provider_launch(launch));
        }
        let (_, features) =
            crate::settings::ProviderFeatures::read_workspace(&self.data_root, workspace)?;
        let mut launch = launch;
        features.apply(self.providers, &mut launch);
        Ok(launch)
    }

    /// Keep the discovery bridge alive across settings reads and new-session model selection.
    pub(crate) fn discovery_provider(
        &self,
        provider: &str,
        workspace: &str,
    ) -> Result<Arc<Provider>> {
        let launch = self
            .configured_provider_launch_for_workspace(self.provider_launch(provider)?, workspace)?;
        let scope = ProviderRuntimeScope::Discovery(PathBuf::from(workspace));
        Ok(self
            .acquire_runtime(launch, scope, Path::new(workspace), None)?
            .provider
            .clone())
    }

    /// Drain the exact dedicated generation outside the registry lock.
    pub(super) async fn release_session_provider(&self, runtime: Arc<ProviderRuntime>) -> Result<()> {
        if self
            .provider_instances
            .shares_runtime(&runtime.provider.descriptor().kind)
        {
            return Ok(());
        }
        runtime.shutdown().await?;
        self.provider_runtimes
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .retain(
                |_, slot| !matches!(slot.get(), Some(Ok(active)) if Arc::ptr_eq(active, &runtime)),
            );
        Ok(())
    }

    /// Get the workspace that this host can admit sessions for.
    pub(crate) fn workspace_kind(&self) -> &WorkspaceKind {
        &self.workspace_kind
    }

    /// Fence admission, drain provider shutdown evidence, then collect execution owners.
    pub(crate) async fn shutdown(&self) -> Result<()> {
        let reservations: Vec<_> = self
            .provider_runtimes
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .values()
            .cloned()
            .collect();
        let mut providers: Vec<_> = reservations
            .iter()
            .filter_map(|reservation| {
                reservation
                    .get_or_init(|| {
                        Err(ProviderError::failure(
                            forge_provider_api::ProviderOperation::ThreadOpen,
                            forge_provider_api::ProviderErrorKind::BindingClosed,
                        ))
                    })
                    .as_ref()
                    .ok()
                    .cloned()
            })
            .collect();
        providers.extend(
            self.retired_runtimes
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .iter()
                .cloned(),
        );
        let outcomes = futures_util::future::join_all(providers.iter().map(|runtime| async {
            runtime
                .shutdown()
                .await
                .with_context(|| format!("collect {} runtime", runtime.provider.descriptor().label))
        }))
        .await;
        let failures: Vec<_> = outcomes
            .into_iter()
            .filter_map(Result::err)
            .map(|error| format!("{error:#}"))
            .collect();
        crate::error::ensure!(failures.is_empty(), "{}", failures.join("\n"));
        Ok(())
    }

    pub fn trace(&self) -> Arc<TraceStore> {
        Arc::clone(&self.trace)
    }
}

pub(super) fn default_model() -> String {
    "default".into()
}
pub(super) fn default_effort() -> String {
    "default".into()
}
pub(super) fn default_goal_max_turns() -> u32 {
    20
}
