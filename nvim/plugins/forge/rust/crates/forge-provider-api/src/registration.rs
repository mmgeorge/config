//! Adapter declarations available before a provider starts or negotiates a binding.

use crate::{
    ProviderCapability, ProviderDescriptor, ProviderError, ProviderId, ProviderLaunch,
    discovery::NativeSources, provider::Provider, session::McpLaunch, testing::ProviderTestControl,
};
use serde::Serialize;
use std::{
    any::Any,
    path::{Path, PathBuf},
    sync::{Arc, Mutex, OnceLock},
};

type ModelList<T> = Result<Vec<T>, ProviderError>;
type CatalogSlot<T> = Arc<tokio::sync::OnceCell<ModelList<T>>>;

/// Describes a provider identity available to generic consumers.
#[derive(Clone, Debug, Serialize, Eq, PartialEq)]
#[serde(rename_all = "snake_case")]
pub struct ProviderRegistration {
    /// Opaque canonical identity persisted by Harness.
    pub id: ProviderId,
    /// User-facing display label.
    pub label: &'static str,
    /// User-facing integration detail shown in provider selection.
    pub detail: &'static str,
    /// Whether interactive selection may offer this entry.
    pub selectable: bool,
    /// Normalized capability declarations declared by the adapter.
    pub capability: ProviderCapability,
    /// Default executable command for editor launch configuration.
    pub command: &'static [&'static str],
    /// Adapter-owned defaults for background generation, when supported.
    pub background_generation: Option<BackgroundGenerationDefaults>,
}

impl ProviderRegistration {
    /// Get baseline support before negotiation with a native session.
    pub fn descriptor(self) -> ProviderDescriptor {
        ProviderDescriptor {
            kind: self.id,
            label: self.label.to_owned(),
            capability: self.capability,
        }
    }
}

/// Default model and reasoning settings for background generation.
#[derive(Clone, Debug, Serialize, Eq, PartialEq)]
#[serde(rename_all = "snake_case")]
pub struct BackgroundGenerationDefaults {
    /// Preferred model identifier.
    pub model: &'static str,
    /// Preferred reasoning level.
    pub reasoning_effort: &'static str,
}

/// Define the default and native argument writer for a provider launch setting.
#[derive(Clone, Copy)]
pub enum LaunchSetting {
    /// Fixed switch controlled by the adapter.
    Managed(bool),
    /// Editable switch and its default state.
    Switch {
        enabled: bool,
        configure: fn(&mut Vec<String>, &str, bool),
    },
    /// Append a token limit only when the user overrides the native default.
    ContextWindow(fn(&mut Vec<String>, i64)),
}

/// A native setting advertised without starting the CLI.
pub struct ProviderFeature {
    /// Stable native preference key within the provider.
    pub id: &'static str,
    /// Short picker label.
    pub label: &'static str,
    /// Behavior and ownership of the native feature.
    pub description: &'static str,
    /// Native launch policy.
    pub setting: LaunchSetting,
}

/// Describe the adapter's verified process isolation before acquisition.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ProviderAllocation {
    /// Allocate a native owner exclusively for the operation or conversation.
    Dedicated,
    /// Share a native owner across compatible launches with independently collectable bindings.
    Shared,
}

/// Construct a lazy adapter for the selected allocation without starting native work.
pub type ProviderFactory =
    fn(ProviderLaunch, PathBuf, ProviderResources) -> Result<ProviderInstance, ProviderError>;

/// Share discovery across compatible launches without sharing binding ownership.
#[derive(Clone, Default)]
pub struct ProviderResources {
    pub(crate) workspace: Option<PathBuf>,
    pub(crate) process_owner: Option<Arc<dyn forge_process::process::ProcessOwner>>,
    pub(crate) loss: crate::registry::InstanceLossReporter,
    models: Arc<OnceLock<Arc<dyn Any + Send + Sync>>>,
}

impl ProviderResources {
    /// Get the workspace selected by registry allocation, independent of the first operation.
    pub fn workspace(&self) -> Option<&Path> {
        self.workspace.as_deref()
    }

    /// Get the process owner retained for the entire shared generation.
    pub fn process_owner(&self) -> Option<Arc<dyn forge_process::process::ProcessOwner>> {
        self.process_owner.clone()
    }

    /// Get the generation-specific failure signal for the native supervisor.
    pub fn loss_reporter(&self) -> crate::registry::InstanceLossReporter {
        self.loss.clone()
    }

    /// Get the catalog type chosen by this registration, including native-only metadata.
    /// Every factory call for the same launch key must use the same entry type.
    pub fn model_catalog<T: Send + Sync + 'static>(&self) -> Arc<SharedModels<T>> {
        self.models
            .get_or_init(|| Arc::new(SharedModels::<T>::default()))
            .clone()
            .downcast()
            .expect("one provider registration owns each launch key")
    }
}

/// Retain successful discovery and let overlapping callers observe the same failure.
pub struct SharedModels<T = crate::ProviderModel> {
    current: Mutex<CatalogSlot<T>>,
}

impl<T> Default for SharedModels<T> {
    fn default() -> Self {
        Self {
            current: Mutex::default(),
        }
    }
}

impl<T: Clone> SharedModels<T> {
    /// Load once per generation. Dropping an unfinished initializer allows a waiter to take over.
    pub async fn get_or_load(&self, load: impl Future<Output = ModelList<T>>) -> ModelList<T> {
        let current = self.current.lock().unwrap().clone();
        self.load(&current, load).await
    }

    /// Repeat a read when the account changes before its result arrives.
    pub async fn get_or_read<F, Fut>(&self, read: F) -> ModelList<T>
    where
        F: Fn() -> Fut + Sync,
        Fut: Future<Output = ModelList<T>>,
    {
        loop {
            let current = self.current.lock().unwrap().clone();
            let models = self.load(&current, read()).await?;
            if Arc::ptr_eq(&current, &self.current.lock().unwrap()) {
                return Ok(models);
            }
        }
    }

    /// Populate an idle catalog from a conversation's initialization response.
    /// An existing discovery retains ownership even if its reply has not arrived yet.
    pub fn seed(&self, models: Vec<T>) {
        let _ = self.current.lock().unwrap().set(Ok(models));
    }

    /// Detach any pending load so it cannot populate the replacement catalog.
    pub fn invalidate(&self) {
        *self.current.lock().unwrap() = Arc::default();
    }

    async fn load(
        &self,
        current: &CatalogSlot<T>,
        load: impl Future<Output = ModelList<T>>,
    ) -> ModelList<T> {
        let result = current.get_or_init(|| load).await;
        if result.is_err() {
            let mut slot = self.current.lock().unwrap();
            if Arc::ptr_eq(&slot, current) {
                *slot = Arc::default();
            }
        }
        result.clone()
    }
}

/// Static adapter declaration. Reading metadata never opens a native connection.
pub struct ProviderDefinition {
    /// Canonical name stored in session history.
    pub id: &'static str,
    /// User-facing name.
    pub label: &'static str,
    /// Integration detail shown during selection.
    pub detail: &'static str,
    /// Whether to show this provider in interactive selection.
    pub selectable: bool,
    /// Additional names accepted at selection time.
    pub aliases: &'static [&'static str],
    /// Launch switches offered to the editor.
    pub features: &'static [ProviderFeature],
    /// Default program followed by its arguments.
    pub command: &'static [&'static str],
    /// Model preferences used for background generation.
    pub background_generation: Option<BackgroundGenerationDefaults>,
    /// Declare support before binding-specific negotiation.
    pub capability: fn() -> ProviderCapability,
    /// Locate native files for a workspace without opening the adapter.
    pub native_sources: fn(&Path, Option<&Path>) -> NativeSources,
    /// Explain any unsupported MCP launch settings.
    pub mcp_launch_incompatibility: fn(&McpLaunch) -> Option<&'static str>,
    /// Declare whether sibling bindings can survive failure and forced collection independently.
    pub allocation: ProviderAllocation,
    /// Construct the adapter without establishing a live transport.
    pub create: ProviderFactory,
}

impl ProviderDefinition {
    /// Get the typed identity shared by this adapter and the catalog.
    pub fn identity(&self) -> ProviderId {
        ProviderId::new(self.id).expect("adapter identities are valid")
    }

    /// Collect the serializable declaration without exposing aliases or launch hooks.
    pub fn registration(&self) -> ProviderRegistration {
        ProviderRegistration {
            id: self.identity(),
            label: self.label,
            detail: self.detail,
            selectable: self.selectable,
            capability: (self.capability)(),
            command: self.command,
            background_generation: self.background_generation.clone(),
        }
    }
}

/// Native owner and its optional scripted controls.
pub struct ProviderInstance {
    /// Provider that will accept binding operations.
    pub adapter: Arc<dyn Provider>,
    /// Deterministic controls supplied by a scripted provider.
    pub test_control: Option<Arc<dyn ProviderTestControl>>,
}
