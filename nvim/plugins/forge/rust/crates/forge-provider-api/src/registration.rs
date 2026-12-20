//! Adapter declarations available before a provider starts or negotiates a binding.

use crate::{
    ProviderCapability, ProviderDescriptor, ProviderError, ProviderId, ProviderLaunch,
    discovery::NativeSources, provider::Provider, session::McpLaunch, testing::ProviderTestControl,
};
use serde::Serialize;
use std::{
    path::{Path, PathBuf},
    sync::Arc,
};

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

/// A native switch and its Forge launch policy, advertised without starting the CLI.
pub struct ProviderFeature {
    /// Stable native preference key within the provider.
    pub id: &'static str,
    /// Short picker label.
    pub label: &'static str,
    /// Behavior and ownership of the native feature.
    pub description: &'static str,
    /// Launch value in the absence of an explicit preference.
    pub enabled: bool,
    /// Only editable switches supply an adapter-owned launch handler.
    pub configure: Option<fn(&mut Vec<String>, &str, bool)>,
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
    fn(ProviderLaunch, PathBuf, ProviderAllocation) -> Result<ProviderInstance, ProviderError>;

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
