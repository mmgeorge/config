//! Resolve immutable adapter definitions supplied by the host.
use crate::{
    ProviderDescriptor, ProviderId,
    discovery::NativeSources,
    registration::{ProviderDefinition, ProviderFeature, ProviderRegistration},
};
use std::{
    collections::HashSet,
    path::{Path, PathBuf},
    sync::Arc,
};
use thiserror::Error;

/// Retain immutable registration metadata together with its adapter and fixture controls.
#[derive(Clone)]
pub struct RegisteredProvider {
    descriptor: ProviderDescriptor,
    adapter: Arc<dyn crate::provider::Provider>,
    test_control: Option<Arc<dyn crate::testing::ProviderTestControl>>,
}

impl RegisteredProvider {
    /// Create a registration, including explicit metadata overrides for generic fixtures.
    pub fn new(
        descriptor: ProviderDescriptor,
        adapter: Arc<dyn crate::provider::Provider>,
        test_control: Option<Arc<dyn crate::testing::ProviderTestControl>>,
    ) -> Self {
        Self {
            descriptor,
            adapter,
            test_control,
        }
    }

    /// Get immutable identity and baseline support without starting provider work.
    pub fn descriptor(&self) -> &ProviderDescriptor {
        &self.descriptor
    }

    /// Get the adapter installed for this registration.
    pub fn adapter(&self) -> &Arc<dyn crate::provider::Provider> {
        &self.adapter
    }

    /// Get optional provider-neutral deterministic controls.
    pub fn test_control(&self) -> Option<&Arc<dyn crate::testing::ProviderTestControl>> {
        self.test_control.as_ref()
    }
}

/// Reports identity lookup failures without asking callers to inspect provider names.
#[derive(Debug, Error)]
pub enum ProviderResolutionError {
    /// The registry does not contain the supplied identity or alias.
    #[error("unknown provider identity: {0}")]
    Unknown(String),
}

/// Keep an ordered set of adapter declarations with a known default and unambiguous aliases.
#[derive(Clone, Copy)]
pub struct ProviderCatalog {
    entries: &'static [ProviderDefinition],
}

/// Identify the owner requesting an adapter before the first binding opens.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ProviderPurpose {
    /// A session's primary adapter.
    Session,
    /// A delegated agent's independent adapter.
    Child,
    /// An isolated generation runtime.
    Generation,
    /// An adapter opened solely for settings discovery.
    Discovery,
}

type Constructor = dyn Fn(
        crate::ProviderLaunch,
        PathBuf,
        ProviderPurpose,
    ) -> Result<crate::registration::ProviderInstance, crate::ProviderError>
    + Send
    + Sync;

/// Pair immutable provider metadata with the host's adapter construction policy.
#[derive(Clone)]
pub struct ProviderSource {
    catalog: ProviderCatalog,
    constructor: Option<Arc<Constructor>>,
}

impl From<ProviderCatalog> for ProviderSource {
    fn from(catalog: ProviderCatalog) -> Self {
        Self {
            catalog,
            constructor: None,
        }
    }
}

impl ProviderSource {
    /// Construct adapters with resources owned by the embedding host.
    pub fn new(
        catalog: ProviderCatalog,
        constructor: impl Fn(
            crate::ProviderLaunch,
            PathBuf,
            ProviderPurpose,
        )
            -> Result<crate::registration::ProviderInstance, crate::ProviderError>
        + Send
        + Sync
        + 'static,
    ) -> Self {
        Self {
            catalog,
            constructor: Some(Arc::new(constructor)),
        }
    }

    /// Read the same declarations used to validate launches.
    pub fn catalog(&self) -> ProviderCatalog {
        self.catalog
    }

    /// Resolve the registered identity before constructing a new instance.
    pub fn create(
        &self,
        launch: crate::ProviderLaunch,
        runtime_root: PathBuf,
        purpose: ProviderPurpose,
    ) -> Result<RegisteredProvider, crate::ProviderError> {
        self.catalog
            .create_provider(launch, runtime_root, purpose, self.constructor.as_deref())
    }
}

/// Explain why the host cannot assemble its provider declarations.
#[derive(Debug, Error, PartialEq, Eq)]
pub enum CatalogError {
    /// Require an initial provider for new sessions.
    #[error("empty provider catalog")]
    Empty,
    /// Reject ambiguous names before resolving any selection.
    #[error("duplicate provider identity or alias: {0}")]
    Duplicate(&'static str),
}

impl ProviderCatalog {
    /// Validate all names once, without constructing any adapter.
    pub fn new(entries: &'static [ProviderDefinition]) -> Result<Self, CatalogError> {
        if entries.is_empty() {
            return Err(CatalogError::Empty);
        }
        let mut seen = HashSet::new();
        for entry in entries {
            for name in std::iter::once(entry.id).chain(entry.aliases.iter().copied()) {
                if !seen.insert(name) {
                    return Err(CatalogError::Duplicate(name));
                }
            }
        }
        Ok(Self { entries })
    }
    /// Construct the selected native provider without passing host-owned policies or services.
    pub fn create(
        self,
        launch: crate::ProviderLaunch,
        runtime_root: PathBuf,
    ) -> Result<RegisteredProvider, crate::ProviderError> {
        self.create_provider(launch, runtime_root, ProviderPurpose::Session, None)
    }

    /// Build a dedicated owner that may share a CLI across temporary conversations.
    pub fn create_for_generation(
        self,
        launch: crate::ProviderLaunch,
        runtime_root: PathBuf,
    ) -> Result<RegisteredProvider, crate::ProviderError> {
        self.create_provider(launch, runtime_root, ProviderPurpose::Generation, None)
    }

    fn create_provider(
        self,
        launch: crate::ProviderLaunch,
        runtime_root: PathBuf,
        purpose: ProviderPurpose,
        constructor: Option<&Constructor>,
    ) -> Result<RegisteredProvider, crate::ProviderError> {
        let entry = self.lookup(launch.kind.as_str()).ok_or_else(|| {
            crate::ProviderError::failure(
                crate::ProviderOperation::ThreadOpen,
                crate::ProviderFailureKind::Initialization,
            )
        })?;
        let instance = match constructor {
            Some(create) => create(launch, runtime_root, purpose)?,
            None => (entry.create)(launch, runtime_root, purpose == ProviderPurpose::Generation)?,
        };
        Ok(RegisteredProvider::new(
            entry.registration().descriptor(),
            instance.adapter,
            instance.test_control,
        ))
    }

    /// Look up an already resolved identity. Only selection accepts aliases.
    fn lookup(self, id: &str) -> Option<&'static ProviderDefinition> {
        self.entries.iter().find(|entry| entry.id == id)
    }

    /// Get native sources for a canonical provider ID without constructing a session.
    pub fn native_sources(
        self,
        provider: &str,
        workspace: &Path,
        config: Option<&Path>,
    ) -> NativeSources {
        self.lookup(provider)
            .map(|entry| (entry.native_sources)(workspace, config))
            .unwrap_or_default()
    }

    /// Get the features supported by the registered adapter.
    pub fn features(self, provider: &str) -> &'static [ProviderFeature] {
        self.lookup(provider).map_or(&[], |entry| entry.features)
    }

    /// Resolve a canonical ID or registered legacy alias to its canonical identity.
    pub fn select(self, value: &str) -> Result<ProviderId, ProviderResolutionError> {
        self.entries
            .iter()
            .find(|entry| entry.id == value || entry.aliases.contains(&value))
            .map(ProviderDefinition::identity)
            .ok_or_else(|| ProviderResolutionError::Unknown(value.to_owned()))
    }

    /// Resolve an opaque identity to its registry registration.
    pub fn resolve(self, id: &ProviderId) -> Result<ProviderRegistration, ProviderResolutionError> {
        self.lookup(id.as_str())
            .map(ProviderDefinition::registration)
            .ok_or_else(|| ProviderResolutionError::Unknown(id.to_string()))
    }

    /// List registry-owned identities in presentation order.
    pub fn descriptors(self) -> Vec<ProviderRegistration> {
        self.entries
            .iter()
            .map(ProviderDefinition::registration)
            .collect()
    }

    /// Get the configured initial provider identity.
    pub fn default_id(self) -> ProviderId {
        self.entries[0].identity()
    }

    /// Get the provider Background generation uses when settings name none: the registry default
    /// when it supports Background sessions, otherwise the first selectable provider that does.
    pub fn background_default_id(self) -> Option<ProviderId> {
        let supports =
            |entry: &&ProviderDefinition| (entry.capability)().integration.background_generation;
        self.entries
            .first()
            .filter(supports)
            .or_else(|| {
                self.entries
                    .iter()
                    .filter(|entry| entry.selectable)
                    .find(supports)
            })
            .map(ProviderDefinition::identity)
    }

    /// Get the first provider identity excluded from interactive selection, when one exists.
    pub fn nonselectable_id(self) -> Option<ProviderId> {
        self.entries
            .iter()
            .find(|entry| !entry.selectable)
            .map(ProviderDefinition::identity)
    }

    /// Get another selectable identity for neutral identity-separation fixtures.
    pub fn alternate_id(self, id: &ProviderId) -> Option<ProviderId> {
        self.entries
            .iter()
            .find(|entry| entry.selectable && entry.id != id.as_str())
            .map(ProviderDefinition::identity)
    }

    /// Resolve an opaque identity to its complete provider descriptor.
    pub fn descriptor(
        self,
        id: &ProviderId,
    ) -> Result<ProviderDescriptor, ProviderResolutionError> {
        Ok(self.resolve(id)?.descriptor())
    }

    /// Describe the provider constraint that prevents a particular MCP server launch.
    pub fn mcp_launch_incompatibility(
        self,
        provider: &str,
        launch: &crate::session::McpLaunch,
    ) -> Option<&'static str> {
        (self.lookup(provider)?.mcp_launch_incompatibility)(launch)
    }
}
