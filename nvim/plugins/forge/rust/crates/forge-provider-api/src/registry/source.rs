use super::{catalog::ProviderCatalog, lease::RegisteredProvider};
use crate::registration::ProviderResources;
use std::{path::PathBuf, sync::Arc};
/// Identify the owner requesting an adapter before the first binding opens.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ProviderPurpose {
    /// A session's primary adapter.
    Session,
    /// A generation request with its own temporary history binding.
    Generation,
    /// An adapter opened solely for settings discovery.
    Discovery,
}

pub(super) type Constructor = dyn Fn(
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
    pub(super) fn create(
        &self,
        launch: crate::ProviderLaunch,
        runtime_root: PathBuf,
        purpose: ProviderPurpose,
        resources: ProviderResources,
    ) -> Result<RegisteredProvider, crate::ProviderError> {
        self.catalog.create_provider(
            launch,
            runtime_root,
            purpose,
            resources,
            self.constructor.as_deref(),
        )
    }
}
