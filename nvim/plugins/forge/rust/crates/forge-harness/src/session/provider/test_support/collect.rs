//! Result-oriented test observers over the production session submission contract.
use std::sync::Arc;

/// Keep the temporary history root alive for the adapter's entire lifetime.
#[derive(Clone)]
pub struct ProviderTestSession {
    provider: Arc<crate::session::provider::Provider>,
    _directory: Arc<tempfile::TempDir>,
}

impl ProviderTestSession {
    /// Wrap a normalized native provider in the production bridge for isolated tests.
    pub fn from_native(native: Arc<super::EventFixtureProvider>) -> crate::error::Result<Self> {
        Self::from_registered(native.registration())
    }

    /// Share fixture history and provider receipts with the bridge for addressed dispatch tests.
    pub(crate) fn from_native_in(
        native: Arc<super::EventFixtureProvider>,
        directory: Arc<tempfile::TempDir>,
    ) -> crate::error::Result<Self> {
        Self::from_registered_in(native.registration(), directory)
    }

    /// Attach an adapter and explicit immutable metadata without reconstructing its descriptor.
    pub fn from_registered(
        registration: forge_provider_api::registry::RegisteredProvider,
    ) -> crate::error::Result<Self> {
        Self::from_registered_in(registration, Arc::new(tempfile::tempdir()?))
    }

    fn from_registered_in(
        registration: forge_provider_api::registry::RegisteredProvider,
        directory: Arc<tempfile::TempDir>,
    ) -> crate::error::Result<Self> {
        let _history = crate::settings::SettingsStore::open(directory.path())?;
        let permission_store = Arc::new(std::sync::RwLock::new(
            crate::session::approvals::store::PermissionStore::load(
                directory.path().join("permissions.toml"),
                directory.path(),
            )?,
        ));
        let permissions = Arc::new(
            crate::session::provider::approval::PermissionCoordinator::new(permission_store),
        );
        Self::with_permissions(registration, permissions, directory)
    }

    fn with_permissions(
        registration: forge_provider_api::registry::RegisteredProvider,
        permissions: Arc<crate::session::provider::approval::PermissionCoordinator>,
        directory: Arc<tempfile::TempDir>,
    ) -> crate::error::Result<Self> {
        let provider = Arc::new(crate::session::provider::Provider::new(
            forge_provider_fixtures::catalog(),
            registration,
            permissions,
            directory.path().to_path_buf(),
        ));
        Ok(Self {
            provider,
            _directory: directory,
        })
    }

    /// Get the production provider interface for journal reconciliation.
    pub fn as_provider(&self) -> &crate::session::provider::Provider {
        self.provider.as_ref()
    }

    /// Clone the production bridge for service or controller test constructors.
    pub fn provider_handle(&self) -> Arc<crate::session::provider::Provider> {
        self.provider.clone()
    }
}
