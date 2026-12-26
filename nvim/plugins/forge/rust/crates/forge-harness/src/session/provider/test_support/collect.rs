//! Helpers for collecting session replies in tests.
use std::sync::Arc;

/// Keep the temporary history root alive for the adapter's entire lifetime.
#[derive(Clone)]
pub(crate) struct ProviderTestSession {
    provider: Arc<crate::session::provider::Provider>,
    _directory: Arc<tempfile::TempDir>,
}

impl ProviderTestSession {
    /// Wrap a normalized native provider in the production bridge for isolated tests.
    pub(crate) fn from_native(
        native: Arc<super::EventFixtureProvider>,
    ) -> crate::error::Result<Self> {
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
    pub(crate) fn from_registered(
        registration: forge_provider_api::registry::RegisteredProvider,
    ) -> crate::error::Result<Self> {
        Self::from_registered_in(registration, Arc::new(tempfile::tempdir()?))
    }

    fn from_registered_in(
        registration: forge_provider_api::registry::RegisteredProvider,
        directory: Arc<tempfile::TempDir>,
    ) -> crate::error::Result<Self> {
        let _history = crate::settings::SettingsStore::open(directory.path())?;
        let provider = Arc::new(crate::session::provider::Provider::new(
            registration,
            directory.path().to_path_buf(),
        ));
        Ok(Self {
            provider,
            _directory: directory,
        })
    }

    /// Share the provider with the session under test.
    pub(crate) fn provider_handle(&self) -> Arc<crate::session::provider::Provider> {
        self.provider.clone()
    }
}
