//! Open the interactive provider binding through a weak service callback without starting a turn.

use std::sync::Arc;

use futures_util::future::BoxFuture;

use crate::session::provider::Provider;

/// Open a replacement thread without keeping the session alive between restarts.
pub(crate) type OpenProviderThread = Box<
    dyn Fn(Arc<Provider>) -> BoxFuture<'static, Result<ProviderInitialization, ProviderLifecycleError>>
        + Send
        + Sync,
>;

/// Keep the provider and its resume ID together during startup.
pub(crate) struct ProviderInitialization {
    pub(crate) provider: Arc<Provider>,
    pub(crate) identity: Option<forge_provider_api::ProviderSessionId>,
}

impl ProviderInitialization {
    /// Save the session only if it still uses this provider.
    pub(crate) fn apply(
        self,
        live: &mut crate::session::Session,
    ) -> Result<(), ProviderLifecycleError> {
        if !Arc::ptr_eq(&self.provider, &live.provider_handle()) {
            return Err(ProviderLifecycleError::ProviderChanged);
        }
        live
            .commit_creation(self.identity.as_ref())
            .map_err(|error| ProviderLifecycleError::SessionUnavailable(error.to_string()))
    }
}

/// Describe a provider startup or restart failure.
#[derive(Clone, Debug, thiserror::Error)]
pub enum ProviderLifecycleError {
    /// The session closed during startup.
    #[error("the session closed during provider initialization")]
    SessionClosed,
    /// The session switched providers during startup.
    #[error("the provider changed during initialization")]
    ProviderChanged,
    /// The prior listener has not finished its original event stream.
    #[error("the prior provider observation stream is still live")]
    PreviousObservationLive,
    /// Observation work failed or was lost before a safe handoff.
    #[error("provider observation could not be retained")]
    ObservationUnavailable,
    /// Persistent settings or initialized session metadata could not be read or committed.
    #[error("provider initialization state is unavailable")]
    StateUnavailable,
    /// The provider failed to open its thread.
    #[error(transparent)]
    Provider(#[from] crate::session::provider::ProviderError),
    /// A provider restart outlived its deadline, in the named stage.
    #[error("the provider restart did not finish in time while {0}")]
    RestartOverdue(&'static str),
    /// The session cannot recover from this failure.
    #[error("session unavailable: {0}")]
    SessionUnavailable(String),
}
