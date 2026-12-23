//! Open the interactive provider binding through a weak service callback without starting a turn.

use std::{future::Future, pin::Pin, sync::Arc};

use crate::session::provider::Provider;

/// Retain a provider initialization future in the exchange owner's active stage.
pub(crate) type ProviderInitializationFuture =
    Pin<Box<dyn Future<Output = Result<ProviderInitialization, ProviderLifecycleFailure>> + Send>>;

/// Bridge the service-owned observation listener without retaining the session controller.
#[derive(Clone)]
pub(crate) struct ProviderLifecycle {
    prepare: Arc<dyn Fn(Arc<Provider>) -> ProviderInitializationFuture + Send + Sync>,
}

impl ProviderLifecycle {
    /// Create a callback whose controller capture must remain weak.
    pub(crate) fn new(
        prepare: impl Fn(Arc<Provider>) -> ProviderInitializationFuture + Send + Sync + 'static,
    ) -> Self {
        Self {
            prepare: Arc::new(prepare),
        }
    }

    /// Prepare the already published provider generation without owning its domain commit.
    pub(crate) fn prepare(&self, provider: Arc<Provider>) -> ProviderInitializationFuture {
        (self.prepare)(provider)
    }
}

/// Carry the prepared provider generation back to the owner for a guarded commit.
pub(crate) enum ProviderInitialization {
    /// This session purpose has no persistent interactive native conversation.
    NotRequired { provider: Arc<Provider> },
    /// Observation is attached and the native conversation opened or resumed.
    Ready {
        provider: Arc<Provider>,
        identity: Option<forge_provider_api::ProviderSessionId>,
    },
}

impl ProviderInitialization {
    /// Accept the prepared generation only while it remains the session state's current provider.
    pub(crate) fn commit(
        self,
        session_state: &mut crate::session::state::SessionState,
    ) -> Result<(), ProviderLifecycleFailure> {
        let (provider, identity) = match &self {
            Self::NotRequired { provider } => (provider, None),
            Self::Ready { provider, identity } => (provider, identity.as_ref()),
        };
        if !Arc::ptr_eq(provider, &session_state.provider_handle()) {
            return Err(ProviderLifecycleFailure::GenerationChanged);
        }
        session_state
            .commit_creation(identity)
            .map_err(|error| ProviderLifecycleFailure::SessionUnavailable(error.to_string()))
    }
}

/// Preserve normalized lifecycle failure categories at the service-owner boundary.
#[derive(Clone, Debug, thiserror::Error)]
pub enum ProviderLifecycleFailure {
    /// The weak service owner disappeared while preparation was pending.
    #[error("the session controller closed during provider initialization")]
    ControllerClosed,
    /// A different provider generation replaced the captured preparation.
    #[error("the provider changed during initialization")]
    GenerationChanged,
    /// The prior listener has not finished its original event stream.
    #[error("the prior provider observation stream is still live")]
    PreviousObservationLive,
    /// Observation work failed or was lost before a safe handoff.
    #[error("provider observation could not be retained")]
    ObservationUnavailable,
    /// Persistent settings or initialized session metadata could not be read or committed.
    #[error("provider initialization state is unavailable")]
    StateUnavailable,
    /// A normalized adapter failure prevented native preparation.
    #[error(transparent)]
    Provider(#[from] crate::session::provider::ProviderError),
    /// A provider restart outlived its deadline, in the named stage.
    #[error("the provider restart did not finish in time while {0}")]
    RestartOverdue(&'static str),
    /// The session owner failed for its lifetime, so no recovery can start; carries the cause.
    #[error("session unavailable: {0}")]
    SessionUnavailable(String),
}
