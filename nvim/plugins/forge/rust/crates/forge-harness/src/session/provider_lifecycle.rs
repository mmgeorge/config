//! Open the interactive provider binding through a weak service callback
//! without starting a turn.

pub(crate) use crate::error::ProviderLifecycleError;
use {crate::session::provider::Provider, futures_util::future::BoxFuture, std::sync::Arc};

/// Open a replacement thread without keeping the session alive between
/// restarts.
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
    live: &mut crate::session::SessionRuntime,
  ) -> Result<(), ProviderLifecycleError> {
    if !Arc::ptr_eq(&self.provider, &live.provider_handle()) {
      return Err(ProviderLifecycleError::ProviderChanged);
    }
    live
      .commit_creation(self.identity.as_ref())
      .map_err(|error| ProviderLifecycleError::SessionUnavailable(error.to_string()))
  }
}
