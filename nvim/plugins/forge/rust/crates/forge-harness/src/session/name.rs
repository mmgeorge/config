//! Update the saved session name and forward it to the current provider thread.

use {
  crate::{
    clock::{Clock, SystemClock},
    error::Result,
    history::session_lease::SessionMetadataWriter,
    protocol::session::RenameSession,
    session::provider::Provider,
    session_info::SessionInfo,
  },
  forge_provider_api::BindingId,
  std::sync::{Arc, Mutex, Weak},
};

/// Keep the session's name tied to its history lease and the bound provider
/// thread.
pub(crate) struct SessionName {
  metadata: SessionMetadataWriter,
  thread: Mutex<Option<ThreadNameBinding>>,
}

impl SessionName {
  /// Start with the reserved session metadata and no provider thread.
  pub(super) fn new(metadata: SessionMetadataWriter) -> Self {
    Self {
      metadata,
      thread: Mutex::new(None),
    }
  }

  /// Read the latest name committed while the session holds its lease.
  pub(crate) fn cached_name(&self) -> Option<String> {
    self.metadata.cached_name()
  }

  /// Serialize binding changes and provider renames. Reading the committed name
  /// inside the lock prevents a late caller from forwarding an older title.
  pub(crate) fn update_provider_thread(
    &self,
    session_id: &str,
    opened: Option<(&Arc<Provider>, &BindingId)>,
  ) {
    let mut target = self
      .thread
      .lock()
      .unwrap_or_else(std::sync::PoisonError::into_inner);
    if let Some((provider, binding)) = opened {
      if target
        .as_ref()
        .is_some_and(|current| current.binding == *binding)
      {
        return;
      }
      *target = Some(ThreadNameBinding {
        provider: Arc::downgrade(provider),
        binding: binding.clone(),
      });
    }
    if let Some(target) = target.as_ref()
      && let Some(provider) = target.provider.upgrade()
      && let Some(name) = self.metadata.cached_name()
      && (opened.is_none() || !name.is_empty())
    {
      provider.thread_rename(
        &crate::session::provider::ThreadIdentity::root(session_id),
        &target.binding,
        &name,
      );
    }
  }

  /// Rename the session without waiting for the provider call.
  pub(crate) fn rename(&self, session_id: &str, request: RenameSession) -> Result<SessionInfo> {
    crate::error::ensure!(
      request.session_id == session_id,
      "session rename must target the owning session"
    );
    let session = self.metadata.rename(
      request.name.trim(),
      request.expected_name.as_deref(),
      request.opening_exchange_id.as_deref(),
      SystemClock.now_ms(),
    )?;
    self.update_provider_thread(session_id, None);
    Ok(session)
  }
}

impl crate::session::service::Service for SessionName {
  type Event<'a> = std::convert::Infallible;
  type Resources<'a> = (&'a crate::history::HistoryStore, &'a SessionInfo, &'a str);

  fn install(
    _: &crate::session::service::ServiceContext<'_, Self>,
    (store, session, client_id): Self::Resources<'_>,
  ) -> Result<Arc<Self>> {
    let metadata = crate::history::session_lease::session_metadata_writer(store, &session.id, client_id)?;
    Ok(Arc::new(Self::new(metadata)))
  }
}

/// Root binding that receives committed names for this session.
struct ThreadNameBinding {
  provider: Weak<Provider>,
  binding: BindingId,
}
