use {
  super::{SettingsActivation, SettingsBaseline, ValidatedSettings},
  crate::{
    error::{HarnessError, Result},
    history::{session::repository as session_history},
    session::{
      SessionRuntime,
      provider::{
        ProviderError, ProviderRuntime, SessionId, SettingsChange, ThreadConfiguration,
        ThreadIdentity, ThreadSettings, threads::RetainedWorkError,
      },
    },
    settings::{PortableSettings, SettingsStore},
  },
  std::sync::Arc,
};

/// Own a provider settings reconciliation independently of the session state
/// lock.
pub(crate) struct ProviderSettingsUpdate {
  deadline: Option<tokio::time::Instant>,
  configuration: ThreadConfiguration,
  selection: PortableSettings,
  baseline: Arc<SettingsBaseline>,
  runtime: Arc<ProviderRuntime>,
  thread: ThreadIdentity,
  live_session: Arc<crate::history::live_session::Session>,
}

/// Keep an ordered provider result fenced until the host commit succeeds.
pub(crate) struct ProviderSettingsWrite {
  baseline: Arc<SettingsBaseline>,
  guard: ProviderSettingsFence,
  pub(super) settings: ThreadSettings,
}

impl ProviderSettingsWrite {
  /// Release the fence and preserve the provider's ordered identity change.
  pub(super) fn confirm_saved(self) -> Option<SettingsChange> {
    self.guard.disarm();
    match self.settings {
      ThreadSettings::Applied(change) => Some(change),
      ThreadSettings::OnOpen => None,
    }
  }
}

/// Block further settings changes if an interrupted write may have reached the
/// provider.
struct ProviderSettingsFence {
  runtime: Arc<ProviderRuntime>,
  session: SessionId,
  live_session: Arc<crate::history::live_session::Session>,
  armed: bool,
}

impl ProviderSettingsFence {
  fn disarm(mut self) {
    self.armed = false;
  }
}

impl Drop for ProviderSettingsFence {
  fn drop(&mut self) {
    if self.armed {
      retain_settings_fence(&self.runtime, &self.live_session, self.session.clone());
    }
  }
}

impl ProviderSettingsUpdate {
  /// Recognize authoritative native rejection without treating independent
  /// cleanup uncertainty as unchanged.
  pub(crate) fn unchanged_failure(error: &ProviderError) -> bool {
    match error {
      ProviderError::Failure { failure, .. } => {
        failure.operation() == forge_provider_api::ProviderOperation::ThreadConfigure
          && failure.disposition() == forge_provider_api::FailureDisposition::Unchanged
      },
      ProviderError::Combined { primary, secondary } => {
        Self::unchanged_failure(primary) && secondary.iter().all(Self::unchanged_failure)
      },
      ProviderError::InputNotConsumed(Some(cause))
      | ProviderError::WithSource { error: cause, .. } => Self::unchanged_failure(cause),
      ProviderError::Unsupported(_) => true,
      ProviderError::Contract(_)
      | ProviderError::Cleanup(_)
      | ProviderError::Execution(_)
      | ProviderError::RuntimeVersion(_)
      | ProviderError::RuntimeLaunch { .. }
      | ProviderError::UnsentAndUnrecorded { .. }
      | ProviderError::InputNotConsumed(None)
      | ProviderError::MutationUnconfirmed
      | ProviderError::Cancelled
      | ProviderError::Interrupted
      | ProviderError::Retryable(_)
      | ProviderError::EventSend(_) => false,
    }
  }

  /// Restrict native mutation to the original command budget before its worker
  /// starts.
  pub(crate) fn restrict_deadline(&mut self, deadline: tokio::time::Instant) {
    self.deadline = Some(
      self
        .deadline
        .map_or(deadline, |current| current.min(deadline)),
    );
  }

  /// Retain the write through cancellation and return its ordered result.
  pub(crate) async fn run(self) -> Result<ProviderSettingsWrite> {
    let lane = self.live_session.configuration_lane().lock_owned().await;
    self.live_session.ensure_configuration_certain()?;
    let guard = ProviderSettingsFence {
      runtime: self.runtime,
      session: self.thread.session_id().clone(),
      live_session: self.live_session,
      armed: true,
    };
    let provider = Arc::clone(&guard.runtime.provider);
    let (send, response) = tokio::sync::oneshot::channel();
    // The spawned worker retains the transport lane even if its caller is
    // cancelled, so generation recovery cannot race a late provider write.
    guard.runtime.retain_work(async move {
      let _lane = lane;
      let configured = provider
        .thread_configure(&self.thread, self.configuration, &self.selection, self.deadline)
        .await;
      // Keep the provider's result separate from retained-work failures.
      let _ = send.send(configured);
      Ok(())
    })?;
    let configured = response.await.map_err(mutation_unconfirmed)?;
    guard
      .runtime
      .collect_retained_work()
      .await
      .map_err(mutation_unconfirmed)?;
    let settings = match configured {
      Ok(settings) => settings,
      Err(error) => {
        if Self::unchanged_failure(&error) {
          guard.disarm();
        }
        return Err(error.into());
      },
    };
    Ok(ProviderSettingsWrite {
      baseline: self.baseline,
      guard,
      settings,
    })
  }
}

/// Capture provider work when the validated change affects the native binding.
pub(crate) fn provider_settings_update(
  session: &SessionRuntime,
  validated: &ValidatedSettings,
) -> Result<Option<ProviderSettingsUpdate>> {
  validated.baseline.validate(session)?;
  let SettingsActivation::Provider(_) = validated.activation
  else {
    return Ok(None);
  };
  crate::error::ensure!(
    session.info.provider_session_id == validated.baseline.session.provider_session_id,
    "native configuration binding changed during provider work"
  );
  let configured = validated.configured.as_ref();
  let selection = match &validated.defaults {
    Some(selection) => selection.clone(),
    None => {
      SettingsStore::open(&session.view.data_root)?
        .get(&configured.workspace, &configured.id, &configured.provider)?
        .desired
    },
  };
  let live_session = &session.view.session;
  live_session.ensure_configuration_certain()?;
  Ok(Some(ProviderSettingsUpdate {
    deadline: None,
    configuration: configured.into(),
    selection,
    baseline: Arc::clone(&validated.baseline),
    runtime: Arc::clone(&session.provider_runtime),
    thread: ThreadIdentity::root(&session.info.id),
    live_session: Arc::clone(live_session),
  }))
}

/// Hold a successful provider write fenced until the corresponding host commit
/// succeeds.
pub(crate) fn record_provider_settings(
  session: &SessionRuntime,
  validated: &mut ValidatedSettings,
  result: ProviderSettingsWrite,
) -> Result<()> {
  crate::error::ensure!(
    Arc::ptr_eq(&result.baseline, &validated.baseline),
    "provider result belongs to a different settings change"
  );
  validated
    .baseline
    .validate(session)
    .and_then(|()| validate_thread_settings(session, &validated.baseline, &result.settings))
    .map_err(|error| error.context(crate::session::provider::ProviderError::MutationUnconfirmed))?;
  validated.provider_write = Some(result);
  Ok(())
}

/// Reject provider session changes outside this write's ordered event stream.
pub(super) fn validate_thread_settings(
  session: &SessionRuntime,
  baseline: &SettingsBaseline,
  settings: &ThreadSettings,
) -> Result<()> {
  let ThreadSettings::Applied(change) = settings
  else {
    crate::error::ensure!(
      session.info.provider_session_id == baseline.session.provider_session_id,
      "provider session changed before the thread opened"
    );
    return Ok(());
  };
  change.validate(&crate::session::provider::ThreadIdentity::root(&session.info.id))?;
  let before = change.before_history().map(|id| id.as_str());
  let after = change.after_history().map(|id| id.as_str());
  let captured = baseline.session.provider_session_id.as_deref();
  let current = session.info.provider_session_id.as_deref();
  crate::error::ensure!(
    captured.is_none() || captured == before,
    "settings change belongs to another provider session"
  );
  crate::error::ensure!(
    current == captured || current == after || captured.is_none() && current == before,
    "provider session changed outside this settings change"
  );
  Ok(())
}

/// Ignore older identities reported before the latest settings change.
pub(in crate::session) fn retain_session_identity(
  session: &mut SessionRuntime,
  thread: &crate::session::provider::ThreadIdentity,
  identity: &forge_provider_api::ProviderSessionId,
) -> Result<()> {
  crate::error::ensure!(
    thread == &crate::session::provider::ThreadIdentity::root(&session.info.id),
    "provider session identity must come from this session's root thread"
  );
  if let Some(change) = &session.last_settings_change {
    match change.current_history(thread) {
      Ok(current) if current.as_ref() != Some(identity) => return Ok(()),
      Ok(_) => {},
      Err(_) => session.last_settings_change = None,
    }
  }
  if session.is_provisional() {
    session.info.provider_session_id = Some(identity.as_str().to_owned());
    return Ok(());
  }
  let previous = session.info.provider_session_id.as_deref();
  if previous == Some(identity.as_str()) {
    return Ok(());
  }
  let now_ms = session.clock.now_ms();
  if previous.is_some() {
    // A provisional identity can change only until the first native turn
    // establishes it.
    let mut updated = session.info.clone();
    updated.provider_session_id = Some(identity.as_str().to_owned());
    updated.updated_at_ms = now_ms;
    session_history::save_configured_session(&mut session.store, &updated, &session.client_id, None)?;
  }
  else {
    session_history::bind_initial_native_session(
      &session.store,
      &session.info.id,
      &session.client_id,
      identity,
      now_ms,
    )?;
  }
  session.info.provider_session_id = Some(identity.as_str().to_owned());
  session.info.updated_at_ms = now_ms;
  Ok(())
}

fn retain_settings_fence(
  runtime: &Arc<ProviderRuntime>,
  live_session: &crate::history::live_session::Session,
  session: SessionId,
) {
  live_session.mark_configuration_uncertain();
  let generation = Arc::clone(runtime);
  if let Err(error) = runtime.retain_work(async move {
    generation
      .fence(&session)
      .await
      .map_err(RetainedWorkError::from)
  }) {
    runtime.record_work_failure(error);
  }
}

fn mutation_unconfirmed(error: impl Into<HarnessError>) -> HarnessError {
  error.into().context(ProviderError::MutationUnconfirmed)
}
