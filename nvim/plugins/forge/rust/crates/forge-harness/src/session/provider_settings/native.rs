use std::sync::Arc;

use crate::error::{Context, HarnessError, Result};
use crate::history::session_cache::SessionCache;
use crate::session::provider::threads::{CleanupWorkError, CleanupWorkKind};
use crate::session::provider::{
    ProviderError, ProviderRuntime, SessionId, SettingsChange, ThreadConfiguration, ThreadIdentity,
    ThreadSettings,
};
use crate::session::Session;
use crate::settings::{PortableSettings, SettingsStore};

use super::{SettingsBaseline, SettingsActivation, ValidatedSettings};

/// Own a provider settings reconciliation independently of the session state lock.
pub(crate) struct ProviderSettingsUpdate {
    deadline: Option<tokio::time::Instant>,
    configuration: ThreadConfiguration,
    selection: PortableSettings,
    baseline: Arc<SettingsBaseline>,
    runtime: Arc<ProviderRuntime>,
    thread: ThreadIdentity,
    session_cache: Arc<SessionCache>,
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

/// Block further settings changes if an interrupted write may have reached the provider.
struct ProviderSettingsFence {
    runtime: Arc<ProviderRuntime>,
    session: SessionId,
    session_cache: Arc<SessionCache>,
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
            retain_settings_fence(&self.runtime, &self.session_cache, self.session.clone());
        }
    }
}

impl ProviderSettingsUpdate {
    /// Recognize authoritative native rejection without treating independent cleanup uncertainty as unchanged.
    pub(crate) fn unchanged_failure(error: &ProviderError) -> bool {
        match error {
            ProviderError::Failure { failure, .. } => {
                failure.operation() == forge_provider_api::ProviderOperation::ThreadConfigure
                    && failure.disposition() == forge_provider_api::FailureDisposition::Unchanged
            }
            ProviderError::Combined { primary, secondary } => {
                Self::unchanged_failure(primary) && secondary.iter().all(Self::unchanged_failure)
            }
            ProviderError::InputNotConsumed(Some(cause))
            | ProviderError::WithSource { error: cause, .. } => Self::unchanged_failure(cause),
            ProviderError::Unsupported(_) => true,
            ProviderError::Contract(_)
            | ProviderError::Cleanup(_)
            | ProviderError::Execution(_)
            | ProviderError::RuntimeVersion(_)
            | ProviderError::RuntimeLaunch { .. }
            | ProviderError::OperationAndCleanupFailed { .. }
            | ProviderError::InputNotConsumed(None)
            | ProviderError::MutationUnconfirmed
            | ProviderError::Cancelled
            | ProviderError::Interrupted
            | ProviderError::Retryable(_)
            | ProviderError::EventSend(_) => false,
        }
    }

    /// Restrict native mutation to the original command budget before its worker starts.
    pub(crate) fn restrict_deadline(&mut self, deadline: tokio::time::Instant) {
        self.deadline = Some(
            self.deadline
                .map_or(deadline, |current| current.min(deadline)),
        );
    }

    /// Retain the write through cancellation and return its ordered result.
    pub(crate) async fn run(self) -> Result<ProviderSettingsWrite> {
        let lane = self.session_cache.configuration_lane().lock_owned().await;
        self.session_cache.ensure_configuration_certain()?;
        let guard = ProviderSettingsFence {
            runtime: self.runtime,
            session: self.thread.session_id().clone(),
            session_cache: self.session_cache,
            armed: true,
        };
        let provider = Arc::clone(&guard.runtime.provider);
        let (send, settings) = tokio::sync::oneshot::channel();
        // The spawned worker retains the transport lane even if its caller is
        // cancelled, so generation recovery cannot race a late provider write.
        let worker = guard.runtime.retain_cleanup(CleanupWorkKind::ConfigurationWrite, async move {
            let _lane = lane;
            let configured = provider
                .thread_configure(&self.thread, self.configuration, &self.selection, self.deadline)
                .await;
            // Keep the provider's result separate from retained-work failures.
            let _ = send.send(configured);
            Ok(())
        })?;
        worker
            .await
            .map_err(mutation_unconfirmed)?
            .map_err(mutation_unconfirmed)?;
        guard.runtime.collect_cleanup().await.map_err(mutation_unconfirmed)?;
        let settings = match settings.await.context("provider settings task ended without a result")? {
            Ok(settings) => settings,
            Err(error) => {
                if Self::unchanged_failure(&error) {
                    guard.disarm();
                }
                return Err(error.into());
            }
        };
        Ok(ProviderSettingsWrite {
            baseline: self.baseline,
            guard,
            settings,
        })
    }
}

impl Session {
    /// Capture provider work when the validated change affects the native binding.
    pub(crate) fn provider_settings_update(
        &self,
        validated: &ValidatedSettings,
    ) -> Result<Option<ProviderSettingsUpdate>> {
        validated.baseline.validate(self)?;
        let SettingsActivation::Provider(_) = validated.activation else {
            return Ok(None);
        };
        crate::error::ensure!(
            self.info.provider_session_id == validated.baseline.session.provider_session_id,
            "native configuration binding changed during provider work"
        );
        let configured = validated.configured.as_ref();
        let selection = match &validated.defaults {
            Some(selection) => selection.clone(),
            None => {
                SettingsStore::open(&self.observer.data_root)?
                    .get(&configured.workspace, &configured.id, &configured.provider)?
                    .desired
            }
        };
        self.observer.session_cache.ensure_configuration_certain()?;
        Ok(Some(ProviderSettingsUpdate {
            deadline: None,
            configuration: configured.into(),
            selection,
            baseline: Arc::clone(&validated.baseline),
            runtime: Arc::clone(&self.provider_runtime),
            thread: ThreadIdentity::root(&self.info.id),
            session_cache: Arc::clone(&self.observer.session_cache),
        }))
    }


    /// Hold a successful provider write fenced until the corresponding host commit succeeds.
    pub(crate) fn record_provider_settings(
        &self,
        validated: &mut ValidatedSettings,
        result: ProviderSettingsWrite,
    ) -> Result<()> {
        crate::error::ensure!(
            Arc::ptr_eq(&result.baseline, &validated.baseline),
            "provider result belongs to a different settings change"
        );
        validated
            .baseline
            .validate(self)
            .and_then(|()| self.validate_thread_settings(&validated.baseline, &result.settings))
            .map_err(|error| {
                error.context(crate::session::provider::ProviderError::MutationUnconfirmed)
            })?;
        validated.provider_write = Some(result);
        Ok(())
    }

    /// Fence an unresolved settings save after the host writes begin.
    pub(super) fn fence_settings_save(
        &self,
        write: Option<ProviderSettingsWrite>,
        error: HarnessError,
    ) -> HarnessError {
        match write {
            Some(write) => drop(write),
            None => retain_settings_fence(
                &self.provider_runtime,
                &self.observer.session_cache,
                SessionId::from(self.info.id.as_str()),
            ),
        }
        mutation_unconfirmed(error)
    }

    /// Reject provider session changes outside this write's ordered event stream.
    pub(super) fn validate_thread_settings(
        &self,
        baseline: &SettingsBaseline,
        settings: &ThreadSettings,
    ) -> Result<()> {
        let ThreadSettings::Applied(change) = settings else {
            crate::error::ensure!(
                self.info.provider_session_id == baseline.session.provider_session_id,
                "provider session changed before the thread opened"
            );
            return Ok(());
        };
        change.validate(&crate::session::provider::ThreadIdentity::root(
            &self.info.id,
        ))?;
        let before = change.before_history().map(|id| id.as_str());
        let after = change.after_history().map(|id| id.as_str());
        let captured = baseline.session.provider_session_id.as_deref();
        let current = self.info.provider_session_id.as_deref();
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
        &mut self,
        thread: &crate::session::provider::ThreadIdentity,
        identity: &forge_provider_api::ProviderSessionId,
    ) -> Result<()> {
        crate::error::ensure!(
            thread == &crate::session::provider::ThreadIdentity::root(&self.info.id),
            "provider session identity must come from this session's root thread"
        );
        if let Some(change) = &self.last_settings_change {
            match change.current_history(thread) {
                Ok(current) if current.as_ref() != Some(identity) => return Ok(()),
                Ok(_) => {}
                Err(_) => self.last_settings_change = None,
            }
        }
        if self.is_provisional() {
            self.info.provider_session_id = Some(identity.as_str().to_owned());
            return Ok(());
        }
        let previous = self.info.provider_session_id.as_deref();
        if previous == Some(identity.as_str()) {
            return Ok(());
        }
        let now_ms = self.clock.now_ms();
        if previous.is_some() {
            // A provisional identity can change only until the first native turn establishes it.
            let mut updated = self.info.clone();
            updated.provider_session_id = Some(identity.as_str().to_owned());
            updated.updated_at_ms = now_ms;
            self.store.save_leased_session(&updated, &self.client_id)?;
        } else {
            self.store.bind_initial_native_session(
                &self.info.id,
                &self.client_id,
                identity,
                now_ms,
            )?;
        }
        self.info.provider_session_id = Some(identity.as_str().to_owned());
        self.info.updated_at_ms = now_ms;
        Ok(())
    }
}

fn retain_settings_fence(
    runtime: &Arc<ProviderRuntime>,
    session_cache: &SessionCache,
    session: SessionId,
) {
    session_cache.mark_configuration_uncertain();
    let generation = Arc::clone(runtime);
    if let Err(error) = runtime.retain_cleanup(CleanupWorkKind::OwnerFence, async move {
        generation.fence(&session).await.map_err(CleanupWorkError::Provider)
    }) {
        runtime.record_cleanup_failure(error);
    }
}

fn mutation_unconfirmed(error: impl Into<HarnessError>) -> HarnessError {
    error.into().context(ProviderError::MutationUnconfirmed)
}
