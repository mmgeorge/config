//! Open provider bindings and forward native events to the session.

use super::*;
use crate::session::provider_lifecycle::{
    OpenProviderThread, ProviderInitialization, ProviderLifecycleError,
};
use tokio::sync::watch;

pub(super) type StartupOutcome = Option<std::result::Result<(), ProviderLifecycleError>>;

/// Keep startup joinable while multiple requests await its outcome.
pub(super) struct ProviderStartup {
    pub(super) task: tokio::task::JoinHandle<()>,
    outcome: watch::Receiver<StartupOutcome>,
}

impl ProviderStartup {
    /// Check whether startup opened the thread successfully.
    pub(super) fn succeeded(&self) -> bool {
        matches!(*self.outcome.borrow(), Some(Ok(())))
    }

    /// Read the original startup failure for shutdown reporting.
    pub(super) fn failure(&self) -> Option<ProviderLifecycleError> {
        self.outcome
            .borrow()
            .as_ref()
            .and_then(|outcome| outcome.as_ref().err().cloned())
    }
}

/// Create a provider restart callback without keeping the session handle alive.
pub(super) fn reopen_thread(handle: std::sync::Weak<SessionHandle>) -> OpenProviderThread {
    Box::new(move |provider| {
        let handle = handle.clone();
        Box::pin(async move {
            let handle = handle
                .upgrade()
                .ok_or(ProviderLifecycleError::SessionClosed)?;
            open_provider_thread(&handle, provider).await
        })
    })
}

/// Open the root thread, copying a pending fork first.
async fn open_provider_thread(
    session_handle: &Arc<SessionHandle>,
    provider: Arc<crate::session::provider::Provider>,
) -> std::result::Result<ProviderInitialization, ProviderLifecycleError> {
    if session_handle.input_stopping.load(Ordering::Acquire) {
        return Err(ProviderLifecycleError::SessionClosed);
    }
    let revision = session_handle.services.provider.revision.load(Ordering::Acquire);
    let session_id = session_handle.services.view.session_id();
    let thread = crate::session::provider::ThreadIdentity::root(session_id);
    provider
        .check_startup_resources(&thread)
        .map_err(|error| ProviderLifecycleError::SessionUnavailable(error.to_string()))?;
    let (request, registry, pending_fork) = {
        let live = session_handle.session.lock().await;
        if !Arc::ptr_eq(&provider, &live.provider_handle()) {
            return Err(ProviderLifecycleError::ProviderChanged);
        }
        let request = live.interactive_open_request().map_err(|error| {
            lifecycle_failure(
                forge_provider_api::ProviderOperation::ThreadOpen,
                forge_provider_api::ProviderErrorKind::Persistence,
                forge_provider_api::ProviderPhase::TransportSetup,
                forge_provider_api::FailureDisposition::Unchanged,
                error,
            )
        })?;
        let pending_fork = request
            .as_ref()
            .and_then(|target| live.pending_native_fork(target));
        let registry = live.provider_threads();
        (request, registry, pending_fork)
    };
    let Some(mut request) = request else {
        return Ok(ProviderInitialization {
            provider,
            identity: None,
        });
    };
    registry
        .open_thread(thread.session_id())
        .await
        .map_err(|error| {
            lifecycle_failure(
                forge_provider_api::ProviderOperation::ThreadOpen,
                forge_provider_api::ProviderErrorKind::Persistence,
                forge_provider_api::ProviderPhase::TransportSetup,
                forge_provider_api::FailureDisposition::Unchanged,
                error,
            )
        })?;
    if let Some((source, fork)) = pending_fork {
        let fork_thread = fork.target.clone();
        let copied = match source.thread_fork(fork).await {
            Ok(copied) => copied,
            Err(error) => {
                let cleanup = source.close_thread(&fork_thread).await;
                return Err(ProviderLifecycleError::Provider(match cleanup {
                    Ok(_) => error,
                    Err(secondary) => crate::session::provider::ProviderError::Combined {
                        primary: Box::new(error),
                        secondary: vec![secondary],
                    },
                }));
            }
        };
        request.provider_session_id = Some(copied.clone());
        session_handle.session
            .lock()
            .await
            .retain_native_fork_identity(copied)
            .map_err(|error| ProviderLifecycleError::SessionUnavailable(error.to_string()))?;
    }
    let identity = provider.thread_open(request).await?;
    provider
        .check_startup_resources(&thread)
        .map_err(|error| ProviderLifecycleError::SessionUnavailable(error.to_string()))?;
    if session_handle.input_stopping.load(Ordering::Acquire) {
        return Err(ProviderLifecycleError::SessionClosed);
    }
    if revision != session_handle.services.provider.revision.load(Ordering::Acquire)
        || !Arc::ptr_eq(&provider, &session_handle.provider_handle())
    {
        return Err(ProviderLifecycleError::ProviderChanged);
    }
    Ok(ProviderInitialization { provider, identity })
}

pub(super) async fn startup(
    session_handle: &Arc<SessionHandle>,
) -> Option<watch::Receiver<StartupOutcome>> {
    let mut startup = session_handle.provider_startup.lock().await;
    if session_handle.input_stopping.load(Ordering::Acquire) {
        return None;
    }
    if let Some(previous) = startup.as_ref() {
        let startup_succeeded = previous.succeeded()
            && session_handle
                .provider_startup_error
                .lock()
                .expect("provider startup state poisoned")
                .is_none();
        if !previous.task.is_finished() || startup_succeeded {
            return Some(previous.outcome.clone());
        }
        startup.take();
    }
    let previous_failure = session_handle
        .provider_startup_error
        .lock()
        .expect("provider startup state poisoned")
        .clone();
    let handle = Arc::downgrade(session_handle);
    let provider = session_handle.provider_handle();
    let (complete, outcome) = watch::channel(None);
    let task = tokio::spawn(async move {
        let Some(handle) = handle.upgrade() else {
            return;
        };
        let session_id = handle.services.view.session_id();
        let inherited_model_catalog =
            crate::session::provider_settings::inherited_model_catalog(&*handle.session.lock().await)
                .transpose();
        let initialized = open_provider_thread(&handle, provider.clone()).await;
        let mut result = handle.sender.initialize_provider(initialized).await;
        let thread = crate::session::provider::ThreadIdentity::root(session_id);
        if result.is_ok() {
            result = provider
                .check_startup_resources(&thread)
                .map_err(|error| ProviderLifecycleError::SessionUnavailable(error.to_string()));
        }
        if result.is_ok() && handle.services.view.input.is_provisional() {
            result = handle
                .commit_provisional_input(&provider)
                .map_err(|error| ProviderLifecycleError::SessionUnavailable(error.to_string()));
        }
        if result.is_ok() {
            provider.clear_startup_resources(&thread);
        }
        // Prefer the opened conversation's catalog. A failed open can still use
        // workspace discovery to correct inherited settings for a later attempt.
        if let Some(catalog) = inherited_model_catalog
            && !matches!(
                &result,
                Err(ProviderLifecycleError::ProviderChanged
                    | ProviderLifecycleError::SessionClosed)
            )
        {
            handle.resolve_inherited_model_settings(catalog);
        }
        if let Err(error) = result {
            let error = previous_failure.clone().map_or(error.clone(), |previous| {
                combine_lifecycle_failures(previous, error.into())
            });
            if matches!(
                error,
                ProviderLifecycleError::ProviderChanged | ProviderLifecycleError::SessionClosed
            ) {
                complete.send_replace(Some(Err(error)));
                return;
            }
            let message = format!("Provider initialization failed: {error}");
            *handle
                .provider_startup_error
                .lock()
                .expect("provider startup state poisoned") = Some(error.clone());
            let session_id = handle.services.view.session_id();
            // Keep startup collection independent of a disconnected or saturated UI.
            let reported_error = match handle
                .services
                .editor
                .send(provider_error(session_id, &message, None))
            {
                Ok(_) => error,
                Err(secondary) => combine_lifecycle_failures(error, secondary.into()),
            };
            *handle
                .provider_startup_error
                .lock()
                .expect("provider startup state poisoned") = Some(reported_error.clone());
            complete.send_replace(Some(Err(reported_error)));
        } else {
            *handle
                .provider_startup_error
                .lock()
                .expect("provider startup state poisoned") = None;
            complete.send_replace(Some(Ok(())));
        }
    });
    *startup = Some(ProviderStartup {
        task,
        outcome: outcome.clone(),
    });
    Some(outcome)
}

fn lifecycle_failure(
    operation: forge_provider_api::ProviderOperation,
    kind: forge_provider_api::ProviderErrorKind,
    phase: forge_provider_api::ProviderPhase,
    disposition: forge_provider_api::FailureDisposition,
    source: impl std::error::Error + Send + Sync + 'static,
) -> ProviderLifecycleError {
    ProviderLifecycleError::Provider(
        crate::session::provider::ProviderError::from_failure(
            forge_provider_api::ProviderOperationError::new(operation, kind)
                .at_phase(phase, disposition),
            None,
        )
        .with_source(source),
    )
}

fn combine_lifecycle_failures(
    primary: ProviderLifecycleError,
    secondary: crate::error::HarnessError,
) -> ProviderLifecycleError {
    use forge_provider_api::{ProviderErrorKind, ProviderOperation};

    let primary = match primary {
        ProviderLifecycleError::Provider(error) => error,
        error => crate::session::provider::ProviderError::failure(
            ProviderOperation::ThreadOpen,
            ProviderErrorKind::Unknown,
        )
        .with_source(error),
    };
    let secondary = crate::session::provider::ProviderError::failure(
        ProviderOperation::ThreadOpen,
        ProviderErrorKind::Transport,
    )
    .with_source(secondary);
    ProviderLifecycleError::Provider(crate::session::provider::ProviderError::Combined {
        primary: Box::new(primary),
        secondary: vec![secondary],
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn lifecycle_combination_retains_both_failures() {
        let primary = lifecycle_failure(
            forge_provider_api::ProviderOperation::ThreadOpen,
            forge_provider_api::ProviderErrorKind::Persistence,
            forge_provider_api::ProviderPhase::TransportSetup,
            forge_provider_api::FailureDisposition::Unchanged,
            std::io::Error::other("state read failed"),
        );
        let combined = combine_lifecycle_failures(
            primary,
            crate::error::HarnessError::Io(std::io::Error::other("notice delivery failed")),
        );
        let ProviderLifecycleError::Provider(crate::session::provider::ProviderError::Combined {
            primary,
            secondary,
        }) = combined
        else {
            panic!("independent startup and notice failures should remain combined");
        };
        assert!(
            std::error::Error::source(primary.as_ref())
                .is_some_and(|error| error.is::<std::io::Error>())
        );
        assert_eq!(secondary.len(), 1);
        assert!(
            std::error::Error::source(&secondary[0])
                .is_some_and(|error| error.is::<crate::error::HarnessError>())
        );
    }
}
