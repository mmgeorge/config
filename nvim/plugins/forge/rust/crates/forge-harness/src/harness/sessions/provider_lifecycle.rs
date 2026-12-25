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

/// Keep the provider event queue and its listener together.
pub(super) struct ProviderEventListener {
    event_queue: Arc<crate::session::provider::threads::EventQueue>,
    pub(super) task: tokio::task::JoinHandle<Result<()>>,
}

impl SessionHandle {
    /// Create a provider restart callback without keeping the session handle alive.
    pub(super) fn reopen_thread(handle: std::sync::Weak<Self>) -> OpenProviderThread {
        Box::new(move |provider| {
            let handle = handle.clone();
            Box::pin(async move {
                let handle = handle
                    .upgrade()
                    .ok_or(ProviderLifecycleError::SessionClosed)?;
                handle
                    .open_provider_thread(provider)
                    .await
            })
        })
    }

    /// Attach the provider event listener and open the root thread.
    async fn open_provider_thread(
        self: &Arc<Self>,
        provider: Arc<crate::session::provider::Provider>,
    ) -> std::result::Result<ProviderInitialization, ProviderLifecycleError> {
        if self.input_stopping.load(Ordering::Acquire) {
            return Err(ProviderLifecycleError::SessionClosed);
        }
        let revision = self.services.provider.revision.load(Ordering::Acquire);
        let session_id = self.services.view.session_id();
        let thread = crate::session::provider::ThreadIdentity::root(session_id);
        provider
            .check_startup_resources(&thread)
            .map_err(|error| ProviderLifecycleError::SessionUnavailable(error.to_string()))?;
        let (request, registry, pending_fork) = {
            let lock_started = Instant::now();
            let live = self.session.lock().await;
            tracing::info!(
                event_name = "startup.provider",
                session_id,
                phase = "broker_lock_wait",
                duration_ms = lock_started.elapsed().as_secs_f64() * 1000.0
            );
            if !Arc::ptr_eq(&provider, &live.provider_handle()) {
                return Err(ProviderLifecycleError::ProviderChanged);
            }
            let prepare_started = Instant::now();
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
            let prepared = (request, registry, pending_fork);
            drop(live);
            tracing::info!(
                event_name = "startup.provider",
                session_id,
                phase = "prepare_request",
                duration_ms = prepare_started.elapsed().as_secs_f64() * 1000.0
            );
            prepared
        };
        let Some(mut request) = request else {
            return Ok(ProviderInitialization {
                provider,
                identity: None,
            });
        };
        let attach_started = Instant::now();
        self.attach_provider_events(&provider).await?;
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
        tracing::info!(
            event_name = "startup.provider",
            session_id,
            phase = "attach_events",
            duration_ms = attach_started.elapsed().as_secs_f64() * 1000.0
        );
        if let Some((source, fork)) = pending_fork {
            let started = Instant::now();
            let fork_thread = fork.target.clone();
            let copied = match source.thread_fork_open(fork).await {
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
            {
                let mut timing = self
                    .fork_timing
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                if let Some(records) = timing.as_mut() {
                    super::record_fork_timing(
                        records,
                        session_id,
                        "provider.copy_checkpoint",
                        started,
                    );
                } else {
                    tracing::info!(
                        event_name = "startup.fork",
                        session_id,
                        phase = "provider.copy_checkpoint",
                        duration_ms = started.elapsed().as_secs_f64() * 1000.0
                    );
                }
                for record in copied.timing {
                    tracing::info!(event_name = "startup.fork", session_id, phase = %record.phase,
                        duration_ms = record.duration_ms);
                    if let Some(records) = timing.as_mut() {
                        records.push(record);
                    }
                }
            }
            request.provider_session_id = Some(copied.provider_session_id.clone());
            self.session
                .lock()
                .await
                .retain_native_fork_identity(copied.provider_session_id)
                .map_err(|error| ProviderLifecycleError::SessionUnavailable(error.to_string()))?;
        }
        let open_started = Instant::now();
        let identity = provider.thread_open(request).await;
        tracing::info!(
            event_name = "startup.provider",
            session_id,
            phase = "thread_open",
            duration_ms = open_started.elapsed().as_secs_f64() * 1000.0,
            success = identity.is_ok()
        );
        let identity = identity?;
        provider
            .check_startup_resources(&thread)
            .map_err(|error| ProviderLifecycleError::SessionUnavailable(error.to_string()))?;
        if self.input_stopping.load(Ordering::Acquire) {
            return Err(ProviderLifecycleError::SessionClosed);
        }
        if revision != self.services.provider.revision.load(Ordering::Acquire)
            || !Arc::ptr_eq(&provider, &self.provider_handle())
        {
            return Err(ProviderLifecycleError::ProviderChanged);
        }
        Ok(ProviderInitialization { provider, identity })
    }

    /// Start the provider and let the session record its native thread ID.
    pub(super) async fn start_provider(self: &Arc<Self>, sink: &MessageSender) {
        if let Err(error) = self.attach_editor(sink) {
            tracing::warn!(%error, session_id = self.services.view.session_id(), "could not attach editor output");
            return;
        }
        let _ = self.provider_startup_outcome().await;
    }

    /// A caller without an editor attachment needs the committed fork in its reply.
    pub(super) async fn wait_for_provider(self: &Arc<Self>, sink: &MessageSender) -> Result<()> {
        self.attach_editor(sink)?;
        let mut outcome = self
            .provider_startup_outcome()
            .await
            .context("provider startup requires a ready conversation")?;
        outcome
            .wait_for(Option::is_some)
            .await
            .context("provider startup worker ended before reporting an outcome")?
            .clone()
            .expect("startup outcome was published")
            .map_err(crate::error::HarnessError::from)
    }

    pub(super) async fn provider_startup_outcome(
        self: &Arc<Self>,
    ) -> Option<watch::Receiver<StartupOutcome>> {
        let mut startup = self.provider_startup.lock().await;
        if self.input_stopping.load(Ordering::Acquire) {
            return None;
        }
        if let Some(previous) = startup.as_ref() {
            let startup_succeeded = previous.succeeded()
                && self
                    .provider_startup_error
                    .lock()
                    .expect("provider startup state poisoned")
                    .is_none();
            if !previous.task.is_finished() || startup_succeeded {
                return Some(previous.outcome.clone());
            }
            startup.take();
        }
        let previous_failure = self
            .provider_startup_error
            .lock()
            .expect("provider startup state poisoned")
            .clone();
        let handle = Arc::downgrade(self);
        let provider = self.provider_handle();
        let (complete, outcome) = watch::channel(None);
        let started = Instant::now();
        let task = tokio::spawn(async move {
            let Some(handle) = handle.upgrade() else {
                return;
            };
            let session_id = handle.services.view.session_id();
            let catalog_started = Instant::now();
            let inherited_model_catalog = handle
                .session
                .lock()
                .await
                .inherited_model_catalog()
                .transpose();
            tracing::info!(
                event_name = "startup.provider",
                session_id,
                phase = "inherited_model_settings",
                duration_ms = catalog_started.elapsed().as_secs_f64() * 1000.0
            );
            let initialized = handle
                .open_provider_thread(provider.clone())
                .await;
            let commit_started = Instant::now();
            let mut result = handle
                .sender
                .initialize_provider(initialized)
                .await;
            let thread = crate::session::provider::ThreadIdentity::root(session_id);
            if result.is_ok() {
                result = provider.check_startup_resources(&thread).map_err(|error| {
                    ProviderLifecycleError::SessionUnavailable(error.to_string())
                });
            }
            if result.is_ok() && handle.services.view.input.is_provisional() {
                result = handle
                    .start_session_listeners()
                    .await
                    .and_then(|()| handle.commit_provisional_input(&provider))
                    .map_err(|error| {
                        ProviderLifecycleError::SessionUnavailable(error.to_string())
                    });
            }
            if result.is_ok() {
                provider.clear_startup_resources(&thread);
            }
            tracing::info!(
                event_name = "startup.provider",
                session_id,
                phase = "commit_identity",
                duration_ms = commit_started.elapsed().as_secs_f64() * 1000.0,
                success = result.is_ok()
            );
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
            tracing::info!(
                event_name = "startup.provider",
                session_id,
                phase = "ready",
                duration_ms = started.elapsed().as_secs_f64() * 1000.0,
                success = result.is_ok()
            );
            if let Err(error) = result {
                let error = previous_failure.clone().map_or(error.clone(), |previous| {
                    combine_lifecycle_failures(previous, error.into())
                });
                if matches!(
                    error,
                    ProviderLifecycleError::ProviderChanged
                        | ProviderLifecycleError::SessionClosed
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
                let reported_error = match handle.services.editor.send(
                    provider_error(session_id, &message, None),
                ) {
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

    /// Join the previous provider listener before attaching to a new event queue.
    ///
    /// The caller never waits on the session state; the listener installs the generation's root intake.
    async fn attach_provider_events(
        self: &Arc<Self>,
        provider: &Arc<crate::session::provider::Provider>,
    ) -> std::result::Result<(), ProviderLifecycleError> {
        let mut slot = self.provider_event_listener.lock().await;
        let event_queue = self.services.provider_events.current();
        if let Some(previous) = slot.as_mut() {
            if Arc::ptr_eq(&previous.event_queue, &event_queue) {
                return Ok(());
            }
            if !previous.event_queue.is_closed() && !previous.task.is_finished() {
                return Err(ProviderLifecycleError::PreviousListenerLive);
            }
            // Keep the previous listener until it exits so a cancelled join can be retried.
            let result = (&mut previous.task).await;
            slot.take();
            match result {
                Ok(Ok(())) => {}
                Ok(Err(error)) => {
                    // The listener published the old generation's failure before
                    // returning it. Joining it proves the new listener can start.
                    tracing::warn!(error = %format_args!("{error:#}"), "retired failed provider listener");
                }
                Err(error) => {
                    return Err(lifecycle_failure(
                        forge_provider_api::ProviderOperation::ThreadOpen,
                        forge_provider_api::ProviderErrorKind::Runtime,
                        forge_provider_api::ProviderPhase::ReadingResult,
                        forge_provider_api::FailureDisposition::Uncertain,
                        error,
                    ));
                }
            }
        }
        let session_id = self.services.view.session_id().to_owned();
        let handle = Arc::downgrade(self);
        let live = Arc::clone(&self.session);
        let provider = Arc::clone(provider);
        let events = event_queue.clone();
        let task = tokio::spawn(async move {
            let result: Result<()> = async {
                // Routing attaches this listener before every session request, including local
                // policy commands that must avoid waiting on the session lock. The listener installs
                // the root event stream while the queue buffers incoming events.
                let registry = {
                    let live = live.lock().await;
                    // A replaced generation installs its own intake through provider
                    // initialization, so a stale caller snapshot installs nothing.
                    Arc::ptr_eq(&provider, &live.provider_handle())
                        .then(|| live.provider_threads())
                };
                drop(live);
                drop(provider);
                if let Some(registry) = registry {
                    registry
                        .open_thread(&crate::session::provider::SessionId::from(session_id.as_str()))
                        .await
                        .context("install root provider intake")?;
                }
                loop {
                    // The live turn drains its own event queue. Draining it here could apply a
                    // child thread's events out of order.
                    if events.has_unclaimed_pending()? {
                        let Some(handle) = handle.upgrade() else {
                            return Ok(());
                        };
                        // Stop listening to the old event queue after a restart. Its failure can
                        // stay pending and repeatedly wake the session.
                        if !Arc::ptr_eq(&events, &handle.services.provider_events.current()) {
                            return Ok(());
                        }
                        match handle
                            .sender
                            .apply_provider_events()
                            .await
                        {
                            Ok(()) => {}
                            Err(error)
                                if error.session_closed()
                                    && handle.input_stopping.load(Ordering::Acquire) =>
                            {
                                // The session drains the last events during shutdown. Ignore a wake
                                // that reaches the queue after it closes.
                                return Ok(());
                            }
                            Err(error) => return Err(error.into()),
                        }
                        continue;
                    }
                    if events.is_closed() {
                        if let Some(handle) = handle.upgrade() {
                            match handle
                                .sender
                                .apply_provider_events()
                                .await
                            {
                                Ok(()) => {}
                                Err(error)
                                    if error.session_closed()
                                        && handle.input_stopping.load(Ordering::Acquire) => {}
                                Err(error) => return Err(error.into()),
                            }
                        }
                        return Ok(());
                    }
                    events.unclaimed_notified().await?;
                }
            }
            .await;
            match result {
                Err(primary) => {
                    let Some(handle) = handle.upgrade() else {
                        return Err(primary);
                    };
                    // Retain the diagnostic without blocking on editor capacity.
                    if let Err(secondary) = handle.services.editor.send(
                        provider_error(
                            &session_id,
                            &format!("Provider event listener failed: {}", primary.display_message()),
                            None,
                        ),
                    ) {
                        return Err(primary.with_secondary(
                            crate::error::HarnessError::from(secondary)
                                .context("retain provider event listener failure"),
                        ));
                    }
                    Err(primary)
                }
                Ok(()) => Ok(()),
            }
        });
        *slot = Some(ProviderEventListener { event_queue, task });
        Ok(())
    }

    /// Attach session services and the current binding's event stream.
    pub(super) async fn attach_session_events(
        self: &Arc<Self>,
        messages: &MessageSender,
    ) -> Result<()> {
        self.attach_editor(messages)?;
        self.start_session_listeners().await
    }

    async fn start_session_listeners(self: &Arc<Self>) -> Result<()> {
        self.attach_timeout().await?;
        self.attach_provider_events(&self.provider_handle())
            .await?;
        Ok(())
    }

    /// Collect the precise listener without losing its join handle on caller cancellation.
    pub(super) async fn finish_session_events(&self) -> Result<()> {
        let mut slot = self.provider_event_listener.lock().await;
        if let Some(pending) = slot.as_mut() {
            let result = (&mut pending.task).await;
            slot.take();
            result.context("provider event listener failed during shutdown")??;
        }
        Ok(())
    }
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
            forge_provider_api::ProviderOperationError::new(operation, kind).at_phase(phase, disposition),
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
    fn lifecycle_failure_retains_source_type() {
        let failure = lifecycle_failure(
            forge_provider_api::ProviderOperation::ThreadOpen,
            forge_provider_api::ProviderErrorKind::Persistence,
            forge_provider_api::ProviderPhase::TransportSetup,
            forge_provider_api::FailureDisposition::Unchanged,
            std::io::Error::other("state read failed"),
        );
        let ProviderLifecycleError::Provider(provider) = failure else {
            panic!("provider failure should retain a provider error");
        };
        let source = std::error::Error::source(&provider).expect("provider cause is retained");
        assert!(source.is::<std::io::Error>());
    }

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

    #[tokio::test]
    async fn startup_watch_retains_typed_lifecycle_failure() {
        let failure = lifecycle_failure(
            forge_provider_api::ProviderOperation::ThreadOpen,
            forge_provider_api::ProviderErrorKind::Persistence,
            forge_provider_api::ProviderPhase::TransportSetup,
            forge_provider_api::FailureDisposition::Unchanged,
            std::io::Error::other("state read failed"),
        );
        let (_sender, outcome) = watch::channel(Some(Err(failure)));
        let startup = ProviderStartup {
            task: tokio::spawn(async {}),
            outcome,
        };
        let ProviderLifecycleError::Provider(provider) = startup
            .failure()
            .expect("startup watch retains the provider failure")
        else {
            panic!("startup watch preserves the lifecycle variant");
        };
        assert!(
            std::error::Error::source(&provider).is_some_and(|error| error.is::<std::io::Error>())
        );
    }
}
