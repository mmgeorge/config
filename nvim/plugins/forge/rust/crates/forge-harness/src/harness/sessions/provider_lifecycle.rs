//! Own service listeners while the exchange owner retains provider initialization work.

use super::*;
use crate::session::provider_lifecycle::{
    ProviderInitialization, ProviderLifecycle, ProviderLifecycleFailure,
};
use std::{
    future::Future,
    pin::Pin,
    task::{Context as TaskContext, Poll},
};
use tokio::sync::watch;

pub(super) type StartupOutcome = Option<std::result::Result<(), ProviderLifecycleFailure>>;

/// Keep the startup worker joinable while multiple requests observe its outcome.
pub(super) struct ProviderStartupTask {
    pub(super) task: tokio::task::JoinHandle<()>,
    outcome: watch::Receiver<StartupOutcome>,
}

impl ProviderStartupTask {
    pub(super) fn is_finished(&self) -> bool {
        self.task.is_finished()
    }

    pub(super) fn succeeded(&self) -> bool {
        matches!(*self.outcome.borrow(), Some(Ok(())))
    }

    pub(super) fn failure(&self) -> Option<ProviderLifecycleFailure> {
        self.outcome
            .borrow()
            .as_ref()
            .and_then(|outcome| outcome.as_ref().err().cloned())
    }
}

impl Future for ProviderStartupTask {
    type Output = std::result::Result<(), tokio::task::JoinError>;

    fn poll(mut self: Pin<&mut Self>, context: &mut TaskContext<'_>) -> Poll<Self::Output> {
        Pin::new(&mut self.task).poll(context)
    }
}

/// Retain the precise inbox alongside its one observation task.
pub(super) struct SessionObservationTask {
    inbox: Arc<crate::session::provider::session_execution::EventQueue>,
    task: tokio::task::JoinHandle<Result<()>>,
}

impl SessionObservationTask {
    /// Get whether the original observer has completed without consuming its result.
    pub(super) fn is_finished(&self) -> bool {
        self.task.is_finished()
    }
    /// Stop the listener only when its entire session is explicitly being destroyed.
    pub(super) fn abort(&self) {
        self.task.abort();
    }
}

impl Future for SessionObservationTask {
    type Output = Result<Result<()>, tokio::task::JoinError>;
    /// Join the original listener while retaining it if this observation is cancelled.
    fn poll(mut self: Pin<&mut Self>, context: &mut TaskContext<'_>) -> Poll<Self::Output> {
        Pin::new(&mut self.task).poll(context)
    }
}

impl SessionControl {
    /// Create a weak callback so retained owner work cannot form a controller cycle.
    pub(super) fn provider_lifecycle(self: &Arc<Self>) -> ProviderLifecycle {
        let controller = Arc::downgrade(self);
        ProviderLifecycle::new(move |provider| {
            let controller = controller.clone();
            Box::pin(async move {
                let controller = controller
                    .upgrade()
                    .ok_or(ProviderLifecycleFailure::ControllerClosed)?;
                controller
                    .prepare_provider_initialization(provider, None)
                    .await
            })
        })
    }

    /// Open the interactive binding after its observation listener and root owner are ready.
    async fn prepare_provider_initialization(
        self: &Arc<Self>,
        provider: Arc<crate::session::provider::Provider>,
        sink: Option<MessageSender>,
    ) -> std::result::Result<ProviderInitialization, ProviderLifecycleFailure> {
        if self.input_stopping.load(Ordering::Acquire) {
            return Err(ProviderLifecycleFailure::ControllerClosed);
        }
        let revision = self.provider.revision.load(Ordering::Acquire);
        let session_id = self.observer.session_id();
        let owner = crate::session::provider::ThreadOwner::root(session_id);
        provider
            .check_startup_resources(&owner)
            .map_err(|error| ProviderLifecycleFailure::SessionUnavailable(error.to_string()))?;
        let (request, registry, pending_fork) = {
            let lock_started = Instant::now();
            let session_state = self.session_state.lock().await;
            tracing::info!(
                event_name = "startup.provider",
                session_id,
                phase = "broker_lock_wait",
                duration_ms = lock_started.elapsed().as_secs_f64() * 1000.0
            );
            if !Arc::ptr_eq(&provider, &session_state.provider_handle()) {
                return Err(ProviderLifecycleFailure::GenerationChanged);
            }
            let prepare_started = Instant::now();
            let request = session_state.interactive_open_request().map_err(|error| {
                lifecycle_failure(
                    forge_provider_api::ProviderOperation::ThreadOpen,
                    forge_provider_api::ProviderFailureKind::Persistence,
                    forge_provider_api::ProviderPhase::TransportSetup,
                    forge_provider_api::FailureDisposition::Unchanged,
                    error,
                )
            })?;
            let pending_fork = request
                .as_ref()
                .and_then(|target| session_state.pending_native_fork(target));
            let registry = session_state.execution_registry();
            let prepared = (request, registry, pending_fork);
            drop(session_state);
            tracing::info!(
                event_name = "startup.provider",
                session_id,
                phase = "prepare_request",
                duration_ms = prepare_started.elapsed().as_secs_f64() * 1000.0
            );
            prepared
        };
        let Some(mut request) = request else {
            return Ok(ProviderInitialization::NotRequired { provider });
        };
        let attach_started = Instant::now();
        self.attach_provider_events(&provider, sink).await?;
        registry
            .owner(request.owner().map_err(|error| {
                lifecycle_failure(
                    forge_provider_api::ProviderOperation::ThreadOpen,
                    forge_provider_api::ProviderFailureKind::Protocol,
                    forge_provider_api::ProviderPhase::TransportSetup,
                    forge_provider_api::FailureDisposition::Unchanged,
                    error,
                )
            })?)
            .await
            .map_err(|error| {
                lifecycle_failure(
                    forge_provider_api::ProviderOperation::ThreadOpen,
                    forge_provider_api::ProviderFailureKind::Persistence,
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
            let owner = fork.target.clone();
            let copied = match source.thread_fork_open(fork).await {
                Ok(copied) => copied,
                Err(error) => {
                    let cleanup = source.session_close_owner(&owner).await;
                    return Err(ProviderLifecycleFailure::Provider(match cleanup {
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
            self.session_state
                .lock()
                .await
                .retain_native_fork_identity(copied.provider_session_id)
                .map_err(|error| ProviderLifecycleFailure::SessionUnavailable(error.to_string()))?;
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
            .check_startup_resources(&owner)
            .map_err(|error| ProviderLifecycleFailure::SessionUnavailable(error.to_string()))?;
        if self.input_stopping.load(Ordering::Acquire) {
            return Err(ProviderLifecycleFailure::ControllerClosed);
        }
        if revision != self.provider.revision.load(Ordering::Acquire)
            || !Arc::ptr_eq(&provider, &self.provider_handle())
        {
            return Err(ProviderLifecycleFailure::GenerationChanged);
        }
        Ok(ProviderInitialization::Ready { provider, identity })
    }

    /// Retain startup work while the owner alone commits its initialized native identity.
    pub(super) async fn start_provider(self: &Arc<Self>, sink: &MessageSender) {
        let _ = self.provider_startup_outcome(sink).await;
    }

    /// A caller without an editor attachment needs the committed fork in its reply.
    pub(super) async fn wait_for_provider(self: &Arc<Self>, sink: &MessageSender) -> Result<()> {
        let mut outcome = self
            .provider_startup_outcome(sink)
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
        sink: &MessageSender,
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
            if !previous.is_finished() || startup_succeeded {
                return Some(previous.outcome.clone());
            }
            startup.take();
        }
        let previous_failure = self
            .provider_startup_error
            .lock()
            .expect("provider startup state poisoned")
            .clone();
        let controller = Arc::downgrade(self);
        let provider = self.provider_handle();
        let sink = sink.clone();
        let (complete, outcome) = watch::channel(None);
        let started = Instant::now();
        let task = tokio::spawn(async move {
            let Some(controller) = controller.upgrade() else {
                return;
            };
            let session_id = controller.observer.session_id();
            let catalog_started = Instant::now();
            let inherited_model_catalog = controller
                .session_state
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
            let initialized = controller
                .prepare_provider_initialization(provider.clone(), Some(sink.clone()))
                .await;
            let commit_started = Instant::now();
            let mut result = controller
                .executor
                .initialize_provider(initialized, Some(sink.clone()))
                .await;
            let owner = crate::session::provider::ThreadOwner::root(session_id);
            if result.is_ok() {
                result = provider.check_startup_resources(&owner).map_err(|error| {
                    ProviderLifecycleFailure::SessionUnavailable(error.to_string())
                });
            }
            if result.is_ok() && controller.input.is_provisional() {
                result = controller
                    .attach_session_events(&sink)
                    .await
                    .and_then(|()| controller.commit_provisional_input(&provider))
                    .map_err(|error| {
                        ProviderLifecycleFailure::SessionUnavailable(error.to_string())
                    });
            }
            if result.is_ok() {
                provider.clear_startup_resources(&owner);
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
                    Err(ProviderLifecycleFailure::GenerationChanged
                        | ProviderLifecycleFailure::ControllerClosed)
                )
            {
                controller.resolve_inherited_model_settings(&sink, catalog);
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
                    ProviderLifecycleFailure::GenerationChanged
                        | ProviderLifecycleFailure::ControllerClosed
                ) {
                    complete.send_replace(Some(Err(error)));
                    return;
                }
                let message = format!("Provider initialization failed: {error}");
                *controller
                    .provider_startup_error
                    .lock()
                    .expect("provider startup state poisoned") = Some(error.clone());
                let session_id = controller.observer.session_id().to_owned();
                // Keep startup collection independent of a disconnected or saturated UI.
                let reported_error = match controller.publications.publish(
                    ProviderNotice::error(message.clone(), None).event(session_id.clone()),
                    Some(&sink),
                ) {
                    Ok(_) => error,
                    Err(secondary) => combine_lifecycle_failures(error, secondary.into()),
                };
                *controller
                    .provider_startup_error
                    .lock()
                    .expect("provider startup state poisoned") = Some(reported_error.clone());
                complete.send_replace(Some(Err(reported_error)));
            } else {
                *controller
                    .provider_startup_error
                    .lock()
                    .expect("provider startup state poisoned") = None;
                complete.send_replace(Some(Ok(())));
            }
        });
        *startup = Some(ProviderStartupTask {
            task,
            outcome: outcome.clone(),
        });
        Some(outcome)
    }

    /// Attach one listener to the current inbox, collecting the previous listener first.
    ///
    /// The caller never waits on the session state; the listener installs the generation's root intake.
    async fn attach_provider_events(
        self: &Arc<Self>,
        provider: &Arc<crate::session::provider::Provider>,
        messages: Option<MessageSender>,
    ) -> std::result::Result<(), ProviderLifecycleFailure> {
        let mut slot = self.session_event_task.lock().await;
        let inbox = self.observer.session_events();
        if let Some(previous) = slot.as_mut() {
            if Arc::ptr_eq(&previous.inbox, &inbox) {
                return Ok(());
            }
            if !previous.inbox.is_closed() && !previous.is_finished() {
                return Err(ProviderLifecycleFailure::PreviousObservationLive);
            }
            // Consume the old task only after its actual completion; cancelled joins retain it.
            let result = previous.await;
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
                        forge_provider_api::ProviderFailureKind::Runtime,
                        forge_provider_api::ProviderPhase::Observation,
                        forge_provider_api::FailureDisposition::Uncertain,
                        error,
                    ));
                }
            }
        }
        let session_id = self.observer.session_id().to_owned();
        let controller = Arc::downgrade(self);
        let session_state = Arc::clone(&self.session_state);
        let provider = Arc::clone(provider);
        let events = inbox.clone();
        let task = tokio::spawn(async move {
            let result: Result<()> = async {
                // Routing attaches this listener before every session request, including local
                // policy commands that must not wait on a busy session's session state. The listener
                // therefore installs root intake itself; the inbox buffers events meanwhile.
                let registry = {
                    let session_state = session_state.lock().await;
                    // A replaced generation installs its own intake through provider
                    // initialization, so a stale caller snapshot installs nothing.
                    Arc::ptr_eq(&provider, &session_state.provider_handle())
                        .then(|| session_state.execution_registry())
                };
                drop(session_state);
                drop(provider);
                if let Some(registry) = registry {
                    registry
                        .owner(crate::session::provider::ThreadOwner::root(&session_id))
                        .await
                        .context("install root provider intake")?;
                }
                loop {
                    // A live foreground consumes the inbox itself; draining beside it would
                    // apply a native child's later events before the earlier ones it holds.
                    if events.has_unclaimed_pending()? {
                        let Some(controller) = controller.upgrade() else {
                            return Ok(());
                        };
                        // A restart replaces the inbox only after the owner consumed this one,
                        // and from then on the owner drains only the replacement. A failed
                        // generation's inbox reports its failure as pending for good, so serving
                        // it after the replacement would wake the owner without end.
                        if !Arc::ptr_eq(&events, &controller.observer.session_events()) {
                            return Ok(());
                        }
                        match controller
                            .executor
                            .observe_provider_retained(messages.clone())
                            .await
                        {
                            Ok(()) => {}
                            Err(error)
                                if error.owner_closed()
                                    && controller.input_stopping.load(Ordering::Acquire) =>
                            {
                                // Explicit shutdown keeps the final inbox drain with the owner.
                                // A late wake cannot turn that completed owner lifetime into a failure.
                                return Ok(());
                            }
                            Err(error) => return Err(error.into()),
                        }
                        continue;
                    }
                    if events.is_closed() {
                        if let Some(controller) = controller.upgrade() {
                            match controller
                                .executor
                                .observe_provider_retained(messages.clone())
                                .await
                            {
                                Ok(()) => {}
                                Err(error)
                                    if error.owner_closed()
                                        && controller.input_stopping.load(Ordering::Acquire) => {}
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
                    let Some(controller) = controller.upgrade() else {
                        return Err(primary);
                    };
                    // Retain the diagnostic before a nonblocking offer; observer collection never waits on stale UI capacity.
                    if let Err(secondary) = controller.publications.publish(
                        ProviderNotice::error(
                            format!("Session observation failed: {}", primary.display_message()),
                            None,
                        )
                        .event(session_id),
                        messages.as_ref(),
                    ) {
                        return Err(primary.with_secondary(
                            crate::error::HarnessError::from(secondary)
                                .context("retain provider observation failure"),
                        ));
                    }
                    Err(primary)
                }
                Ok(()) => Ok(()),
            }
        });
        *slot = Some(SessionObservationTask { inbox, task });
        Ok(())
    }

    /// Attach session services and the current generation's owned observation stream.
    pub(super) async fn attach_session_events(
        self: &Arc<Self>,
        messages: &MessageSender,
    ) -> Result<()> {
        self.attach_timeout(messages).await?;
        self.attach_provider_events(&self.provider_handle(), Some(messages.clone()))
            .await?;
        Ok(())
    }

    /// Collect the precise listener without losing its join handle on caller cancellation.
    pub(super) async fn finish_session_events(&self) -> Result<()> {
        let mut slot = self.session_event_task.lock().await;
        if let Some(pending) = slot.as_mut() {
            let result = pending.await;
            slot.take();
            result.context("session observation task failed during shutdown")??;
        }
        Ok(())
    }
}

fn lifecycle_failure(
    operation: forge_provider_api::ProviderOperation,
    kind: forge_provider_api::ProviderFailureKind,
    phase: forge_provider_api::ProviderPhase,
    disposition: forge_provider_api::FailureDisposition,
    source: impl std::error::Error + Send + Sync + 'static,
) -> ProviderLifecycleFailure {
    ProviderLifecycleFailure::Provider(
        crate::session::provider::ProviderError::from_failure(
            forge_provider_api::ProviderFailure::new(operation, kind).at_phase(phase, disposition),
            None,
        )
        .with_source(source),
    )
}

fn combine_lifecycle_failures(
    primary: ProviderLifecycleFailure,
    secondary: crate::error::HarnessError,
) -> ProviderLifecycleFailure {
    use forge_provider_api::{ProviderFailureKind, ProviderOperation};

    let primary = match primary {
        ProviderLifecycleFailure::Provider(error) => error,
        error => crate::session::provider::ProviderError::failure(
            ProviderOperation::ThreadOpen,
            ProviderFailureKind::Unknown,
        )
        .with_source(error),
    };
    let secondary = crate::session::provider::ProviderError::failure(
        ProviderOperation::ThreadOpen,
        ProviderFailureKind::Transport,
    )
    .with_source(secondary);
    ProviderLifecycleFailure::Provider(crate::session::provider::ProviderError::Combined {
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
            forge_provider_api::ProviderFailureKind::Persistence,
            forge_provider_api::ProviderPhase::TransportSetup,
            forge_provider_api::FailureDisposition::Unchanged,
            std::io::Error::other("state read failed"),
        );
        let ProviderLifecycleFailure::Provider(provider) = failure else {
            panic!("provider failure should retain a provider error");
        };
        let source = std::error::Error::source(&provider).expect("provider cause is retained");
        assert!(source.is::<std::io::Error>());
    }

    #[test]
    fn lifecycle_combination_retains_both_failures() {
        let primary = lifecycle_failure(
            forge_provider_api::ProviderOperation::ThreadOpen,
            forge_provider_api::ProviderFailureKind::Persistence,
            forge_provider_api::ProviderPhase::TransportSetup,
            forge_provider_api::FailureDisposition::Unchanged,
            std::io::Error::other("state read failed"),
        );
        let combined = combine_lifecycle_failures(
            primary,
            crate::error::HarnessError::Io(std::io::Error::other("notice delivery failed")),
        );
        let ProviderLifecycleFailure::Provider(crate::session::provider::ProviderError::Combined {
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
            forge_provider_api::ProviderFailureKind::Persistence,
            forge_provider_api::ProviderPhase::TransportSetup,
            forge_provider_api::FailureDisposition::Unchanged,
            std::io::Error::other("state read failed"),
        );
        let (_sender, outcome) = watch::channel(Some(Err(failure)));
        let startup = ProviderStartupTask {
            task: tokio::spawn(async {}),
            outcome,
        };
        let ProviderLifecycleFailure::Provider(provider) = startup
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
