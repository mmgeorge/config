//! Own service listeners while the exchange owner retains provider initialization work.

use super::*;
use crate::exchange::provider_lifecycle::{
    ProviderInitialization, ProviderLifecycle, ProviderLifecycleFailure,
};
use std::{
    future::Future,
    pin::Pin,
    task::{Context as TaskContext, Poll},
};
use tokio::sync::watch;

type StartupOutcome = Option<std::result::Result<(), String>>;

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
}

impl Future for ProviderStartupTask {
    type Output = std::result::Result<(), tokio::task::JoinError>;

    fn poll(mut self: Pin<&mut Self>, context: &mut TaskContext<'_>) -> Poll<Self::Output> {
        Pin::new(&mut self.task).poll(context)
    }
}

/// Retain the precise inbox alongside its one observation task.
pub(super) struct SessionObservationTask {
    inbox: Arc<crate::provider::session_execution::SessionObservationInbox>,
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

impl SessionController {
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
        provider: Arc<crate::provider::Provider>,
        sink: Option<MessageSender>,
    ) -> std::result::Result<ProviderInitialization, ProviderLifecycleFailure> {
        if self.input_stopping.load(Ordering::Acquire) {
            return Err(ProviderLifecycleFailure::ControllerClosed);
        }
        let revision = self.mcp_revision.load(Ordering::Acquire);
        let (request, registry) = {
            let mut broker = self.broker.lock().await;
            if !Arc::ptr_eq(&provider, &broker.provider_handle()) {
                return Err(ProviderLifecycleFailure::GenerationChanged);
            }
            (
                broker
                    .interactive_open_request()
                    .map_err(|_| ProviderLifecycleFailure::StateUnavailable)?,
                broker.execution_registry(),
            )
        };
        let Some(request) = request else {
            return Ok(ProviderInitialization::NotRequired { provider });
        };
        self.attach_provider_events(&provider, sink).await?;
        registry
            .owner(
                request
                    .owner()
                    .map_err(|_| ProviderLifecycleFailure::StateUnavailable)?,
            )
            .await
            .map_err(ProviderLifecycleFailure::Provider)?;
        provider.thread_open(request).await?;
        if self.input_stopping.load(Ordering::Acquire) {
            return Err(ProviderLifecycleFailure::ControllerClosed);
        }
        if revision != self.mcp_revision.load(Ordering::Acquire)
            || !Arc::ptr_eq(&provider, &self.provider_handle())
        {
            return Err(ProviderLifecycleFailure::GenerationChanged);
        }
        Ok(ProviderInitialization::Ready { provider })
    }

    /// Retain startup work while the owner alone commits its initialized native identity.
    pub(super) async fn start_provider(self: &Arc<Self>, sink: &MessageSender) {
        let _ = self.provider_startup_outcome(sink).await;
    }

    /// Wait until the destination's native identity is committed before replacing an editor view.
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
            .map_err(anyhow::Error::msg)
    }

    async fn provider_startup_outcome(
        self: &Arc<Self>,
        sink: &MessageSender,
    ) -> Option<watch::Receiver<StartupOutcome>> {
        // A pending fork must obtain its copied history before opening the child binding.
        if !self.provider_fork_ready.load(Ordering::Acquire) {
            return None;
        }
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
        *self
            .provider_startup_error
            .lock()
            .expect("provider startup state poisoned") = None;
        let controller = Arc::downgrade(self);
        let provider = self.provider_handle();
        let sink = sink.clone();
        let (complete, outcome) = watch::channel(None);
        let task = tokio::spawn(async move {
            let Some(controller) = controller.upgrade() else {
                return;
            };
            let inherited_model_catalog = controller
                .broker
                .lock()
                .await
                .inherited_model_catalog()
                .transpose();
            let initialized = controller
                .prepare_provider_initialization(provider, Some(sink.clone()))
                .await;
            let result = controller
                .exchange_owner
                .initialize_provider(initialized, Some(sink.clone()))
                .await;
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
            if let Err(error) = result {
                if matches!(
                    error,
                    ProviderLifecycleFailure::GenerationChanged
                        | ProviderLifecycleFailure::ControllerClosed
                ) {
                    complete.send_replace(Some(Err(error.to_string())));
                    return;
                }
                let message = format!("Provider initialization failed: {error}");
                *controller
                    .provider_startup_error
                    .lock()
                    .expect("provider startup state poisoned") = Some(message.clone());
                let session_id = controller.observer.session_id().to_owned();
                controller.trace.record(
                    &session_id,
                    "provider.initialization_failed",
                    ServiceFailure {
                        reason: error.to_string(),
                    },
                );
                // Keep startup collection independent of a disconnected or saturated UI.
                if let Err(publication) = controller.publications.publish(
                    SessionEvent {
                        session_id: session_id.clone(),
                        event: "provider_event".into(),
                        payload: ProviderNotice::error(message.clone(), None),
                    },
                    Some(&sink),
                ) {
                    controller.trace.record(
                        &session_id,
                        "provider.initialization_failure_publication_failed",
                        ServiceFailure {
                            reason: publication.to_string(),
                        },
                    );
                }
                complete.send_replace(Some(Err(message)));
            } else {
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
    /// The caller never waits on the broker; the listener installs the generation's root intake.
    async fn attach_provider_events(
        self: &Arc<Self>,
        provider: &Arc<crate::provider::Provider>,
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
            if let Err(error) =
                result.map_err(|_| ProviderLifecycleFailure::ObservationUnavailable)?
            {
                self.trace.record(
                    self.observer.session_id(),
                    "provider.previous_observation_collected",
                    ObservationCollected {
                        failure: format!("{error:#}"),
                    },
                );
            }
        }
        let session_id = self.observer.session_id().to_owned();
        let controller = Arc::downgrade(self);
        let broker = Arc::clone(&self.broker);
        let provider = Arc::clone(provider);
        let events = inbox.clone();
        let task = tokio::spawn(async move {
            let result: Result<()> = async {
                // Routing attaches this listener before every session request, including local
                // policy commands that must not wait on a busy session's broker. The listener
                // therefore installs root intake itself; the inbox buffers events meanwhile.
                let registry = {
                    let mut broker = broker.lock().await;
                    // A replaced generation installs its own intake through provider
                    // initialization, so a stale caller snapshot installs nothing.
                    Arc::ptr_eq(&provider, &broker.provider_handle())
                        .then(|| broker.execution_registry())
                };
                drop(broker);
                drop(provider);
                if let Some(registry) = registry {
                    registry
                        .owner(crate::provider::ThreadOwner::root(&session_id))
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
                            .exchange_owner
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
                                .exchange_owner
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
            if let Err(error) = &result
                && let Some(controller) = controller.upgrade()
            {
                controller.trace.record(
                    &session_id,
                    "provider.observation_failed",
                    observation_failure_trace(error),
                );
                // Retain the diagnostic before a nonblocking offer; observer collection never waits on stale UI capacity.
                controller
                    .publications
                    .publish(
                        SessionEvent {
                            session_id,
                            event: "provider_event".into(),
                            payload: ProviderNotice::error(
                                format!(
                                    "Session observation failed: {}",
                                    crate::storage::error_message(error)
                                ),
                                None,
                            ),
                        },
                        messages.as_ref(),
                    )
                    .context("retain provider observation failure")?;
            }
            result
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
        self.attach_agents(messages).await?;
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

#[derive(serde::Serialize)]
struct ObservationCollected {
    failure: String,
}

#[derive(serde::Serialize)]
struct ObservationFailureTrace<'a> {
    error_code: &'static str,
    #[serde(flatten)]
    kind: Option<&'a forge_provider_api::lifecycle::ObservationFailure>,
    reason: String,
}

/// Describe a provider observation failure through the trace policy's typed fields.
///
/// The trace keeps only allowlisted metadata, so free-form error text never reaches it;
/// the stage code and normalized observation kind identify the cause instead.
fn observation_failure_trace(error: &anyhow::Error) -> ObservationFailureTrace<'_> {
    let error_code = error
        .chain()
        .find_map(|cause| cause.downcast_ref::<crate::exchange::ProviderObservationError>())
        .map_or(
            "observation_intake_failed",
            crate::exchange::ProviderObservationError::code,
        );
    let kind = error.chain().find_map(|cause| {
        cause.downcast_ref::<forge_provider_api::lifecycle::ObservationFailure>()
    });
    ObservationFailureTrace {
        error_code,
        kind,
        reason: format!("{error:#}"),
    }
}
