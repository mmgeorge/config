use std::sync::{Arc, atomic::Ordering};

use forge_provider_api::{
    BindingId, ProviderError,
    error::{ProviderErrorKind, ProviderOperation},
    events::{EventSendError, ProviderEventStream},
    session::SessionBinding,
};
use forge_provider_bindings::{binding::BindingCollection, binding_events::BindingEvents};
use tokio::sync::Mutex;

use super::super::operation::{OperationControl, OperationRegistry};
use super::{
    Provider, ProviderThread, QueueItem, ThreadIdentity, collect_invocations,
    failure_with_source, failure_with_source_at_phase,
};
use super::event_reader::relay_events;
use super::native_read::BindingRead;

/// Hold the native binding, retained settings, and the sole event relay.
pub(super) struct NativeBinding {
    pub(super) binding: SessionBinding,
    pub(super) resources: Option<Arc<crate::settings::SessionResources>>,
    rejected_events: Option<Mutex<Option<ProviderEventStream>>>,
    pub(super) registrations: forge_provider_api::TurnRegistrationReader,
    pub(super) relay: Mutex<Option<tokio::task::JoinHandle<Result<(), ProviderError>>>>,
    pub(super) relay_stop: tokio::sync::watch::Sender<Option<forge_provider_api::EventSequence>>,
    lifetime: Arc<NativeBindingLifetime>,
}

impl NativeBinding {
    /// Install the sole stream and binding from either ordinary opening or late opening collection.
    pub(super) fn install(
        provider: &Provider,
        identity: &ThreadIdentity,
        thread: &Arc<ProviderThread>,
        opened: forge_provider_api::OpenedSession,
        resources: Option<Arc<crate::settings::SessionResources>>,
    ) -> Self {
        let forge_provider_api::OpenedSession {
            binding,
            capabilities,
            events,
        } = opened;
        let registrations = events.registrations();
        let (relay_stop, stopping) = tokio::sync::watch::channel(None);
        let Some(ownership) =
            provider.binding_collection
                .register(&binding.id, identity, provider.operations.clone())
        else {
            let _ = thread.event_progress.sender.send(Err(EventSendError::Execution(
                forge_provider_api::ExecutionError::ownership_conflict(),
            )));
            let lifetime = Arc::new(NativeBindingLifetime::new(
                binding.id.clone(),
                true,
                provider.binding_collection.clone(),
            ));
            return Self {
                binding,
                resources: None,
                registrations,
                rejected_events: Some(Mutex::new(Some(events))),
                relay: Mutex::new(None),
                relay_stop,
                lifetime,
            };
        };
        {
            let mut events = thread
                .event_progress.state
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            events.initialize(
                capabilities.clone(),
                binding.provider_session_id.clone(),
                ownership,
            );
        }
        // Keep the binding even if its receiver closed; the relay reports that failure.
        let _ = thread
            .event_progress.sender
            .send(Ok(QueueItem::Event(super::super::HarnessEvent::Host {
                scope: forge_provider_api::EventScope::Binding {
                    thread_id: forge_provider_api::ThreadId::from(identity.clone()),
                },
                event: super::super::HostEvent::CapabilitiesNegotiated {
                    binding_id: binding.id.clone(),
                    manifest: capabilities,
                    history: binding.provider_session_id.clone(),
                    skill_overrides: resources
                        .as_ref()
                        .map_or_else(Vec::new, |resources| resources.skill_overrides.clone()),
                },
            })));
        let lifetime = Arc::new(NativeBindingLifetime::new(
            binding.id.clone(),
            thread.closing.load(std::sync::atomic::Ordering::Acquire),
            provider.binding_collection.clone(),
        ));
        let relay = tokio::spawn(relay_events(
            identity.clone(),
            events,
            thread.clone(),
            lifetime.clone(),
            stopping,
        ));
        Self {
            binding,
            resources: resources.filter(|_| provider.retains_resource_snapshot()),
            rejected_events: None,
            registrations,
            relay: Mutex::new(Some(relay)),
            relay_stop,
            lifetime,
        }
    }

    /// Fence and collect native work, then join callbacks, retained reads, and the event relay.
    pub(super) async fn collect(
        &self,
        thread: &ProviderThread,
        identity: &ThreadIdentity,
        operations: &OperationRegistry,
        errors: &mut Vec<ProviderError>,
    ) -> Result<(), ProviderError> {
        let native_collected = self.close_native(identity, operations, errors).await?;
        if native_collected {
            self.relay_stop
                .send_replace(Some(self.registrations.watermark()));
        }
        if let Err(error) = collect_invocations(thread).await {
            errors.push(error);
        }
        if native_collected {
            BindingRead::drain(thread).await;
        }
        self.join_relay(native_collected, errors).await;
        Ok(())
    }

    /// Join the relay after the native binding stops sending events.
    pub(super) async fn collect_lost_relay(&self) -> Result<(), ProviderError> {
        self.mark_retiring();
        self.relay_stop
            .send_replace(Some(self.registrations.watermark()));
        let mut relay = self.relay.lock().await;
        if let Some(task) = relay.as_mut() {
            let result = task.await.map_err(|error| {
                failure_with_source(
                    ProviderOperation::ThreadClose,
                    ProviderErrorKind::Runtime,
                    error,
                )
            });
            relay.take();
            result??;
        }
        Ok(())
    }

    /// Check whether this binding still admits new operations.
    pub(super) fn is_retiring(&self) -> bool {
        self.lifetime.is_retiring()
    }

    /// Revoke new work before waiting for the native close.
    pub(super) fn mark_retiring(&self) {
        self.lifetime.retiring.store(true, Ordering::Release);
    }

    /// Report proven native retirement without waiting for an ongoing close.
    pub(super) fn has_retired(&self) -> bool {
        self.lifetime.retired.try_lock().is_ok_and(|retired| *retired)
    }

    /// Get the native history ID consumed by the session, seeded from the opening result.
    pub(super) fn history<'a>(
        &'a self,
        events: &'a BindingEvents,
    ) -> Option<&'a forge_provider_api::ProviderSessionId> {
        events
            .identity()
            .or(self.binding.provider_session_id.as_ref())
    }

    async fn close_native(
        &self,
        identity: &ThreadIdentity,
        operations: &OperationRegistry,
        errors: &mut Vec<ProviderError>,
    ) -> Result<bool, ProviderError> {
        let ambiguous = self.lifetime.collection.ambiguous(&self.binding.id);
        if ambiguous && !self.lifetime.collection.collected() {
            return Err(ProviderError::Execution(
                forge_provider_api::ExecutionError::ownership_conflict(),
            ));
        }
        if self.lifetime.collection.collected() {
            *self.lifetime.retired.lock().await = true;
            if let Some(events) = &self.rejected_events {
                events.lock().await.take();
            }
        }
        self.mark_retiring();
        {
            let mut retired = self.lifetime.retired.lock().await;
            if !*retired {
                let context =
                    OperationControl::fresh(ProviderOperation::ThreadClose)?.context();
                match super::super::operation::run(
                    operations,
                    ProviderOperation::ThreadClose,
                    &context,
                    forge_provider_api::EventScope::Binding {
                        thread_id: forge_provider_api::ThreadId::from(identity.clone()),
                    },
                    Some(self.binding.id.clone()),
                    self.lifetime.collection
                        .session(&self.binding.id)
                        .thread_close(context.clone()),
                )
                .await
                {
                    Ok(()) => *retired = true,
                    Err(error) => errors.push(error),
                }
            }
        }
        Ok(*self.lifetime.retired.lock().await)
    }

    async fn join_relay(&self, native_collected: bool, errors: &mut Vec<ProviderError>) {
        let mut relay = self.relay.lock().await;
        if let Some(task) = relay.as_mut()
            && (native_collected || task.is_finished())
        {
            match task.await {
                Ok(Ok(())) => {}
                Ok(Err(error)) => errors.push(error),
                Err(error) => errors.push(failure_with_source_at_phase(
                    ProviderOperation::ThreadClose,
                    ProviderErrorKind::Runtime,
                    forge_provider_api::ProviderPhase::Collection,
                    forge_provider_api::FailureDisposition::Invalidated,
                    error,
                )),
            }
            relay.take();
        }
    }
}

/// Retain retirement and quarantine authority for exactly one native generation.
pub(super) struct NativeBindingLifetime {
    pub(super) binding: BindingId,
    retiring: std::sync::atomic::AtomicBool,
    retired: Mutex<bool>,
    pub(super) collection: Arc<BindingCollection>,
}

impl NativeBindingLifetime {
    fn new(binding: BindingId, retiring: bool, collection: Arc<BindingCollection>) -> Self {
        Self {
            binding,
            retiring: std::sync::atomic::AtomicBool::new(retiring),
            retired: Mutex::new(false),
            collection,
        }
    }

    /// Check whether this binding no longer admits new operations.
    pub(super) fn is_retiring(&self) -> bool {
        self.retiring.load(Ordering::Acquire)
    }

    /// Retire the binding when the session drops its receiver without announcing a stop.
    pub(super) async fn reader_closed(&self, thread: &ProviderThread) -> Result<(), ProviderError> {
        if thread
            .reader_stopped
            .load(std::sync::atomic::Ordering::Acquire)
        {
            return Ok(());
        }
        self.retire_failed_reader(EventSendError::Closed.into())
            .await
    }

    /// Fence native work and collect it while retaining the original event stream error.
    pub(super) async fn retire_failed_reader(
        &self,
        primary: ProviderError,
    ) -> Result<(), ProviderError> {
        if self.collection.collected() || self.collection.lost() {
            return Ok(());
        }
        if self.collection.ambiguous(&self.binding) {
            self.collection.wait_for_collection().await;
            return Ok(());
        }
        self.retiring
            .store(true, std::sync::atomic::Ordering::Release);
        let mut retired = self.retired.lock().await;
        if *retired || self.collection.lost() {
            return Ok(());
        }
        let context = OperationControl::fresh(ProviderOperation::ThreadClose)?.context();
        self.collection
            .session(&self.binding)
            .thread_close(context)
            .await
            .map_err(|error| ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![error],
            })?;
        *retired = true;
        Ok(())
    }
}
