//! Own the native provider runtime and its session thread registry.

mod event_queue;
mod retained_work;
mod settlement;
mod thread;

use crate::session::provider::lifecycle_error::turn_protocol_error;
use std::collections::HashMap;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};

use forge_provider_api::error::combine_errors;
use tokio::sync::OnceCell;

use super::{Provider, ProviderError, SessionId, ThreadIdentity};

pub(crate) use crate::error::SettlementError;
pub(crate) use event_queue::EventQueue;
pub(crate) use event_queue::EventQueueClaim;
pub(crate) use event_queue::NativeAvailability;
pub(crate) use forge_provider_bindings::invocations::InvocationLedger;
pub(crate) use forge_provider_bindings::invocations::SendResult;
pub(crate) use forge_provider_bindings::invocations::SettlementStatus;
pub(crate) use retained_work::RetainedWorkError;
pub(crate) use retained_work::RetainedWorkErrors;
pub(crate) use settlement::MutationAdmission;
pub(crate) use settlement::SettlementCell;
pub(crate) use settlement::TurnMutationGuard;
pub(crate) use settlement::TurnMutationId;
pub(crate) use settlement::TurnMutationKind;
pub(crate) use thread::ExchangeCollection;
pub(crate) use thread::NativeReady;
pub(crate) use thread::PromptResult;
pub(crate) use thread::SettlementTicket;
pub(crate) use thread::ThreadHandle;

crate::error::external_sources!(RetainedWorkError, RetainedWorkErrors, RegistryError);

/// Preserve native and retained-work failures at the registry boundary.
#[derive(Debug, thiserror::Error)]
pub(crate) enum RegistryError {
    /// The provider rejected the requested operation.
    #[error("{0}")]
    Provider(#[from] ProviderError),
    /// The old binding failed orderly retirement while a replacement was requested.
    #[error("{0}")]
    Retirement(#[source] ProviderError),
    /// Retained work failed while releasing provider resources.
    #[error("{0}")]
    RetainedWork(#[source] RetainedWorkErrors),
}

/// Share one native provider and retain a root thread slot for each session.
pub(crate) struct ProviderRuntime {
    /// Shared native provider bindings.
    pub provider: Arc<Provider>,
    collected: OnceCell<()>,
    trace: Arc<forge_trace::TraceStore>,
    slots: Mutex<HashMap<SessionId, Arc<ThreadSlot>>>,
    gate: tokio::sync::RwLock<()>,
    closed: AtomicBool,
    retained_work: retained_work::RetainedWork,
}

impl ProviderRuntime {
    /// Create an empty thread registry for a native provider.
    pub(crate) fn new(provider: Arc<Provider>, trace: Arc<forge_trace::TraceStore>) -> Self {
        Self {
            provider,
            collected: OnceCell::new(),
            trace,
            slots: Mutex::new(HashMap::new()),
            gate: tokio::sync::RwLock::new(()),
            closed: AtomicBool::new(false),
            retained_work: Default::default(),
        }
    }

    /// Check whether any session still has a slot in this provider generation.
    pub(crate) fn has_threads(&self) -> bool {
        !self
            .slots
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .is_empty()
    }

    /// Get a session's open thread without creating a slot.
    pub(crate) fn existing_thread(
        &self,
        session: &SessionId,
    ) -> Result<Option<Arc<ThreadHandle>>, ProviderError> {
        Ok(self
            .lock_slots()?
            .get(session)
            .and_then(|slot| slot.handle.get())
            .cloned())
    }

    /// Get the root event queue without opening a native thread.
    pub(crate) fn event_queue(
        &self,
        session: &SessionId,
    ) -> Result<Arc<EventQueue>, ProviderError> {
        Ok(self.get_or_create_slot(session)?.events.clone())
    }

    /// Install intake once, before initialization can emit provider events.
    pub(crate) async fn open_thread(
        &self,
        session: &SessionId,
    ) -> Result<Arc<ThreadHandle>, ProviderError> {
        let _gate = self.gate.read().await;
        let slot = self.get_or_create_slot(session)?;
        let _slot = self.lock_slot(session, &slot).await?;
        slot.handle
            .get_or_try_init(|| async {
                thread::open(
                    self.provider.clone(),
                    root_thread(session)?,
                    slot.events.clone(),
                    self.trace.clone(),
                )
                .await
                .map(Arc::new)
            })
            .await
            .cloned()
    }

    /// Close the current provider thread without opening a replacement.
    pub(crate) async fn fence(&self, session: &SessionId) -> Result<(), ProviderError> {
        let _gate = self.gate.read().await;
        let Some(slot) = self.existing_slot(session)? else {
            return Ok(());
        };
        let _slot = self.lock_slot(session, &slot).await?;
        if let Some(thread) = slot.handle.get() {
            return thread.close().await;
        }
        slot.events.close();
        Ok(())
    }

    /// Retire the session, escalating only if its opening or binding remains live.
    pub(crate) async fn retire_for_shutdown(
        &self,
        session: &SessionId,
    ) -> Result<(), ProviderError> {
        let _gate = self.gate.read().await;
        let Some(slot) = self.existing_slot(session)? else {
            return Ok(());
        };
        let _slot = self.lock_slot(session, &slot).await?;
        let primary = match self.retire_slot(session, &slot).await {
            Ok(()) => return Ok(()),
            Err(error) => error,
        };
        match self
            .provider
            .recover_retained_binding(&root_thread(session)?, &primary)
            .await
        {
            Ok(true) => self.retire_slot(session, &slot).await,
            Ok(false) => Err(primary),
            Err(cleanup) => Err(ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![cleanup],
            }),
        }
    }

    /// Close the provider thread and remove its slot.
    ///
    /// A reopened session needs a fresh slot because retiring the thread closes its event queue.
    /// Keep the old slot if cleanup fails so a later close can finish collecting it.
    pub(crate) async fn forget(&self, session: &SessionId) -> Result<(), ProviderError> {
        let _gate = self.gate.read().await;
        let Some(slot) = self.existing_slot(session)? else {
            return Ok(());
        };
        let _slot = self.lock_slot(session, &slot).await?;
        self.retire_slot(session, &slot).await?;
        slot.events.retire()?;
        self.lock_slots()?.remove(session);
        Ok(())
    }

    /// Close the failed execution's session while preserving its event queue for recovery.
    pub(crate) async fn retire_failed_binding(
        &self,
        session: &SessionId,
        failure: ProviderError,
    ) -> Result<(), ProviderError> {
        let _gate = self.gate.read().await;
        let slot = self.get_or_create_slot(session)?;
        let _slot = self.lock_slot(session, &slot).await?;
        let thread = slot.handle.get().map(Arc::as_ref);
        if let Err(error) = self
            .provider
            .close_binding_before_shutdown(&root_thread(session)?)
            .await
            && let Err(shutdown) = self
                .provider
                .recover_uncollected_binding(&root_thread(session)?, thread, &error)
                .await
        {
            return Err(ProviderError::Combined {
                primary: Box::new(failure),
                secondary: vec![error, shutdown],
            });
        }
        if let Some(thread) = thread {
            // Reconcile the joined driver's cleanup result against the confirmed close.
            thread.close().await?;
        }
        slot.events.close();
        Ok(())
    }

    /// Recover the failed provider binding before allowing the session to reopen.
    pub(crate) async fn recover_failed_close(
        &self,
        session: &SessionId,
        primary: &ProviderError,
    ) -> Result<(), ProviderError> {
        let _gate = self.gate.read().await;
        let slot = self.existing_slot(session)?;
        let _slot = match &slot {
            Some(slot) => Some(self.lock_slot(session, slot).await?),
            None => None,
        };
        let thread = slot
            .as_ref()
            .and_then(|slot| slot.handle.get())
            .map(Arc::as_ref);
        self.provider
            .recover_uncollected_binding(&root_thread(session)?, thread, primary)
            .await?;
        if let Some(thread) = thread {
            thread.close().await?;
        }
        if let Some(slot) = &slot {
            slot.events.retire()?;
            self.lock_slots()?.remove(session);
            slot.events.close_collected();
        }
        Ok(())
    }

    /// Replace a failed binding after its event queue has been drained.
    pub(crate) async fn replace(
        &self,
        session: &SessionId,
    ) -> Result<Arc<EventQueue>, RegistryError> {
        self.collect_retained_work()
            .await
            .map_err(RegistryError::RetainedWork)?;
        let _gate = self.gate.read().await;
        let old = self.get_or_create_slot(session)?;
        let _lifecycle = self.lock_slot(session, &old).await?;
        let thread = old.handle.get();
        if let Some(thread) = thread {
            if thread.is_healthy().await {
                return Err(turn_protocol_error().into());
            }
            thread.close().await?;
        }
        if !old.events.ready_for_replacement()? {
            return Err(turn_protocol_error().into());
        }
        old.events.retire()?;

        if thread.is_some() {
            self.provider
                .close_binding_before_shutdown(&root_thread(session)?)
                .await
                .map_err(RegistryError::Retirement)?;
        }
        if self.provider.session_lost() {
            self.lock_slots()?.remove(session);
            return Ok(Arc::clone(&old.events));
        }

        // Before the first prompt, replace the event queue and keep native open deferred.
        let events = Arc::new(EventQueue::default());
        let slot = ThreadSlot::new(Arc::clone(&events));
        if thread.is_some() {
            let replacement = thread::open(
                Arc::clone(&self.provider),
                root_thread(session)?,
                Arc::clone(&events),
                Arc::clone(&self.trace),
            )
            .await?;
            slot.handle
                .set(Arc::new(replacement))
                .map_err(|_| turn_protocol_error())?;
        }
        self.lock_slots()?.insert(session.clone(), Arc::new(slot));
        Ok(events)
    }

    /// Fence new bindings and collect native and host resources once.
    pub(crate) async fn shutdown(&self) -> crate::error::Result<()> {
        self.collected
            .get_or_try_init(|| self.shutdown_resources())
            .await
            .copied()
    }

    /// Start work that finishes even if its caller goes away. Its failure waits for collection.
    pub(crate) fn retain_work(
        &self,
        work: impl Future<Output = Result<(), RetainedWorkError>> + Send + 'static,
    ) -> Result<(), RetainedWorkError> {
        self.retained_work.start(work)
    }

    /// Record the failure of retained work for the next collection.
    pub(crate) fn record_work_failure(&self, error: RetainedWorkError) {
        self.retained_work.record_failure(error);
    }

    /// Wait for retained work and report its failures.
    pub(crate) async fn collect_retained_work(&self) -> Result<(), RetainedWorkErrors> {
        self.retained_work.collect().await
    }

    /// Prevent new thread opens and close every initialized thread and event queue.
    pub(in crate::session::provider) async fn collect_threads(&self) -> Result<(), RegistryError> {
        self.retained_work.close();
        self.collect_retained_work()
            .await
            .map_err(RegistryError::RetainedWork)?;
        let _gate = self.gate.write().await;
        self.closed.store(true, Ordering::Release);
        let slots: Vec<_> = self.lock_slots()?.values().cloned().collect();
        let mut failures = Vec::new();
        for slot in slots {
            if let Some(thread) = slot.handle.get()
                && let Err(error) = thread.close().await
            {
                failures.push(error);
            }
            if let Err(error) = slot.events.retire() {
                failures.push(error);
            }
        }
        combine_errors(failures).map_err(Into::into)
    }

    /// Keep the fixture's event queue when it swaps the provider before startup.
    #[cfg(test)]
    pub(crate) fn install_test_event_queue(&self, session: &SessionId, events: Arc<EventQueue>) {
        let slot = Arc::new(ThreadSlot::new(events));
        self.slots
            .lock()
            .expect("new fixture registry")
            .insert(session.clone(), slot);
    }

    async fn shutdown_resources(&self) -> crate::error::Result<()> {
        let fence = self.begin_orderly_shutdown().await;
        let native = self.provider.shutdown().await;
        let threads = self.collect_threads().await;
        let failure = RuntimeShutdownError {
            fence: fence.err(),
            native: native.err(),
            threads: threads.err(),
        };
        if failure.fence.is_some() || failure.native.is_some() || failure.threads.is_some() {
            Err(crate::HarnessError::External(Box::new(failure)))
        } else {
            Ok(())
        }
    }

    /// Fence session admission and mark each open thread for orderly shutdown.
    async fn begin_orderly_shutdown(&self) -> Result<(), ProviderError> {
        let _gate = self.gate.write().await;
        self.closed.store(true, Ordering::Release);
        let slots = self.lock_slots()?;
        for slot in slots.values() {
            if let Some(thread) = slot.handle.get() {
                thread.begin_orderly_shutdown();
            }
        }
        Ok(())
    }

    /// Retire one binding while holding its lifecycle lock.
    async fn retire_slot(
        &self,
        session: &SessionId,
        slot: &ThreadSlot,
    ) -> Result<(), ProviderError> {
        if let Some(thread) = slot.handle.get() {
            thread.begin_orderly_shutdown();
        }
        if let Some(binding) = self
            .provider
            .close_binding_before_shutdown(&root_thread(session)?)
            .await?
        {
            slot.events.record_retired_binding(binding)?;
        }
        if let Some(thread) = slot.handle.get() {
            thread.close().await?;
        }
        slot.events.close_collected();
        Ok(())
    }

    fn get_or_create_slot(&self, session: &SessionId) -> Result<Arc<ThreadSlot>, ProviderError> {
        if self.closed.load(Ordering::Acquire) {
            return Err(turn_protocol_error());
        }
        Ok(self
            .lock_slots()?
            .entry(session.clone())
            .or_insert_with(|| Arc::new(ThreadSlot::new(Arc::new(EventQueue::default()))))
            .clone())
    }

    fn existing_slot(&self, session: &SessionId) -> Result<Option<Arc<ThreadSlot>>, ProviderError> {
        Ok(self.lock_slots()?.get(session).cloned())
    }

    /// Reject a waiter whose binding was replaced while it waited for the previous session.
    async fn lock_slot<'a>(
        &self,
        session: &SessionId,
        slot: &'a Arc<ThreadSlot>,
    ) -> Result<tokio::sync::MutexGuard<'a, ()>, ProviderError> {
        let guard = slot.lifecycle.lock().await;
        if !self
            .existing_slot(session)?
            .is_some_and(|current| Arc::ptr_eq(&current, slot))
        {
            return Err(turn_protocol_error());
        }
        Ok(guard)
    }

    fn lock_slots(
        &self,
    ) -> Result<std::sync::MutexGuard<'_, HashMap<SessionId, Arc<ThreadSlot>>>, ProviderError> {
        self.slots.lock().map_err(|_| turn_protocol_error())
    }
}

struct ThreadSlot {
    lifecycle: tokio::sync::Mutex<()>,
    handle: OnceCell<Arc<ThreadHandle>>,
    events: Arc<EventQueue>,
}

impl ThreadSlot {
    /// Register a stable host thread before opening its provider binding.
    fn new(events: Arc<EventQueue>) -> Self {
        Self {
            lifecycle: tokio::sync::Mutex::new(()),
            handle: OnceCell::new(),
            events,
        }
    }
}

#[derive(Debug)]
struct RuntimeShutdownError {
    fence: Option<ProviderError>,
    native: Option<ProviderError>,
    threads: Option<RegistryError>,
}

impl std::fmt::Display for RuntimeShutdownError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "provider shutdown did not fully complete")?;
        if let Some(error) = &self.fence {
            write!(formatter, "; admission fence: {error}")?;
        }
        if let Some(error) = &self.native {
            write!(
                formatter,
                "; native shutdown: {}",
                crate::error::display_error_chain(error)
            )?;
        }
        if let Some(error) = &self.threads {
            write!(formatter, "; execution collection: {error}")?;
        }
        Ok(())
    }
}

impl std::error::Error for RuntimeShutdownError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        self.fence
            .as_ref()
            .map(|error| error as &(dyn std::error::Error + 'static))
            .or_else(|| {
                self.native
                    .as_ref()
                    .map(|error| error as &(dyn std::error::Error + 'static))
            })
            .or_else(|| {
                self.threads
                    .as_ref()
                    .map(|error| error as &(dyn std::error::Error + 'static))
            })
    }
}

fn root_thread(session: &SessionId) -> Result<ThreadIdentity, ProviderError> {
    ThreadIdentity::try_root(session.as_str()).map_err(Into::into)
}
