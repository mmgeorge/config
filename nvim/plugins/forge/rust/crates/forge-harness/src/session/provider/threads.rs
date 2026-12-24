//! Own the native provider runtime and its session thread registry.

mod event_queue;
mod settlement;
mod thread;

use std::collections::HashMap;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};

use forge_provider_bindings::cleanup;
use tokio::sync::{OnceCell, oneshot};

use super::{Provider, ProviderError, SessionId, ThreadIdentity};
use crate::session::checkpoints::CheckpointCaptureError;

pub(crate) use event_queue::{EventQueue, ForegroundClaim, NativeAvailability, ObservationEnd};
pub(crate) use forge_provider_bindings::cleanup::{CleanupJoinError, CleanupWorkKind};
pub(crate) use forge_provider_bindings::invocations::{InvocationLedger, SendState, SettlementStatus};
pub(crate) use settlement::{
    CommittedMutation, MutationAdmission, SettlementCell, SettlementCheckout, TurnMutationGuard,
    TurnMutationId, TurnMutationKind,
};
pub(crate) use thread::{
    ContinuationAttempt, ExchangeCollection, NativeReady, SettlementError, SettlementTicket,
    ThreadHandle,
};

/// Report the phase and concrete cause of cleanup failure.
pub(crate) type CleanupError = cleanup::CleanupError<CleanupWorkError>;
/// Share retained cleanup failures with the registry and its callers.
pub(crate) type RetainedCleanupError = cleanup::RetainedCleanupError<CleanupWorkError>;

crate::error::external_sources!(CleanupError, RetainedCleanupError);

/// Preserve native and retained-work failures at the registry boundary.
#[derive(Debug)]
pub enum RegistryError {
    Provider(ProviderError),
    /// The old binding failed orderly retirement while a replacement was requested.
    Retirement(ProviderError),
    RetainedWork(RetainedCleanupError),
}

impl std::fmt::Display for RegistryError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Provider(error) | Self::Retirement(error) => {
                std::fmt::Display::fmt(error, formatter)
            }
            Self::RetainedWork(error) => std::fmt::Display::fmt(error, formatter),
        }
    }
}

impl std::error::Error for RegistryError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Provider(error) | Self::Retirement(error) => Some(error),
            Self::RetainedWork(error) => Some(error),
        }
    }
}

impl From<ProviderError> for RegistryError {
    fn from(error: ProviderError) -> Self {
        Self::Provider(error)
    }
}

/// Preserve the concrete result produced by an owned cleanup operation.
#[derive(Debug)]
pub enum CleanupWorkError {
    Provider(ProviderError),
    Checkpoint(CheckpointCaptureError),
}

impl From<ProviderError> for CleanupWorkError {
    /// Preserve provider recovery classification while transferring retained work.
    fn from(error: ProviderError) -> Self {
        Self::Provider(error)
    }
}

impl std::fmt::Display for CleanupWorkError {
    /// Describe a retained worker's original cause.
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Provider(error) => std::fmt::Display::fmt(error, f),
            Self::Checkpoint(error) => std::fmt::Display::fmt(error, f),
        }
    }
}

impl std::error::Error for CleanupWorkError {
    /// Retain the original provider or checkpoint failure.
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Provider(error) => Some(error),
            Self::Checkpoint(error) => Some(error),
        }
    }
}

/// Share one native provider and retain a root thread slot for each session.
pub(crate) struct ProviderRuntime {
    /// Shared native provider bindings.
    pub(crate) provider: Arc<Provider>,
    collected: OnceCell<()>,
    trace: Arc<forge_trace::TraceStore>,
    slots: Mutex<HashMap<SessionId, Arc<ThreadSlot>>>,
    gate: tokio::sync::RwLock<()>,
    closed: AtomicBool,
    cleanup: cleanup::CleanupLedger<CleanupWorkError>,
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
            cleanup: cleanup::CleanupLedger::default(),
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
        Ok(self.lock_slots()?
            .get(session)
            .and_then(|slot| slot.handle.get())
            .cloned())
    }

    /// Get the root event queue without opening a native thread.
    pub(crate) fn event_queue(&self, session: &SessionId) -> Result<Arc<EventQueue>, ProviderError> {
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
    pub(crate) async fn retire_for_shutdown(&self, session: &SessionId) -> Result<(), ProviderError> {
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
    pub(crate) async fn replace(&self, session: &SessionId) -> Result<Arc<EventQueue>, RegistryError> {
        self.collect_cleanup()
            .await
            .map_err(RegistryError::RetainedWork)?;
        let _gate = self.gate.read().await;
        let old = self.get_or_create_slot(session)?;
        let _lifecycle = self.lock_slot(session, &old).await?;
        let thread = old.handle.get();
        if let Some(thread) = thread {
            if thread.is_healthy().await {
                return Err(protocol("healthy provider thread cannot be replaced").into());
            }
            thread.close().await?;
        }
        if !old.events.ready_for_replacement()? {
            return Err(protocol("events from the previous binding have not been consumed").into());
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
                .map_err(|_| protocol("replacement provider thread was already initialized"))?;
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

    /// Start cleanup and retain its result even if the receiver is dropped.
    pub(crate) fn retain_cleanup<F>(
        &self,
        kind: CleanupWorkKind,
        work: F,
    ) -> Result<oneshot::Receiver<Result<(), RetainedCleanupError>>, CleanupError>
    where
        F: std::future::Future<Output = Result<(), CleanupWorkError>> + Send + 'static,
    {
        self.cleanup.start(kind, work)
    }

    /// Record a cleanup failure for the next collection.
    pub(crate) fn record_cleanup_failure(&self, error: CleanupError) {
        self.cleanup.record_failure(error);
    }

    /// Collect retained cleanup work and report its failures.
    pub(crate) async fn collect_cleanup(&self) -> Result<(), RetainedCleanupError> {
        self.cleanup.collect().await
    }

    /// Prevent new thread opens and close every initialized thread and event queue.
    pub(in crate::session::provider) async fn collect_threads(&self) -> Result<(), RegistryError> {
        self.cleanup
            .seal()
            .map_err(|error| RegistryError::RetainedWork(error.into()))?;
        self.collect_cleanup()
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
        crate::session::provider::lifecycle_error::combine_cleanup_errors(failures)
            .map_err(Into::into)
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
    async fn retire_slot(&self, session: &SessionId, slot: &ThreadSlot) -> Result<(), ProviderError> {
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
            return Err(protocol("thread registry is closed"));
        }
        Ok(self.lock_slots()?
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
            return Err(protocol("provider thread changed while opening"));
        }
        Ok(guard)
    }

    fn lock_slots(
        &self,
    ) -> Result<std::sync::MutexGuard<'_, HashMap<SessionId, Arc<ThreadSlot>>>, ProviderError> {
        self.slots
            .lock()
            .map_err(|_| protocol("thread registry poisoned"))
    }
}

/// Losing the binding did not confirm that its host tools stopped.
#[derive(Debug, thiserror::Error)]
#[error("host tool collection could not be confirmed after binding loss")]
pub(crate) struct UnconfirmedToolError;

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

fn protocol(_message: &str) -> ProviderError {
    ProviderError::failure(
        forge_provider_api::ProviderOperation::TurnStart,
        forge_provider_api::ProviderErrorKind::Protocol,
    )
}
