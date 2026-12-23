//! Own session intake independently of submissions and scoped result waiters.
use crate::session::provider::ScopeOwner;

use std::collections::{HashMap, VecDeque};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};

use tokio::sync::{OnceCell, mpsc, oneshot};
use tokio::task::{JoinHandle, JoinSet};

use forge_provider_api::lifecycle::{ExecutionFault, SubmissionId};
use forge_provider_api::{ProviderConnectionEvent, ProviderEvent as NativeEvent, TurnEvent};

use super::{DeliveryState, ExecutionReadiness, ExecutionState, InputPresentation, QueueItem};
use crate::session::provider::{
    HarnessEvent, HarnessEventSink, InvocationScope, Provider, ProviderCompletion, ProviderError,
    ProviderRequest, ThreadOwner, TurnId,
};

type AdmittedInvocationMap = Arc<Mutex<HashMap<InvocationScope, Arc<[String]>>>>;

/// Preserve native and retained-work failures at the registry boundary.
#[derive(Debug)]
pub enum RegistryError {
    Provider(ProviderError),
    /// The old binding failed orderly retirement while a replacement was requested.
    Retirement(ProviderError),
    RetainedWork(super::RetainedCleanupFailure),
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

/// Retain one engine for each independent execution owner in a shared provider runtime.
pub(crate) struct ThreadRegistry {
    provider: Arc<Provider>,
    trace: Arc<forge_trace::TraceStore>,
    owners: Mutex<HashMap<ThreadOwner, Arc<OwnerExecution>>>,
    gate: tokio::sync::RwLock<()>,
    closed: AtomicBool,
    cleanup: super::cleanup::CleanupLedger,
}

struct OwnerExecution {
    lifecycle: tokio::sync::Mutex<()>,
    thread_id: forge_provider_api::ThreadId,
    engine: OnceCell<Arc<ThreadExecution>>,
    observer: Arc<super::EventQueue>,
}

impl OwnerExecution {
    /// Register a stable host thread before opening its provider binding.
    fn new(owner: &ThreadOwner, observer: Arc<super::EventQueue>) -> Self {
        Self {
            lifecycle: tokio::sync::Mutex::new(()),
            thread_id: owner.thread_id(),
            engine: OnceCell::new(),
            observer,
        }
    }
}

impl ThreadRegistry {
    /// Check whether every execution owner has finished draining this generation.
    pub(crate) fn has_owners(&self) -> bool {
        !self
            .owners
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .is_empty()
    }

    /// Get an already installed owner without creating a binding or observer generation.
    pub(crate) fn existing_owner(
        &self,
        owner: &ThreadOwner,
    ) -> Result<Option<Arc<ThreadExecution>>, ProviderError> {
        Ok(self
            .owners
            .lock()
            .map_err(|_| protocol("execution registry poisoned"))?
            .get(owner)
            .and_then(|slot| slot.engine.get())
            .cloned())
    }
    pub(crate) fn new(provider: Arc<Provider>, trace: Arc<forge_trace::TraceStore>) -> Self {
        Self {
            provider,
            trace,
            owners: Mutex::new(HashMap::new()),
            gate: tokio::sync::RwLock::new(()),
            closed: AtomicBool::new(false),
            cleanup: super::cleanup::CleanupLedger::default(),
        }
    }

    pub(crate) fn matches(&self, provider: &Arc<Provider>) -> bool {
        Arc::ptr_eq(&self.provider, provider)
    }

    /// Create replacement infrastructure while preserving the host's observer handle.
    #[cfg(test)]
    pub(crate) fn with_observer(
        provider: Arc<Provider>,
        owner: ThreadOwner,
        observer: Arc<super::EventQueue>,
        trace: Arc<forge_trace::TraceStore>,
    ) -> Self {
        let mut owners = HashMap::new();
        owners.insert(
            owner.clone(),
            Arc::new(OwnerExecution::new(&owner, observer)),
        );
        Self {
            provider,
            trace,
            owners: Mutex::new(owners),
            gate: tokio::sync::RwLock::new(()),
            closed: AtomicBool::new(false),
            cleanup: super::cleanup::CleanupLedger::default(),
        }
    }

    pub(crate) fn retain_cleanup<F>(
        &self,
        kind: super::CleanupWorkKind,
        work: F,
    ) -> Result<oneshot::Receiver<Result<(), super::RetainedCleanupFailure>>, super::CleanupError>
    where
        F: std::future::Future<Output = Result<(), super::CleanupWorkFailure>> + Send + 'static,
    {
        self.cleanup.start(kind, work)
    }

    pub(crate) fn record_cleanup_failure(&self, error: super::CleanupError) {
        self.cleanup.record_failure(error);
    }

    pub(crate) async fn collect_cleanup(&self) -> Result<(), super::RetainedCleanupFailure> {
        self.cleanup.collect().await
    }

    fn slot(&self, owner: &ThreadOwner) -> Result<Arc<OwnerExecution>, ProviderError> {
        if self.closed.load(Ordering::Acquire) {
            return Err(protocol("execution registry is closed"));
        }
        Ok(self
            .owners
            .lock()
            .map_err(|_| protocol("execution registry poisoned"))?
            .entry(owner.clone())
            .or_insert_with(|| {
                Arc::new(OwnerExecution::new(
                    owner,
                    Arc::new(super::EventQueue::default()),
                ))
            })
            .clone())
    }

    fn existing_slot(
        &self,
        owner: &ThreadOwner,
    ) -> Result<Option<Arc<OwnerExecution>>, ProviderError> {
        Ok(self
            .owners
            .lock()
            .map_err(|_| protocol("execution registry poisoned"))?
            .get(owner)
            .cloned())
    }

    /// Reject a waiter whose binding was replaced while it waited for the previous owner.
    async fn lock_slot<'a>(
        &self,
        owner: &ThreadOwner,
        slot: &'a Arc<OwnerExecution>,
    ) -> Result<tokio::sync::MutexGuard<'a, ()>, ProviderError> {
        let guard = slot.lifecycle.lock().await;
        if !self
            .existing_slot(owner)?
            .is_some_and(|current| Arc::ptr_eq(&current, slot))
        {
            return Err(protocol("execution owner changed during admission"));
        }
        Ok(guard)
    }

    /// Get the owner queue without starting a provider or creating another observation stream.
    pub(crate) fn observer(
        &self,
        owner: ThreadOwner,
    ) -> Result<Arc<super::EventQueue>, ProviderError> {
        Ok(self.slot(&owner)?.observer.clone())
    }

    /// Install intake once, before initialization can emit provider events.
    pub(crate) async fn owner(
        &self,
        owner: ThreadOwner,
    ) -> Result<Arc<ThreadExecution>, ProviderError> {
        let _gate = self.gate.read().await;
        let slot = self.slot(&owner)?;
        let _owner = self.lock_slot(&owner, &slot).await?;
        let thread_id = slot.thread_id.clone();
        slot.engine
            .get_or_try_init(|| async {
                ThreadExecution::open(
                    self.provider.clone(),
                    owner,
                    thread_id,
                    slot.observer.clone(),
                    self.trace.clone(),
                )
                .await
                .map(|engine| {
                    debug_assert_eq!(engine.thread_id, slot.thread_id);
                    Arc::new(engine)
                })
            })
            .await
            .cloned()
    }

    /// Retire an existing owner without starting a new generation.
    pub(crate) async fn fence(&self, owner: &ThreadOwner) -> Result<(), ProviderError> {
        let _gate = self.gate.read().await;
        let slot = self.existing_slot(owner)?;
        if let Some(slot) = slot {
            let _owner = self.lock_slot(owner, &slot).await?;
            if let Some(engine) = slot.engine.get() {
                engine.close().await?;
            } else {
                slot.observer.close();
            }
        }
        Ok(())
    }

    /// Retire one binding while holding its lifecycle lock.
    async fn retire_slot(
        &self,
        owner: &ThreadOwner,
        slot: &OwnerExecution,
        reason: OwnerCloseReason,
    ) -> Result<(), ProviderError> {
        if let Some(engine) = slot.engine.get() {
            engine.begin_orderly_shutdown();
        }
        if let Some(binding) = self.provider.close_owner_before_shutdown(owner).await? {
            slot.observer.record_retired_binding(binding)?;
        }
        if let Some(engine) = slot.engine.get() {
            engine.close().await?;
        }
        slot.observer.close_collected(reason);
        Ok(())
    }

    /// Retire the session, escalating only if its opening or binding remains live.
    pub(crate) async fn retire_for_shutdown(
        &self,
        owner: &ThreadOwner,
    ) -> Result<(), ProviderError> {
        let _gate = self.gate.read().await;
        let Some(slot) = self.existing_slot(owner)? else {
            return Ok(());
        };
        let _owner = self.lock_slot(owner, &slot).await?;
        let primary = match self
            .retire_slot(owner, &slot, OwnerCloseReason::Shutdown)
            .await
        {
            Ok(()) => return Ok(()),
            Err(error) => error,
        };
        match self.provider.recover_retained_owner(owner, &primary).await {
            Ok(true) => {
                self.retire_slot(owner, &slot, OwnerCloseReason::Shutdown)
                    .await
            }
            Ok(false) => Err(primary),
            Err(cleanup) => Err(ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![cleanup],
            }),
        }
    }

    /// Retire one owner's binding and forget its slot, so its next controller opens fresh.
    ///
    /// Retirement closes the slot's observer and engine but keeps the slot, and a controller
    /// that later resolves the same session adopts the slot's observer. A reopened session
    /// therefore needs the slot removed, or it would start against a closed observation stream.
    /// The provider runtime and sibling owners are untouched. The slot is kept on any failure, so
    /// a later close still collects it.
    pub(crate) async fn forget(&self, owner: &ThreadOwner) -> Result<(), ProviderError> {
        let _gate = self.gate.read().await;
        let Some(slot) = self.existing_slot(owner)? else {
            return Ok(());
        };
        let _owner = self.lock_slot(owner, &slot).await?;
        self.retire_slot(owner, &slot, OwnerCloseReason::Shutdown)
            .await?;
        slot.observer.retire()?;
        self.owners
            .lock()
            .map_err(|_| protocol("execution registry poisoned"))?
            .remove(owner);
        Ok(())
    }

    /// Close the failed execution's session while preserving its inbox for recovery.
    pub(crate) async fn retire_failed_execution(
        &self,
        owner: &ThreadOwner,
        failure: ProviderError,
    ) -> Result<(), ProviderError> {
        let _gate = self.gate.read().await;
        let slot = self.slot(owner)?;
        let _owner = self.lock_slot(owner, &slot).await?;
        let engine = slot.engine.get().map(Arc::as_ref);
        if let Err(error) = self.provider.close_owner_before_shutdown(owner).await
            && let Err(shutdown) = self
                .provider
                .recover_uncollected_owner(owner, engine, &error)
                .await
        {
            return Err(ProviderError::Combined {
                primary: Box::new(failure),
                secondary: vec![error, shutdown],
            });
        }
        if let Some(engine) = engine {
            // Reconcile the joined driver's cleanup result against the confirmed close.
            engine.close().await?;
        }
        slot.observer.close();
        Ok(())
    }

    /// Recover the failed instance and distinguish owner retirement from stale observations.
    ///
    /// A joined execution can retain an observation error after native resources are gone. The
    /// owner slot may be released when instance shutdown succeeds, while the diagnostic remains
    /// available to the caller.
    pub(crate) async fn recover_failed_retirement(
        &self,
        owner: &ThreadOwner,
        primary: &ProviderError,
    ) -> Result<Option<ProviderError>, ProviderError> {
        let _gate = self.gate.read().await;
        let slot = self.existing_slot(owner)?;
        let _owner = match &slot {
            Some(slot) => Some(self.lock_slot(owner, slot).await?),
            None => None,
        };
        let engine = slot
            .as_ref()
            .and_then(|slot| slot.engine.get())
            .map(Arc::as_ref);
        self.provider
            .recover_uncollected_owner(owner, engine, primary)
            .await?;
        let mut diagnostic = None;
        if let Some(slot) = &slot {
            if let Some(engine) = slot.engine.get()
                && let Err(error) = engine.close().await
            {
                match &error {
                    ProviderError::Execution(_) => diagnostic = Some(error),
                    ProviderError::Cleanup(report) if report.collected() => {
                        diagnostic = Some(error)
                    }
                    ProviderError::Cleanup(_) => return Err(error),
                    _ => return Err(error),
                }
            }
            slot.observer.retire()?;
            self.owners
                .lock()
                .map_err(|_| protocol("execution registry poisoned"))?
                .remove(owner);
            slot.observer.close_collected(OwnerCloseReason::Shutdown);
        }
        Ok(diagnostic)
    }

    /// Replace one failed owner only after cleanup and consumption of its observation failure.
    pub(crate) async fn replace(
        &self,
        owner: ThreadOwner,
    ) -> Result<Arc<super::EventQueue>, RegistryError> {
        self.collect_cleanup()
            .await
            .map_err(RegistryError::RetainedWork)?;
        let _gate = self.gate.read().await;
        let old = self.slot(&owner)?;
        let _owner = self.lock_slot(&owner, &old).await?;
        let Some(engine) = old.engine.get().cloned() else {
            // Native open is deferred to the first prompt, so a failure before that
            // prompt fences only the observer. No binding exists to close; install a
            // fresh observer and leave the native open to the next `owner` call.
            if !old.observer.ready_for_replacement()? {
                return Err(protocol("old execution observations have not been consumed").into());
            }
            old.observer.retire()?;
            if self.provider.session_lost() {
                self.owners
                    .lock()
                    .map_err(|_| protocol("execution registry poisoned"))?
                    .remove(&owner);
                return Ok(old.observer.clone());
            }
            let observer = Arc::new(super::EventQueue::default());
            self.owners
                .lock()
                .map_err(|_| protocol("execution registry poisoned"))?
                .insert(
                    owner.clone(),
                    Arc::new(OwnerExecution::new(&owner, observer.clone())),
                );
            return Ok(observer);
        };
        if engine.is_healthy().await {
            return Err(protocol("healthy execution owner cannot be replaced").into());
        }
        engine.close().await?;
        if !old.observer.ready_for_replacement()? {
            return Err(protocol("old execution observations have not been consumed").into());
        }
        old.observer.retire()?;
        self.provider
            .close_owner_before_shutdown(&owner)
            .await
            .map_err(RegistryError::Retirement)?;
        if self.provider.session_lost() {
            self.owners
                .lock()
                .map_err(|_| protocol("execution registry poisoned"))?
                .remove(&owner);
            return Ok(old.observer.clone());
        }
        let observer = Arc::new(super::EventQueue::default());
        let engine = Arc::new(
            ThreadExecution::open(
                self.provider.clone(),
                owner.clone(),
                old.thread_id.clone(),
                observer.clone(),
                self.trace.clone(),
            )
            .await?,
        );
        let slot = Arc::new(OwnerExecution::new(&owner, observer.clone()));
        slot.engine
            .set(engine)
            .map_err(|_| protocol("replacement execution owner was already initialized"))?;
        self.owners
            .lock()
            .map_err(|_| protocol("execution registry poisoned"))?
            .insert(owner, slot);
        Ok(observer)
    }

    /// Fence owner admission and mark each native observer before provider shutdown.
    pub(crate) async fn begin_orderly_shutdown(&self) -> Result<(), ProviderError> {
        let _gate = self.gate.write().await;
        self.closed.store(true, Ordering::Release);
        let owners = self
            .owners
            .lock()
            .map_err(|_| protocol("execution registry poisoned"))?;
        for owner in owners.values() {
            if let Some(engine) = owner.engine.get() {
                engine.begin_orderly_shutdown();
            }
        }
        Ok(())
    }

    /// Fence new owners and join every initialized execution driver.
    pub(crate) async fn close(&self) -> Result<(), RegistryError> {
        self.cleanup
            .seal()
            .map_err(|error| RegistryError::RetainedWork(error.into()))?;
        self.collect_cleanup()
            .await
            .map_err(RegistryError::RetainedWork)?;
        let _gate = self.gate.write().await;
        self.closed.store(true, Ordering::Release);
        let owners: Vec<_> = self
            .owners
            .lock()
            .map_err(|_| protocol("execution registry poisoned"))?
            .values()
            .cloned()
            .collect();
        let mut failures = Vec::new();
        for owner in owners {
            if let Some(engine) = owner.engine.get()
                && let Err(error) = engine.close().await
            {
                failures.push(error);
            }
            if let Err(error) = owner.observer.retire() {
                failures.push(error);
            }
        }
        let mut failures = failures.into_iter();
        match failures.next() {
            None => Ok(()),
            Some(primary) => {
                let secondary: Vec<_> = failures.collect();
                if secondary.is_empty() {
                    Err(primary.into())
                } else {
                    Err(ProviderError::Combined {
                        primary: Box::new(primary),
                        secondary,
                    }
                    .into())
                }
            }
        }
    }
}

/// Share an owner's event-driven execution without transferring its reader to a caller.
pub(crate) struct ThreadExecution {
    owner: ThreadOwner,
    thread_id: forge_provider_api::ThreadId,
    provider: Arc<Provider>,
    commands: mpsc::Sender<Command>,
    healthy: Arc<AtomicBool>,
    orderly_shutdown: Arc<AtomicBool>,
    forced_stop: tokio_util::sync::CancellationToken,
    /// Tells the provider bridge that the driver releases its event stream on purpose.
    stream_stop: crate::session::provider::bridge::OwnerStop,
    observer: Arc<super::EventQueue>,
    task: tokio::sync::Mutex<ExecutionTask>,
    activity: Arc<Mutex<Option<InvocationScope>>>,
    admitted: AdmittedInvocationMap,
}

/// Native completion preview and the exclusive token required for host settlement.
pub(crate) struct NativeReady {
    /// A normally completed invocation whose last tool was denied without a reply.
    pub(crate) unanswered_denial: Option<forge_provider_api::diagnostic::SanitizedMessage>,
    /// Native outcome merged with a snapshot of retained host effects.
    pub(crate) outcome: Result<ProviderCompletion, ProviderError>,
    /// Commit only after all host prerequisites have completed.
    pub(crate) ticket: SettlementTicket,
    /// Individually identified host-effect publications retained by this invocation.
    pub(crate) batches: Vec<crate::session::provider::HostEffectBatch>,
}

/// Result of checking a continuation against the retained host revision.
pub(crate) enum ContinuationAttempt {
    Ready(Box<NativeReady>),
    /// No reducer admission or native dispatch occurred; retain this prepared input.
    Stale(Box<ProviderRequest>),
}

/// Own exclusive settlement authority for one revision, with idempotent commit acknowledgment.
pub(crate) struct SettlementTicket {
    /// Failure reported by a covered native turn, before any host publication override.
    pub(crate) terminal_failure: Option<forge_provider_api::ProviderFailure>,
    scope: InvocationScope,
    revision: u64,
    effects_revision: u64,
    nonce: u64,
    commands: mpsc::Sender<Command>,
    abandoned: Arc<AtomicBool>,
}

impl Drop for SettlementTicket {
    fn drop(&mut self) {
        self.abandoned.store(true, Ordering::Release);
    }
}

/// Preserve waiter cancellation across queued readiness delivery without sending another command.
struct ReadinessWaiter {
    abandoned: Option<Arc<AtomicBool>>,
}

impl ReadinessWaiter {
    /// Register an exclusive readiness observer before its command is queued.
    fn new() -> Self {
        Self {
            abandoned: Some(Arc::new(AtomicBool::new(false))),
        }
    }

    /// Get the ownership fence retained by the invocation and its readiness token.
    fn ownership(&self) -> Arc<AtomicBool> {
        self.abandoned
            .as_ref()
            .expect("readiness waiter is armed until delivery")
            .clone()
    }

    /// Transfer cancellation responsibility to the delivered settlement token.
    fn delivered(mut self) {
        self.abandoned.take();
    }
}

impl Drop for ReadinessWaiter {
    fn drop(&mut self) {
        if let Some(abandoned) = &self.abandoned {
            abandoned.store(true, Ordering::Release);
        }
    }
}

/// Retain one noncloneable ticket across cancellable host and provider futures.
#[derive(Default)]
pub(crate) struct SettlementCell {
    state: Mutex<SettlementCellState>,
    batches: Mutex<Vec<crate::session::provider::HostEffectBatch>>,
    effects: Mutex<HostEffectLedger>,
}

/// Identify one host workflow mutation within an adapter publication.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub(crate) enum HostEffectKind {
    /// An authenticated host callback committed file operations independently of native item reports.
    FileChange,
    /// A semantic plan edit.
    PlanEdit,
    /// A declaration design edit.
    DesignPatch,
    /// A validated plan submission.
    PlanSubmit,
    /// A model-presented question.
    PlanQuestion,
    /// A model answer to an elicitation.
    QuestionAnswer,
    /// A model withdrawal of an elicitation.
    QuestionWithdrawal,
    /// Goal or task continuation evidence derived from a completed native turn.
    GoalEvidence,
}

/// Distinguish repeated effects even when their payloads are identical.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub(crate) struct HostEffectId {
    pub(crate) batch_revision: u64,
    pub(crate) kind: HostEffectKind,
    pub(crate) ordinal: usize,
}

#[derive(Default)]
struct HostEffectLedger {
    receipts: HashMap<HostEffectId, HostEffectState>,
    publication_order: Vec<HostEffectId>,
    document: Option<(String, u64, String)>,
    sealed: bool,
}

enum HostEffectState {
    Applying,
    Applied(Option<Box<HostEffectOutput>>),
    Ambiguous,
}

/// Retain presentation created by a host mutation until publication is acknowledged.
#[derive(Clone)]
pub(crate) struct HostEffectOutput {
    pub(crate) nodes: Vec<crate::session::ExchangeNode>,
    pub(crate) events: Vec<forge_protocol::message::SessionEvent>,
    pub(crate) elicitation: Option<crate::session::planning::PlanElicitation>,
    pub(crate) awaiting_input: bool,
    pub(crate) publication_drained: bool,
    pub(crate) plan_document: Option<(String, u64, String)>,
    pub(crate) plan_record: Option<crate::session::planning::PlanRecord>,
}

/// Return either a retained result or an exclusive new mutation reservation.
pub(crate) enum ResultEffectAdmission {
    Applied(Box<HostEffectOutput>),
    Apply(HostEffectGuard),
}

/// Distinguish a previously applied effect from one exclusively checked out for application.
pub(crate) enum HostEffectAdmission {
    Applied(Box<Option<crate::session::planning::PlanRecord>>),
    Apply(HostEffectGuard),
}

/// Mark a partial host mutation ambiguous if application exits before recording its receipt.
pub(crate) struct HostEffectGuard {
    cell: Arc<SettlementCell>,
    id: HostEffectId,
    complete: bool,
    mutation_started: bool,
}

impl HostEffectGuard {
    /// Fence retries before the first potentially irreversible mutation.
    pub(crate) fn begin_mutation(&mut self) {
        self.mutation_started = true;
    }
    /// Release a reservation when validation failed before any mutation began.
    pub(crate) fn cancel_definite(mut self) -> Result<(), ProviderError> {
        let mut ledger = self
            .cell
            .effects
            .lock()
            .map_err(|_| protocol("host effect ledger poisoned"))?;
        ledger.receipts.remove(&self.id);
        self.complete = true;
        Ok(())
    }

    /// Record a completed mutation together with its resulting document identity.
    pub(crate) fn commit(
        mut self,
        plan: String,
        version: u64,
        digest: String,
        plan_record: Option<crate::session::planning::PlanRecord>,
    ) -> Result<(), ProviderError> {
        let mut ledger = self
            .cell
            .effects
            .lock()
            .map_err(|_| protocol("host effect ledger poisoned"))?;
        ledger.receipts.insert(
            self.id,
            HostEffectState::Applied(Some(Box::new(HostEffectOutput {
                nodes: Vec::new(),
                events: Vec::new(),
                elicitation: None,
                awaiting_input: false,
                publication_drained: true,
                plan_document: None,
                plan_record,
            }))),
        );
        ledger.document = Some((plan, version, digest));
        self.complete = true;
        Ok(())
    }

    /// Retain an applied mutation's exact presentation until it has been delivered.
    pub(crate) fn commit_output(mut self, output: HostEffectOutput) -> Result<(), ProviderError> {
        let mut ledger = self
            .cell
            .effects
            .lock()
            .map_err(|_| protocol("host effect ledger poisoned"))?;
        if let Some(document) = &output.plan_document {
            ledger.document = Some(document.clone());
        }
        ledger
            .receipts
            .insert(self.id, HostEffectState::Applied(Some(Box::new(output))));
        ledger.publication_order.push(self.id);
        self.complete = true;
        Ok(())
    }
}

impl Drop for HostEffectGuard {
    fn drop(&mut self) {
        if !self.complete {
            let mut ledger = self
                .cell
                .effects
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            if self.mutation_started {
                ledger.receipts.insert(self.id, HostEffectState::Ambiguous);
            } else {
                ledger.receipts.remove(&self.id);
            }
        }
    }
}

#[derive(Default)]
enum SettlementCellState {
    #[default]
    Empty,
    Available(SettlementTicket),
    CheckedOut,
}

/// Restore the current ticket to its owner when a cancellable operation ends.
pub(crate) struct SettlementCheckout {
    cell: Arc<SettlementCell>,
    ticket: Option<SettlementTicket>,
}

impl SettlementCell {
    /// Reserve an individual effect and verify the latest applied plan document has not changed.
    pub(crate) fn begin_plan_effect(
        self: &Arc<Self>,
        id: HostEffectId,
        plan: &str,
        version: u64,
        digest: &str,
    ) -> Result<HostEffectAdmission, ProviderError> {
        let mut ledger = self
            .effects
            .lock()
            .map_err(|_| protocol("host effect ledger poisoned"))?;
        if let Some((previous_plan, previous_version, previous_digest)) = &ledger.document
            && (previous_plan != plan || *previous_version != version || previous_digest != digest)
        {
            return Err(protocol(
                "plan document changed after a retained host effect",
            ));
        }
        match ledger.receipts.get(&id) {
            Some(HostEffectState::Applied(output)) => {
                return Ok(HostEffectAdmission::Applied(Box::new(
                    output
                        .as_ref()
                        .and_then(|output| output.plan_record.clone()),
                )));
            }
            Some(HostEffectState::Applying | HostEffectState::Ambiguous) => {
                return Err(protocol(
                    "host effect application is incomplete or ambiguous",
                ));
            }
            None => {}
        }
        ledger.receipts.insert(id, HostEffectState::Applying);
        ledger.sealed = false;
        Ok(HostEffectAdmission::Apply(HostEffectGuard {
            cell: self.clone(),
            id,
            complete: false,
            mutation_started: false,
        }))
    }

    /// Retrieve a committed result before validating mutable document evidence.
    pub(crate) fn applied_result(
        &self,
        id: HostEffectId,
    ) -> Result<Option<Box<HostEffectOutput>>, ProviderError> {
        let ledger = self
            .effects
            .lock()
            .map_err(|_| protocol("host effect ledger poisoned"))?;
        match ledger.receipts.get(&id) {
            Some(HostEffectState::Applied(Some(output))) => Ok(Some(output.clone())),
            Some(HostEffectState::Applied(None)) => {
                Err(protocol("host effect receipt has no retained result"))
            }
            Some(HostEffectState::Applying | HostEffectState::Ambiguous) => Err(protocol(
                "host effect application is incomplete or ambiguous",
            )),
            None => Ok(None),
        }
    }
    /// Check whether a failed effect left its commit result uncertain.
    pub(crate) fn effect_is_ambiguous(&self, id: HostEffectId) -> Result<bool, ProviderError> {
        let ledger = self
            .effects
            .lock()
            .map_err(|_| protocol("host effect ledger poisoned"))?;
        Ok(matches!(
            ledger.receipts.get(&id),
            Some(HostEffectState::Ambiguous)
        ))
    }

    /// Reconcile a terminal effect only after its transactional receipt has been read.
    /// `None` proves the domain transaction did not commit; output proves that it did.
    pub(crate) fn reconcile_terminal_effect(
        &self,
        id: HostEffectId,
        output: Option<HostEffectOutput>,
    ) -> Result<(), ProviderError> {
        let mut ledger = self
            .effects
            .lock()
            .map_err(|_| protocol("host effect ledger poisoned"))?;
        if matches!(ledger.receipts.get(&id), Some(HostEffectState::Applied(_))) {
            return Ok(());
        }
        if let Some(output) = output {
            ledger
                .receipts
                .insert(id, HostEffectState::Applied(Some(Box::new(output))));
            if !ledger.publication_order.contains(&id) {
                ledger.publication_order.push(id);
            }
        } else if matches!(ledger.receipts.get(&id), Some(HostEffectState::Ambiguous)) {
            ledger.receipts.remove(&id);
        }
        Ok(())
    }

    /// Reserve a presentation-producing effect or retrieve its retained result.
    pub(crate) fn begin_result_effect(
        self: &Arc<Self>,
        id: HostEffectId,
    ) -> Result<ResultEffectAdmission, ProviderError> {
        self.begin_result_effect_with_document(id, None)
    }

    /// Reserve a planning result only while the last recorded working document still matches.
    pub(crate) fn begin_plan_result_effect(
        self: &Arc<Self>,
        id: HostEffectId,
        plan: &str,
        version: u64,
        digest: &str,
    ) -> Result<ResultEffectAdmission, ProviderError> {
        self.begin_result_effect_with_document(id, Some((plan, version, digest)))
    }

    /// Validate optional document evidence and reserve under one ledger lock.
    fn begin_result_effect_with_document(
        self: &Arc<Self>,
        id: HostEffectId,
        document: Option<(&str, u64, &str)>,
    ) -> Result<ResultEffectAdmission, ProviderError> {
        let mut ledger = self
            .effects
            .lock()
            .map_err(|_| protocol("host effect ledger poisoned"))?;
        match ledger.receipts.get(&id) {
            Some(HostEffectState::Applied(Some(output))) => {
                return Ok(ResultEffectAdmission::Applied(output.clone()));
            }
            Some(HostEffectState::Applied(None)) => {
                return Err(protocol("host effect receipt has no retained result"));
            }
            Some(HostEffectState::Applying | HostEffectState::Ambiguous) => {
                return Err(protocol(
                    "host effect application is incomplete or ambiguous",
                ));
            }
            None => {}
        }
        if let (
            Some((plan, version, digest)),
            Some((previous_plan, previous_version, previous_digest)),
        ) = (document, &ledger.document)
            && (previous_plan != plan || *previous_version != version || previous_digest != digest)
        {
            return Err(protocol(
                "plan document changed after a retained host effect",
            ));
        }
        ledger.receipts.insert(id, HostEffectState::Applying);
        ledger.sealed = false;
        Ok(ResultEffectAdmission::Apply(HostEffectGuard {
            cell: self.clone(),
            id,
            complete: false,
            mutation_started: false,
        }))
    }

    /// Record that a retained effect's publication has drained successfully.
    pub(crate) fn acknowledge_effect_publication(
        &self,
        id: HostEffectId,
    ) -> Result<(), ProviderError> {
        let mut ledger = self
            .effects
            .lock()
            .map_err(|_| protocol("host effect ledger poisoned"))?;
        match ledger.receipts.get_mut(&id) {
            Some(HostEffectState::Applied(Some(output))) => {
                output.publication_drained = true;
                Ok(())
            }
            _ => Err(protocol("host effect has no completed publication")),
        }
    }

    /// Get retained effect publications awaiting an explicit delivery acknowledgment.
    pub(crate) fn pending_effect_publications(&self) -> Result<Vec<HostEffectId>, ProviderError> {
        let ledger = self
            .effects
            .lock()
            .map_err(|_| protocol("host effect ledger poisoned"))?;
        let pending = ledger
            .publication_order
            .iter()
            .filter_map(|id| match ledger.receipts.get(id) {
                Some(HostEffectState::Applied(Some(output))) if !output.publication_drained => {
                    Some(*id)
                }
                _ => None,
            })
            .collect();
        Ok(pending)
    }

    /// Report only a mutation whose ordered presentation was acknowledged.
    pub(crate) fn effect_published(&self, id: HostEffectId) -> Result<bool, ProviderError> {
        let ledger = self
            .effects
            .lock()
            .map_err(|_| protocol("host effect ledger poisoned"))?;
        Ok(match ledger.receipts.get(&id) {
            Some(HostEffectState::Applied(Some(output))) => output.publication_drained,
            Some(HostEffectState::Applied(None)) => true,
            Some(HostEffectState::Applying | HostEffectState::Ambiguous) | None => false,
        })
    }

    /// Reject final settlement while a mutation or its publication remains unresolved.
    pub(crate) fn validate_effects_settled(&self) -> Result<(), ProviderError> {
        let ledger = self
            .effects
            .lock()
            .map_err(|_| protocol("host effect ledger poisoned"))?;
        if !ledger.sealed
            || ledger.receipts.values().any(|state| match state {
                HostEffectState::Applying | HostEffectState::Ambiguous => true,
                HostEffectState::Applied(Some(output)) => !output.publication_drained,
                HostEffectState::Applied(None) => false,
            })
        {
            return Err(protocol(
                "host effect mutation or publication is not settled",
            ));
        }
        Ok(())
    }

    /// Seal the exact applicable effect identities after their host mutations have succeeded.
    pub(crate) fn seal_effects(&self, expected: &[HostEffectId]) -> Result<(), ProviderError> {
        let mut ledger = self
            .effects
            .lock()
            .map_err(|_| protocol("host effect ledger poisoned"))?;
        if expected
            .iter()
            .any(|id| !matches!(ledger.receipts.get(id), Some(HostEffectState::Applied(_))))
            || ledger.receipts.values().any(|state| {
                matches!(
                    state,
                    HostEffectState::Applying | HostEffectState::Ambiguous
                )
            })
        {
            return Err(protocol(
                "applicable host effects have not been fully applied",
            ));
        }
        ledger.sealed = true;
        Ok(())
    }

    /// Retain the latest cumulative batch provenance for host application.
    pub(crate) fn set_batches(
        &self,
        batches: Vec<crate::session::provider::HostEffectBatch>,
    ) -> Result<(), ProviderError> {
        let mut current = self
            .batches
            .lock()
            .map_err(|_| protocol("settlement batch ledger poisoned"))?;
        if current
            .iter()
            .map(|batch| batch.revision)
            .ne(batches.iter().map(|batch| batch.revision))
        {
            self.effects
                .lock()
                .map_err(|_| protocol("host effect ledger poisoned"))?
                .sealed = false;
        }
        *current = batches;
        Ok(())
    }

    /// Snapshot published batches without consuming their effects.
    pub(crate) fn batches(
        &self,
    ) -> Result<Vec<crate::session::provider::HostEffectBatch>, ProviderError> {
        Ok(self
            .batches
            .lock()
            .map_err(|_| protocol("settlement batch ledger poisoned"))?
            .clone())
    }

    /// Check whether no settlement token remains retained or checked out.
    pub(crate) fn is_empty(&self) -> Result<bool, ProviderError> {
        let state = self
            .state
            .lock()
            .map_err(|_| protocol("settlement cell poisoned"))?;
        Ok(matches!(*state, SettlementCellState::Empty))
    }

    /// Exclusively borrow the current ticket, including across an awaited operation.
    pub(crate) fn checkout(self: &Arc<Self>) -> Result<SettlementCheckout, ProviderError> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| protocol("settlement cell poisoned"))?;
        let ticket = match std::mem::replace(&mut *state, SettlementCellState::CheckedOut) {
            SettlementCellState::Empty => None,
            SettlementCellState::Available(ticket) => Some(ticket),
            SettlementCellState::CheckedOut => {
                return Err(protocol("settlement ticket is already checked out"));
            }
        };
        Ok(SettlementCheckout {
            cell: self.clone(),
            ticket,
        })
    }
}

impl SettlementCheckout {
    /// Get the retained token without transferring its ownership.
    pub(crate) fn ticket(&self) -> Option<&SettlementTicket> {
        self.ticket.as_ref()
    }

    /// Retain a newer token after a same-invocation attempt completes.
    pub(crate) fn replace(&mut self, ticket: SettlementTicket) {
        self.ticket = Some(ticket);
    }

    /// Transfer the token to an explicit host commit operation.
    pub(crate) fn take(&mut self) -> Option<SettlementTicket> {
        self.ticket.take()
    }
}

impl Drop for SettlementCheckout {
    fn drop(&mut self) {
        let mut state = self
            .cell
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        *state = match self.ticket.take() {
            Some(ticket) => SettlementCellState::Available(ticket),
            None => SettlementCellState::Empty,
        };
    }
}

/// Explain why a host settlement token could not be committed.
#[derive(Debug)]
pub enum SettlementError {
    /// A continuation, pending control, or new host effect invalidated this token.
    Stale,
    /// The execution owner closed before settlement.
    Unavailable,
    /// The host effect store failed while committing.
    Provider(ProviderError),
}

impl std::fmt::Display for SettlementError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Stale => formatter.write_str("host settlement revision is stale"),
            Self::Unavailable => formatter.write_str("execution owner closed before settlement"),
            Self::Provider(error) => std::fmt::Display::fmt(error, formatter),
        }
    }
}

impl std::error::Error for SettlementError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Provider(error) => Some(error),
            Self::Stale | Self::Unavailable => None,
        }
    }
}

impl SettlementTicket {
    /// Retire this preview while retaining the token until a newer readiness result is owned.
    pub(crate) fn retire_for_refresh(&self) {
        self.abandoned.store(true, Ordering::Release);
    }

    /// Commit the reviewed execution and host-effect revisions exactly once.
    pub(crate) async fn commit(&self) -> Result<(), SettlementError> {
        let (reply, response) = oneshot::channel();
        self.commands
            .send(Command::CommitSettlement {
                scope: self.scope.clone(),
                revision: self.revision,
                effects_revision: self.effects_revision,
                nonce: self.nonce,
                reply,
            })
            .await
            .map_err(|_| SettlementError::Unavailable)?;
        response.await.map_err(|_| SettlementError::Unavailable)?
    }
}

/// Resolve when a stopped exchange owns no invocation, or with why it cannot be released.
pub(crate) struct ExchangeRelease(oneshot::Receiver<Result<(), ProviderError>>);

impl ExchangeRelease {
    /// Wait for terminal evidence or a report that the invocation could not settle.
    pub(crate) async fn released(self) -> Result<(), ProviderError> {
        self.0
            .await
            .map_err(|_| protocol("execution owner lost exchange release result"))?
    }
}

enum ExecutionTask {
    Running(JoinHandle<Result<(), ProviderError>>),
    Closed,
    Failed(Arc<forge_provider_api::error::ObservationCleanup>),
}

pub(crate) use forge_provider_bindings::inbox::OwnerCloseReason;

enum Command {
    Close(Option<OwnerCloseReason>),
    ReserveInvocation {
        scope: InvocationScope,
        reservation: InputReservation,
    },
    ResumeExchange {
        collection: ExchangeCollection,
        reply: oneshot::Sender<Result<(), ProviderError>>,
    },
    CancelExchange {
        scope: InvocationScope,
        input: forge_provider_api::operations::InterruptInput,
        progress: Option<tokio::sync::watch::Sender<crate::session::provider::NativeInterrupt>>,
        reply: oneshot::Sender<Result<ExchangeCollection, ProviderError>>,
    },
    AbandonExchange {
        exchange: crate::session::provider::ExchangeId,
        admitted: oneshot::Sender<Result<(), ProviderError>>,
        reply: oneshot::Sender<Result<(), ProviderError>>,
    },
    HostEffectsCollected {
        scope: InvocationScope,
        operation_id: forge_provider_api::OperationId,
        result: Result<(), ProviderError>,
    },
    Cancel {
        scope: InvocationScope,
        input: forge_provider_api::operations::InterruptInput,
        reply: CancellationReply,
    },
    CancellationFinished {
        scope: InvocationScope,
        outcome: CancellationKind,
        result: Result<Option<forge_provider_api::CoveredInput>, ProviderError>,
        reply: CancellationReply,
    },
    Steer {
        scope: InvocationScope,
        input: crate::session::provider::SteeringInput,
        submission: Option<SubmissionId>,
        publication: Option<Arc<tokio::sync::Notify>>,
        reply: oneshot::Sender<Result<(), ProviderError>>,
    },
    Execute {
        request: Box<ProviderRequest>,
        scope: InvocationScope,
        submission: Option<SubmissionId>,
        sink: HarnessEventSink,
        completion: Box<crate::session::tools::ControlTurnContext>,
        continuation: Option<(InvocationScope, u64, u64, u64)>,
        stale: Option<oneshot::Sender<ProviderRequest>>,
        abandoned: Arc<AtomicBool>,
        reply: oneshot::Sender<Result<NativeReady, ProviderError>>,
    },
    WaitReady {
        scope: InvocationScope,
        abandoned: Arc<AtomicBool>,
        reply: oneshot::Sender<Result<NativeReady, ProviderError>>,
    },
    CommitSettlement {
        scope: InvocationScope,
        revision: u64,
        effects_revision: u64,
        nonce: u64,
        reply: oneshot::Sender<Result<(), SettlementError>>,
    },
}

enum Delivery {
    Inbox {
        inbox: Arc<super::EventQueue>,
        event: QueueItem,
    },
    Event {
        sink: HarnessEventSink,
        event: Box<QueueItem>,
        fallback: Arc<super::EventQueue>,
    },
    Complete {
        reply: oneshot::Sender<Result<NativeReady, ProviderError>>,
        result: Box<Result<NativeReady, ProviderError>>,
    },
}

struct Invocation {
    scope: InvocationScope,
    output: HarnessEventSink,
    reply: Option<oneshot::Sender<Result<NativeReady, ProviderError>>>,
    completion: crate::session::tools::ControlTurnContext,
    terminal: Option<Result<forge_provider_api::CompletedTurn, ProviderError>>,
    native_metadata: forge_provider_api::completion::ProviderCompletion,
    observed_output: bool,
    last_tool: LastTool,
    host_collection: HostCollection,
    publication_failure: Option<ProviderError>,
    pending_controls: usize,
    revision: u64,
    ticket_outstanding: bool,
    ticket_nonce: u64,
    abandoned: Arc<AtomicBool>,
}

/// Only the latest tool can end a prompt at a denial. Late results for earlier tools
/// cannot supersede a new call or answer, even when prompt settlement closes them.
#[derive(Default)]
enum LastTool {
    #[default]
    None,
    Pending(forge_provider_api::ItemId),
    Denied(forge_provider_api::diagnostic::SanitizedMessage),
}

impl LastTool {
    fn observe(&mut self, id: &forge_provider_api::ItemId, event: &forge_provider_api::ItemEvent) {
        use forge_provider_api::{ItemCompletion, ItemEvent, ItemStart, ToolOutcome};
        match event {
            ItemEvent::Started(
                ItemStart::CommandExecution(_) | ItemStart::FileChange(_) | ItemStart::ToolCall(_),
            ) => *self = Self::Pending(id.clone()),
            ItemEvent::Started(ItemStart::AgentMessage(_) | ItemStart::UserMessage(_)) => {
                *self = Self::None;
            }
            ItemEvent::Completed(
                ItemCompletion::CommandExecution(tool)
                | ItemCompletion::FileChange(tool)
                | ItemCompletion::ToolCall(tool),
            ) if matches!(self, Self::Pending(current) if current == id) => {
                *self = match &tool.outcome {
                    ToolOutcome::Denied { reason } => Self::Denied(reason.clone()),
                    _ => Self::None,
                };
            }
            ItemEvent::Started(ItemStart::Reasoning(_))
            | ItemEvent::Completed(_)
            | ItemEvent::Tool { .. }
            | ItemEvent::Message { .. } => {}
        }
    }

    fn unanswered_denial(
        &self,
        outcome: forge_provider_api::turn::TurnOutcome,
    ) -> Option<forge_provider_api::diagnostic::SanitizedMessage> {
        use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
        match (self, outcome) {
            (
                Self::Denied(reason),
                TurnOutcome::Completed {
                    stop_reason: TurnCompletionReason::Normal,
                },
            ) => Some(reason.clone()),
            _ => None,
        }
    }
}

/// Keep native settlement separate from host-owned callback and checkpoint collection.
#[derive(Clone, Copy)]
enum HostCollection {
    Pending,
    Collecting,
    Settled,
}

struct SubmissionOutcome {
    scope: InvocationScope,
    submission: Option<SubmissionId>,
    receipt: Option<Arc<crate::session::provider::submission::Submission>>,
    not_started: Option<ProviderError>,
    control_reply: Option<oneshot::Sender<Result<(), ProviderError>>>,
    result: Result<(), ProviderError>,
}

/// Retain exact dispatch and receipt ownership while native acceptance remains asynchronous.
struct AttemptControl {
    submission: Arc<crate::session::provider::submission::Submission>,
    dispatch: crate::session::provider::DispatchObserver,
    task: tokio::task::AbortHandle,
    finished: tokio::sync::watch::Receiver<bool>,
    attempt_id: forge_provider_api::DeliveryAttemptId,
}

/// Retain the exact journal authority registered before prepared foreground publication.
struct InputReservation {
    submission: Arc<crate::session::provider::submission::Submission>,
    attempt_id: forge_provider_api::DeliveryAttemptId,
}

/// Preserve collected predispatch evidence without retaining live receipt or callback resources.
struct PreventedInput {
    submission_id: SubmissionId,
    attempt_id: forge_provider_api::DeliveryAttemptId,
}

/// Distinguish externally committed preparation from a later execution attempt stopped at its fence.
enum ReservationOrigin {
    PreparedForeground,
    Execution,
}

/// Prove the exact owner-issued cancellation generation collected for configuration replacement.
#[derive(Clone)]
pub(crate) struct ExchangeCollection {
    scope: InvocationScope,
    fence_id: forge_provider_api::OperationId,
    pub(crate) withdrawn: Option<forge_provider_api::CoveredInput>,
    commands: mpsc::Sender<Command>,
}

/// Return the owner-confirmed collection proof for a configuration change.
struct CancellationReply {
    collection: ExchangeCollection,
    progress: Option<tokio::sync::watch::Sender<crate::session::provider::NativeInterrupt>>,
    reply: oneshot::Sender<Result<ExchangeCollection, ProviderError>>,
}

impl CancellationReply {
    /// Publish collection proof only after the owner establishes successful cancellation collection.
    fn complete(self, result: Result<(), ProviderError>) {
        self.complete_with_withdrawal(result.map(|()| None));
    }

    /// Attach native withdrawal to positive collection, after validation by the owner.
    fn complete_with_withdrawal(
        self,
        result: Result<Option<forge_provider_api::CoveredInput>, ProviderError>,
    ) {
        let Self {
            mut collection,
            progress: _,
            reply,
        } = self;
        let _ = reply.send(result.map(|withdrawn| {
            collection.withdrawn = withdrawn;
            collection
        }));
    }
}

/// Distinguish a proven unsent input from native work whose own settlement must be observed.
enum CancellationKind {
    Prevented(PreventedInput),
    Native,
}

enum FailureOrigin {
    Execution,
    Error(ProviderError),
}

#[derive(Debug, thiserror::Error)]
#[error("{0}")]
struct ExecutionInvariantError(String);

struct FailedWaiter {
    reply: oneshot::Sender<Result<NativeReady, ProviderError>>,
    original: Option<ProviderError>,
}

struct Driver {
    owner: ThreadOwner,
    provider: Arc<Provider>,
    trace: Arc<forge_trace::TraceStore>,
    state: ExecutionState,
    invocations: HashMap<TurnId, Invocation>,
    /// Retain completed authority to reject late native work and deduplicate terminal evidence.
    committed_invocations: HashMap<TurnId, Invocation>,
    submissions: JoinSet<SubmissionOutcome>,
    deliveries: JoinSet<Result<(), ProviderError>>,
    delivery: Option<mpsc::Sender<Delivery>>,
    pending_delivery: VecDeque<Delivery>,
    cleanup: JoinSet<forge_provider_api::error::ObservationCleanup>,
    failed_waiters: Vec<FailedWaiter>,
    commands: mpsc::Sender<Command>,
    next_ticket_nonce: u64,
    committed_tickets: HashMap<(TurnId, u64), InvocationScope>,
    failed: bool,
    healthy: Arc<AtomicBool>,
    first_failure: Option<ExecutionFault>,
    pending_cleanup_failures: Vec<ProviderError>,
    /// Identifiers of the last native observation this driver began reducing, so an ownership
    /// refusal record names the event even when the refusal surfaces from the receive loop.
    cleanup_failure: Option<Arc<forge_provider_api::error::ObservationCleanup>>,
    retiring: Option<OwnerCloseReason>,
    idle: Arc<super::EventQueue>,
    activity: Arc<Mutex<Option<InvocationScope>>>,
    admitted: AdmittedInvocationMap,
    attempts: HashMap<InvocationScope, AttemptControl>,
    cancelled_admissions: std::collections::HashSet<InvocationScope>,
    cancelled_exchanges: HashMap<crate::session::provider::ExchangeId, ExchangeCollection>,
    /// Exchanges the session owner stopped and will never settle, with the waiter each release
    /// answers once the exchange owns no invocation.
    abandoned_exchanges: HashMap<
        crate::session::provider::ExchangeId,
        Option<oneshot::Sender<Result<(), ProviderError>>>,
    >,
    prevented_invocations: HashMap<InvocationScope, PreventedInput>,
    reservations: HashMap<InvocationScope, InputReservation>,
    latest_reservations: HashMap<crate::session::provider::ExchangeId, InvocationScope>,
    submission_exits: HashMap<tokio::task::Id, tokio::sync::watch::Sender<bool>>,
}

impl ThreadExecution {
    /// Transfer exact prepared input authority to the owner before foreground scheduling is externally committed.
    pub(crate) fn reserve_invocation(
        &self,
        scope: InvocationScope,
        submission: Arc<crate::session::provider::submission::Submission>,
    ) -> Result<(), ProviderError> {
        if scope.owner() != self.owner || !self.healthy.load(Ordering::Acquire) {
            return Err(protocol("prepared reservation has no live owner"));
        }
        let record = submission
            .record()
            .map_err(crate::session::provider::submission::journal_failure)?;
        if record.request.owner()? != self.owner
            || !matches!(
                record.delivery,
                crate::session::provider::submission::SendAttemptState::Prepared
                    | crate::session::provider::submission::SendAttemptState::Cancelled
            )
        {
            return Err(ProviderError::failure(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderFailureKind::WrongInvocation,
            ));
        }
        self.commands
            .try_send(Command::ReserveInvocation {
                scope,
                reservation: InputReservation {
                    submission,
                    attempt_id: record.attempt_id,
                },
            })
            .map_err(|_| {
                ProviderError::failure(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderFailureKind::Rejected,
                )
            })
    }
    /// Authorize an explicit configuration replacement after the prior exchange's native and host collection.
    pub(crate) async fn resume_exchange(
        &self,
        collection: ExchangeCollection,
    ) -> Result<(), ProviderError> {
        if collection.scope.owner() != self.owner
            || !self.commands.same_channel(&collection.commands)
        {
            return Err(protocol(
                "configuration replacement belongs to another owner",
            ));
        }
        let (reply, response) = oneshot::channel();
        self.commands
            .send(Command::ResumeExchange { collection, reply })
            .await
            .map_err(|_| protocol("execution owner closed before configuration replacement"))?;
        response
            .await
            .map_err(|_| protocol("execution owner lost configuration replacement result"))?
    }
    /// Stop the host continuation scheduler and cancel the exact active attempt of this exchange.
    pub(crate) async fn cancel_exchange(
        &self,
        scope: InvocationScope,
    ) -> Result<(), ProviderError> {
        self.collect_exchange(
            scope,
            forge_provider_api::operations::InterruptInput::Retain,
            None,
        )
        .await
        .map(drop)
    }

    /// Release a stopped exchange that the session owner already committed and will never settle.
    ///
    /// The exchange's invocations leave the owner once their native work reaches a terminal
    /// state, without a settlement commit, so the next exchange can start on the same provider
    /// process. Call this before cancelling the exchange, so a cancellation that cannot prove
    /// the provider idle answers the returned release instead of failing the observation.
    /// The release resolves when the exchange owns no invocation.
    pub(crate) async fn abandon_exchange(
        &self,
        exchange: crate::session::provider::ExchangeId,
    ) -> Result<ExchangeRelease, ProviderError> {
        let (reply, response) = oneshot::channel();
        let (admitted, admission) = oneshot::channel();
        self.commands
            .send(Command::AbandonExchange {
                exchange,
                admitted,
                reply,
            })
            .await
            .map_err(|_| protocol("execution owner closed before exchange release"))?;
        // The caller interrupts only after the owner confirms abandonment.
        admission
            .await
            .map_err(|_| protocol("execution owner closed before exchange release"))??;
        Ok(ExchangeRelease(response))
    }

    /// Collect the actual latest scheduled attempt and retain its exact cancellation generation proof.
    pub(crate) async fn collect_exchange(
        &self,
        scope: InvocationScope,
        input: forge_provider_api::operations::InterruptInput,
        progress: Option<tokio::sync::watch::Sender<crate::session::provider::NativeInterrupt>>,
    ) -> Result<ExchangeCollection, ProviderError> {
        if scope.owner() != self.owner {
            return Err(protocol("exchange cancellation belongs to another owner"));
        }
        let (reply, response) = oneshot::channel();
        self.commands
            .send(Command::CancelExchange {
                scope,
                input,
                progress,
                reply,
            })
            .await
            .map_err(|_| protocol("execution owner closed before exchange cancellation"))?;
        response
            .await
            .map_err(|_| protocol("execution owner lost exchange cancellation result"))?
    }
    /// Prove that this owner admitted a scope even after its native settlement was published.
    pub(crate) fn admitted_invocation(
        &self,
        scope: &InvocationScope,
    ) -> Result<bool, ProviderError> {
        if scope.owner() != self.owner {
            return Ok(false);
        }
        self.admitted
            .lock()
            .map(|scopes| scopes.contains_key(scope))
            .map_err(|_| protocol("admitted scope snapshot poisoned"))
    }

    /// Get the owed inputs offered with an exact admitted invocation.
    pub(crate) fn pending_message_ids(
        &self,
        scope: &InvocationScope,
    ) -> Result<Arc<[String]>, ProviderError> {
        if scope.owner() != self.owner {
            return Err(protocol("pending input evidence belongs to another owner"));
        }
        self.admitted
            .lock()
            .map_err(|_| protocol("admitted scope snapshot poisoned"))?
            .get(scope)
            .cloned()
            .ok_or_else(|| protocol("pending input evidence has no admitted invocation"))
    }
    /// Get the retained owner's currently admitted scope for an explicit host exchange cancellation.
    pub(crate) fn active_invocation_scope(&self) -> Result<Option<InvocationScope>, ProviderError> {
        self.activity
            .lock()
            .map(|scope| scope.clone())
            .map_err(|_| protocol("activity snapshot poisoned"))
    }
    /// Get immutable registration identity for host-authored journal entries.
    pub(crate) fn provider_id(&self) -> crate::session::provider::ProviderId {
        self.provider.descriptor().kind.clone()
    }
    /// Check whether the retained driver can still accept work.
    pub(crate) async fn is_healthy(&self) -> bool {
        if self.provider.session_lost() || !self.healthy.load(Ordering::Acquire) {
            return false;
        }
        match &*self.task.lock().await {
            ExecutionTask::Running(task) => !task.is_finished(),
            ExecutionTask::Closed | ExecutionTask::Failed(_) => false,
        }
    }

    async fn open(
        provider: Arc<Provider>,
        owner: ThreadOwner,
        thread_id: forge_provider_api::ThreadId,
        observer: Arc<super::EventQueue>,
        trace: Arc<forge_trace::TraceStore>,
    ) -> Result<Self, ProviderError> {
        let mut events = provider.session_events(owner.clone()).await?;
        let stream_stop = events.owner_stop();
        let loss_stop = stream_stop.clone();
        let mut binding_loss = events.binding_loss();
        let binding_loss_provider = provider.clone();
        let binding_loss_owner = owner.clone();
        let disposal = async move {
            binding_loss
                .wait_for(|lost| *lost)
                .await
                .map_err(|_| ProviderError::MutationUnconfirmed)?;
            loss_stop.announce();
            binding_loss_provider
                .collect_lost_observations(&binding_loss_owner)
                .await
        };
        let (commands, mut receive) = mpsc::channel(forge_protocol::MAX_PENDING_FRAMES);
        let (delivery, output) = mpsc::channel(forge_protocol::MAX_PENDING_FRAMES);
        let mut deliveries = JoinSet::new();
        deliveries.spawn(deliver(output));
        let healthy = Arc::new(AtomicBool::new(true));
        let activity = Arc::new(Mutex::new(None));
        let admitted = Arc::new(Mutex::new(Default::default()));
        let orderly_shutdown = Arc::new(AtomicBool::new(false));
        let driver_shutdown = orderly_shutdown.clone();
        let forced_stop = tokio_util::sync::CancellationToken::new();
        let driver_stop = forced_stop.clone();
        let mut driver = Driver {
            owner: owner.clone(),
            provider: provider.clone(),
            trace,
            state: ExecutionState::new(owner.clone()),
            invocations: HashMap::new(),
            committed_invocations: HashMap::new(),
            submissions: JoinSet::new(),
            deliveries,
            delivery: Some(delivery),
            pending_delivery: VecDeque::new(),
            cleanup: JoinSet::new(),
            failed_waiters: Vec::new(),
            commands: commands.clone(),
            next_ticket_nonce: 0,
            committed_tickets: HashMap::new(),
            failed: false,
            healthy: healthy.clone(),
            first_failure: None,
            pending_cleanup_failures: Vec::new(),
            cleanup_failure: None,
            retiring: None,
            idle: observer.clone(),
            activity: activity.clone(),
            admitted: admitted.clone(),
            attempts: HashMap::new(),
            cancelled_admissions: Default::default(),
            cancelled_exchanges: Default::default(),
            abandoned_exchanges: Default::default(),
            prevented_invocations: Default::default(),
            reservations: Default::default(),
            latest_reservations: Default::default(),
            submission_exits: Default::default(),
        };
        let task = tokio::spawn(async move {
            tokio::pin!(disposal);
            let mut events_closed = false;
            let mut disposed = false;
            let mut binding_lost = false;
            loop {
                if driver_stop.is_cancelled() {
                    break;
                }
                if disposed && driver.pending_delivery.is_empty() {
                    // Disposal ends the native producer. Apply the remaining accepted prefix
                    // before releasing an invocation without a terminal result.
                    match events.try_recv() {
                        Ok(event) => {
                            driver.native_event(event).await;
                            continue;
                        }
                        Err(
                            crate::session::provider::events::EventDeliveryError::Empty
                            | crate::session::provider::events::EventDeliveryError::Closed,
                        ) => {}
                        Err(error) => {
                            tracing::debug!(%error, "discarded stream error during instance disposal");
                            continue;
                        }
                    }
                    if !binding_lost {
                        binding_lost = true;
                        driver.begin_binding_loss();
                    }
                    driver.finish_interrupted_invocations();
                }
                if binding_lost && driver.invocations.is_empty() && driver.cleanup.is_empty() {
                    break;
                }
                // Stop native intake at the first blocked frame, but keep control and collection selectable.
                let delivery_capacity = driver
                    .delivery
                    .clone()
                    .expect("intake retains its delivery sender");
                tokio::select! {
                    _ = driver_stop.cancelled() => break,
                    result = &mut disposal, if !disposed => {
                        disposed = true;
                        // Host callbacks can finish after the native relay has closed.
                        events_closed = false;
                        if let Err(error) = result {
                            tracing::warn!(owner = %driver.owner.session_id(), %error, "provider instance disposal failed");
                        }
                    },
                    capacity = delivery_capacity.reserve_owned(), if !driver.pending_delivery.is_empty() => {
                        match capacity {
                            Ok(permit) => {
                                let delivery = driver.pending_delivery.pop_front()
                                    .expect("capacity is requested only for retained delivery");
                                permit.send(delivery);
                            },
                            Err(_) => {
                                for delivery in driver.pending_delivery.drain(..) {
                                    delivery.fail(ExecutionFault::EventStreamClosed);
                                }
                                driver.fail_execution(ExecutionFault::EventStreamClosed);
                            },
                        }
                    },
                    command = receive.recv() => match command {
                        Some(Command::Close(reason)) => {
                            if driver.provider.session_lost() && !binding_lost {
                                continue;
                            }
                            if binding_lost {
                                break;
                            }
                            while driver.pending_delivery.is_empty() {
                                match events.try_recv() {
                                    Ok(event) => {
                                        driver.native_event(event).await;
                                        // Let the presentation worker collect each accepted frame.
                                        tokio::task::yield_now().await;
                                    },
                                    Err(crate::session::provider::events::EventDeliveryError::Empty) => break,
                                    Err(crate::session::provider::events::EventDeliveryError::Closed) => {
                                        if !driver_shutdown.load(Ordering::Acquire) {
                                            driver.fail_execution(ExecutionFault::EventStreamClosed);
                                        }
                                        break;
                                    },
                                    Err(crate::session::provider::events::EventDeliveryError::Execution(failure)) => {
                                        driver.fail_execution(failure);
                                        break;
                                    },
                                    Err(crate::session::provider::events::EventDeliveryError::OwnershipMismatch { .. }) => {
                                        driver.fail_execution(ExecutionFault::ownership_conflict());
                                        break;
                                    },
                                    Err(crate::session::provider::events::EventDeliveryError::Transport(source)) => {
                                        driver.fail_with_source(
                                            "provider transport delivery failed",
                                            crate::session::provider::events::EventDeliveryError::Transport(source),
                                        );
                                        break;
                                    },
                                    Err(error) => {
                                        driver.fail_with_source("provider event delivery failed", error);
                                        break;
                                    },
                                }
                            }
                            if let Some(reason) = reason
                                && !driver.failed {
                                driver_shutdown.store(true, Ordering::Release);
                                driver.begin_retirement(reason);
                                continue;
                            }
                            if !driver.failed
                                && (!driver.invocations.is_empty() || driver.state.active_scope().is_some())
                            {
                                driver.fail_execution(ExecutionFault::EventStreamClosed);
                            }
                            // Native close waits for its final events to be consumed.
                            // Keep this owner reading until that cleanup finishes.
                            if !driver.cleanup.is_empty() {
                                continue;
                            }
                            break;
                        },
                        Some(command) => driver.command(command),
                        None => break,
                    },
                    event = events.recv(), if !events_closed && driver.pending_delivery.is_empty() => match event {
                        _ if driver_stop.is_cancelled() => break,
                        Ok(Some(event)) => driver.native_event(event).await,
                        _ if driver.provider.session_lost() => events_closed = true,
                        Ok(None) => {
                            if !driver_shutdown.load(Ordering::Acquire) {
                                driver.fail_execution(ExecutionFault::EventStreamClosed);
                                break;
                            }
                            if driver.retiring.is_none() { break; }
                            events_closed = true;
                        },
                        Err(crate::session::provider::events::EventDeliveryError::Closed) if driver_shutdown.load(Ordering::Acquire) => {
                            if driver.retiring.is_none() { break; }
                            events_closed = true;
                        },
                        Err(crate::session::provider::events::EventDeliveryError::Execution(failure)) => {
                            driver.fail_execution(failure);
                            break;
                        },
                        Err(crate::session::provider::events::EventDeliveryError::OwnershipMismatch { .. }) => {
                            driver.fail_execution(ExecutionFault::ownership_conflict());
                            break;
                        },
                        Err(error) => {
                            driver.fail_with_source("provider event delivery failed", error);
                            break;
                        }
                    },
                    delivered = driver.submissions.join_next_with_id(), if !driver.submissions.is_empty() => {
                        match delivered {
                            Some(Ok((id, outcome))) => { driver.submission_finished(id); driver.acceptance(outcome); },
                            Some(Err(error)) if error.is_cancelled() => { driver.submission_finished(error.id()); },
                            Some(Err(error)) => { driver.submission_finished(error.id()); driver.fail_operation(ExecutionFault::new(forge_provider_api::ExecutionFaultKind::ExecutionTaskLost), forge_provider_api::error::ProviderOperation::TurnStart, Arc::new(error)); },
                            None => {},
                        }
                    },
                    result = driver.deliveries.join_next(), if !driver.deliveries.is_empty() => {
                        match result {
                            Some(Ok(Ok(()))) | None => {},
                            Some(Ok(Err(ProviderError::Execution(failure)))) => driver.fail_execution(failure),
                            Some(Ok(Err(error))) => driver.fail_operation(ExecutionFault::EventStreamClosed, forge_provider_api::error::ProviderOperation::TurnStart, Arc::new(error)),
                            Some(Err(error)) => driver.fail_operation(ExecutionFault::new(forge_provider_api::ExecutionFaultKind::ExecutionTaskLost), forge_provider_api::error::ProviderOperation::TurnStart, Arc::new(error)),
                        }
                    },
                    result = driver.cleanup.join_next(), if !driver.cleanup.is_empty() => { driver.cleanup_finished(result); },
                }
                driver.publish_activity();
                if !driver.provider.session_lost()
                    && driver.retiring.is_some()
                    && driver.cleanup.is_empty()
                    && !driver.failed
                    && driver.pending_delivery.is_empty()
                {
                    while driver.pending_delivery.is_empty() {
                        match events.try_recv() {
                            Ok(event) => driver.native_event(event).await,
                            Err(
                                crate::session::provider::events::EventDeliveryError::Empty
                                | crate::session::provider::events::EventDeliveryError::Closed,
                            ) => break,
                            Err(crate::session::provider::events::EventDeliveryError::Execution(
                                failure,
                            )) => {
                                driver.fail_execution(failure);
                                break;
                            }
                            Err(
                                crate::session::provider::events::EventDeliveryError::OwnershipMismatch {
                                    ..
                                },
                            ) => {
                                driver.fail_execution(ExecutionFault::ownership_conflict());
                                break;
                            }
                            Err(
                                error @ (crate::session::provider::events::EventDeliveryError::InvalidTransportData
                                | crate::session::provider::events::EventDeliveryError::Transport(_)
                                | crate::session::provider::events::EventDeliveryError::IncompleteTransfer {
                                    ..
                                }),
                            ) => {
                                driver.fail_with_source("provider event transport data was invalid", error);
                                break;
                            }
                        }
                    }
                    while let Some(outcome) = driver.submissions.try_join_next_with_id() {
                        match outcome {
                            Ok((id, outcome)) => {
                                driver.submission_finished(id);
                                driver.acceptance(outcome);
                            }
                            Err(error) if error.is_cancelled() => {
                                driver.submission_finished(error.id())
                            }
                            Err(error) => {
                                driver.submission_finished(error.id());
                                driver.fail_operation(
                                    ExecutionFault::CompletionUnconfirmed,
                                    forge_provider_api::error::ProviderOperation::TurnStart,
                                    Arc::new(error),
                                );
                            }
                        }
                    }
                    // Native collection resolves retained submission tasks before their owner can judge missing proof.
                    if driver.pending_delivery.is_empty()
                        && driver.submissions.is_empty()
                        && driver.state.active_scope().is_some()
                    {
                        driver.fail_execution(ExecutionFault::CompletionUnconfirmed);
                    }
                }
                let retirement_collected = !driver.provider.session_lost()
                    && driver.retiring.is_some()
                    && driver.pending_delivery.is_empty()
                    && driver.submissions.is_empty()
                    && driver.invocations.values().all(|invocation| {
                        invocation.pending_controls == 0
                            && (!(matches!(invocation.terminal, Some(Ok(_)))
                                || driver.state.not_started(&invocation.scope))
                                || matches!(invocation.host_collection, HostCollection::Settled))
                    });
                if (driver.failed || retirement_collected) && driver.cleanup.is_empty() {
                    break;
                }
            }
            let forced = driver_stop.is_cancelled();
            if forced {
                for invocation in driver.invocations.values_mut() {
                    if let Some(reply) = invocation.reply.take() {
                        let _ = reply.send(Err(ProviderError::Cancelled));
                    }
                }
            }
            if !forced
                && !binding_lost
                && !driver.failed
                && driver.retiring.is_none()
                && (!driver.invocations.is_empty() || driver.state.active_scope().is_some())
            {
                driver.fail_execution(ExecutionFault::EventStreamClosed);
            }
            driver.submissions.abort_all();
            while let Some(result) = driver.submissions.join_next_with_id().await {
                match result {
                    Ok((id, _)) => driver.submission_finished(id),
                    Err(error) => {
                        driver.submission_finished(error.id());
                        if !error.is_cancelled() {
                            driver.retain_collection_failure(
                                forge_provider_api::error::ProviderOperation::TurnStart,
                                Arc::new(error),
                            );
                        }
                    }
                }
            }
            while let Some(result) = driver.cleanup.join_next().await {
                driver.cleanup_finished(Some(result));
            }
            let delivery = driver.delivery.take();
            if let Some(delivery) = delivery {
                while let Some(retained) = driver.pending_delivery.pop_front() {
                    if let Err(error) = delivery.send(retained).await {
                        error.0.fail(ExecutionFault::EventStreamClosed);
                        driver.retain_collection_failure(
                            forge_provider_api::ProviderOperation::TurnStart,
                            Arc::new(ProviderError::Execution(ExecutionFault::EventStreamClosed)),
                        );
                    }
                }
                drop(delivery);
            }
            while let Some(result) = driver.deliveries.join_next().await {
                match result {
                    Ok(Ok(())) => {}
                    Ok(Err(ProviderError::Cancelled | ProviderError::MutationUnconfirmed))
                        if forced => {}
                    Ok(Err(ProviderError::Execution(failure)))
                        if forced
                            && matches!(
                                failure.kind(),
                                forge_provider_api::lifecycle::ExecutionFaultKind::TransportDisconnected
                                    | forge_provider_api::lifecycle::ExecutionFaultKind::EventStreamClosed
                                    | forge_provider_api::lifecycle::ExecutionFaultKind::CompletionUnconfirmed
                            ) => {}
                    Ok(Err(error)) => driver.retain_collection_failure(
                        forge_provider_api::error::ProviderOperation::TurnStart,
                        Arc::new(error),
                    ),
                    Err(error) => driver.retain_collection_failure(
                        forge_provider_api::error::ProviderOperation::TurnStart,
                        Arc::new(error),
                    ),
                }
            }
            // A cancellation collection that finished after the loop stopped has queued its
            // result behind the closed driver. Answer its waiter with that typed result instead
            // of dropping the reply, which would surface as a lost-reply protocol error.
            receive.close();
            while let Ok(command) = receive.try_recv() {
                match command {
                    Command::CancellationFinished { result, reply, .. } => {
                        reply.complete_with_withdrawal(result);
                    }
                    Command::Execute { reply, .. } if binding_lost => {
                        let _ = reply.send(Err(ProviderError::NotConsumed));
                    }
                    _ => {}
                }
            }
            if binding_lost || driver.failed {
                driver.idle.close();
            } else {
                driver
                    .idle
                    .close_collected(driver.retiring.unwrap_or(OwnerCloseReason::Shutdown));
            }
            if let Ok(mut activity) = driver.activity.lock() {
                *activity = None;
            }
            if let Some(report) = driver.cleanup_failure {
                return Err(ProviderError::Cleanup(report));
            }
            if driver.retiring.is_some()
                && let Some(failure) = driver.first_failure
            {
                return Err(ProviderError::Execution(failure));
            }
            Ok(())
        });
        Ok(Self {
            thread_id,
            owner,
            provider,
            commands,
            healthy,
            orderly_shutdown,
            forced_stop,
            stream_stop,
            observer,
            task: tokio::sync::Mutex::new(ExecutionTask::Running(task)),
            activity,
            admitted,
        })
    }

    /// Mark the native stream closure as intentional before shutting its provider down.
    pub(crate) fn begin_orderly_shutdown(&self) {
        self.healthy.store(false, Ordering::Release);
        self.orderly_shutdown.store(true, Ordering::Release);
    }

    /// Forced retirement closes the driver without issuing a native settlement ticket.
    pub(crate) fn forced_stop_requested(&self) -> bool {
        self.forced_stop.is_cancelled()
    }

    /// Revoke the actor before attempting to close its session.
    ///
    /// Announce the stop before dropping the event stream so the relay leaves
    /// session closure to the caller.
    pub(crate) fn begin_forced_stop(&self) {
        self.begin_orderly_shutdown();
        self.stream_stop.announce();
        self.forced_stop.cancel();
    }

    /// Stop accepting work and join the driver after its bounded cleanup and delivery drain.
    pub(crate) async fn close(&self) -> Result<(), ProviderError> {
        self.close_inner(None).await
    }

    /// Collect intentional cancellation only after native termination is positively observed.
    #[cfg(test)]
    pub(crate) async fn close_with_reason(
        &self,
        reason: OwnerCloseReason,
    ) -> Result<(), ProviderError> {
        self.close_inner(Some(reason)).await
    }

    /// Retain the same driver handle when a collection waiter is cancelled.
    async fn close_inner(&self, reason: Option<OwnerCloseReason>) -> Result<(), ProviderError> {
        let mut task = self.task.lock().await;
        if let ExecutionTask::Failed(previous) = &*task {
            let report = collect_failed_execution(
                self.provider.as_ref(),
                &self.owner,
                previous.observation().clone(),
                Some(self.observer.as_ref()),
            )
            .await;
            if !report.collected() {
                let report = Arc::new(report);
                *task = ExecutionTask::Failed(report.clone());
                return Err(ProviderError::Cleanup(report));
            }
            *task = ExecutionTask::Closed;
            return Ok(());
        }
        let handle = match &mut *task {
            ExecutionTask::Running(handle) => handle,
            ExecutionTask::Closed => return Ok(()),
            ExecutionTask::Failed(report) => return Err(ProviderError::Cleanup(report.clone())),
        };
        let _ = self.commands.send(Command::Close(reason)).await;
        let result = handle.await;
        let result = match result {
            Ok(result) => result,
            Err(error) => Err(crate::session::provider::lifecycle_error::classify_source(
                forge_provider_api::error::ProviderOperation::TurnStart,
                &error,
            )),
        };
        match result {
            Ok(()) => {
                *task = ExecutionTask::Closed;
                Ok(())
            }
            Err(ProviderError::Execution(failure)) => {
                // Resources were joined; the original unknown observation still
                // must be consumed before replacement may acquire this owner.
                *task = ExecutionTask::Closed;
                Err(ProviderError::Execution(failure))
            }
            Err(error) => {
                let report = match error {
                    ProviderError::Cleanup(report) => report,
                    error => Arc::new(forge_provider_api::error::ObservationCleanup::new(
                        ExecutionFault::EventStreamClosed,
                        None,
                        None,
                        Some(forge_provider_api::error::CleanupFailure::Failed(Box::new(
                            error,
                        ))),
                    )),
                };
                *task = ExecutionTask::Failed(report.clone());
                Err(ProviderError::Cleanup(report))
            }
        }
    }

    /// Register a control on the original invocation before dispatching its native operation.
    pub(crate) async fn steer(
        &self,
        scope: InvocationScope,
        input: crate::session::provider::SteeringInput,
        publication: Option<Arc<tokio::sync::Notify>>,
    ) -> Result<(), ProviderError> {
        if scope.owner() != self.owner {
            return Err(protocol("steering belongs to another execution owner"));
        }
        let submission = input
            .submission()
            .map(|receipt| SubmissionId::try_from(receipt.id().to_owned()))
            .transpose()
            .map_err(|error| protocol(&error.to_string()))?;
        let (reply, response) = oneshot::channel();
        self.commands
            .send(Command::Steer {
                scope,
                input,
                submission,
                publication,
                reply,
            })
            .await
            .map_err(|_| protocol("execution owner is no longer available"))?;
        response
            .await
            .map_err(|_| protocol("execution owner closed before steering acknowledgment"))?
    }

    /// Admit an attempt and return its native-ready preview without releasing host ownership.
    pub(crate) async fn run_until_ready(
        &self,
        request: ProviderRequest,
        sink: HarnessEventSink,
        store: &Arc<crate::session::provider::submission::SubmissionStore>,
    ) -> Result<NativeReady, ProviderError> {
        self.submit_until_ready(request, sink, store, None, None)
            .await
    }

    /// Preserve the prepared request when revision validation rejects before admission.
    pub(crate) async fn continue_attempt(
        &self,
        ticket: &SettlementTicket,
        mut request: ProviderRequest,
        sink: HarnessEventSink,
        store: &Arc<crate::session::provider::submission::SubmissionStore>,
    ) -> Result<ContinuationAttempt, ProviderError> {
        let supplied = sink.invocation_scope()?;
        if !self.commands.same_channel(&ticket.commands)
            || supplied.owner() != ticket.scope.owner()
            || supplied.exchange_id != ticket.scope.exchange_id
        {
            return Err(protocol(
                "continuation ticket belongs to another invocation or generation",
            ));
        }
        // A successor has a new receipt and scope; the predecessor's handoff cannot authorize it.
        request.dispatch = super::super::DispatchTracker::default();
        let (stale, mut rejected) = oneshot::channel();
        let result = self
            .submit_until_ready(
                request,
                sink,
                store,
                Some((
                    ticket.scope.clone(),
                    ticket.revision,
                    ticket.effects_revision,
                    ticket.nonce,
                )),
                Some(stale),
            )
            .await;
        if let Ok(request) = rejected.try_recv() {
            return Ok(ContinuationAttempt::Stale(Box::new(request)));
        }
        result.map(|ready| ContinuationAttempt::Ready(Box::new(ready)))
    }

    /// Prepare durable input before either initial or same-invocation admission.
    async fn submit_until_ready(
        &self,
        mut request: ProviderRequest,
        sink: HarnessEventSink,
        store: &Arc<crate::session::provider::submission::SubmissionStore>,
        continuation: Option<(InvocationScope, u64, u64, u64)>,
        stale: Option<oneshot::Sender<ProviderRequest>>,
    ) -> Result<NativeReady, ProviderError> {
        let scope = sink.invocation_scope()?.clone();
        if request.owner()? != self.owner || scope.owner() != self.owner {
            return Err(protocol("execution request belongs to another owner"));
        }
        let id = {
            let submission = match request.submission.take() {
                Some(submission) => submission,
                None => store
                    .prepare(&request, self.provider.descriptor().kind.clone())
                    .map_err(|_| protocol("submission preparation failed"))?,
            };
            let id = SubmissionId::try_from(submission.id().to_owned())
                .map_err(|error| protocol(&error.to_string()))?;
            request.submission = Some(submission);
            Some(id)
        };
        let context = request.control_context.get_or_insert_with(|| {
            crate::session::tools::ControlTurnContext::inactive(request.mode)
        });
        if continuation.is_none() {
            context.begin_provider_execution()?;
        }
        let completion = context.clone();
        let (reply, response) = oneshot::channel();
        let waiter = ReadinessWaiter::new();
        self.commands
            .send(Command::Execute {
                request: Box::new(request),
                scope,
                submission: id,
                sink,
                completion: Box::new(completion),
                continuation,
                stale,
                abandoned: waiter.ownership(),
                reply,
            })
            .await
            .map_err(|_| protocol("execution owner is no longer available"))?;
        let result = response
            .await
            .map_err(|_| protocol("execution owner closed before completion"))?;
        waiter.delivered();
        result
    }

    /// Await a fresh preview after a stale settlement token.
    pub(crate) async fn wait_ready(
        &self,
        scope: InvocationScope,
    ) -> Result<NativeReady, ProviderError> {
        let (reply, response) = oneshot::channel();
        let waiter = ReadinessWaiter::new();
        self.commands
            .send(Command::WaitReady {
                scope,
                abandoned: waiter.ownership(),
                reply,
            })
            .await
            .map_err(|_| protocol("execution owner is no longer available"))?;
        let result = response
            .await
            .map_err(|_| protocol("execution owner closed before readiness"))?;
        waiter.delivered();
        result
    }
}

impl Drop for ThreadExecution {
    fn drop(&mut self) {
        if let ExecutionTask::Running(task) = self.task.get_mut() {
            task.abort();
        }
    }
}

impl Driver {
    /// Register the exact prepared input once while retaining only lightweight collected prevention evidence.
    fn reserve_input(
        &mut self,
        scope: InvocationScope,
        reservation: InputReservation,
        origin: ReservationOrigin,
    ) -> Result<(), ProviderError> {
        let invalid = || {
            ProviderError::failure(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderFailureKind::WrongInvocation,
            )
        };
        if scope.owner() != self.owner || self.failed {
            return Err(invalid());
        }
        let record = reservation
            .submission
            .record()
            .map_err(crate::session::provider::submission::journal_failure)?;
        if record.request.owner()? != self.owner || record.attempt_id != reservation.attempt_id {
            return Err(invalid());
        }
        let mut admitted = self
            .admitted
            .lock()
            .map_err(|_| protocol("admitted scope snapshot poisoned"))?;
        if admitted.contains_key(&scope) {
            let reserved = match self.reservations.get(&scope) {
                Some(previous)
                    if previous.submission.receipt_id() == reservation.submission.receipt_id()
                        && previous.attempt_id == reservation.attempt_id =>
                {
                    true
                }
                Some(_) | None => false,
            };
            let prevented = self
                .prevented_invocations
                .get(&scope)
                .is_some_and(|previous| {
                    &previous.submission_id == reservation.submission.receipt_id()
                        && previous.attempt_id == reservation.attempt_id
                });
            return if reserved || prevented {
                Ok(())
            } else {
                Err(invalid())
            };
        }
        match record.delivery {
            crate::session::provider::submission::SendAttemptState::Prepared
            | crate::session::provider::submission::SendAttemptState::Cancelled => {}
            crate::session::provider::submission::SendAttemptState::Sending { .. }
            | crate::session::provider::submission::SendAttemptState::Accepted { .. }
            | crate::session::provider::submission::SendAttemptState::Discarded => {
                return Err(invalid());
            }
        }
        admitted.insert(scope.clone(), Arc::default());
        drop(admitted);
        let publish = match origin {
            ReservationOrigin::PreparedForeground => {
                // An exchange fence stops the attempts the host would schedule for the work it
                // collected. A prepared foreground is a new owner admission that follows that
                // work's settlement, such as a check result continuing an exchange whose turn
                // completed before an interrupt collected it. Retaining the fence would refuse
                // this admission's start as a cancellation that no one requested. While work
                // of the exchange is still live the collection has not finished, so the fence
                // stays and stops this admission as well.
                if !self.exchange_has_live_work(&scope.exchange_id) {
                    self.cancelled_exchanges.remove(&scope.exchange_id);
                }
                true
            }
            ReservationOrigin::Execution => {
                !self.cancelled_exchanges.contains_key(&scope.exchange_id)
                    && !self.cancelled_admissions.contains(&scope)
            }
        };
        if publish {
            self.latest_reservations
                .insert(scope.exchange_id.clone(), scope.clone());
        }
        if matches!(
            record.delivery,
            crate::session::provider::submission::SendAttemptState::Cancelled
        ) {
            self.prevented_invocations.insert(
                scope,
                PreventedInput {
                    submission_id: reservation.submission.receipt_id().clone(),
                    attempt_id: reservation.attempt_id,
                },
            );
        } else {
            self.reservations.insert(scope, reservation);
        }
        Ok(())
    }
    /// Get whether an attempt, reservation, or unfinished invocation of the exchange remains.
    fn exchange_has_live_work(&self, exchange: &crate::session::provider::ExchangeId) -> bool {
        self.attempts
            .keys()
            .chain(self.reservations.keys())
            .any(|scope| scope.exchange_id == *exchange)
            || self.invocations.values().any(|invocation| {
                invocation.scope.exchange_id == *exchange && invocation.terminal.is_none()
            })
    }
    /// Acknowledge task destruction before cancellation collects resources created during preparation.
    fn submission_finished(&mut self, id: tokio::task::Id) {
        if let Some(finished) = self.submission_exits.remove(&id) {
            finished.send_replace(true);
        }
    }
    /// Publish a read-only owner snapshot without transferring transition authority to readers.
    fn publish_activity(&self) {
        if let Ok(mut activity) = self.activity.lock() {
            *activity = (!self.failed && self.retiring.is_none())
                .then(|| {
                    self.state
                        .active_scope()
                        .filter(|scope| {
                            self.invocations
                                .get(&scope.turn_id)
                                .is_some_and(|invocation| {
                                    !matches!(invocation.terminal, Some(Ok(_)))
                                })
                        })
                        .cloned()
                })
                .flatten();
        }
    }
    /// Reduce a binding event before acknowledging its stream position to operation waiters.
    async fn native_event(
        &mut self,
        envelope: crate::session::provider::bridge::ProviderObservation,
    ) {
        let crate::session::provider::bridge::ProviderObservation { event, native } = envelope;
        let event = match event {
            QueueItem::Event(event) => {
                if let HarnessEvent::Native {
                    source,
                    scope,
                    event,
                } = &event
                    && tracing::enabled!(target: "forge::record", tracing::Level::TRACE)
                {
                    let diagnostic = observation_diagnostic(event);
                    tracing::trace!(
                        target: "forge::record",
                        event_name = "adapter.observation",
                        direction = "incoming",
                        provider = self.provider.descriptor().kind.as_str(),
                        session_id = self.owner.session_id().as_str(),
                        exchange_id = scope.invocation().map(|scope| scope.exchange_id.as_str()),
                        binding_id = source.binding_id.as_str(),
                        event_sequence = source.sequence.get(),
                        thread_id = scope.thread_id().as_str(),
                        turn_id = scope.invocation().map(|scope| scope.turn_id.as_str()),
                        item_id = match event.as_ref() {
                            NativeEvent::Item { item_id, .. } => Some(item_id.as_str()),
                            _ => None,
                        },
                        agent_id = match event.as_ref() {
                            NativeEvent::Agent { agent_id, .. } => Some(agent_id.as_str()),
                            _ => None,
                        },
                        message = diagnostic.message,
                        error = diagnostic.error.as_deref(),
                        event = forge_provider_api::events::event_kind(event),
                    );
                }
                event
            }
            QueueItem::HostFileChange {
                binding_id,
                scope,
                change,
            } => {
                if native.is_some()
                    || scope != change.scope
                    || scope.owner().session_id() != self.owner.session_id()
                    || !self
                        .provider
                        .observed_scope(&scope)
                        .is_ok_and(|association| association.binding_id() == &binding_id)
                {
                    self.fail_execution(ExecutionFault::ownership_conflict());
                    return;
                }
                self.idle_observation(QueueItem::HostFileChange {
                    binding_id,
                    scope,
                    change,
                });
                return;
            }
            QueueItem::InputAcceptance {
                scope,
                receipt,
                presentation,
            } => {
                if native.is_some() || scope.owner() != self.owner || !self.state.contains(&scope) {
                    self.fail_execution(ExecutionFault::ownership_conflict());
                    return;
                }
                self.publish_acceptance(scope, receipt, presentation);
                return;
            }
        };
        let scope = event.scope().clone();
        if scope.owner() != self.owner {
            let registered_host = matches!(&event, HarnessEvent::Host { .. })
                && scope
                    .invocation()
                    .is_some_and(|scope| self.provider.observed_scope(scope).is_ok());
            if scope.owner().session_id() != self.owner.session_id()
                || native.is_none() && !registered_host
            {
                self.refuse_native_event(
                    native.as_ref(),
                    ExecutionFault::ownership_conflict(),
                    FailureOrigin::Execution,
                )
                .await;
                return;
            }
        }
        let identity_first = matches!(
           &event,
           HarnessEvent::Native {
               event: boxed_native_event,
               ..
           }
        if matches!(boxed_native_event.as_ref(), NativeEvent::Thread {
                   event: forge_provider_api::ThreadEvent::IdentityResolved(_),
                   ..
               }))
            && native.is_some();
        if identity_first
            && scope
                .invocation()
                .is_some_and(|scope| scope.owner() == self.owner && !self.state.contains(scope))
        {
            self.refuse_native_event(
                native.as_ref(),
                ExecutionFault::ownership_conflict(),
                FailureOrigin::Execution,
            )
            .await;
            return;
        }
        if native.is_some()
            && let Err(failure) = self.validate_native_event(&event)
        {
            self.refuse_native_event(native.as_ref(), failure, FailureOrigin::Execution)
                .await;
            return;
        }
        if let Some((binding, sequence)) = &native {
            let HarnessEvent::Native { source, .. } = &event else {
                self.refuse_native_event(
                    native.as_ref(),
                    ExecutionFault::InvalidRequiredEvent,
                    FailureOrigin::Execution,
                )
                .await;
                return;
            };
            if &source.binding_id != binding || source.sequence != *sequence {
                self.refuse_native_event(
                    native.as_ref(),
                    ExecutionFault::ownership_conflict(),
                    FailureOrigin::Execution,
                )
                .await;
                return;
            }
        }
        // Identity reducers consult consumed binding metadata; publish only after that metadata advances.
        // Native terminal and settlement events retain their reducer-before-watermark ordering.
        let after_consumption = if identity_first {
            Some(event)
        } else {
            self.event(event);
            None
        };
        if let Some((binding, sequence)) = native
            && let Err(error) = self.provider.event_consumed(&binding, sequence).await
        {
            self.fail_execution_with_origin(
                ExecutionFault::InvalidRequiredEvent,
                FailureOrigin::Error(error),
            );
            return;
        }
        if let Some(event) = after_consumption
            && !self.failed
        {
            self.event(event);
        }
    }

    /// Validate lifecycle ownership before durable consumption or publication.
    fn validate_native_event(&self, event: &HarnessEvent) -> Result<(), ExecutionFault> {
        let HarnessEvent::Native { scope, event, .. } = event else {
            return Ok(());
        };
        let event = event.as_ref();
        let Some(scope) = scope.invocation() else {
            return Ok(());
        };
        if scope.owner() != self.owner {
            return Ok(());
        }
        if !self.state.contains(scope) {
            return Err(ExecutionFault::ownership_conflict());
        }
        let NativeEvent::Turn {
            thread_id,
            turn_id,
            event,
        } = event
        else {
            return Ok(());
        };
        match event {
            TurnEvent::Started(_) => self.state.validate_turn(scope, thread_id, turn_id, None),
            TurnEvent::Completed(completed) => {
                self.state
                    .validate_turn(scope, thread_id, turn_id, Some(completed))
            }
            TurnEvent::Error { .. }
            | TurnEvent::ModelResolved(_)
            | TurnEvent::Status(_)
            | TurnEvent::Usage(_)
            | TurnEvent::InstructionRead(_)
            | TurnEvent::TodosChanged => {
                let expected_turn_id = scope.turn_id().map_err(|error| {
                    ExecutionFault::ownership_conflict()
                        .with_cause("native event scope has an invalid turn identity", error)
                })?;
                if &scope.owner().thread_id() != thread_id || &expected_turn_id != turn_id {
                    return Err(ExecutionFault::ownership_conflict());
                }
                Ok(())
            }
        }
        .map_err(|error| {
            ExecutionFault::InvalidRequiredEvent
                .with_cause("native turn event validation failed", error)
        })
    }
    /// Preserve a failed owned task while keeping the first observation cause immutable.
    fn retain_collection_failure(
        &mut self,
        operation: forge_provider_api::error::ProviderOperation,
        source: Arc<dyn std::error::Error + Send + Sync>,
    ) {
        let next = classified_with_source(operation, source);
        let failure = self
            .first_failure
            .get_or_insert(ExecutionFault::CompletionUnconfirmed)
            .clone();
        let report = self.cleanup_failure.get_or_insert_with(|| {
            Arc::new(forge_provider_api::error::ObservationCleanup::new(
                failure.clone(),
                None,
                None,
                None,
            ))
        });
        Arc::make_mut(report).record_collection_failure(
            forge_provider_api::error::CleanupFailure::Failed(Box::new(next)),
        );
        for pending in self.pending_cleanup_failures.drain(..) {
            Arc::make_mut(report).record_collection_failure(
                forge_provider_api::error::CleanupFailure::Failed(Box::new(pending)),
            );
        }
        self.failed = true;
        self.idle.fail(failure);
    }
    /// Retain a task or delivery failure as the origin of sticky observation loss.
    fn fail_operation(
        &mut self,
        failure: ExecutionFault,
        operation: forge_provider_api::error::ProviderOperation,
        source: Arc<dyn std::error::Error + Send + Sync>,
    ) {
        let classified = classified_with_source(operation, source);
        self.fail_execution_with_origin(failure, FailureOrigin::Error(classified));
    }
    /// Own deliberate cancellation while preserving independently observed terminal evidence.
    fn begin_retirement(&mut self, reason: OwnerCloseReason) {
        if self.retiring.is_some() || self.failed {
            return;
        }
        self.retiring = Some(reason);
        self.healthy.store(false, Ordering::Release);
        let provider = self.provider.clone();
        let owner = self.owner.clone();
        let observer = self.idle.clone();
        self.cleanup.spawn(async move {
            use forge_provider_api::error::{CleanupFailure, ObservationCleanup};
            let collection = provider
                .session_close_owner(&owner)
                .await
                .and_then(|binding| {
                    if let Some(binding) = binding {
                        observer.record_retired_binding(binding)?;
                    }
                    Ok(())
                });
            let classify = |result: Result<(), ProviderError>| match result {
                Ok(()) => None,
                Err(error) => Some(CleanupFailure::Failed(Box::new(error))),
            };
            ObservationCleanup::new(
                ExecutionFault::CompletionUnconfirmed,
                None,
                None,
                classify(collection),
            )
            .with_origin(ProviderError::Cancelled)
        });
    }
    fn command(&mut self, command: Command) {
        match command {
            Command::Close(_) => unreachable!("close is handled by the driver loop"),
            Command::ReserveInvocation { scope, reservation } => {
                if let Err(error) =
                    self.reserve_input(scope, reservation, ReservationOrigin::PreparedForeground)
                {
                    self.fail_execution_with_origin(
                        ExecutionFault::ownership_conflict(),
                        FailureOrigin::Error(error),
                    );
                }
            }
            Command::ResumeExchange { collection, reply } => {
                let scope = collection.scope.clone();
                let admitted = match self.admitted.lock() {
                    Ok(admitted) => admitted.contains_key(&scope),
                    Err(_) => {
                        let _ = reply.send(Err(protocol("admitted scope snapshot poisoned")
                            .with_source(crate::session::provider::bridge::LockPoisoned(
                                "admitted scope snapshot",
                            ))));
                        return;
                    }
                };
                let collected = |invocation: &Invocation| {
                    invocation.pending_controls == 0
                        && invocation.terminal.is_some()
                        && (matches!(invocation.terminal, Some(Ok(_)))
                            || self.state.not_started(&invocation.scope))
                        && matches!(invocation.host_collection, HostCollection::Settled)
                };
                let prior = self
                    .invocations
                    .get(&scope.turn_id)
                    .or_else(|| self.committed_invocations.get(&scope.turn_id))
                    .filter(|invocation| invocation.scope == scope);
                let previous_collected =
                    prior.is_some_and(collected) || self.prevented_invocations.contains_key(&scope);
                let all_collected = self
                    .invocations
                    .values()
                    .filter(|invocation| invocation.scope.exchange_id == scope.exchange_id)
                    .all(collected);
                let current_fence = self
                    .cancelled_exchanges
                    .get(&scope.exchange_id)
                    .is_some_and(|fence| {
                        fence.scope == scope
                            && fence.fence_id == collection.fence_id
                            && self.commands.same_channel(&collection.commands)
                    });
                let latest = self.latest_reservations.get(&scope.exchange_id) == Some(&scope);
                if self.failed
                    || scope.owner() != self.owner
                    || !admitted
                    || !previous_collected
                    || !current_fence
                    || !latest
                {
                    let _ = reply.send(Err(ProviderError::failure(
                        forge_provider_api::ProviderOperation::ThreadConfigure,
                        forge_provider_api::ProviderFailureKind::WrongInvocation,
                    )));
                    return;
                }
                if self.state.active_scope().is_some() || !all_collected {
                    let _ = reply.send(Err(ProviderError::failure(
                        forge_provider_api::ProviderOperation::ThreadConfigure,
                        forge_provider_api::ProviderFailureKind::ExecutionActive,
                    )));
                    return;
                }
                self.cancelled_exchanges.remove(&scope.exchange_id);
                let _ = reply.send(Ok(()));
            }
            Command::CancelExchange {
                scope,
                input,
                progress,
                reply,
            } => {
                let registered = self
                    .admitted
                    .lock()
                    .is_ok_and(|admitted| admitted.contains_key(&scope));
                let fence = if registered {
                    self.latest_reservations
                        .get(&scope.exchange_id)
                        .cloned()
                        .unwrap_or_else(|| scope.clone())
                } else {
                    scope.clone()
                };
                let collection = ExchangeCollection {
                    scope: fence.clone(),
                    withdrawn: None,
                    fence_id: forge_provider_api::OperationId::new(
                        uuid::Uuid::new_v4().to_string(),
                    )
                    .expect("generated exchange fence identity is nonempty"),
                    commands: self.commands.clone(),
                };
                self.cancelled_exchanges
                    .insert(scope.exchange_id.clone(), collection.clone());
                let target = self
                    .state
                    .active_scope()
                    .filter(|active| {
                        active.owner() == scope.owner() && active.exchange_id == scope.exchange_id
                    })
                    .cloned()
                    .unwrap_or(fence);
                self.command(Command::Cancel {
                    scope: target,
                    input,
                    reply: CancellationReply {
                        collection,
                        progress,
                        reply,
                    },
                });
            }
            Command::AbandonExchange {
                exchange,
                admitted,
                reply,
            } => {
                if self.failed {
                    let _ = admitted.send(Err(protocol("abandoned exchange has no live owner")));
                    return;
                }
                // A send the provider has not accepted is abandoned like any other. The Stop
                // interrupts it natively, and the attempt's cancellation withdraws the send or
                // interrupts the turn it started.
                let _ = admitted.send(Ok(()));
                self.abandoned_exchanges
                    .insert(exchange.clone(), Some(reply));
                let invocations: Vec<_> = self
                    .invocations
                    .values()
                    .filter(|invocation| invocation.scope.exchange_id == exchange)
                    .map(|invocation| invocation.scope.turn_id.clone())
                    .collect();
                for invocation in &invocations {
                    self.settle(invocation);
                }
                self.answer_abandoned(&exchange);
            }
            Command::HostEffectsCollected {
                scope,
                operation_id,
                result,
            } => {
                let Some(invocation) =
                    self.invocations
                        .get_mut(&scope.turn_id)
                        .filter(|invocation| {
                            invocation.scope == scope
                                && matches!(invocation.host_collection, HostCollection::Collecting)
                        })
                else {
                    return;
                };
                match result {
                    Ok(()) => invocation.host_collection = HostCollection::Settled,
                    Err(error) => {
                        tracing::warn!(?operation_id, %error, "host effect collection failed");
                        let error = if self.provider.session_lost() {
                            error.with_source(super::HostEffectsUnconfirmed)
                        } else {
                            error
                        };
                        self.fail_execution_with_origin(
                            ExecutionFault::CompletionUnconfirmed,
                            FailureOrigin::Error(error),
                        );
                        return;
                    }
                }
                self.settle(&scope.turn_id);
            }
            Command::Cancel {
                scope,
                input,
                mut reply,
            } => {
                if self.failed || scope.owner() != self.owner {
                    reply.complete(Err(protocol("cancellation has no live owner")));
                    return;
                }
                if self
                    .invocations
                    .get(&scope.turn_id)
                    .or_else(|| self.committed_invocations.get(&scope.turn_id))
                    .is_some_and(|invocation| {
                        invocation.scope == scope
                            && matches!(invocation.terminal, Some(Ok(_)))
                            && matches!(invocation.host_collection, HostCollection::Settled)
                    })
                {
                    reply.complete(Ok(()));
                    return;
                }
                let Some(attempt) = self.attempts.get(&scope) else {
                    if let Some(reservation) = self.reservations.remove(&scope) {
                        match reservation
                            .submission
                            .retire_prepared_attempt(&reservation.attempt_id)
                        {
                            Ok(crate::session::provider::submission::SubmissionRetirement::Cancelled) => {
                                self.prevented_invocations.insert(
                                    scope,
                                    PreventedInput {
                                        submission_id: reservation.submission.receipt_id().clone(),
                                        attempt_id: reservation.attempt_id,
                                    },
                                );
                                reply.complete(Ok(()));
                            }
                            Ok(
                                crate::session::provider::submission::SubmissionRetirement::Sending
                                | crate::session::provider::submission::SubmissionRetirement::Accepted,
                            ) => {
                                self.reservations.insert(scope, reservation);
                                reply.complete(Err(ProviderError::MutationUnconfirmed));
                            }
                            Err(error) => {
                                self.reservations.insert(scope, reservation);
                                reply.complete(Err(error));
                            }
                        }
                        return;
                    }
                    self.cancelled_admissions.insert(scope);
                    reply.complete(Ok(()));
                    return;
                };
                let retirement = match attempt
                    .submission
                    .retire_prepared_attempt(&attempt.attempt_id)
                {
                    Ok(retirement) => retirement,
                    Err(error) => {
                        reply.complete(Err(error));
                        return;
                    }
                };
                let provider = self.provider.clone();
                let progress = reply.progress.take();
                let mut dispatch = attempt.dispatch.clone();
                let mut finished = attempt.finished.clone();
                let kind = match retirement {
                    crate::session::provider::submission::SubmissionRetirement::Cancelled => {
                        attempt.task.abort();
                        CancellationKind::Prevented(PreventedInput {
                            submission_id: attempt.submission.receipt_id().clone(),
                            attempt_id: attempt.attempt_id.clone(),
                        })
                    }
                    crate::session::provider::submission::SubmissionRetirement::Sending
                    | crate::session::provider::submission::SubmissionRetirement::Accepted => {
                        CancellationKind::Native
                    }
                };
                let commands = self.commands.clone();
                self.deliveries.spawn(async move {
                    let result = match &kind {
                        CancellationKind::Prevented(_) => {
                            let stopped = finished.wait_for(|finished| *finished).await.map(drop);
                            match stopped {
                                Ok(()) => provider
                                    .cancel_prepared_invocation(&scope, retirement, progress)
                                    .await
                                    .map(|()| None),
                                Err(error) => Err(protocol(
                                    "prevented submission lost task collection evidence",
                                )
                                .with_source(error)),
                            }
                        }
                        CancellationKind::Native => match dispatch.wait().await {
                            Ok(confirmation) if confirmation.scope() == &scope => provider
                                .collect_invocation_with_input(scope.clone(), input, progress)
                                .await
                                .map(|receipt| receipt.withdrawn),
                            Ok(_) => Err(protocol("cancellation dispatch identity changed")),
                            Err(error) => {
                                Err(ProviderError::MutationUnconfirmed.with_source(error))
                            }
                        },
                    };
                    let _ = commands
                        .send(Command::CancellationFinished {
                            scope,
                            outcome: kind,
                            result,
                            reply,
                        })
                        .await;
                    Ok(())
                });
            }
            Command::CancellationFinished {
                scope,
                outcome,
                result,
                reply,
            } => {
                if result.is_ok() && matches!(outcome, CancellationKind::Native) {
                    match self.state.cancel_unstarted(&scope) {
                        Ok(true) => {
                            if let Some(invocation) = self.invocations.get_mut(&scope.turn_id) {
                                invocation.terminal = Some(Err(ProviderError::Cancelled));
                            }
                            self.begin_host_collection(&scope);
                            self.settle(&scope.turn_id);
                        }
                        Ok(false) => {}
                        Err(error) => {
                            self.fail_execution(
                                ExecutionFault::ownership_conflict().with_cause(
                                    "execution state rejected native cancellation",
                                    error,
                                ),
                            );
                        }
                    }
                }
                if let CancellationKind::Prevented(prevented) = outcome
                    && result.is_ok()
                {
                    // Completion can remove the attempt while collection awaits its worker.
                    // The successful collection result owns the proof needed for replacement.
                    self.prevented_invocations.insert(scope.clone(), prevented);
                    if let Some(attempt) = self.attempts.get(&scope)
                        && self
                            .state
                            .delivery(
                                &scope,
                                attempt.submission.receipt_id(),
                                DeliveryState::NotConsumed,
                            )
                            .is_err()
                    {
                        reply.complete(Err(protocol(
                            "prevented cancellation conflicts with delivery",
                        )));
                        return;
                    }
                    if let Some(invocation) = self
                        .invocations
                        .get_mut(&scope.turn_id)
                        .filter(|invocation| invocation.scope == scope)
                    {
                        invocation.terminal = Some(Err(ProviderError::Cancelled));
                    }
                    self.begin_host_collection(&scope);
                    self.settle(&scope.turn_id);
                }
                reply.complete_with_withdrawal(result);
            }
            Command::Steer {
                scope,
                input,
                submission,
                publication,
                reply,
            } => {
                if self.failed
                    || self.state.active_scope() != Some(&scope)
                    || self
                        .invocations
                        .get(&scope.turn_id)
                        .is_none_or(|invocation| matches!(invocation.terminal, Some(Ok(_))))
                {
                    let _ = reply.send(Err(not_admitted()));
                    return;
                }
                let mut reply = Some(reply);
                let admitted = (|| -> Result<(), ProviderError> {
                    let invocation = self
                        .invocations
                        .get_mut(&scope.turn_id)
                        .ok_or_else(|| protocol("steering has no retained host authority"))?;
                    let revision = invocation
                        .revision
                        .checked_add(1)
                        .ok_or_else(|| protocol("settlement revision exhausted"))?;
                    let pending = invocation
                        .pending_controls
                        .checked_add(1)
                        .ok_or_else(|| protocol("pending control count exhausted"))?;
                    let receipt = input.submission();
                    let target = if let Some(id) = &submission {
                        let receipt = receipt
                            .as_ref()
                            .ok_or_else(|| protocol("steering has no journal attempt"))?;
                        let attempt = receipt
                            .record()
                            .map_err(crate::session::provider::submission::journal_failure)?
                            .attempt_id;
                        self.state
                            .admit(scope.clone(), id.clone(), attempt.clone())?;
                        Some((receipt.clone(), attempt, scope.clone()))
                    } else {
                        None
                    };
                    invocation.pending_controls = pending;
                    invocation.revision = revision;
                    let provider = self.provider.clone();
                    let reply = reply
                        .take()
                        .expect("control reply is present before dispatch");
                    self.submissions.spawn(async move {
                        let result = async {
                            if let Some((receipt, attempt, scope)) = target {
                                receipt
                                    .persist(move |receipt| {
                                        receipt.bind_steering_scope(attempt, scope)
                                    })
                                    .await
                                    .map_err(crate::session::provider::submission::journal_failure)
                                    .map_err(|error| {
                                        ProviderError::PreparationFailed(Box::new(error))
                                    })?;
                            }
                            provider
                                .turn_steer(&scope.owner(), scope.clone(), input, publication)
                                .await
                        }
                        .await;
                        SubmissionOutcome {
                            scope,
                            submission,
                            receipt,
                            not_started: None,
                            control_reply: Some(reply),
                            result,
                        }
                    });
                    Ok(())
                })();
                if let Err(error) = admitted
                    && let Some(reply) = reply
                {
                    let _ = reply.send(Err(ProviderError::PreparationFailed(Box::new(error))));
                }
            }
            Command::Execute {
                request,
                scope,
                submission,
                sink,
                completion,
                continuation,
                stale,
                abandoned,
                reply,
            } => {
                let mut request = *request;
                let completion = *completion;
                if self.provider.session_lost() {
                    let _ = reply.send(Err(ProviderError::NotConsumed));
                    return;
                }
                if self.failed {
                    let _ = reply.send(Err(protocol("execution owner is unavailable")));
                    return;
                }
                if !self.healthy.load(Ordering::Acquire) {
                    let _ = reply.send(Err(ProviderError::Cancelled));
                    return;
                }
                let Some(receipt) = request.submission.as_ref() else {
                    let _ = reply.send(Err(protocol("execution has no journal authority")));
                    return;
                };
                let record = match receipt.record() {
                    Ok(record) => record,
                    Err(error) => {
                        let _ = reply.send(Err(
                            crate::session::provider::submission::journal_failure(error),
                        ));
                        return;
                    }
                };
                let (scope, sink) =
                    if let Some((previous_scope, revision, effects_revision, nonce)) =
                        continuation.as_ref()
                    {
                        let Some(predecessor) = self
                            .invocations
                            .get(&previous_scope.turn_id)
                            .filter(|invocation| invocation.scope == *previous_scope)
                        else {
                            let _ = reply.send(Err(protocol(
                                "continuation invocation is no longer retained",
                            )));
                            return;
                        };
                        let effects_current = predecessor
                            .completion
                            .provider_completion
                            .preview()
                            .map(|preview| preview.revision == *effects_revision);
                        if scope.owner() != previous_scope.owner()
                            || scope.exchange_id != previous_scope.exchange_id
                            || predecessor.revision != *revision
                            || predecessor.ticket_nonce != *nonce
                            || !predecessor.ticket_outstanding
                            || predecessor.pending_controls != 0
                            || predecessor.reply.is_some()
                            || !matches!(
                                self.state.readiness(previous_scope),
                                Ok(ExecutionReadiness::Complete)
                            )
                            || !matches!(effects_current, Ok(true))
                        {
                            if let Some(stale) = stale {
                                let _ = stale.send(request);
                            }
                            let _ = reply
                                .send(Err(protocol("continuation settlement ticket is stale")));
                            return;
                        }
                        if self.cancelled_exchanges.contains_key(&scope.exchange_id) {
                            let _ = reply.send(Err(ProviderError::Cancelled));
                            return;
                        }
                        let next = match crate::history::SqliteStore::admit_provider_successor(
                            self.trace.root(),
                            request.clone(),
                            self.provider.descriptor().kind.to_string(),
                            scope.exchange_id.clone(),
                            crate::session::provider::retry::now_ms(),
                        ) {
                            Ok(scope) => scope,
                            Err(error) => {
                                let _ = reply.send(Err(protocol(&error.to_string())));
                                return;
                            }
                        };
                        match sink.successor_invocation_sink(&next) {
                            Ok(sink) => (next, sink),
                            Err(error) => {
                                let _ = reply.send(Err(error.into()));
                                return;
                            }
                        }
                    } else {
                        (scope, sink)
                    };
                if let Some(prevented) = self.prevented_invocations.get(&scope) {
                    let result = if prevented.submission_id == *receipt.receipt_id()
                        && prevented.attempt_id == record.attempt_id
                    {
                        ProviderError::Cancelled
                    } else {
                        ProviderError::failure(
                            forge_provider_api::ProviderOperation::TurnStart,
                            forge_provider_api::ProviderFailureKind::WrongInvocation,
                        )
                    };
                    let _ = reply.send(Err(result));
                    return;
                }
                if !self.reservations.contains_key(&scope)
                    && let Err(error) = self.reserve_input(
                        scope.clone(),
                        InputReservation {
                            submission: receipt.clone(),
                            attempt_id: record.attempt_id.clone(),
                        },
                        ReservationOrigin::Execution,
                    )
                {
                    let _ = reply.send(Err(error));
                    return;
                }
                if self.prevented_invocations.contains_key(&scope) {
                    let _ = reply.send(Err(ProviderError::Cancelled));
                    return;
                }
                let reservation = self
                    .reservations
                    .remove(&scope)
                    .expect("execution reservation was installed above");
                if reservation.submission.receipt_id() != receipt.receipt_id()
                    || reservation.attempt_id != record.attempt_id
                {
                    let _ = reply.send(Err(ProviderError::failure(
                        forge_provider_api::ProviderOperation::TurnStart,
                        forge_provider_api::ProviderFailureKind::WrongInvocation,
                    )));
                    return;
                }
                let attempt_id = reservation.attempt_id;
                match self.admitted.lock() {
                    Ok(mut admitted) => {
                        let offered = admitted
                            .get_mut(&scope)
                            .expect("execution reservation retains admission evidence");
                        *offered = request.pending_message_ids.clone().into();
                    }
                    Err(_) => {
                        let _ = reply.send(Err(protocol("admitted scope snapshot poisoned")));
                        return;
                    }
                }
                if matches!(
                    record.delivery,
                    crate::session::provider::submission::SendAttemptState::Cancelled
                ) {
                    self.prevented_invocations.insert(
                        scope.clone(),
                        PreventedInput {
                            submission_id: receipt.receipt_id().clone(),
                            attempt_id,
                        },
                    );
                    let _ = reply.send(Err(ProviderError::Cancelled));
                    return;
                }
                if !matches!(
                    record.delivery,
                    crate::session::provider::submission::SendAttemptState::Prepared
                ) {
                    let _ = reply.send(Err(ProviderError::MutationUnconfirmed));
                    return;
                }
                if self.cancelled_admissions.remove(&scope)
                    || self.cancelled_exchanges.contains_key(&scope.exchange_id)
                {
                    match receipt.retire_prepared_attempt(&attempt_id) {
                        Ok(
                            crate::session::provider::submission::SubmissionRetirement::Cancelled,
                        ) => {
                            self.prevented_invocations.insert(
                                scope.clone(),
                                PreventedInput {
                                    submission_id: receipt.receipt_id().clone(),
                                    attempt_id,
                                },
                            );
                        }
                        Ok(
                            crate::session::provider::submission::SubmissionRetirement::Sending
                            | crate::session::provider::submission::SubmissionRetirement::Accepted,
                        ) => {
                            let _ = reply.send(Err(ProviderError::MutationUnconfirmed));
                            return;
                        }
                        Err(error) => {
                            let _ = reply.send(Err(error));
                            return;
                        }
                    }
                    let _ = reply.send(Err(ProviderError::Cancelled));
                    return;
                }
                let is_continuation = continuation.is_some();
                if let Some((previous_scope, _, _, _)) = continuation {
                    let Some(invocation) = self
                        .invocations
                        .get_mut(&previous_scope.turn_id)
                        .filter(|invocation| invocation.scope == previous_scope)
                    else {
                        let _ = reply.send(Err(protocol(
                            "continuation invocation is no longer retained",
                        )));
                        return;
                    };
                    if let Some(submission) = &submission
                        && let Err(error) =
                            self.state
                                .admit(scope.clone(), submission.clone(), attempt_id.clone())
                    {
                        let _ = reply.send(Err(protocol(&error.to_string())));
                        return;
                    }
                    let Some(context) = request.control_context.as_mut() else {
                        let _ = reply.send(Err(protocol("continuation has no control context")));
                        self.fail_all("continuation has no control context");
                        return;
                    };
                    context.provider_completion = invocation.completion.provider_completion.clone();
                    if let Err(error) = context.provider_completion.begin_attempt() {
                        let _ = reply.send(Err(error));
                        self.fail_all("continuation completion slot failed");
                        return;
                    }
                    let completion = context.clone();
                    let previous = self
                        .invocations
                        .remove(&previous_scope.turn_id)
                        .expect("continuation predecessor was validated under the owner");
                    self.attempts.remove(&previous_scope);
                    self.committed_invocations
                        .insert(previous_scope.turn_id.clone(), previous);
                    self.invocations.insert(
                        scope.turn_id.clone(),
                        Invocation {
                            scope: scope.clone(),
                            output: sink,
                            reply: Some(reply),
                            completion,
                            terminal: None,
                            native_metadata: Default::default(),
                            observed_output: false,
                            last_tool: LastTool::default(),
                            host_collection: HostCollection::Pending,
                            publication_failure: None,
                            pending_controls: 0,
                            revision: 0,
                            ticket_outstanding: false,
                            ticket_nonce: 0,
                            abandoned,
                        },
                    );
                } else {
                    if !self.invocations.is_empty() || self.state.active_scope().is_some() {
                        let _ = reply.send(Err(protocol(
                            "execution owner is unavailable or already active",
                        )));
                        return;
                    }
                    if let Some(submission) = &submission
                        && let Err(error) =
                            self.state
                                .admit(scope.clone(), submission.clone(), attempt_id.clone())
                    {
                        let _ = reply.send(Err(protocol(&error.to_string())));
                        return;
                    }
                    self.invocations.insert(
                        scope.turn_id.clone(),
                        Invocation {
                            scope: scope.clone(),
                            output: sink,
                            reply: Some(reply),
                            completion,
                            terminal: None,
                            native_metadata: Default::default(),
                            observed_output: false,
                            last_tool: LastTool::default(),
                            host_collection: HostCollection::Pending,
                            publication_failure: None,
                            pending_controls: 0,
                            revision: 0,
                            ticket_outstanding: false,
                            ticket_nonce: 0,
                            abandoned,
                        },
                    );
                }
                let provider = self.provider.clone();
                let attempt_scope = scope.clone();
                let attempt_submission = request.submission.clone();
                let attempt_dispatch = request.dispatch.observer();
                let (finished, finish_observer) = tokio::sync::watch::channel(false);
                let receipt = attempt_submission.clone();
                let fallback_attempt = attempt_id.clone();
                let task = self.submissions.spawn(async move {
                    let mut result = async {
                        if is_continuation
                            && let Some(receipt) = &receipt
                            && (*receipt.steering_queued().borrow()
                                || receipt
                                    .record()
                                    .map_err(crate::session::provider::submission::journal_failure)?
                                    .has_steering_target())
                        {
                            let fallback_scope = scope.clone();
                            receipt
                                .persist(move |receipt| {
                                    receipt.bind_steering_fallback(fallback_attempt, fallback_scope)
                                })
                                .await
                                .map_err(crate::session::provider::submission::journal_failure)
                                .map_err(|error| {
                                    ProviderError::PreparationFailed(Box::new(error))
                                })?;
                        }
                        provider.turn_start(request, scope.clone()).await
                    }
                    .await;
                    let accepted = receipt
                        .as_ref()
                        .map(|receipt| receipt.record())
                        .transpose()
                        .map(|record| {
                            record.is_some_and(|record| {
                                matches!(
                                    record.delivery,
                                    crate::session::provider::submission::SendAttemptState::Accepted { .. }
                                )
                            })
                        });
                    // Preserve the original operation record while awaiting its retained native disposition.
                    let not_started = if result.is_err() && matches!(accepted, Ok(true)) {
                        match provider.wait_start_result(&scope).await {
                            Ok(()) => {
                                result = Ok(());
                                None
                            }
                            Err(start_error) => match provider.not_started_error(&scope).await {
                                Ok(Some(error)) => Some(error),
                                Ok(None) => {
                                    result = Err(ProviderError::Combined {
                                        primary: Box::new(result.expect_err(
                                            "failed operation retains its recorded error",
                                        )),
                                        secondary: vec![start_error],
                                    });
                                    None
                                }
                                Err(error) => {
                                    result = Err(ProviderError::Combined {
                                        primary: Box::new(result.expect_err(
                                            "failed operation retains its recorded error",
                                        )),
                                        secondary: vec![start_error, error],
                                    });
                                    None
                                }
                            },
                        }
                    } else {
                        None
                    };
                    SubmissionOutcome {
                        scope,
                        submission,
                        receipt,
                        not_started,
                        control_reply: None,
                        result,
                    }
                });
                self.submission_exits.insert(task.id(), finished);
                if let Some(submission) = attempt_submission {
                    self.attempts.insert(
                        attempt_scope,
                        AttemptControl {
                            submission,
                            dispatch: attempt_dispatch,
                            task,
                            finished: finish_observer,
                            attempt_id,
                        },
                    );
                }
            }
            Command::WaitReady {
                scope,
                abandoned,
                reply,
            } => {
                let Some(invocation) = self
                    .invocations
                    .get_mut(&scope.turn_id)
                    .filter(|invocation| invocation.scope == scope)
                else {
                    let _ =
                        reply.send(Err(protocol("settlement invocation is no longer retained")));
                    return;
                };
                if invocation.abandoned.load(Ordering::Acquire) {
                    invocation.reply.take();
                    invocation.ticket_outstanding = false;
                }
                if invocation.reply.is_some() || invocation.ticket_outstanding {
                    let _ = reply.send(Err(protocol("a readiness waiter is already registered")));
                    return;
                }
                invocation.reply = Some(reply);
                invocation.abandoned = abandoned;
                self.settle(&scope.turn_id);
            }
            Command::CommitSettlement {
                scope,
                revision,
                effects_revision,
                nonce,
                reply,
            } => {
                if self.committed_tickets.get(&(scope.turn_id.clone(), nonce)) == Some(&scope) {
                    let _ = reply.send(Ok(()));
                    return;
                }
                let Some(invocation) = self
                    .invocations
                    .get_mut(&scope.turn_id)
                    .filter(|invocation| invocation.scope == scope)
                else {
                    let _ = reply.send(Err(SettlementError::Stale));
                    return;
                };
                if invocation.ticket_nonce != nonce || !invocation.ticket_outstanding {
                    let _ = reply.send(Err(SettlementError::Stale));
                    return;
                }
                if invocation.revision != revision
                    || invocation.pending_controls != 0
                    || invocation.terminal.is_none()
                    || !matches!(
                        self.state.readiness(&scope),
                        Ok(ExecutionReadiness::Complete)
                    )
                {
                    invocation.ticket_outstanding = false;
                    let _ = reply.send(Err(SettlementError::Stale));
                    return;
                }
                match invocation
                    .completion
                    .commit_provider_execution(effects_revision)
                {
                    Ok(true) => {
                        self.attempts.remove(&scope);
                        self.committed_tickets
                            .insert((scope.turn_id.clone(), nonce), scope.clone());
                        if let Some(mut invocation) = self.invocations.remove(&scope.turn_id) {
                            invocation.ticket_outstanding = false;
                            self.committed_invocations
                                .insert(scope.turn_id.clone(), invocation);
                        }
                        let _ = reply.send(Ok(()));
                    }
                    Ok(false) => {
                        invocation.ticket_outstanding = false;
                        let _ = reply.send(Err(SettlementError::Stale));
                    }
                    Err(error) => {
                        let _ = reply.send(Err(SettlementError::Provider(error.clone())));
                        self.fail_with_source("provider settlement failed", error);
                    }
                }
            }
        }
    }

    /// Reduce delivery independently, retaining a terminal candidate until all controls settle.
    fn acceptance(&mut self, outcome: SubmissionOutcome) {
        // Reconcile the operation result against the retained journal receipt.
        let SubmissionOutcome {
            scope,
            submission,
            receipt,
            not_started,
            control_reply,
            mut result,
        } = outcome;
        let receipt_state = match receipt
            .as_ref()
            .map(|receipt| receipt.record().map(|record| record.delivery))
            .transpose()
        {
            Ok(state) => state,
            Err(error) => {
                self.fail_execution_with_origin(
                    ExecutionFault::CompletionUnconfirmed,
                    FailureOrigin::Error(crate::session::provider::submission::journal_failure(
                        error,
                    )),
                );
                return;
            }
        };
        let accepted = matches!(
            receipt_state,
            Some(crate::session::provider::submission::SendAttemptState::Accepted { .. })
        );
        let delivery = match &result {
            Ok(()) => DeliveryState::Accepted,
            Err(_) if accepted => DeliveryState::Accepted,
            Err(ProviderError::NotConsumed | ProviderError::PreparationFailed(_)) => {
                DeliveryState::NotConsumed
            }
            Err(ProviderError::Cancelled)
                if matches!(
                    receipt_state,
                    Some(
                        crate::session::provider::submission::SendAttemptState::Prepared
                            | crate::session::provider::submission::SendAttemptState::Cancelled
                    )
                ) =>
            {
                DeliveryState::NotConsumed
            }
            Err(_) => DeliveryState::Failed,
        };
        let collected_without_start = not_started.is_some();
        if let Some(error) = not_started {
            if control_reply.is_some() || !matches!(self.state.cancel_unstarted(&scope), Ok(true)) {
                self.fail_execution(ExecutionFault::ownership_conflict());
                return;
            }
            result = Err(error);
        }
        // Commit delivery without replacing an independently observed native outcome.
        let Some(invocation) = self.invocations.get_mut(&scope.turn_id) else {
            if control_reply.is_some()
                && let Some(invocation) = self.committed_invocations.get_mut(&scope.turn_id)
            {
                let Some(pending) = invocation.pending_controls.checked_sub(1) else {
                    self.fail_all("idle control accounting underflow");
                    return;
                };
                invocation.pending_controls = pending;
            }
            if let Some(submission) = submission
                && let Err(error) = self.state.delivery(&scope, &submission, delivery)
            {
                self.fail_with_source("provider turn validation failed", error);
            }
            if delivery == DeliveryState::Failed {
                self.fail_execution(ExecutionFault::EventStreamClosed);
            }
            if let Some(reply) = control_reply {
                let _ = reply.send(result);
            }
            return;
        };
        let is_control = control_reply.is_some();
        if is_control {
            invocation.pending_controls -= 1;
        }
        if let Some(submission) = submission
            && let Err(error) = self.state.delivery(&scope, &submission, delivery)
        {
            invocation.terminal = Some(Err(protocol(&error.to_string())));
        }
        if let Some(reply) = control_reply {
            if delivery == DeliveryState::Failed {
                invocation.terminal = result.as_ref().err().cloned().map(Err);
            }
            let _ = reply.send(result);
        } else if let Err(error) = result
            && (!accepted || collected_without_start)
        {
            invocation.terminal = Some(Err(error));
        }
        // Recheck every delivery and collection barrier before releasing the host waiter.
        if collected_without_start {
            self.begin_host_collection(&scope);
        }
        self.settle(&scope.turn_id);
    }

    /// Apply the runner's sole completion and retain all content under its original owner.
    fn event(&mut self, event: HarnessEvent) {
        // Validate original ownership before changing root lifecycle state.
        let event_scope = event.scope().clone();
        if event_scope.owner() != self.owner {
            let registered_host = matches!(&event, HarnessEvent::Host { .. })
                && event_scope
                    .invocation()
                    .is_some_and(|scope| self.provider.observed_scope(scope).is_ok());
            if (matches!(event, HarnessEvent::Native { .. }) || registered_host)
                && event_scope.owner().session_id() == self.owner.session_id()
            {
                self.idle_event(event);
            } else {
                self.fail_execution(ExecutionFault::ownership_conflict());
            }
            return;
        }
        if let HarnessEvent::Native {
            event: boxed_native_event,
            ..
        } = &event
            && let NativeEvent::Provider {
                event: ProviderConnectionEvent::Unavailable(unavailable),
            } = boxed_native_event.as_ref()
        {
            if self.provider.session_lost() {
                self.idle_event(event);
                return;
            }
            let failure = unavailable.cause.as_deref().cloned().unwrap_or_else(|| {
                ProviderError::from_failure(
                    unavailable.failure,
                    Some(unavailable.message.as_str().to_owned()),
                )
            });
            let observation = match failure.primary_cause().outcome() {
                ProviderError::Execution(observation) => observation.clone(),
                _ => ExecutionFault::CompletionUnconfirmed,
            };
            self.idle_event(event);
            self.state.unavailable(observation.clone());
            self.fail_execution_with_origin(observation, FailureOrigin::Error(failure));
            return;
        }
        let Some(scope) = event_scope.invocation().cloned() else {
            self.idle_event(event);
            return;
        };
        if !self.state.contains(&scope) {
            self.fail_execution(ExecutionFault::ownership_conflict());
            return;
        }
        // A native agent's start and finish come from the delegating turn, but its own content
        // carries the child's scope and reaches the session inbox. Both travel the inbox in
        // native order, so the child's content always finds the record its start created.
        if let HarnessEvent::Native {
            event: boxed_native_event,
            ..
        } = &event
            && matches!(boxed_native_event.as_ref(), NativeEvent::Agent { .. })
        {
            self.idle_event(event);
            return;
        }
        let native_turn = match &event {
            HarnessEvent::Native { event, .. } => match event.as_ref() {
                NativeEvent::Turn {
                    thread_id,
                    turn_id,
                    event,
                } => Some((thread_id, turn_id, event)),
                NativeEvent::Provider { .. }
                | NativeEvent::Thread { .. }
                | NativeEvent::Item { .. }
                | NativeEvent::Agent { .. } => None,
            },
            HarnessEvent::Host { .. } => None,
        };
        if !self.invocations.contains_key(&scope.turn_id) {
            if let Some((thread_id, turn_id, turn)) = native_turn {
                match turn {
                    TurnEvent::Started(_) => {
                        self.fail_execution(ExecutionFault::ownership_conflict());
                        return;
                    }
                    TurnEvent::Completed(completed) => {
                        // The original completion already reached its invocation. Check
                        // retained evidence without publishing a second terminal event.
                        if let Err(error) =
                            self.state
                                .validate_turn(&scope, thread_id, turn_id, Some(completed))
                        {
                            self.fail_with_source(
                                "provider terminal replay validation failed",
                                error,
                            );
                        }
                        return;
                    }
                    TurnEvent::Error { .. }
                    | TurnEvent::ModelResolved(_)
                    | TurnEvent::Status(_)
                    | TurnEvent::Usage(_)
                    | TurnEvent::InstructionRead(_)
                    | TurnEvent::TodosChanged => {}
                }
            }
            self.idle_event(event);
            return;
        }
        // Apply only the runner-owned root lifecycle to this invocation.
        if let Some((thread_id, turn_id, turn)) = native_turn {
            let result = match turn {
                TurnEvent::Started(_) => self.state.started(&scope, thread_id, turn_id),
                TurnEvent::Completed(completed) => {
                    self.state
                        .completed(&scope, thread_id, turn_id, completed.clone())
                }
                TurnEvent::Error { .. }
                | TurnEvent::ModelResolved(_)
                | TurnEvent::Status(_)
                | TurnEvent::Usage(_)
                | TurnEvent::InstructionRead(_)
                | TurnEvent::TodosChanged => Ok(()),
            };
            if let Err(error) = result {
                self.fail_with_source("provider delivery state failed", error);
                return;
            }
        }
        let invocation = self
            .invocations
            .get_mut(&scope.turn_id)
            .expect("admitted invocation remains owned by driver");
        let mut begin_collection = false;
        if let Some((_, _, turn)) = native_turn {
            match turn {
                TurnEvent::Started(_) => {
                    invocation.host_collection = HostCollection::Pending;
                }
                TurnEvent::Completed(completed) => {
                    if matches!(&invocation.terminal, Some(Ok(previous)) if previous == completed) {
                        return;
                    }
                    let Some(revision) = invocation.revision.checked_add(1) else {
                        self.fail_all("settlement revision exhausted");
                        return;
                    };
                    invocation.revision = revision;
                    invocation.terminal = Some(Ok(completed.clone()));
                    if matches!(invocation.host_collection, HostCollection::Pending) {
                        invocation.host_collection = HostCollection::Collecting;
                        begin_collection = true;
                    }
                }
                TurnEvent::ModelResolved(model) => {
                    invocation.native_metadata.runtime.model = Some(model.model_id.to_string());
                }
                TurnEvent::InstructionRead(_)
                | TurnEvent::Error { .. }
                | TurnEvent::Status(_)
                | TurnEvent::Usage(_)
                | TurnEvent::TodosChanged => {}
            }
        }
        // Accumulate retry-sensitive evidence while forwarding complete payloads to canonical reducers.
        if let HarnessEvent::Native { event, .. } = &event {
            match event.as_ref() {
                NativeEvent::Item { item_id, event, .. } => {
                    use forge_provider_api::message::{ItemEvent, ItemStart};
                    invocation.observed_output |= has_model_output(event);
                    invocation.last_tool.observe(item_id, event);
                    match event {
                        ItemEvent::Started(
                            ItemStart::CommandExecution(_)
                            | ItemStart::FileChange(_)
                            | ItemStart::ToolCall(_),
                        ) => invocation.native_metadata.evidence.tool_called = true,
                        ItemEvent::Started(
                            ItemStart::UserMessage(_)
                            | ItemStart::AgentMessage(_)
                            | ItemStart::Reasoning(_),
                        )
                        | ItemEvent::Message { .. }
                        | ItemEvent::Completed(_) => {}
                        ItemEvent::Tool {
                            event: forge_provider_api::tool::ToolItemEvent::Changes(changes),
                        } => {
                            invocation.native_metadata.evidence.workspace_changed |=
                                !changes.is_empty();
                        }
                        ItemEvent::Tool { .. } => {}
                    }
                }
                NativeEvent::Thread {
                    event: forge_provider_api::ThreadEvent::IdentityResolved(identity),
                    ..
                } => invocation.native_metadata.provider_session_id = Some(identity.clone()),
                NativeEvent::Thread {
                    event: forge_provider_api::ThreadEvent::ContextUsage(usage),
                    ..
                } => invocation.native_metadata.metrics.context_usage = Some(usage.clone()),
                NativeEvent::Provider { .. }
                | NativeEvent::Thread { .. }
                | NativeEvent::Turn { .. }
                | NativeEvent::Agent { .. } => {}
            }
        }
        let output = invocation.output.clone();
        // Collect host callbacks before allowing the settlement ticket to escape.
        if begin_collection {
            self.spawn_host_collection(&scope);
        }
        if !self.enqueue(Delivery::Event {
            sink: output,
            event: Box::new(QueueItem::Event(event)),
            fallback: self.idle.clone(),
        }) {
            self.fail_execution(ExecutionFault::EventStreamClosed);
            return;
        }
        self.settle(&scope.turn_id);
    }

    /// Start host collection once for a proven native end or collected no-start operation.
    fn begin_host_collection(&mut self, scope: &InvocationScope) {
        let Some(invocation) = self.invocations.get_mut(&scope.turn_id) else {
            return;
        };
        if !matches!(invocation.host_collection, HostCollection::Pending) {
            return;
        }
        invocation.host_collection = HostCollection::Collecting;
        self.spawn_host_collection(scope);
    }

    /// Retain callback endpoint and relay collection in the existing delivery worker set.
    fn spawn_host_collection(&mut self, scope: &InvocationScope) {
        let operation_id = forge_provider_api::OperationId::new(uuid::Uuid::new_v4().to_string())
            .expect("generated collection identity is nonempty");
        let provider = self.provider.clone();
        let commands = self.commands.clone();
        let scope = scope.clone();
        self.deliveries.spawn(async move {
            let result = provider.collect_host_effects(&scope).await;
            let _ = commands
                .send(Command::HostEffectsCollected {
                    scope,
                    operation_id,
                    result,
                })
                .await;
            Ok(())
        });
    }

    /// Deliver acceptance to the same original owner as its input's provider operation.
    fn publish_acceptance(
        &mut self,
        scope: InvocationScope,
        receipt: Arc<crate::session::provider::submission::Submission>,
        presentation: InputPresentation,
    ) {
        let record = match receipt.record() {
            Ok(record) => record,
            Err(error) => {
                self.fail_execution_with_origin(
                    ExecutionFault::CompletionUnconfirmed,
                    FailureOrigin::Error(crate::session::provider::submission::journal_failure(
                        error,
                    )),
                );
                return;
            }
        };
        let request_owner = match record.request.owner() {
            Ok(owner) => owner,
            Err(error) => {
                self.fail_execution(
                    ExecutionFault::ownership_conflict()
                        .with_cause("accepted input has an invalid owner identity", error),
                );
                return;
            }
        };
        if !matches!(
            record.delivery,
            crate::session::provider::submission::SendAttemptState::Accepted { .. }
        ) || request_owner != scope.owner()
        {
            self.fail_execution(ExecutionFault::ownership_conflict());
            return;
        }
        if let Err(error) =
            self.state
                .validate_acceptance(&scope, receipt.receipt_id(), &record.attempt_id)
        {
            self.fail_execution(
                ExecutionFault::ownership_conflict()
                    .with_cause("accepted input failed execution-state validation", error),
            );
            return;
        }
        let observation = QueueItem::InputAcceptance {
            scope: scope.clone(),
            receipt,
            presentation,
        };
        if let Some(invocation) = self.invocations.get(&scope.turn_id) {
            let sink = invocation.output.clone();
            if !self.enqueue(Delivery::Event {
                sink,
                event: Box::new(observation),
                fallback: self.idle.clone(),
            }) {
                self.fail_execution(ExecutionFault::EventStreamClosed);
            }
            return;
        }
        self.idle_observation(observation);
    }

    /// Retain initialization and late output under the owner-wide observer.
    fn idle_event(&mut self, event: HarnessEvent) {
        self.idle_observation(QueueItem::Event(event));
    }

    /// Preserve acceptance and activity ordering when foreground delivery has retired.
    fn idle_observation(&mut self, observation: QueueItem) {
        if !self.enqueue(Delivery::Inbox {
            inbox: self.idle.clone(),
            event: observation,
        }) {
            self.fail_execution(ExecutionFault::EventStreamClosed);
        }
    }

    /// Retain ordered publication while selecting capacity alongside owner control commands.
    fn enqueue(&mut self, delivery: Delivery) -> bool {
        if matches!(&delivery, Delivery::Complete { reply, .. } if reply.is_closed()) {
            return true;
        }
        let Some(sender) = self.delivery.as_ref() else {
            delivery.fail(ExecutionFault::EventStreamClosed);
            return false;
        };
        let delivery = if self.pending_delivery.is_empty() {
            match sender.try_send(delivery) {
                Ok(()) => return true,
                Err(mpsc::error::TrySendError::Full(delivery)) => delivery,
                Err(mpsc::error::TrySendError::Closed(delivery)) => {
                    delivery.fail(ExecutionFault::EventStreamClosed);
                    return false;
                }
            }
        } else {
            delivery
        };
        if self.pending_delivery.len() < forge_protocol::MAX_PENDING_FRAMES {
            self.pending_delivery.push_back(delivery);
            return true;
        }
        delivery.fail(ExecutionFault::EventStreamOverflow);
        false
    }

    /// Answer the owner once a stopped exchange owns no invocation.
    fn answer_abandoned(&mut self, exchange: &crate::session::provider::ExchangeId) {
        if self
            .invocations
            .values()
            .any(|invocation| &invocation.scope.exchange_id == exchange)
        {
            return;
        }
        if let Some(reply) = self
            .abandoned_exchanges
            .get_mut(exchange)
            .and_then(Option::take)
        {
            let _ = reply.send(Ok(()));
        }
    }

    fn settle(&mut self, id: &TurnId) {
        let Some(invocation) = self.invocations.get(id) else {
            return;
        };
        if invocation.terminal.is_none() || invocation.pending_controls > 0 {
            return;
        }
        let ready = self.state.readiness(&invocation.scope);
        if matches!(ready, Ok(ExecutionReadiness::Waiting)) {
            return;
        }
        let origin = match &ready {
            Ok(ExecutionReadiness::InputFailed) => invocation
                .terminal
                .as_ref()
                .and_then(|result| result.as_ref().err())
                .cloned()
                .map_or(FailureOrigin::Execution, FailureOrigin::Error),
            _ => FailureOrigin::Execution,
        };
        let failure = match ready {
            Ok(ExecutionReadiness::Waiting) => return,
            Ok(ExecutionReadiness::Complete) => None,
            Ok(ExecutionReadiness::ExecutionFailed(failure)) => Some(failure),
            Ok(ExecutionReadiness::InputFailed) => Some(ExecutionFault::CompletionUnconfirmed),
            Err(error) => Some(
                ExecutionFault::InvalidRequiredEvent
                    .with_cause("execution readiness failed", error),
            ),
        };
        if let Some(failure) = failure {
            if let Some(reply) = self
                .abandoned_exchanges
                .get_mut(&invocation.scope.exchange_id)
            {
                // Stop joins the foreground waiter before replacing the binding. Answer both
                // waiters while retaining the invocation for the old generation's cleanup.
                let error = match origin {
                    FailureOrigin::Execution => ProviderError::Execution(failure),
                    FailureOrigin::Error(error) => error,
                };
                if let Some(reply) = reply.take() {
                    let _ = reply.send(Err(error.clone()));
                }
                if let Some(waiter) = self
                    .invocations
                    .get_mut(id)
                    .and_then(|turn| turn.reply.take())
                {
                    let _ = waiter.send(Err(error));
                }
                return;
            }
            self.fail_execution_with_origin(failure, origin);
            return;
        }
        let not_started = self.state.not_started(&invocation.scope);
        if (matches!(invocation.terminal, Some(Ok(_))) || not_started)
            && !matches!(invocation.host_collection, HostCollection::Settled)
        {
            return;
        }
        let exchange = invocation.scope.exchange_id.clone();
        if self.abandoned_exchanges.contains_key(&exchange) {
            // The session owner committed this exchange as stopped before its provider settled,
            // so no host waiter will read the terminal result or commit its settlement.
            let invocation = self
                .invocations
                .remove(id)
                .expect("invocation checked above");
            self.attempts.remove(&invocation.scope);
            self.answer_abandoned(&exchange);
            return;
        }
        if !not_started
            && self.invocations.get(id).is_some_and(|invocation| {
                matches!(
                    &invocation.terminal,
                    Some(Err(ProviderError::PreparationFailed(_)
                        | ProviderError::NotConsumed
                        | ProviderError::Cancelled))
                )
            })
        {
            let mut invocation = self
                .invocations
                .remove(id)
                .expect("invocation checked above");
            self.attempts.remove(&invocation.scope);
            if let (Some(reply), Some(Err(error))) =
                (invocation.reply.take(), invocation.terminal.take())
                && !self.enqueue(Delivery::Complete {
                    reply,
                    result: Box::new(Err(error)),
                })
            {
                self.fail_all("execution result delivery closed");
            }
            return;
        }
        let invocation = self
            .invocations
            .get_mut(id)
            .expect("invocation checked above");
        let Some(reply) = invocation.reply.take() else {
            return;
        };
        let terminal = invocation
            .terminal
            .as_ref()
            .expect("settlement requires a retained terminal disposition");
        let preview =
            match terminal {
                Ok(completed) => invocation.completion.preview_provider_execution(
                    completed.result(),
                    &invocation.native_metadata,
                    &forge_provider_api::TurnAddress {
                        scope: invocation.scope.clone(),
                        thread_id: invocation.scope.owner().thread_id(),
                        turn_id: invocation
                            .scope
                            .turn_id()
                            .expect("admitted turn has a host identity"),
                    },
                ),
                Err(error) if not_started => invocation
                    .completion
                    .provider_completion
                    .preview()
                    .map(|preview| crate::session::tools::ProviderExecutionPreview {
                        revision: preview.revision,
                        outcome: Err(error.clone()),
                        batches: preview.batches,
                    }),
                Err(error) => {
                    let _ = reply.send(Err(error.clone()));
                    self.fail_all("invalid terminal observation");
                    return;
                }
            };
        let crate::session::tools::ProviderExecutionPreview {
            revision: effects_revision,
            mut outcome,
            batches,
        } = match preview {
            Ok(preview) => preview,
            Err(error) => {
                let _ = reply.send(Err(error.clone()));
                self.fail_with_source("provider terminal observation failed", error);
                return;
            }
        };
        if invocation.observed_output
            && matches!(outcome, Err(ProviderError::Retryable(_)))
            && let Some(error) = terminal
                .as_ref()
                .expect("retryable native outcome has a completed turn")
                .result()
                .failure_error()
        {
            outcome = Err(error);
        }
        if let Some(failure) = &invocation.publication_failure {
            outcome = Err(failure.clone());
        }
        let Some(nonce) = self.next_ticket_nonce.checked_add(1) else {
            let _ = reply.send(Err(protocol("settlement ticket identity exhausted")));
            self.fail_all("settlement ticket identity exhausted");
            return;
        };
        self.next_ticket_nonce = nonce;
        invocation.ticket_nonce = nonce;
        let result = Ok(NativeReady {
            unanswered_denial: terminal.as_ref().ok().and_then(|turn| {
                invocation
                    .last_tool
                    .unanswered_denial(turn.result().outcome())
            }),
            outcome,
            batches,
            ticket: SettlementTicket {
                terminal_failure: terminal.as_ref().ok().and_then(|turn| {
                    let result = turn.result();
                    if invocation.publication_failure.is_some()
                        || result.covered_inputs().is_empty()
                        || result.checkpoint_id().is_none()
                    {
                        return None;
                    }
                    match result.outcome() {
                        forge_provider_api::turn::TurnOutcome::Failed { error, .. } => Some(error),
                        _ => None,
                    }
                }),
                scope: invocation.scope.clone(),
                revision: invocation.revision,
                effects_revision,
                nonce,
                commands: self.commands.clone(),
                abandoned: invocation.abandoned.clone(),
            },
        });
        invocation.ticket_outstanding = true;
        if !self.enqueue(Delivery::Complete {
            reply,
            result: Box::new(result),
        }) {
            self.fail_all("execution result delivery closed");
        }
    }

    /// Resolve failed execution waiters only after cancellation and collection have completed.
    fn cleanup_finished(
        &mut self,
        result: Option<
            Result<forge_provider_api::error::ObservationCleanup, tokio::task::JoinError>,
        >,
    ) {
        let report = match result {
            Some(Ok(report)) => Arc::new(match &self.first_failure {
                Some(failure) => report.with_observation(failure.clone()),
                None => report,
            }),
            Some(Err(error)) => {
                let report = forge_provider_api::error::ObservationCleanup::new(
                    self.first_failure
                        .clone()
                        .unwrap_or(ExecutionFault::EventStreamClosed),
                    None,
                    None,
                    Some(forge_provider_api::error::CleanupFailure::Failed(Box::new(
                        crate::session::provider::lifecycle_error::classify_source(
                            forge_provider_api::error::ProviderOperation::ThreadClose,
                            &error,
                        ),
                    ))),
                );
                let origin = self
                    .failed_waiters
                    .iter()
                    .find_map(|waiter| waiter.original.clone());
                Arc::new(match origin {
                    Some(origin) => report.with_origin(origin),
                    None => report,
                })
            }
            None => return,
        };
        let mut report = report;
        // Closing the failed stream can produce further observations while
        // collection is running. Those do not invalidate successful collection.
        let additional = std::mem::take(&mut self.pending_cleanup_failures);
        if !report.collected() {
            for failure in &additional {
                Arc::make_mut(&mut report).record_collection_failure(
                    forge_provider_api::error::CleanupFailure::Failed(Box::new(failure.clone())),
                );
            }
            if self.retiring.is_some() && !self.failed {
                self.failed = true;
                self.first_failure
                    .get_or_insert(ExecutionFault::CompletionUnconfirmed);
                self.idle.fail(
                    self.first_failure
                        .clone()
                        .expect("failed retirement records its cause"),
                );
            }
            self.cleanup_failure = Some(report.clone());
            let _ = self.idle.push(HarnessEvent::Host {
                scope: crate::session::provider::EventScope::Binding {
                    thread_id: forge_provider_api::ThreadId::from(self.owner.clone()),
                },
                event: crate::session::provider::HostEvent::Failure {
                    failure: forge_provider_api::ProviderFailure::new(
                        forge_provider_api::ProviderOperation::ThreadClose,
                        forge_provider_api::ProviderFailureKind::Runtime,
                    )
                    .at_phase(
                        forge_provider_api::ProviderPhase::Collection,
                        forge_provider_api::FailureDisposition::Uncertain,
                    ),
                    message: forge_provider_api::SanitizedMessage::new(
                        "Provider observation cleanup failed",
                    )
                    .expect("static diagnostic is nonempty"),
                },
            });
        }
        for FailedWaiter { reply, original } in std::mem::take(&mut self.failed_waiters) {
            let error = if report.collected() {
                let primary = original
                    .unwrap_or_else(|| ProviderError::Execution(report.observation().clone()));
                if additional.is_empty() {
                    primary
                } else {
                    ProviderError::Combined {
                        primary: Box::new(primary),
                        secondary: additional.clone(),
                    }
                }
            } else {
                ProviderError::Cleanup(report.clone())
            };
            let _ = reply.send(Err(error));
        }
    }

    fn fail_all(&mut self, diagnostic: &'static str) {
        self.fail_execution(
            ExecutionFault::InvalidRequiredEvent
                .with_cause(diagnostic, ExecutionInvariantError(diagnostic.to_owned())),
        );
    }

    /// Fence the lost binding and collect host effects before releasing interrupted work.
    fn begin_binding_loss(&mut self) {
        self.healthy.store(false, Ordering::Release);
        self.idle.mark_binding_lost();
        while let Some(Ok((id, outcome))) = self.submissions.try_join_next_with_id() {
            self.submission_finished(id);
            self.acceptance(outcome);
        }
        let scopes = self
            .invocations
            .values()
            .map(|invocation| invocation.scope.clone())
            .collect::<Vec<_>>();
        for scope in scopes {
            self.begin_host_collection(&scope);
        }
    }

    /// Let complete invocations commit their terminal evidence before closing the actor.
    fn finish_interrupted_invocations(&mut self) {
        let interrupted = self
            .invocations
            .iter()
            .filter(|(_, invocation)| {
                matches!(invocation.host_collection, HostCollection::Settled)
                    && (invocation.terminal.is_none()
                        || !matches!(
                            self.state.readiness(&invocation.scope),
                            Ok(ExecutionReadiness::Complete)
                        ))
            })
            .map(|(id, _)| id.clone())
            .collect::<Vec<_>>();
        for id in interrupted {
            let mut invocation = self.invocations.remove(&id).expect("retained invocation");
            self.attempts.remove(&invocation.scope);
            if let Some(reply) = invocation.reply.take() {
                self.enqueue(Delivery::Complete {
                    reply,
                    result: Box::new(Err(ProviderError::Interrupted)),
                });
            }
            self.answer_abandoned(&invocation.scope.exchange_id);
        }
    }

    fn fail_with_source<E>(&mut self, diagnostic: &'static str, source: E)
    where
        E: std::error::Error + Send + Sync + 'static,
    {
        self.fail_execution(ExecutionFault::InvalidRequiredEvent.with_cause(diagnostic, source));
    }

    /// Fence this owner for an event it cannot accept, and release that event's native stream
    /// position as refused.
    ///
    /// A refused native position is never consumed, so without the refusal a later close would
    /// wait for it forever while holding provider admission. The refusal applies none of the
    /// event's binding metadata. A refusal the bridge cannot record leaves the fence in place.
    async fn refuse_native_event(
        &mut self,
        native: Option<&(
            forge_provider_api::BindingId,
            forge_provider_api::EventSequence,
        )>,
        failure: ExecutionFault,
        origin: FailureOrigin,
    ) {
        self.fail_execution_with_origin(failure, origin);
        if let Some((binding, sequence)) = native
            && let Err(error) = self.provider.event_rejected(binding, *sequence).await
        {
            self.retain_collection_failure(
                forge_provider_api::error::ProviderOperation::ThreadClose,
                Arc::new(error),
            );
        }
    }

    #[track_caller]
    fn fail_execution(&mut self, failure: ExecutionFault) {
        self.fail_execution_with_origin(failure, FailureOrigin::Execution);
    }

    #[track_caller]
    fn fail_execution_with_origin(&mut self, failure: ExecutionFault, origin: FailureOrigin) {
        if self.failed {
            let additional = match origin {
                FailureOrigin::Execution => ProviderError::Execution(failure),
                FailureOrigin::Error(error) => error,
            };
            if let Some(report) = self.cleanup_failure.as_mut() {
                Arc::make_mut(report).record_collection_failure(
                    forge_provider_api::error::CleanupFailure::Failed(Box::new(additional)),
                );
            } else {
                self.pending_cleanup_failures.push(additional);
            }
            return;
        }
        self.healthy.store(false, Ordering::Release);
        self.failed = true;
        tracing::warn!(
            target: "forge::record",
            event_name = "adapter.observation_failure",
            provider = self.provider.descriptor().kind.as_str(),
            session_id = self.owner.session_id().as_str(),
            kind = ?failure.kind(),
            stage = ?failure.diagnostics().collect::<Vec<_>>(),
            error = %failure,
        );
        self.first_failure = Some(failure.clone());
        let provider = self.provider.clone();
        let owner = self.owner.clone();
        let observation = failure.clone();
        let cleanup_origin = match &origin {
            FailureOrigin::Execution => None,
            FailureOrigin::Error(error) => Some(error.clone()),
        };
        let observer = self.idle.clone();
        self.cleanup.spawn(async move {
            let report =
                collect_failed_execution(provider.as_ref(), &owner, observation, Some(&observer))
                    .await;
            match cleanup_origin {
                Some(origin) => report.with_origin(origin),
                None => report,
            }
        });
        self.idle.fail(failure.clone());
        // Retain execution identity until close has consumed its terminal events.
        // Removing it here would reject settlement and strand the close watermark.
        let waiters: Vec<_> = self
            .invocations
            .values_mut()
            .map(|invocation| {
                (
                    invocation.scope.clone(),
                    invocation.output.clone(),
                    invocation.reply.take(),
                )
            })
            .collect();
        for (_scope, output, reply) in waiters {
            output.fail(
                crate::session::provider::events::EventDeliveryError::Execution(failure.clone()),
            );
            if let Some(reply) = reply {
                let original = match &origin {
                    FailureOrigin::Execution => None,
                    FailureOrigin::Error(error) => Some(error.clone()),
                };
                self.failed_waiters.push(FailedWaiter { reply, original });
            }
        }
    }
}

#[derive(Default)]
struct ObservationDiagnostic<'a> {
    message: Option<&'a str>,
    error: Option<String>,
}

/// Extract explanations without formatting message bodies, tool output or native sources.
fn observation_diagnostic(event: &NativeEvent) -> ObservationDiagnostic<'_> {
    use forge_provider_api::{AgentEvent, AgentLifecycleEvent, AgentOutcome, ThreadEvent};
    let mut diagnostic = ObservationDiagnostic::default();
    match event {
        NativeEvent::Provider {
            event: ProviderConnectionEvent::Warning(warning),
        } => {
            diagnostic.message = Some(warning.message.as_str());
        }
        NativeEvent::Provider {
            event: ProviderConnectionEvent::Unavailable(unavailable),
        } => {
            diagnostic.message = Some(unavailable.message.as_str());
            diagnostic.error = Some(match &unavailable.cause {
                Some(cause) => cause.to_string(),
                None => unavailable.failure.to_string(),
            });
        }
        NativeEvent::Thread {
            event: ThreadEvent::Error { error, message },
            ..
        }
        | NativeEvent::Turn {
            event: TurnEvent::Error { error, message },
            ..
        } => {
            diagnostic.message = message.as_deref();
            diagnostic.error = Some(error.to_string());
        }
        NativeEvent::Turn {
            event: TurnEvent::Completed(turn),
            ..
        } => {
            diagnostic.error = turn.result().failure_error().map(|error| error.to_string());
        }
        NativeEvent::Thread {
            event: ThreadEvent::TerminalsUpdated(Err(error)),
            ..
        }
        | NativeEvent::Agent {
            event:
                AgentEvent::Lifecycle {
                    event:
                        AgentLifecycleEvent::Finished {
                            outcome: AgentOutcome::Failed(error),
                            ..
                        },
                },
            ..
        } => diagnostic.error = Some(error.to_string()),
        NativeEvent::Item {
            event: forge_provider_api::ItemEvent::Completed(item),
            ..
        } => {
            diagnostic.error = tool_failure(item);
        }
        _ => {}
    }
    diagnostic
}

fn tool_failure(item: &forge_provider_api::ItemCompletion) -> Option<String> {
    use forge_provider_api::{ItemCompletion, ToolOutcome};
    let (ItemCompletion::CommandExecution(tool)
    | ItemCompletion::FileChange(tool)
    | ItemCompletion::ToolCall(tool)) = item
    else {
        return None;
    };
    match &tool.outcome {
        ToolOutcome::Failed { diagnostic } => Some(diagnostic.message.to_string()),
        ToolOutcome::Denied { reason } => Some(reason.to_string()),
        _ => None,
    }
}

fn classified_with_source(
    operation: forge_provider_api::error::ProviderOperation,
    source: Arc<dyn std::error::Error + Send + Sync>,
) -> ProviderError {
    let classified =
        crate::session::provider::lifecycle_error::classify_source(operation, source.as_ref());
    match classified {
        error @ ProviderError::Failure { .. } => error.with_source(source),
        primary => ProviderError::Combined {
            primary: Box::new(primary),
            secondary: vec![
                ProviderError::failure(operation, forge_provider_api::ProviderFailureKind::Unknown)
                    .with_source(source),
            ],
        },
    }
}

/// Retry cleanup without admitting new work or replaying the failed invocation.
async fn collect_failed_execution(
    provider: &Provider,
    owner: &ThreadOwner,
    failure: ExecutionFault,
    observer: Option<&super::EventQueue>,
) -> forge_provider_api::error::ObservationCleanup {
    use forge_provider_api::error::{CleanupFailure, ObservationCleanup};

    let collection = if provider.session_lost() {
        provider.await_disposal().await
    } else {
        provider
            .close_owner_before_shutdown(owner)
            .await
            .and_then(|binding| {
                if let (Some(observer), Some(binding)) = (observer, binding) {
                    observer.record_retired_binding(binding)?;
                }
                Ok(())
            })
    };
    let classify = |result: Result<(), ProviderError>| match result {
        Ok(()) => None,
        Err(error) => Some(CleanupFailure::Failed(Box::new(error))),
    };
    ObservationCleanup::new(failure, None, None, classify(collection))
}

impl Delivery {
    /// Resolve a rejected delivery without stranding the associated completion waiter.
    fn fail(self, failure: ExecutionFault) {
        match self {
            Self::Inbox { inbox, .. } => inbox.fail(failure),
            Self::Event { sink, .. } => sink.fail(
                crate::session::provider::events::EventDeliveryError::Execution(failure.clone()),
            ),
            Self::Complete { reply, .. } => {
                let _ = reply.send(Err(ProviderError::Execution(failure)));
            }
        }
    }
}

/// Preserve provider event order across foreground and idle presentation sinks.
async fn deliver(mut pending: mpsc::Receiver<Delivery>) -> Result<(), ProviderError> {
    use crate::session::provider::events::ObservationDeliveryError;

    while let Some(delivery) = pending.recv().await {
        let result = match delivery {
            Delivery::Inbox { inbox, event } => {
                let result = inbox.push_observation(event);
                if let Err(ProviderError::Execution(failure)) = &result {
                    inbox.fail(failure.clone());
                }
                result
            }
            Delivery::Event {
                sink,
                event,
                fallback,
            } => match sink.try_send_observation(*event) {
                Ok(()) => Ok(()),
                Err(ObservationDeliveryError::Closed(observation)) => {
                    fallback.push_observation(*observation)
                }
                Err(ObservationDeliveryError::Rejected(error)) => Err(error.into()),
            },
            Delivery::Complete { reply, result } => {
                let _ = reply.send(*result);
                Ok(())
            }
        };
        if let Err(error) = result {
            let failure = match &error {
                ProviderError::Execution(failure) => failure.clone(),
                _ => ExecutionFault::EventStreamClosed,
            };
            pending.close();
            while let Some(delivery) = pending.recv().await {
                delivery.fail(failure.clone());
            }
            return Err(error);
        }
    }
    Ok(())
}

/// Detect native assistant content that makes automatic replay unsafe.
fn has_model_output(event: &forge_provider_api::message::ItemEvent) -> bool {
    use forge_provider_api::message::{ItemCompletion, ItemEvent, ItemStart, MessageItemEvent};
    match event {
        ItemEvent::Started(ItemStart::AgentMessage(message)) => !message.text.is_empty(),
        ItemEvent::Started(ItemStart::Reasoning(reasoning)) => !reasoning.text.is_empty(),
        ItemEvent::Message {
            event: MessageItemEvent::Delta(text),
        } => !text.is_empty(),
        ItemEvent::Completed(
            ItemCompletion::AgentMessage(message) | ItemCompletion::Reasoning(message),
        ) => !message.text.is_empty(),
        ItemEvent::Started(
            ItemStart::UserMessage(_)
            | ItemStart::CommandExecution(_)
            | ItemStart::FileChange(_)
            | ItemStart::ToolCall(_),
        )
        | ItemEvent::Message {
            event: MessageItemEvent::Classified(_),
        }
        | ItemEvent::Tool { .. }
        | ItemEvent::Completed(
            ItemCompletion::UserMessage(_)
            | ItemCompletion::CommandExecution(_)
            | ItemCompletion::FileChange(_)
            | ItemCompletion::ToolCall(_),
        ) => false,
    }
}

fn protocol(_message: &str) -> ProviderError {
    ProviderError::failure(
        forge_provider_api::ProviderOperation::TurnStart,
        forge_provider_api::ProviderFailureKind::Protocol,
    )
}

fn not_admitted() -> ProviderError {
    ProviderError::PreparationFailed(Box::new(ProviderError::failure(
        forge_provider_api::ProviderOperation::TurnSteer,
        forge_provider_api::ProviderFailureKind::Rejected,
    )))
}

#[cfg(test)]
mod owner_conformance;

#[cfg(test)]
mod tests {
    use super::*;

    use crate::error::Context;
    use crate::session::provider::{PromptMode, ProviderLaunch};

    /// Receipts prevent repeated edits, reject changed documents, and distinguish validation failure.
    #[test]
    fn plan_effect_receipts_fence_replay_and_ambiguous_mutation() -> crate::error::Result<()> {
        let cell = Arc::new(SettlementCell::default());
        let first = HostEffectId {
            batch_revision: 1,
            kind: HostEffectKind::PlanEdit,
            ordinal: 0,
        };
        let HostEffectAdmission::Apply(guard) =
            cell.begin_plan_effect(first, "plan", 1, "before")?
        else {
            panic!("first effect must be admitted")
        };
        guard.cancel_definite()?;
        let HostEffectAdmission::Apply(guard) =
            cell.begin_plan_effect(first, "plan", 1, "before")?
        else {
            panic!("validation failure must be retryable")
        };
        guard.commit("plan".into(), 2, "after".into(), None)?;
        assert!(matches!(
            cell.begin_plan_effect(first, "plan", 2, "after")?,
            HostEffectAdmission::Applied(_)
        ));
        assert!(cell.begin_plan_effect(first, "plan", 3, "foreign").is_err());
        let second = HostEffectId {
            batch_revision: 2,
            kind: HostEffectKind::DesignPatch,
            ordinal: 0,
        };
        let HostEffectAdmission::Apply(unstarted) =
            cell.begin_plan_effect(second, "plan", 2, "after")?
        else {
            panic!("second effect must be admitted")
        };
        drop(unstarted);
        let HostEffectAdmission::Apply(mut guard) =
            cell.begin_plan_effect(second, "plan", 2, "after")?
        else {
            panic!("second effect must be admitted")
        };
        guard.begin_mutation();
        drop(guard);
        assert!(cell.begin_plan_effect(second, "plan", 2, "after").is_err());
        Ok(())
    }

    /// Durable commit evidence repairs a lost acknowledgement without repeating mutation.
    #[test]
    fn terminal_receipt_reconciles_ambiguous_effect_and_publication_once()
    -> crate::error::Result<()> {
        let cell = Arc::new(SettlementCell::default());
        let id = HostEffectId {
            batch_revision: 1,
            kind: HostEffectKind::GoalEvidence,
            ordinal: 0,
        };
        let ResultEffectAdmission::Apply(mut guard) = cell.begin_result_effect(id)? else {
            panic!("new effect")
        };
        guard.begin_mutation();
        drop(guard);
        assert!(cell.begin_result_effect(id).is_err());
        cell.reconcile_terminal_effect(id, None)?;
        let ResultEffectAdmission::Apply(mut guard) = cell.begin_result_effect(id)? else {
            panic!("rolled back effect")
        };
        guard.begin_mutation();
        drop(guard);
        let output = HostEffectOutput {
            nodes: Vec::new(),
            events: Vec::new(),
            elicitation: None,
            awaiting_input: false,
            publication_drained: false,
            plan_document: None,
            plan_record: None,
        };
        cell.reconcile_terminal_effect(id, Some(output.clone()))?;
        cell.reconcile_terminal_effect(id, Some(output.clone()))?;
        assert!(matches!(
            cell.begin_result_effect(id)?,
            ResultEffectAdmission::Applied(_)
        ));
        assert_eq!(cell.pending_effect_publications()?, vec![id]);
        cell.acknowledge_effect_publication(id)?;
        cell.reconcile_terminal_effect(id, Some(output))?;
        assert!(cell.pending_effect_publications()?.is_empty());
        Ok(())
    }

    /// Native completion and collected no-start both wait for host collection and effect commit.
    #[tokio::test]
    async fn native_terminal_waits_for_settlement_and_host_effect_commit()
    -> crate::error::Result<()> {
        for not_started in [false, true] {
            let directory = tempfile::tempdir()?;
            let trace = Arc::new(crate::trace::open(directory.path())?);
            let registry = forge_provider_api::registry::ProviderInstanceRegistry::from(
                forge_test::provider::catalog(),
            );
            let provider: Arc<Provider> = Provider::acquire(
                &registry,
                forge_provider_api::registry::ProviderPurpose::Session,
                ProviderLaunch {
                    kind: forge_test::provider::catalog()
                        .nonselectable_id()
                        .expect("registry supplies a nonselectable fixture identity"),
                    command: Vec::new(),
                },
                crate::session::provider::approval::PermissionCoordinator::load(
                    directory.path().join("permissions.toml"),
                    directory.path(),
                )?,
                directory.path().into(),
                directory.path(),
            )?;
            let owner = ThreadOwner::root("idle-host-effects");
            let scope = InvocationScope::new(owner.clone(), "exchange");
            let submission = SubmissionId::try_from("original".to_owned())?;
            let first = crate::session::provider::TurnAddress {
                scope: scope.clone(),
                thread_id: owner.thread_id(),
                turn_id: scope.turn_id()?,
            };
            let attempt = forge_provider_api::DeliveryAttemptId::new("attempt")?;
            let completed = if not_started {
                None
            } else {
                Some(crate::session::provider::test_support::completed_turn(
                    scope.clone(),
                    forge_provider_api::TurnResult::new(
                        forge_provider_api::turn::TurnOutcome::Completed {
                            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                        },
                        1,
                        None,
                        vec![forge_provider_api::CoveredInput::new(
                            submission.clone(),
                            attempt.clone(),
                        )],
                        vec![],
                        None,
                    )?,
                )?)
            };
            let mut state = ExecutionState::new(owner.clone());
            state.admit(scope.clone(), submission.clone(), attempt)?;
            state.delivery(&scope, &submission, DeliveryState::Accepted)?;
            if let Some(completed) = &completed {
                state.started(&scope, &first.thread_id, &first.turn_id)?;
                state.completed(&scope, &first.thread_id, &first.turn_id, completed.clone())?;
            } else {
                assert!(state.cancel_unstarted(&scope)?);
            }
            let context = crate::session::tools::ControlTurnContext::inactive(PromptMode::Chat);
            let slot = context.provider_completion.clone();
            let (sink, _events) = crate::session::provider::events::channel(scope.clone());
            let (reply, response) = oneshot::channel();
            let mut committed = HashMap::new();
            committed.insert(
                scope.turn_id.clone(),
                Invocation {
                    scope: scope.clone(),
                    output: sink,
                    reply: Some(reply),
                    completion: context,
                    terminal: Some(completed.ok_or(ProviderError::Cancelled)),
                    native_metadata: Default::default(),
                    observed_output: false,
                    last_tool: LastTool::default(),
                    host_collection: HostCollection::Pending,
                    publication_failure: None,
                    pending_controls: 0,
                    revision: 1,
                    ticket_outstanding: false,
                    ticket_nonce: 1,
                    abandoned: Arc::new(AtomicBool::new(false)),
                },
            );
            let (delivery, mut deliveries) = mpsc::channel(forge_protocol::MAX_PENDING_FRAMES);
            let (commands, _receive) = mpsc::channel(1);
            let mut driver = Driver {
                trace,
                owner,
                provider,
                state,
                invocations: committed,
                committed_invocations: HashMap::new(),
                submissions: JoinSet::new(),
                deliveries: JoinSet::new(),
                delivery: Some(delivery),
                pending_delivery: VecDeque::new(),
                cleanup: JoinSet::new(),
                failed_waiters: Vec::new(),
                commands,
                next_ticket_nonce: 1,
                committed_tickets: HashMap::new(),
                failed: false,
                healthy: Arc::new(AtomicBool::new(true)),
                first_failure: None,
                pending_cleanup_failures: Vec::new(),
                cleanup_failure: None,
                retiring: None,
                idle: Arc::default(),
                activity: Default::default(),
                admitted: Default::default(),
                attempts: HashMap::new(),
                cancelled_admissions: Default::default(),
                cancelled_exchanges: Default::default(),
                abandoned_exchanges: Default::default(),
                prevented_invocations: Default::default(),
                reservations: Default::default(),
                latest_reservations: Default::default(),
                submission_exits: Default::default(),
            };
            driver.settle(&scope.turn_id);
            assert!(
                deliveries.try_recv().is_err(),
                "terminal bypassed provider settlement"
            );
            slot.publish(ProviderCompletion {
                plan_question: Some(crate::session::planning::PlanQuestionSet {
                    id: "idle-question".into(),
                    questions: Vec::new(),
                }),
                ..Default::default()
            })?;
            driver
                .invocations
                .get_mut(&scope.turn_id)
                .unwrap()
                .host_collection = HostCollection::Collecting;
            assert!(
                deliveries.try_recv().is_err(),
                "native settlement bypassed host-owned collection"
            );
            driver.command(Command::HostEffectsCollected {
                scope: scope.clone(),
                operation_id: forge_provider_api::OperationId::new("fixture-collection")?,
                result: Ok(()),
            });
            let Delivery::Complete { reply, result } = deliveries
                .try_recv()
                .context("collected invocation did not enqueue its terminal result")?
            else {
                crate::error::bail!("collection enqueued an unexpected delivery");
            };
            assert!(reply.send(*result).is_ok());
            let ready = response.await??;
            assert_eq!(
                matches!(ready.outcome, Err(ProviderError::Cancelled)),
                not_started
            );
            assert_eq!(
                ready.batches[0]
                    .completion
                    .plan_question
                    .as_ref()
                    .unwrap()
                    .id,
                "idle-question"
            );
            assert!(slot.preview()?.completion.is_some());
            let (reply, committed) = oneshot::channel();
            driver.command(Command::CommitSettlement {
                scope: scope.clone(),
                revision: ready.ticket.revision,
                effects_revision: ready.ticket.effects_revision,
                nonce: ready.ticket.nonce,
                reply,
            });
            committed.await??;
            assert!(slot.preview()?.completion.is_none());
            assert!(driver.committed_invocations.contains_key(&scope.turn_id));
            let (reply, response) = oneshot::channel();
            driver.command(Command::Steer {
                scope: scope.clone(),
                input: "stale steer".into(),
                submission: None,
                publication: None,
                reply,
            });
            let response = response.await?;
            let Err(ProviderError::PreparationFailed(cause)) = response else {
                panic!("collected owner admitted stale steering: {response:?}");
            };
            assert!(
                matches!(cause.as_ref(), ProviderError::Failure { failure, .. }
            if failure.operation() == forge_provider_api::ProviderOperation::TurnSteer
                && failure.kind() == forge_provider_api::ProviderFailureKind::Rejected
                && failure.phase() == forge_provider_api::ProviderPhase::Admission
                && failure.disposition() == forge_provider_api::FailureDisposition::Unchanged)
            );
            assert!(
                driver.submissions.is_empty(),
                "stale steer dispatched native work"
            );
        }
        Ok(())
    }
}
