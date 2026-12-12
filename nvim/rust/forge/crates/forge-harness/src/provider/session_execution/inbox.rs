use std::collections::{HashMap, VecDeque};
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex, Weak};

use crate::provider::ProviderError;
type Result<T> = std::result::Result<T, ProviderError>;
use tokio::sync::Notify;

use super::OwnerObservation;
use crate::provider::HarnessEvent;

/// Distinguish explicitly collected owners from a native observation failure.
#[derive(Clone, Debug)]
pub(crate) enum ObservationEnd {
    Collected {
        reason: super::OwnerCloseReason,
    },
    Lost {
        failure: forge_provider_api::lifecycle::ObservationFailure,
    },
}

/// Capture an actual source boundary that may release a deferred configuration intent.
#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) enum NativeAvailabilityReceipt {
    TurnCollected {
        binding_id: forge_provider_api::BindingId,
        sequence: forge_provider_api::EventSequence,
    },
    AgentEnded {
        binding_id: forge_provider_api::BindingId,
        sequence: forge_provider_api::EventSequence,
    },
    BindingRetired(forge_provider_api::BindingId),
}

/// Route tool observations by exchange rather than by invocation.
///
/// A steering message, child result, or check repair continues the exchange under a successor
/// invocation with a new id but the same owner and exchange. Its events pass this inbox before the
/// foreground adopts the successor scope, so a registry keyed by invocation id never delivered
/// them to the foreground's watchdog and a hung tool in any continuation had no deadline.
#[derive(Clone, Debug, Eq, Hash, PartialEq)]
struct WatchdogKey {
    thread_id: forge_provider_api::ThreadId,
    exchange_id: forge_provider_api::ExchangeId,
}

impl WatchdogKey {
    fn of(scope: &crate::provider::InvocationScope) -> Self {
        Self {
            thread_id: scope.thread_id.clone(),
            exchange_id: scope.exchange_id.clone(),
        }
    }
}

/// Retain provider session events while the foreground request owns the broker.
#[derive(Default)]
pub(crate) struct SessionObservationInbox {
    pending: Mutex<VecDeque<OwnerObservation>>,
    ready: Notify,
    /// Live foregrounds that consume this inbox themselves, in their own publication order.
    foreground_claims: AtomicUsize,
    /// Wakes the session-wide intake when events arrive or the last foreground claim ends.
    unclaimed_ready: Notify,
    closed: Arc<AtomicBool>,
    monitor_closed: Arc<Notify>,
    failure_reported: AtomicBool,
    failure: Mutex<Option<forge_provider_api::lifecycle::ObservationFailure>>,
    collected: Mutex<Option<super::OwnerCloseReason>>,
    retired_binding: Mutex<Option<forge_provider_api::BindingId>>,
    availability: Mutex<Option<NativeAvailabilityReceipt>>,
    watchdogs: Mutex<HashMap<WatchdogKey, Vec<Weak<crate::provider::tool_timeout::ToolWatchdog>>>>,
    /// The watchdog of the exchange whose foreground most recently registered, if any.
    retained_watchdog: Mutex<Option<Arc<crate::provider::tool_timeout::ToolWatchdog>>>,
    background_tasks: Mutex<tokio::task::JoinSet<()>>,
    background_collection: tokio::sync::Mutex<()>,
    watchdog_failure: Mutex<Option<Arc<forge_provider_api::error::ObservationCleanup>>>,
}

impl SessionObservationInbox {
    /// Match only the native loss already owned by this generation's observer.
    pub(crate) fn is_terminal_failure(&self, error: &anyhow::Error) -> bool {
        let Some(ObservationEnd::Lost { failure }) = self.end() else {
            return false;
        };
        error.chain().any(|cause| {
            cause.downcast_ref::<forge_provider_api::lifecycle::ObservationFailure>()
                == Some(&failure)
        })
    }

    /// Get terminal ownership evidence after the accepted event prefix has drained.
    pub(crate) fn end(&self) -> Option<ObservationEnd> {
        if !self.is_closed() {
            return None;
        }
        if let Some(failure) = self
            .failure
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
        {
            return Some(ObservationEnd::Lost { failure });
        }
        self.collected
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .map(|reason| ObservationEnd::Collected { reason })
    }

    /// Get the last accepted native availability boundary, without treating it as collection proof.
    pub(crate) fn configuration_availability(&self) -> Option<NativeAvailabilityReceipt> {
        self.availability
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
    }

    /// Retain only an actual closed binding generation without changing the original observation cause.
    pub(crate) fn record_retired_binding(
        &self,
        binding: forge_provider_api::BindingId,
    ) -> Result<()> {
        let mut retired = self
            .retired_binding
            .lock()
            .map_err(|_| inbox_poisoned("retired binding receipt lock poisoned"))?;
        if retired
            .as_ref()
            .is_some_and(|previous| previous != &binding)
        {
            return Err(ProviderError::Observation(
                forge_provider_api::lifecycle::ObservationFailure::ownership_conflict(),
            ));
        }
        *self
            .availability
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) =
            Some(NativeAvailabilityReceipt::BindingRetired(binding.clone()));
        *retired = Some(binding);
        Ok(())
    }

    /// Publish collected resource ownership without inventing native execution completion.
    pub(crate) fn close_collected(&self, reason: super::OwnerCloseReason) {
        *self
            .collected
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = Some(reason);
        self.close();
    }
    /// Close observation only after the native owner has stopped publishing.
    pub(crate) fn close(&self) {
        let _tasks = self
            .background_tasks
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let _pending = self
            .pending
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        self.closed.store(true, Ordering::Release);
        self.monitor_closed.notify_waiters();
        self.ready.notify_waiters();
        self.unclaimed_ready.notify_waiters();
    }

    /// Report whether the native owner has ended observation.
    pub(crate) fn is_closed(&self) -> bool {
        self.closed.load(Ordering::Acquire)
    }

    /// Retain the first terminal failure until preceding events drain.
    pub(crate) fn fail(&self, failure: forge_provider_api::lifecycle::ObservationFailure) {
        let mut current = self
            .failure
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        current.get_or_insert(failure);
        drop(current);
        self.ready.notify_waiters();
    }

    /// Queue a complete event before notifying either idle or active broker delivery.
    pub(crate) fn push(&self, event: HarnessEvent) -> Result<()> {
        self.observe_tools(&event)?;
        let mut pending = self
            .pending
            .lock()
            .map_err(|_| inbox_poisoned("session event inbox poisoned"))?;
        if self.is_closed() {
            return Err(inbox_poisoned("session observation generation is closed"));
        }
        // An output delta that continues the last queued one takes no new slot, so a burst of
        // deltas cannot overflow the inbox while the owner is busy.
        let observation = OwnerObservation::Event(event);
        if pending
            .back_mut()
            .is_some_and(|last| last.coalesce_output(&observation))
        {
            drop(pending);
            self.ready.notify_one();
            self.notify_unclaimed();
            return Ok(());
        }
        if pending.len() == forge_protocol::MAX_PENDING_FRAMES {
            return Err(crate::provider::ProviderError::Observation(
                forge_provider_api::lifecycle::ObservationFailure::Overflow,
            ));
        }
        let availability = match &observation {
            OwnerObservation::Event(HarnessEvent::Native { source, event, .. }) => match event
                .as_ref()
            {
                forge_provider_api::ProviderEvent::Turn {
                    event: forge_provider_api::TurnEvent::Completed(_),
                    ..
                } => Some(NativeAvailabilityReceipt::TurnCollected {
                    binding_id: source.binding_id.clone(),
                    sequence: source.sequence,
                }),
                forge_provider_api::ProviderEvent::Agent {
                    event:
                        forge_provider_api::agent::AgentEvent::Lifecycle {
                            event: forge_provider_api::agent::AgentLifecycleEvent::Finished { .. },
                        },
                    ..
                } => Some(NativeAvailabilityReceipt::AgentEnded {
                    binding_id: source.binding_id.clone(),
                    sequence: source.sequence,
                }),
                _ => None,
            },
            _ => None,
        };
        if let Some(availability) = availability {
            *self
                .availability
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner) = Some(availability);
        }
        pending.push_back(observation);
        drop(pending);
        self.ready.notify_one();
        self.notify_unclaimed();
        Ok(())
    }

    /// Preserve events and actual input receipts in one ordered owner queue.
    pub(crate) fn push_observation(&self, observation: OwnerObservation) -> Result<()> {
        match observation {
            OwnerObservation::Event(event) => self.push(event),
            OwnerObservation::HostFileChange {
                binding_id,
                scope,
                change,
            } => {
                if scope != change.scope {
                    return Err(ProviderError::Observation(
                        forge_provider_api::ObservationFailure::ownership_conflict(),
                    ));
                }
                let mut pending = self
                    .pending
                    .lock()
                    .map_err(|_| inbox_poisoned("session event inbox poisoned"))?;
                if self.is_closed() {
                    return Err(inbox_poisoned("session observation generation is closed"));
                }
                if pending.len() == forge_protocol::MAX_PENDING_FRAMES {
                    return Err(ProviderError::Observation(
                        forge_provider_api::ObservationFailure::Overflow,
                    ));
                }
                pending.push_back(OwnerObservation::HostFileChange {
                    binding_id,
                    scope,
                    change,
                });
                drop(pending);
                self.ready.notify_one();
                self.notify_unclaimed();
                Ok(())
            }
            OwnerObservation::InputAcceptance {
                scope,
                receipt,
                presentation,
            } => self.push_acceptance(scope, receipt, presentation),
        }
    }

    /// Retain a committed input receipt without publishing a native or host event.
    pub(crate) fn push_acceptance(
        &self,
        scope: crate::provider::InvocationScope,
        receipt: Arc<crate::provider::submission::Submission>,
        presentation: super::InputPresentation,
    ) -> Result<()> {
        let mut pending = self
            .pending
            .lock()
            .map_err(|_| inbox_poisoned("session event inbox poisoned"))?;
        if self.is_closed() {
            return Err(inbox_poisoned("session observation generation is closed"));
        }
        if pending.len() == forge_protocol::MAX_PENDING_FRAMES {
            return Err(ProviderError::Observation(
                forge_provider_api::lifecycle::ObservationFailure::Overflow,
            ));
        }
        pending.push_back(OwnerObservation::InputAcceptance {
            scope,
            receipt,
            presentation,
        });
        drop(pending);
        self.ready.notify_one();
        self.notify_unclaimed();
        Ok(())
    }

    /// Notify every retained attempt watchdog before foreground or idle delivery.
    fn observe_tools(&self, event: &HarnessEvent) -> Result<()> {
        if let Some(scope) = event.scope().invocation() {
            let watchdogs: Vec<_> = self
                .watchdogs
                .lock()
                .map_err(|_| inbox_poisoned("tool watchdog registry poisoned"))?
                .get(&WatchdogKey::of(scope))
                .into_iter()
                .flatten()
                .filter_map(Weak::upgrade)
                .collect();
            for watchdog in watchdogs {
                watchdog.observe(event).map_err(|error| {
                    crate::provider::lifecycle_error::classify(
                        forge_provider_api::error::ProviderOperation::TurnStart,
                        error,
                    )
                })?;
            }
        }
        Ok(())
    }

    /// Get the foreground tracker that will observe this invocation's tool settlement.
    pub(crate) fn tool_watchdog(
        &self,
        scope: &crate::provider::InvocationScope,
    ) -> Result<Option<Arc<crate::provider::tool_timeout::ToolWatchdog>>> {
        Ok(self
            .watchdogs
            .lock()
            .map_err(|_| inbox_poisoned("tool watchdog registry poisoned"))?
            .get(&WatchdogKey::of(scope))
            .and_then(|watchdogs| watchdogs.iter().rev().find_map(Weak::upgrade)))
    }

    /// Route this exchange's tool observations, including those of its successor invocations, to
    /// `watchdog`, and late command observations to the watchdog that admitted them.
    ///
    /// Registering a new foreground's watchdog retires the previously registered one: it keeps
    /// its admitted background deadlines but adopts no later native execution, so its session
    /// monitor ends once none of its tools is still running instead of parking for the session's
    /// lifetime. Only the newest watchdog stays strongly retained here.
    pub(crate) fn watch_tools(
        &self,
        scope: &crate::provider::InvocationScope,
        watchdog: &Arc<crate::provider::tool_timeout::ToolWatchdog>,
    ) -> Result<()> {
        let mut current = self
            .retained_watchdog
            .lock()
            .map_err(|_| inbox_poisoned("retained watchdog lock poisoned"))?;
        let mut watchdogs = self
            .watchdogs
            .lock()
            .map_err(|_| inbox_poisoned("tool watchdog registry poisoned"))?;
        for retained in watchdogs.values_mut() {
            retained.retain(|watchdog| watchdog.strong_count() > 0);
        }
        watchdogs.retain(|_, retained| !retained.is_empty());
        let retained = watchdogs.entry(WatchdogKey::of(scope)).or_default();
        if !retained
            .iter()
            .any(|previous| previous.ptr_eq(&Arc::downgrade(watchdog)))
        {
            retained.push(Arc::downgrade(watchdog));
        }
        if let Some(previous) = current.as_ref()
            && !Arc::ptr_eq(previous, watchdog)
        {
            previous.retire_idle().map_err(|error| {
                crate::provider::lifecycle_error::classify(
                    forge_provider_api::error::ProviderOperation::TurnStart,
                    error,
                )
            })?;
        }
        *current = Some(watchdog.clone());
        Ok(())
    }

    /// Retain admitted tool deadlines after the foreground result waiter leaves.
    pub(crate) fn monitor_background(
        self: &Arc<Self>,
        scope: crate::provider::InvocationScope,
        watchdog: Arc<crate::provider::tool_timeout::ToolWatchdog>,
        provider: Arc<crate::provider::Provider>,
    ) -> Result<()> {
        watchdog.finish_foreground().map_err(|error| {
            crate::provider::lifecycle_error::classify(
                forge_provider_api::error::ProviderOperation::TurnStart,
                error,
            )
        })?;
        self.start_tool_monitor(scope, watchdog, provider)
    }

    /// Observe admitted tools independently of foreground request and result-waiter lifetimes.
    pub(crate) fn start_tool_monitor(
        self: &Arc<Self>,
        scope: crate::provider::InvocationScope,
        watchdog: Arc<crate::provider::tool_timeout::ToolWatchdog>,
        provider: Arc<crate::provider::Provider>,
    ) -> Result<()> {
        let mut tasks = self
            .background_tasks
            .lock()
            .map_err(|_| inbox_poisoned("background watchdog task registry poisoned"))?;
        if self.is_closed() {
            return Err(inbox_poisoned("session observation generation is closed"));
        }
        while let Some(result) = tasks.try_join_next() {
            if let Err(error) = result
                && !error.is_cancelled()
            {
                let failure = self.retain_watchdog_failure(
                    crate::provider::lifecycle_error::classify_source(
                        forge_provider_api::error::ProviderOperation::TurnStart,
                        &error,
                    ),
                );
                return Err(crate::provider::ProviderError::Cleanup(failure));
            }
        }
        if watchdog.is_monitored() {
            return Ok(());
        }
        if !watchdog.start_monitor() {
            return Ok(());
        }
        let inbox = Arc::downgrade(self);
        let closed = self.closed.clone();
        let monitor_closed = self.monitor_closed.clone();
        tasks.spawn(async move {
            let result: Result<()> = async {
                loop {
                    let timeout = tokio::select! {
                        biased;
                        () = wait_for_close(&closed, &monitor_closed) => return Ok(()),
                        timeout = watchdog.expired() => timeout.map_err(|error| crate::provider::lifecycle_error::classify(forge_provider_api::error::ProviderOperation::TurnStart, error))?,
                    };
                    let Some(timeout) = timeout else {
                        if !tokio::select! {
                            biased;
                            () = wait_for_close(&closed, &monitor_closed) => Ok(false),
                            resumed = watchdog.resumed() => resumed.map_err(|error| crate::provider::lifecycle_error::classify(forge_provider_api::error::ProviderOperation::TurnStart, error)),
                        }? {
                            return Ok(());
                        }
                        continue;
                    };
                    // The attached foreground fails its exchange and collects the native turn
                    // itself. Collecting here as well closed the observation stream the
                    // foreground was still reading, so its failure settlement could stop in
                    // Finalizing. Only a deadline left unreported by the released foreground is
                    // the monitor's to collect.
                    tokio::select! {
                        biased;
                        () = wait_for_close(&closed, &monitor_closed) => return Ok(()),
                        released = watchdog.foreground_released() => released.map_err(|error| crate::provider::lifecycle_error::classify(forge_provider_api::error::ProviderOperation::TurnStart, error))?,
                    }
                    if !timeout.claim_report() {
                        return Ok(());
                    }
                    let publication = (|| -> Result<()> {
                        let Some(inbox) = inbox.upgrade() else {
                            return Ok(());
                        };
                        inbox.push(HarnessEvent::Host { scope: scope.clone().into(), event: crate::provider::HostEvent::Failure {
                            failure: forge_provider_api::ProviderFailure::new(forge_provider_api::ProviderOperation::TurnStart,
                                forge_provider_api::ProviderFailureKind::Timeout),
                            message: forge_provider_api::SanitizedMessage::new("Tool execution timed out").expect("static text is nonempty"),
                        } })

                    })();
                    if let Err(ProviderError::Observation(failure)) = &publication
                        && let Some(inbox) = inbox.upgrade()
                    {
                        inbox.fail(failure.clone());
                    }
                    // Stop native work even when timeout publication fails.
                    let cancellation = provider.collect_invocation(scope.clone()).await.map(|_| ());
                    match (publication, cancellation) {
                        (Err(publication), Err(cancellation)) => {
                            return Err(ProviderError::Combined { primary: Box::new(publication), secondary: vec![cancellation] });
                        }
                        (Err(error), Ok(())) | (Ok(()), Err(error)) => return Err(error),
                        (Ok(()), Ok(())) => {}
                    }
                    return Ok(());
                }
            }
            .await;
            if let Err(error) = result
                && let Some(inbox) = inbox.upgrade()
            {
                let _ = inbox.push(HarnessEvent::Host { scope: scope.into(), event: crate::provider::HostEvent::Failure {
                    failure: forge_provider_api::ProviderFailure::new(forge_provider_api::ProviderOperation::ThreadClose,
                        forge_provider_api::ProviderFailureKind::Runtime),
                    message: forge_provider_api::SanitizedMessage::new("Tool timeout cleanup failed").expect("static text is nonempty"),
                } });
                inbox.retain_watchdog_failure(error);
                inbox.fail(forge_provider_api::lifecycle::ObservationFailure::LifecycleUnavailable);
                inbox.close();
            }
        });
        Ok(())
    }

    /// Close idle watchdogs and join already-started collection before replacing their native owner.
    pub(crate) async fn retire_background(&self) -> Result<()> {
        let _collection = self.background_collection.lock().await;
        self.close();
        loop {
            let result = std::future::poll_fn(|context| match self.background_tasks.lock() {
                Ok(mut tasks) => tasks.poll_join_next(context).map(Ok),
                Err(_) => std::task::Poll::Ready(Err(inbox_poisoned(
                    "background watchdog task registry poisoned",
                ))),
            })
            .await?;
            let Some(result) = result else {
                break;
            };
            if let Err(error) = result
                && !error.is_cancelled()
            {
                self.retain_watchdog_failure(crate::provider::lifecycle_error::classify_source(
                    forge_provider_api::error::ProviderOperation::TurnStart,
                    &error,
                ));
            }
        }
        let failure = self
            .watchdog_failure
            .lock()
            .map_err(|_| inbox_poisoned("background watchdog failure lock poisoned"))?
            .clone();
        if let Some(failure) = failure {
            return Err(crate::provider::ProviderError::Cleanup(failure));
        }
        Ok(())
    }

    /// Retain every monitor failure while preserving the first observation across collection.
    fn retain_watchdog_failure(
        &self,
        error: crate::provider::ProviderError,
    ) -> Arc<forge_provider_api::error::ObservationCleanup> {
        let observation = self
            .failure
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
            .unwrap_or(forge_provider_api::lifecycle::ObservationFailure::LifecycleUnavailable);
        let mut failure = self
            .watchdog_failure
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let report = failure.get_or_insert_with(|| {
            Arc::new(forge_provider_api::error::ObservationCleanup::new(
                observation,
                None,
                None,
                None,
            ))
        });
        Arc::make_mut(report).record_collection_failure(
            forge_provider_api::error::CleanupFailure::Failed(Box::new(error)),
        );
        report.clone()
    }

    /// Take queued events in provider order without holding the lock during delivery.
    pub(crate) fn drain(&self) -> Result<Vec<OwnerObservation>> {
        self.drain_up_to(usize::MAX)
    }

    /// Take only the prefix that fits its next owner, preserving sticky failure until a nonzero drain.
    pub(crate) fn drain_up_to(&self, limit: usize) -> Result<Vec<OwnerObservation>> {
        if limit == 0 {
            return Ok(Vec::new());
        }
        let events: Vec<_> = {
            let mut pending = self
                .pending
                .lock()
                .map_err(|_| inbox_poisoned("session event inbox poisoned"))?;
            let count = limit.min(pending.len());
            pending.drain(..count).collect()
        };
        if events.is_empty()
            && self.is_closed()
            && let Some(failure) = self
                .failure
                .lock()
                .map_err(|_| inbox_poisoned("session observation failure poisoned"))?
                .clone()
        {
            self.failure_reported.store(true, Ordering::Release);
            return Err(crate::provider::ProviderError::Observation(failure));
        }
        Ok(events)
    }

    /// Require old observations and their failure to be consumed before replacing the owner.
    pub(crate) fn ready_for_replacement(&self) -> Result<bool> {
        let empty = self
            .pending
            .lock()
            .map_err(|_| inbox_poisoned("session event inbox poisoned"))?
            .is_empty();
        let failed = self
            .failure
            .lock()
            .map_err(|_| inbox_poisoned("session observation failure poisoned"))?
            .is_some();
        Ok(self.is_closed() && empty && (!failed || self.failure_reported.load(Ordering::Acquire)))
    }

    /// Check for work before the idle collector waits for broker ownership.
    pub(crate) fn has_pending(&self) -> Result<bool> {
        let pending = !self
            .pending
            .lock()
            .map_err(|_| inbox_poisoned("session event inbox poisoned"))?
            .is_empty();
        Ok(pending
            || (self.is_closed()
                && self
                    .failure
                    .lock()
                    .map_err(|_| inbox_poisoned("session observation failure poisoned"))?
                    .is_some()))
    }

    /// Make a live foreground the inbox's only consumer until the returned claim drops.
    ///
    /// A foreground drains this inbox into its own queue and applies one event per publication
    /// acknowledgment, while the session-wide intake drains it directly. With both consuming, the
    /// intake applied a native child's later events while the foreground still held its earlier
    /// ones, and the child's record then refused the earlier events as a sequence regression.
    pub(crate) fn claim_for_foreground(self: &Arc<Self>) -> SessionInboxClaim {
        self.foreground_claims.fetch_add(1, Ordering::AcqRel);
        SessionInboxClaim {
            inbox: Arc::clone(self),
        }
    }

    /// Wake the session-wide intake only when no foreground consumes the new event itself.
    fn notify_unclaimed(&self) {
        if !self.foreground_claimed() {
            self.unclaimed_ready.notify_one();
        }
    }

    /// Get whether a live foreground currently consumes this inbox.
    ///
    /// A closed inbox receives no further events, so its remainder no longer races a
    /// foreground's queue; any owner may drain it, as replacing a closed generation requires.
    pub(crate) fn foreground_claimed(&self) -> bool {
        self.foreground_claims.load(Ordering::Acquire) != 0 && !self.is_closed()
    }

    /// Report pending work for the session-wide intake, which waits while a foreground consumes.
    pub(crate) fn has_unclaimed_pending(&self) -> Result<bool> {
        if self.foreground_claimed() {
            return Ok(false);
        }
        self.has_pending()
    }

    /// Wait until the session-wide intake may drain: events are pending and no foreground
    /// consumes them, or the inbox closed.
    pub(crate) async fn unclaimed_notified(&self) -> Result<()> {
        let notified = self.unclaimed_ready.notified();
        tokio::pin!(notified);
        notified.as_mut().enable();
        if self.is_closed() || self.has_unclaimed_pending()? {
            return Ok(());
        }
        notified.await;
        Ok(())
    }

    /// Wait for pending events without losing a notification between inspection and sleep.
    pub(crate) async fn notified(&self) -> Result<()> {
        let notified = self.ready.notified();
        tokio::pin!(notified);
        notified.as_mut().enable();
        if self.is_closed() {
            return Ok(());
        }
        if !self
            .pending
            .lock()
            .map_err(|_| inbox_poisoned("session event inbox poisoned"))?
            .is_empty()
        {
            return Ok(());
        }
        notified.await;
        Ok(())
    }
}

/// Hold a foreground's sole consumption of the session inbox; dropping it hands any events
/// left behind back to the session-wide intake.
pub(crate) struct SessionInboxClaim {
    inbox: Arc<SessionObservationInbox>,
}

impl Drop for SessionInboxClaim {
    fn drop(&mut self) {
        self.inbox.foreground_claims.fetch_sub(1, Ordering::AcqRel);
        self.inbox.unclaimed_ready.notify_one();
    }
}

impl Drop for SessionObservationInbox {
    fn drop(&mut self) {
        self.background_tasks
            .get_mut()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .abort_all();
    }
}

/// Wait for generation closure independently of ordinary event-queue readiness.
async fn wait_for_close(closed: &AtomicBool, changed: &Notify) {
    loop {
        let notified = changed.notified();
        tokio::pin!(notified);
        notified.as_mut().enable();
        if closed.load(Ordering::Acquire) {
            return;
        }
        notified.await;
    }
}

impl crate::provider::events::EventObserver for SessionObservationInbox {
    /// Route active invocation events to retained background watchdogs as well as the current attempt.
    fn before_delivery(
        &self,
        event: &HarnessEvent,
    ) -> std::result::Result<(), forge_provider_api::events::EventDeliveryError> {
        self.observe_tools(event)
            .map_err(forge_provider_api::events::EventDeliveryError::transport)
    }
}

/// Preserve typed inbox synchronization failures at the engine boundary.
fn inbox_poisoned(_component: &'static str) -> ProviderError {
    ProviderError::Failure(forge_provider_api::error::ProviderFailure::new(
        forge_provider_api::error::ProviderOperation::TurnStart,
        forge_provider_api::ProviderFailureKind::Runtime,
    ))
}

#[cfg(test)]
mod tests {
    use crate::provider::ScopeOwner;

    use super::*;
    use anyhow::Result;

    /// Repeated queue wakes can see one native loss until the next generation opens.
    #[test]
    fn terminal_failure_matches_only_the_failed_generation_and_cause() {
        use forge_provider_api::lifecycle::ObservationFailure;

        let inbox = SessionObservationInbox::default();
        let failure = ObservationFailure::LifecycleUnavailable;
        let error = anyhow::Error::new(ProviderError::Observation(failure.clone()))
            .context("input admission");
        inbox.fail(failure);
        inbox.close();
        assert!(inbox.is_terminal_failure(&error));
        assert!(!inbox.is_terminal_failure(&anyhow::anyhow!("queue unavailable")));
        assert!(!SessionObservationInbox::default().is_terminal_failure(&error));
        assert!(inbox.drain().is_err());
    }

    /// Create a scoped host notification for queue ordering fixtures.
    fn notice(scope: crate::provider::EventScope, message: impl Into<String>) -> HarnessEvent {
        HarnessEvent::Host {
            scope,
            event: crate::provider::HostEvent::Failure {
                failure: forge_provider_api::ProviderFailure::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderFailureKind::Unknown,
                ),
                message: forge_provider_api::SanitizedMessage::new(message)
                    .expect("fixture text is nonempty"),
            },
        }
    }
    /// Create an original-owner tool observation for deadline fixtures.
    fn tool_observation(
        address: crate::provider::ToolAddress,
        event: forge_provider_api::message::ItemEvent,
    ) -> HarnessEvent {
        crate::provider::test_support::native_event(
            address.turn.scope.clone(),
            forge_provider_api::ProviderEvent::Item {
                thread_id: address.turn.thread_id,
                turn_id: address.turn.turn_id,
                item_id: address.item_id,
                event,
            },
        )
    }

    /// Retain real admitted native work independently of its foreground result waiter.
    struct AdmittedWork {
        _session: crate::provider::test_support::ProviderTestSession,
        registry: super::super::SessionExecutionRegistry,
        _engine: Arc<super::super::SessionExecution>,
        provider: Arc<crate::provider::Provider>,
        scope: crate::provider::InvocationScope,
        result: tokio::task::JoinHandle<
            std::result::Result<crate::provider::ProviderCompletion, ProviderError>,
        >,
        // Declared last: fields drop in order, and Windows cannot delete files still open.
        _directory: Arc<tempfile::TempDir>,
    }

    impl AdmittedWork {
        /// Admit a cancellable invocation and await its real native Started boundary.
        async fn start() -> Result<Self> {
            use crate::session::SessionStore;
            use crate::storage::{SqliteStore, test};

            let directory = Arc::new(tempfile::tempdir()?);
            let workspace = directory.path().to_string_lossy().into_owned();
            let scope = {
                let mut history = SqliteStore::open(directory.path())?;
                history.save_session(&test::session("session", &workspace))?;
                let mut exchange = test::running_exchange("exchange");
                history.save_allocated_exchange_opening(&mut exchange, None, None)?;
                test::allocate_fixture_turn(&history, &exchange, 1)?.scope
            };
            let trace = Arc::new(crate::trace::TraceStore::open(directory.path())?);
            let store = crate::provider::submission::SubmissionStore::open(
                directory.path(),
                trace.clone(),
            )?;
            let started = Arc::new(tokio::sync::Semaphore::new(0));
            let entered = started.clone();
            let native = crate::provider::test_support::EventFixtureProvider::new(
                forge_provider_api::ProviderDescriptor {
                    kind: forge_providers::registry::nonselectable_id()
                        .expect("registry supplies fixture identity"),
                    label: "Watchdog collection fixture".into(),
                    capability: Default::default(),
                },
                move |request, _sink, start, mut cancelled| {
                    let entered = entered.clone();
                    async move {
                        start.observed(1).await?;
                        entered.add_permits(1);
                        loop {
                            if *cancelled.borrow_and_update() {
                                break;
                            }
                            if cancelled.changed().await.is_err() {
                                return Err(ProviderError::MutationUnconfirmed);
                            }
                        }
                        Ok(crate::provider::test_support::native_result(
                            &request,
                            forge_provider_api::turn::TurnOutcome::Interrupted,
                        ))
                    }
                },
            );
            let session = crate::provider::test_support::ProviderTestSession::from_native_in(
                native,
                directory.clone(),
            )?;
            let provider = session.provider_handle();
            let registry = super::super::SessionExecutionRegistry::new(provider.clone(), trace);
            let engine = registry.owner(scope.owner().clone()).await?;
            let input = crate::provider::ProviderRequest {
                dispatch: forge_provider_api::submission::DispatchTracker::default(),
                execution_owner: Some(scope.owner().clone()),
                harness_session_id: scope.owner().session_id().to_string(),
                workspace,
                input: crate::provider::ProviderInput::from_user_text("timeout fixture"),
                mode: crate::provider::PromptMode::Chat,
                model: "default".into(),
                effort: "default".into(),
                context_window: None,
                service_tier: Default::default(),
                access: Default::default(),
                approval_mode: crate::session::ApprovalMode::Ask,
                provider_session_id: None,
                submission: None,
                pending_inputs: Default::default(),
                pending_message_ids: Vec::new(),
                recovered_input: Default::default(),
                control_context: None,
                child_agent: None,
            };
            let (sink, _events) = crate::provider::events::channel(scope.clone());
            let running = engine.clone();
            let mut result =
                tokio::spawn(async move { running.run_once(input, sink, &store).await });
            tokio::select! {
                started = crate::provider::test_support::wait_gate(&started) => started?,
                outcome = &mut result => anyhow::bail!("timeout fixture settled before native start: {:?}", outcome?),
            }
            Ok(Self {
                _directory: directory,
                _session: session,
                registry,
                _engine: engine,
                provider,
                scope,
                result,
            })
        }
    }

    /// Create a tool start observation in the given invocation.
    fn tool_started(scope: &crate::provider::InvocationScope, item: &str) -> Result<HarnessEvent> {
        Ok(tool_observation(
            crate::provider::ToolAddress {
                turn: crate::provider::TurnAddress {
                    scope: scope.clone(),
                    thread_id: scope.owner().thread_id(),
                    turn_id: scope.turn_id()?,
                },
                item_id: forge_provider_api::ItemId::new(item)?,
            },
            forge_provider_api::message::ItemEvent::Tool {
                event: forge_provider_api::tool::ToolItemEvent::ExecutionStarted,
            },
        ))
    }

    /// Create a one-second watchdog under the paused clock.
    fn one_second_watchdog() -> Result<Arc<crate::provider::tool_timeout::ToolWatchdog>> {
        Ok(Arc::new(crate::provider::tool_timeout::ToolWatchdog::new(
            crate::session::InputTimeout {
                amount: 1,
                unit: crate::session::TimeoutUnit::S,
            },
        )?))
    }

    /// A live foreground is the inbox's only consumer: the session-wide intake sees nothing
    /// to drain while the claim holds, and is woken to drain the remainder when it ends.
    ///
    /// A native child's events once reached both consumers. The foreground queued 116 through
    /// 130 behind its publication acknowledgments while the intake applied 131 directly, so the
    /// child's record refused every earlier event as a sequence regression.
    #[tokio::test]
    async fn foreground_claim_keeps_the_intake_off_the_inbox_until_it_ends() -> Result<()> {
        use futures_util::FutureExt;
        let inbox = Arc::new(SessionObservationInbox::default());
        let child = crate::provider::InvocationScope::new(
            crate::provider::ThreadOwner::root("session"),
            "exchange",
        );
        let claim = inbox.claim_for_foreground();
        inbox.push(tool_started(&child, "earlier")?)?;
        inbox.push(tool_started(&child, "later")?)?;
        assert!(
            inbox.has_pending()?,
            "the foreground must still see its events"
        );
        assert!(!inbox.has_unclaimed_pending()?);
        let intake = inbox.unclaimed_notified();
        tokio::pin!(intake);
        assert!(
            intake.as_mut().now_or_never().is_none(),
            "the intake woke beside a foreground"
        );
        let earlier = inbox.drain_up_to(1)?;
        assert_eq!(earlier.len(), 1);
        drop(claim);
        intake.await?;
        assert!(inbox.has_unclaimed_pending()?);
        assert_eq!(inbox.drain()?.len(), 1);
        Ok(())
    }

    /// A continuation runs under a successor invocation of the same exchange, and its hung tool
    /// must still reach the foreground's deadline.
    #[tokio::test(start_paused = true)]
    async fn successor_invocation_tools_reach_the_exchange_watchdog() -> Result<()> {
        let inbox = SessionObservationInbox::default();
        let watchdog = one_second_watchdog()?;
        let initial = crate::provider::InvocationScope::new(
            crate::provider::ThreadOwner::root("session"),
            "exchange",
        );
        inbox.watch_tools(&initial, &watchdog)?;
        let successor = crate::provider::InvocationScope::new(initial.owner().clone(), "exchange");
        assert_ne!(successor.turn_id, initial.turn_id);
        inbox.push(tool_started(&successor, "continuation-tool")?)?;
        tokio::time::advance(std::time::Duration::from_secs(2)).await;
        let expired = watchdog.expired().await?;
        assert_eq!(
            expired.map(|timeout| timeout.address.turn.scope),
            Some(successor)
        );
        Ok(())
    }

    /// A newer foreground retires the previous watchdog, so its parked monitor ends.
    #[tokio::test(start_paused = true)]
    async fn newer_foreground_retires_the_previous_idle_watchdog() -> Result<()> {
        let inbox = SessionObservationInbox::default();
        let previous = one_second_watchdog()?;
        let first = crate::provider::InvocationScope::new(
            crate::provider::ThreadOwner::root("session"),
            "first-exchange",
        );
        inbox.watch_tools(&first, &previous)?;
        assert!(!previous.finish_foreground()?);
        let mut resumed = Box::pin(previous.resumed());
        assert!(futures_util::poll!(resumed.as_mut()).is_pending());
        let second = crate::provider::InvocationScope::new(
            crate::provider::ThreadOwner::root("session"),
            "second-exchange",
        );
        inbox.watch_tools(&second, &one_second_watchdog()?)?;
        assert!(
            !resumed.await?,
            "the retired watchdog's monitor must stop waiting"
        );
        assert!(previous.expired().await?.is_none());
        Ok(())
    }

    /// Preserve typed loss and still cancel native work when timeout publication meets a full inbox.
    #[tokio::test(start_paused = true)]
    async fn timeout_cancels_native_work_even_when_publication_is_full() -> Result<()> {
        let work = AdmittedWork::start().await?;
        let scope = work.scope.clone();
        let inbox = Arc::new(SessionObservationInbox::default());
        let watchdog = one_second_watchdog()?;
        inbox.watch_tools(&scope, &watchdog)?;
        inbox.push(tool_started(&scope, "stalled")?)?;
        let event_count = forge_protocol::MAX_PENDING_FRAMES;
        // Seed the accepted prefix directly so only the watchdog's publication exercises overflow.
        inbox.pending.lock().unwrap().resize_with(event_count, || {
            OwnerObservation::Event(notice(scope.clone().into(), "accepted output"))
        });
        inbox.start_tool_monitor(scope, watchdog, work.provider.clone())?;
        tokio::time::advance(std::time::Duration::from_secs(1)).await;
        let cancellation = work.result.await?;
        assert!(
            matches!(cancellation, Err(ProviderError::Interrupted)),
            "{cancellation:?}"
        );
        wait_for_close(&inbox.closed, &inbox.monitor_closed).await;
        assert_eq!(inbox.drain()?.len(), event_count);
        let failure = inbox.drain().unwrap_err();
        assert!(
            matches!(
                failure,
                crate::provider::ProviderError::Observation(
                    forge_provider_api::lifecycle::ObservationFailure::Overflow
                )
            ),
            "{failure:#}"
        );
        let error = inbox.retire_background().await.unwrap_err();
        let crate::provider::ProviderError::Cleanup(cleanup) = error else {
            panic!("expected typed watchdog cleanup failure: {error:#}");
        };
        assert!(matches!(
            cleanup.observation(),
            forge_provider_api::lifecycle::ObservationFailure::Overflow
        ));
        assert!(
            matches!(cleanup.collection(), [forge_provider_api::error::CleanupFailure::Failed(error)]
            if matches!(error.as_ref(), crate::provider::ProviderError::Observation(forge_provider_api::lifecycle::ObservationFailure::Overflow)))
        );
        assert!(inbox.retire_background().await.is_err());
        work.registry.close().await?;
        work.provider.shutdown().await?;
        Ok(())
    }
}
