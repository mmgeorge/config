use std::collections::{HashMap, VecDeque};
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex, Weak};

use tokio::sync::Notify;

use crate::session::provider::events::QueueItem;
use crate::session::provider::tool_admission::ToolAdmission;
use crate::session::provider::{HarnessEvent, ProviderError};
use forge_provider_bindings::event_status::EventStreamEnd;
pub(crate) use forge_provider_bindings::event_status::NativeAvailability;
use forge_provider_bindings::event_status::{BindingEventStatus, event_queue_poisoned};

type Result<T> = std::result::Result<T, ProviderError>;

/// Retain provider events until the session can apply them.
#[derive(Default)]
pub(crate) struct EventQueue {
    pending: Mutex<VecDeque<QueueItem>>,
    ready: Notify,
    /// In-flight calls consuming this queue directly.
    call_claims: AtomicUsize,
    /// Wakes the session-wide intake when events arrive or the last call claim ends.
    unclaimed_ready: Notify,
    closed: AtomicBool,
    binding_lost: AtomicBool,
    status: BindingEventStatus,
    // One queue belongs to one binding. Its child and follow-up calls
    // share the parent exchange fence, while individual grants retain the full turn.
    admissions: Mutex<HashMap<forge_provider_api::ExchangeId, Weak<ToolAdmission>>>,
}

impl EventQueue {
    /// Determine whether native instance disposal retired the binding.
    pub(crate) fn binding_lost(&self) -> bool {
        self.binding_lost.load(Ordering::Acquire)
    }

    /// Record retirement before waking the call waiter or closing the queue.
    pub(super) fn mark_binding_lost(&self) {
        self.binding_lost.store(true, Ordering::Release);
    }

    /// Match only the native loss already owned by the binding.
    pub(crate) fn is_terminal_failure(&self, error: &crate::error::HarnessError) -> bool {
        let Some(EventStreamEnd::Lost { failure }) = self.end() else {
            return false;
        };
        error.chain().any(|cause| {
            cause.downcast_ref::<forge_provider_api::lifecycle::ExecutionError>() == Some(&failure)
        })
    }

    /// Get terminal ownership evidence after the accepted event prefix has drained.
    pub(crate) fn end(&self) -> Option<EventStreamEnd> {
        if !self.is_closed() {
            return None;
        }
        self.status.end()
    }

    /// Get the last accepted native availability boundary.
    pub(crate) fn configuration_availability(&self) -> Option<NativeAvailability> {
        self.status.configuration_availability()
    }

    /// Retain only an actual closed binding generation.
    pub(crate) fn record_retired_binding(
        &self,
        binding: forge_provider_api::BindingId,
    ) -> Result<()> {
        self.status.record_retired_binding(binding)
    }

    /// Publish collected resource ownership without inventing a turn result.
    pub(crate) fn close_collected(&self) {
        self.status.closed();
        self.close();
    }
    /// Close the queue only after the native thread stops sending events.
    pub(crate) fn close(&self) {
        let _pending = self
            .pending
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        self.closed.store(true, Ordering::Release);
        self.ready.notify_waiters();
        self.unclaimed_ready.notify_waiters();
    }

    /// Report whether the native event stream ended.
    pub(crate) fn is_closed(&self) -> bool {
        self.closed.load(Ordering::Acquire)
    }

    /// Retain the first terminal failure until preceding events drain.
    pub(crate) fn fail(&self, failure: forge_provider_api::lifecycle::ExecutionError) {
        self.status.fail(failure);
        self.ready.notify_waiters();
    }

    /// Queue an event before waking the session or active turn.
    pub(crate) fn push(&self, event: HarnessEvent) -> Result<()> {
        self.push_item(QueueItem::Event(event))
    }

    /// Record tool progress once, even when the active turn closes while routing this event.
    pub(super) fn send_to_turn(
        &self,
        sink: &crate::session::provider::HarnessEventSink,
        item: QueueItem,
    ) -> Result<()> {
        sink.validate_scope(&item)?;
        if let QueueItem::Event(event) = &item {
            self.update_tool_admission(event)
                .map_err(forge_provider_api::events::EventSendError::transport)?;
        }
        if let Some(item) = sink.send_scoped(item)? {
            self.enqueue(item)?;
        }
        Ok(())
    }

    /// Preserve events and input acknowledgments in one ordered session event queue.
    pub(crate) fn push_item(&self, item: QueueItem) -> Result<()> {
        match &item {
            QueueItem::Event(event) => self.update_tool_admission(event)?,
            QueueItem::HostFileChange { scope, change, .. } => {
                if scope != &change.scope {
                    return Err(ProviderError::Execution(
                        forge_provider_api::ExecutionError::ownership_conflict(),
                    ));
                }
            }
            QueueItem::InputAccepted(_) => {}
        }
        self.enqueue(item)
    }

    fn enqueue(&self, item: QueueItem) -> Result<()> {
        let mut pending = self.pending.lock().map_err(|_| event_queue_poisoned())?;
        if self.is_closed() {
            return Err(event_queue_poisoned());
        }
        // Merging the last two queued output deltas needs no additional slot.
        if !pending
            .back_mut()
            .is_some_and(|last| last.coalesce_output(&item))
        {
            if pending.len() == forge_protocol::MAX_PENDING_FRAMES {
                return Err(ProviderError::Execution(
                    forge_provider_api::lifecycle::ExecutionError::EventStreamOverflow,
                ));
            }
            if let QueueItem::Event(HarnessEvent::Native { source, event, .. }) = &item {
                self.status
                    .accept(&source.binding_id, source.sequence, event);
            }
            pending.push_back(item);
        }
        drop(pending);
        self.ready.notify_one();
        self.notify_unclaimed();
        Ok(())
    }

    /// Record tool activity before publishing the event to the session.
    fn update_tool_admission(&self, event: &HarnessEvent) -> Result<()> {
        if let HarnessEvent::Native { scope, .. } = event
            && let Some(scope) = scope.invocation()
            && let Some(admission) = self.tool_admission(scope)?
        {
            admission.apply_event(event).map_err(|error| {
                crate::session::provider::lifecycle_error::classify(
                    forge_provider_api::error::ProviderOperation::TurnStart,
                    error,
                )
            })?;
        }
        Ok(())
    }

    /// Get the active exchange's tool admission for permission checks and workspace writes.
    pub(crate) fn tool_admission(
        &self,
        scope: &crate::session::provider::InvocationScope,
    ) -> Result<Option<Arc<ToolAdmission>>> {
        Ok(self
            .admissions
            .lock()
            .map_err(|_| event_queue_poisoned())?
            .get(&scope.exchange_id)
            .and_then(Weak::upgrade))
    }

    /// Track a call exchange's tool admission without extending its lifetime.
    pub(crate) fn watch_tools(
        &self,
        scope: &crate::session::provider::InvocationScope,
        admission: &Arc<ToolAdmission>,
    ) -> Result<()> {
        let mut admissions = self.admissions.lock().map_err(|_| event_queue_poisoned())?;
        admissions.retain(|_, admission| admission.strong_count() > 0);
        admissions.insert(scope.exchange_id.clone(), Arc::downgrade(admission));
        Ok(())
    }

    /// Close the queue when the native thread retires.
    pub(crate) fn retire(&self) -> Result<()> {
        self.close();
        self.admissions
            .lock()
            .map_err(|_| event_queue_poisoned())?
            .clear();
        Ok(())
    }

    /// Take queued events in provider order without holding the lock during delivery.
    pub(crate) fn drain(&self) -> Result<Vec<QueueItem>> {
        self.drain_up_to(usize::MAX)
    }

    /// Take only the prefix that fits its next owner, preserving sticky failure until a nonzero drain.
    pub(crate) fn drain_up_to(&self, limit: usize) -> Result<Vec<QueueItem>> {
        if limit == 0 {
            return Ok(Vec::new());
        }
        let events: Vec<_> = {
            let mut pending = self.pending.lock().map_err(|_| event_queue_poisoned())?;
            let count = limit.min(pending.len());
            pending.drain(..count).collect()
        };
        if events.is_empty() && self.is_closed() {
            self.status.report_failure()?;
        }
        Ok(events)
    }

    /// Require pending events and their error to be consumed before replacing the owner.
    pub(crate) fn ready_for_replacement(&self) -> Result<bool> {
        let empty = self
            .pending
            .lock()
            .map_err(|_| event_queue_poisoned())?
            .is_empty();
        let settled = self.status.failure_settled()?;
        Ok(self.is_closed() && empty && settled)
    }

    /// Check for work before the idle collector waits for session state ownership.
    pub(crate) fn has_pending(&self) -> Result<bool> {
        let pending = !self
            .pending
            .lock()
            .map_err(|_| event_queue_poisoned())?
            .is_empty();
        Ok(pending || (self.is_closed() && self.status.failed()?))
    }

    /// Give the provider call sole access to drain the queue until the claim drops.
    ///
    /// A call drains this queue into its own queue and applies one event per editor update
    /// acknowledgment, while the session-wide intake drains it directly. With both consuming, the
    /// intake applied a native child's later events while the call still held its earlier
    /// ones, and the child's record then refused the earlier events as a sequence regression.
    pub(crate) fn claim_for_call(self: &Arc<Self>) -> EventQueueClaim {
        self.call_claims.fetch_add(1, Ordering::AcqRel);
        EventQueueClaim {
            queue: Arc::clone(self),
        }
    }

    /// Wake the session intake only when no call consumes the queue directly.
    fn notify_unclaimed(&self) {
        if !self.call_claimed() {
            self.unclaimed_ready.notify_one();
        }
    }

    /// Check whether a call currently consumes this queue.
    ///
    /// A closed queue receives no further events, so its remainder no longer races a
    /// call's queue; any owner may drain it, as replacing a closed generation requires.
    pub(crate) fn call_claimed(&self) -> bool {
        self.call_claims.load(Ordering::Acquire) != 0 && !self.is_closed()
    }

    /// Report pending work for the session-wide intake, which waits while a call consumes.
    pub(crate) fn has_unclaimed_pending(&self) -> Result<bool> {
        if self.call_claimed() {
            return Ok(false);
        }
        self.has_pending()
    }

    /// Wait until the session-wide intake may drain: events are pending and no call
    /// consumes them, or the queue closed.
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
            .map_err(|_| event_queue_poisoned())?
            .is_empty()
        {
            return Ok(());
        }
        notified.await;
        Ok(())
    }
}

/// Hold a call's sole consumption of the session queue; dropping it hands any events
/// left behind back to the session-wide intake.
pub(crate) struct EventQueueClaim {
    queue: Arc<EventQueue>,
}

impl Drop for EventQueueClaim {
    fn drop(&mut self) {
        self.queue.call_claims.fetch_sub(1, Ordering::AcqRel);
        self.queue.unclaimed_ready.notify_one();
    }
}

#[cfg(test)]
mod tests {
    use crate::session::provider::ThreadScope;

    use super::*;
    use crate::error::Result;

    /// Create an thread-scoped tool item for queue fixtures.
    fn tool_event(
        address: forge_exchange::turn::ToolAddress,
        event: forge_provider_api::message::ItemEvent,
    ) -> HarnessEvent {
        crate::session::provider::test_support::native_event(
            address.turn.scope.clone(),
            forge_provider_api::ProviderEvent::Item {
                thread_id: address.turn.thread_id,
                turn_id: address.turn.turn_id,
                item_id: address.item_id,
                event,
            },
        )
    }

    /// Create a tool start item in the given invocation.
    fn tool_started(
        scope: &crate::session::provider::InvocationScope,
        item: &str,
    ) -> Result<HarnessEvent> {
        Ok(tool_event(
            forge_exchange::turn::ToolAddress {
                turn: crate::session::provider::TurnAddress {
                    scope: scope.clone(),
                    thread_id: scope.thread_id().clone(),
                    turn_id: scope.turn_id.clone(),
                },
                item_id: forge_provider_api::ItemId::new(item)?,
            },
            forge_provider_api::message::ItemEvent::Tool {
                event: forge_provider_api::tool::ToolItemEvent::ExecutionStarted,
            },
        ))
    }

    /// A live call is the queue's only consumer: the session-wide intake sees nothing
    /// to drain while the claim holds, and is woken to drain the remainder when it ends.
    ///
    /// A native child's events once reached both consumers. The call queued 116 through
    /// 130 behind its editor acknowledgements while the intake applied 131 directly, so the
    /// child's record refused every earlier event as a sequence regression.
    #[tokio::test]
    async fn prompt_reader_receives_events_before_idle_polling_resumes() -> Result<()> {
        use futures_util::FutureExt;
        let queue = Arc::new(EventQueue::default());
        let child = crate::session::provider::InvocationScope::new(
            crate::session::provider::ThreadIdentity::root("session"),
            "exchange",
        );
        let claim = queue.claim_for_call();
        queue.push(tool_started(&child, "earlier")?)?;
        queue.push(tool_started(&child, "later")?)?;
        assert!(queue.has_pending()?, "the call must still see its events");
        assert!(!queue.has_unclaimed_pending()?);
        let intake = queue.unclaimed_notified();
        tokio::pin!(intake);
        assert!(
            intake.as_mut().now_or_never().is_none(),
            "the intake woke beside a call"
        );
        let earlier = queue.drain_up_to(1)?;
        assert_eq!(earlier.len(), 1);
        drop(claim);
        intake.await?;
        assert!(queue.has_unclaimed_pending()?);
        assert_eq!(queue.drain()?.len(), 1);
        Ok(())
    }

    /// Check the private overlap between delivery and callback release. Service fixtures
    /// receive the permission answer only after this guard has already dropped.
    #[tokio::test]
    async fn finished_tool_waiting_on_permission_release_stays_closed() -> Result<()> {
        use forge_provider_api::permissions::PermissionSubject;
        use forge_provider_api::{FinishedItem, ItemEvent, ToolOutcome, ToolSnapshot};
        use futures_util::FutureExt;

        let queue = EventQueue::default();
        let scope = crate::session::provider::InvocationScope::new(
            crate::session::provider::ThreadIdentity::root("session"),
            "exchange",
        );
        let admission = Arc::new(ToolAdmission::default());
        queue.watch_tools(&scope, &admission)?;
        let item_id = forge_provider_api::ItemId::new("query")?;
        let subject = PermissionSubject::Tool(item_id.clone());
        let mut call = admission.permission_call(&scope, &subject)?.unwrap();
        call.allow();
        let drain = admission.drain_write_scope()?;
        let finished = ItemEvent::Completed(FinishedItem::ToolCall(ToolSnapshot {
            outcome: ToolOutcome::Succeeded,
            descriptor: None,
            output: None,
            changes: Default::default(),
        }));
        queue.push(tool_event(
            forge_exchange::turn::ToolAddress {
                turn: crate::session::provider::TurnAddress {
                    thread_id: scope.thread_id.clone(),
                    turn_id: scope.turn_id.clone(),
                    scope,
                },
                item_id,
            },
            finished,
        ))?;
        assert!(drain.settled().now_or_never().is_none());
        drop(call);
        drain.settled().now_or_never().unwrap()
    }
}
