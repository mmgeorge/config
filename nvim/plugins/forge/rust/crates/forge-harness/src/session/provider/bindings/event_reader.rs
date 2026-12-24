use forge_provider_api::{ProviderEvent, events::ProviderEventStream};
use forge_provider_bindings::{binding::is_native_child_observation, observation::WatermarkProgress};

use super::super::{HarnessEvent, NativeEventSource};
use super::native_binding::NativeBindingLifetime;
use super::*;

/// The single stream for this thread and the signals for each endpoint closing.
pub(crate) struct ThreadEvents {
    pub(crate) stream: super::super::events::HarnessEventStream,
    pub(crate) binding_loss: watch::Receiver<bool>,
    pub(crate) stop: StopReading,
}

/// Tell the provider when the session deliberately stops reading events.
#[derive(Clone)]
pub(crate) struct StopReading(pub(super) Arc<std::sync::atomic::AtomicBool>);

impl StopReading {
    /// Announce the stop before the session releases its event receiver.
    pub(crate) fn announce(&self) {
        self.0.store(true, std::sync::atomic::Ordering::Release);
    }
}

/// Check binding identity before forwarding an event without reinterpreting its lifecycle.
pub(super) async fn relay_events(
    identity: ThreadIdentity,
    mut events: ProviderEventStream,
    thread: Arc<ProviderThread>,
    lifetime: Arc<NativeBindingLifetime>,
    mut stopping: tokio::sync::watch::Receiver<Option<forge_provider_api::EventSequence>>,
) -> Result<(), ProviderError> {
    let binding = &lifetime.binding;
    let collection = &lifetime.collection;
    struct ClosedObservation(Arc<ProviderThread>);
    impl Drop for ClosedObservation {
        fn drop(&mut self) {
            let mut state = self
                .0
                .observation
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            state.close();
            drop(state);
            self.0.changed.notify_waiters();
        }
    }
    let _closed = ClosedObservation(thread.clone());
    let sender = &thread.sender;
    loop {
        if let Some(boundary) = *stopping.borrow_and_update()
            && thread
                .observation
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .forwarded()
                >= boundary
        {
            return Ok(());
        }
        let changed = collection.changed();
        tokio::pin!(changed);
        changed.as_mut().enable();
        let received = tokio::select! {
            biased;
            _ = stopping.changed() => None,
            received = events.recv() => Some(received),
            _ = &mut changed => None,
        };
        let Some(received) = received else {
            continue;
        };
        match received {
            Ok(Some(observation))
                if stopping
                    .borrow()
                    .is_some_and(|boundary| observation.sequence > boundary) =>
            {
                return Ok(());
            }
            Ok(Some(observation)) if &observation.binding_id == binding => {
                let registration = match &observation.event {
                    ProviderEvent::Agent {
                        event: forge_provider_api::AgentEvent::Interaction(interaction),
                        ..
                    } => events.registrations().registered_turn(&interaction.turn_id),
                    ProviderEvent::Turn { turn_id, .. }
                    | ProviderEvent::Item { turn_id, .. }
                    | ProviderEvent::Thread {
                        event:
                            forge_provider_api::ThreadEvent::CompactionUpdated {
                                turn_id: Some(turn_id),
                                ..
                            },
                        ..
                    } => events.registrations().registered_turn(turn_id),
                    ProviderEvent::Provider {
                        event: forge_provider_api::ProviderConnectionEvent::Warning(warning),
                    } => match &warning.scope {
                        forge_provider_api::WarningScope::Turn { turn_id, .. }
                        | forge_provider_api::WarningScope::Item { turn_id, .. } => {
                            events.registrations().registered_turn(turn_id)
                        }
                        forge_provider_api::WarningScope::Provider
                        | forge_provider_api::WarningScope::Thread { .. }
                        | forge_provider_api::WarningScope::Agent { .. }
                        | forge_provider_api::WarningScope::Operation { .. } => None,
                    },
                    ProviderEvent::Provider { .. }
                    | ProviderEvent::Thread { .. }
                    | ProviderEvent::Agent { .. } => None,
                };
                match &observation.event {
                    // Completed or unconfirmed compaction may have summarized away earlier context.
                    ProviderEvent::Thread {
                        thread_id,
                        event: forge_provider_api::ThreadEvent::CompactionUpdated { compaction, .. },
                    } if thread_id == &identity.thread_id()
                        && matches!(
                            compaction.state,
                            forge_provider_api::CompactionState::Completed
                                | forge_provider_api::CompactionState::Unconfirmed
                        ) =>
                    {
                        thread.clear_context();
                    }
                    _ => {}
                }
                let registered_thread = match &observation.event {
                    ProviderEvent::Thread { thread_id, .. } => events
                        .registrations()
                        .thread_registered(thread_id)
                        .then(|| ThreadIdentity::from_thread_id(thread_id).ok())
                        .flatten()
                        .map(|identity| (thread_id.clone(), identity)),
                    ProviderEvent::Provider {
                        event: forge_provider_api::ProviderConnectionEvent::Warning(warning),
                    } => match &warning.scope {
                        forge_provider_api::WarningScope::Thread { thread_id } => events
                            .registrations()
                            .thread_registered(thread_id)
                            .then(|| ThreadIdentity::from_thread_id(thread_id).ok())
                            .flatten()
                            .map(|identity| (thread_id.clone(), identity)),
                        forge_provider_api::WarningScope::Provider
                        | forge_provider_api::WarningScope::Turn { .. }
                        | forge_provider_api::WarningScope::Item { .. }
                        | forge_provider_api::WarningScope::Agent { .. }
                        | forge_provider_api::WarningScope::Operation { .. } => None,
                    },
                    ProviderEvent::Provider { .. }
                    | ProviderEvent::Turn { .. }
                    | ProviderEvent::Item { .. }
                    | ProviderEvent::Agent { .. } => None,
                };
                if matches!(
                    &observation.event,
                    ProviderEvent::Provider {
                        event: forge_provider_api::ProviderConnectionEvent::Unavailable(_)
                    }
                ) && let Some(registry) = thread
                    .observation
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .ownership()
                {
                    registry
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner)
                        .retire();
                }
                let resolved = (|| {
                    let state = thread
                        .observation
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner);
                    if observation.sequence <= state.published() {
                        return Err(EventSendError::InvalidTransportData);
                    }
                    let registry = state.ownership()
                        .ok_or(EventSendError::InvalidTransportData)?;
                    let mut threads = registry.lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner);
                    if let Some((reported_id, reported_thread)) = registered_thread {
                        threads.learn_thread_owner(&reported_id, reported_thread)?;
                    }
                    if let Some(address) = registration {
                        threads.admit_child(address)?;
                    }
                    threads.resolve(&observation.binding_id, &observation.event)
                })();
                let scope = match resolved {
                    Ok(scope) => scope,
                    // Unlinked child traffic cannot acquire the active parent's scope.
                    // Account for its sequence so a later close can still drain.
                    Err(_) if is_native_child_observation(&identity, &observation.event) => {
                        let mut state = thread
                            .observation
                            .lock()
                            .unwrap_or_else(std::sync::PoisonError::into_inner);
                        if observation.sequence <= state.published() {
                            return Err(EventSendError::InvalidTransportData.into());
                        }
                        state.discard_child(observation.sequence);
                        drop(state);
                        thread.changed.notify_waiters();
                        continue;
                    }
                    Err(error) => {
                        let _ = sender.send(Err(error.clone()));
                        return lifetime.retire_failed_observer(error.into()).await;
                    }
                };
                let skill_read = match thread.skill_read(&scope, &observation.event).await {
                    Ok(read) => read,
                    Err(error) => {
                        let _ = sender.send(Err(error.clone()));
                        return lifetime.retire_failed_observer(error.into()).await;
                    }
                };
                // Publish the position and its metadata only now, after every fallible step, so
                // the close watermark names only positions sent to the session.
                // Retain metadata first so the session can consume it on receipt.
                {
                    let metadata = binding_metadata(&observation.event, &identity);
                    let mut state = thread
                        .observation
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner);
                    state.publish(observation.sequence, metadata);
                }
                if sender
                    .send(Ok(QueueItem::Event(HarnessEvent::Native {
                        source: NativeEventSource {
                            binding_id: observation.binding_id,
                            sequence: observation.sequence,
                        },
                        scope,
                        event: Box::new(observation.event),
                    })))
                    .is_err()
                {
                    return lifetime.reader_closed(&thread).await;
                }
                thread.observation
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner)
                    .mark_forwarded(observation.sequence);
                thread.changed.notify_waiters();
                if let Some(read) = skill_read
                    && sender.send(Ok(QueueItem::Event(read))).is_err()
                {
                    return lifetime.reader_closed(&thread).await;
                }
            }
            Ok(Some(_)) => {
                let failure = forge_provider_api::lifecycle::ExecutionError::ownership_conflict();
                let error = EventSendError::Execution(failure);
                let _ = sender.send(Err(error.clone()));
                return lifetime.retire_failed_observer(error.into()).await;
            }
            Ok(None) | Err(EventSendError::Closed)
                if collection.lost() || lifetime.is_retiring() =>
            {
                return Ok(());
            }
            Ok(None) => {
                let error = EventSendError::Closed;
                let _ = sender.send(Err(error.clone()));
                return lifetime.retire_failed_observer(error.into()).await;
            }
            Err(error) => {
                let _ = sender.send(Err(error.clone()));
                return lifetime.retire_failed_observer(error.into()).await;
            }
        }
    }
}

impl ProviderThread {
    /// Attach confirmed skill reads to their source tool, skipping streamed message deltas.
    async fn skill_read(
        &self,
        scope: &forge_provider_api::EventScope,
        event: &ProviderEvent,
    ) -> Result<Option<HarnessEvent>, EventSendError> {
        use forge_provider_api::{ItemEvent, ToolItemEvent};
        let ProviderEvent::Item { thread_id, turn_id, item_id, event } = event else {
            return Ok(None);
        };
        if !matches!(event, ItemEvent::Started(_) | ItemEvent::Completed(_)
            | ItemEvent::Tool { event: ToolItemEvent::DescriptorUpdated(_) })
        {
            return Ok(None);
        }
        let Some(invocation) = scope.invocation() else { return Ok(None) };
        let turn = self.invocations.lock().await.get(&invocation.turn_id).cloned();
        let Some(reads) = turn.as_ref().and_then(|turn| turn.skill_reads.as_ref()) else {
            return Ok(None);
        };
        let read = reads.lock()
            .map_err(|_| EventSendError::transport(std::sync::PoisonError::new(())))?
            .record(thread_id, turn_id, item_id, event);
        Ok((!read.is_empty()).then(|| HarnessEvent::Host {
            scope: scope.clone(),
            event: super::super::HostEvent::SkillRead {
                thread_id: thread_id.clone(),
                turn_id: turn_id.clone(),
                item_id: item_id.clone(),
                read,
            },
        }))
    }
}

/// Wait for a captured binding to consume its promised event position.
pub(super) async fn wait_for_watermark(
    thread: &ProviderThread,
    watermark: forge_provider_api::EventSequence,
) -> Result<(), ProviderError> {
    match wait_for_consumption(thread, watermark).await? {
        WatermarkProgress::Consumed => Ok(()),
        WatermarkProgress::Abandoned => Err(ProviderError::Execution(
            forge_provider_api::lifecycle::ExecutionError::EventStreamClosed,
        )),
    }
}

/// Wait for the session to consume events through `watermark`.
///
/// Return [`WatermarkProgress::Abandoned`] when the session rejects a position at or past the
/// watermark or drops its receiver. This releases a close waiting with the thread lock held.
/// Keep waiting on the captured binding even when the session's binding changes.
pub(super) async fn wait_for_consumption(
    thread: &ProviderThread,
    watermark: forge_provider_api::EventSequence,
) -> Result<WatermarkProgress, ProviderError> {
    loop {
        let notified = thread.changed.notified();
        tokio::pin!(notified);
        notified.as_mut().enable();
        {
            let state = thread
                .observation
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            if let Some(progress) = state.watermark_progress(watermark)? {
                return Ok(progress);
            }
            if thread.sender.is_closed() {
                return Ok(WatermarkProgress::Abandoned);
            }
        }
        tokio::select! {
            () = &mut notified => {}
            () = thread.sender.closed() => {}
        }
    }
}

impl Provider {
    /// Take the thread's only consumer before opening the provider or sending input.
    pub(crate) async fn session_events(
        &self,
        identity: ThreadIdentity,
    ) -> Result<ThreadEvents, ProviderError> {
        let _admission = self.provider_shared().await;
        let _thread_lock = self.lock_thread_shared(&identity).await;
        if self.closed.load(std::sync::atomic::Ordering::Acquire) {
            return Err(failure(
                ProviderOperation::ThreadClose,
                ProviderErrorKind::Rejected,
            ));
        }
        let thread = self.thread(identity).await;
        let result = thread.receiver.lock().await.take();
        result.ok_or_else(|| {
            ProviderError::from(ProviderOperationError::new(
                ProviderOperation::ThreadClose,
                ProviderErrorKind::Rejected,
            ))
        })
    }

    /// Apply a consumed event's binding metadata and release watermark waiters.
    pub(crate) async fn event_consumed(&self, source: &NativeEventSource) -> Result<(), ProviderError> {
        let thread = self.thread_for_binding(&source.binding_id).await?;
        let mut state = thread
            .observation
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if !state.consume(source.sequence)? {
            return Ok(());
        }
        drop(state);
        thread.changed.notify_waiters();
        Ok(())
    }

    /// Discard a refused event's metadata and unblock waiters for that stream position.
    pub(crate) async fn event_rejected(&self, source: &NativeEventSource) -> Result<(), ProviderError> {
        let thread = self.thread_for_binding(&source.binding_id).await?;
        let mut state = thread
            .observation
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if !state.reject(source.sequence)? {
            return Ok(());
        }
        drop(state);
        thread.changed.notify_waiters();
        Ok(())
    }

    /// Wait for authoritative event consumption through an operation's publication boundary.
    pub(crate) async fn wait_watermark(
        &self,
        identity: &ThreadIdentity,
        watermark: forge_provider_api::EventSequence,
    ) -> Result<(), ProviderError> {
        let thread = self
            .threads
            .lock()
            .await
            .get(identity)
            .cloned()
            .ok_or_else(|| {
                failure(
                    ProviderOperation::ThreadClose,
                    ProviderErrorKind::SessionMissing,
                )
            })?;
        wait_for_watermark(&thread, watermark).await
    }

    /// Find the thread that still receives events from this binding's registry.
    async fn thread_for_binding(
        &self,
        binding: &BindingId,
    ) -> Result<Arc<ProviderThread>, ProviderError> {
        let original = self.binding_collection.registry(binding)?;
        let threads = self.threads.lock().await;
        threads
            .values()
            .find(|thread| {
                thread.open_binding
                    .get()
                    .is_some_and(|bound| &bound.binding.id == binding)
                    && thread
                        .observation
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner)
                        .ownership()
                        .is_some_and(|ownership| Arc::ptr_eq(ownership, &original))
            })
            .cloned()
            .ok_or_else(|| {
                ProviderError::Execution(
                    forge_provider_api::lifecycle::ExecutionError::ownership_conflict(),
                )
            })
    }

    /// Read durable identity already published by open or an ordered binding observation.
    pub async fn retained_session_id(
        &self,
        identity: &ThreadIdentity,
    ) -> Option<forge_provider_api::ProviderSessionId> {
        self.threads.lock().await.get(identity).and_then(|thread| {
            thread.observation
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .identity()
                .cloned()
        })
    }
}
