//! Drain a failed provider binding and reopen its session thread.

use super::{
    Provider, ProviderError, SessionId,
    threads::{EventQueue, ProviderRuntime, RegistryError},
};
use crate::session::{
    Session,
    provider_lifecycle::{ProviderInitialization, ProviderLifecycleError},
    services::SessionServices,
};
use std::sync::Arc;
use tokio::{
    sync::{OwnedRwLockWriteGuard, OwnedSemaphorePermit, oneshot},
    task::JoinHandle,
};

type Reply = oneshot::Sender<Result<(), ProviderLifecycleError>>;

/// Bound a requested restart that waits for the owner to become idle.
///
/// The wait ends when the stopped or failed work finishes its collection. A collection that
/// never finishes once held the restart, and every prompt behind it, forever.
const REQUEST_DEADLINE: std::time::Duration = std::time::Duration::from_secs(120);
/// Bound the restart's own work, from collecting the old provider to initializing the new one.
const RESTART_DEADLINE: std::time::Duration = std::time::Duration::from_secs(60);

/// Keep the failed queue, recovery work and reply waiters until thread replacement.
#[derive(Default)]
pub(in crate::session) struct ProviderRecovery {
    target: Option<Arc<EventQueue>>,
    replies: Vec<Reply>,
    stage: Stage,
    deadline: Option<tokio::time::Instant>,
    blocked: bool,
    closing: bool,
    uncommitted: Option<RecoveryEvidence>,
    /// First failed step that requires a replacement.
    failed_step: Option<u64>,
}

#[derive(Default)]
enum Stage {
    #[default]
    Idle,
    Requested,
    Collecting(JoinHandle<Result<Lease, ProviderLifecycleError>>),
    Draining(Lease),
    Replacing(JoinHandle<Result<Replacement, ProviderLifecycleError>>),
    Initializing(JoinHandle<Result<ProviderInitialization, ProviderLifecycleError>>),
    Failed,
}

pub(in crate::session) struct Lease {
    provider: Arc<Provider>,
    registry: Arc<ProviderRuntime>,
    queue: Arc<EventQueue>,
    session_id: SessionId,
    _control: OwnedSemaphorePermit,
    retirement: OwnedRwLockWriteGuard<()>,
    configuration: tokio::sync::OwnedMutexGuard<()>,
}

pub(in crate::session) struct Replacement {
    lease: Lease,
    queue: Arc<EventQueue>,
}

/// Keep collected native evidence without publishing an uncommitted replacement.
enum RecoveryEvidence {
    Binding {
        _provider: Arc<Provider>,
        _queue: Arc<EventQueue>,
    },
    Initialized {
        _initialized: ProviderInitialization,
    },
}

/// Carry one completed job back to the owner without transferring lifecycle authority.
pub(in crate::session) enum RecoveryEvent {
    /// The restart outlived its deadline; the owner fails with the stage it stopped in.
    Deadline,
    Collected(Result<Lease, ProviderLifecycleError>),
    Replaced(Result<Replacement, ProviderLifecycleError>),
    Initialized(Result<ProviderInitialization, ProviderLifecycleError>),
}

impl ProviderRecovery {
    /// Attach a reply waiter to recovery for the selected event queue.
    pub(in crate::session) fn request(
        &mut self,
        target: Arc<EventQueue>,
        current: &Arc<EventQueue>,
        reply: Reply,
    ) {
        if self.closing {
            let _ = reply.send(Err(ProviderLifecycleError::SessionClosed));
            return;
        }
        if self.blocked {
            let _ = reply.send(Err(ProviderLifecycleError::StateUnavailable));
            return;
        }
        if !Arc::ptr_eq(&target, current) {
            let _ = reply.send(Err(ProviderLifecycleError::ProviderChanged));
            return;
        }
        if self
            .target
            .as_ref()
            .is_some_and(|current| !Arc::ptr_eq(current, &target))
        {
            let _ = reply.send(Err(ProviderLifecycleError::ProviderChanged));
            return;
        }
        self.target = Some(target);
        self.replies.push(reply);
        self.queue();
    }

    /// Preserve the first mandatory request when a failed Stop and its turn report separately.
    pub(in crate::session) fn failure_step(&self) -> Option<u64> {
        self.failed_step
    }

    /// Upgrade listener demand without resetting an existing collection deadline.
    pub(in crate::session) fn request_after_failure(
        &mut self,
        current: Arc<EventQueue>,
        step: u64,
    ) -> Option<u64> {
        if let Some(first) = self.failure_step() {
            return Some(first);
        }
        self.target.get_or_insert(current);
        self.failed_step = Some(step);
        self.queue();
        None
    }

    fn queue(&mut self) {
        if matches!(self.stage, Stage::Idle | Stage::Failed) {
            self.stage = Stage::Requested;
            self.deadline = Some(tokio::time::Instant::now() + REQUEST_DEADLINE);
        }
    }

    /// Prevent new caller/native work from overtaking a requested generation recovery.
    pub(in crate::session) fn active(&self) -> bool {
        !matches!(self.stage, Stage::Idle | Stage::Failed)
    }

    /// Keep recovery closed once the session owner begins shutdown.
    pub(in crate::session) fn is_closing(&self) -> bool {
        self.closing
    }

    /// Start resource collection only after prior owner work has settled.
    pub(in crate::session) fn advance(
        &mut self,
        quiescent: bool,
        live: &mut Session,
        services: &SessionServices,
    ) -> Result<bool, ProviderLifecycleError> {
        if self.blocked {
            return Ok(false);
        }
        if matches!(self.stage, Stage::Requested) && quiescent {
            let target = self
                .target
                .as_ref()
                .expect("requested recovery retains its queue");
            if !Arc::ptr_eq(target, &services.provider_events.current()) {
                // No recovery effect started: reject this stale request without changing the healthy replacement.
                self.finish(Err(ProviderLifecycleError::ProviderChanged));
                return Ok(true);
            }
            if self.failed_step.is_none()
                && !target.is_closed()
                && !services.view.session_cache.configuration_is_uncertain()
            {
                self.finish(Ok(()));
                return Ok(true);
            }
            if services.view.session_cache.configuration_is_uncertain() {
                live
                    .recover_pending_configuration()
                    .map_err(|_| ProviderLifecycleError::StateUnavailable)?;
            }
            let provider = live.provider_handle();
            let registry = live.provider_threads();
            let queue = target.clone();
            let session_id = SessionId::from(services.view.session_id());
            let control = services.command_lock.clone();
            let lane = services.provider.lane.clone();
            let configuration = services.view.session_cache.configuration_lane();
            self.deadline = Some(tokio::time::Instant::now() + RESTART_DEADLINE);
            self.stage = Stage::Collecting(tokio::spawn(async move {
                let control = control
                    .acquire_owned()
                    .await
                    .map_err(|_| ProviderLifecycleError::SessionClosed)?;
                let retirement = lane.write_owned().await;
                let configuration = configuration.lock_owned().await;
                match registry.fence(&session_id).await {
                    Ok(()) => {}
                    // The driver has joined. Drain its remaining events before replacement.
                    Err(ProviderError::Execution(failure)) => {
                        tracing::warn!(session_id = %session_id, %failure, "provider event stream ended");
                    }
                    Err(error @ ProviderError::Cleanup(_)) => {
                        tracing::warn!(session_id = %session_id, %error, "execution collection failed");
                        registry
                            .retire_failed_binding(&session_id, error)
                            .await
                            .map_err(ProviderLifecycleError::Provider)?;
                    }
                    Err(error) => return Err(ProviderLifecycleError::Provider(error)),
                }
                Ok(Lease {
                    provider,
                    registry,
                    queue,
                    session_id,
                    _control: control,
                    retirement,
                    configuration,
                })
            }));
        }
        if let Stage::Draining(lease) = &self.stage {
            if !lease
                .queue
                .ready_for_replacement()
                .map_err(|_| ProviderLifecycleError::ListenerUnavailable)?
            {
                // Only the session drains events from the old binding.
                let events = live.drain_session_events();
                match events {
                    Ok(events) => {
                        for event in events {
                            services
                                .editor
                                .send(event)
                                .map_err(|_| ProviderLifecycleError::StateUnavailable)?;
                        }
                    }
                    Err(error) if lease.queue.ready_for_replacement().unwrap_or(false) => {
                        services
                            .editor
                            .send(
                                forge_protocol::message::SessionEvent::new(
                                    services.view.session_id().into(),
                                    forge_protocol::contract::SessionEventName::ProviderEvent,
                                    crate::session::event::ProviderDiagnostic {
                                        code: Some("recovered_observation_failure"),
                                        text: &error.to_string(),
                                        data: None,
                                    },
                                )
                                .expect("provider diagnostic is serializable"),
                            )
                            .map_err(|_| ProviderLifecycleError::StateUnavailable)?;
                    }
                    Err(_) => return Err(ProviderLifecycleError::ListenerUnavailable),
                }
            }
            if lease
                .queue
                .ready_for_replacement()
                .map_err(|_| ProviderLifecycleError::ListenerUnavailable)?
            {
                let Stage::Draining(lease) = std::mem::replace(&mut self.stage, Stage::Idle) else {
                    unreachable!()
                };
                self.stage = Stage::Replacing(tokio::spawn(async move {
                    let classify =
                        |error: crate::session::provider::threads::RegistryError| {
                            ProviderLifecycleError::Provider(
                                crate::session::provider::lifecycle_error::classify(
                                    forge_provider_api::ProviderOperation::ThreadOpen,
                                    error.into(),
                                ),
                            )
                        };
                    let queue = match lease.registry.replace(&lease.session_id).await {
                        Ok(queue) => queue,
                        Err(RegistryError::Retirement(error)) => {
                            recover_uncollected(&lease.registry, &lease.session_id, error).await?;
                            lease
                                .registry
                                .event_queue(&lease.session_id)
                                .map_err(|error| classify(error.into()))?
                        }
                        Err(error) => return Err(classify(error)),
                    };
                    if lease.provider.session_lost() {
                        lease
                            .provider
                            .await_disposal()
                            .await
                            .map_err(|error| classify(error.into()))?;
                    }
                    Ok(Replacement { lease, queue })
                }));
            }
        }
        Ok(false)
    }

    /// Get whether resource retirement has started rather than merely being requested.
    pub(in crate::session) fn started(&self) -> bool {
        matches!(
            self.stage,
            Stage::Collecting(_)
                | Stage::Draining(_)
                | Stage::Replacing(_)
                | Stage::Initializing(_)
        )
    }

    /// Block replacement without discarding a live native recovery worker.
    pub(in crate::session) fn block(&mut self, failure: ProviderLifecycleError) {
        self.blocked = true;
        self.deadline = None;
        for reply in self.replies.drain(..) {
            let _ = reply.send(Err(failure.clone()));
        }
        if matches!(self.stage, Stage::Requested | Stage::Idle | Stage::Failed) {
            self.stage = Stage::Failed;
        } else if matches!(self.stage, Stage::Draining(_)) {
            let Stage::Draining(lease) = std::mem::replace(&mut self.stage, Stage::Failed) else {
                unreachable!()
            };
            self.retain_fenced(lease);
        }
    }

    /// Retain collected evidence while releasing only guards whose native work has actually settled.
    fn retain_fenced(&mut self, lease: Lease) {
        self.uncommitted = Some(RecoveryEvidence::Binding {
            _provider: lease.provider.clone(),
            _queue: lease.queue.clone(),
        });
        drop(lease);
    }

    /// Stop recovery from publishing a replacement after session closure starts.
    ///
    /// Return whether a requested restart was cancelled, because the owner that requested it
    /// still holds execution for that restart and must settle its own state.
    pub(in crate::session) fn close_pending(&mut self) -> bool {
        self.closing = true;
        if matches!(self.stage, Stage::Requested | Stage::Draining(_)) {
            self.finish(Err(ProviderLifecycleError::SessionClosed));
            return true;
        }
        false
    }

    /// Await the current job while event intake and cleanup continue in the owner loop.
    pub(in crate::session) async fn next(&mut self) -> RecoveryEvent {
        let deadline = self.deadline;
        let event = async {
            match &mut self.stage {
                Stage::Collecting(task) => RecoveryEvent::Collected(
                    task.await
                        .unwrap_or(Err(ProviderLifecycleError::ListenerUnavailable)),
                ),
                Stage::Replacing(task) => RecoveryEvent::Replaced(
                    task.await
                        .unwrap_or(Err(ProviderLifecycleError::ListenerUnavailable)),
                ),
                Stage::Initializing(task) => RecoveryEvent::Initialized(
                    task.await
                        .unwrap_or(Err(ProviderLifecycleError::ListenerUnavailable)),
                ),
                Stage::Idle | Stage::Requested | Stage::Draining(_) | Stage::Failed => {
                    std::future::pending().await
                }
            }
        };
        tokio::select! {
            result = event => result,
            _ = async { match deadline { Some(deadline) => tokio::time::sleep_until(deadline).await, None => std::future::pending().await } } => RecoveryEvent::Deadline,
        }
    }

    /// Commit replacement identity and epoch only after the matching old resources collected.
    pub(in crate::session) fn apply(
        &mut self,
        event: RecoveryEvent,
        live: &mut Session,
        services: &SessionServices,
    ) -> Result<bool, ProviderLifecycleError> {
        if matches!(event, RecoveryEvent::Deadline) {
            // Every stage has this timed exit, so a restart that cannot finish ends as an
            // unavailable session with its cause instead of holding later prompts forever.
            self.deadline = None;
            let stage = match self.stage {
                Stage::Requested => "waiting for the stopped work to finish",
                Stage::Collecting(_) => "collecting the previous provider",
                Stage::Draining(_) => "draining the previous provider's events",
                Stage::Replacing(_) => "opening the conversation",
                Stage::Initializing(_) => "initializing the provider",
                Stage::Idle | Stage::Failed => return Ok(false),
            };
            let failure = ProviderLifecycleError::RestartOverdue(stage);
            for reply in self.replies.drain(..) {
                let _ = reply.send(Err(failure.clone()));
            }
            return Err(failure);
        }
        if self.blocked {
            self.stage = Stage::Failed;
            match event {
                RecoveryEvent::Collected(Ok(lease)) => self.retain_fenced(lease),
                RecoveryEvent::Replaced(Ok(replacement)) => {
                    self.uncommitted = Some(RecoveryEvidence::Binding {
                        _provider: replacement.lease.provider.clone(),
                        _queue: replacement.queue,
                    });
                    drop(replacement.lease);
                }
                RecoveryEvent::Initialized(Ok(initialized)) => {
                    self.uncommitted = Some(RecoveryEvidence::Initialized {
                        _initialized: initialized,
                    });
                }
                RecoveryEvent::Collected(Err(_))
                | RecoveryEvent::Replaced(Err(_))
                | RecoveryEvent::Initialized(Err(_)) => {}
                RecoveryEvent::Deadline => unreachable!("deadline keeps its original stage"),
            }
            return Ok(false);
        }
        if self.closing {
            // The in-flight job returned and no longer owns the recovery guards.
            // Session shutdown owns the collected binding and any pending initialization.
            self.stage = Stage::Idle;
            return Err(ProviderLifecycleError::SessionClosed);
        }
        self.stage = Stage::Idle;
        match event {
            RecoveryEvent::Deadline => unreachable!("deadline retains its original recovery stage"),
            RecoveryEvent::Collected(lease) => self.stage = Stage::Draining(lease?),
            RecoveryEvent::Replaced(replacement) => {
                let Replacement { lease, queue } = replacement?;
                if !Arc::ptr_eq(&lease.provider, &live.provider_handle())
                    || !Arc::ptr_eq(&lease.queue, &services.provider_events.current())
                {
                    return Err(ProviderLifecycleError::ProviderChanged);
                }
                services
                    .view
                    .session_cache
                    .clear_configuration_uncertainty();
                live
                    .clear_effective_capabilities()
                    .map_err(|_| ProviderLifecycleError::StateUnavailable)?;
                let queue = if lease.provider.session_lost() {
                    let queue = live
                        .replace_invalidated_instance()
                        .map_err(|error| {
                            ProviderLifecycleError::SessionUnavailable(error.to_string())
                        })?;
                    services.provider.replace(live.provider_handle());
                    queue
                } else {
                    queue
                };
                services.provider_events.replace(queue);
                let provider = live.provider_handle();
                // Publish the new queue under retirement; release guards before initialization observes it.
                drop(lease.configuration);
                drop(lease.retirement);
                drop(lease._control);
                self.stage = Stage::Initializing(tokio::spawn((services.reopen_thread)(provider)));
            }
            RecoveryEvent::Initialized(initialized) => {
                initialized?.apply(live)?;
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// Reply after recovery succeeds or retains its failure.
    pub(in crate::session) fn finish(&mut self, result: Result<(), ProviderLifecycleError>) {
        if matches!(
            self.stage,
            Stage::Collecting(_) | Stage::Replacing(_) | Stage::Initializing(_)
        ) {
            // A reply cannot release the only handle to native work still running.
            self.block(ProviderLifecycleError::StateUnavailable);
            return;
        }
        for reply in self.replies.drain(..) {
            let _ = reply.send(result.clone());
        }
        self.target = None;
        self.deadline = None;
        self.failed_step = None;
        self.stage = if result.is_ok() {
            Stage::Idle
        } else {
            Stage::Failed
        };
    }
}

/// Retry the failed close and preserve both errors if the provider still cannot stop.
async fn recover_uncollected(
    registry: &ProviderRuntime,
    session_id: &SessionId,
    primary: ProviderError,
) -> Result<(), ProviderLifecycleError> {
    match registry.recover_failed_close(session_id, &primary).await {
        Ok(()) => {
            tracing::info!(%session_id, "provider binding retired");
            Ok(())
        }
        Err(termination) => Err(ProviderLifecycleError::Provider(
            ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![termination],
            },
        )),
    }
}
