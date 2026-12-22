//! Retain observation-generation recovery inside the exchange owner.

use super::{
    provider_lifecycle::{ProviderInitialization, ProviderLifecycleFailure},
    services::OwnerServices,
};
use crate::{
    broker::HarnessBroker,
    provider::{
        Provider, ProviderError, ThreadOwner,
        session_execution::{RegistryError, SessionExecutionRegistry, SessionObservationInbox},
    },
};
use std::sync::Arc;
use tokio::{
    sync::{OwnedRwLockWriteGuard, OwnedSemaphorePermit, oneshot},
    task::JoinHandle,
};

type Reply = oneshot::Sender<Result<(), ProviderLifecycleFailure>>;

/// Bound a requested restart that waits for the owner to become idle.
///
/// The wait ends when the stopped or failed work finishes its collection. A collection that
/// never finishes once held the restart, and every prompt behind it, forever.
const REQUEST_DEADLINE: std::time::Duration = std::time::Duration::from_secs(120);
/// Bound the restart's own work, from collecting the old provider to initializing the new one.
const RESTART_DEADLINE: std::time::Duration = std::time::Duration::from_secs(60);

/// Keep the selected inbox, recovery work, and all observers until committed handoff.
#[derive(Default)]
pub(super) struct ObservationRecovery {
    target: Option<Arc<SessionObservationInbox>>,
    replies: Vec<Reply>,
    stage: Stage,
    deadline: Option<tokio::time::Instant>,
    blocked: bool,
    closing: bool,
    uncommitted: Option<RecoveryEvidence>,
    demand: RestartDemand,
}

/// Select whether a requested restart replaces a provider whose observation stream is healthy.
#[derive(Default, Clone, Copy)]
enum RestartDemand {
    /// Restart only when the observation stream closed or configuration is uncertain.
    #[default]
    WhenUnhealthy,
    /// Restart unconditionally, because a turn failed and its provider state is unknown.
    Required { step: u64 },
}

#[derive(Default)]
enum Stage {
    #[default]
    Idle,
    Requested,
    Collecting(JoinHandle<Result<Lease, ProviderLifecycleFailure>>),
    Draining(Lease),
    Replacing(JoinHandle<Result<Replacement, ProviderLifecycleFailure>>),
    Initializing(JoinHandle<Result<ProviderInitialization, ProviderLifecycleFailure>>),
    Failed,
}

pub(super) struct Lease {
    provider: Arc<Provider>,
    registry: Arc<SessionExecutionRegistry>,
    inbox: Arc<SessionObservationInbox>,
    owner: ThreadOwner,
    _control: OwnedSemaphorePermit,
    retirement: OwnedRwLockWriteGuard<()>,
    configuration: tokio::sync::OwnedMutexGuard<()>,
}

pub(super) struct Replacement {
    lease: Lease,
    inbox: Arc<SessionObservationInbox>,
}

/// Keep collected native evidence without publishing an uncommitted replacement.
enum RecoveryEvidence {
    Fenced {
        _provider: Arc<Provider>,
        _inbox: Arc<SessionObservationInbox>,
    },
    Replaced {
        _provider: Arc<Provider>,
        _inbox: Arc<SessionObservationInbox>,
    },
    Initialized {
        _initialized: ProviderInitialization,
    },
}

/// Carry one completed job back to the owner without transferring lifecycle authority.
pub(super) enum RecoveryEvent {
    /// The restart outlived its deadline; the owner fails with the stage it stopped in.
    Deadline,
    Collected(Result<Lease, ProviderLifecycleFailure>),
    Replaced(Result<Replacement, ProviderLifecycleFailure>),
    Initialized(Result<ProviderInitialization, ProviderLifecycleFailure>),
}

impl ObservationRecovery {
    /// Attach recovery observers to the exact inbox selected by the service listener.
    pub(super) fn request(
        &mut self,
        target: Arc<SessionObservationInbox>,
        current: &Arc<SessionObservationInbox>,
        reply: Reply,
    ) {
        if self.closing {
            let _ = reply.send(Err(ProviderLifecycleFailure::ControllerClosed));
            return;
        }
        if self.blocked {
            let _ = reply.send(Err(ProviderLifecycleFailure::StateUnavailable));
            return;
        }
        if !Arc::ptr_eq(&target, current) {
            let _ = reply.send(Err(ProviderLifecycleFailure::GenerationChanged));
            return;
        }
        if self
            .target
            .as_ref()
            .is_some_and(|current| !Arc::ptr_eq(current, &target))
        {
            let _ = reply.send(Err(ProviderLifecycleFailure::GenerationChanged));
            return;
        }
        self.target = Some(target);
        self.replies.push(reply);
        self.queue();
    }

    /// Preserve the first mandatory request when a failed Stop and its turn report separately.
    pub(super) fn failure_step(&self) -> Option<u64> {
        match self.demand {
            RestartDemand::WhenUnhealthy => None,
            RestartDemand::Required { step } => Some(step),
        }
    }

    /// Upgrade listener demand without resetting an existing collection deadline.
    pub(super) fn request_after_failure(
        &mut self,
        current: Arc<SessionObservationInbox>,
        step: u64,
    ) -> Option<u64> {
        if let Some(first) = self.failure_step() {
            return Some(first);
        }
        self.target.get_or_insert(current);
        self.demand = RestartDemand::Required { step };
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
    pub(super) fn active(&self) -> bool {
        !matches!(self.stage, Stage::Idle | Stage::Failed)
    }

    /// Keep recovery closed once the session owner begins shutdown.
    pub(super) fn is_closing(&self) -> bool {
        self.closing
    }

    /// Start resource collection only after prior owner work has settled.
    pub(super) fn advance(
        &mut self,
        quiescent: bool,
        broker: &mut HarnessBroker,
        services: &OwnerServices,
    ) -> Result<bool, ProviderLifecycleFailure> {
        if self.blocked {
            return Ok(false);
        }
        if matches!(self.stage, Stage::Requested) && quiescent {
            let target = self
                .target
                .as_ref()
                .expect("requested recovery retains its inbox");
            if !Arc::ptr_eq(target, &services.observer.session_events()) {
                // No recovery effect started: reject this stale request without changing the healthy replacement.
                self.finish(Err(ProviderLifecycleFailure::GenerationChanged));
                return Ok(true);
            }
            if matches!(self.demand, RestartDemand::WhenUnhealthy)
                && !target.is_closed()
                && !services.tasks.configuration_is_uncertain()
            {
                self.finish(Ok(()));
                return Ok(true);
            }
            if services.tasks.configuration_is_uncertain() {
                broker
                    .recover_pending_configuration()
                    .map_err(|_| ProviderLifecycleFailure::StateUnavailable)?;
            }
            let provider = broker.provider_handle();
            let registry = broker.execution_registry();
            let inbox = target.clone();
            let owner = ThreadOwner::root(services.observer.session_id());
            let control = services.control.clone();
            let lane = services.provider_lane.clone();
            let configuration = services.tasks.configuration_lane();
            self.deadline = Some(tokio::time::Instant::now() + RESTART_DEADLINE);
            self.stage = Stage::Collecting(tokio::spawn(async move {
                let control = control
                    .acquire_owned()
                    .await
                    .map_err(|_| ProviderLifecycleFailure::ControllerClosed)?;
                let retirement = lane.write_owned().await;
                let configuration = configuration.lock_owned().await;
                match registry.fence(&owner).await {
                    Ok(()) => {}
                    // The driver has joined. Drain its retained observation before replacement.
                    Err(ProviderError::Execution(failure)) => {
                        tracing::warn!(session_id = %owner.session_id(), %failure, "provider observation ended");
                    }
                    Err(error @ ProviderError::Cleanup(_)) => {
                        tracing::warn!(session_id = %owner.session_id(), %error, "execution collection failed");
                        registry
                            .retire_failed_execution(&owner, error)
                            .await
                            .map_err(ProviderLifecycleFailure::Provider)?;
                    }
                    Err(error) => return Err(ProviderLifecycleFailure::Provider(error)),
                }
                Ok(Lease {
                    provider,
                    registry,
                    inbox,
                    owner,
                    _control: control,
                    retirement,
                    configuration,
                })
            }));
        }
        if let Stage::Draining(lease) = &self.stage {
            if !lease
                .inbox
                .ready_for_replacement()
                .map_err(|_| ProviderLifecycleFailure::ObservationUnavailable)?
            {
                // Only the owner consumes the last old-generation observations.
                let events = broker.drain_session_events();
                match events {
                    Ok(events) => {
                        for event in events {
                            services
                                .publications
                                .publish(event, None)
                                .map_err(|_| ProviderLifecycleFailure::StateUnavailable)?;
                        }
                    }
                    Err(error) if lease.inbox.ready_for_replacement().unwrap_or(false) => {
                        services
                            .publications
                            .publish(
                                forge_protocol::message::SessionEvent::new(
                                    services.observer.session_id().into(),
                                    forge_protocol::contract::SessionEventName::ProviderEvent,
                                    crate::exchange::notification::ProviderDiagnostic {
                                        code: Some("recovered_observation_failure"),
                                        text: &error.to_string(),
                                        data: None,
                                    },
                                )
                                .expect("provider diagnostic is serializable"),
                                None,
                            )
                            .map_err(|_| ProviderLifecycleFailure::StateUnavailable)?;
                    }
                    Err(_) => return Err(ProviderLifecycleFailure::ObservationUnavailable),
                }
            }
            if lease
                .inbox
                .ready_for_replacement()
                .map_err(|_| ProviderLifecycleFailure::ObservationUnavailable)?
            {
                let Stage::Draining(lease) = std::mem::replace(&mut self.stage, Stage::Idle) else {
                    unreachable!()
                };
                self.stage = Stage::Replacing(tokio::spawn(async move {
                    let classify = |error: crate::provider::session_execution::RegistryError| {
                        ProviderLifecycleFailure::Provider(
                            crate::provider::lifecycle_error::classify(
                                forge_provider_api::ProviderOperation::ThreadOpen,
                                error.into(),
                            ),
                        )
                    };
                    let inbox = match lease.registry.replace(lease.owner.clone()).await {
                        Ok(inbox) => inbox,
                        Err(RegistryError::Retirement(error)) => {
                            recover_uncollected(&lease.registry, &lease.owner, error).await?;
                            lease.registry.observer(lease.owner.clone())
                                .map_err(|error| classify(error.into()))?
                        }
                        Err(error) => return Err(classify(error)),
                    };
                    if lease.provider.session_lost() {
                        lease.provider.await_disposal().await
                            .map_err(|error| classify(error.into()))?;
                    }
                    Ok(Replacement { lease, inbox })
                }));
            }
        }
        Ok(false)
    }

    /// Get whether resource retirement has started rather than merely being requested.
    pub(super) fn started(&self) -> bool {
        matches!(
            self.stage,
            Stage::Collecting(_)
                | Stage::Draining(_)
                | Stage::Replacing(_)
                | Stage::Initializing(_)
        )
    }

    /// Block replacement without discarding a live native recovery worker.
    pub(super) fn block(&mut self, failure: ProviderLifecycleFailure) {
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
        self.uncommitted = Some(RecoveryEvidence::Fenced {
            _provider: lease.provider.clone(),
            _inbox: lease.inbox.clone(),
        });
        drop(lease);
    }

    /// Stop recovery from publishing a replacement after session closure starts.
    ///
    /// Return whether a requested restart was cancelled, because the owner that requested it
    /// still holds execution for that restart and must settle its own state.
    pub(super) fn close_pending(&mut self) -> bool {
        self.closing = true;
        if matches!(self.stage, Stage::Requested | Stage::Draining(_)) {
            self.finish(Err(ProviderLifecycleFailure::ControllerClosed));
            return true;
        }
        false
    }

    /// Await the current job while event intake and cleanup continue in the owner loop.
    pub(super) async fn next(&mut self) -> RecoveryEvent {
        let deadline = self.deadline;
        let event = async {
            match &mut self.stage {
                Stage::Collecting(task) => RecoveryEvent::Collected(
                    task.await
                        .unwrap_or(Err(ProviderLifecycleFailure::ObservationUnavailable)),
                ),
                Stage::Replacing(task) => RecoveryEvent::Replaced(
                    task.await
                        .unwrap_or(Err(ProviderLifecycleFailure::ObservationUnavailable)),
                ),
                Stage::Initializing(task) => RecoveryEvent::Initialized(
                    task.await
                        .unwrap_or(Err(ProviderLifecycleFailure::ObservationUnavailable)),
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
    pub(super) fn apply(
        &mut self,
        event: RecoveryEvent,
        broker: &mut HarnessBroker,
        services: &OwnerServices,
    ) -> Result<bool, ProviderLifecycleFailure> {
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
            let failure = ProviderLifecycleFailure::RestartOverdue(stage);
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
                    self.uncommitted = Some(RecoveryEvidence::Replaced {
                        _provider: replacement.lease.provider.clone(),
                        _inbox: replacement.inbox,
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
            return Err(ProviderLifecycleFailure::ControllerClosed);
        }
        self.stage = Stage::Idle;
        match event {
            RecoveryEvent::Deadline => unreachable!("deadline retains its original recovery stage"),
            RecoveryEvent::Collected(lease) => self.stage = Stage::Draining(lease?),
            RecoveryEvent::Replaced(replacement) => {
                let Replacement { lease, inbox } = replacement?;
                if !Arc::ptr_eq(&lease.provider, &broker.provider_handle())
                    || !Arc::ptr_eq(&lease.inbox, &services.observer.session_events())
                {
                    return Err(ProviderLifecycleFailure::GenerationChanged);
                }
                services
                    .tasks
                    .reset_configuration_generation()
                    .map_err(|_| ProviderLifecycleFailure::StateUnavailable)?;
                broker
                    .clear_effective_capabilities()
                    .map_err(|_| ProviderLifecycleFailure::StateUnavailable)?;
                let inbox = if lease.provider.session_lost() {
                    let inbox = broker.replace_invalidated_instance().map_err(|error| {
                        ProviderLifecycleFailure::SessionUnavailable(error.to_string())
                    })?;
                    *services.provider.write().unwrap_or_else(std::sync::PoisonError::into_inner) =
                        broker.provider_handle();
                    inbox
                } else {
                    inbox
                };
                services.observer.replace_session_events(inbox);
                let provider = broker.provider_handle();
                // Publish the new inbox under retirement; release guards before initialization observes it.
                drop(lease.configuration);
                drop(lease.retirement);
                drop(lease._control);
                self.stage = Stage::Initializing(tokio::spawn(
                    services.provider_lifecycle.prepare(provider),
                ));
            }
            RecoveryEvent::Initialized(initialized) => {
                initialized?.commit(broker)?;
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// Release every observer only after success or an explicit retained recovery failure.
    pub(super) fn finish(&mut self, result: Result<(), ProviderLifecycleFailure>) {
        if matches!(
            self.stage,
            Stage::Collecting(_) | Stage::Replacing(_) | Stage::Initializing(_)
        ) {
            // An observation result cannot dispose the only handle to native work still running.
            self.block(ProviderLifecycleFailure::StateUnavailable);
            return;
        }
        for reply in self.replies.drain(..) {
            let _ = reply.send(result.clone());
        }
        self.target = None;
        self.deadline = None;
        self.demand = RestartDemand::WhenUnhealthy;
        self.stage = if result.is_ok() {
            Stage::Idle
        } else {
            Stage::Failed
        };
    }
}

/// Escalate only a failed retirement of this owner. A joined observer can retain a diagnostic.
async fn recover_uncollected(
    registry: &SessionExecutionRegistry,
    owner: &ThreadOwner,
    primary: ProviderError,
) -> Result<(), ProviderLifecycleFailure> {
    let session_id = owner.session_id();
    match registry.recover_failed_retirement(owner, &primary).await {
        Ok(diagnostic) => {
            tracing::info!(
                %session_id, error = diagnostic.as_ref().map(tracing::field::display),
                "provider binding retired"
            );
            Ok(())
        }
        Err(termination) => Err(ProviderLifecycleFailure::Provider(ProviderError::Combined {
            primary: Box::new(primary),
            secondary: vec![termination],
        })),
    }
}
