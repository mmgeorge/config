//! Keep the session alive during provider timeouts and failed history writes.

use futures_util::{FutureExt, future::BoxFuture};

use crate::session::EditorUpdate;

use super::{
    failure::OperationError,
    services::{SessionServices, StopResources},
    turn_stop::{StopEvent, StopProgress, StoppedWork, TurnStatus, TurnStop},
};

/// Keep the session lease alive until workers exit and history records the final state.
pub(super) struct SessionShutdown {
    pub(super) last_failure: Option<String>,
    state: ShutdownState,
    attempt_count: u8,
}

impl SessionShutdown {
    /// Start internal cancellation after the admitted command has reached its finite result.
    pub(super) fn start(services: &SessionServices) -> Self {
        Self {
            state: ShutdownState::Collecting(TurnStop::for_shutdown(services)),
            attempt_count: 1,
            last_failure: None,
        }
    }

    /// Retry a failed shutdown after a new explicit close request.
    pub(super) fn retry(&mut self, services: &SessionServices) {
        self.state = match std::mem::replace(&mut self.state, ShutdownState::Consumed) {
            ShutdownState::RetirementFailed(retirement) => {
                ShutdownState::Retiring(Self::retire(retirement))
            }
            ShutdownState::Blocked(work) => {
                self.attempt_count = 1;
                ShutdownState::Recovering(Self::collect(work, services.stop_resources()))
            }
            ShutdownState::AttemptsExhausted => {
                self.attempt_count = 1;
                ShutdownState::Collecting(TurnStop::for_shutdown(services))
            }
            state => state,
        };
    }

    /// Get whether resource collection and the shutdown domain commit both completed.
    pub(super) fn complete(&self) -> bool {
        matches!(self.state, ShutdownState::Complete)
    }

    /// Determine whether the owner needs another close request before it can progress.
    pub(super) fn needs_retry(&self) -> bool {
        matches!(
            self.state,
            ShutdownState::RetirementFailed(_)
                | ShutdownState::AttemptsExhausted
                | ShutdownState::Blocked(_)
        )
    }

    /// Await one retained shutdown fact without blocking request or provider event intake.
    pub(super) async fn next(&mut self, status: TurnStatus) -> ShutdownEvent {
        match &mut self.state {
            ShutdownState::Collecting(stop) => ShutdownEvent::Stop(stop.next(status.clone()).await),
            ShutdownState::Recovering(task) => ShutdownEvent::Recovered(Box::new(task.await)),
            ShutdownState::Retiring(task) => ShutdownEvent::Retired(task.await),
            ShutdownState::RetirementFailed(_)
            | ShutdownState::AttemptsExhausted
            | ShutdownState::Blocked(_)
            | ShutdownState::Complete
            | ShutdownState::Consumed => std::future::pending().await,
        }
    }

    /// Apply shutdown evidence only at the owner update boundary and retain failed cleanup ownership.
    pub(super) fn update(
        &mut self,
        event: ShutdownEvent,
        status: TurnStatus,
        live: &mut crate::session::Session,
        services: &SessionServices,
    ) -> ShutdownProgress {
        match event {
            ShutdownEvent::Stop(event) => self.apply_stop(event, status, live, services),
            ShutdownEvent::Recovered(result) => ShutdownProgress {
                failure: self.apply_recovery(*result, services),
                ..Default::default()
            },
            ShutdownEvent::Retired(result) => ShutdownProgress {
                failure: self.apply_retirement(result),
                ..Default::default()
            },
        }
    }

    /// Advance the stop, then retire the provider thread or collect what the stop left running.
    fn apply_stop(
        &mut self,
        event: StopEvent,
        status: TurnStatus,
        live: &mut crate::session::Session,
        services: &SessionServices,
    ) -> ShutdownProgress {
        let ShutdownState::Collecting(stop) = &mut self.state else {
            unreachable!("shutdown is waiting for Stop")
        };
        let result = stop.update(event, status, live, services);
        let mut progress = ShutdownProgress {
            stop_events: std::iter::from_fn(|| stop.take_turn_event()).collect(),
            ..Default::default()
        };
        match result {
            Ok(StopProgress::Waiting { events }) => progress.events = events,
            Ok(StopProgress::Finished(_)) => {
                // Runtime shutdown may only know the initial generation. Rollback
                // installs a replacement, whose view must also be retired here.
                let retirement = ShutdownRetirement {
                    registry: live.provider_threads(),
                    session_id: crate::session::provider::SessionId::from(
                        services.view.session_id(),
                    ),
                    event_queue: services.provider_events.current(),
                };
                self.state = ShutdownState::Retiring(Self::retire(retirement));
            }
            Err(failure) => {
                let ShutdownState::Collecting(stop) =
                    std::mem::replace(&mut self.state, ShutdownState::Consumed)
                else {
                    unreachable!("shutdown still has Stop work")
                };
                self.state = ShutdownState::Recovering(Self::collect(
                    stop.into_stopped_work(),
                    services.stop_resources(),
                ));
                progress.failure = Some(failure);
            }
        }
        progress
    }

    /// Stop once more after collecting a failed stop, or keep the work that is still running.
    fn apply_recovery(
        &mut self,
        (work, result): ShutdownCollection,
        services: &SessionServices,
    ) -> Option<OperationError> {
        if let Err(error) = result {
            tracing::warn!(error = %error, "shutdown recovery could not collect retained work");
            self.state = ShutdownState::Blocked(work);
            return Some(OperationError::Domain(
                crate::error::HarnessError::from(error)
                    .context("shutdown recovery could not collect retained work"),
            ));
        }
        self.state = if self.attempt_count < 2 {
            self.attempt_count += 1;
            ShutdownState::Collecting(TurnStop::for_shutdown(services))
        } else {
            ShutdownState::AttemptsExhausted
        };
        None
    }

    /// Finish the shutdown, or keep the provider thread so an explicit close can retry.
    fn apply_retirement(
        &mut self,
        (retirement, result): RetirementResult,
    ) -> Option<OperationError> {
        if let Err(error) = result {
            self.state = ShutdownState::RetirementFailed(retirement);
            return Some(OperationError::Domain(error));
        }
        self.state = ShutdownState::Complete;
        None
    }

    /// Keep the stopped work even if its cleanup panics.
    fn collect(
        mut retained: StoppedWork,
        resources: StopResources,
    ) -> BoxFuture<'static, ShutdownCollection> {
        async move {
            let result = std::panic::AssertUnwindSafe(retained.collect(resources))
                .catch_unwind()
                .await
                .unwrap_or(Err(
                    crate::session::provider::ProviderError::MutationUnconfirmed,
                ));
            (retained, result)
        }
        .boxed()
    }

    /// Keep the provider thread even if closing it panics, so an explicit close can retry.
    fn retire(retirement: ShutdownRetirement) -> BoxFuture<'static, RetirementResult> {
        async move {
            let result = std::panic::AssertUnwindSafe(retirement.collect())
                .catch_unwind()
                .await
                .unwrap_or_else(|_| {
                    Err(crate::session::provider::ProviderError::MutationUnconfirmed.into())
                });
            (retirement, result)
        }
        .boxed()
    }
}

/// Preserve retained resources alongside the result of collecting their native work.
type ShutdownCollection = (
    StoppedWork,
    Result<(), crate::session::provider::ProviderError>,
);

/// Keep the provider thread alongside the result of closing it.
type RetirementResult = (ShutdownRetirement, crate::error::Result<()>);

/// Carry one shutdown fact while the runtime continues draining all other owned resources.
pub(super) enum ShutdownEvent {
    /// Carry one result from stopping the session.
    Stop(StopEvent),
    /// Carry actual retained collection after its observation deadline expired.
    Recovered(Box<ShutdownCollection>),
    Retired(RetirementResult),
}

/// Publish committed shutdown observations while keeping failures out of success responses.
#[derive(Default)]
pub(super) struct ShutdownProgress {
    pub(super) stop_events: Vec<crate::session::ExchangeEvent>,
    pub(super) events: Vec<EditorUpdate>,
    pub(super) failure: Option<OperationError>,
}

enum ShutdownState {
    Collecting(TurnStop),
    Recovering(BoxFuture<'static, ShutdownCollection>),
    Retiring(BoxFuture<'static, RetirementResult>),
    RetirementFailed(ShutdownRetirement),
    /// The work was collected twice without completing shutdown.
    AttemptsExhausted,
    /// Provider work may still be running, so the session lease must not be released.
    Blocked(StoppedWork),
    Complete,
    Consumed,
}

/// Keep the exact final generation alive until native and observation collection succeeds.
pub(super) struct ShutdownRetirement {
    registry: std::sync::Arc<crate::session::provider::threads::ProviderRuntime>,
    session_id: crate::session::provider::SessionId,
    event_queue: std::sync::Arc<crate::session::provider::threads::EventQueue>,
}

impl ShutdownRetirement {
    async fn collect(&self) -> crate::error::Result<()> {
        // A registry and provider can serve sibling sessions. Retire only this
        // session's binding; service runtime shutdown owns process-wide teardown.
        self.registry.retire_for_shutdown(&self.session_id).await?;
        self.event_queue.close_collected();
        self.event_queue.retire()?;
        Ok(())
    }
}
