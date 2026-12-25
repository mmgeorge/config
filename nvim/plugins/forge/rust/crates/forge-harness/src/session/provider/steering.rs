use crate::error::{Context, Result};
use std::sync::{Arc, Mutex};
use tokio::sync::{OwnedSemaphorePermit, Semaphore, mpsc, oneshot};

const MAX_STEERING_REQUESTS: usize = 256;

use super::{HarnessEventSink, ProviderError, submission::{Submission, SubmissionStatus}};

/// Send input to the provider turn that accepted it.
#[derive(Clone, Default)]
pub struct SteeringLane {
    state: Arc<Mutex<SteeringState>>,
}

#[derive(Default)]
struct SteeringState {
    generation: u64,
    target: Option<SteeringTarget>,
}

/// Keep steering on the selected turn while attachments load.
#[derive(Clone)]
pub(crate) struct SteeringTarget {
    exchange: Option<super::ExchangeId>,
    sender: mpsc::Sender<SteerCommand>,
    capacity: Arc<Semaphore>,
}

impl SteeringTarget {
    /// Get the exchange that installed this receiver, including when a later prompt has finished.
    pub(crate) fn exchange(&self) -> Option<&super::ExchangeId> {
        self.exchange.as_ref()
    }

    /// Get whether the exact captured turn still accepts queued steering.
    pub(crate) fn is_open(&self) -> bool {
        !self.sender.is_closed()
    }

    /// Steer only the captured turn and wait for the provider's answer.
    pub(crate) async fn steer(
        &self,
        submission: Arc<Submission>,
        text: String,
    ) -> std::result::Result<(), ProviderError> {
        let classify = |error| super::lifecycle_error::classify(
            forge_provider_api::ProviderOperation::TurnSteer, error,
        );
        let admission = self.capacity.clone()
            .acquire_owned()
            .await
            .context("active turn no longer accepts steering")
            .map_err(classify)?;
        let (reply, response) = oneshot::channel();
        let slot = self.sender.try_reserve().map_err(|_| not_admitted())?;
        submission.mark_steering_queued();
        slot.send(SteerCommand {
            _admission: admission,
            submission,
            text,
            reply: Some(reply),
            event_sink: None,
        });
        response.await
            .context("active turn completed before steering input was acknowledged")
            .map_err(classify)?
    }
}

/// Owns one active turn's steering receiver and clears it when that turn ends.
pub struct ActiveSteering {
    lane: SteeringLane,
    generation: u64,
    receiver: mpsc::Receiver<SteerCommand>,
    event_sink: Option<HarnessEventSink>,
}

/// Carries one steering input and its provider acknowledgement.
pub struct SteerCommand {
    _admission: OwnedSemaphorePermit,
    pub(crate) submission: Arc<Submission>,
    /// Original text for the transcript, before the provider expands skills or question replies.
    text: String,
    reply: Option<oneshot::Sender<std::result::Result<(), ProviderError>>>,
    event_sink: Option<HarnessEventSink>,
}

impl SteeringLane {
    /// Capture the current receiver without deferring turn selection until an asynchronous send.
    pub(crate) fn capture(&self) -> Option<SteeringTarget> {
        self.state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .target
            .clone()
    }

    /// Maximum number of queued steering inputs for an active turn.
    pub(crate) const CAPACITY: usize = MAX_STEERING_REQUESTS;

    /// Check whether the current call can receive steering.
    #[cfg(test)]
    pub(crate) fn accepts_input(&self) -> bool {
        self.state
            .lock()
            .expect("steering lane lock poisoned")
            .target
            .is_some()
    }

    /// Attach a receiver to the active provider turn before accepting steering input.
    pub fn activate(&self, event_sink: Option<HarnessEventSink>) -> Result<ActiveSteering> {
        let (sender, receiver) = mpsc::channel(MAX_STEERING_REQUESTS + 1);
        let mut state = self.state.lock().expect("steering lane lock poisoned");
        crate::error::ensure!(
            state.target.is_none(),
            "provider already has an active turn"
        );
        state.generation += 1;
        let generation = state.generation;
        state.target = Some(SteeringTarget {
            exchange: event_sink
                .as_ref()
                .and_then(|sink| sink.scope().invocation())
                .map(|scope| scope.exchange_id.clone()),
            sender,
            capacity: Arc::new(Semaphore::new(MAX_STEERING_REQUESTS)),
        });
        Ok(ActiveSteering {
            lane: self.clone(),
            generation,
            receiver,
            event_sink,
        })
    }
}

impl ActiveSteering {
    /// Release this completed lane while retaining its receiver until its owner is dropped.
    pub(crate) fn retire(&mut self) {
        self.receiver.close();
        let mut state = self.lane.state.lock().expect("steering lane lock poisoned");
        if state.generation == self.generation
            && let Some(target) = state.target.take()
        {
            target.capacity.close();
        }
    }

    /// Drain steering already queued before the turn ended.
    pub(crate) fn try_receive(&mut self) -> Option<SteerCommand> {
        let mut command = self.receiver.try_recv().ok()?;
        command.event_sink.clone_from(&self.event_sink);
        Some(command)
    }

    /// Receive the next steering input in submission order.
    pub async fn receive(&mut self) -> Option<SteerCommand> {
        // Retirement fences new admission while settlement still polls the owner.
        // Its already-admitted commands are drained explicitly through try_receive.
        if self.receiver.is_closed() {
            return std::future::pending().await;
        }
        let mut command = self.receiver.recv().await?;
        command.event_sink.clone_from(&self.event_sink);
        Some(command)
    }
}

impl Drop for ActiveSteering {
    fn drop(&mut self) {
        self.retire();
    }
}

impl SteerCommand {
    /// Requeue user input after this turn. A check result stays with its exchange.
    pub(crate) fn release_as_follow_up(mut self) -> Result<Option<Self>> {
        let record = self.submission.record()?;
        use forge_provider_api::forge::TurnKind;
        if record.transient() {
            if let Some(reply) = self.reply.take() {
                let _ = reply.send(Err(ProviderError::InputNotConsumed(None)));
            }
            return Ok(None);
        }
        if !matches!(
            record.request.input.turn().kind(),
            TurnKind::UserMessage { .. }
                | TurnKind::PendingQuestions { .. }
                | TurnKind::PlanDiscussion { .. }
        ) {
            return Ok(Some(self));
        }
        crate::error::ensure!(
            matches!(
                record.send_state,
                SubmissionStatus::Prepared
            ),
            "deferred user steer crossed native dispatch"
        );
        if let Some(reply) = self.reply.take() {
            let _ = reply.send(Err(ProviderError::InputNotConsumed(None)));
        }
        Ok(None)
    }

    /// Cancel an unsent input without retrying it on the next turn.
    pub(crate) fn cancel_before_send(self) -> Result<()> {
        self.submission.cancel()?;
        self.complete(Err(ProviderError::Cancelled.into()));
        Ok(())
    }

    /// Route acceptance to the invocation that actually received the steer.
    /// A retry or check response can start a new invocation on the same exchange.
    pub(crate) fn bind_invocation(&mut self, scope: &super::InvocationScope) -> Result<()> {
        let Some(sink) = &self.event_sink else {
            return Ok(());
        };
        if sink.invocation_scope()? != scope {
            self.event_sink = Some(sink.successor_invocation_sink(scope)?);
        }
        Ok(())
    }

    /// Keep the pending send until provider acceptance or a terminal failure.
    pub(crate) async fn complete_with(
        mut self,
        operation: impl std::future::Future<Output = Result<super::retry::ProviderAttempt>>,
        event_sink: HarnessEventSink,
    ) -> Result<super::retry::ProviderAttempt> {
        self.event_sink = Some(event_sink);
        let mut operation = Box::pin(operation);
        let mut acceptance = self.submission.acceptance();
        let mut result = tokio::select! {
            biased;
            accepted = async { acceptance.wait_for(|accepted| *accepted).await.map(drop) } => {
                accepted.context("steering acceptance channel closed")?;
                self.complete(Ok(()));
                return operation.await;
            }
            result = &mut operation => result,
        };
        if let Ok(super::retry::ProviderAttempt::Stale { command, .. }) = &mut result {
            *command = Some(self);
            return result;
        }
        let accepted = matches!(self.submission.record()?.send_state, SubmissionStatus::Accepted { .. });
        self.complete(if accepted {
            Ok(())
        } else {
            result.as_ref().map(|_| ()).map_err(|error| {
                super::lifecycle_error::classify_source(
                    forge_provider_api::ProviderOperation::TurnSteer,
                    error,
                )
                .into()
            })
        });
        result
    }

    /// Defer only input that the provider never consumed.
    pub(crate) fn settle_send(self, result: Result<()>) -> Result<Option<Self>> {
        let Err(error) = result else {
            self.complete(Ok(()));
            return Ok(None);
        };
        let record = self.submission.record()?;
        if let crate::error::HarnessError::ProviderError(provider) = error.kind() {
            let not_consumed = matches!(provider.outcome(), ProviderError::InputNotConsumed(_));
            let rejected = matches!(provider.as_ref(), ProviderError::Failure { failure, .. }
                if failure.kind() == forge_provider_api::ProviderErrorKind::Rejected);
            // Refusing the wrap-up request leaves the new goal queued for its own turn.
            if record.transient() && (not_consumed || rejected) {
                self.complete(Err(error));
                return Ok(None);
            }
            if not_consumed && matches!(record.send_state, SubmissionStatus::Prepared) {
                return Ok(Some(self));
            }
        }
        self.complete(Err(super::lifecycle_error::classify_source(
            forge_provider_api::ProviderOperation::TurnSteer,
            &error,
        ).into()));
        Err(error)
    }

    /// Record a failure or show accepted input before replying to the caller.
    pub(crate) fn complete(mut self, mut result: Result<()>) {
        if let Err(error) = &result {
            if let Err(persist) = self.submission.failed(format!("{error:#}")) {
                result = result.map_err(|original| {
                    original.with_secondary(persist.context("record failed steering"))
                });
            }
        } else if let Some(sink) = self.event_sink.take() {
            result = self.show_accepted_input(sink);
        }
        if let Some(reply) = self.reply.take() {
            let _ = reply.send(result.map_err(|error| {
                super::lifecycle_error::classify(
                    forge_provider_api::ProviderOperation::TurnSteer,
                    error,
                )
            }));
        }
    }

    /// Show accepted input in the turn that used it, including a follow-up after deferral.
    fn show_accepted_input(&mut self, event_sink: super::HarnessEventSink) -> Result<()> {
        use super::events::AcceptedInput;
        let record = self.submission.record()?;
        if record.transient() {
            return Ok(());
        }
        let (scope, route) = record
            .current_steering_attempt()
            .context("accepted steering has no recorded turn")?;
        let event_sink = if event_sink.invocation_scope()? == scope {
            event_sink
        } else {
            event_sink.successor_invocation_sink(scope)?
        };
        event_sink.send_acceptance(AcceptedInput {
            scope: scope.clone(),
            receipt: self.submission.clone(),
            text: std::mem::take(&mut self.text),
            route,
        })?;
        Ok(())
    }
}

impl Drop for SteerCommand {
    /// Report only what the submission proves when a queued steer is dropped.
    /// After sending begins, a missing reply leaves the result unknown.
    fn drop(&mut self) {
        if let Some(reply) = self.reply.take() {
            let record = self.submission.record().ok();
            let error = match record.as_ref().map(|record| &record.send_state) {
                Some(SubmissionStatus::Prepared) => not_admitted(),
                Some(SubmissionStatus::Cancelled) => ProviderError::Cancelled,
                Some(
                    SubmissionStatus::Sending { .. }
                    | SubmissionStatus::Accepted { .. }
                    | SubmissionStatus::Discarded,
                )
                | None => ProviderError::MutationUnconfirmed,
            };
            let _ = reply.send(Err(error));
        }
    }
}

/// Prove local rejection without fabricating a provider acceptance.
fn not_admitted() -> ProviderError {
    ProviderError::InputNotConsumed(Some(Box::new(ProviderError::from(
        forge_provider_api::ProviderOperationError::new(
            forge_provider_api::ProviderOperation::TurnSteer,
            forge_provider_api::ProviderErrorKind::Rejected,
        ),
    ))))
}
