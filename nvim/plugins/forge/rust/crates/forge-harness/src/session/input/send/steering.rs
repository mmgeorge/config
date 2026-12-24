//! Send steering to the captured turn while its provider is still attached.

use std::sync::Arc;

use tokio::{sync::watch, task::JoinHandle};

use crate::session::{
    failure::OperationError,
    provider::{
        ProviderError, SteeringInput, SteeringTarget, SessionId,
        submission::{SendGuard, Submission, submission_error},
        threads::ProviderRuntime,
    },
    provider::ProviderReadGuard,
    exchange_stop::StoppedWork,
};

use super::{
    progress::InputSendEvent,
    super::{InputKind, InputMessage},
};

/// Keep steering addressed to the same turn while settings and attachments load.
#[derive(Clone)]
pub(in crate::session) struct SteeringRoute {
    turn: SteeringTarget,
    runtime: Arc<ProviderRuntime>,
    session_id: SessionId,
}

impl SteeringRoute {
    /// Capture the active turn and the provider runtime that owns its thread.
    pub(in crate::session) fn parent(
        turn: SteeringTarget,
        runtime: Arc<ProviderRuntime>,
        session_id: SessionId,
    ) -> Self {
        Self {
            turn,
            runtime,
            session_id,
        }
    }

    /// Check whether this turn still accepts steering.
    pub(super) fn is_open(&self) -> bool {
        self.turn.is_open()
    }

    /// Send to the captured turn while retaining its thread.
    async fn steer(
        &self,
        provider_guard: &ProviderReadGuard,
        input: SteeringInput,
    ) -> Result<(), ProviderError> {
        if !Arc::ptr_eq(&self.runtime.provider, &provider_guard.provider) {
            return Err(ProviderError::from(
                forge_provider_api::ProviderOperationError::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderErrorKind::Protocol,
                ),
            ));
        }
        let _thread = self.runtime.open_thread(&self.session_id).await?;
        self.turn.steer(input).await
    }
}

/// Own the original steering worker even after its queue handoff is observed.
pub(super) struct SteeringSend {
    pub(super) submission: Arc<Submission>,
    task: JoinHandle<Result<(), ProviderError>>,
    queued: Option<watch::Receiver<bool>>,
    flight: Arc<SteeringFlight>,
}

impl SteeringSend {
    /// Keep the provider read lock until the steering request settles.
    pub(super) fn start(
        target: &SteeringRoute,
        provider_guard: &ProviderReadGuard,
        submission: Arc<Submission>,
        message: InputMessage,
        attachments: Vec<crate::attachment::InputAttachment>,
    ) -> Result<Self, OperationError> {
        let flight = Arc::new(SteeringFlight {
            target: target.clone(),
            provider_guard: provider_guard.clone(),
            _receipt: submission.begin_steering().map_err(|error| {
                OperationError::InputObservation(submission_error(error))
            })?,
        });
        let input = steering_input(message, attachments, &submission)?;
        let transport = flight.clone();
        let queued = Some(submission.steering_queued());
        let task = tokio::spawn(async move {
            transport.target.steer(&transport.provider_guard, input).await
        });
        Ok(Self {
            submission,
            task,
            queued,
            flight,
        })
    }

    /// Wait for either queue handoff or the later native reply.
    pub(super) async fn next(&mut self) -> InputSendEvent {
        tokio::select! {
            result = &mut self.task => InputSendEvent::Steered(result),
            handoff = async {
                match &mut self.queued {
                    Some(queued) => queued.wait_for(|queued| *queued).await.map(drop),
                    None => std::future::pending().await,
                }
            } => {
                self.queued = None;
                InputSendEvent::SteeringQueued(handoff)
            },
        }
    }

    /// Check whether the captured turn still accepts steering.
    pub(super) fn target_is_open(&self) -> bool {
        self.flight.target.is_open()
    }

    /// Keep the in-flight steering worker available during failure collection.
    pub(super) fn retain(self, retained: &mut StoppedWork) {
        let task = self.task;
        retained.retain_job(tokio::spawn(async move {
            task.await.map_err(|_| ProviderError::MutationUnconfirmed)?
        }));
    }
}

struct SteeringFlight {
    target: SteeringRoute,
    provider_guard: ProviderReadGuard,
    _receipt: SendGuard,
}

fn steering_input(
    message: InputMessage,
    attachments: Vec<crate::attachment::InputAttachment>,
    submission: &Arc<Submission>,
) -> Result<SteeringInput, OperationError> {
    match message.kind {
        InputKind::ChildResults { .. } => Err(OperationError::ProviderUnavailable),
        InputKind::Compact => unreachable!("compaction cannot steer a turn"),
        InputKind::TaskEntry { .. } => unreachable!("task entries start a new turn"),
        InputKind::TaskNotice { .. } => Ok(SteeringInput::TaskNotice {
            text: message.text,
            submission: submission.clone(),
        }),
        InputKind::Clarification { .. }
        | InputKind::User
        | InputKind::CheckResult { .. }
        | InputKind::Question { .. }
        | InputKind::QuestionContinuation { .. }
        | InputKind::ExplicitQuestionContinuation { .. }
        | InputKind::TaskContinuation { .. } => Ok(SteeringInput::User {
            text: message.text,
            attachments,
            submission: Some(submission.clone()),
        }),
    }
}
