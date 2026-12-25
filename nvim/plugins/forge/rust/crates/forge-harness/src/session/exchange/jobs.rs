//! Poll provider work alongside one ordered queue of editor updates.

use std::collections::VecDeque;
use tokio::task::JoinSet;
use super::*;
use crate::session::recovery::Recovery;

pub(in crate::session) enum ExchangeProgress {
    Waiting,
    Finished(Box<ExchangeResult>),
    Failed(crate::error::HarnessError, Recovery),
}

pub(in crate::session) enum ExchangeWake {
    Event(Box<ExchangeEvent>),
    Update(Box<SessionUpdate>),
}

pub(in crate::session) struct ExchangeJobs {
    tasks: JoinSet<Result<ExchangeEvent>>,
    writer: JoinSet<Result<ExchangeEvent>>,
    writes: VecDeque<ExchangeJob>,
    pub(in crate::session) pending: VecDeque<ExchangeJob>,
    updates: updates::SessionUpdateStream,
    waiting_for_updates: bool,
    result: Option<Box<ExchangeResult>>,
}

impl ExchangeJobs {
    pub(in crate::session) fn new(updates: updates::SessionUpdateStream) -> Self {
        Self {
            tasks: JoinSet::new(),
            writer: JoinSet::new(),
            writes: VecDeque::new(),
            pending: VecDeque::new(),
            updates,
            waiting_for_updates: false,
            result: None,
        }
    }

    /// Start new work only after the session has processed Stop and queued commands.
    pub(in crate::session) fn start(&mut self, allow_new: bool) {
        for _ in 0..self.pending.len() {
            let job = self.pending.pop_front().expect("pending job");
            if allow_new || job.runs_during_stop() {
                self.tasks.spawn(job.run());
            } else {
                self.pending.push_back(job);
            }
        }
    }

    pub(in crate::session) fn finished(&self) -> bool {
        self.result.is_some()
    }

    /// Read the last buffered updates before closing the exchange or reporting a failed input.
    pub(in crate::session) async fn next(&mut self, request: Option<&mut InputRequest>) -> ExchangeWake {
        if (self.waiting_for_updates || self.finished()) && self.idle() && self.pending.is_empty() {
            if let Some(update) = self.updates.try_recv() {
                return ExchangeWake::Update(update);
            }
            self.waiting_for_updates = false;
            return ExchangeWake::Event(Box::new(ExchangeEvent::UpdatesDrained));
        }
        self.next_event(request).await.unwrap_or_else(|error| {
            ExchangeWake::Event(Box::new(ExchangeEvent::JobFailed(error)))
        })
    }

    async fn next_event(&mut self, request: Option<&mut InputRequest>) -> Result<ExchangeWake> {
        let event = tokio::select! {
            Some(update) = self.updates.recv() => return Ok(ExchangeWake::Update(update)),
            event = async {
                match request {
                    Some(request) => request.next().await,
                    None => std::future::pending().await,
                }
            }, if self.result.is_none() => event?,
            Some(result) = self.writer.join_next(), if !self.writer.is_empty() => result??,
            Some(result) = self.tasks.join_next(), if !self.tasks.is_empty() => result??,
        };
        Ok(ExchangeWake::Event(Box::new(event)))
    }

    /// Advance ordered writes after the preceding event has been applied.
    pub(in crate::session) fn schedule(&mut self, action: ExchangeAction) -> Result<ExchangeProgress> {
        match action {
            ExchangeAction::Wait => {}
            ExchangeAction::WaitForUpdates => self.waiting_for_updates = true,
            ExchangeAction::Run(job) => self.enqueue(job),
            ExchangeAction::RunCleanup(job) => {
                self.waiting_for_updates = false;
                self.enqueue(job);
            }
            ExchangeAction::Finish(result) => {
                // A scan can race the last acknowledgment. Join running work, never start more.
                self.pending.clear();
                self.result = Some(result);
            }
            ExchangeAction::FinishFailure(error, recovery) => {
                crate::error::ensure!(
                    self.idle() && self.pending.is_empty(),
                    "failed input still has pending jobs"
                );
                return Ok(ExchangeProgress::Failed(error, recovery));
            }
        }
        self.next_write();
        if self.idle() && self.updates.is_empty() && let Some(result) = self.result.take() {
            return Ok(ExchangeProgress::Finished(result));
        }
        Ok(ExchangeProgress::Waiting)
    }

    fn enqueue(&mut self, job: ExchangeJob) {
        if job.sends_updates() {
            self.writes.push_back(job);
        } else {
            self.pending.push_back(job);
        }
    }

    fn next_write(&mut self) {
        if self.writer.is_empty() && let Some(job) = self.writes.pop_front() {
            self.writer.spawn(job.run());
        }
    }

    fn idle(&self) -> bool {
        self.tasks.is_empty() && self.writer.is_empty() && self.writes.is_empty()
    }

    /// Keep draining updates during Stop so a worker waiting for a flush can finish.
    pub(in crate::session) async fn drain(&mut self, mut receive: impl FnMut(Result<ExchangeWake>)) {
        while !self.idle() {
            self.next_write();
            receive(self.next_event(None).await);
        }
        while let Some(update) = self.updates.try_recv() {
            receive(Ok(ExchangeWake::Update(update)));
        }
    }
}

/// Own provider work that can run without retaining a session state guard.
pub(in crate::session) enum ExchangeJob {
    CaptureCheckpoint(checkpoint::OpeningCheckpointJob),
    OpenThread {
        registry: Arc<ProviderRuntime>,
        session_id: crate::session::provider::SessionId,
        cancellation: Arc<TurnCancellationSignal>,
    },
    QuestionCatalog(Box<InheritedModelCatalog>),
    Stream(PendingUpdates),
    SendStartup(PendingUpdates),
    SendOpeningError(Vec<SessionEvent>),
    SendFailure(PendingUpdates),
    SendEvents(PendingUpdates),
    SendAnswers {
        updates: PendingUpdates,
        prompt: Box<ProviderPrompt>,
    },
    SendMutation {
        cell: Arc<crate::session::provider::threads::SettlementCell>,
        id: crate::session::provider::threads::TurnMutationId,
        updates: PendingUpdates,
    },
    StartCleanup(failure::StartCleanupJob),
    StartFailureCheckpoint(Box<checkpoint_settlement::FinalCheckpointJob>),
    SendResponse(
        PendingUpdates,
        Option<Box<crate::session::timeline::linked_diff::Capture>>,
    ),
    FailureCheckpoint(Box<checkpoint_settlement::FinalCheckpointJob>),
    FailureBaseline(failure::FailureBaselineJob),
    PlanSubmission(Box<plan_submission::PlanSubmissionJob>),
    LivePlanSubmission(Box<plan_submission::PlanSubmissionJob>),
    GoalProgress(Box<task_progress::GoalProgressJob>),
    ExecutionProgress(Box<task_progress::ExecutionProgressJob>),
    CancelProvider {
        recovery: crate::session::recovery::Recovery,
        engine: Arc<crate::session::provider::threads::ThreadHandle>,
        native: tokio::task::JoinSet<Result<ProviderAttempt>>,
        scope: crate::session::provider::InvocationScope,
    },
    QuestionStop {
        provider: Arc<Provider>,
        engine: Arc<crate::session::provider::threads::ThreadHandle>,
        scope: crate::session::provider::InvocationScope,
        fallback: Option<forge_provider_api::ProviderSessionId>,
        checkpoint: Option<String>,
        capability: ProviderCapability,
    },
    PreviousBaseline(crate::session::checkpoints::CheckpointTask),
    PreviousCheckpoint(Box<pending_close::ClosingCheckpoint>),
    PlanScan(Box<plan_execution::ExecutionScanJob>),
    PlanTool {
        job: Box<plan_execution::PlanToolJob>,
        response: tokio::sync::oneshot::Sender<Result<PlanToolReply>>,
    },
    FinalCheckpoint(Box<checkpoint_settlement::FinalCheckpointJob>),
    SettlementRefresh {
        engine: Arc<crate::session::provider::threads::ThreadHandle>,
        scope: crate::session::provider::InvocationScope,
        checkout: crate::session::provider::threads::SettlementCheckout,
    },
    AcknowledgeTurn {
        cell: Arc<crate::session::provider::threads::SettlementCell>,
        requirement: SettlementRequirement,
        unsent: Vec<crate::session::provider::SteerCommand>,
    },
    UserSteering {
        flight: SteeringGuard,
        engine: Arc<crate::session::provider::threads::ThreadHandle>,
        scope: crate::session::provider::InvocationScope,
        input: crate::session::provider::SteerCommand,
    },
}

impl ExchangeJob {
    /// Allow cleanup and settlement to finish after the session stops accepting new work.
    pub(in crate::session) fn runs_during_stop(&self) -> bool {
        match self {
            Self::StartCleanup(_)
            | Self::StartFailureCheckpoint(_)
            | Self::FailureCheckpoint(_)
            | Self::FinalCheckpoint(_)
            | Self::FailureBaseline(_)
            | Self::CancelProvider { .. }
            | Self::QuestionStop { .. }
            | Self::PreviousBaseline(_)
            | Self::PreviousCheckpoint(_)
            | Self::SettlementRefresh { .. }
            | Self::AcknowledgeTurn { .. }
            | Self::GoalProgress(_)
            | Self::ExecutionProgress(_)
            | Self::PlanSubmission(_) => true,
            Self::CaptureCheckpoint(_)
            | Self::OpenThread { .. }
            | Self::QuestionCatalog(_)
            | Self::Stream(_)
            | Self::SendStartup(_)
            | Self::SendOpeningError(_)
            | Self::SendFailure(_)
            | Self::SendEvents(_)
            | Self::SendAnswers { .. }
            | Self::SendMutation { .. }
            | Self::SendResponse(..)
            | Self::LivePlanSubmission(_)
            | Self::PlanScan(_)
            | Self::PlanTool { .. }
            | Self::UserSteering { .. } => false,
        }
    }
    /// Acknowledge discarded work so the reducer cannot wait on a job that never starts.
    pub(in crate::session) fn retire(self) -> ExchangeEvent {
        ExchangeEvent::JobFailed(TurnCancelledError.into())
    }

    /// Keep editor writes in session order.
    fn sends_updates(&self) -> bool {
        matches!(
            self,
            Self::Stream(_)
                | Self::SendStartup(_)
                | Self::SendOpeningError(_)
                | Self::SendFailure(_)
                | Self::SendEvents(_)
                | Self::SendAnswers { .. }
                | Self::SendMutation { .. }
                | Self::SendResponse(..)
        )
    }

    /// Report a job panic through the same failure path as a returned error.
    pub(super) async fn run(self) -> Result<ExchangeEvent> {
        use futures_util::FutureExt;
        std::panic::AssertUnwindSafe(self.execute())
            .catch_unwind()
            .await
            .unwrap_or_else(|_| {
                Err(crate::error::HarnessError::Rejected(
                    "exchange job panicked".to_owned(),
                ))
            })
    }

    async fn execute(self) -> Result<ExchangeEvent> {
        match self {
            Self::PreviousBaseline(job) => Ok(ExchangeEvent::PreviousBaselineReady(job.finish().await)),
            Self::PreviousCheckpoint(job) => Ok(ExchangeEvent::PreviousCheckpointReady(job.run().await)),
            Self::SendStartup(updates) => Ok(ExchangeEvent::StartupSent(updates.send_and_flush().await)),
            Self::SendOpeningError(events) => Ok(ExchangeEvent::OpeningErrorSent(Ok(events))),
            Self::SendFailure(updates) => Ok(ExchangeEvent::FailureSent(updates.send_and_flush().await)),
            Self::SendEvents(updates) => Ok(ExchangeEvent::EventsSent(updates.send_and_flush().await)),
            Self::SendAnswers { updates, prompt } => Ok(ExchangeEvent::AnswersSent {
                result: updates.send_and_flush().await,
                prompt,
            }),
            Self::SendMutation { cell, id, updates } => Ok(ExchangeEvent::MutationSent {
                cell,
                id,
                result: updates.send_and_flush().await,
            }),
            Self::CaptureCheckpoint(job) => Ok(ExchangeEvent::OpeningCheckpoint(
                Box::new(job.run().await),
            )),
            Self::CancelProvider {
                recovery,
                engine,
                mut native,
                scope,
            } => {
                use crate::session::recovery::Recovery;
                let mut cleanup = match recovery {
                    Recovery::Keep => Ok(()),
                    Recovery::Interrupt | Recovery::Block(_) => engine.cancel_exchange(scope).await,
                    Recovery::ReplaceSession => engine.close().await,
                };
                while let Some(result) = native.join_next().await {
                    if let Err(error) = result
                        && cleanup.is_ok()
                    {
                        cleanup = Err(crate::session::provider::lifecycle_error::classify_source(
                            forge_provider_api::ProviderOperation::ThreadClose,
                            &error,
                        ));
                    }
                }
                Ok(ExchangeEvent::CleanupCompleted(cleanup))
            }
            Self::FailureBaseline(job) => {
                Ok(ExchangeEvent::FailureBaselineCompleted(job.run().await))
            }
            Self::StartCleanup(job) => {
                Ok(ExchangeEvent::StartCleanupCompleted(job.run().await))
            }
            Self::StartFailureCheckpoint(job) => Ok(
                ExchangeEvent::StartFailureCheckpointCompleted(job.run().await),
            ),
            Self::SendResponse(pending_updates, diff) => {
                let pinned_diff = match diff {
                    Some(diff) => match diff.resolve().await {
                        Ok(pinned) => Some(pinned),
                        Err(error) => {
                            tracing::warn!(%error, "could not pin linked diff revisions");
                            None
                        }
                    },
                    None => None,
                };
                Ok(ExchangeEvent::ResponseSent {
                    result: pending_updates.send_and_flush().await,
                    pinned_diff,
                })
            }
            Self::FailureCheckpoint(job) => Ok(ExchangeEvent::FailureCheckpointCompleted(
                job.run().await,
            )),
            Self::PlanSubmission(job) | Self::LivePlanSubmission(job) => {
                Ok(ExchangeEvent::PlanSubmissionCompleted(job.run().await))
            }
            Self::GoalProgress(job) => Ok(ExchangeEvent::GoalProgressCompleted(Box::new(
                job.run().await,
            ))),
            Self::ExecutionProgress(job) => Ok(ExchangeEvent::ExecutionProgressCompleted(
                Box::new(job.run().await),
            )),
            Self::OpenThread { registry, session_id, cancellation } => {
                let result = tokio::select! {
                    biased;
                    () = cancellation.cancelled() => Err(TurnCancelledError.into()),
                    thread = registry.open_thread(&session_id) => thread.map_err(Into::into),
                };
                Ok(ExchangeEvent::ThreadOpened(result))
            }
            Self::QuestionStop {
                provider,
                engine,
                scope,
                fallback,
                checkpoint,
                capability,
            } => {
                let result = async {
                    let provider_session_id = provider
                        .retained_session_id(&scope.thread())
                        .await
                        .or(fallback);
                    engine
                        .cancel_exchange(scope)
                        .await
                        .context("stop execution for required questions")?;
                    Ok(TurnReport {
                        native: crate::session::provider::TurnMetadata {
                            provider_session_id,
                            provider_checkpoint_id: checkpoint,
                            capability,
                            ..Default::default()
                        },
                        ..Default::default()
                    })
                }
                .await;
                Ok(ExchangeEvent::QuestionStopped(Box::new(result)))
            }
            Self::QuestionCatalog(job) => Ok(ExchangeEvent::QuestionCatalog(job.run().await)),
            Self::Stream(pending_updates) => Ok(match pending_updates.send().await {
                Ok(events) => ExchangeEvent::Streamed(events),
                Err(error) => ExchangeEvent::JobFailed(error),
            }),
            Self::PlanScan(job) => Ok(ExchangeEvent::PlanScanned(Box::new(job.run().await))),
            Self::PlanTool {
                job,
                response,
            } => Ok(ExchangeEvent::PlanToolEvidence {
                response,
                result: Box::new(job.run().await),
            }),
            Self::FinalCheckpoint(job) => Ok(ExchangeEvent::FinalCheckpoint(job.run().await)),
            Self::SettlementRefresh {
                engine,
                scope,
                checkout,
            } => Ok(ExchangeEvent::SettlementReady {
                checkout,
                ready: Box::new(engine.wait_ready(scope).await),
            }),
            Self::AcknowledgeTurn {
                cell,
                requirement,
                unsent,
            } => {
                use crate::session::provider::threads::SettlementError;
                for input in unsent {
                    if let Err(error) = input.cancel_before_send() {
                        return Ok(ExchangeEvent::TurnAcknowledged(Err(
                            SettlementError::Provider(
                                crate::session::provider::lifecycle_error::classify(
                                    forge_provider_api::ProviderOperation::TurnStart,
                                    error,
                                ),
                            ),
                        )));
                    }
                }
                if let Err(error) = cell.validate_mutations() {
                    return Ok(ExchangeEvent::TurnAcknowledged(Err(
                        SettlementError::Provider(error),
                    )));
                }
                let mut checkout = match cell.checkout() {
                    Ok(checkout) => checkout,
                    Err(error) => {
                        return Ok(ExchangeEvent::TurnAcknowledged(Err(
                            SettlementError::Provider(error),
                        )));
                    }
                };
                let result = match checkout.ticket() {
                    Some(ticket) => ticket.acknowledge().await,
                    None => match requirement {
                        SettlementRequirement::Native => Err(SettlementError::Unavailable),
                        SettlementRequirement::CancelledBeforeSend => Ok(()),
                        SettlementRequirement::LostBinding(provider) => provider
                            .await_disposal()
                            .await
                            .map_err(SettlementError::Provider),
                    },
                };
                if result.is_ok() {
                    checkout.take();
                }
                Ok(ExchangeEvent::TurnAcknowledged(result))
            }
            Self::UserSteering {
                flight,
                engine,
                scope,
                mut input,
            } => {
                let result = match input.bind_invocation(&scope) {
                    Ok(()) => engine
                        .steer(scope, input.submission.clone(), flight.sent.clone())
                        .await
                        .map_err(crate::error::HarnessError::from),
                    Err(error) => Err(error),
                };
                Ok(match input.settle_send(result) {
                    Ok(input) => ExchangeEvent::SteeringFinished(input, flight),
                    Err(error) => ExchangeEvent::JobFailed(error),
                })
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test]
    async fn last_editor_update_precedes_input_result() -> Result<()> {
        let (sink, updates) = updates::channel();
        let mut jobs = ExchangeJobs::new(updates);
        sink.send_wait(SessionUpdate::ChecksChanged).await?;
        let result = ExchangeResult { response: Ok(CommandReply::Empty), event: Vec::new() };
        let progress = jobs.schedule(ExchangeAction::Finish(Box::new(result)))?;
        assert!(matches!(progress, ExchangeProgress::Waiting));
        assert!(matches!(jobs.next(None).await, ExchangeWake::Update(update)
            if matches!(*update, SessionUpdate::ChecksChanged)));
        assert!(matches!(jobs.next(None).await, ExchangeWake::Event(event)
            if matches!(*event, ExchangeEvent::UpdatesDrained)));
        assert!(matches!(jobs.schedule(ExchangeAction::Wait)?, ExchangeProgress::Finished(_)));
        Ok(())
    }
}
