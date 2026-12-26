//! Poll provider work alongside one ordered queue of editor updates.

use super::*;
use crate::session::failure_action::FailureAction;
use crate::session::services::StopResources;
use session_changes::ChangeSource;
use std::collections::VecDeque;
use tokio::task::JoinSet;

pub(in crate::session) enum ExchangeProgress {
    Waiting,
    Finished(Box<ExchangeResult>),
    Failed(crate::error::HarnessError, FailureAction),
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
    /// A job waiting until it is the only one left.
    idle_waiter: Option<tokio::sync::oneshot::Sender<()>>,
    result: Option<Box<ExchangeResult>>,
    session: SessionChanges,
    /// Absent when the input runs without a session loop.
    stop_resources: Option<StopResources>,
    changes: tokio::sync::mpsc::Receiver<SessionChange>,
    /// Hold a job at its next change while a command blocks new work.
    pub(in crate::session) accepts_changes: bool,
}

impl ExchangeJobs {
    pub(in crate::session) fn new(
        updates: updates::SessionUpdateStream,
        stop_resources: Option<StopResources>,
    ) -> Self {
        let (session, changes) = SessionChanges::channel();
        Self {
            tasks: JoinSet::new(),
            writer: JoinSet::new(),
            writes: VecDeque::new(),
            pending: VecDeque::from([ExchangeJob::Open(session.clone())]),
            updates,
            waiting_for_updates: false,
            idle_waiter: None,
            result: None,
            session,
            stop_resources,
            changes,
            accepts_changes: false,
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
    pub(in crate::session) async fn next(
        &mut self,
        request: Option<&mut InputRequest>,
    ) -> ExchangeWake {
        if (self.waiting_for_updates || self.finished()) && self.idle() && self.pending.is_empty() {
            if let Some(update) = self.updates.try_recv() {
                return ExchangeWake::Update(update);
            }
            self.waiting_for_updates = false;
            return ExchangeWake::Event(Box::new(ExchangeEvent::UpdatesDrained));
        }
        self.next_event(request)
            .await
            .unwrap_or_else(|error| ExchangeWake::Event(Box::new(ExchangeEvent::JobFailed(error))))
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
            Some(change) = self.changes.recv(), if self.accepts_changes => ExchangeEvent::Change(change),
            Some(result) = self.writer.join_next(), if !self.writer.is_empty() => result??,
            Some(result) = self.tasks.join_next(), if !self.tasks.is_empty() => result??,
        };
        Ok(ExchangeWake::Event(Box::new(event)))
    }

    /// Advance ordered writes after the preceding event has been applied.
    pub(in crate::session) fn schedule(
        &mut self,
        action: ExchangeAction,
    ) -> Result<ExchangeProgress> {
        match action {
            ExchangeAction::Wait => {}
            ExchangeAction::WaitForUpdates => self.waiting_for_updates = true,
            ExchangeAction::Run(job) => self.enqueue(job),
            ExchangeAction::FinishTurn(finish) => {
                self.enqueue(ExchangeJob::FinishTurn(
                    self.session.for_job(ChangeSource::Finishing),
                    finish,
                ));
            }
            ExchangeAction::FailInput(sends) => {
                self.waiting_for_updates = false;
                self.enqueue(ExchangeJob::FailInput(
                    self.session.for_job(ChangeSource::Failure),
                    sends,
                    self.stop_resources.clone(),
                ));
            }
            ExchangeAction::NotifyWhenIdle(waiter) => self.idle_waiter = Some(waiter),
            ExchangeAction::Finish(result) => {
                // A scan can race the last acknowledgment. Join running work, never start more.
                self.pending.clear();
                self.result = Some(result);
            }
            ExchangeAction::FinishFailure(error, input_action) => {
                crate::error::ensure!(
                    self.idle() && self.pending.is_empty(),
                    "failed input still has pending jobs"
                );
                return Ok(ExchangeProgress::Failed(error, input_action));
            }
        }
        self.next_write();
        if self.tasks.len() <= 1
            && self.pending.is_empty()
            && self.writer.is_empty()
            && let Some(waiter) = self.idle_waiter.take()
        {
            let _ = waiter.send(());
        }
        if self.idle()
            && self.updates.is_empty()
            && let Some(result) = self.result.take()
        {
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
        if self.writer.is_empty()
            && let Some(job) = self.writes.pop_front()
        {
            self.writer.spawn(job.run());
        }
    }

    fn idle(&self) -> bool {
        self.tasks.is_empty() && self.writer.is_empty() && self.writes.is_empty()
    }

    /// Keep draining updates during Stop so a worker waiting for a flush can finish.
    pub(in crate::session) async fn drain(
        &mut self,
        mut receive: impl FnMut(Result<ExchangeWake>),
    ) {
        self.accepts_changes = true;
        while !self.idle() {
            self.next_write();
            let wake = self.next_event(None).await;
            // The input already ended. Drop the request so the job waiting on it can finish.
            if matches!(&wake, Ok(ExchangeWake::Event(event)) if event.answers_job()) {
                continue;
            }
            receive(wake);
        }
        while let Some(update) = self.updates.try_recv() {
            receive(Ok(ExchangeWake::Update(update)));
        }
    }
}

/// Own provider work that can run without retaining a session state guard.
pub(in crate::session) enum ExchangeJob {
    Open(SessionChanges),
    FinishTurn(SessionChanges, finish::TurnFinish),
    /// Send a job's updates in order with the exchange's other updates.
    SendForJob {
        updates: PendingUpdates,
        sent: tokio::sync::oneshot::Sender<Result<()>>,
    },
    Stream(PendingUpdates),
    SendEvents(PendingUpdates),
    SendMutation {
        cell: Arc<crate::session::provider::threads::SettlementCell>,
        id: crate::session::provider::threads::TurnMutationId,
        updates: PendingUpdates,
    },
    /// Close the failed input. The task set holds sends the provider is still answering.
    FailInput(
        SessionChanges,
        JoinSet<Result<ProviderAttempt>>,
        Option<StopResources>,
    ),
    LivePlanSubmission(Box<plan_submission::PlanSubmissionJob>),
    PlanTool {
        job: Box<plan_execution::PlanToolJob>,
        response: tokio::sync::oneshot::Sender<Result<PlanToolReply>>,
    },
    UserSteering {
        flight: SteeringGuard,
        thread: Arc<crate::session::provider::threads::ThreadHandle>,
        scope: crate::session::provider::InvocationScope,
        input: crate::session::provider::SteerCommand,
    },
}

impl ExchangeJob {
    /// Allow cleanup and settlement to finish after the session stops accepting new work.
    pub(in crate::session) fn runs_during_stop(&self) -> bool {
        match self {
            Self::FinishTurn(..) | Self::FailInput(..) => true,
            Self::Open(_)
            | Self::Stream(_)
            | Self::SendEvents(_)
            | Self::SendMutation { .. }
            | Self::SendForJob { .. }
            | Self::LivePlanSubmission(_)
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
                | Self::SendEvents(_)
                | Self::SendMutation { .. }
                | Self::SendForJob { .. }
        )
    }

    /// Report a job panic through the same failure path as a returned error.
    ///
    /// An opening or finishing error is an event, so Stop can discard it with the job's other work.
    pub(super) async fn run(self) -> Result<ExchangeEvent> {
        use futures_util::FutureExt;
        let reports_error = matches!(
            self,
            Self::Open(_) | Self::FinishTurn(..) | Self::FailInput(..)
        );
        let result = std::panic::AssertUnwindSafe(self.execute())
            .catch_unwind()
            .await
            .unwrap_or_else(|_| {
                Err(crate::error::HarnessError::Rejected(
                    "exchange job panicked".to_owned(),
                ))
            });
        match result {
            Err(error) if reports_error => Ok(ExchangeEvent::JobFailed(error)),
            result => result,
        }
    }

    async fn execute(self) -> Result<ExchangeEvent> {
        match self {
            Self::Open(session) => start::open_exchange(&session)
                .await
                .map(|()| ExchangeEvent::JobDone),
            Self::FinishTurn(session, finish) => finish::finish_turn(&session, finish)
                .await
                .map(|()| ExchangeEvent::JobDone),
            Self::SendForJob { updates, sent } => Ok(ExchangeEvent::SentForJob {
                result: updates.send_and_flush().await,
                sent,
            }),
            Self::SendEvents(updates) => {
                Ok(ExchangeEvent::EventsSent(updates.send_and_flush().await))
            }
            Self::SendMutation { cell, id, updates } => Ok(ExchangeEvent::MutationSent {
                cell,
                id,
                result: updates.send_and_flush().await,
            }),
            Self::FailInput(session, sends, resources) => {
                failure::end_failed_input(&session, sends, resources)
                    .await
                    .map(|()| ExchangeEvent::JobDone)
            }
            Self::LivePlanSubmission(job) => {
                Ok(ExchangeEvent::PlanSubmissionCompleted(job.run().await))
            }
            Self::Stream(pending_updates) => Ok(match pending_updates.send().await {
                Ok(events) => ExchangeEvent::Streamed(events),
                Err(error) => ExchangeEvent::JobFailed(error),
            }),
            Self::PlanTool { job, response } => Ok(ExchangeEvent::PlanToolEvidence {
                response,
                result: Box::new(job.run().await),
            }),
            Self::UserSteering {
                flight,
                thread,
                scope,
                mut input,
            } => {
                let result = match input.bind_invocation(&scope) {
                    Ok(()) => thread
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

/// Everything the provider needs before it can release a finished turn.
pub(in crate::session) struct TurnAcknowledgment {
    pub(super) cell: Arc<crate::session::provider::threads::SettlementCell>,
    pub(super) requirement: SettlementRequirement,
    /// Steering the turn accepted but never sent.
    pub(super) unsent: Vec<crate::session::provider::SteerCommand>,
}

impl TurnAcknowledgment {
    /// Return unsent steering to its queue, then acknowledge the turn's result.
    pub(super) async fn run(
        self,
    ) -> Result<(), crate::session::provider::threads::SettlementError> {
        use crate::session::provider::threads::SettlementError;
        for input in self.unsent {
            input.cancel_before_send().map_err(|error| {
                SettlementError::Provider(crate::session::provider::lifecycle_error::classify(
                    forge_provider_api::ProviderOperation::TurnStart,
                    error,
                ))
            })?;
        }
        self.cell
            .validate_mutations()
            .map_err(SettlementError::Provider)?;
        let mut checkout = self.cell.checkout().map_err(SettlementError::Provider)?;
        match (checkout.ticket(), self.requirement) {
            (Some(ticket), _) => ticket.acknowledge().await?,
            (None, SettlementRequirement::Native) => return Err(SettlementError::Unavailable),
            (None, SettlementRequirement::CancelledBeforeSend) => {}
            (None, SettlementRequirement::LostBinding(provider)) => {
                provider
                    .await_disposal()
                    .await
                    .map_err(SettlementError::Provider)?;
            }
        }
        checkout.take();
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test]
    async fn last_editor_update_precedes_input_result() -> Result<()> {
        let (sink, updates) = updates::channel();
        let mut jobs = ExchangeJobs::new(updates, None);
        sink.send_wait(SessionUpdate::ChecksChanged).await?;
        let result = ExchangeResult {
            response: Ok(CommandReply::Empty),
            event: Vec::new(),
        };
        let progress = jobs.schedule(ExchangeAction::Finish(Box::new(result)))?;
        assert!(matches!(progress, ExchangeProgress::Waiting));
        assert!(matches!(jobs.next(None).await, ExchangeWake::Update(update)
            if matches!(*update, SessionUpdate::ChecksChanged)));
        assert!(matches!(jobs.next(None).await, ExchangeWake::Event(event)
            if matches!(*event, ExchangeEvent::UpdatesDrained)));
        assert!(matches!(
            jobs.schedule(ExchangeAction::Wait)?,
            ExchangeProgress::Finished(_)
        ));
        Ok(())
    }
}
