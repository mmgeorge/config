//! Poll provider work alongside one ordered queue of editor updates.

use super::*;
use crate::session::recovery::RecoveryAction;
use crate::session::services::StopResources;
use futures_util::future::BoxFuture;
use std::collections::VecDeque;
use tokio::task::JoinSet;

pub(in crate::session) enum ExchangeProgress {
    Waiting,
    Finished(Box<ExchangeResult>),
    Failed(crate::error::HarnessError, RecoveryAction),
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
    /// Begin the opening or continue cleanup after earlier jobs have left the exchange.
    pub(super) after_jobs: Option<Box<ExchangeStep>>,
    /// Collection can interrupt a running turn while its jobs finish.
    interrupt: Option<Box<ExchangeStep>>,
    result: ExchangeProgress,
    stop_resources: Option<StopResources>,
    /// Hold opening results while a priority command owns the session.
    pub(in crate::session) can_advance: bool,
}

impl ExchangeJobs {
    pub(in crate::session) fn new(
        updates: updates::SessionUpdateStream,
        stop_resources: Option<StopResources>,
    ) -> Self {
        Self {
            tasks: JoinSet::new(),
            writer: JoinSet::new(),
            writes: VecDeque::new(),
            pending: VecDeque::new(),
            updates,
            after_jobs: Some(Box::new(ExchangeStep::Open(start::OpeningStep::Begin))),
            interrupt: None,
            result: ExchangeProgress::Waiting,
            stop_resources,
            can_advance: false,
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
        !matches!(self.result, ExchangeProgress::Waiting)
    }

    /// Read the last buffered updates before closing the exchange or reporting a failed input.
    pub(in crate::session) async fn next(
        &mut self,
        request: Option<&mut InputRequest>,
    ) -> ExchangeWake {
        if let Some(step) = self.interrupt.take() {
            return ExchangeWake::Event(Box::new(ExchangeEvent::Progress(step)));
        }
        let idle = self.idle() && self.pending.is_empty();
        if idle && self.can_advance && let Some(step) = self.after_jobs.take() {
            return ExchangeWake::Event(Box::new(ExchangeEvent::Progress(step)));
        }
        if self.finished() && idle {
            if let Some(update) = self.updates.try_recv() {
                return ExchangeWake::Update(update);
            }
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
            }, if !self.finished() => event?,
            Some(result) = self.writer.join_next(), if self.can_advance && !self.writer.is_empty() => result??,
            Some(result) = self.tasks.join_next(), if self.can_advance && !self.tasks.is_empty() => result??,
        };
        Ok(ExchangeWake::Event(Box::new(event)))
    }

    /// Advance ordered writes after the preceding event has been applied.
    pub(in crate::session) fn schedule(
        &mut self,
        action: ExchangeAction,
    ) -> ExchangeProgress {
        match action {
            ExchangeAction::Wait => {}
            ExchangeAction::Run(job) => self.enqueue(job),
            ExchangeAction::AfterJobs(step) => self.after_jobs = Some(step),
            ExchangeAction::CollectInput { sends, opening } => {
                let step = Box::new(ExchangeStep::End(end_input::EndStep::Collect {
                    sends,
                    resources: self.stop_resources.take(),
                }));
                // An opening can still hold a checkpoint needed by cleanup.
                if opening {
                    self.after_jobs = Some(step);
                } else {
                    self.interrupt = Some(step);
                }
            }
            ExchangeAction::Finish(result) => self.complete(ExchangeProgress::Finished(result)),
            ExchangeAction::Stopped(error, action) => {
                self.complete(ExchangeProgress::Failed(error, action));
            }
        }
        self.next_write();
        if self.idle() && self.updates.is_empty() {
            return std::mem::replace(&mut self.result, ExchangeProgress::Waiting);
        }
        ExchangeProgress::Waiting
    }

    fn complete(&mut self, result: ExchangeProgress) {
        // A scan can race the last acknowledgment. Join running work, never start more.
        self.pending.clear();
        self.after_jobs = None;
        self.result = result;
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
        self.can_advance = true;
        while !self.idle() {
            self.next_write();
            let wake = self.next_event(None).await;
            receive(wake);
        }
        while let Some(update) = self.updates.try_recv() {
            receive(Ok(ExchangeWake::Update(update)));
        }
    }
}

/// Own provider work that can run without retaining a session state guard.
pub(in crate::session) enum ExchangeJob {
    Open(BoxFuture<'static, Result<start::OpeningStep>>),
    Finish(BoxFuture<'static, Result<finish_turn::FinishStep>>),
    Collect(BoxFuture<'static, end_input::EndStep>),
    /// Publish an ordered batch before the next exchange operation.
    Publish {
        updates: PendingUpdates,
        next: Box<ExchangeStep>,
    },
    Stream(PendingUpdates),
    SendEvents(PendingUpdates),
    SendMutation {
        cell: Arc<crate::session::provider::threads::SettlementCell>,
        id: crate::session::provider::threads::TurnMutationId,
        updates: PendingUpdates,
    },
    LivePlanSubmission(Box<plan_submission::PlanSubmissionJob>),
    PlanTool {
        job: Box<plan_execution::PlanToolJob>,
        response: tokio::sync::oneshot::Sender<Result<PlanToolReply>>,
    },
    UserSteering(BoxFuture<'static, Result<ExchangeEvent>>),
}

impl ExchangeJob {
    /// Allow cleanup and settlement to finish after the session stops accepting new work.
    pub(in crate::session) fn runs_during_stop(&self) -> bool {
        match self {
            Self::Finish(_) | Self::Collect(_) => true,
            Self::Open(_)
            | Self::Stream(_)
            | Self::SendEvents(_)
            | Self::SendMutation { .. }
            | Self::Publish { .. }
            | Self::LivePlanSubmission(_)
            | Self::PlanTool { .. }
            | Self::UserSteering(_) => false,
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
                | Self::Publish { .. }
        )
    }

    /// Report a job panic through the same failure path as a returned error.
    ///
    /// An opening or finishing error is an event, so Stop can discard it with the job's other work.
    pub(super) async fn run(self) -> Result<ExchangeEvent> {
        use futures_util::FutureExt;
        let collecting = matches!(self, Self::Collect(_));
        let reports_error = matches!(self, Self::Open(_) | Self::Finish(_));
        let result = std::panic::AssertUnwindSafe(self.execute())
            .catch_unwind()
            .await
            .unwrap_or_else(|_| {
                Err(crate::error::HarnessError::Rejected(
                    "exchange job panicked".to_owned(),
                ))
            });
        match result {
            Err(error) if collecting => Ok(ExchangeEvent::Progress(Box::new(ExchangeStep::End(end_input::EndStep::Failed(error))))),
            Err(error) if reports_error => Ok(ExchangeEvent::JobFailed(error)),
            result => result,
        }
    }

    async fn execute(self) -> Result<ExchangeEvent> {
        match self {
            Self::Open(job) => Ok(ExchangeEvent::Progress(Box::new(ExchangeStep::Open(job.await?)))),
            Self::Finish(job) => Ok(ExchangeEvent::Progress(Box::new(ExchangeStep::Finish(job.await?)))),
            Self::Collect(job) => Ok(ExchangeEvent::Progress(Box::new(ExchangeStep::End(job.await)))),
            Self::Publish { updates, next } => Ok(ExchangeEvent::Published {
                result: updates.send_and_flush().await,
                next,
            }),
            Self::SendEvents(updates) => {
                Ok(ExchangeEvent::EventsSent(updates.send_and_flush().await))
            }
            Self::SendMutation { cell, id, updates } => Ok(ExchangeEvent::MutationSent {
                cell,
                id,
                result: updates.send_and_flush().await,
            }),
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
            Self::UserSteering(job) => job.await,
        }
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
            response: Ok(()),
            events: Vec::new(),
        };
        let progress = jobs.schedule(ExchangeAction::Finish(Box::new(result)));
        assert!(matches!(progress, ExchangeProgress::Waiting));
        assert!(matches!(jobs.next(None).await, ExchangeWake::Update(update)
            if matches!(*update, SessionUpdate::ChecksChanged)));
        assert!(matches!(jobs.next(None).await, ExchangeWake::Event(event)
            if matches!(*event, ExchangeEvent::UpdatesDrained)));
        assert!(matches!(
            jobs.schedule(ExchangeAction::Wait),
            ExchangeProgress::Finished(_)
        ));
        Ok(())
    }
}
