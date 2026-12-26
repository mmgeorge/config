//! Let a job change the session between its waits, in the session loop's order.

use tokio::sync::{mpsc, oneshot};

use super::*;

/// Ask the session loop to act for a job that is waiting on it.
///
/// Dropping the request refuses it, and the waiting job ends as cancelled.
pub(crate) enum SessionChange {
    Apply(WaitingChange),
    /// Deliver updates through the exchange's one ordered writer.
    Send {
        updates: PendingUpdates,
        sent: oneshot::Sender<Result<()>>,
    },
    /// Answer once the waiting job is the only one still running.
    WaitForOtherJobs(oneshot::Sender<()>),
}

/// Decide when Stop or a failure takes the session away from a job.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum ChangeSource {
    Opening,
    /// An opening saves a checkpoint it already captured, even after Stop.
    OpeningEvidence,
    Finishing,
    /// Cleanup continues after everything else has ended.
    Failure,
}

/// A change the loop tries after each event until it applies.
pub(crate) struct WaitingChange {
    source: ChangeSource,
    /// Return `false` to try again after the next event.
    apply: Box<dyn FnMut(&mut Session, &mut InputRequest) -> bool + Send>,
}

/// Reach the session from a job without holding its lock across a wait.
#[derive(Clone)]
pub(in crate::session) struct SessionChanges {
    sender: mpsc::Sender<SessionChange>,
    source: ChangeSource,
}

impl SessionChanges {
    /// Pair one job with the loop. The job waits for each change before it requests the next.
    pub(super) fn channel() -> (Self, mpsc::Receiver<SessionChange>) {
        let (sender, receiver) = mpsc::channel(1);
        (
            Self {
                sender,
                source: ChangeSource::Opening,
            },
            receiver,
        )
    }

    /// Use the same connection for another kind of job.
    pub(super) fn for_job(&self, source: ChangeSource) -> Self {
        Self {
            sender: self.sender.clone(),
            source,
        }
    }

    /// Change the session, or fail as cancelled if the input already ended.
    pub(super) async fn apply<T: Send + 'static>(
        &self,
        change: impl FnOnce(&mut Session, &mut InputRequest) -> Result<T> + Send + 'static,
    ) -> Result<T> {
        let mut change = Some(change);
        self.request(self.source, move |session, request| {
            change.take().expect("an applied change runs once")(session, request).map(Some)
        })
        .await
    }

    /// Save a captured checkpoint even if Stop arrived during the capture.
    pub(super) async fn save<T: Send + 'static>(
        &self,
        change: impl FnOnce(&mut Session, &mut InputRequest) -> Result<T> + Send + 'static,
    ) -> Result<T> {
        let mut change = Some(change);
        self.request(ChangeSource::OpeningEvidence, move |session, request| {
            change.take().expect("an applied change runs once")(session, request).map(Some)
        })
        .await
    }

    /// Try the change after each event until it returns a value.
    pub(super) async fn wait_until<T: Send + 'static>(
        &self,
        change: impl FnMut(&mut Session, &mut InputRequest) -> Result<Option<T>> + Send + 'static,
    ) -> Result<T> {
        self.request(self.source, change).await
    }

    /// Wait until the editor has received the updates and everything sent before them.
    pub(super) async fn send(&self, updates: PendingUpdates) -> Result<()> {
        let (sent, result) = oneshot::channel();
        self.sender
            .send(SessionChange::Send { updates, sent })
            .await
            .map_err(|_| TurnCancelledError)?;
        result.await.map_err(|_| TurnCancelledError)?
    }

    /// Wait until every other job has ended and the editor has their updates.
    pub(super) async fn wait_for_other_jobs(&self) -> Result<()> {
        let (reply, idle) = oneshot::channel();
        self.sender
            .send(SessionChange::WaitForOtherJobs(reply))
            .await
            .map_err(|_| TurnCancelledError)?;
        idle.await.map_err(|_| TurnCancelledError.into())
    }

    async fn request<T: Send + 'static>(
        &self,
        source: ChangeSource,
        mut change: impl FnMut(&mut Session, &mut InputRequest) -> Result<Option<T>> + Send + 'static,
    ) -> Result<T> {
        let (reply, result) = oneshot::channel();
        let mut reply = Some(reply);
        let apply = Box::new(move |session: &mut Session, request: &mut InputRequest| {
            let Some(value) = change(session, request).transpose() else {
                return false;
            };
            if let Some(reply) = reply.take() {
                let _ = reply.send(value);
            }
            true
        });
        self.sender
            .send(SessionChange::Apply(WaitingChange { source, apply }))
            .await
            .map_err(|_| TurnCancelledError)?;
        result.await.map_err(|_| TurnCancelledError)?
    }
}

impl InputRequest {
    /// Refuse a waiting change once a failure or Stop has taken over its input.
    pub(super) fn refuse_ended_change(&self, waiting: &mut Option<WaitingChange>) {
        waiting.take_if(|change| self.refuses(change));
    }

    pub(super) fn refuses(&self, change: &WaitingChange) -> bool {
        match change.source {
            ChangeSource::Opening => self.ended(),
            ChangeSource::Finishing => self.failure.is_some(),
            ChangeSource::OpeningEvidence | ChangeSource::Failure => false,
        }
    }
}

impl Session {
    /// Apply the job's change after every provider event that arrived before it.
    pub(super) fn apply_waiting_change(
        &mut self,
        request: &mut InputRequest,
        waiting: &mut Option<WaitingChange>,
    ) -> Result<()> {
        request.refuse_ended_change(waiting);
        if waiting.is_none() {
            return Ok(());
        }
        if let Some(running) = request.running_mut()
            && let Err(error) = running.turn.drain_events()
        {
            // Cleanup continues with the events that did arrive.
            if !running.turn.failing() {
                return Err(error);
            }
            self.fail_input(request, error)?;
        }
        if request
            .running()
            .is_some_and(|running| !running.turn.events.is_settled())
        {
            return Ok(());
        }
        // Reading the late events can fail the input.
        request.refuse_ended_change(waiting);
        let Some(mut change) = waiting.take() else {
            return Ok(());
        };
        if !(change.apply)(self, request) {
            *waiting = Some(change);
        }
        Ok(())
    }
}
