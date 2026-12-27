//! Send steering to the running turn, or keep it for the exchange's next prompt.

use std::collections::VecDeque;
use std::sync::atomic::AtomicUsize;

use forge_provider_api::submission::{SendConfirmationReceiver, SendTracker};
use tokio::sync::Notify;

use super::*;
use crate::session::provider::{ActiveSteering, SteerCommand};

pub(crate) struct TurnSteering {
    active: ActiveSteering,
    deferred: VecDeque<SteerCommand>,
    pending: Arc<PendingSteering>,
    /// Hold the next steer until the provider has this one.
    sent: Option<SendConfirmationReceiver>,
    /// Accepted steering extends the turn, so its result must be read again.
    refresh_reply: bool,
}

impl TurnSteering {
    pub(super) fn new(active: ActiveSteering) -> Self {
        Self {
            active,
            deferred: VecDeque::new(),
            pending: Arc::default(),
            sent: None,
            refresh_reply: false,
        }
    }

    pub(super) fn is_settled(&self) -> bool {
        self.pending.is_empty()
    }

    /// Wait for new input. Return `None` when the turn should check its own state again.
    pub(super) async fn next(&mut self, replied: bool) -> Result<Option<SteerCommand>> {
        if replied {
            self.pending.changed.notified().await;
            return Ok(None);
        }
        if let Some(sent) = &mut self.sent {
            // A failed or unconfirmed steer also lets the next one go.
            let _ = sent.wait().await;
            self.sent = None;
            return Ok(None);
        }
        if !self.deferred.is_empty() {
            return std::future::pending().await;
        }
        self.active
            .receive()
            .await
            .context("parent input receiver closed")
            .map(Some)
    }

    /// Track this send until the session applies its result or drops the job.
    pub(super) fn send(
        &mut self,
        mut input: SteerCommand,
        thread: Arc<ThreadHandle>,
        scope: provider::InvocationScope,
    ) -> ExchangeAction {
        let sent = SendTracker::default();
        self.sent = Some(sent.subscribe());
        let flight = self.pending.retain(sent);
        ExchangeAction::Run(ExchangeJob::UserSteering(Box::pin(async move {
            let result = match input.bind_invocation(&scope) {
                Ok(()) => thread
                    .steer(scope, input.submission.clone(), flight.sent.clone())
                    .await
                    .map_err(crate::HarnessError::from),
                Err(error) => Err(error),
            };
            Ok(match input.settle_send(result) {
                Ok(input) => ExchangeEvent::SteeringFinished(input, flight),
                Err(error) => ExchangeEvent::JobFailed(error),
            })
        })))
    }

    pub(super) fn defer(&mut self, input: SteerCommand) {
        self.deferred.push_back(input);
    }

    /// Keep a steer the provider refused. Only sent messages can extend the turn.
    pub(in crate::session::exchange) fn finish(
        &mut self,
        refused: Option<SteerCommand>,
    ) {
        match refused {
            Some(input) => self.defer(input),
            None => self.refresh_reply = true,
        }
    }

    pub(super) fn take_reply_refresh(&mut self) -> bool {
        std::mem::take(&mut self.refresh_reply)
    }

    pub(in crate::session::exchange) fn close(&mut self) {
        self.active.retire();
    }

    /// Drop unsent steering so its senders can requeue it before the provider restarts.
    pub(in crate::session) fn discard_unsent(&mut self) {
        drop(self.take_unsent());
    }

    /// Stop accepting steering and return what the provider never received.
    pub(in crate::session::exchange) fn take_unsent(&mut self) -> Vec<SteerCommand> {
        self.active.retire();
        let mut unsent: Vec<_> = self.deferred.drain(..).collect();
        while let Some(input) = self.active.try_receive() {
            unsent.push(input);
        }
        unsent
    }

    pub(super) fn next_deferred(&mut self) -> Result<Option<SteerCommand>> {
        while let Some(input) = self.active.try_receive() {
            self.deferred.push_back(input);
        }
        // Generated inputs continue this exchange. Ordinary follow-ups start their own.
        for _ in 0..self.deferred.len() {
            let input = self.deferred.pop_front().expect("deferred input");
            if let Some(input) = input.release_as_follow_up()? {
                self.deferred.push_back(input);
            }
        }
        Ok(self.deferred.pop_front())
    }
}

/// Count steering requests until the session applies their results or drops them.
#[derive(Default)]
struct PendingSteering {
    count: AtomicUsize,
    changed: Notify,
}

impl PendingSteering {
    /// Hold the turn open until the request finishes.
    fn retain(self: &Arc<Self>, sent: SendTracker) -> SteeringGuard {
        self.count.fetch_add(1, Ordering::AcqRel);
        SteeringGuard {
            pending: self.clone(),
            sent,
        }
    }

    fn is_empty(&self) -> bool {
        self.count.load(Ordering::Acquire) == 0
    }
}

/// Release a request even if its task never ran.
pub(crate) struct SteeringGuard {
    pending: Arc<PendingSteering>,
    sent: SendTracker,
}

impl SteeringGuard {
    /// Mark the send as lost unless the provider already confirmed it.
    fn mark_unconfirmed_send_lost(&self) {
        // The worker guard records the loss when it drops.
        drop(self.sent.observe_worker());
    }
}

impl Drop for SteeringGuard {
    fn drop(&mut self) {
        // Codex never confirms a steer, so the end of the request releases the next one.
        self.mark_unconfirmed_send_lost();
        self.pending.count.fetch_sub(1, Ordering::AcqRel);
        self.pending.changed.notify_one();
    }
}
