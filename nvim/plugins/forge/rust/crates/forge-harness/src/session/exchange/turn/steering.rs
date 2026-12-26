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

    pub(super) fn close(&mut self) {
        self.active.retire();
    }

    fn take_unsent(&mut self) -> Vec<SteerCommand> {
        self.active.retire();
        let mut unsent: Vec<_> = self.deferred.drain(..).collect();
        while let Some(input) = self.active.try_receive() {
            unsent.push(input);
        }
        unsent
    }

    fn next_deferred(&mut self) -> Result<Option<SteerCommand>> {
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

impl Turn {
    /// Send the input to the running turn, or keep it if the provider cannot steer.
    pub(in crate::session::exchange) fn steer(
        &mut self,
        input: SteerCommand,
        native_steer: bool,
    ) -> ExchangeAction {
        if !native_steer {
            self.steering.deferred.push_back(input);
            return ExchangeAction::Wait;
        }
        let sent = SendTracker::default();
        self.steering.sent = Some(sent.subscribe());
        ExchangeAction::Run(ExchangeJob::UserSteering {
            flight: self.steering.pending.retain(sent),
            thread: self.thread.clone(),
            scope: self.scope.clone(),
            input,
        })
    }

    /// Keep a steer the provider refused. Only sent messages can extend the turn.
    pub(in crate::session::exchange) fn steering_finished(
        &mut self,
        refused: Option<SteerCommand>,
    ) {
        match refused {
            Some(input) => self.steering.deferred.push_back(input),
            None => self.steering.refresh_reply = true,
        }
    }

    /// Read the reply again if steering extended the turn. Return whether it is being read.
    pub(in crate::session::exchange) fn refresh_steered_reply(&mut self) -> Result<bool> {
        if !std::mem::take(&mut self.steering.refresh_reply) {
            return Ok(false);
        }
        let mut checkout = self.settlement.checkout()?;
        drop(checkout.take());
        let thread = self.thread.clone();
        let scope = self.scope.clone();
        let settlement = self.settlement.clone();
        self.state.spawn(async move {
            let refreshed = thread.wait_ready(scope).await?;
            settlement.set_batches(refreshed.batches)?;
            checkout.replace(refreshed.ticket);
            Ok(ProviderAttempt::Ready(Box::new(refreshed.outcome)))
        });
        Ok(true)
    }

    /// Continue the exchange with steering that the finished turn did not take.
    pub(in crate::session::exchange) fn continue_with_steering(
        &mut self,
        report: &TurnReport,
        is_queued: impl Fn(&str) -> bool,
    ) -> Result<bool> {
        if let Some(id) = &report.provider_session_id {
            self.prompt.request.provider_session_id = Some(id.clone());
        }
        let Some(command) = self.steering.next_deferred()? else {
            return Ok(false);
        };
        let request = &mut self.prompt.request;
        let record = command.submission.record()?;
        request.submission = Some(command.submission.clone());
        request.input = record.request.input.clone();
        request.pending_inputs = Default::default();
        request.pending_message_ids = match record.input_message_id.as_ref() {
            Some(id) if is_queued(id) => [id.clone()].into(),
            _ => Default::default(),
        };
        self.state = PromptState::Pending {
            command: Some(command),
            retry: RetryState::default(),
        };
        Ok(true)
    }

    pub(in crate::session::exchange) fn close_steering(&mut self) {
        self.steering.close();
    }

    /// Stop accepting steering and return what the provider never received.
    pub(in crate::session::exchange) fn take_unsent_steering(&mut self) -> Vec<SteerCommand> {
        self.steering.take_unsent()
    }

    /// Drop unsent steering so its senders can requeue it before the provider restarts.
    pub(in crate::session) fn discard_unsent_steering(&mut self) {
        drop(self.steering.take_unsent());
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
    pub(in crate::session::exchange) sent: SendTracker,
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
