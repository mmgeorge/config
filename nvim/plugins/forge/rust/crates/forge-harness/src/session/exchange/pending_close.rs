//! Finish an interrupted exchange before a new prompt or shutdown can proceed.

use super::*;
use crate::session::checkpoints::CheckpointTask;

pub(in crate::session) enum PendingClose {
    Closed,
    Baseline(CheckpointTask),
    Capture(Box<ClosingCheckpoint>),
}

pub(in crate::session) struct ClosingCheckpoint {
    capture: checkpoint_settlement::FinalCheckpointJob,
    cancellation: Arc<TurnCancellationSignal>,
}

impl ClosingCheckpoint {
    pub(in crate::session) async fn run(self) -> Result<checkpoint_settlement::FinalCheckpointResult> {
        tokio::select! {
            biased;
            () = self.cancellation.cancelled() => Err(TurnCancelledError.into()),
            result = self.capture.run() => result,
        }
    }
}

impl Session {
    /// Apply pending provider events and start the next checkpoint if needed.
    pub(in crate::session) fn advance_pending_close(
        &mut self,
        exchange: &mut Arc<Exchange>,
        events: &mut Vec<SessionEvent>,
    ) -> Result<PendingClose> {
        crate::error::ensure!(
            !self.turn_cancellation.is_requested(),
            "exchange close cancelled"
        );
        events.extend(self.drain_session_events()?);
        if let Some(current) = self.timeline_exchange(&exchange.id)? {
            include_latest_events(exchange, current);
        }
        if exchange.is_finished() {
            return self.finish_pending_close(exchange, events);
        }
        let outcome = exchange.finalization_outcome()
            .context("closing exchange has no outcome")?;
        if let Some(active) = self
            .exchange
            .as_mut()
            .filter(|active| active.exchange_id.as_str() == exchange.id)
        {
            if outcome == crate::session::ExchangeOutcome::Cancelled && active.tools_blocked() {
                active.close_tool_gate();
                active.checkpoint.take();
                Arc::make_mut(exchange).finalization_error = None;
                return self.close_pending_without_checkpoint(exchange, outcome, events);
            }
            if let Some(task) = active.checkpoint.take() {
                return Ok(PendingClose::Baseline(task));
            }
        }
        if self.checkpoint.is_none() {
            return self.close_pending_without_checkpoint(exchange, outcome, events);
        }
        let capture = self.prepare_final_checkpoint(exchange, outcome)?;
        Ok(PendingClose::Capture(Box::new(ClosingCheckpoint {
            capture,
            cancellation: self.turn_cancellation.capture(),
        })))
    }

    /// Persist a completed baseline only to its original exchange.
    pub(in crate::session) fn save_pending_baseline(
        &mut self,
        exchange: &mut Arc<Exchange>,
        result: Result<crate::session::checkpoints::CheckpointRecord>,
    ) -> Result<()> {
        let mut active = self
            .exchange
            .take()
            .context("closing exchange disappeared")?;
        let applied = if active.exchange_id.as_str() == exchange.id {
            self.finish_initial_checkpoint(&mut active, Arc::make_mut(exchange), result)
        } else {
            Err(crate::error::HarnessError::Rejected(
                "checkpoint belongs to another exchange".to_string(),
            ))
        };
        self.exchange = Some(active);
        applied
    }

    /// Commit the capture or close with an unavailable workspace comparison.
    pub(in crate::session) fn save_closing_checkpoint(
        &mut self,
        exchange: &mut Arc<Exchange>,
        result: Result<checkpoint_settlement::FinalCheckpointResult>,
        events: &mut Vec<SessionEvent>,
    ) -> Result<PendingClose> {
        if result.as_ref().is_err_and(|error| {
            matches!(error.kind(), crate::error::HarnessError::TurnCancelledError(_))
        }) {
            return Err(TurnCancelledError.into());
        }
        let committed =
            checkpoint_settlement::FinalCheckpointCommit::from_capture(result, |capture| {
                self.commit_final_checkpoint(Arc::make_mut(exchange), capture)
            })?;
        let Some(diagnostic) = committed.unavailable_reason() else {
            return self.finish_pending_close(exchange, events);
        };
        let outcome = exchange.finalization_outcome()
            .context("closing exchange has no outcome")?;
        Arc::make_mut(exchange).finalization_error = Some(diagnostic);
        self.close_pending_without_checkpoint(exchange, outcome, events)
    }

    /// Save an exchange that needs no closing workspace checkpoint.
    fn close_pending_without_checkpoint(
        &mut self,
        exchange: &mut Arc<Exchange>,
        outcome: crate::session::ExchangeOutcome,
        events: &mut Vec<SessionEvent>,
    ) -> Result<PendingClose> {
        let children = self.child_summaries(&exchange.id)?;
        let settled_children = self.prepare_child_settlement(Arc::make_mut(exchange), &children)?;
        let now_ms = self.clock.now_ms();
        let task_close = self.task_owns_question_gate(exchange)?;
        let store = &mut self.store;
        Arc::make_mut(exchange).commit_finish(outcome, now_ms, |closed| {
            if task_close {
                store.exchange_close_commit(closed, None, &settled_children, |active, workspace_changed| {
                    crate::session::tasks::task_outcome_apply(active, closed, workspace_changed, None, None)
                })?;
                Ok(())
            } else {
                store.save_exchange_close(closed, &settled_children)
            }
        })?;
        self.edits.take();
        self.workspace_baseline.take();
        self.remember_following_usage(exchange);
        self.finish_pending_close(exchange, events)
    }

    fn finish_pending_close(
        &mut self,
        exchange: &mut Arc<Exchange>,
        events: &mut Vec<SessionEvent>,
    ) -> Result<PendingClose> {
        self.release_exchange(&exchange.id);
        self.save_turn_metadata()?;
        events.push(self.event(
            forge_protocol::contract::SessionEventName::ExchangeComplete,
            ExchangeStatus {
                id: &exchange.id,
                state: exchange.state(),
            },
        )?);
        events.extend(self.update_shared_exchange(exchange)?.document_event()?);
        Ok(PendingClose::Closed)
    }

    /// Keep the failed close in history so a later request can retry it.
    pub(in crate::session) fn record_close_error(
        &mut self,
        exchange: &mut Arc<Exchange>,
        error: &crate::error::HarnessError,
    ) -> Result<()> {
        Arc::make_mut(exchange).finalization_error = Some(crate::error::display_error_chain(error));
        self.store.begin_exchange_close(exchange, self.clock.now_ms())
    }
}

// A late event can update the timeline before the closing checkpoint finishes.
// Preserve the cancellation and baseline that have only been saved locally.
fn include_latest_events(exchange: &mut Arc<Exchange>, mut latest: Arc<Exchange>) {
    if Arc::ptr_eq(exchange, &latest) {
        return;
    }
    if exchange.state() == ExchangeState::Finalizing && latest.state() == ExchangeState::Running {
        Arc::make_mut(&mut latest).phase.clone_from(&exchange.phase);
    }
    if latest.checkpoint_before.is_none()
        && (exchange.checkpoint_before.is_some() || latest.check_scope_id != exchange.check_scope_id)
    {
        let current = Arc::make_mut(&mut latest);
        current.checkpoint_before.clone_from(&exchange.checkpoint_before);
        current.check_scope_id.clone_from(&exchange.check_scope_id);
    }
    *exchange = latest;
}
