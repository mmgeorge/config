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
    pub(in crate::session) async fn run(
        self,
    ) -> Result<checkpoint_settlement::FinalCheckpointResult> {
        tokio::select! {
            biased;
            () = self.cancellation.cancelled() => Err(TurnCancelledError.into()),
            result = self.capture.run() => result,
        }
    }
}

/// Apply pending provider events and start the next checkpoint if needed.
pub(in crate::session) fn advance_pending_close(
    session: &mut Session,
    exchange: &mut Arc<Exchange>,
    events: &mut Vec<EditorUpdate>,
) -> Result<PendingClose> {
    crate::error::ensure!(
        !session.turn_cancellation.is_requested(),
        "exchange close cancelled"
    );
    events.extend(crate::session::provider_events::drain_session_events(session)?);
    if let Some(current) = super::open_exchange::timeline_exchange(session, &exchange.id)? {
        include_latest_events(exchange, current);
    }
    if exchange.is_finished() {
        return finish_pending_close(session, exchange, events);
    }
    let outcome = exchange
        .finalization_outcome()
        .context("closing exchange has no outcome")?;
    if let Some(active) = session
        .exchange
        .as_mut()
        .filter(|active| active.exchange_id.as_str() == exchange.id)
    {
        if outcome == crate::session::ExchangeOutcome::Cancelled && active.tools_blocked() {
            active.close_tool_gate();
            active.checkpoint.take();
            Arc::make_mut(exchange).finalization_error = None;
            return close_pending_without_checkpoint(session, exchange, outcome, events);
        }
        if let Some(task) = active.checkpoint.take() {
            return Ok(PendingClose::Baseline(task));
        }
    }
    if session.checkpoint.is_none() {
        return close_pending_without_checkpoint(session, exchange, outcome, events);
    }
    let capture = crate::session::checkpoint_settlement::prepare_final_checkpoint(session, exchange, outcome)?;
    Ok(PendingClose::Capture(Box::new(ClosingCheckpoint {
        capture,
        cancellation: session.turn_cancellation.capture(),
    })))
}

/// Persist a completed baseline only to its original exchange.
pub(in crate::session) fn save_pending_baseline(
    session: &mut Session,
    exchange: &mut Arc<Exchange>,
    result: Result<crate::session::checkpoints::CheckpointRecord>,
) -> Result<()> {
    let mut active = session
        .exchange
        .take()
        .context("closing exchange disappeared")?;
    let applied = if active.exchange_id.as_str() == exchange.id {
        active.attach(Arc::clone(exchange));
        let saved = super::opening_checkpoint::save_active_checkpoint(session, &mut active, result);
        *exchange = Arc::clone(active.shared_mut());
        active.begin_close();
        saved
    } else {
        Err(crate::error::HarnessError::Rejected(
            "checkpoint belongs to another exchange".to_string(),
        ))
    };
    session.exchange = Some(active);
    applied
}

/// Commit the capture or close with an unavailable workspace comparison.
pub(in crate::session) fn save_closing_checkpoint(
    session: &mut Session,
    exchange: &mut Arc<Exchange>,
    result: Result<checkpoint_settlement::FinalCheckpointResult>,
    events: &mut Vec<EditorUpdate>,
) -> Result<PendingClose> {
    if result.as_ref().is_err_and(|error| {
        matches!(
            error.kind(),
            crate::error::HarnessError::TurnCancelledError(_)
        )
    }) {
        return Err(TurnCancelledError.into());
    }
    let outcome = exchange
        .finalization_outcome()
        .context("closing exchange has no outcome")?;
    events.extend(crate::session::checkpoint_settlement::save_close(session, Arc::make_mut(exchange), outcome, Some(result), None)?);
    finish_pending_close(session, exchange, events)
}

/// Save an exchange that needs no closing workspace checkpoint.
fn close_pending_without_checkpoint(
    session: &mut Session,
    exchange: &mut Arc<Exchange>,
    outcome: crate::session::ExchangeOutcome,
    events: &mut Vec<EditorUpdate>,
) -> Result<PendingClose> {
    events.extend(crate::session::checkpoint_settlement::save_close(session, Arc::make_mut(exchange), outcome, None, None)?);
    finish_pending_close(session, exchange, events)
}

fn finish_pending_close(
    session: &mut Session,
    exchange: &mut Arc<Exchange>,
    events: &mut Vec<EditorUpdate>,
) -> Result<PendingClose> {
    super::open_exchange::release_exchange(session, &exchange.id);
    session.save_turn_metadata()?;
    events.push(session.state_changed()?);
    events.extend(super::timeline_updates::update_shared_exchange(session, exchange)?.into_update());
    Ok(PendingClose::Closed)
}

/// Keep the failed close in history so a later request can retry it.
pub(in crate::session) fn record_close_error(
    session: &mut Session,
    exchange: &mut Arc<Exchange>,
    error: &crate::error::HarnessError,
) -> Result<()> {
    Arc::make_mut(exchange).finalization_error = Some(crate::error::display_error_chain(error));
    crate::history::exchange::writes::begin_exchange_close(&mut session.store, exchange, session.clock.now_ms())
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
        && (exchange.checkpoint_before.is_some()
            || latest.check_scope_id != exchange.check_scope_id)
    {
        let current = Arc::make_mut(&mut latest);
        current
            .checkpoint_before
            .clone_from(&exchange.checkpoint_before);
        current.check_scope_id.clone_from(&exchange.check_scope_id);
    }
    *exchange = latest;
}
