//! Open an exchange, keep it across prompts and release it when it closes.

use std::sync::Arc;

use crate::error::{Context, Result};
use crate::session::timeline::{SessionTimeline, TimelineChange};
use crate::session::{ActiveExchange, Exchange, ExchangeState, Session, edits};

/// Prefer the exchange waiting for input over a newer queued opening.
pub(in crate::session) fn current_exchange(session: &Session) -> Result<Option<Arc<Exchange>>> {
    let timeline = SessionTimeline::lock(&session.view.timeline)?;
    Ok(selected_exchange(session, &timeline).cloned())
}

fn selected_exchange<'a>(session: &Session, timeline: &'a SessionTimeline) -> Option<&'a Arc<Exchange>> {
    waiting_exchange_id(session)
        .and_then(|id| timeline.live_exchange(id))
        .or_else(|| timeline.unfinished_exchange())
}

pub(crate) fn waiting_exchange_id(session: &Session) -> Option<&str> {
    session.exchange
        .as_ref()
        .filter(|active| active.waiting())
        .map(|active| active.exchange_id.as_str())
}

pub(in crate::session) fn waiting_exchange(session: &Session) -> Result<Option<Arc<Exchange>>> {
    let Some(id) = waiting_exchange_id(session) else {
        return Ok(None);
    };
    live_exchange(session, id)
}

pub(crate) fn live_exchange(session: &Session, id: &str) -> Result<Option<Arc<Exchange>>> {
    Ok(SessionTimeline::lock(&session.view.timeline)?
        .live_exchange(id)
        .filter(|exchange| exchange.session_id == session.info.id)
        .cloned())
}

pub(super) fn finalizing_exchange(session: &Session) -> Result<Option<Arc<Exchange>>> {
    Ok(SessionTimeline::lock(&session.view.timeline)?
        .finalizing_exchange()
        .cloned())
}

/// Include completed records so late acknowledgements can't reopen a stopped exchange.
pub(in crate::session) fn timeline_exchange(session: &Session, id: &str) -> Result<Option<Arc<Exchange>>> {
    Ok(SessionTimeline::lock(&session.view.timeline)?.shared_exchange(id))
}

pub(in crate::session) fn waiting_for_checks(
    session: &Session,
    exchange: Option<&Exchange>,
) -> Result<bool> {
    match exchange {
        Some(exchange) if exchange.is_waiting() => {
            session.view.check_runner.has_pending_checks(&exchange.id)
        }
        _ => Ok(false),
    }
}

/// Ignore the last provider invocation while this exchange waits for checks.
pub(in crate::session) fn steering_scope(
    session: &Session,
    exchange: Option<&Exchange>,
) -> Result<Option<crate::session::provider::InvocationScope>> {
    if waiting_for_checks(session, exchange)? {
        return Ok(None);
    }
    Ok(exchange
        .and_then(|exchange| exchange.turn.last())
        .map(|turn| turn.provider().scope.clone()))
}

/// Revalidate a selected waiting exchange without silently continuing a different request.
pub(in crate::session) fn can_resume_exchange(
    session: &Session,
    target: &crate::session::provider::ExchangeId,
) -> Result<bool> {
    let timeline = SessionTimeline::lock(&session.view.timeline)?;
    let Some(selected) = timeline
        .live_exchange(target.as_str())
        .filter(|exchange| exchange.session_id == session.info.id)
    else {
        return Ok(false);
    };
    crate::error::ensure!(
        selected_exchange(session, &timeline)
            .is_some_and(|current| current.id == selected.id)
            && timeline.can_resume(&selected.id),
        "waiting exchange changed before applying settings"
    );
    Ok(true)
}

/// Get the current exchange that still owns an undelivered check result.
pub(in crate::session) fn exchange_awaiting_checks(
    session: &Session,
) -> Result<Option<crate::session::provider::ExchangeId>> {
    let exchange_id = match waiting_exchange_id(session) {
        Some(id) => Some(id.to_owned()),
        None => SessionTimeline::lock(&session.view.timeline)?
            .running_root_exchange_id()
            .map(str::to_owned),
    };
    let Some(exchange_id) = exchange_id else {
        return Ok(None);
    };
    Ok(session
        .view
        .check_runner
        .has_pending_checks(&exchange_id)?
        .then(|| crate::session::provider::ExchangeId::from(exchange_id.as_str())))
}

pub(in crate::session) fn start_exchange(
    session: &mut Session,
    exchange: &Exchange,
    now_ms: i64,
) -> Result<()> {
    crate::session::rollback_job::require_restore_recovered(session)?;
    session.edits = Some(edits::ExchangeEdits::open(exchange));
    let tool_gate = session
        .checkpoint
        .as_ref()
        .map(|_| crate::session::checkpoints::ToolGate::new());
    let checkpoint = session.checkpoint.clone().map(|checkpoint| {
        let objects = session.store.objects.clone();
        let repositories = Arc::clone(&session.runtime.repositories);
        let session_id = session.info.id.clone();
        crate::session::checkpoints::CheckpointTask::spawn(async move {
            checkpoint
                .capture(&objects, &repositories, &session_id, now_ms)
                .await
                .map_err(|source| {
                    crate::session::checkpoints::CheckpointCaptureError::SnapshotCapture {
                        source: Box::new(source),
                    }
                })
        })
    });
    let mut active = new_active_exchange(session, exchange)?;
    active.checkpoint = checkpoint;
    active.tool_gate = tool_gate;
    // A paused task still needs its starting exchange after an interrupt.
    active.can_restore_prompt = !matches!(
        exchange.opening,
        crate::session::ExchangeOpening::TaskStarted { .. }
    );
    session.exchange = Some(active);
    Ok(())
}

pub(super) fn reopen_exchange(session: &mut Session, exchange: &Exchange) -> Result<()> {
    crate::session::rollback_job::require_restore_recovered(session)?;
    if session
        .edits
        .as_ref()
        .is_some_and(|edits| edits.exchange_id.as_str() != exchange.id)
    {
        session.edits = None;
    }
    session.exchange = Some(new_active_exchange(session, exchange)?);
    Ok(())
}

pub(in crate::session) fn new_active_exchange(
    session: &Session,
    exchange: &Exchange,
) -> Result<ActiveExchange> {
    let permit = session
        .tasks
        .current()?
        .filter(|task| task.entry_accepted())
        .map(|task| task.permit());
    Ok(ActiveExchange::waiting_for_turn(
        exchange.id.as_str().into(),
        permit,
    ))
}

/// Change the exchange, borrowing the timeline's current record when no turn holds it.
pub(in crate::session) fn update_waiting_exchange<T>(
    session: &mut Session,
    update: impl FnOnce(&mut Session, &mut ActiveExchange) -> Result<T>,
) -> Result<T> {
    let record = waiting_exchange(session)?
        .context("waiting exchange is missing")?;
    let mut active = session
        .exchange
        .take()
        .context("waiting exchange is missing")?;
    active.attach(record);
    let result = update(session, &mut active);
    let retained = super::timeline_updates::retain_exchange(session, &mut active);
    active.release_record();
    session.exchange = Some(active);
    let result = result?;
    retained?;
    Ok(result)
}

/// Keep independently added question and check rows while the exchange waits.
pub(in crate::session) fn wait_for_next_turn(session: &Session, active: &mut ActiveExchange) -> Result<()> {
    super::timeline_updates::retain_exchange(session, active)?;
    active.release_record();
    Ok(())
}

/// Keep the exchange only while its closing checkpoint is pending.
pub(in crate::session) fn finish_displaced_exchange(session: &mut Session, exchange: &Exchange) {
    if exchange.state() == ExchangeState::Finalizing {
        if let Some(active) = session
            .exchange
            .as_mut()
            .filter(|active| active.exchange_id.as_str() == exchange.id)
        {
            active.begin_close();
        }
    } else {
        release_exchange(session, &exchange.id);
    }
}

/// Keep the same record in the timeline and the pending Stop until the checkpoint is saved.
pub(in crate::session) fn close_after_checkpoint(
    session: &mut Session,
    exchange: Exchange,
) -> Result<TimelineChange> {
    let mut record = Arc::new(exchange);
    let change = super::timeline_updates::update_shared_exchange(session, &mut record);
    session.exchange = Some(ActiveExchange::stopped_record(record));
    change
}

pub(in crate::session) fn release_exchange(session: &mut Session, id: &str) {
    session.exchange
        .take_if(|active| active.exchange_id.as_str() == id);
}

#[cfg(test)]
pub(in crate::session) async fn test_open_exchange(
    session: &mut Session,
    text: &str,
    now_ms: i64,
) -> Result<Exchange> {
    let mut updates = Vec::new();
    let opening = crate::session::ExchangeOpening::user_text(text.to_owned());
    let mut exchange = super::turn_input::new_exchange(session, text, opening, now_ms, &mut updates)?;
    exchange.metrics.live_edits = Some(Default::default());
    session.store
        .save_allocated_exchange_opening(&mut exchange, None, None)?;
    crate::session::pending_updates::pending_updates(session, updates)?.send().await?;
    Ok(exchange)
}
