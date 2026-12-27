//! Stop provider work and settle the affected exchange and task.

use crate::history::exchange::stop as stop_history;
use super::*;
use crate::session::ExchangeOutcome;
use crate::session::command::CancellationOutcome;
use crate::session::questions::QuestionRecord;
use crate::session::timeline::{SessionEventKind, SessionEventRecord, TimelinePlacement};

/// Apply positive collection evidence without inventing an additional native terminal event.
pub(super) fn finish_turn_collection(
    session: &mut Session,
    target: Option<&crate::session::provider::ExchangeId>,
    collection: Option<crate::session::ExchangeCollection>,
) -> Result<Vec<EditorUpdate>> {
    let events = super::provider_events::drain_session_events(session)?;
    if let Some(target) = target
        && session.removed_exchange_id.as_ref() != Some(target)
        && let Some(selected) = super::exchange::open_exchange::live_exchange(session, target.as_str())?
        && selected.collection.is_some()
    {
        update_collection_status(session, selected, collection)?;
    }
    Ok(events)
}

/// Cancel pending work unless the provider has already finished the exchange.
/// Pause a task only if it has a turn to stop. See [`interrupt_pauses`].
pub(super) fn cancel_pending_work(
    session: &mut Session,
    target: Option<&crate::session::provider::ExchangeId>,
) -> Result<(Option<Arc<Exchange>>, Vec<EditorUpdate>)> {
    let mut events = super::provider_events::drain_session_events(session)?;
    if let Some(task) = session.tasks.current()?
        && interrupt_pauses(task.status())
    {
        session.tasks
            .pause(&mut session.store, &task.revision, session.clock.now_ms())?;
        add_task_pause_events(session, &mut events)?;
    }
    let Some(target) = target else {
        return Ok((None, events));
    };
    let Some(mut exchange) = super::exchange::open_exchange::live_exchange(session, target.as_str())? else {
        return Ok((None, events));
    };
    crate::error::ensure!(
        super::exchange::open_exchange::current_exchange(session)?
            .is_some_and(|current| current.id == exchange.id),
        "selected cancellation exchange changed"
    );
    cancel_exchange_questions(session, &exchange.id)?;
    Arc::make_mut(&mut exchange).set_awaiting_input(false);
    match exchange.state() {
        ExchangeState::Queued => {
            events.extend(super::checkpoint_settlement::save_close(session,
                Arc::make_mut(&mut exchange),
                ExchangeOutcome::Cancelled,
                None,
                None,
            )?);
            session.save_turn_metadata()?;
            events.push(session.state_changed()?);
            events.extend(super::exchange::timeline_updates::update_shared_exchange(session, &mut exchange)?.into_update());
            Ok((None, events))
        }
        ExchangeState::Running => {
            let outcome = ExchangeOutcome::Cancelled;
            let now = session.clock.now_ms();
            Arc::make_mut(&mut exchange).begin_finalization(outcome, now)?;
            Ok((Some(exchange), events))
        }
        ExchangeState::Finalizing => Ok((Some(exchange), events)),
        ExchangeState::Complete
        | ExchangeState::Failed
        | ExchangeState::Cancelled
        | ExchangeState::Interrupted
        | ExchangeState::Unknown => {
            unreachable!("terminal cancellation targets were preserved before transition")
        }
    }
}

/// Record cancellation before interrupting the provider and collecting its work.
pub(super) fn stop_exchange(
    session: &mut Session,
    mut request: Option<&mut InputRequest>,
    restored_input: Option<&str>,
) -> Result<(CancellationOutcome, Vec<EditorUpdate>)> {
    let mut events = super::provider_events::drain_session_events(session)?;
    if let Some(running) = request.as_mut().and_then(|request| request.running_mut()) {
        events.extend(drain_agent_events_before_stop(session, running)?);
    }
    let selected = session.exchange.as_ref().and_then(|active| active.shared());
    let unrecorded_provider_work = request.is_some_and(|request| {
        request.needs_checkpoint(selected.map(Arc::as_ref), &session.view.timeline)
    });
    let exchange_to_stop = match selected {
        Some(exchange) => Some(exchange.as_ref().clone()),
        None => super::exchange::open_exchange::current_exchange(session)?.map(Arc::unwrap_or_clone),
    };
    let outcome = if let Some(mut exchange) = exchange_to_stop {
        let exchange_id = exchange.id.clone();
        let pending_message_ids = session.view.input.pending.steering_ids(&exchange.id);
        let pending_inputs = session.view.input.pending.clone();
        let check_runner = session.view.check_runner.clone();
        let restore_prompt =
            restored_input.is_some() && exchange.input_message_id.as_deref() == restored_input;
        let outcome = if restore_prompt || exchange.is_empty_task_follow_up() {
            check_runner.commit_exchange_stop(&exchange_id, &pending_inputs, || {
                stop_history::stop_and_hide_exchange(
                    &mut session.store,
                    &mut exchange,
                    session.clock.now_ms(),
                    &pending_message_ids,
                )
            })?;
            cancel_exchange_questions(session, &exchange.id)?;
            if restore_prompt {
                session.clear_name_for_removed_prompt(&exchange)?;
            }
            session.removed_exchange_id = Some(exchange_id.as_str().into());
            events.extend(hide_exchange(session, &exchange)?.into_update());
            if restore_prompt {
                CancellationOutcome::Retracted {
                    exchange: exchange_id.clone().into(),
                }
            } else {
                CancellationOutcome::Cancelled {
                    exchange: exchange_id.clone().into(),
                }
            }
        } else {
            exchange.cancellation_requested = true;
            exchange.stop_unrecorded_provider_work = unrecorded_provider_work;
            // Stop can commit outside normal request finalization.
            // Freeze the visible children before writing the single Stop settlement transaction.
            events.extend(super::agent_events::retire_agents(session, &exchange_id)?);
            let defer_close =
                exchange.checkpoint_before.is_some() && exchange.checkpoint_after.is_none();
            let children = super::agent_events::child_summaries(session, &exchange.id)?;
            let settled_children = super::agent_events::prepare_child_settlement(session, &mut exchange, &children)?;
            exchange.finish(ExchangeOutcome::Cancelled, session.clock.now_ms())?;
            check_runner.commit_exchange_stop(&exchange_id, &pending_inputs, || {
                stop_history::save_stopped_exchange(
                    &mut session.store,
                    &exchange,
                    &pending_message_ids,
                    defer_close,
                    &settled_children,
                )
            })?;
            cancel_exchange_questions(session, &exchange.id)?;
            events.push(session.state_changed()?);
            let change = if defer_close {
                super::exchange::open_exchange::close_after_checkpoint(session, exchange)?
            } else {
                remember_following_usage(session, &exchange);
                super::exchange::timeline_updates::update_live_exchange(session, exchange)?
            };
            events.extend(change.into_update());
            CancellationOutcome::Cancelled {
                exchange: exchange_id.clone().into(),
            }
        };
        super::plan_review::approval::review_approval_reject(session, &exchange_id, "planning exchange was stopped")?;
        if !super::checkpoint_settlement::stopped_close_pending(session) {
            super::exchange::open_exchange::release_exchange(session, &exchange_id);
        }
        outcome
    } else {
        CancellationOutcome::Stopped
    };
    Ok((outcome, events))
}

/// Apply child events that arrived before Stop freezes their summaries in history.
fn drain_agent_events_before_stop(
    session: &mut Session,
    running: &mut RunningTurn,
) -> Result<Vec<EditorUpdate>> {
    running.turn.drain_events()?;
    let mut events = Vec::new();
    for _ in 0..running.turn.events.pending_count() {
        let item = running.turn.events.pop().expect("queued provider event");
        let child = match &item {
            QueueItem::HostFileChange { .. } => true,
            QueueItem::Event(event @ HarnessEvent::Native { .. }) => {
                !event.scope().thread().is_root() || agent_events::is_lifecycle(event)
            }
            _ => false,
        };
        if child {
            events.extend(super::provider_events::apply_session_event(session, item)?);
        } else {
            running.turn.events.push(item);
        }
    }
    Ok(events)
}

/// Apply replies and approval cancellations after the provider has stopped writing.
/// A closed exchange may still need the provider's rewind checkpoint.
pub(super) fn drain_stopped_events(
    session: &mut Session,
    request: Option<&mut InputRequest>,
) -> Result<Vec<EditorUpdate>> {
    let Some(running) = request.and_then(InputRequest::running_mut) else {
        return super::provider_events::drain_session_events(session);
    };
    let exchange_id = running.turn.scope().exchange_id.clone();
    let exchange_id = exchange_id.as_str();
    let mut boundary = None;
    let mut events = Vec::new();
    for item in running.turn.events.take_all()? {
        let item = match item {
            Ok(item) => item,
            Err(error) => {
                tracing::warn!(%error, "provider stream failed during Stop");
                continue;
            }
        };
        if !super::checkpoint_settlement::stopped_close_pending(session)
            && let QueueItem::Event(event @ HarnessEvent::Native { event: native, .. }) = &item
            && let ProviderEvent::Turn {
                event: forge_provider_api::TurnEvent::Completed(completed),
                ..
            } = native.as_ref()
            && let Some(checkpoint) = completed.result().checkpoint_id()
            && let Some(address) = event.turn()
            && SessionTimeline::lock(&session.view.timeline)?
                .exchange(exchange_id)
                .is_some_and(|exchange| exchange.has_turn(&address))
        {
            boundary = Some((address.scope.turn_id, checkpoint.clone()));
            continue;
        }
        events.extend(super::provider_events::apply_session_event(session, item)?);
    }
    if let Some((turn_id, checkpoint)) = boundary {
        stop_history::save_stopped_turn_boundary(
            &mut session.store,
            &session.info.id,
            exchange_id,
            turn_id.as_str(),
            &checkpoint,
        )?;
    }
    Ok(events)
}

pub(super) fn hide_exchange(session: &Session, exchange: &Exchange) -> Result<TimelineChange> {
    let status = session.view.exchange_status(None)?;
    let patch = SessionTimeline::lock(&session.view.timeline)?.hide_exchange(
        exchange,
        status,
        session.view.status_thoughts.load(Ordering::Relaxed),
    )?;
    session.view.session_cache.release_task_notices(&exchange.id)?;
    Ok(patch)
}

/// Commit an explicit task pause with the task's existing replay receipt.
pub(super) fn commit_task_pause(
    session: &mut Session,
    id: &crate::session::command::CommandId,
    command: &crate::session::command::TaskCommand,
    task: &crate::task::Task,
    events: &mut Vec<EditorUpdate>,
) -> Result<crate::session::command::TaskCommandOutcome> {
    let checkpoint = session.tasks.save_local_change(
        &mut session.store,
        crate::session::tasks::TaskCommitContext {
            id,
            permit: Some(&task.permit()),
            now_ms: session.clock.now_ms(),
            notice_placement: None,
        },
        command,
    )?;
    let crate::session::command::TaskCommandCheckpoint::Finished { outcome } = checkpoint
    else {
        unreachable!("a pause finishes without provider input")
    };
    add_task_pause_events(session, events)?;
    Ok(*outcome)
}

fn add_task_pause_events(session: &mut Session, events: &mut Vec<EditorUpdate>) -> Result<()> {
    events.push(session.event(
        forge_protocol::contract::SessionEventName::SessionChanged,
        crate::session::event::EventDetails::Session {
            snapshot: &session.live_snapshot()?,
        },
    )?);
    // A paused task with no open exchange has no later settlement to refresh its status.
    events.extend(super::exchange::timeline_updates::refresh_idle_status(session)?);
    Ok(())
}

/// Read the selected exchange's committed cancellation result without retargeting.
pub(super) fn cancellation_outcome(
    session: &Session,
    target: Option<&crate::session::provider::ExchangeId>,
) -> Result<CancellationOutcome> {
    let Some(target) = target else {
        return Ok(CancellationOutcome::NoWork);
    };
    if session.removed_exchange_id.as_ref() == Some(target) {
        return Ok(CancellationOutcome::Retracted {
            exchange: target.clone(),
        });
    }
    let timeline = SessionTimeline::lock(&session.view.timeline)?;
    let exchange = timeline
        .exchange(target.as_str())
        .context("cancelled exchange is missing from the session")?;
    if exchange.state() == ExchangeState::Cancelled {
        return Ok(CancellationOutcome::Cancelled {
            exchange: target.clone(),
        });
    }
    crate::error::ensure!(
        exchange.is_finished(),
        "cancellation has not settled its selected exchange"
    );
    Ok(CancellationOutcome::NoWork)
}

/// Get whether a collected exchange remains finalizing with no task left to resume it.
pub(super) fn closing_exchange_without_task(session: &Session) -> Result<bool> {
    Ok(session.tasks.current()?.is_none()
        && super::exchange::open_exchange::current_exchange(session)?
            .is_some_and(|exchange| exchange.state() == ExchangeState::Finalizing))
}

/// Clear the stop label once the command that stopped the waiting exchange commits.
fn clear_collection_status(session: &mut Session) -> Result<Vec<EditorUpdate>> {
    let Some(exchange) = super::exchange::open_exchange::current_exchange(session)?
        .filter(|exchange| exchange.is_waiting() && exchange.collection.is_some())
    else {
        return Ok(Vec::new());
    };
    let patch = update_collection_status(session, exchange, None)?;
    Ok(patch.into_update().into_iter().collect())
}

fn update_collection_status(
    session: &Session,
    exchange: Arc<Exchange>,
    collection: Option<crate::session::ExchangeCollection>,
) -> Result<crate::session::timeline::TimelineChange> {
    super::exchange::timeline_updates::update_paused_exchange(session, &mut ActiveExchange::new(exchange), |exchange, _| {
        exchange.collection = collection;
    })
}

/// Close the waiting exchange when a task is cleared. A paused task can still resume it.
pub(super) fn close_exchange_after_task_change(session: &mut Session) -> Result<Vec<EditorUpdate>> {
    if session.tasks.current()?.is_some() {
        return clear_collection_status(session);
    }
    let Some(exchange) = super::exchange::open_exchange::current_exchange(session)?
        .filter(|exchange| exchange.is_waiting())
    else {
        return Ok(Vec::new());
    };
    close_waiting_exchange(session, Arc::unwrap_or_clone(exchange), ExchangeOutcome::Cancelled)
}

/// Record a failed restart once the interrupted turn and its command have both stopped.
pub(super) fn fail_waiting_exchange(
    session: &mut Session,
    reason: &str,
    target: Option<&crate::session::provider::ExchangeId>,
) -> Result<Vec<EditorUpdate>> {
    let Some(exchange) = super::exchange::open_exchange::current_exchange(session)?.filter(|exchange| {
        exchange.is_waiting()
            && target.map_or(exchange.collection.is_some(), |id| {
                id.as_str() == exchange.id
            })
    }) else {
        return Ok(Vec::new());
    };
    if target.is_some() && session.view.check_runner.has_pending_checks(&exchange.id)? {
        return clear_collection_status(session);
    }
    let mut exchange = Arc::unwrap_or_clone(exchange);
    exchange.collection = None;
    exchange.finalization_error = Some(reason.to_owned());
    close_waiting_exchange(session, exchange, ExchangeOutcome::Failed)
}

/// Save a task or settings change before notifying the editor.
fn close_waiting_exchange(
    session: &mut Session,
    mut exchange: Exchange,
    outcome: ExchangeOutcome,
) -> Result<Vec<EditorUpdate>> {
    cancel_exchange_questions(session, &exchange.id)?;
    exchange.set_awaiting_input(false);
    let notices = session
        .view
        .session_cache
        .exchange_task_notices(&exchange.id)?;
    crate::session::timeline::events::insert_task_notices(&mut exchange, notices)?;
    let removed =
        finish_or_remove_exchange(session, &mut exchange, outcome, session.clock.now_ms())?;
    session.save_turn_metadata()?;
    let mut events = Vec::new();
    if removed {
        events.extend(hide_exchange(session, &exchange)?.into_update());
        return Ok(events);
    }
    events.push(session.state_changed()?);
    events.extend(super::exchange::timeline_updates::update_live_exchange(session, exchange)?.into_update());
    Ok(events)
}

/// Report whether cancelling or shutting down pauses a task in this status.
///
/// An interrupt stops a task's admitted or pending attempt, and a repeated interrupt keeps a paused
/// task paused. A task that waits for the user's answer or plan review, or is blocked on a recorded
/// constraint, has no turn to stop, so pausing it would only turn `plan · review` into
/// `plan · review · paused` and demand an explicit resume before the review could proceed, both
/// after a stray `Ctrl-C` and across every host restart.
pub(crate) fn interrupt_pauses(status: crate::task::TaskStatus) -> bool {
    use crate::task::TaskStatus;
    match status {
        TaskStatus::Running | TaskStatus::Paused => true,
        TaskStatus::Waiting
        | TaskStatus::Blocked
        | TaskStatus::Completed
        | TaskStatus::Cancelled
        | TaskStatus::Failed => false,
    }
}

/// Carry committed provider cumulative usage forward to the next root exchange.
pub(super) fn remember_following_usage(session: &mut Session, exchange: &Exchange) {
    if exchange.session_id == session.info.id && exchange.is_finished() {
        session.following_usage = Some((
            exchange.id.clone(),
            exchange.metrics.following_usage_baseline(),
        ));
        session.fork_checkpoint = exchange.turn.last().and_then(|turn| {
            let checkpoint_id = turn.provider_boundary()?.as_str().to_owned();
            let provider_session_id = session.info.provider_session_id.clone()?;
            Some(forge_history::fork::ForkCheckpoint {
                exchange_id: exchange.id.parse().ok()?,
                turn_id: turn.id().parse().ok()?,
                native: forge_history::fork::NativeBoundary {
                    provider_session_id,
                    checkpoint_id: Some(checkpoint_id),
                },
            })
        });
    }
}

/// Finish an exchange and report whether it was removed from history.
///
/// Keep user input even when the provider returned nothing. A continuation that added
/// no output would leave an empty heading, so remove it along with its notice.
pub(super) fn finish_or_remove_exchange(
    session: &mut Session,
    exchange: &mut Exchange,
    outcome: ExchangeOutcome,
    now_ms: i64,
) -> Result<bool> {
    super::plan_review::approval::review_approval_reject(session, &exchange.id, "planning exchange was displaced")?;
    if exchange.is_empty_task_follow_up() {
        stop_history::stop_and_hide_exchange(&mut session.store, exchange, now_ms, &[])?;
        super::exchange::open_exchange::release_exchange(session, &exchange.id);
        return Ok(true);
    }
    if exchange.checkpoint_before.is_some() {
        exchange.begin_finalization(outcome, now_ms)?;
    } else {
        super::checkpoint_settlement::save_close(session, exchange, outcome, None, None)?;
    }
    super::exchange::open_exchange::finish_displaced_exchange(session, exchange);
    Ok(false)
}

/// Discard only cancelled check results. Checks still running must finish before new work.
pub(super) fn retire_superseded_check_results(session: &mut Session, exchange: &Exchange) -> Result<()> {
    if exchange.collection.is_none() {
        return Ok(());
    }
    let waiting = super::exchange::open_exchange::exchange_awaiting_checks(session)?;
    if waiting.as_ref().map(|id| id.as_str()) != Some(exchange.id.as_str())
        || !session
            .view
            .check_runner
            .exchange_owes_only_retired_checks(&exchange.id)?
    {
        return Ok(());
    }
    let pending_inputs = session.view.input.pending.clone();
    let runner = session.view.check_runner.clone();
    runner.commit_exchange_stop(&exchange.id, &pending_inputs, || {
        stop_history::remove_collected_check_results(&mut session.store, &exchange.session_id, &exchange.id)
    })?;
    Ok(())
}

/// Close required questions whose tools can no longer receive answers.
pub(super) fn cancel_exchange_questions(session: &mut Session, exchange_id: &str) -> Result<()> {
    let lost = session.view.questions.cancel_exchange(exchange_id)?;
    report_lost_questions(session, &lost).map(drop)
}

/// Stop live question waits before collecting the provider. A task command must
/// wait until its task change succeeds before reporting which questions were lost.
pub(super) fn cancel_open_questions(session: &Session) -> Result<Vec<QuestionRecord>> {
    if session.is_provisional() {
        return Ok(Vec::new());
    }
    let Some(active) = super::exchange::open_exchange::current_exchange(session)? else {
        return Ok(Vec::new());
    };
    session.view.questions.cancel_exchange(&active.id)
}

/// Record lost questions only for a task the user can still resume.
pub(super) fn report_lost_questions(session: &mut Session, lost: &[QuestionRecord]) -> Result<Vec<String>> {
    let Some(task) = session.tasks.current()? else {
        return Ok(Vec::new());
    };
    let now_ms = session.clock.now_ms();
    let mut placements = std::collections::HashMap::<&str, TimelinePlacement>::new();
    for question in lost
        .iter()
        .filter(|question| question.task_id.as_deref() == Some(task.id.as_str()))
    {
        let placement = if let Some(placement) = placements.get(question.exchange_id.as_str()) {
            placement.clone()
        } else {
            let timeline = SessionTimeline::lock(&session.view.timeline)?;
            let placement = timeline
                .exchange(&question.exchange_id)
                .map(TimelinePlacement::exchange)
                .unwrap_or_else(|| TimelinePlacement::Exchange {
                    session_id: session.info.id.clone(),
                    exchange_id: question.exchange_id.clone(),
                    node_count: 0,
                });
            placements.insert(question.exchange_id.as_str(), placement.clone());
            placement
        };
        session.store.save_session_event(&SessionEventRecord {
            id: format!("{}:question-lost:{}", session.info.id, question.id.as_str()),
            session_id: session.info.id.clone(),
            placement,
            created_at_ms: now_ms,
            detail: SessionEventKind::TaskAdvancement {
                message: lost_question_message(&question.content.header),
            },
        })?;
    }
    Ok(placements.into_keys().map(str::to_owned).collect())
}

/// Name a question whose turn stopped before it was answered, and how the task continues.
fn lost_question_message(header: &str) -> String {
    format!(
        "Question lost: {header}. Its turn stopped before you answered; type the answer as a \
         prompt, then run /task resume to continue"
    )
}
