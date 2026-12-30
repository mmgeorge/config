//! Update the shared exchange and its transcript under the timeline lock.

use {

  crate::session::questions::SessionQuestions,
  crate::{
    error::{Context, Result},
    session::{
      ActiveExchange, OutputUpdate, Exchange, ExchangeCollection, SessionRuntime,
      timeline::{SharedTimeline, TimelineChange},
      view::{SessionMetadata, TimelineSnapshot},
    },
    workspace::WorkspaceKind,
  },
  std::sync::{Arc, atomic::Ordering},
};

/// Keep committed changes available even if publishing the document failed.
pub(in crate::session) fn retain_exchange(
  session: &SessionRuntime,
  active: &mut ActiveExchange,
) -> Result<()> {
  session.view.get::<SharedTimeline>().update(|timeline| {
    active
      .share(timeline)?
      .context("active exchange is missing from the session")?;
    Ok(())
  })
}

pub(in crate::session) fn refresh_saved_exchange(
  session: &SessionRuntime,
  exchange_id: &str,
) -> Result<TimelineChange> {
  check_history_writer(session)?;
  session.view.get::<SharedTimeline>()
    .update(|timeline| timeline.refresh_saved_exchanges(&session.store, [exchange_id]))
}

pub(in crate::session) fn check_history_writer(session: &SessionRuntime) -> Result<()> {
  if let Some(failure) = session.store.history_write_failure(&session.info.id) {
    return Err(failure.into());
  }
  Ok(())
}

pub(in crate::session) fn update_live_exchange(
  session: &SessionRuntime,
  exchange: Exchange,
) -> Result<TimelineChange> {
  update_shared_exchange(session, &mut Arc::new(exchange))
}

/// Merge question and task rows once, keeping the exchange shared with session
/// readers.
pub(in crate::session) fn update_shared_exchange(
  session: &SessionRuntime,
  exchange: &mut Arc<Exchange>,
) -> Result<TimelineChange> {
  attach_exchange_notices(session, exchange)?;
  let status = session.view.exchange_status(Some(exchange))?;
  let questions = live_question_rows(session, exchange)?;
  let settled = exchange.is_finished().then(|| exchange.id.clone());
  let timeline = session.view.get::<SharedTimeline>();
  let patch = timeline.update(|timeline| {
    timeline.update_live_with_questions(
      Some(exchange),
      status,
      session.view.status_thoughts.load(Ordering::Relaxed),
      questions,
    )
  })?;
  if let Some(id) = settled {
    session.view.session.release_task_notices(&id)?;
  }
  Ok(patch)
}

/// Replace the staged plan rows, keeping any questions or notices added during
/// the write.
pub(in crate::session) fn update_plan_rows(
  session: &SessionRuntime,
  previous: &Arc<Exchange>,
  active: &mut ActiveExchange,
) -> Result<TimelineChange> {
  let status = session.view.exchange_status(Some(active.record()))?;
  let timeline = session.view.get::<SharedTimeline>();
  let patch = timeline.update(|timeline| {
    timeline.replace_plan_rows(
      previous,
      active.shared_mut(),
      &status,
      session.view.status_thoughts.load(Ordering::Relaxed),
    )
  })?;
  match patch {
    Some(patch) => Ok(patch),
    None => update_shared_exchange(session, active.shared_mut()),
  }
}

/// Redraw after an entry changes sections or moves within a section.
pub(in crate::session) fn refresh_live_exchange(
  session: &SessionRuntime,
  active: &mut ActiveExchange,
) -> Result<TimelineChange> {
  let exchange = active.record();
  let phase = session.view.exchange_status(Some(exchange))?;
  let patch = session.view.get::<SharedTimeline>()
    .update(|timeline| timeline.refresh_exchange(&exchange.id, &phase))?;
  match patch {
    Some(patch) => Ok(patch),
    None => update_shared_exchange(session, active.shared_mut()),
  }
}

/// Reconcile durable state into the next session-local timeline revision.
pub(in crate::session) fn reconcile_timeline(session: &SessionRuntime) -> Result<TimelineChange> {
  let timeline = session.view.get::<SharedTimeline>();
  let retained = timeline.read(|timeline| timeline.live_root_exchange_ids())?;
  let TimelineSnapshot {
    entries,
    status,
    retired_notices,
  } =
    session
      .view
      .reconcile(&session.store, &session.info, snapshot_metadata(session), &retained)?;
  timeline.update(|timeline| {
    timeline.reconcile_with_status_thoughts(
      &session.store,
      entries,
      status,
      session.view.status_thoughts.load(Ordering::Relaxed),
      retired_notices,
    )
  })
}

/// Capture the session metadata for the next view revision.
pub(in crate::session) fn snapshot_metadata(session: &SessionRuntime) -> SessionMetadata {
  SessionMetadata {
    revision: session
      .view
      .snapshot_revision
      .fetch_add(1, Ordering::Relaxed)
      + 1,
    capability: session.capability.clone(),
    manifest: session.latest_manifest.clone(),
    no_checkpoint: !session.info.git_checkpoints_enabled()
      || matches!(session.runtime.workspace_kind, WorkspaceKind::Untracked(_)),
    context_usage: session.info.context_usage.clone(),
    compaction_started_at_ms: crate::session::compaction_history::standalone_compaction_start(
      session,
    ),
  }
}

pub(in crate::session) fn update_exchange_status(
  session: &SessionRuntime,
  exchange: &Exchange,
) -> Result<TimelineChange> {
  let status = session.view.exchange_status(Some(exchange))?;
  let status_thoughts = session.view.status_thoughts.load(Ordering::Relaxed);
  let timeline = session.view.get::<SharedTimeline>();
  let patch = timeline.update(|timeline| {
    timeline.update_root_status(
      exchange,
      &status,
      status_thoughts,
    )
  })?;
  match patch {
    Some(patch) => Ok(patch),
    None => update_live_exchange(session, exchange.clone()),
  }
}

/// Clear the predicted working status when the next queued input is withdrawn.
pub(in crate::session) fn refresh_idle_status(session: &mut SessionRuntime) -> Result<Vec<OutputUpdate>> {
  if super::open_exchange::current_exchange(session)?.is_some() {
    return Ok(Vec::new());
  }
  Ok(
    idle_status_change(session)?
      .into_update()
      .into_iter()
      .collect(),
  )
}

pub(super) fn idle_status_change(session: &mut SessionRuntime) -> Result<TimelineChange> {
  let status = session.view.exchange_status(None)?;
  let timeline = session.view.get::<SharedTimeline>();
  timeline.update(|timeline| {
    timeline.update_live_with_questions(
      None,
      status,
      session.view.status_thoughts.load(Ordering::Relaxed),
      None,
    )
  })
}

/// Freeze the exchange clock before the turn starts finalization.
pub(super) fn pause_exchange(
  session: &SessionRuntime,
  active: &mut ActiveExchange,
) -> Result<TimelineChange> {
  update_paused_exchange(session, active, Exchange::pause)
}

/// Freeze the clock and redraw the waiting exchange in the same timeline
/// revision.
pub(super) fn pause_for_next_turn(
  session: &SessionRuntime,
  active: &mut ActiveExchange,
) -> Result<TimelineChange> {
  session.view.get::<SharedTimeline>().update(|timeline| {
    active.record_mut().pause(session.clock.now_ms());
    attach_exchange_notices(session, active.shared_mut())?;
    let exchange = active.record();
    let status = session.view.exchange_status(Some(exchange))?;
    let questions = live_question_rows(session, exchange)?;
    timeline.update_live_with_questions(
      Some(active.shared_mut()),
      status,
      session.view.status_thoughts.load(Ordering::Relaxed),
      questions,
    )
  })
}

/// Edit only the clock, its resume flag, or the collection and cancellation
/// labels.
///
/// Measure time and publish under one lock so a concurrent resize cannot draw a
/// later running time before installing the pause.
pub(in crate::session) fn update_paused_exchange(
  session: &SessionRuntime,
  active: &mut ActiveExchange,
  update: impl FnOnce(&mut Exchange, i64),
) -> Result<TimelineChange> {
  session.view.get::<SharedTimeline>().update(|timeline| {
    let now_ms = session.clock.now_ms();
    let status_thoughts = session.view.status_thoughts.load(Ordering::Relaxed);
    if timeline
      .exchange(&active.record().id)
      .is_some_and(|exchange| std::ptr::eq(exchange, active.record()))
    {
      let (changed, status) = active.update(timeline, |exchange| {
        let before = pause_fields(exchange);
        update(exchange, now_ms);
        let status = session
          .view
          .exchange_status(Some(exchange))
          .inspect_err(|_| {
            (
              exchange.clock,
              exchange.metrics.user_wait_resume,
              exchange.collection,
              exchange.cancellation_requested,
            ) = before;
          })?;
        Ok((before != pause_fields(exchange), status))
      })?;
      return timeline.update_exchange_pause(active.record(), changed, status, status_thoughts);
    }

    // A staged record may also hold changes that must wait for finalization.
    let exchange = active.record_mut();
    let previous = exchange.clock;
    update(exchange, now_ms);
    let status = session.view.exchange_status(Some(exchange))?;
    if let Some(patch) = timeline.copy_exchange_pause(exchange, previous, &status, status_thoughts)? {
      return Ok(patch);
    }
    attach_exchange_notices(session, active.shared_mut())?;
    let questions = live_question_rows(session, active.record())?;
    timeline.update_live_with_questions(Some(active.shared_mut()), status, status_thoughts, questions)
  })
}

fn attach_exchange_notices(session: &SessionRuntime, exchange: &mut Arc<Exchange>) -> Result<()> {
  let notices = session
    .view.session
    .exchange_task_notices(&exchange.id)?;
  if !notices.is_empty() {
    crate::session::timeline::events::insert_task_notices(Arc::make_mut(exchange), notices)?;
  }
  Ok(())
}

/// Include answers accepted while the provider was still processing the
/// question.
fn live_question_rows(
  session: &SessionRuntime,
  exchange: &Exchange,
) -> Result<Option<crate::session::questions::QuestionRows>> {
  let questions = session.view.get::<SessionQuestions>().exchange_questions(&exchange.id)?;
  crate::session::questions::QuestionRows::for_exchange(exchange, &questions)
}

fn pause_fields(
  exchange: &Exchange,
) -> (crate::session::ExchangeClock, bool, Option<ExchangeCollection>, bool) {
  (
    exchange.clock,
    exchange.metrics.user_wait_resume,
    exchange.collection,
    exchange.cancellation_requested,
  )
}
