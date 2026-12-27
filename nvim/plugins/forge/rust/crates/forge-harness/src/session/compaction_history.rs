//! Track provider compaction and keep its timeline row at the original exchange or session.
use crate::history::compaction as saved_compaction;
use super::*;
use crate::session::provider::{Compaction, CompactionState, ThreadIdentity, TurnAddress};

pub(super) mod manual;
pub(crate) use crate::error::CompactionEvidenceError;
pub use manual::CompactionResult;

/// Select which context totals a provider update can change.
#[derive(Debug, Eq, PartialEq)]
enum CompactionTarget {
    Running(TurnAddress),
    BetweenTurns,
    Ignore,
}

/// Track the owned attempt and the latest standalone row that controls the status clock.
#[derive(Default)]
pub(super) struct Compactions {
    active: Option<ActiveCompaction>,
    latest: Option<StandaloneCompaction>,
}

impl Compactions {
    fn active(&self, thread: &str, id: &str) -> Option<&ActiveCompaction> {
        self.active
            .as_ref()
            .filter(|active| active.matches(thread, id))
    }

    fn active_mut(&mut self, update: &Compaction) -> Option<&mut ActiveCompaction> {
        self.active
            .as_mut()
            .filter(|active| active.matches(&update.thread_id, &update.id))
    }

    fn restart(&self, exchange: &str) -> Option<&Compaction> {
        let active = self.active.as_ref()?;
        match &active.record {
            CompactionRow::Exchange(id) if id.as_str() == exchange => Some(&active.compaction),
            CompactionRow::Exchange(_) | CompactionRow::Standalone { .. } => None,
        }
    }

    fn standalone_start(&self) -> Option<i64> {
        self.latest.as_ref().and_then(|latest| latest.started_at_ms)
    }

    fn clear_running(&mut self, thread: &str) {
        let _ = self.active.take_if(|active| {
            active.compaction.thread_id == thread
                && active.compaction.state == CompactionState::Running
        });
        if let Some(latest) = &mut self.latest {
            latest.started_at_ms = None;
        }
    }
}

struct StandaloneCompaction {
    id: String,
    started_at_ms: Option<i64>,
    display_at_ms: i64,
}

impl StandaloneCompaction {
    fn new(compaction: &Compaction, display_at_ms: i64) -> Self {
        Self {
            id: compaction.id.clone(),
            started_at_ms: (compaction.state == CompactionState::Running)
                .then_some(compaction.started_at_ms.unwrap_or(display_at_ms)),
            display_at_ms,
        }
    }
}

struct ActiveCompaction {
    record: CompactionRow,
    compaction: crate::session::provider::Compaction,
}

/// The timeline row for a manual compaction.
#[derive(Clone)]
enum CompactionRow {
    /// A session-wide row for compaction between turns.
    Standalone {
        row_id: i64,
        event_id: String,
        display_at_ms: i64,
    },
    /// A row inside the exchange the compaction stopped, which runs again afterwards.
    ///
    /// The row then sits where the turn stopped: above the output of the turn that runs again
    /// on the compacted context, and under a heading that reads `Compacting` rather than
    /// `Stopping`, because the collection that stopped the turn has finished.
    Exchange(crate::session::provider::ExchangeId),
}

/// Mark the root compaction unconfirmed after the provider result could not be read.
pub(super) fn mark_compaction_unconfirmed(session: &mut Session, id: &str) -> Result<PendingUpdates> {
    let thread = crate::session::provider::ThreadIdentity::root(&session.info.id).thread_id();
    let standalone = saved_compaction::load_session(&session.store, &session.info.id, thread.as_str(), id)?;
    crate::error::ensure!(
        standalone.is_some() || attempt_exchange(session, id)?.is_some(),
        "retained compaction attempt is missing"
    );
    unconfirm_running_compactions(session)?;
    let patch = match standalone {
        Some(_) => render_standalone_compaction(session, thread.as_str(), id)?,
        None => super::exchange::timeline_updates::reconcile_timeline(session)?,
    };
    super::pending_updates::pending_updates(session, vec![SessionUpdate::DocumentChanged(patch)])
}

/// Mark every root-thread compaction still Running as Unconfirmed once an attempt ends
/// without confirmation.
///
/// Native progress can reach the timeline under an identity other than the host attempt,
/// and `SessionPhase::Compacting` follows any Running record, so settling only the host
/// attempt would leave the status counting indefinitely.
fn unconfirm_running_compactions(session: &mut Session) -> Result<()> {
    let root_thread = crate::session::provider::ThreadIdentity::root(&session.info.id).thread_id();
    let now_ms = session.clock.now_ms();
    saved_compaction::unconfirm_indexed_roots(
        &mut session.store,
        &session.info.id,
        root_thread.as_str(),
        now_ms,
    )?;
    session.compactions.clear_running(root_thread.as_str());
    session.view.record_compaction_start(&session.info.id, None)
}

/// Update the status clock for the newest standalone root compaction.
fn update_standalone_clock(session: &mut Session, thread: &str, next: StandaloneCompaction) -> Result<()> {
    if thread != ThreadIdentity::root(&session.info.id).thread_id().as_str()
        || session.compactions.latest.as_ref().is_some_and(|latest| {
            latest.id != next.id && next.display_at_ms < latest.display_at_ms
        })
    {
        return Ok(());
    }
    session.view
        .record_compaction_start(&session.info.id, next.started_at_ms)?;
    session.compactions.latest = Some(next);
    Ok(())
}

fn standalone_record(
    session: &Session,
    id: String,
    display_at_ms: i64,
    compaction: Compaction,
) -> SessionEventRecord {
    SessionEventRecord {
        id,
        session_id: session.info.id.clone(),
        placement: crate::session::timeline::TimelinePlacement::session(&session.info.id),
        created_at_ms: display_at_ms,
        detail: SessionEventKind::Compaction {
            compaction: compaction.into(),
        },
    }
}

/// Read the standalone root compaction's clock without querying saved history.
pub(super) fn standalone_compaction_start(session: &Session) -> Option<i64> {
    session.compactions.standalone_start()
}

/// Find the exchange whose timeline holds the root-thread attempt `id`.
fn attempt_exchange(session: &Session, id: &str) -> Result<Option<String>> {
    saved_compaction::exchange_id(
        &session.store,
        &session.info.id,
        crate::session::provider::ThreadIdentity::root(&session.info.id)
            .thread_id()
            .as_str(),
        id,
    )
}

/// Check whether the update belongs to the current manual request.
fn matches_manual_compaction(session: &Session, update: &crate::session::provider::Compaction) -> bool {
    session.compactions
        .active(&update.thread_id, &update.id)
        .is_some()
}

/// Save a progress update for the current manual compaction.
fn save_manual_compaction_update(
    session: &mut Session,
    update: &crate::session::provider::Compaction,
    now: i64,
) -> Result<Option<SavedCompaction>> {
    let Some(active) = session.compactions.active_mut(update) else {
        return Ok(None);
    };
    let exchange_id = match &active.record {
        CompactionRow::Standalone { .. } => None,
        CompactionRow::Exchange(id) => Some(id.as_str()),
    };
    active.compaction = saved_compaction::save_progress(
        &mut session.store,
        &session.info.id,
        exchange_id,
        &active.compaction,
        update,
        now,
    )?;
    match &active.record {
        CompactionRow::Standalone { display_at_ms, .. } => {
            let latest = StandaloneCompaction::new(&active.compaction, *display_at_ms);
            update_standalone_clock(session, &update.thread_id, latest)?;
            Ok(Some(SavedCompaction::Standalone {
                thread_id: update.thread_id.clone(),
                operation_id: update.id.clone(),
            }))
        }
        CompactionRow::Exchange(exchange) => Ok(Some(SavedCompaction::RestartedExchange(
            exchange.as_str().to_owned(),
        ))),
    }
}

fn update_standalone_compaction(
    session: &Session,
    thread_id: &str,
    operation_id: &str,
) -> Result<Option<(LiveSessionSnapshot, TimelineChange)>> {
    let Some(active) = session.compactions.active(thread_id, operation_id) else {
        return Ok(None);
    };
    let CompactionRow::Standalone {
        row_id,
        display_at_ms,
        ..
    } = &active.record
    else {
        return Ok(None);
    };
    let snapshot = session.live_snapshot()?;
    let patch = SessionTimeline::lock(&session.view.timeline)?.update_compaction(
        *row_id,
        *display_at_ms,
        &active.compaction,
        snapshot.status.clone(),
        session.view.status_thoughts.load(Ordering::Relaxed),
    )?;
    Ok(Some((snapshot, patch)))
}

/// Record a compaction received between turns and update its saved and visible rows.
pub(super) fn apply_idle_compaction(
    session: &mut Session,
    event: HarnessEvent,
    now_ms: i64,
) -> Result<Vec<EditorUpdate>> {
    let root = ThreadIdentity::root(&session.info.id);
    let CompactionUpdate {
        turn, compaction, ..
    } = CompactionUpdate::from_event(event, &root, session.info.context_usage.as_ref());
    let manual = matches_manual_compaction(session, &compaction);
    let saved = save_compaction_update(session, compaction, turn.as_ref(), now_ms)?;
    let mut events = Vec::new();
    if manual
        && let SavedCompaction::RestartedExchange(id) = &saved
        && let Some(patch) = refresh_restart_compaction(session, id, None)?
    {
        events.extend(patch.into_update());
        return Ok(events);
    }
    let patch = match &saved {
        SavedCompaction::Exchange(edit) => match update_idle_compaction(session, edit)? {
            Some(patch) => patch,
            None => super::exchange::timeline_updates::reconcile_timeline(session)?,
        },
        SavedCompaction::RestartedExchange(_) => super::exchange::timeline_updates::reconcile_timeline(session)?,
        SavedCompaction::Standalone {
            thread_id,
            operation_id,
        } => render_standalone_compaction(session, thread_id, operation_id)?,
    };
    events.extend(patch.into_update());
    if let Some(id) = saved.exchange_id()
        && session.store.has_exchange_summary(&session.info.id, id)?
    {
        events.extend(super::exchange::timeline_updates::refresh_saved_exchange(session, id)?.into_update());
    }
    Ok(events)
}

pub(super) fn apply_running_compaction(
    session: &mut Session,
    active: &mut ActiveExchange,
    provider_event: HarnessEvent,
) -> Result<Option<TimelineChange>> {
    let now_ms = provider_event.event_time_ms(session.clock.now_ms());
    let root = ThreadIdentity::root(&session.info.id);
    let CompactionUpdate {
        scope,
        turn,
        compaction,
    } = CompactionUpdate::from_event(provider_event, &root, session.info.context_usage.as_ref());
    let manual_attempt = matches_manual_compaction(session, &compaction);
    let matches_exchange = |exchange: &Exchange| {
        exchange.compactions().any(|existing| {
            existing.thread_id == compaction.thread_id && existing.id == compaction.id
        }) || scope.invocation().map_or_else(
            || {
                crate::session::provider::ThreadIdentity::root(&exchange.session_id)
                    .thread_id()
                    .as_str()
                    == compaction.thread_id
            },
            |invocation| invocation.exchange_id.as_str() == exchange.id,
        )
    };

    // Apply new operations in memory. If the ID already exists, update the original exchange.
    let mut retained_elsewhere = false;
    if !manual_attempt && matches_exchange(active.record()) {
        match record_root_compaction(session, active, &compaction, now_ms, turn.as_ref(), &root) {
            Ok(changed) => {
                active.can_restore_prompt = false;
                return if changed {
                    super::exchange::timeline_updates::refresh_live_exchange(session, active).map(Some)
                } else {
                    super::exchange::timeline_updates::update_exchange_status(session, active.record()).map(Some)
                };
            }
            Err(error)
                if matches!(
                    error.kind(),
                    crate::error::HarnessError::CompactionConflictError(_)
                ) =>
            {
                retained_elsewhere = true
            }
            Err(error) => return Err(error),
        }
    }

    if !manual_attempt
        && !retained_elsewhere
        && turn.is_none()
        && compaction_exchange_id(session, &compaction)?.is_none()
        && saved_compaction::load_session(&session.store, &session.info.id, &compaction.thread_id, &compaction.id)?
            .is_none()
    {
        return Ok(None);
    }
    let saved = save_compaction_update(session, compaction, turn.as_ref(), now_ms)?;
    if manual_attempt
        && let SavedCompaction::RestartedExchange(id) = &saved
        && let Some(patch) = refresh_restart_compaction(session, id, Some(active))?
    {
        return Ok(Some(patch));
    }
    let interaction = active.record();
    if interaction.state() == ExchangeState::Running
        && interaction.agent_id == forge_thread_identity::primary_agent_id(&session.info.id)
        && let SavedCompaction::Exchange(edit) = &saved
        && edit.exchange_id != interaction.id
    {
        let patch = SessionTimeline::lock(&session.view.timeline)?
            .update_retained_exchange_compaction(
                (&interaction.id, ExchangeState::Running),
                edit,
                None,
                session.view.status_thoughts.load(Ordering::Relaxed),
            )?;
        if let Some(patch) = patch {
            return Ok(Some(patch));
        }
    }
    if let Some(id) = saved.exchange_id()
        && session.store.has_exchange_summary(&session.info.id, id)?
    {
        return Ok(Some(super::exchange::timeline_updates::refresh_saved_exchange(session, id)?));
    }
    let patch = match saved {
        SavedCompaction::Standalone {
            thread_id,
            operation_id,
        } => render_standalone_compaction(session, &thread_id, &operation_id)?,
        SavedCompaction::Exchange(_) | SavedCompaction::RestartedExchange(_) => {
            super::exchange::timeline_updates::reconcile_timeline(session)?
        }
    };
    Ok(Some(patch))
}

/// Save an update first so a native identity collision cannot alter the live turn.
fn record_root_compaction(
    session: &mut Session,
    active: &mut ActiveExchange,
    compaction: &Compaction,
    now_ms: i64,
    address: Option<&TurnAddress>,
    root: &ThreadIdentity,
) -> Result<bool> {
    let exchange = active.record();
    let target = compaction_target(Some(exchange), address, compaction, root);
    let origin = address.filter(|address| address.scope.exchange_id.as_str() == exchange.id);
    let retained = saved_compaction::retain_active_exchange(
        &mut session.store,
        &session.info.id,
        exchange,
        compaction,
        now_ms,
        origin,
    )?;
    let mut timeline = SessionTimeline::lock(&session.view.timeline)?;
    active.update(&mut timeline, |exchange| {
        let (_, changed) = exchange
            .update_compaction(&retained.node)
            .context("committed compaction lost its live source row")?;
        let before = exchange.context_endpoints();
        target.update_context(exchange, &mut session.context_growth, compaction);
        Ok(changed || before != exchange.context_endpoints())
    })
}

/// Refresh the restarting exchange’s compaction row.
fn refresh_restart_compaction(
    session: &mut Session,
    exchange_id: &str,
    active_exchange: Option<&mut ActiveExchange>,
) -> Result<Option<TimelineChange>> {
    let Some(compaction) = session.compactions.restart(exchange_id).cloned() else {
        return Ok(None);
    };
    if let Some(active) = active_exchange.filter(|active| active.record().id == exchange_id) {
        return update_restart_compaction(session, active, compaction, false)
            .map(Some);
    }
    if super::exchange::open_exchange::waiting_exchange_id(session) != Some(exchange_id) {
        return Ok(None);
    }
    let Some(exchange) = super::exchange::open_exchange::live_exchange(session, exchange_id)? else {
        return Ok(None);
    };
    let mut active = ActiveExchange::new(exchange);
    update_restart_compaction(session, &mut active, compaction, true)
        .map(Some)
}

fn update_restart_compaction(
    session: &Session,
    active: &mut ActiveExchange,
    compaction: Compaction,
    clear_collection: bool,
) -> Result<TimelineChange> {
    {
        let mut timeline = SessionTimeline::lock(&session.view.timeline)?;
        active.update(&mut timeline, |exchange| {
            exchange.record_compaction(compaction, session.clock.now_ms());
            if clear_collection {
                exchange.collection = None;
            }
            Ok(())
        })?;
    }
    super::exchange::timeline_updates::refresh_live_exchange(session, active)
}

impl ActiveCompaction {
    fn matches(&self, thread: &str, id: &str) -> bool {
        self.compaction.thread_id == thread && self.compaction.id == id
    }
}

impl CompactionTarget {
    fn update_context(
        self,
        exchange: &mut Exchange,
        tracker: &mut forge_exchange::metrics::context::ContextGrowth,
        compaction: &Compaction,
    ) {
        match self {
            Self::Running(address) => {
                exchange.record_context_sample(
                    &address.scope,
                    &address.thread_id,
                    tracker,
                    forge_exchange::metrics::context::ContextSample::Compacted {
                        pre: compaction.result.pre_compaction_tokens,
                    },
                );
            }
            Self::BetweenTurns => tracker.invalidate(),
            Self::Ignore => {}
        }
    }
}

/// Identify the context meter affected by a provider compaction.
fn compaction_target(
    current: Option<&Exchange>,
    address: Option<&TurnAddress>,
    compaction: &Compaction,
    root: &ThreadIdentity,
) -> CompactionTarget {
    if compaction.thread_id != root.thread_id().as_str()
        || compaction.manual
        || matches!(
            compaction.state,
            CompactionState::Failed | CompactionState::Unconfirmed
        )
    {
        return CompactionTarget::Ignore;
    }
    let Some(exchange) = current else {
        return if address.is_none() {
            CompactionTarget::BetweenTurns
        } else {
            CompactionTarget::Ignore
        };
    };
    if exchange.session_id != root.session_id().as_str()
        || exchange.agent_id != root.agent_id().as_str()
        || exchange.collection.is_some()
        || exchange.cancellation_requested
        || exchange.is_finished()
    {
        return CompactionTarget::Ignore;
    }
    let previous = exchange
        .compactions()
        .find(|item| item.thread_id == compaction.thread_id && item.id == compaction.id);
    if previous.is_some_and(|item| item.manual || item.state != CompactionState::Running) {
        return CompactionTarget::Ignore;
    }
    let Some(turn) = exchange
        .turn
        .last()
        .filter(|turn| turn.state() == forge_exchange::turn::TurnState::Running)
    else {
        return if address.is_none() && previous.is_none() {
            CompactionTarget::BetweenTurns
        } else {
            CompactionTarget::Ignore
        };
    };
    let running = turn.provider();
    if running.thread_id.as_str() != compaction.thread_id
        || address.is_some_and(|origin| origin != running)
        || (address.is_none()
            && previous
                .and_then(|item| item.started_at_ms)
                .is_some_and(|start| start < turn.started_at_ms()))
    {
        return CompactionTarget::Ignore;
    }
    CompactionTarget::Running(running.clone())
}

/// Fill the display count without fabricating a provider pre-compaction measurement.
fn fill_context_before(compaction: &mut Compaction, root: &ThreadIdentity, measured: Option<u64>) {
    if compaction.state == CompactionState::Running
        && compaction.thread_id == root.thread_id().as_str()
        && compaction.result.context_tokens_before.is_none()
    {
        compaction.result.context_tokens_before = measured;
    }
}

/// Apply reported total context usage without replacing unrelated capability or runtime state.
fn apply_compaction_context(
    session: &mut Session,
    compaction: &crate::session::provider::Compaction,
) -> Result<()> {
    if compaction.state != crate::session::provider::CompactionState::Completed {
        return Ok(());
    }
    // A compaction can change the context without reporting a new measurement.
    session.context_growth.invalidate();
    let Some(used) = compaction.result.context_tokens_after else {
        return Ok(());
    };
    let size = compaction
        .result
        .context_window
        .as_ref()
        .and_then(|context| context.token_limit)
        .or_else(|| session.info.context_usage.as_ref().map(|context| context.size));
    if let Some(size) = size
        && let Some(context) = ContextUsage::reported(used, size)
    {
        session.record_context_usage(Some(context))?;
    }
    Ok(())
}

enum SavedCompaction {
    Exchange(Box<crate::history::RetainedCompaction>),
    RestartedExchange(String),
    Standalone {
        thread_id: String,
        operation_id: String,
    },
}

impl SavedCompaction {
    fn exchange_id(&self) -> Option<&str> {
        match self {
            Self::Exchange(edit) => Some(&edit.exchange_id),
            Self::RestartedExchange(id) => Some(id),
            Self::Standalone { .. } => None,
        }
    }
}

/// Find the exchange for a primary or child thread compaction.
fn compaction_exchange_id(
    session: &Session,
    compaction: &crate::session::provider::Compaction,
) -> Result<Option<String>> {
    saved_compaction::exchange_id(&session.store, &session.info.id, &compaction.thread_id, &compaction.id)
}

/// Save a provider update in the exchange or standalone timeline row.
fn save_compaction_update(
    session: &mut Session,
    compaction: crate::session::provider::Compaction,
    address: Option<&crate::session::provider::TurnAddress>,
    now_ms: i64,
) -> Result<SavedCompaction> {
    if let Some(edit) = save_manual_compaction_update(session, &compaction, now_ms)? {
        return Ok(edit);
    }
    if let Some(exchange) = compaction_exchange_id(session, &compaction)? {
        if saved_compaction::merge_indexed_restart(
            &mut session.store,
            &session.info.id,
            &exchange,
            &compaction,
            now_ms,
        )? {
            return Ok(SavedCompaction::RestartedExchange(exchange));
        }
        if let Some(address) = address
            && exchange != address.scope.exchange_id.as_str()
            && let Some(edit) = saved_compaction::admit_late_exchange(
                &mut session.store,
                &session.info.id,
                address,
                &compaction,
                now_ms,
            )?
        {
            return Ok(SavedCompaction::Exchange(Box::new(edit)));
        }
        let edit = saved_compaction::update_exchange(&mut session.store, &session.info.id, &exchange, &compaction, now_ms)?
            .context("the retained compaction disappeared from its exchange")?;
        Ok(SavedCompaction::Exchange(Box::new(edit)))
    } else {
        let existing = saved_compaction::load_session(
            &session.store,
            &session.info.id,
            &compaction.thread_id,
            &compaction.id,
        )?;
        let thread_id = compaction.thread_id.clone();
        let operation_id = compaction.id.clone();
        // A later update may omit its turn ID. Keep the original exchange.
        let target = if existing.is_some() {
            CompactionTarget::Ignore
        } else {
            compaction_target(
                None,
                address,
                &compaction,
                &crate::session::provider::ThreadIdentity::root(&session.info.id),
            )
        };
        let record = if let Some(mut record) = existing {
            if let SessionEventKind::Compaction {
                compaction: existing,
            } = &mut record.detail
            {
                existing.merge_update(compaction, now_ms);
            }
            record
        } else {
            // The view can receive a turn's first compaction event after its request
            // has released the inbox. The retained invocation still owns that event.
            if let Some(address) = address
                && let Some(edit) = saved_compaction::admit_late_exchange(
                    &mut session.store,
                    &session.info.id,
                    address,
                    &compaction,
                    now_ms,
                )?
            {
                return Ok(SavedCompaction::Exchange(Box::new(edit)));
            }
            standalone_record(session,
                format!(
                    "{}:compaction:{}:{}",
                    session.info.id, compaction.thread_id, compaction.id
                ),
                now_ms,
                compaction.with_event_time(now_ms),
            )
        };
        session.store.save_session_event(&record)?;
        if target == CompactionTarget::BetweenTurns {
            session.context_growth.invalidate();
        }
        if let SessionEventKind::Compaction { compaction } = &record.detail {
            update_standalone_clock(session,
                &compaction.thread_id,
                StandaloneCompaction::new(compaction, record.created_at_ms),
            )?;
        }
        Ok(SavedCompaction::Standalone {
            thread_id,
            operation_id,
        })
    }
}

fn render_standalone_compaction(
    session: &mut Session,
    thread_id: &str,
    operation_id: &str,
) -> Result<TimelineChange> {
    if let Some((_, patch)) = update_standalone_compaction(session, thread_id, operation_id)? {
        return Ok(patch);
    }
    let document = SessionTimeline::lock(&session.view.timeline)?.refresh_saved_compaction(
        &session.store,
        thread_id,
        operation_id,
    )?;
    let status = super::exchange::timeline_updates::reconcile_timeline(session)?;
    Ok(if status.is_empty() { document } else { status })
}

fn update_idle_compaction(
    session: &Session,
    edit: &crate::history::RetainedCompaction,
) -> Result<Option<TimelineChange>> {
    let Some((root, state)) = saved_compaction::status_root(&session.store, &session.info.id)? else {
        return Ok(None);
    };
    let settled_phase = if edit.exchange_id == root {
        // Required questions and session operations can override the finished exchange's
        // compaction phase. Reconcile their composed status when either is active.
        if standalone_compaction_start(session).is_some()
            || session.view.questions.snapshot().required_pending()
        {
            return Ok(None);
        }
        Some(session.view.exchange_status(None)?)
    } else {
        None
    };
    SessionTimeline::lock(&session.view.timeline)?.update_retained_exchange_compaction(
        (&root, state),
        edit,
        settled_phase,
        session.view.status_thoughts.load(Ordering::Relaxed),
    )
}

/// One provider update and the invocation or turn that reported it.
struct CompactionUpdate {
    scope: crate::session::provider::EventScope,
    turn: Option<TurnAddress>,
    compaction: Compaction,
}

impl CompactionUpdate {
    /// Read the compaction and preserve the turn identity named by the provider.
    fn from_event(
        event: HarnessEvent,
        root: &ThreadIdentity,
        usage: Option<&ContextUsage>,
    ) -> Self {
        let HarnessEvent::Native { scope, event, .. } = event else {
            unreachable!("compaction updates come from the provider");
        };
        let ProviderEvent::Thread {
            thread_id,
            event:
                forge_provider_api::ThreadEvent::CompactionUpdated {
                    compaction,
                    turn_id,
                    ..
                },
        } = *event
        else {
            unreachable!("expected a thread compaction update");
        };
        let turn = scope
            .invocation()
            .zip(turn_id)
            .map(|(invocation, turn_id)| TurnAddress {
                scope: invocation.clone(),
                thread_id,
                turn_id,
            });
        let mut compaction = *compaction;
        fill_context_before(&mut compaction, root, usage.map(|usage| usage.used));
        Self {
            scope,
            turn,
            compaction,
        }
    }
}

#[cfg(test)]
mod tests;
