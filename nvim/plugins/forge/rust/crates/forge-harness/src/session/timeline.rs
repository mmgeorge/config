//! Own the session's ordered records and optional transcript under one lock.
use std::collections::{BTreeSet, HashMap, HashSet};
use std::sync::Arc;
use tokio::time::Instant;

use crate::error::{Context, Result, ensure};
use crate::history::HistoryStore;
use crate::session::Exchange;
use crate::session::agents::ChildHistoryKey;
use crate::session::phase::SessionPhase;
use forge_buffer::identity::{BlockId, DocumentId, DocumentRevision, FoldId, TargetId, ViewId};
use forge_buffer::input::DocumentInput;
use forge_buffer::patch::{BufferPatch, BufferSnapshot};
use forge_buffer::width::WidthProfile;
use forge_history::fork_lineage::ForkNotice;
use forge_history::reader::HistorySource;
use forge_transcript::action::TranscriptAction;
use forge_transcript::agent::SelectedChild;
use forge_transcript::heading::HeadingDisplay;
use forge_transcript::history::entry::DocumentPage;
use forge_transcript::status::StatusChange;
use forge_transcript::update::refresh_reported_edits;
use forge_transcript::{PendingInputRows, Transcript};
use serde::{Deserialize, Serialize};

mod change;
pub mod diff_view;
mod document;
pub(crate) mod events;
pub(crate) mod linked_diff;
mod pages;
mod pending_inputs;
pub(super) mod planning;
mod records;
pub(crate) mod saved_diff;
mod source_excerpt;
mod status;
mod status_agent;
pub(crate) mod syntax;

pub use document::{DiffTarget, OpenTiming, OpenedTranscript, TranscriptSync, ViewReply, ViewRequest};
use document::{flush_open_document, reflow};
pub use events::{TimelineEvent, TimelinePlacement};
pub use forge_exchange::timeline::{SessionEventKind, SessionEventRecord, TimelineEntry};
use forge_transcript::update::TimelineOperation;
pub(crate) use pages::ForkPrefix;
use pages::{adopt_indexed_exchange, recent_response_window, refresh_indexed_exchange};
pub use change::TimelineChange;
pub(crate) use planning::execution_event;
use records::{EntryEdits, Records};
pub use source_excerpt::resolve_suggestion;
pub use status_agent::StatusAgent;
pub(crate) use status_agent::running_agents;

pub struct SessionTimeline {
    records: Records,
    open: Option<Transcript>,
    /// Replaced on open so late history, syntax and diff work cannot edit a new document.
    document_lifetime: Arc<tokio::sync::Mutex<()>>,
    known_root_history: bool,
    /// Changes to saved history that a prepared page cannot reconcile from live entries.
    history_revision: u64,
    retired_task_notices: Arc<BTreeSet<i64>>,
    empty_history: Option<std::path::PathBuf>,
    fork_prefix: Option<ForkPrefix>,
    provisional_fork_lineage: Option<forge_history::fork_lineage::ForkLineage>,
    check_runs: crate::session::checks::LiveCheckRuns,
    batch_section_refresh: bool,
    pending_input: Option<PendingInputRows>,
    todos: Vec<forge_provider_api::Todo>,
    steering_availability: Option<SteeringAvailability>,
    heading_display: HeadingDisplay,
    /// Supplies presentation time for settled elapsed labels and live clock anchors.
    clock: Arc<dyn crate::clock::Clock>,
}

struct SteeringAvailability {
    exchange: forge_provider_api::ExchangeId,
    candidates: Vec<crate::session::command::InputId>,
}

/// Rendered status rows tagged with their exchange.
#[derive(Serialize, serde::Deserialize)]
pub struct InlineThreadStatus {
    pub exchange_id: String,
    pub block: forge_buffer::block::BufferBlock,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub response: Option<InlineResponse>,
}

/// Current answer from the same exchange as the progress row.
#[derive(Serialize, serde::Deserialize)]
pub struct InlineResponse {
    pub stream_id: String,
    pub text: String,
}

/// Live session status owned separately from ordered transcript entries.
#[derive(Clone, Debug, PartialEq)]
pub struct StatusState {
    pub id: String,
    pub status: SessionPhase,
    /// Controls the status preview independently of retained thought messages.
    pub status_thoughts: bool,
    /// Unfinished child exchanges across the root session, independent of its phase.
    pub agents: Vec<StatusAgent>,
    /// Active checks independent of the main workflow phase.
    pub checks: Option<crate::session::checks::CheckStatus>,
}

impl StatusState {
    pub(crate) fn idle(session_id: &str, status_thoughts: bool) -> Self {
        Self {
            id: format!("{session_id}:status"),
            status: SessionPhase::Idle,
            status_thoughts,
            agents: Vec::new(),
            checks: None,
        }
    }

    pub(crate) fn active_comparison(
        &self,
    ) -> Option<&crate::session::phase::ExecutionStatus> {
        use crate::session::phase::WorkflowActivity;

        match &self.status {
            SessionPhase::Working {
                execution: Some(execution),
                activity: WorkflowActivity::Implementing,
                ..
            } if execution.has_comparison() && execution.progress.is_some() => Some(execution),
            _ => None,
        }
    }
}

impl SessionTimeline {
    pub fn new(session_id: String) -> Self {
        Self::with_clock(session_id, Arc::new(crate::clock::SystemClock))
    }

    /// Render elapsed labels and pace activity refreshes from an injected clock.
    pub(crate) fn with_clock(session_id: String, clock: Arc<dyn crate::clock::Clock>) -> Self {
        Self {
            records: Records::new(session_id),
            open: None,
            document_lifetime: Arc::default(),
            known_root_history: false,
            history_revision: 0,
            retired_task_notices: Arc::default(),
            empty_history: None,
            fork_prefix: None,
            provisional_fork_lineage: None,
            check_runs: Default::default(),
            batch_section_refresh: false,
            pending_input: None,
            todos: Vec::new(),
            steering_availability: None,
            heading_display: HeadingDisplay::default(),
            clock,
        }
    }

    /// Retain the live root's latest todo list across document close and reopen.
    /// A rendering failure leaves the previous list in place.
    pub(crate) fn set_todos(
        &mut self,
        todos: Vec<forge_provider_api::Todo>,
    ) -> Result<Option<TimelineChange>> {
        if self.todos == todos {
            return Ok(None);
        }
        if let Some(open) = self
            .open
            .as_mut()
            .filter(|open| open.selected_child.is_none())
        {
            open.status.set_todos(&todos)?;
        }
        self.todos = todos;
        Ok(Some(TimelineChange::status_changed(self.records.session_id.clone(), self.revision())))
    }

    pub fn initialize(&mut self, entry: Vec<TimelineEntry>) -> Result<()> {
        self.initialize_with_status(entry, None)
    }

    pub fn initialize_with_status(
        &mut self,
        entry: Vec<TimelineEntry>,
        status: Option<crate::session::timeline::StatusState>,
    ) -> Result<()> {
        self.history_revision += 1;
        self.records.initialize_with_status(entry, status)
    }

    pub fn entries(&self) -> &[TimelineEntry] {
        self.records.entry_list()
    }

    pub fn revision(&self) -> u64 {
        self.records.revision()
    }

    /// Defer rendering loaded sections to the session's visual publication boundary.
    pub(crate) fn enable_document_batching(&mut self) {
        self.batch_section_refresh = true;
        if let Some(open) = &mut self.open {
            open.enable_batching();
        }
    }

    /// Render pending section changes before publication or explicit document demand.
    pub(crate) fn flush_document(&mut self) -> Result<()> {
        let Some(open) = self.open.as_mut() else {
            return Ok(());
        };
        flush_open_document(open, &self.records, self.clock.now_ms(), self.heading_display)
    }

    /// Check whether a document owns this presentation.
    pub(crate) fn is_open(&self) -> bool {
        self.open.is_some()
    }

    /// Get the presentation clock for the requested session.
    pub(crate) fn session_clock(&self, session_id: &str) -> Result<Arc<dyn crate::clock::Clock>> {
        ensure!(
            self.records.session_id == session_id,
            "session timeline ID changed"
        );
        Ok(Arc::clone(&self.clock))
    }

    /// Reconcile pending queue and steering rows with the input snapshot.
    pub(crate) fn replace_pending_input(
        &mut self,
        admitted: Vec<crate::session::command::AdmittedPrompt>,
        input: &crate::session::input::InputSnapshot,
        automatic_route: Option<crate::session::input::InputRoute>,
        steering_exchange: Option<forge_provider_api::ExchangeId>,
    ) -> Result<()> {
        self.steering_availability =
            if let Some(exchange) = steering_exchange.filter(|_| !input.suspended) {
                let candidates = crate::session::input::interrupt_candidates(
                    Some(&exchange),
                    self.live_exchange(exchange.as_str()).map(Arc::as_ref),
                    input,
                    &admitted,
                )?;
                Some(SteeringAvailability {
                    exchange,
                    candidates,
                })
            } else {
                None
            };
        let pending = pending_inputs::pending_inputs(admitted, input, automatic_route);
        if let Some(open) = self.open.as_mut() {
            let timeline = self.records.view(self.heading_display, self.clock.now_ms());
            open.replace_pending_inputs(&timeline, Instant::now().into_std(), pending)?;
        } else {
            self.pending_input = pending;
        }
        Ok(())
    }

    /// Recheck the selected IDs against patches received since the latest queue snapshot.
    fn can_interrupt_steering(
        timeline: &Records,
        availability: Option<&SteeringAvailability>,
        open: &Transcript,
    ) -> bool {
        open.selected_child.is_none()
            && availability.is_some_and(|available| {
                crate::session::input::interrupt_available(
                    timeline.exchange(available.exchange.as_str()),
                    &available.candidates,
                )
            })
    }

    /// Keep terminal raw output available through indexed check folds.
    pub(crate) fn remember_check_output(&self, run: &Arc<crate::session::checks::CheckRun>) {
        self.check_runs.remember(run);
    }

    pub(crate) fn update_checks(
        &mut self,
        run: &crate::session::checks::CheckRun,
        activity: Option<crate::session::checks::CheckStatus>,
    ) -> Result<TimelineChange> {
        let edits = self.records.update_check_activity(run, activity, false)?;
        Ok(self.render(edits))
    }

    pub(crate) fn update_committed_checks(
        &mut self,
        store: &HistoryStore,
        run: &crate::session::checks::CheckRun,
        activity: Option<crate::session::checks::CheckStatus>,
    ) -> Result<TimelineChange> {
        let Some(id) = run.placement.exchange_id() else {
            return self.update_checks(run, activity);
        };
        if !store.has_exchange_summary(&self.records.session_id, id)? {
            return self.update_checks(run, activity);
        }
        self.history_revision += 1;
        let changed = if let Some(open) = self
            .open
            .as_mut()
            .filter(|open| open.selected_child.is_none() && open.failure().is_none())
        {
            refresh_indexed_exchange(
                open, store, &self.check_runs, &self.records.session_id, id, self.heading_display,
            )?
        } else {
            false
        };
        let mut edits = self
            .records
            .update_check_activity(run, activity, true)?;
        if edits.change.is_empty() {
            edits = self.records.document_change(changed)?;
        }
        Ok(self.render(edits))
    }

    /// Get whether checks can update their owning live exchange directly.
    pub(crate) fn owns_live_exchange(&self, exchange_id: &str) -> bool {
        self.records.live_exchange(exchange_id).is_some()
    }

    /// Borrow the canonical native children for routing and settlement.
    pub(crate) fn agent_records(
        &self,
    ) -> &HashMap<ChildHistoryKey, Arc<crate::session::agents::Agent>> {
        &self.records.live_children
    }

    /// Update the session's live children while holding the timeline lock.
    pub(crate) fn agent_records_mut(
        &mut self,
    ) -> &mut HashMap<ChildHistoryKey, Arc<crate::session::agents::Agent>> {
        &mut self.records.live_children
    }

    /// Publish the new revision only if the child changed the active view or parent status.
    pub(super) fn publish_child(
        &mut self,
        history_key: &ChildHistoryKey,
        change: Option<&crate::session::ExchangeChange>,
    ) -> Result<Option<TimelineChange>> {
        let update = self.update_child(history_key, change)?.change;
        Ok((!update.is_empty()).then_some(update))
    }

    /// Update just the selected child for text or tool appends. Other changes can affect
    /// both the parent's child list and its live status.
    fn update_child(
        &mut self,
        history_key: &ChildHistoryKey,
        change: Option<&crate::session::ExchangeChange>,
    ) -> Result<EntryEdits> {
        let record = self.records.live_children.get(history_key)
            .context("native child record missing")?;
        let viewing_child = self.open.as_ref().is_some_and(|open| {
            open.shows_child(&record.parent_scope().exchange_id, history_key)
        });
        let record = Arc::clone(record);
        if let Some(change) = change
            && let Some(exchange) = record.streaming_exchange(change)
        {
            let edits = self.records.document_change(viewing_child)?;
            if let Some(open) = self.open.as_mut().filter(|open| viewing_child && open.failure().is_none()) {
                let timeline = self.records.view(self.heading_display, self.clock.now_ms());
                if let Err(error) = open.update_child(&timeline, edits.base_revision, exchange, change) {
                    open.invalidate(format!("{error:#}"));
                }
            }
            return Ok(edits);
        }
        let redraw = viewing_child && !matches!(change, Some(crate::session::ExchangeChange::Unchanged));
        let edits = self.records.publish_child(history_key, redraw)?;
        if edits.change.is_empty() {
            return Ok(edits);
        }
        if !viewing_child {
            self.apply_edits(&edits, &HashSet::new());
        } else if let Some(open) = self.open.as_mut().filter(|open| open.failure().is_none())
            && let Err(error) = reflow(
                open, &self.records, &self.todos, self.clock.now_ms(), self.heading_display,
            )
        {
            open.invalidate(format!("{error:#}"));
        }
        Ok(edits)
    }

    /// Get the root exchange whose work can still accept a check result.
    pub(crate) fn running_root_exchange_id(&self) -> Option<&str> {
        self.records
            .root_exchanges()
            .rev()
            .find(|exchange| exchange.state() == crate::session::ExchangeState::Running)
            .map(|exchange| exchange.id.as_str())
    }

    /// Borrow an unfinished exchange by ID.
    pub(crate) fn live_exchange(&self, exchange_id: &str) -> Option<&Arc<Exchange>> {
        self.records.live_exchange(exchange_id)
    }

    /// Borrow a live or recently completed exchange by ID.
    pub(crate) fn exchange(&self, exchange_id: &str) -> Option<&Exchange> {
        self.records.exchange(exchange_id)
    }

    /// Borrow the latest retained root exchange.
    pub(crate) fn latest_exchange(&self) -> Option<&Exchange> {
        self.records.latest_root_exchange()
    }

    pub(crate) fn latest_executed_root_exchange(&self) -> Option<&Exchange> {
        self.records.latest_executed_root_exchange()
    }

    /// Validate a check's source position in a live exchange.
    pub(crate) fn validate_live_check_position(
        &self,
        placement: &TimelinePlacement,
    ) -> Result<bool> {
        let Some(exchange) = placement
            .exchange_id()
            .and_then(|id| self.records.live_exchange(id))
        else {
            return Ok(false);
        };
        placement.validate_exchange(exchange)?;
        Ok(true)
    }

    pub fn reconcile(
        &mut self,
        entry: Vec<TimelineEntry>,
        status: Option<crate::session::timeline::StatusState>,
    ) -> Result<TimelineChange> {
        let edits = self.records.reconcile_entries(entry, status, false)?;
        Ok(self.render(edits))
    }

    /// Applies the current visibility preference to snapshots captured before a toggle.
    pub(crate) fn reconcile_with_status_thoughts(
        &mut self,
        store: &HistoryStore,
        entry: Vec<TimelineEntry>,
        mut next_status: Option<crate::session::timeline::StatusState>,
        enabled: bool,
        retired_task_notices: Option<Arc<BTreeSet<i64>>>,
    ) -> Result<TimelineChange> {
        if let Some(state) = next_status.as_mut() {
            state.status_thoughts = enabled;
        }
        let mut document_changed = match retired_task_notices {
            Some(retired) => self.retire_indexed_task_notices(retired)?,
            None => false,
        };
        let mut settled = HashSet::new();
        if let Some(open) = self.open.as_mut().filter(|open| {
            open.history.is_some() && open.selected_child.is_none() && open.failure().is_none()
        }) {
            let current: HashSet<_> = entry
                .iter()
                .filter_map(|entry| match entry {
                    TimelineEntry::Exchange { exchange, .. } => Some(exchange.id.as_str()),
                    _ => None,
                })
                .collect();
            for exchange in self.records.root_exchanges() {
                if !current.contains(exchange.id.as_str())
                    && store.has_exchange_summary(&self.records.session_id, &exchange.id)?
                    && adopt_indexed_exchange(open, store, &self.check_runs, exchange, self.heading_display)?
                {
                    settled.insert(exchange.id.clone());
                    document_changed = true;
                }
            }
        }
        let edits = self
            .records
            .reconcile_entries(entry, next_status, document_changed)?;
        self.apply_edits(&edits, &settled);
        Ok(edits.change)
    }

    fn retire_indexed_task_notices(&mut self, retired: Arc<BTreeSet<i64>>) -> Result<bool> {
        if retired.is_empty() || Arc::ptr_eq(&self.retired_task_notices, &retired) {
            return Ok(false);
        }
        let mut newly_retired = retired.difference(&self.retired_task_notices).peekable();
        if newly_retired.peek().is_none() {
            return Ok(false);
        }
        self.history_revision += 1;

        // A closed, invalidated or child document loads Main anew, after any captured reads retry.
        let mut changed = false;
        if let Some(open) = self.open.as_mut()
            .filter(|open| open.scoped_saved_history().is_some() && open.failure().is_none())
        {
            for id in newly_retired {
                changed |= open.remove_indexed_entry(&format!("notice:{id}"))?;
            }
        }
        self.retired_task_notices = retired;
        Ok(changed)
    }

    /// Refresh the current task notices and status in the transcript.
    pub(crate) fn publish_task_notices(
        &mut self,
        session_cache: &crate::history::session_cache::SessionCache,
        status: SessionPhase,
        checks: Option<crate::session::checks::CheckStatus>,
        status_thoughts: bool,
    ) -> Result<TimelineChange> {
        let notices = session_cache.task_notices(self.records.root_exchanges()
            .filter(|exchange| !exchange.is_finished())
            .map(|exchange| exchange.id.as_str()))?;
        let document_changed = self.retire_indexed_task_notices(notices.retired)?;
        let edits = self.records.reconcile_task_notices(
            notices.by_exchange,
            notices.standalone,
            status,
            checks,
            status_thoughts,
            document_changed,
        )?;
        Ok(self.render(edits))
    }

    pub(crate) fn live_root_exchange_ids(&self) -> Vec<String> {
        self.records
            .root_exchanges()
            .map(|exchange| exchange.id.clone())
            .collect()
    }

    pub(crate) fn refresh_indexed_exchange(
        &mut self,
        store: &HistoryStore,
        id: &str,
    ) -> Result<TimelineChange> {
        self.history_revision += 1;
        let changed = if let Some(open) = self
            .open
            .as_mut()
            .filter(|open| open.selected_child.is_none() && open.failure().is_none())
        {
            refresh_indexed_exchange(
                open, store, &self.check_runs, &self.records.session_id, id, self.heading_display,
            )?
        } else {
            false
        };
        let edits = self.records.document_change(changed)?;
        Ok(self.render(edits))
    }

    pub(crate) fn refresh_indexed_compaction(
        &mut self,
        store: &HistoryStore,
        thread_id: &str,
        operation_id: &str,
    ) -> Result<TimelineChange> {
        self.history_revision += 1;
        let mut changed = false;
        if let Some(open) = self.open.as_mut().filter(|open| {
            open.scoped_saved_history().is_some() && open.failure().is_none()
        }) && let Some(notice) = store.indexed_transcript_compaction(
            &self.records.session_id, thread_id, operation_id, open.width(),
        )? {
            let id = notice.entry.id.clone();
            let reload = open.sections.expansion(&id) == Some(true)
                && open.scoped_saved_history().is_some_and(|history| history.body.contains_key(&id));
            open.replace_indexed_entry(notice)?;
            if reload {
                let page = store.summary_page(&self.records.session_id, &BlockId(id.clone()))?;
                open.install_summary_page(&id, Vec::new(), page)?;
            }
            changed = true;
        }
        let edits = self.records.document_change(changed)?;
        Ok(self.render(edits))
    }

    /// Apply a committed standalone compaction and update live status.
    pub(crate) fn publish_compaction(
        &mut self,
        row_id: i64,
        display_at_ms: i64,
        compaction: &crate::session::provider::Compaction,
        status: SessionPhase,
        status_thoughts: bool,
    ) -> Result<TimelineChange> {
        self.history_revision += 1;
        let changed = match self.open.as_mut() {
            Some(open) => open.publish_compaction(row_id, display_at_ms, compaction)?,
            None => false,
        };
        let mut edits =
            self.records
                .update_live_with_questions(None, status, status_thoughts, None)?;
        if edits.change.is_empty() {
            edits = self.records.document_change(changed)?;
        }
        Ok(self.render(edits))
    }

    /// Apply committed task notice changes to their displayed settled exchanges.
    pub(crate) fn refresh_settled_task_notice_exchanges(
        &mut self,
        store: &HistoryStore,
        exchange_ids: &[String],
    ) -> Result<TimelineChange> {
        if !exchange_ids.is_empty() {
            self.history_revision += 1;
        }
        let mut indexed_changed = false;
        let mut live_notices = Vec::new();
        store.read_snapshot(|| {
            let mut open = self
                .open
                .as_mut()
                .filter(|open| open.selected_child.is_none() && open.failure().is_none());
            for id in exchange_ids {
                if let Some(open) = open.as_mut()
                    && open
                        .history
                        .as_ref()
                        .is_some_and(|history| history.contains(id))
                    && store.has_exchange_summary(&self.records.session_id, id)?
                {
                    indexed_changed |= refresh_indexed_exchange(
                        open,
                        store,
                        &self.check_runs,
                        &self.records.session_id,
                        id,
                        self.heading_display,
                    )?;
                } else if matches!(self.records.entry(id),
                    Some(TimelineEntry::Exchange { exchange, .. }) if exchange.is_finished())
                {
                    live_notices.push((
                        id.as_str(),
                        store.settled_task_notices(&self.records.session_id, id)?,
                    ));
                }
            }
            Ok(())
        })?;
        let edits = self
            .records
            .refresh_settled_task_notices(live_notices, indexed_changed)?;
        Ok(self.render(edits))
    }

    pub(crate) fn refresh_rolled_back_exchanges(
        &mut self,
        store: &HistoryStore,
        ids: &[String],
    ) -> Result<TimelineChange> {
        if !ids.is_empty() {
            self.history_revision += 1;
        }
        let mut changed = false;
        for id in ids {
            if let Some(open) = self
                .open
                .as_mut()
                .filter(|open| open.selected_child.is_none() && open.failure().is_none())
            {
                changed |= refresh_indexed_exchange(
                    open,
                    store,
                    &self.check_runs,
                    &self.records.session_id,
                    id,
                    self.heading_display,
                )?;
            }
        }
        let edits = self.records.document_change(changed)?;
        Ok(self.render(edits))
    }

    /// A new or removed heading needs a splice. A further edit can refresh just that heading.
    pub(crate) fn update_reported_edits(
        &mut self,
        exchange_id: &str,
        revision: usize,
        reported: &Arc<forge_exchange::change::replay::ReportedEdits>,
    ) -> Result<Option<TimelineChange>> {
        let Some((edits, plan_changed)) =
            self.records.reported_edits_patch(exchange_id, revision, reported)?
        else {
            return Ok(None);
        };
        if !plan_changed
            && let Some(open) = self.open.as_mut()
            && open.selected_child.is_none()
            && open.failure().is_none()
            && refresh_reported_edits(
                open,
                &self.records.view(self.heading_display, self.clock.now_ms()),
                edits.base_revision,
                exchange_id,
                reported,
            )?
        {
            return Ok(Some(edits.change));
        }
        Ok(Some(self.render(edits)))
    }

    pub fn update_live(
        &mut self,
        interaction: Option<Exchange>,
        status: SessionPhase,
        status_thoughts: bool,
    ) -> Result<TimelineChange> {
        self.update_live_with_questions(interaction.map(Arc::new).as_mut(), status, status_thoughts, None)
    }

    pub(crate) fn update_live_with_questions(
        &mut self,
        interaction: Option<&mut Arc<Exchange>>,
        status: SessionPhase,
        status_thoughts: bool,
        questions: Option<crate::session::questions::QuestionRows>,
    ) -> Result<TimelineChange> {
        let settled = interaction
            .as_ref()
            .and_then(|exchange| self.settled_live_id(exchange));
        let edits = self.records.update_live_with_questions(
            interaction,
            status,
            status_thoughts,
            questions,
        )?;
        self.keep_expanded_rows(settled.as_deref());
        Ok(self.render(edits))
    }

    fn settled_live_id(&self, exchange: &Exchange) -> Option<String> {
        (exchange.is_finished() && self.owns_live_exchange(&exchange.id))
            .then(|| exchange.id.clone())
    }

    fn keep_expanded_rows(&mut self, settled: Option<&str>) {
        let (Some(id), Some(open)) = (settled, self.open.as_mut()) else {
            return;
        };
        if open.history.is_some() && open.selected_child.is_none() && open.failure().is_none()
        {
            let folds = open.sections.expanded_folds(id);
            open.sections.keep_expansions(&folds);
        }
    }

    /// Prefer running work, then finalization, then the newest queued exchange.
    pub(crate) fn unfinished_exchange(&self) -> Option<&Arc<Exchange>> {
        use crate::session::{ExchangeState, HistoryDisposition};

        self.records
            .root_exchanges()
            .filter(|exchange| {
                !exchange.is_finished() && exchange.disposition() == HistoryDisposition::Current
            })
            .max_by_key(|exchange| match exchange.state() {
                ExchangeState::Running => 2,
                ExchangeState::Finalizing => 1,
                ExchangeState::Queued
                | ExchangeState::Complete
                | ExchangeState::Failed
                | ExchangeState::Cancelled
                | ExchangeState::Interrupted
                | ExchangeState::Unknown => 0,
            })
    }

    /// Include the exchange's tool totals alongside its working status.
    pub(crate) fn inline_thread_status(
        &self,
        width: &WidthProfile,
    ) -> Result<Option<InlineThreadStatus>> {
        width.validate()?;
        let Some(exchange) = self.unfinished_exchange() else {
            return Ok(None);
        };
        let Some(state) = self.records.status() else {
            return Ok(None);
        };
        let rendered = status::render_status(
            state,
            width,
            self.clock.now_ms(),
            Some(exchange.tool_counter.into()),
        )?;
        Ok(rendered.map(|block| InlineThreadStatus {
            exchange_id: exchange.id.clone(),
            block,
            response: exchange.response().map(|(_, message)| InlineResponse {
                stream_id: forge_history::message::stream_id(message.id()),
                text: message.text().to_owned(),
            }),
        }))
    }

    /// Check whether a later open root superseded the waiting exchange's continuation.
    pub(crate) fn can_resume(&self, exchange_id: &str) -> bool {
        self.records
            .root_exchanges()
            .next_back()
            .is_some_and(|latest| latest.id == exchange_id || latest.is_finished())
    }

    /// Borrow a root exchange whose outcome is waiting for its closing writes.
    pub(crate) fn finalizing_exchange(&self) -> Option<&Arc<Exchange>> {
        self.records
            .root_exchanges()
            .rev()
            .find(|exchange| exchange.state() == crate::session::ExchangeState::Finalizing)
    }

    pub(in crate::session) fn exchange_mut(&mut self, id: &str) -> Option<&mut Arc<Exchange>> {
        self.records.exchange_mut(id)
    }

    pub(crate) fn refresh_exchange(
        &mut self,
        id: &str,
        phase: &SessionPhase,
    ) -> Result<Option<TimelineChange>> {
        let edits = self.records.refresh_exchange(id, Some(phase))?;
        Ok(edits.map(|edits| self.render(edits)))
    }

    /// Apply one accepted change and refresh open rows once.
    pub(crate) fn update(
        &mut self,
        source: &Exchange,
        change: crate::session::ExchangeChange,
        status: Option<&SessionPhase>,
    ) -> Result<Option<TimelineChange>> {
        use crate::session::ExchangeChange;
        let timeline = &mut self.records;
        let edits = match change {
            ExchangeChange::Unchanged => return Ok(None),
            ExchangeChange::Started { .. } => {
                timeline.start_exchange_turn(source, status.context("missing turn status")?)
            }
            ExchangeChange::Metadata(edit) => timeline.update_turn_metadata(&source.id, &edit),
            ExchangeChange::Usage { totals_changed } => {
                timeline.update_exchange_usage(&source.id, totals_changed)
            }
            ExchangeChange::Terminal(terminal) => {
                timeline.update_terminal_turn(&source.id, &terminal, status.context("missing turn status")?)
            }
            ExchangeChange::Read { turn, source_start } => {
                crate::error::ensure!(source.has_turn(&turn), "read lost its original turn");
                timeline.append_activity_rows(source, source_start, status.context("missing activity status")?)
            }
            ExchangeChange::AgentInteraction { source_start } => {
                timeline.append_activity_rows(source, source_start, status.context("missing activity status")?)
            }
            ExchangeChange::Message(message) if message.inputs_changed() => {
                timeline.update_root_native_input(source, &message, status.context("missing input status")?)
            }
            ExchangeChange::Message(message) => timeline.update_message(source, message),
            ExchangeChange::Tool(edit) => timeline.update_tool(source, edit),
        }?;
        Ok(edits.map(|edits| self.render(edits)))
    }

    fn render(&mut self, edits: EntryEdits) -> TimelineChange {
        self.apply_edits(&edits, &HashSet::new());
        edits.change
    }

    fn apply_edits(&mut self, edits: &EntryEdits, settled: &HashSet<String>) {
        if edits.change.is_empty() {
            return;
        }
        if !settled.is_empty()
            || edits.operation.iter().any(|operation| match operation {
                TimelineOperation::Remove { .. } => true,
                TimelineOperation::Insert { entry, .. }
                | TimelineOperation::Replace { entry, .. } => {
                    match self.records.entry(entry.id.as_str()) {
                        Some(TimelineEntry::Exchange { exchange, .. }) => exchange.is_finished(),
                        Some(TimelineEntry::SessionEvent { .. }) => true,
                        _ => false,
                    }
                }
                _ => false,
            })
        {
            self.history_revision += 1;
        }
        let now_ms = self.clock.now_ms();
        let Some(open) = self.open.as_mut() else {
            return;
        };
        if open.failure().is_some() {
            return;
        }
        let timeline = self.records.view(self.heading_display, now_ms);
        let input_rows_changed = open.update_input_history(&timeline, &edits.operation, settled);
        let unsettled = open.needs_response_window(&timeline, &edits.operation)
            .then(|| recent_response_window(open, &self.records));
        let applied = if open.selected_child.is_some() {
            if edits.operation.iter().any(TimelineOperation::changes_membership) {
                reflow(open, &self.records, &self.todos, now_ms, self.heading_display)
            } else {
                // Root edits advance the source revision without touching the selected child.
                open.update(&timeline, edits.base_revision, std::iter::empty(), unsettled.as_deref(), None)
                    .map_err(Into::into)
            }
        } else {
            let operations = edits.operation.iter().filter(|operation| {
                !matches!(operation, TimelineOperation::Remove { id, .. } if settled.contains(id))
            });
            let status = if edits.change.status.is_none() {
                Ok(None)
            } else if open.batches_changes() {
                open.status_refresh_pending = true;
                Ok(Some(StatusChange::Unchanged))
            } else if let Some(state) = self.records.status() {
                status::render_change(state, open.width(), now_ms).map(Some)
            } else {
                Ok(Some(StatusChange::Remove { source: format!("{}:status", self.records.session_id) }))
            };
            status.and_then(|status| {
                Ok(open.update(&timeline, edits.base_revision, operations, unsettled.as_deref(), status)?)
            })
        };
        if let Err(error) = applied.and_then(|()| {
            if input_rows_changed {
                open.refresh_pending_inputs(&timeline, Instant::now().into_std())?;
            }
            Ok(())
        }) {
            open.invalidate(format!("{error:#}"));
        }
    }
}

#[cfg(test)]
mod tests;
