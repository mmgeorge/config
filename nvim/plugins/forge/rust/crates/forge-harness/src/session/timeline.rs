//! Own the session's ordered records and optional transcript under one lock.
use crate::history::saved_timeline;
use std::collections::{BTreeSet, HashMap, HashSet};
use std::sync::{Arc, Mutex, MutexGuard};
use tokio::time::Instant;

use crate::error::{Context, Result, ensure};
use crate::history::HistoryStore;
use crate::protocol::thread::{InlineResponse, InlineThreadStatus};
use crate::history::RetainedCompaction;
use crate::session::checks::CheckStatus;
use crate::session::provider::PermissionApprovalEvent;
use crate::session::questions::QuestionRows;
use crate::session::{Exchange, ExchangeClock, ExchangeInput, ExchangeState};
use crate::session::agents::ChildHistoryKey;
use crate::session::phase::SessionPhase;
use forge_buffer::identity::{BlockId, DocumentId, DocumentRevision, FoldId, TargetId, ViewId};
use forge_buffer::input::DocumentInput;
use forge_buffer::patch::{BufferPatch, BufferSnapshot};
use forge_buffer::width::WidthProfile;
use forge_history::reader::HistorySource;
use forge_transcript::action::TranscriptAction;
use forge_transcript::agent::SelectedChild;
use forge_transcript::heading::HeadingDisplay;
use forge_transcript::history::entry::DocumentPage;
use forge_transcript::update::refresh_edits;
use forge_transcript::{PendingInputRows, Transcript};

mod change;
pub mod diff_view;
mod document;
pub mod events;
pub(super) mod exchange_status;
pub(crate) mod linked_diff;
mod pages;
mod pending_inputs;
pub(super) mod planning;
mod records;
pub(crate) mod saved_diff;
pub(super) mod snapshot;
mod source_excerpt;
mod status;
mod status_agent;
pub(crate) mod syntax;

pub(crate) use change::TimelineChange;
pub use document::{OpenedTranscript, TranscriptState, TranscriptSync, ViewReply, ViewRequest};
use document::{flush_open_document, reflow};
pub use events::TimelinePlacement;
pub use forge_exchange::timeline::SessionEventKind;
pub use forge_exchange::timeline::SessionEventRecord;
pub use forge_exchange::timeline::TimelineEntry;
use forge_transcript::update::TimelineOperation;
use pages::{
    LoadedWindow, SavedWindow, adopt_saved_exchange, exclude_live_exchanges, recent_response_window,
    refresh_saved_exchange,
};
pub(crate) use planning::execution_event;
use records::{EntryEdits, Records, live_exchange};
pub use source_excerpt::resolve_suggestion;
pub(crate) use status_agent::StatusAgent;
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
    provisional_fork_lineage: Option<forge_history::fork_lineage::ForkLineage>,
    check_runs: crate::session::checks::LiveCheckRuns,
    pending_input: Option<PendingInputRows>,
    todos: Vec<forge_provider_api::Todo>,
    steering_availability: Option<SteeringAvailability>,
    heading_display: HeadingDisplay,
    /// Supplies presentation time for settled elapsed labels and live clock anchors.
    clock: Arc<dyn crate::clock::Clock>,
}

impl SessionTimeline {
    pub fn new(session_id: String) -> Self {
        Self::with_clock(session_id, Arc::new(crate::clock::SystemClock))
    }

    pub fn initialize_with_status(
        &mut self,
        entry: Vec<TimelineEntry>,
        status: Option<crate::session::timeline::StatusState>,
    ) -> Result<()> {
        self.history_revision += 1;
        self.records.initialize_with_status(entry, status)
    }

    /// Borrow a live or recently completed exchange by ID.
    pub fn exchange(&self, exchange_id: &str) -> Option<&Exchange> {
        self.records.exchange(exchange_id)
    }

    pub fn reconcile(
        &mut self,
        entry: Vec<TimelineEntry>,
        status: Option<crate::session::timeline::StatusState>,
    ) -> Result<TimelineChange> {
        let edits = self.records.reconcile_entries(entry, status, false)?;
        Ok(self.render(edits))
    }

    pub fn open(
        &mut self,
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
    ) -> Result<OpenedTranscript> {
        self.open_transcript(document, view, width, None, 0)
    }

    /// Get the retained patch chain or a replacement transcript when its revision is missing.
    pub fn sync(
        &mut self,
        document: &DocumentId,
        revision: DocumentRevision,
    ) -> Result<TranscriptSync> {
        if let Some(failure) = self.document(document)?.failure() {
            return Err(
                forge_transcript::TranscriptError::RequiresReopen(failure.to_owned()).into(),
            );
        }
        self.flush_document()?;
        let open = Transcript::document_mut(&mut self.open, document)?;
        let state = TranscriptState::read(open, &self.records, self.steering_availability.as_ref());
        let (patch, snapshot, status) = open.sync(revision)?;
        Ok(TranscriptSync {
            state,
            status,
            patch: patch.into_iter().cloned().collect(),
            snapshot,
        })
    }

    pub fn snapshot(&self, document: &DocumentId) -> Result<BufferSnapshot> {
        let open = self
            .open
            .as_ref()
            .context("session presentation is not open")?;
        if let Some(snapshot) = open.tool_output_snapshot(document) {
            Ok(snapshot)
        } else if open.status.id() == document {
            Ok(open.status.snapshot())
        } else {
            self.document(document)?
                .sections
                .document
                .snapshot()
                .map_err(crate::HarnessError::from)
        }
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
            provisional_fork_lineage: None,
            check_runs: Default::default(),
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
        Ok(Some(TimelineChange::status_changed(
            self.records.session_id.clone(),
            self.revision(),
        )))
    }

    pub(crate) fn revision(&self) -> u64 {
        self.records.revision()
    }

    /// Render pending sections before sending a revision or serving a document request.
    pub(crate) fn flush_document(&mut self) -> Result<()> {
        let Some(open) = self.open.as_mut() else {
            return Ok(());
        };
        flush_open_document(
            open,
            &self.records,
            self.clock.now_ms(),
            self.heading_display,
        )
    }

    /// Check whether a document is this open transcript or a tool output opened from it.
    pub(crate) fn holds(&self, document: &DocumentId) -> bool {
        self.open
            .as_ref()
            .is_some_and(|open| open.id() == document || open.has_tool_output(document))
    }

    /// Check whether a document owns this presentation.
    pub(crate) fn is_open(&self) -> bool {
        self.open.is_some()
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

    /// Keep terminal raw output available through saved check folds.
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
        let changed = self.reload_saved_rows(store, [id])?;
        let mut edits = self.records.update_check_activity(run, activity, true)?;
        if edits.change.is_empty() {
            edits = self.records.document_change(changed);
        }
        Ok(self.render(edits))
    }

    /// Get whether checks can update their owning live exchange directly.
    pub(crate) fn owns_live_exchange(&self, exchange_id: &str) -> bool {
        self.live_exchange(exchange_id).is_some()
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

    /// Report a revision only if the child changed the visible transcript or parent status.
    pub(super) fn update_child(
        &mut self,
        history_key: &ChildHistoryKey,
        change: Option<&crate::session::ExchangeChange>,
    ) -> Result<Option<TimelineChange>> {
        let update = self.child_edits(history_key, change)?.change;
        Ok((!update.is_empty()).then_some(update))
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
        self.records
            .shared_exchange(exchange_id)
            .filter(|exchange| !exchange.is_finished())
    }

    /// Share the record while an earlier exchange finishes its checkpoints.
    pub(in crate::session) fn shared_exchange(&self, id: &str) -> Option<Arc<Exchange>> {
        self.records.shared_exchange(id).cloned()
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
            .and_then(|id| self.live_exchange(id))
        else {
            return Ok(false);
        };
        placement.validate_exchange(exchange)?;
        Ok(true)
    }

    /// Applies the current visibility preference to snapshots captured before a toggle.
    pub(crate) fn reconcile_with_status_thoughts(
        &mut self,
        store: &HistoryStore,
        entry: Vec<TimelineEntry>,
        mut next_status: StatusState,
        enabled: bool,
        retired_task_notices: Arc<BTreeSet<i64>>,
    ) -> Result<TimelineChange> {
        next_status.status_thoughts = enabled;
        let mut document_changed = self.retire_saved_task_notices(retired_task_notices)?;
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
                    && adopt_saved_exchange(
                        open,
                        store,
                        &self.check_runs,
                        exchange,
                        self.heading_display,
                    )?
                {
                    settled.insert(exchange.id.clone());
                    document_changed = true;
                }
            }
        }
        let edits = self
            .records
            .reconcile_entries(entry, Some(next_status), document_changed)?;
        self.apply_edits(&edits, &settled);
        Ok(edits.change)
    }

    /// Refresh the current task notices and status in the transcript.
    pub(crate) fn refresh_task_notices(
        &mut self,
        session_cache: &crate::history::session_cache::SessionCache,
        status: SessionPhase,
        checks: Option<crate::session::checks::CheckStatus>,
        status_thoughts: bool,
    ) -> Result<TimelineChange> {
        let notices = session_cache.task_notices(
            self.records
                .root_exchanges()
                .filter(|exchange| !exchange.is_finished())
                .map(|exchange| exchange.id.as_str()),
        )?;
        let document_changed = self.retire_saved_task_notices(notices.retired)?;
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

    /// Show the committed rows of the given saved exchanges.
    pub(crate) fn refresh_saved_exchanges<'id>(
        &mut self,
        store: &HistoryStore,
        ids: impl IntoIterator<Item = &'id str>,
    ) -> Result<TimelineChange> {
        let changed = self.reload_saved_rows(store, ids)?;
        let edits = self.records.document_change(changed);
        Ok(self.render(edits))
    }

    pub(crate) fn refresh_saved_compaction(
        &mut self,
        store: &HistoryStore,
        thread_id: &str,
        operation_id: &str,
    ) -> Result<TimelineChange> {
        self.history_revision += 1;
        let mut changed = false;
        if let Some(open) = self
            .open
            .as_mut()
            .filter(|open| open.scoped_saved_history().is_some() && open.failure().is_none())
            && let Some(notice) = saved_timeline::transcript_compaction(
                &store,
                &self.records.session_id,
                thread_id,
                operation_id,
                open.width(),
            )?
        {
            let id = notice.entry.id.clone();
            let reload = open.sections.expansion(&id) == Some(true)
                && open
                    .scoped_saved_history()
                    .is_some_and(|history| history.body.contains_key(&id));
            open.replace_saved_entry(notice)?;
            if reload {
                let page = saved_timeline::summary_page(&store, &self.records.session_id, &BlockId(id.clone()))?;
                open.install_summary_page(&id, Vec::new(), page)?;
            }
            changed = true;
        }
        let edits = self.records.document_change(changed);
        Ok(self.render(edits))
    }

    /// Apply a committed standalone compaction and update live status.
    pub(crate) fn update_compaction(
        &mut self,
        row_id: i64,
        display_at_ms: i64,
        compaction: &crate::session::provider::Compaction,
        status: SessionPhase,
        status_thoughts: bool,
    ) -> Result<TimelineChange> {
        self.history_revision += 1;
        let changed = match self.open.as_mut() {
            Some(open) => open.update_compaction(row_id, display_at_ms, compaction)?,
            None => false,
        };
        let mut edits =
            self.records
                .update_live_with_questions(None, status, status_thoughts, None)?;
        if edits.change.is_empty() {
            edits = self.records.document_change(changed);
        }
        Ok(self.render(edits))
    }

    /// Apply committed task notice changes to their displayed settled exchanges.
    pub(crate) fn refresh_settled_task_notice_exchanges(
        &mut self,
        store: &HistoryStore,
        exchange_ids: &[String],
    ) -> Result<TimelineChange> {
        let mut live_notices = Vec::new();
        let saved_changed = store.read_snapshot(|| {
            let mut saved = Vec::new();
            for id in exchange_ids {
                let shown_from_history = self.open.as_ref().is_some_and(|open| {
                    open.failure().is_none()
                        && open
                            .scoped_saved_history()
                            .is_some_and(|history| history.contains(id))
                });
                if shown_from_history && store.has_exchange_summary(&self.records.session_id, id)? {
                    saved.push(id.as_str());
                } else if self.exchange(id).is_some_and(Exchange::is_finished) {
                    live_notices.push((
                        id.as_str(),
                        crate::history::plan::settled_task_notices(&store, &self.records.session_id, id)?,
                    ));
                }
            }
            self.reload_saved_rows(store, saved)
        })?;
        let edits = self
            .records
            .refresh_settled_task_notices(live_notices, saved_changed)?;
        Ok(self.render(edits))
    }

    /// A new or removed heading needs a splice. A further edit can refresh just that heading.
    pub(crate) fn refresh_edits(
        &mut self,
        exchange_id: &str,
        revision: usize,
        edits: &Arc<forge_exchange::change::replay::Edits>,
    ) -> Result<Option<TimelineChange>> {
        let Some((patch, plan_changed)) = self.records.edit_patch(exchange_id, revision, edits)
        else {
            return Ok(None);
        };
        if !plan_changed
            && let Some(open) = self.open.as_mut()
            && open.selected_child.is_none()
            && open.failure().is_none()
            && refresh_edits(
                open,
                &self.records.view(self.heading_display, self.clock.now_ms()),
                patch.base_revision,
                exchange_id,
                edits,
            )?
        {
            return Ok(Some(patch.change));
        }
        Ok(Some(self.render(patch)))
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
        let edits = self.records.refresh_exchange(id, Some(phase));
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
            ExchangeChange::Terminal(terminal) => timeline.update_terminal_turn(
                &source.id,
                &terminal,
                status.context("missing turn status")?,
            ),
            ExchangeChange::Read { turn, source_start } => {
                crate::error::ensure!(source.has_turn(&turn), "read lost its original turn");
                timeline.append_activity_rows(
                    source,
                    source_start,
                    status.context("missing activity status")?,
                )
            }
            ExchangeChange::AgentInteraction { source_start } => timeline.append_activity_rows(
                source,
                source_start,
                status.context("missing activity status")?,
            ),
            ExchangeChange::Message(message) if message.inputs_changed() => timeline
                .update_root_native_input(
                    source,
                    &message,
                    status.context("missing input status")?,
                ),
            ExchangeChange::Message(message) => timeline.update_message(source, message),
            ExchangeChange::Tool(edit) => timeline.update_tool(source, edit)?,
        };
        Ok(edits.map(|edits| self.render(edits)))
    }

    /// Insert an addressed, committed root opening into chronological transcript order.
    pub(crate) fn admit_root_exchange(
        &mut self,
        exchange: Arc<Exchange>,
        status: &SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelineChange>> {
        self.empty_history = None;
        let edits = live_exchange::admit_root_exchange(
            &mut self.records,
            exchange,
            status,
            status_thoughts,
        );
        Ok(edits.map(|edits| self.render(edits)))
    }

    /// Install a committed resume or steering transfer on the exact waiting record it changed.
    pub(crate) fn append_turn_input(
        &mut self,
        previous: &Arc<Exchange>,
        source: &Arc<Exchange>,
        restarted: Vec<String>,
        status: &SessionPhase,
    ) -> Result<Option<TimelineChange>> {
        let edits = live_exchange::append_turn_input(
            &mut self.records,
            previous,
            source,
            restarted,
            status,
        )?;
        Ok(edits.map(|edits| self.render(edits)))
    }

    /// The receipt's placement belongs to the exact exchange used to record it.
    pub(crate) fn can_append_input(&self, source: &Exchange) -> bool {
        self.records.status().is_some()
            && self
                .exchange(&source.id)
                .is_some_and(|entry| std::ptr::eq(source, entry))
            && source.state() == ExchangeState::Running
            && source.collection.is_none()
            && !source.cancellation_requested
            && !source.awaiting_input()
            && source.node_list.len() == source.source_node_count()
    }

    /// Publish the input already installed in the shared exchange.
    pub(crate) fn append_input(
        &mut self,
        exchange_id: &str,
        input: &ExchangeInput,
        transcript_changed: bool,
        status: &SessionPhase,
    ) -> Result<TimelineChange> {
        let edits = live_exchange::append_input(
            &mut self.records,
            exchange_id,
            input,
            transcript_changed,
            status,
        )?;
        Ok(self.render(edits))
    }

    /// Swap in a committed plan change when the timeline still holds its exact starting point.
    pub(in crate::session) fn replace_plan_rows(
        &mut self,
        previous: &Arc<Exchange>,
        source: &Arc<Exchange>,
        status: &SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelineChange>> {
        let edits = live_exchange::replace_plan_rows(
            &mut self.records,
            previous,
            source,
            status,
            status_thoughts,
        );
        Ok(edits.map(|edits| self.render(edits)))
    }

    /// Update the status and any rows affected by a live approval decision.
    pub(crate) fn update_approval(
        &mut self,
        exchange: &Exchange,
        event: &PermissionApprovalEvent,
        activity_changed: bool,
        status: &SessionPhase,
    ) -> Result<Option<TimelineChange>> {
        let edits = live_exchange::update_approval(
            &mut self.records,
            exchange,
            event,
            activity_changed,
            status,
        );
        Ok(edits.map(|edits| self.render(edits)))
    }

    /// Update the clock and question rows after the active waits changed.
    pub(crate) fn update_question_wait(
        &mut self,
        exchange: &Exchange,
        rows_changed: bool,
        status: &SessionPhase,
    ) -> Result<Option<TimelineChange>> {
        let edits = live_exchange::update_question_wait(
            &mut self.records,
            exchange,
            rows_changed,
            status,
        );
        Ok(edits.map(|edits| self.render(edits)))
    }

    /// Publish a durable compaction row while preserving the current request status.
    pub(crate) fn update_retained_exchange_compaction(
        &mut self,
        status_root: (&str, ExchangeState),
        edit: &RetainedCompaction,
        settled_phase: Option<SessionPhase>,
        status_thoughts: bool,
    ) -> Result<Option<TimelineChange>> {
        let edits = live_exchange::update_retained_exchange_compaction(
            &mut self.records,
            status_root,
            edit,
            settled_phase,
            status_thoughts,
        );
        Ok(edits.map(|edits| self.render(edits)))
    }

    /// Publish the clock and stop labels already applied to the shared exchange.
    pub(crate) fn update_exchange_pause(
        &mut self,
        exchange: &Exchange,
        changed: bool,
        status: SessionPhase,
        status_thoughts: bool,
    ) -> Result<TimelineChange> {
        let edits = live_exchange::update_exchange_pause(
            &mut self.records,
            exchange,
            changed,
            status,
            status_thoughts,
        )?;
        Ok(self.render(edits))
    }

    /// Copy only the paused clock and labels while the staged exchange awaits settlement.
    pub(crate) fn copy_exchange_pause(
        &mut self,
        source: &Exchange,
        previous: ExchangeClock,
        status: &SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelineChange>> {
        let edits = live_exchange::copy_exchange_pause(
            &mut self.records,
            source,
            previous,
            status,
            status_thoughts,
        );
        Ok(edits.map(|edits| self.render(edits)))
    }

    /// Publish a status computed by a caller that left the retained root exchange unchanged.
    pub(crate) fn update_root_status(
        &mut self,
        source: &Exchange,
        status: &SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelineChange>> {
        let edits = live_exchange::update_root_status(
            &mut self.records,
            source,
            status,
            status_thoughts,
        );
        Ok(edits.map(|edits| self.render(edits)))
    }

    /// Hide a saved root exchange and invalidate pages that may still include it.
    pub(crate) fn hide_exchange(
        &mut self,
        exchange: &Exchange,
        status: SessionPhase,
        status_thoughts: bool,
    ) -> Result<TimelineChange> {
        let (edits, missing) = live_exchange::hide_exchange(
            &mut self.records,
            exchange,
            status,
            status_thoughts,
        )?;
        if missing {
            // A saved page can include the opening before it reaches the live list.
            self.history_revision += 1;
        }
        Ok(self.render(edits))
    }

    /// Toggles the current status preview while retaining streamed messages and phase state.
    pub(crate) fn set_status_thoughts(&mut self, enabled: bool) -> Result<TimelineChange> {
        let edits = live_exchange::set_status_thoughts(&mut self.records, enabled);
        Ok(self.render(edits))
    }

    /// Publish a committed question change without replacing its exchange or session status.
    pub(crate) fn update_question_rows(
        &mut self,
        exchange_id: &str,
        questions: QuestionRows,
    ) -> Result<()> {
        let edits = live_exchange::update_question_rows(&mut self.records, exchange_id, questions)?;
        if let Some(edits) = edits {
            self.render(edits);
        }
        Ok(())
    }

    /// Publish admission queue changes without adding a check result to history.
    pub(crate) fn update_check_queue(
        &mut self,
        activity: Option<CheckStatus>,
    ) -> Result<TimelineChange> {
        let edits = live_exchange::update_check_queue(&mut self.records, activity);
        Ok(self.render(edits))
    }

    pub(crate) fn lock(timeline_lock: &Mutex<Self>) -> Result<MutexGuard<'_, Self>> {
        timeline_lock
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session timeline lock poisoned"))
    }

    /// Skip lineage lookup after startup validates that this conversation has no parent.
    pub(crate) fn mark_root_history(&mut self) {
        self.known_root_history = true;
    }

    /// A newly created session has no saved predecessors.
    pub(crate) fn stage_empty_history(&mut self, root: std::path::PathBuf) {
        self.empty_history = Some(root);
    }

    /// Supply the lineage that saved reads use until the fork commits its own row.
    pub(crate) fn stage_fork_lineage(&mut self, lineage: forge_history::fork_lineage::ForkLineage) {
        self.provisional_fork_lineage = Some(lineage);
    }

    pub(crate) fn commit_fork_lineage(&mut self) {
        self.provisional_fork_lineage = None;
    }

    /// Load saved rows outside the lock. Retain it through input reconciliation and installation.
    pub(crate) fn lock_for_open<'a>(
        timeline_lock: &'a Mutex<Self>,
        root: &std::path::Path,
        width: &WidthProfile,
    ) -> Result<(MutexGuard<'a, Self>, Option<LoadedWindow>)> {
        let mut timeline = Self::lock(timeline_lock)?;
        // A separate open can follow committed work since the initial attachment.
        timeline.empty_history = None;
        let mut loaded = None;
        while let Some(window) = timeline.history_to_load(width, None, loaded.as_ref()) {
            drop(timeline);
            loaded = Some({
                let reader = crate::history::ReadStore::current(root)?;
                window.read(&reader)?
            });
            timeline = Self::lock(timeline_lock)?;
        }
        Ok((timeline, loaded))
    }

    /// Prepend the next page if this view still needs the same cursor.
    pub(crate) fn lock_for_older<'a>(
        timeline_lock: &'a Mutex<Self>,
        document: &DocumentId,
    ) -> Result<MutexGuard<'a, Self>> {
        let mut timeline = Self::lock(timeline_lock)?;
        timeline.flush_document()?;
        pages::load_older(timeline_lock, timeline, document)
    }

    /// Open the local collapsed transcript when the supplied store owns saved history.
    #[cfg(test)]
    pub(crate) fn open_with_history(
        &mut self,
        store: &HistoryStore,
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
    ) -> Result<OpenedTranscript> {
        // A separate document request can follow arbitrary committed work.
        self.empty_history = None;
        self.open_attachment_window(store, document, view, width, None)
    }

    /// Attach the newest bounded saved window, preserving its older-page cursor.
    #[cfg(test)]
    pub(crate) fn open_attachment_window(
        &mut self,
        store: &HistoryStore,
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
        viewport_rows: Option<usize>,
    ) -> Result<OpenedTranscript> {
        let prepared = self
            .history_to_load(&width, viewport_rows, None)
            .map(|capture| capture.read(store))
            .transpose()?;
        self.open_prepared_attachment(document, view, width, viewport_rows, prepared)
    }

    /// Capture a cold history read only when no open or empty transcript can satisfy the attachment.
    pub(crate) fn history_to_load(
        &self,
        width: &WidthProfile,
        viewport_rows: Option<usize>,
        prepared: Option<&LoadedWindow>,
    ) -> Option<SavedWindow> {
        if self.open.is_some() || self.empty_history.is_some() {
            return None;
        }
        let window = SavedWindow::capture(self, width, viewport_rows, None);
        prepared
            .is_none_or(|loaded| window != loaded.window)
            .then_some(window)
    }

    pub(crate) fn open_prepared_attachment(
        &mut self,
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
        viewport_rows: Option<usize>,
        prepared: Option<LoadedWindow>,
    ) -> Result<OpenedTranscript> {
        ensure!(
            self.history_to_load(&width, viewport_rows, prepared.as_ref())
                .is_none(),
            "saved history changed during attachment"
        );
        let page_rows = viewport_rows.map(|rows| rows.max(3));
        let saved = if self.open.is_some() {
            None
        } else if let Some(root) = self.empty_history.take() {
            Some(DocumentPage {
                entries: Vec::new(),
                history_root: root,
                before: None,
            })
        } else if let Some(prepared) = prepared {
            Some(prepared.page)
        } else {
            crate::error::bail!("saved history was not prepared")
        };
        self.open_transcript(document, view, width, saved, page_rows.unwrap_or(0))
    }

    /// Apply display settings and refresh a read-only document in one saved read.
    pub(crate) fn lock_for_display<'a>(
        timeline_lock: &'a Mutex<Self>,
        enabled: HeadingDisplay,
        refresh: Option<&DocumentId>,
    ) -> Result<MutexGuard<'a, Self>> {
        let mut timeline = Self::lock(timeline_lock)?;
        if let Some(document) = refresh {
            timeline.document(document)?;
        }
        if timeline.heading_display == enabled && refresh.is_none() {
            return Ok(timeline);
        }
        if timeline
            .open
            .as_ref()
            .and_then(Transcript::scoped_saved_history)
            .is_some()
        {
            let (current, mut page) = pages::reload_history(timeline_lock, timeline, Some(enabled))?;
            timeline = current;
            if let Self {
                records,
                open: Some(open),
                ..
            } = &mut *timeline
                && open.selected_child.is_none()
            {
                exclude_live_exchanges(records, &mut page);
                open.refresh_history(page, records.recent_response_exchanges())?;
            }
        }
        if timeline.heading_display != enabled {
            let now_ms = timeline.clock.now_ms();
            let Self {
                records,
                todos,
                open,
                ..
            } = &mut *timeline;
            if let Some(open) = open {
                reflow(open, records, todos, now_ms, enabled)?;
            }
            timeline.heading_display = enabled;
        }
        Ok(timeline)
    }

    pub(crate) fn apply_request(
        timeline_lock: &std::sync::Mutex<Self>,
        request: ViewRequest,
    ) -> Result<ViewReply> {
        let mut guard = match &request {
            ViewRequest::HistoryBefore { document, .. } => {
                Self::lock_for_older(timeline_lock, document)?
            }
            _ => Self::lock(timeline_lock)?,
        };
        if !matches!(
            &request,
            ViewRequest::Sync { .. } | ViewRequest::Close { .. }
        ) {
            guard.flush_document()?;
        }
        document::apply(timeline_lock, guard, request)
    }

    pub(crate) fn action(&mut self, input: DocumentInput) -> Result<TranscriptAction> {
        Ok(self.flush_for_input(&input)?.activate(&input)?)
    }

    pub(crate) fn close(&mut self, document: &DocumentId) -> Result<()> {
        if let Some(open) = self.open.as_mut()
            && open.close_tool_output(document)?
        {
            return Ok(());
        }
        let open = Transcript::document_mut(&mut self.open, document)?;
        open.close_tool_outputs()?;
        self.open = None;
        self.records.saved_child = None;
        Ok(())
    }

    pub(crate) fn close_all(&mut self) -> Result<()> {
        if let Some(open) = &self.open {
            self.close(&open.id().clone())?;
        }
        Ok(())
    }

    pub(crate) fn export_tool(&mut self, document: &DocumentId) -> Result<std::path::PathBuf> {
        self.open
            .as_mut()
            .context("session presentation is not open")?
            .export_tool_output(document)
            .map_err(crate::HarnessError::from)
    }

    pub(crate) fn document(&self, document: &DocumentId) -> Result<&Transcript> {
        let open = self
            .open
            .as_ref()
            .context("session presentation is not open")?;
        ensure!(
            open.id() == document,
            "transcript document identity changed"
        );
        Ok(open)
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

    /// Update just the selected child for text or tool appends. Other changes can affect
    /// both the parent's child list and its live status.
    fn child_edits(
        &mut self,
        history_key: &ChildHistoryKey,
        change: Option<&crate::session::ExchangeChange>,
    ) -> Result<EntryEdits> {
        let record = self
            .records
            .live_children
            .get(history_key)
            .context("native child record missing")?;
        let viewing_child = self
            .open
            .as_ref()
            .is_some_and(|open| open.shows_child(&record.parent_scope().exchange_id, history_key));
        let record = Arc::clone(record);
        if let Some(change) = change
            && let Some(exchange) = record.streaming_exchange(change)
        {
            let edits = self.records.document_change(viewing_child);
            if let Some(open) = self
                .open
                .as_mut()
                .filter(|open| viewing_child && open.failure().is_none())
            {
                let timeline = self.records.view(self.heading_display, self.clock.now_ms());
                if let Err(error) =
                    open.update_child(&timeline, edits.base_revision, exchange, change)
                {
                    open.invalidate(format!("{error:#}"));
                }
            }
            return Ok(edits);
        }
        let redraw =
            viewing_child && !matches!(change, Some(crate::session::ExchangeChange::Unchanged));
        let edits = self.records.update_child_summary(history_key, redraw)?;
        if edits.change.is_empty() {
            return Ok(edits);
        }
        if !viewing_child {
            self.apply_edits(&edits, &HashSet::new());
        } else if let Some(open) = self.open.as_mut().filter(|open| open.failure().is_none())
            && let Err(error) = reflow(
                open,
                &self.records,
                &self.todos,
                self.clock.now_ms(),
                self.heading_display,
            )
        {
            open.invalidate(format!("{error:#}"));
        }
        Ok(edits)
    }

    fn retire_saved_task_notices(&mut self, retired: Arc<BTreeSet<i64>>) -> Result<bool> {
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
        if let Some(open) = self
            .open
            .as_mut()
            .filter(|open| open.scoped_saved_history().is_some() && open.failure().is_none())
        {
            for id in newly_retired {
                changed |= open.remove_saved_entry(&format!("notice:{id}"))?;
            }
        }
        self.retired_task_notices = retired;
        Ok(changed)
    }

    /// Reload saved exchanges in the open transcript and report whether any row changed.
    fn reload_saved_rows<'id>(
        &mut self,
        store: &HistoryStore,
        ids: impl IntoIterator<Item = &'id str>,
    ) -> Result<bool> {
        self.history_revision += 1;
        let Some(open) = self
            .open
            .as_mut()
            .filter(|open| open.selected_child.is_none() && open.failure().is_none())
        else {
            return Ok(false);
        };
        let mut changed = false;
        for id in ids {
            changed |= refresh_saved_exchange(
                open,
                store,
                &self.check_runs,
                &self.records.session_id,
                id,
                self.heading_display,
            )?;
        }
        Ok(changed)
    }

    fn settled_live_id(&self, exchange: &Exchange) -> Option<String> {
        (exchange.is_finished() && self.owns_live_exchange(&exchange.id))
            .then(|| exchange.id.clone())
    }

    fn keep_expanded_rows(&mut self, settled: Option<&str>) {
        let (Some(id), Some(open)) = (settled, self.open.as_mut()) else {
            return;
        };
        if open.history.is_some() && open.selected_child.is_none() && open.failure().is_none() {
            let folds = open.sections.expanded_folds(id);
            open.sections.keep_expansions(&folds);
        }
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
        let unsettled = open
            .needs_response_window(&timeline, &edits.operation)
            .then(|| recent_response_window(open, &self.records));
        let applied = if open.selected_child.is_some() {
            if edits
                .operation
                .iter()
                .any(TimelineOperation::changes_membership)
            {
                reflow(
                    open,
                    &self.records,
                    &self.todos,
                    now_ms,
                    self.heading_display,
                )
            } else {
                // Root edits advance the source revision without touching the selected child.
                open.update(
                    &timeline,
                    edits.base_revision,
                    std::iter::empty(),
                    unsettled.as_deref(),
                )
                .map_err(Into::into)
            }
        } else {
            let operations = edits.operation.iter().filter(|operation| {
                !matches!(operation, TimelineOperation::Remove { id, .. } if settled.contains(id))
            });
            open.status_refresh_pending |= edits.change.status.is_some();
            open.update(
                &timeline,
                edits.base_revision,
                operations,
                unsettled.as_deref(),
            )
            .map_err(Into::into)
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

    fn lock_document<'a>(
        timeline_lock: &'a Mutex<Self>,
        lifetime: &Arc<tokio::sync::Mutex<()>>,
    ) -> Result<MutexGuard<'a, Self>> {
        let timeline = Self::lock(timeline_lock)?;
        ensure!(
            Arc::ptr_eq(lifetime, &timeline.document_lifetime) && timeline.open.is_some(),
            "transcript document lifetime changed"
        );
        Ok(timeline)
    }

    fn open_transcript(
        &mut self,
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
        saved: Option<DocumentPage>,
        history_page_rows: usize,
    ) -> Result<OpenedTranscript> {
        self.flush_document()?;
        let now_ms = self.clock.now_ms();
        document.validate()?;
        if let Some(open) = self.open.as_mut() {
            ensure!(
                open.id() == &document,
                "session presentation is already owned by another document lifetime"
            );
            if open.open_view(view, width)? {
                reflow(
                    open,
                    &self.records,
                    &self.todos,
                    now_ms,
                    self.heading_display,
                )?;
                flush_open_document(open, &self.records, now_ms, self.heading_display)?;
            }
            return document::opened(
                open,
                &self.records,
                self.steering_availability.as_ref(),
                false,
            );
        }

        let mut page = saved;
        if let Some(page) = &mut page {
            exclude_live_exchanges(&self.records, page);
        }
        let timeline = self.records.view(self.heading_display, now_ms);
        let mut open = Transcript::open(
            document,
            view,
            width,
            &timeline,
            page,
            self.records.recent_response_exchanges(),
        )?;
        if let Some(history) = &mut open.history {
            history.page_rows = history_page_rows;
        }
        open.status.set_todos(&self.todos)?;
        open.status_refresh_pending = true;
        let now = Instant::now().into_std();
        if let Some(pending) = self.pending_input.take() {
            open.replace_pending_inputs(&timeline, now, Some(pending))?;
        } else {
            open.refresh_pending_inputs(&timeline, now)?;
        }
        flush_open_document(&mut open, &self.records, now_ms, self.heading_display)?;
        let reply = document::opened(
            &mut open,
            &self.records,
            self.steering_availability.as_ref(),
            true,
        )?;
        self.document_lifetime = Arc::default();
        self.open = Some(open);
        Ok(reply)
    }

    fn validate_input(&mut self, input: &DocumentInput) -> Result<&mut Transcript> {
        let open = self.flush_for_input(input)?;
        open.validate_input(input)?;
        Ok(open)
    }

    fn flush_for_input(&mut self, input: &DocumentInput) -> Result<&mut Transcript> {
        self.flush_document()?;
        input.validate()?;
        self.open
            .as_mut()
            .context("session presentation is not open")
    }
}

struct SteeringAvailability {
    exchange: forge_provider_api::ExchangeId,
    candidates: Vec<crate::session::command::InputId>,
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
}

#[cfg(test)]
mod tests;
