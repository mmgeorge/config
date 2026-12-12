use std::collections::{HashMap, HashSet, VecDeque};
use std::path::PathBuf;
use std::sync::Arc;

use anyhow::{Context, Result, ensure};
use forge_buffer::identity::{
    BlockId, DocumentId, DocumentRevision, FoldId, InputSequence, TargetId, ViewId,
};
use forge_buffer::input::DocumentInput;
use forge_buffer::patch::{BufferPatch, BufferSnapshot};
use forge_buffer::width::WidthProfile;
use serde::{Deserialize, Serialize};

use crate::exchange::{ConversationSection, Exchange};
use crate::session::state_machine::SessionPhase;
use crate::storage::{
    DocumentBodyPage, DocumentPage, DocumentTextBody, DocumentTextRole, SqliteStore,
    render_resident_compaction,
};
use crate::timeline::{
    TimelineEntry,
    stream::{TimelineOperation, TimelinePatch, TimelineStream},
};

use super::document::{TranscriptChange, TranscriptDocument, TranscriptEntry};
use super::output::OutputDocument;
use super::projection::{
    HeadingDisplay, ProjectedEntry, ProjectionOptions, ProjectionSource, ResponseTail, TranscriptAction,
    project_with_options,
};

const MAX_PENDING_BYTES: usize = 2 * 1024 * 1024;
/// Elapsed labels show whole seconds, so a faster refresh would publish identical text.
/// Elapsed labels show whole seconds, so no label waits longer than this for its next value.
const ACTIVITY_LABEL_INTERVAL_MS: i64 = 1_000;

pub(crate) mod diff_view;
mod staging;
mod streaming;

pub struct SessionPresentation {
    session_id: String,
    timeline: TimelineStream,
    retracted_exchange: Option<Box<Exchange>>,
    open: Option<OpenPresentation>,
    check_runs: crate::checks::ResidentCheckRuns,
    batch_section_refresh: bool,
    pending_input: Option<staging::PendingInputRows>,
    steering_availability: Option<SteeringAvailability>,
    heading_display: HeadingDisplay,
    /// Supplies one presentation time to elapsed labels and the activity refresh cadence.
    clock: Arc<dyn crate::broker::Clock>,
    /// The instant at which a running elapsed label next shows a new value, measured at each
    /// synchronization; `None` while no label clock runs.
    activity_due_ms: Option<i64>,
}

struct SteeringAvailability {
    exchange: forge_provider_api::ExchangeId,
    pending: bool,
}

/// Rendered status rows tagged with their resident exchange.
#[derive(Serialize)]
pub(crate) struct InlineThreadStatus {
    exchange_id: String,
    block: forge_buffer::block::BufferBlock,
}

struct OpenPresentation {
    diff: diff_view::TimelineDiffStore,
    status: super::status::StatusDocument,
    display: super::identity::DisplayRegistry,
    unsettled_exchange: Vec<String>,
    syntax_done: HashSet<TargetId>,
    /// Targets captured for analysis whose highlight has not been applied yet.
    syntax_in_flight: HashSet<TargetId>,
    /// One worker per open document, independent of the number of editor syncs.
    syntax_worker: std::sync::Weak<()>,
    excerpts: super::source_excerpt::ExcerptCache,
    syntax: HashMap<TargetId, super::syntax::MarkdownSyntax>,
    agent_scope: Option<String>,
    saved_agent_scope: bool,
    last_width: WidthProfile,
    transcript: TranscriptDocument,
    sections: super::sections::SectionProjection,
    transcript_id: DocumentId,
    history: Option<IndexedHistory>,
    submission_sequence: u64,
    pending_submission: Option<u64>,
    accepted_submission: Option<u64>,
    staging: staging::Staging,
    selection_sequence: u64,
    entry: HashMap<String, EntryPresentation>,
    action: HashMap<TargetId, TranscriptAction>,
    output: HashMap<DocumentId, OutputDocument>,
    pending: VecDeque<(BufferPatch, usize)>,
    pending_bytes: usize,
    check_runs: crate::checks::ResidentCheckRuns,
    batch_section_refresh: bool,
    section_refresh_pending: bool,
    status_refresh_pending: bool,
    input: HashMap<ViewId, InputSequence>,
    failure: Option<String>,
}

struct IndexedHistory {
    root: PathBuf,
    /// Saved owners present in the canonical document, whose entry order lives in the document.
    entries: HashSet<String>,
    /// Explicit fold choices needed to load a saved entry's current detail scopes.
    expanded: HashMap<String, HashSet<FoldId>>,
    body: HashMap<String, IndexedBodyPrefix>,
    text_body: HashMap<BlockId, DocumentTextBody>,
}

struct IndexedBodyPrefix {
    bytes: Vec<u8>,
    next_offset: Option<usize>,
}

struct EntryPresentation {
    streams: HashMap<BlockId, forge_buffer::markdown::stream::MarkdownStream>,
    order: Option<crate::timeline::order::DisplayOrder>,
    prompt: Vec<forge_buffer::identity::BlockId>,
    response: Vec<forge_buffer::identity::BlockId>,
    response_exchange: Option<bool>,
    response_tail: Option<ResponseTail>,
    checklist_tail: Option<super::projection::ChecklistTail>,
    activity_tail: Option<super::projection::ActivityTail>,
    target: HashSet<TargetId>,
    syntax: HashSet<TargetId>,
    tool: Vec<super::identity::DisplayId>,
    activity: super::projection::ActivityHeadings,
    message_tail: HashMap<forge_buffer::identity::BlockId, super::message::MessageTail>,
}

#[derive(Serialize)]
pub struct PresentationOpen {
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub can_interrupt_steering: bool,
    /// Throughput for the newest exchange on this timeline, independent of heading verbosity.
    pub exchange_speed: Option<String>,
    pub diff_view: forge_diff::view::DiffViewOptions,
    pub status: BufferSnapshot,
    pub syntax_pending: bool,
    pub transcript: BufferSnapshot,
    pub startup_timing: std::collections::BTreeMap<&'static str, f64>,
    /// Milliseconds until a running elapsed label changes, as in `PresentationSync`.
    pub activity_due_in_ms: Option<u64>,
}

/// Borrow a contiguous set of retained patches until the sync handler serializes it.
#[derive(Serialize)]
pub struct PresentationSync<'presentation> {
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub can_interrupt_steering: bool,
    /// Current exchange throughput, absent until the provider reports complete timing.
    pub exchange_speed: Option<String>,
    pub diff_view: forge_diff::view::DiffViewOptions,
    pub status: BufferSnapshot,
    pub syntax_pending: bool,
    pub patch: Vec<&'presentation BufferPatch>,
    pub snapshot: Option<BufferSnapshot>,
    /// Milliseconds until a running elapsed label changes, absent while no clock runs. The
    /// editor synchronizes again after this delay, so a silent turn still counts every second.
    pub activity_due_in_ms: Option<u64>,
}

#[derive(Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case")]
pub enum PresentationRequest {
    DiffInput {
        input: DocumentInput,
    },
    StatusAction {
        document: DocumentId,
        status: DocumentId,
        revision: DocumentRevision,
        view: ViewId,
        sequence: InputSequence,
        target: TargetId,
    },
    Node {
        #[serde(flatten)]
        request: super::nodes::NodeRequest,
    },
    BackgroundTerminals,
    Recap {
        model: String,
    },
    SessionName {
        model: String,
    },
    TerminateTerminal {
        id: String,
    },
    Highlight {
        document: DocumentId,
    },
    PlanOpen {
        #[serde(default)]
        expanded_files: std::collections::BTreeSet<String>,
        document: DocumentId,
        view: ViewId,
        plan_id: String,
        digest: String,
        revision: Option<u32>,
        width: WidthProfile,
        saved_source_digest: Option<String>,
        focused_annotation: Option<String>,
    },
    PlanAction {
        input: DocumentInput,
        /// Visible change blocks captured by a Visual viewed-state command.
        #[serde(default, skip_serializing_if = "Option::is_none")]
        selected_blocks: Option<Vec<forge_buffer::identity::BlockId>>,
    },
    PlanBody {
        document: DocumentId,
        saved_source_digest: String,
        file: String,
    },
    /// Complete an on-demand project-LSP lookup against the originating review action.
    PlanDefinition {
        input: DocumentInput,
        source: crate::plan::WorkspaceDefinition,
        target: crate::plan::DefinitionLocation,
    },
    PlanSaveAnnotations {
        document: DocumentId,
        saved_source_digest: String,
        annotation: Vec<crate::plan::ReviewAnnotation>,
    },
    PlanView {
        document: DocumentId,
        view: ViewId,
        width: Option<WidthProfile>,
    },
    PlanClose {
        document: DocumentId,
    },
    Open {
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
    },
    Sync {
        document: DocumentId,
        revision: DocumentRevision,
    },
    Snapshot {
        document: DocumentId,
    },
    Input {
        input: DocumentInput,
    },
    NavigatePrompt {
        input: DocumentInput,
        previous: bool,
    },
    SelectAgent {
        document: DocumentId,
        sequence: u64,
        run_id: Option<String>,
        #[serde(default)]
        exchange_id: Option<String>,
    },
    Close {
        document: DocumentId,
    },
    Resize {
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
    },
    CloseView {
        document: DocumentId,
        view: ViewId,
    },
    OpenView {
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
    },
    ToolOpen {
        input: DocumentInput,
        document: DocumentId,
    },
    ToolDemand {
        document: DocumentId,
        revision: DocumentRevision,
    },
    ToolExport {
        document: DocumentId,
    },
}

impl OpenPresentation {
    fn saved_agent_session(&self) -> Option<&str> {
        self.agent_scope
            .as_deref()
            .filter(|_| self.saved_agent_scope)
    }

    fn scoped_saved_history(&self) -> Option<&IndexedHistory> {
        self.history
            .as_ref()
            .filter(|_| self.agent_scope.is_none() || self.saved_agent_scope)
    }

    fn materialize_indexed_fold(
        &mut self,
        session_id: &str,
        node: &str,
        expanded: bool,
        heading_display: HeadingDisplay,
    ) -> Result<bool> {
        use forge_buffer::node::NodeKind;

        if self.agent_scope.is_some() && !self.saved_agent_scope {
            return Ok(false);
        }
        let indexed_session = self.saved_agent_session().unwrap_or(session_id).to_owned();
        let Some(owner) = self.sections.entry_owner(node) else {
            return Ok(false);
        };
        let fold_kind = self.sections.nodes.kind(node);
        if !matches!(
            fold_kind,
            Some(NodeKind::Exchange | NodeKind::Thought | NodeKind::ToolGroup)
        ) && !(fold_kind == Some(NodeKind::Group)
            && (node.strip_suffix(":agents") == Some(owner)
                || node.ends_with(":results:checks")
                || node.ends_with(":provider-checklist")
                || node
                    .strip_prefix(owner)
                    .is_some_and(|suffix| suffix.starts_with(":question-set:"))
                || (owner.parse::<i64>().is_ok() && node.starts_with("notice:"))
                || node.ends_with(":request")))
        {
            return Ok(false);
        }
        let Some(history) = self
            .history
            .as_mut()
            .filter(|history| history.entries.contains(owner))
        else {
            return Ok(false);
        };
        let owner = owner.to_owned();
        let fold = FoldId(node.to_owned());
        let mut choices = history.expanded.get(&owner).cloned().unwrap_or_default();
        let changed = if expanded {
            choices.insert(fold)
        } else {
            choices.remove(&fold)
        };
        if !changed {
            return Ok(false);
        }
        let store = crate::storage::HistoryReader::current(&history.root)?;
        let width = self.transcript.views.profile().unwrap_or(&self.last_width);
        let Some(mut projected) = store.indexed_transcript_expansion_with_checks(
            &indexed_session,
            &owner,
            width,
            &choices,
            heading_display,
            Some(&self.check_runs),
        )?
        else {
            return Ok(false);
        };
        if !self.unsettled_exchange.contains(&owner) {
            settle_responses(&mut projected);
        }
        self.replace_indexed_entry(projected)?;
        let history = self.history.as_mut().expect("indexed history is open");
        if choices.is_empty() {
            history.expanded.remove(&owner);
        } else {
            history.expanded.insert(owner, choices);
        }
        Ok(true)
    }

    fn replace_indexed_entry(&mut self, mut projected: ProjectedEntry) -> Result<()> {
        let id = projected.entry.id.clone();
        let replaces = self.transcript.entry_position(&id).is_some();
        let history = self
            .history
            .as_ref()
            .context("indexed history is not open")?;
        let settling = replaces && !history.entries.contains(&id);
        let mut previous_blocks = Vec::new();
        let mut unloaded_nodes = HashSet::new();
        if replaces {
            for block in self.transcript.source_entry(&id)?.block {
                previous_blocks.push(block.id.clone());
                if let Some(node) = &block.metadata.node {
                    unloaded_nodes.insert(node.id.clone());
                }
                unloaded_nodes.extend(block.metadata.fold.iter().map(|fold| fold.id.clone()));
            }
        }
        let width = self.transcript.views.profile().unwrap_or(&self.last_width);
        record_indexed_suggestions(
            &mut self.excerpts,
            &projected.text_body,
            &projected.entry.block,
        );
        for block in &mut projected.entry.block {
            let Some(body) = projected.text_body.get_mut(&block.id) else {
                continue;
            };
            let retained = history
                .text_body
                .get(&block.id)
                .is_some_and(|previous| body.retain_prefix(previous));
            if !retained
                && !matches!(
                    body.role,
                    DocumentTextRole::Response | DocumentTextRole::Commentary
                )
            {
                continue;
            }
            let rendered = project_indexed_text(block, body, width, &self.excerpts)?;
            for target in &block.metadata.target {
                projected.action.remove(&target.id);
            }
            projected
                .syntax
                .remove(&TargetId(format!("{}:markdown-syntax", block.id.0)));
            projected.action.extend(rendered.action);
            projected.syntax.extend(rendered.syntax);
            *block = rendered.block;
        }
        self.diff.overlay(&self.transcript, &mut projected)?;
        let mut retained_syntax = HashSet::new();
        for block in &mut projected.entry.block {
            let target = TargetId(format!("{}:markdown-syntax", block.id.0));
            if let Some(syntax) = projected.syntax.get(&target)
                && self.syntax.get(&target) == Some(syntax)
                && let Some(previous) = self.transcript.document.block(&block.id)
                && previous.text == block.text
                && previous
                    .metadata
                    .visible_decoration
                    .starts_with(&block.metadata.visible_decoration)
            {
                block.metadata.visible_decoration = previous.metadata.visible_decoration.clone();
                retained_syntax.insert(target);
            }
        }
        for block in &projected.entry.block {
            if let Some(node) = &block.metadata.node {
                unloaded_nodes.remove(&node.id);
            }
            for fold in &block.metadata.fold {
                unloaded_nodes.remove(&fold.id);
            }
        }
        self.staging
            .retain_summary_inputs(&id, &projected.entry.block);
        let entry = entry_presentation(&mut projected);
        if !replaces {
            let index = self.transcript.insertion_index(|existing| {
                self.entry.get(existing).and_then(|entry| entry.order)
                    .is_some_and(|order| Some(order) <= entry.order)
            });
            self.transcript.insert_history(index, vec![projected.entry])?;
        } else {
            self.transcript.replace_entries(vec![projected.entry])?;
        }
        for node in unloaded_nodes {
            if settling {
                self.sections.nodes.retire(&node.0);
            } else {
                self.sections.nodes.release_source(&node.0);
            }
        }
        if let Some(previous) = self.entry.insert(id.clone(), entry) {
            for target in previous.target {
                if !projected.action.contains_key(&target) {
                    self.diff.root.remove(&target);
                }
                self.action.remove(&target);
                if !retained_syntax.contains(&target) {
                    self.syntax_done.remove(&target);
                    self.syntax_in_flight.remove(&target);
                }
            }
            for target in previous.syntax {
                self.syntax.remove(&target);
                if !retained_syntax.contains(&target) {
                    self.syntax_done.remove(&target);
                    self.syntax_in_flight.remove(&target);
                }
            }
            for call in previous.tool {
                if let Some(mut retained) = self.sections.nodes.tool.remove(&call)
                    && let Some(tool) = projected.tool.get_mut(&call)
                    && retained.retain(tool)
                {
                    *tool = retained;
                }
            }
        }
        for tool in projected.tool.values_mut() {
            tool.own(&id);
        }
        let expanded_tools: Vec<_> = projected
            .tool
            .keys()
            .filter_map(|&call| {
                let node = format!("{call}:tool");
                (self.sections.expansion(&node) == Some(true)).then(|| {
                    let limit = self
                        .sections
                        .nodes
                        .tool_limit
                        .get(&node)
                        .copied()
                        .unwrap_or(super::tool::INITIAL_INLINE_BYTES);
                    (call, limit)
                })
            })
            .collect();
        self.action.extend(projected.action);
        self.syntax.extend(projected.syntax);
        self.excerpts.suggestion.extend(projected.suggestion);
        self.sections.nodes.tool.extend(projected.tool);
        let history = self
            .history
            .as_mut()
            .context("indexed history is not open")?;
        for block in previous_blocks {
            history.text_body.remove(&block);
            history.body.remove(&block.0);
        }
        if settling {
            self.display.retire_owner(&id);
        }
        history.entries.insert(id);
        history.text_body.extend(projected.text_body);
        for (call, limit) in expanded_tools {
            render_inline_output(self, &call, InlineOutputChange::Expansion(true), limit, 0)?;
        }
        Ok(())
    }

    fn refresh_indexed_exchange(
        &mut self,
        store: &SqliteStore,
        session_id: &str,
        id: &str,
        heading_display: HeadingDisplay,
    ) -> Result<bool> {
        let Some(history) = self.history.as_mut() else {
            return Ok(false);
        };
        let width = self.transcript.views.profile().unwrap_or(&self.last_width);
        let expanded = history
            .expanded
            .get(id)
            .cloned()
            .unwrap_or_else(|| self.sections.expanded_folds(id));
        let indexed = if expanded.is_empty() {
            store.indexed_transcript_summary_with_usage(session_id, id, width, heading_display)?
        } else {
            store.indexed_transcript_expansion_with_checks(
                session_id,
                id,
                width,
                &expanded,
                heading_display,
                Some(&self.check_runs),
            )?
        };
        let Some(mut indexed) = indexed else {
            return self.remove_indexed_entry(id);
        };
        if history.entries.contains(id)
            && !self
                .unsettled_exchange
                .iter()
                .any(|exchange| exchange == id)
        {
            settle_responses(&mut indexed);
        }
        if !expanded.is_empty() {
            history.expanded.insert(id.to_owned(), expanded);
        }
        self.replace_indexed_entry(indexed)?;
        Ok(true)
    }

    fn adopt_indexed_exchange(
        &mut self,
        store: &SqliteStore,
        exchange: &Exchange,
        heading_display: HeadingDisplay,
    ) -> Result<bool> {
        let Some(history) = self.history.as_mut() else {
            return Ok(false);
        };
        let folds = self.sections.expanded_folds(&exchange.id);
        if !folds.is_empty() {
            let mut indexed = store.indexed_transcript_fold_aliases(exchange, &folds)?;
            for (source, call) in self.display.tools(&exchange.id) {
                if folds.contains(&FoldId(format!("{call}:tool")))
                    && let Some(opening) =
                        store.indexed_tool_opening(&exchange.session_id, source)?
                {
                    let call = super::identity::DisplayId::indexed(opening);
                    indexed.insert(FoldId(format!("{call}:tool")));
                }
            }
            self.sections.keep_expansions(&indexed);
            history.expanded.insert(exchange.id.clone(), indexed);
        }
        self.refresh_indexed_exchange(store, &exchange.session_id, &exchange.id, heading_display)
    }

    fn remove_indexed_entry(&mut self, id: &str) -> Result<bool> {
        let Some(history) = self
            .history
            .as_mut()
            .filter(|history| history.entries.contains(id))
        else {
            return Ok(false);
        };
        let Some(index) = self.transcript.entry_position(id) else {
            return Ok(false);
        };
        for block in self.transcript.source_entry(id)?.block {
            history.text_body.remove(&block.id);
            history.body.remove(&block.id.0);
        }
        self.transcript.tool_layout(vec![TranscriptChange::Remove {
            index,
            id: id.to_owned(),
        }])?;
        self.staging.retire_summary_inputs(id);
        history.entries.remove(id);
        history.expanded.remove(id);
        self.sections.retire_entry(id);
        if let Some(previous) = self.entry.remove(id) {
            for target in previous.target.into_iter().chain(previous.syntax) {
                self.diff.root.remove(&target);
                self.action.remove(&target);
                self.syntax.remove(&target);
                self.syntax_done.remove(&target);
                self.syntax_in_flight.remove(&target);
            }
            for call in previous.tool {
                self.sections.nodes.tool.remove(&call);
            }
        }
        Ok(true)
    }

    fn restore_indexed_scope(
        &mut self,
        session_id: &str,
        timeline: &TimelineStream,
        heading_display: HeadingDisplay,
    ) -> Result<()> {
        let Some(history) = &mut self.history else {
            return Ok(());
        };
        let store = crate::storage::HistoryReader::current(&history.root)?;
        let width = self
            .transcript
            .views
            .profile()
            .unwrap_or(&self.last_width)
            .clone();
        let Some(mut page) =
            store.indexed_transcript_summaries_with_usage(session_id, &width, heading_display)?
        else {
            return Ok(());
        };
        exclude_live_exchanges(timeline, &mut page);
        self.install_indexed_scope(&store, session_id, page, &width, heading_display)
    }

    fn open_saved_agent_scope(
        &mut self,
        session_id: &str,
        exchange_id: &str,
        heading_display: HeadingDisplay,
    ) -> Result<()> {
        let already_selected = self.saved_agent_session() == Some(session_id)
            && self
                .history
                .as_ref()
                .is_some_and(|history| history.entries.contains(exchange_id));
        let exact_action = self.action.values().any(|action| {
            matches!(action, TranscriptAction::AgentExchange {
                session_id: child, exchange_id: exchange,
            } if child == session_id && exchange == exchange_id)
        });
        ensure!(
            already_selected || exact_action,
            "the saved child exchange is outside the transcript"
        );
        let history = self.history.as_ref().context("saved history is not open")?;
        let store = crate::storage::HistoryReader::current(&history.root)?;
        let width = self
            .transcript
            .views
            .profile()
            .unwrap_or(&self.last_width)
            .clone();
        let page = store
            .indexed_transcript_summaries_with_usage(session_id, &width, heading_display)?
            .context("saved child history is unavailable")?;
        ensure!(
            page.entries
                .iter()
                .any(|entry| entry.entry.id == exchange_id),
            "the selected child exchange is unavailable"
        );
        self.install_indexed_scope(&store, session_id, page, &width, heading_display)
    }

    fn install_indexed_scope(
        &mut self,
        store: &SqliteStore,
        session_id: &str,
        mut page: DocumentPage,
        width: &WidthProfile,
        heading_display: HeadingDisplay,
    ) -> Result<()> {
        let history = self.history.as_ref().context("saved history is not open")?;
        let expanded = history.expanded.clone();
        for projected in &mut page.entries {
            let id = &projected.entry.id;
            if let Some(folds) = expanded.get(id)
                && let Some(detail) = store.indexed_transcript_expansion_with_checks(
                    session_id,
                    id,
                    width,
                    folds,
                    heading_display,
                    Some(&self.check_runs),
                )?
            {
                *projected = detail;
            }
            if !self.unsettled_exchange.contains(&projected.entry.id) {
                settle_responses(projected);
            }
        }
        let history = self.history.as_mut().context("saved history is not open")?;
        history.entries.clear();
        history.body.clear();
        history.text_body.clear();
        for projected in page.entries {
            self.replace_indexed_entry(projected)?;
        }
        Ok(())
    }

    fn refresh_saved_history(
        &mut self,
        store: &SqliteStore,
        session_id: &str,
        timeline: &TimelineStream,
        heading_display: HeadingDisplay,
    ) -> Result<()> {
        let history = self.history.as_ref().context("saved history is not open")?;
        let width = self.transcript.views.profile().unwrap_or(&self.last_width);
        let mut entries = store.read_snapshot(|| {
            let mut page = store
                .indexed_transcript_summaries_with_usage(session_id, width, heading_display)?
                .context("saved history is unavailable")?;
            exclude_live_exchanges(timeline, &mut page);
            for entry in &mut page.entries {
                if let Some(folds) = history.expanded.get(&entry.entry.id)
                    && let Some(expanded) = store.indexed_transcript_expansion_with_checks(
                        session_id,
                        &entry.entry.id,
                        width,
                        folds,
                        heading_display,
                        Some(&self.check_runs),
                    )?
                {
                    *entry = expanded;
                }
            }
            Ok(page.entries)
        })?;

        // Apply ordered replacements before publishing the section patch.
        let current: HashSet<&str> = entries
            .iter()
            .map(|entry| entry.entry.id.as_str())
            .collect();
        let removed: Vec<_> = history
            .entries
            .iter()
            .filter(|id| !current.contains(id.as_str()))
            .cloned()
            .collect();
        for id in removed {
            self.remove_indexed_entry(&id)?;
        }
        self.unsettled_exchange =
            settle_indexed_responses(&mut entries, timeline.recent_response_exchanges(None));
        for entry in entries {
            self.replace_indexed_entry(entry)?;
        }
        retain_patches(self, Vec::new())
    }

    fn recent_response_window(&self, timeline: &TimelineStream) -> Vec<String> {
        let live = timeline.recent_response_exchanges(self.agent_scope.as_deref());
        let Some(history) = self.history.as_ref().filter(|_| self.agent_scope.is_none()) else {
            return live;
        };
        indexed_response_window(
            live,
            self.transcript.entry_ids().rev().filter_map(|id| {
                if !history.entries.contains(id) {
                    return None;
                }
                self.entry
                    .get(id)?
                    .response_exchange
                    .map(|response| (id, response))
            }),
        )
    }

    fn refresh_staging(&mut self, timeline: &TimelineStream) -> Result<()> {
        let width = self.transcript.views.profile().unwrap_or(&self.last_width);
        self.staging.refresh(timeline, width, &mut self.status)
    }

    fn tool_display(
        &self,
        entry: &str,
        exchange: &str,
        source: &crate::turn::ToolAddress,
    ) -> Option<super::identity::DisplayId> {
        self.display.tool(
            if self.agent_scope.is_some() {
                exchange
            } else {
                entry
            },
            source,
        )
    }

    fn document_mut<'presentation>(
        slot: &'presentation mut Option<Self>,
        document: &DocumentId,
    ) -> Result<&'presentation mut Self> {
        let open = slot.as_mut().context("session presentation is not open")?;
        ensure!(
            &open.transcript_id == document,
            "transcript document identity changed"
        );
        Ok(open)
    }
}
impl SessionPresentation {
    /// Apply one committed tool metadata edit to the retained timeline and open transcripts.
    pub(crate) fn update_tool_metadata(
        &mut self,
        exchange: &Exchange,
        update: &crate::exchange::ToolMetadataUpdate,
        checklist: bool,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self
            .timeline
            .update_tool_metadata(exchange, update, checklist)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    pub(crate) fn update_tool_lifecycle(
        &mut self,
        exchange: &Exchange,
        update: &crate::exchange::ToolLifecycleUpdate,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self.timeline.update_tool_lifecycle(exchange, update)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    pub(crate) fn append_tool_output(
        &mut self,
        exchange: &Exchange,
        output: crate::exchange::ToolOutputAppend,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self.timeline.append_tool_output(exchange, output)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    /// Append one attributed tool output while retaining its committed checklist state.
    pub(crate) fn append_tool_output_with_checklist(
        &mut self,
        exchange: &Exchange,
        output: crate::exchange::ToolOutputAppend,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self
            .timeline
            .append_tool_output_with_checklist(exchange, output)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    /// Apply late output while the presentation still retains its original tool.
    pub(crate) fn update_resident_tool_output(
        &mut self,
        call: crate::turn::ToolAddress,
        update: &forge_provider_api::TextUpdate,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self.timeline.update_resident_tool_output(call, update)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    pub(crate) fn update_background_tool(
        &mut self,
        exchange_id: &str,
        record: crate::exchange::CommittedBackgroundTool,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self.timeline.update_background_tool(exchange_id, record)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    /// Refresh one live tool after its addressed replacement commits.
    pub(crate) fn replace_live_tool_output(
        &mut self,
        exchange: &Exchange,
        replacement: &crate::exchange::ToolOutputReplacement,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self
            .timeline
            .replace_live_tool_output(exchange, replacement)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    /// Replace one attributed tool output while retaining its committed checklist state.
    pub(crate) fn replace_live_tool_output_with_checklist(
        &mut self,
        exchange: &Exchange,
        replacement: &crate::exchange::ToolOutputReplacement,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self
            .timeline
            .replace_live_tool_output_with_checklist(exchange, replacement)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    pub(crate) fn update_message(
        &mut self,
        exchange: &Exchange,
        update: &crate::exchange::MessageUpdate,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self.timeline.update_message(exchange, update)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    pub(crate) fn dispatch(&mut self, request: PresentationRequest) -> Result<serde_json::Value> {
        use serde_json::{json, to_value};
        if !matches!(
            &request,
            PresentationRequest::Sync { .. } | PresentationRequest::Close { .. }
        ) {
            self.flush_document()?;
        }
        let now_ms = self.clock.now_ms();
        match request {
            PresentationRequest::DiffInput { .. } => {
                anyhow::bail!("timeline diff controls require the asynchronous service owner")
            }
            PresentationRequest::StatusAction {
                document,
                status,
                revision,
                view,
                sequence,
                target,
            } => {
                let open = OpenPresentation::document_mut(&mut self.open, &document)?;
                let previous = open
                    .input
                    .get_mut(&view)
                    .context("unknown status action view")?;
                ensure!(sequence > *previous, "stale status action sequence");
                let action = open.status.action(&status, revision, &target)?;
                *previous = sequence;
                Ok(to_value(action)?)
            }
            PresentationRequest::Node { request } => {
                use super::nodes::NodeAction;
                let open = OpenPresentation::document_mut(&mut self.open, &request.document)?;
                if !open.sections.admit(
                    &request.view,
                    request.sequence,
                    &request.node,
                    request.generation,
                )? {
                    return Ok(json!({}));
                }
                let (expanded, more) = match request.action {
                    NodeAction::SetExpansion { expanded } => (expanded, false),
                    NodeAction::LoadMore => (true, true),
                    NodeAction::RetryLoading => (true, false),
                };
                ensure!(
                    (1..=8192).contains(&request.rows),
                    "node row budget exceeds layout limits"
                );
                request.width.validate()?;
                if !more {
                    open.materialize_indexed_fold(
                        &self.session_id,
                        &request.node,
                        expanded,
                        self.heading_display,
                    )?;
                }
                if !expanded {
                    render_indexed_text(open, &request.node, false)?;
                    release_indexed_summary(open, &request.node)?;
                }
                if let Some(call) = super::identity::DisplayId::from_node(&request.node)
                    && open.sections.nodes.tool.contains_key(&call)
                    && (more || open.sections.expansion(&request.node) != Some(expanded))
                {
                    let limit = if more {
                        open.sections
                            .nodes
                            .tool_limit
                            .get(&request.node)
                            .copied()
                            .unwrap_or(super::tool::INITIAL_INLINE_BYTES)
                            .saturating_add(super::tool::INITIAL_INLINE_BYTES)
                    } else {
                        super::tool::INITIAL_INLINE_BYTES
                    };
                    render_inline_output(
                        open,
                        &call,
                        InlineOutputChange::Expansion(expanded),
                        limit,
                        now_ms,
                    )?;
                }
                let source_advanced = expanded
                    && (!more || open.sections.expansion(&request.node) != Some(false))
                    && if more && (advance_suggestion(open, &request.node)?
                        || render_indexed_text(open, &request.node, true)?) {
                        true
                    } else {
                        render_indexed_summary(open, &self.session_id, &request.node, more)?
                    };
                open.sections.set_after_source_page(
                    &mut open.transcript,
                    crate::buffer::sections::SectionRequest {
                        view: request.view,
                        sequence: request.sequence,
                        id: &request.node,
                        expanded,
                        more,
                        page: Some((request.rows, request.width)),
                    },
                    source_advanced,
                )?;
                retain_patches(open, Vec::new())?;
                Ok(json!({}))
            }
            PresentationRequest::Highlight { .. } => {
                anyhow::bail!("syntax requires the asynchronous service owner")
            }
            PresentationRequest::PlanOpen { .. }
            | PresentationRequest::PlanBody { .. }
            | PresentationRequest::PlanAction { .. }
            | PresentationRequest::PlanDefinition { .. }
            | PresentationRequest::PlanSaveAnnotations { .. }
            | PresentationRequest::PlanView { .. }
            | PresentationRequest::PlanClose { .. } => {
                anyhow::bail!("plan review requires the physical storage owner")
            }
            PresentationRequest::OpenView {
                document,
                view,
                width,
            } => {
                let open = OpenPresentation::document_mut(&mut self.open, &document)?;
                if open.transcript.views.open(view.clone(), width)? {
                    reflow(
                        open,
                        &self.timeline,
                        self.timeline.revision(),
                        now_ms,
                        self.heading_display,
                    )?;
                }
                open.sections.register(view.clone());
                open.input.entry(view).or_insert(InputSequence(0));
                Ok(json!({}))
            }
            PresentationRequest::SelectAgent {
                document,
                sequence,
                run_id,
                exchange_id,
            } => {
                let open = self
                    .open
                    .as_mut()
                    .context("session presentation is not open")?;
                ensure!(
                    open.transcript_id == document,
                    "transcript document lifetime changed"
                );
                if sequence <= open.selection_sequence {
                    return Ok(json!({}));
                }
                match (run_id.as_deref(), exchange_id.as_deref()) {
                    (Some(run_id), Some(exchange_id)) => {
                        open.open_saved_agent_scope(run_id, exchange_id, self.heading_display)?;
                    }
                    (Some(run_id), None) => {
                        ensure!(!run_id.is_empty(), "invalid agent identity");
                        ensure!(
                            self.timeline.agent_exchanges(run_id).is_some(),
                            "agent history is unavailable"
                        );
                    }
                    (None, Some(_)) => {
                        anyhow::bail!("a saved child exchange requires an agent identity")
                    }
                    (None, None) if open.agent_scope.is_some() => open.restore_indexed_scope(
                        &self.session_id,
                        &self.timeline,
                        self.heading_display,
                    )?,
                    (None, None) => {}
                }
                let previous_saved =
                    std::mem::replace(&mut open.saved_agent_scope, exchange_id.is_some());
                let previous = std::mem::replace(&mut open.agent_scope, run_id);
                if let Err(failure) = reflow(
                    open,
                    &self.timeline,
                    self.timeline.revision(),
                    now_ms,
                    self.heading_display,
                ) {
                    open.agent_scope = previous;
                    open.saved_agent_scope = previous_saved;
                    return Err(failure);
                }
                open.selection_sequence = sequence;
                Ok(json!({}))
            }
            PresentationRequest::NavigatePrompt { input, previous } => {
                self.navigate_prompt(input, previous)
            }
            PresentationRequest::ToolOpen { input, document } => {
                document.validate()?;
                let TranscriptAction::Tool { call_id } = self.action(input)? else {
                    anyhow::bail!("transcript target is not a tool output");
                };
                let open = self
                    .open
                    .as_mut()
                    .context("session presentation is not open")?;
                ensure!(
                    !open.output.contains_key(&document) && document != open.transcript_id,
                    "tool document identity is already used"
                );
                let tool = open
                    .sections
                    .nodes
                    .tool
                    .get(&call_id)
                    .context("saved tool output is unavailable")?;
                let source = tool.complete_snapshot();
                let output = OutputDocument::new(document.clone(), source)?;
                let snapshot = output.snapshot();
                open.output.insert(document, output);
                Ok(
                    json!({"snapshot":snapshot,"more":true,"title":format!("Tool output {call_id}")}),
                )
            }
            PresentationRequest::ToolDemand { document, revision } => {
                let open = self
                    .open
                    .as_mut()
                    .context("session presentation is not open")?;
                let output = open
                    .output
                    .get_mut(&document)
                    .context("unknown tool output document")?;
                Ok(to_value(output.demand(revision)?)?)
            }
            PresentationRequest::ToolExport { .. } => {
                anyhow::bail!("tool export requires the initialized session service")
            }
            PresentationRequest::BackgroundTerminals
            | PresentationRequest::TerminateTerminal { .. }
            | PresentationRequest::Recap { .. }
            | PresentationRequest::SessionName { .. } => {
                anyhow::bail!("provider operation requires the provider owner")
            }
            PresentationRequest::Open {
                document,
                view,
                width,
            } => Ok(to_value(self.open(document, view, width)?)?),
            PresentationRequest::Sync { document, revision } => {
                Ok(to_value(self.sync(&document, revision)?)?)
            }
            PresentationRequest::Snapshot { document } => {
                let mut snapshot = to_value(self.snapshot(&document)?)?;
                if let Some(open) = &self.open
                    && open.transcript_id == document
                {
                    snapshot["diff_view"] = to_value(open.diff.view.committed())?;
                }
                Ok(snapshot)
            }
            PresentationRequest::Input { input } => match self.action(input)? {
                TranscriptAction::Diff { .. }
                | TranscriptAction::CheckpointDiff { .. }
                | TranscriptAction::ProviderChanges { .. }
                | TranscriptAction::IndexedPlanPatch { .. } => Ok(json!({"kind":"diff"})),
                action => Ok(to_value(action)?),
            },
            PresentationRequest::Close { document } => {
                self.close(&document)?;
                Ok(json!({"closed":true}))
            }
            PresentationRequest::Resize {
                document,
                view,
                width,
            } => {
                let open = OpenPresentation::document_mut(&mut self.open, &document)?;
                if open.transcript.views.resize(&view, width)? {
                    reflow(
                        open,
                        &self.timeline,
                        self.timeline.revision(),
                        now_ms,
                        self.heading_display,
                    )?;
                }
                Ok(json!({"updated":true}))
            }
            PresentationRequest::CloseView { document, view } => {
                let open = OpenPresentation::document_mut(&mut self.open, &document)?;
                open.input.remove(&view);
                open.sections.close(&mut open.transcript, &view);
                retain_patches(open, Vec::new())?;
                if open.transcript.views.close(&view) && open.transcript.views.profile().is_some() {
                    reflow(
                        open,
                        &self.timeline,
                        self.timeline.revision(),
                        now_ms,
                        self.heading_display,
                    )?;
                }
                Ok(json!({"closed":true}))
            }
        }
    }
    pub fn new(session_id: String) -> Self {
        Self::with_clock(session_id, Arc::new(crate::broker::SystemClock))
    }

    /// Render elapsed labels and pace activity refreshes from an injected clock.
    pub(crate) fn with_clock(session_id: String, clock: Arc<dyn crate::broker::Clock>) -> Self {
        Self {
            timeline: TimelineStream::new(session_id.clone()),
            retracted_exchange: None,
            session_id,
            open: None,
            check_runs: Default::default(),
            batch_section_refresh: false,
            pending_input: None,
            steering_availability: None,
            heading_display: HeadingDisplay::default(),
            clock,
            activity_due_ms: None,
        }
    }

    pub fn initialize(&mut self, entry: Vec<TimelineEntry>) -> Result<()> {
        self.timeline.initialize(entry)
    }

    pub fn revision(&self) -> u64 {
        self.timeline.revision()
    }

    /// Defer rendering loaded sections to the session's visual publication boundary.
    pub(crate) fn enable_document_batching(&mut self) {
        self.batch_section_refresh = true;
        if let Some(open) = &mut self.open {
            open.batch_section_refresh = true;
        }
    }

    /// Render pending section changes before publication or explicit document demand.
    pub(crate) fn flush_document(&mut self) -> Result<()> {
        let Some(open) = self.open.as_mut() else {
            return Ok(());
        };
        flush_open_document(open, &self.timeline, &self.session_id, self.clock.now_ms())
    }

    /// Check whether a document owns this presentation.
    pub(crate) fn is_open(&self) -> bool {
        self.open.is_some()
    }

    /// Get the presentation clock after validating its session owner.
    pub(crate) fn session_clock(&self, session_id: &str) -> Result<Arc<dyn crate::broker::Clock>> {
        ensure!(
            self.session_id == session_id,
            "session presentation owner changed"
        );
        Ok(Arc::clone(&self.clock))
    }

    /// Reconcile status from host input ownership, independently of the execution owner.
    pub(crate) fn replace_pending_input(
        &mut self,
        admitted: Vec<crate::exchange::command::AdmittedPrompt>,
        input: &crate::input::InputSnapshot,
        automatic_route: Option<crate::input::InputRoute>,
        steering_exchange: Option<forge_provider_api::ExchangeId>,
    ) -> Result<()> {
        self.steering_availability =
            steering_exchange
                .filter(|_| !input.suspended)
                .map(|exchange| SteeringAvailability {
                    exchange,
                    pending: admitted.iter().any(|prompt| prompt.can_steer)
                        || input
                            .messages
                            .iter()
                            .any(crate::input::InputMessage::is_pending_steering),
                });
        let pending = staging::PendingInputRows::from_input(admitted, input, automatic_route);
        if let Some(open) = self.open.as_mut() {
            let width = open.transcript.views.profile().unwrap_or(&open.last_width);
            open.staging
                .replace_pending(pending, &self.timeline, width, &mut open.status)?;
        } else {
            self.pending_input = pending;
        }
        Ok(())
    }

    fn can_interrupt_steering(
        availability: Option<&SteeringAvailability>,
        open: &OpenPresentation,
    ) -> bool {
        open.agent_scope.is_none()
            && availability.is_some_and(|available| {
                available.pending || open.staging.has_awaiting_steer(available.exchange.as_str())
            })
    }

    /// Keep terminal raw output available through indexed folds for the live owner.
    pub(crate) fn remember_check_output(&self, run: &Arc<crate::checks::CheckRun>) {
        self.check_runs.remember(run);
    }

    pub(crate) fn update_checks(
        &mut self,
        run: &crate::checks::CheckRun,
        activity: Option<crate::checks::CheckStatus>,
    ) -> Result<TimelinePatch> {
        let patch = self.timeline.update_checks(run, activity)?;
        self.project_patch(&patch);
        Ok(patch)
    }

    /// Apply the admission queue's latest view alongside running checks.
    pub(crate) fn update_check_queue(
        &mut self,
        activity: Option<crate::checks::CheckStatus>,
    ) -> Result<TimelinePatch> {
        let patch = self.timeline.update_check_queue(activity)?;
        self.project_patch(&patch);
        Ok(patch)
    }

    pub(crate) fn update_committed_checks(
        &mut self,
        store: &SqliteStore,
        run: &crate::checks::CheckRun,
        activity: Option<crate::checks::CheckStatus>,
    ) -> Result<TimelinePatch> {
        let Some(id) = run.owner.exchange_id() else {
            return self.update_checks(run, activity);
        };
        if !store.has_exchange_summary(&self.session_id, id)? {
            return self.update_checks(run, activity);
        }
        let changed = if let Some(open) = self
            .open
            .as_mut()
            .filter(|open| open.agent_scope.is_none() && open.failure.is_none())
        {
            open.refresh_indexed_exchange(store, &self.session_id, id, self.heading_display)?
        } else {
            false
        };
        let mut patch = self
            .timeline
            .update_checks_with_settled_owner(run, activity)?;
        if patch.is_empty() {
            patch = self.timeline.indexed_document_change(changed)?;
        }
        self.project_patch(&patch);
        Ok(patch)
    }

    /// Get whether checks can update their owning live exchange directly.
    pub(crate) fn owns_live_exchange(&self, exchange_id: &str) -> bool {
        self.timeline.owns_live_exchange(exchange_id)
    }

    /// Get the root exchange whose work can still accept a check result.
    pub(crate) fn running_root_exchange_id(&self) -> Option<&str> {
        self.timeline
            .root_exchanges()
            .rev()
            .find(|exchange| exchange.state() == crate::exchange::ExchangeState::Running)
            .map(|exchange| exchange.id.as_str())
    }

    /// Borrow the addressed live exchange retained by the owner projection.
    pub(crate) fn live_exchange(&self, exchange_id: &str) -> Option<&Exchange> {
        self.timeline.live_exchange(exchange_id)
    }

    /// Borrow the addressed exchange still retained by the owner projection.
    pub(crate) fn resident_exchange(&self, exchange_id: &str) -> Option<&Exchange> {
        self.timeline.retained_exchange(exchange_id)
    }

    /// Borrow original native receipt ownership after output-free retraction.
    pub(crate) fn retained_native_exchange(&self, exchange_id: &str) -> Option<&Exchange> {
        self.resident_exchange(exchange_id).or_else(|| {
            self.retracted_exchange
                .as_deref()
                .filter(|exchange| exchange.id == exchange_id)
        })
    }

    /// Borrow the latest root exchange available to the current owner.
    pub(crate) fn latest_resident_exchange(&self) -> Option<&Exchange> {
        self.timeline.latest_root_exchange()
    }

    pub(crate) fn latest_executed_root_exchange(&self) -> Option<&Exchange> {
        self.timeline.latest_executed_root_exchange()
    }

    /// Authorize checks against a live owner and its committed source position.
    pub(crate) fn validate_live_check_owner(
        &self,
        owner: &crate::timeline::TimelineOwner,
    ) -> Result<bool> {
        let Some(exchange) = owner
            .exchange_id()
            .and_then(|id| self.timeline.live_exchange(id))
        else {
            return Ok(false);
        };
        owner.validate_exchange(exchange)?;
        Ok(true)
    }

    pub fn reconcile(&mut self, entry: Vec<TimelineEntry>) -> Result<TimelinePatch> {
        let patch = self.timeline.reconcile(entry)?;
        self.project_patch(&patch);
        Ok(patch)
    }

    /// Applies the current visibility preference to snapshots captured before a toggle.
    pub(crate) fn reconcile_with_status_thoughts(
        &mut self,
        store: &SqliteStore,
        mut entry: Vec<TimelineEntry>,
        enabled: bool,
        retired_task_notices: Vec<String>,
    ) -> Result<TimelinePatch> {
        for entry in &mut entry {
            if let TimelineEntry::Status {
                status_thoughts, ..
            } = entry
            {
                *status_thoughts = enabled;
            }
        }
        let mut document_changed = self.retire_indexed_task_notices(retired_task_notices)?;
        let mut settled = HashSet::new();
        if let Some(open) = self.open.as_mut().filter(|open| {
            open.history.is_some() && open.agent_scope.is_none() && open.failure.is_none()
        }) {
            let current: HashSet<_> = entry
                .iter()
                .filter_map(|entry| match entry {
                    TimelineEntry::Exchange { exchange, .. } => Some(exchange.id.as_str()),
                    _ => None,
                })
                .collect();
            for exchange in self.timeline.root_exchanges() {
                if !current.contains(exchange.id.as_str())
                    && store.has_exchange_summary(&self.session_id, &exchange.id)?
                    && open.adopt_indexed_exchange(store, exchange, self.heading_display)?
                {
                    settled.insert(exchange.id.clone());
                    document_changed = true;
                }
            }
        }
        let patch = self
            .timeline
            .reconcile_presentation(entry, document_changed)?;
        self.project_patch_with_settlements(&patch, &settled);
        Ok(patch)
    }

    fn retire_indexed_task_notices(&mut self, retired: Vec<String>) -> Result<bool> {
        let Some(open) = self
            .open
            .as_mut()
            .filter(|open| open.agent_scope.is_none() && open.failure.is_none())
        else {
            return Ok(false);
        };
        let mut changed = false;
        for id in retired {
            changed |= open.remove_indexed_entry(&id)?;
        }
        Ok(changed)
    }

    /// Refresh task state from the live owner without reloading saved transcript rows.
    pub(crate) fn publish_resident_tasks(
        &mut self,
        admission: &crate::storage::admission::SessionAdmission,
        status: SessionPhase,
        checks: Option<crate::checks::CheckStatus>,
        status_thoughts: bool,
    ) -> Result<TimelinePatch> {
        let document_changed =
            self.retire_indexed_task_notices(admission.retired_task_notices()?)?;
        let patch = self.timeline.reconcile_resident_tasks(
            admission,
            status,
            checks,
            status_thoughts,
            document_changed,
        )?;
        self.project_patch(&patch);
        Ok(patch)
    }

    pub(crate) fn live_root_exchange_ids(&self) -> Vec<String> {
        self.timeline
            .root_exchanges()
            .map(|exchange| exchange.id.clone())
            .collect()
    }

    pub(crate) fn set_status_thoughts(&mut self, enabled: bool) -> Result<TimelinePatch> {
        let patch = self.timeline.set_status_thoughts(enabled)?;
        self.project_patch(&patch);
        Ok(patch)
    }

    /// Reproject open history with the selected heading metric visibility.
    pub(crate) fn set_heading_display(&mut self, enabled: HeadingDisplay) -> Result<()> {
        if self.heading_display != enabled {
            if let Some(open) = self.open.as_mut() {
                if let Some(history) = open.scoped_saved_history() {
                    let session_id = open
                        .saved_agent_session()
                        .unwrap_or(&self.session_id)
                        .to_owned();
                    let store = crate::storage::HistoryReader::current(&history.root)?;
                    open.refresh_saved_history(&store, &session_id, &self.timeline, enabled)?;
                }
                reflow(
                    open,
                    &self.timeline,
                    self.timeline.revision(),
                    self.clock.now_ms(),
                    enabled,
                )?;
            }
            self.heading_display = enabled;
        }
        Ok(())
    }

    pub(crate) fn settle_retained_child(
        &mut self,
        exchange: &Exchange,
        run: &crate::agent::Agent,
        previous: &crate::exchange::ChildSettlementProjection,
        status_thoughts: bool,
        background_child_count: Option<usize>,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self.timeline.settle_retained_child(
            exchange,
            run,
            previous,
            status_thoughts,
            background_child_count,
        )?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    /// Rebuild managed routes while retaining the current saved transcript window.
    pub(crate) fn reconcile_managed_agents(
        &mut self,
        runs: Vec<crate::agent::Agent>,
        updates: Vec<Exchange>,
        parent: Option<&Exchange>,
        status: SessionPhase,
        status_thoughts: bool,
    ) -> Result<TimelinePatch> {
        let patch = self.timeline.reconcile_managed_agents(
            runs,
            updates,
            parent,
            status,
            status_thoughts,
        )?;
        self.project_patch(&patch);
        Ok(patch)
    }

    /// Remove an acknowledged output-free retraction from the live timeline.
    pub(crate) fn retract_owned_exchange(
        &mut self,
        exchange: Exchange,
        status: SessionPhase,
        status_thoughts: bool,
    ) -> Result<TimelinePatch> {
        let id = exchange.id.clone();
        let patch = self
            .timeline
            .settle_indexed_exchange(exchange, status, status_thoughts)?;
        self.retracted_exchange = self.timeline.take_completed_exchange(&id).map(Box::new);
        self.project_patch(&patch);
        Ok(patch)
    }

    pub(crate) fn refresh_indexed_exchange(
        &mut self,
        store: &SqliteStore,
        id: &str,
    ) -> Result<TimelinePatch> {
        if !store.has_exchange_summary(&self.session_id, id)? {
            self.timeline.discard_completed_exchange(id);
        }
        let changed = if let Some(open) = self
            .open
            .as_mut()
            .filter(|open| open.agent_scope.is_none() && open.failure.is_none())
        {
            open.refresh_indexed_exchange(store, &self.session_id, id, self.heading_display)?
        } else {
            false
        };
        let patch = self.timeline.indexed_document_change(changed)?;
        self.project_patch(&patch);
        Ok(patch)
    }

    pub(crate) fn refresh_indexed_compaction(
        &mut self,
        store: &SqliteStore,
        thread_id: &str,
        operation_id: &str,
    ) -> Result<TimelinePatch> {
        let mut changed = false;
        if let Some(open) = self.open.as_mut().filter(|open| {
            open.history.is_some() && open.agent_scope.is_none() && open.failure.is_none()
        }) {
            let width = open.transcript.views.profile().unwrap_or(&open.last_width);
            if let Some(notice) = store.indexed_transcript_compaction(
                &self.session_id,
                thread_id,
                operation_id,
                width,
            )? {
                let id = notice.entry.id.clone();
                let reload = open.sections.expansion(&id) == Some(true)
                    && open
                        .history
                        .as_ref()
                        .is_some_and(|history| history.body.contains_key(&id));
                open.replace_indexed_entry(notice)?;
                if reload {
                    render_indexed_summary(open, &self.session_id, &id, false)?;
                }
                changed = true;
            }
        }
        let patch = self.timeline.indexed_document_change(changed)?;
        self.project_patch(&patch);
        Ok(patch)
    }

    /// Apply a standalone compaction already committed by the live owner.
    pub(crate) fn publish_resident_compaction(
        &mut self,
        row_id: i64,
        display_at_ms: i64,
        compaction: &crate::provider::Compaction,
        status: SessionPhase,
        status_thoughts: bool,
    ) -> Result<TimelinePatch> {
        let mut changed = false;
        if let Some(open) = self.open.as_mut().filter(|open| {
            open.history.is_some() && open.agent_scope.is_none() && open.failure.is_none()
        }) {
            let width = open.transcript.views.profile().unwrap_or(&open.last_width);
            let detail = super::projection::compaction_detail(compaction);
            let detail = detail.as_deref().unwrap_or_default().as_bytes();
            let summary = compaction
                .result
                .summary_content
                .as_deref()
                .unwrap_or_default()
                .as_bytes();
            let has_body = !detail.is_empty() || !summary.is_empty();
            if let Some(mut heading) =
                render_resident_compaction(width, row_id, compaction, has_body)?
            {
                use crate::timeline::order::{DisplayKind, DisplayOrder};
                heading.order = Some(DisplayOrder(display_at_ms, DisplayKind::Compaction, row_id));
                let id = heading.entry.id.clone();
                let reload = has_body
                    && open.sections.expansion(&id) == Some(true)
                    && open
                        .history
                        .as_ref()
                        .is_some_and(|history| history.body.contains_key(&id));
                open.replace_indexed_entry(heading)?;
                if reload {
                    let separator: &[u8] = if detail.is_empty() || summary.is_empty() {
                        b""
                    } else {
                        b"\n\n"
                    };
                    let total = detail.len() + separator.len() + summary.len();
                    let limit = super::sections::PAGE_BYTES;
                    let bytes = [detail, separator, summary]
                        .into_iter()
                        .flatten()
                        .copied()
                        .take(limit)
                        .collect();
                    let next_offset = (total > limit).then_some(limit);
                    install_indexed_summary_page(
                        open,
                        &id,
                        Vec::new(),
                        DocumentBodyPage { bytes, next_offset },
                    )?;
                }
                changed = true;
            }
        }
        let mut patch =
            self.timeline
                .update_live_with_questions(None, status, status_thoughts, None)?;
        if patch.is_empty() {
            patch = self.timeline.indexed_document_change(changed)?;
        }
        self.project_patch(&patch);
        Ok(patch)
    }

    /// Apply committed task notice changes to their displayed settled exchanges.
    pub(crate) fn refresh_settled_task_notice_exchanges(
        &mut self,
        store: &SqliteStore,
        exchange_ids: &[String],
    ) -> Result<TimelinePatch> {
        let mut indexed_changed = false;
        let mut resident = Vec::new();
        store.read_snapshot(|| {
            let mut open = self
                .open
                .as_mut()
                .filter(|open| open.agent_scope.is_none() && open.failure.is_none());
            for id in exchange_ids {
                if let Some(open) = open.as_mut()
                    && open
                        .history
                        .as_ref()
                        .is_some_and(|history| history.entries.contains(id))
                    && store.has_exchange_summary(&self.session_id, id)?
                {
                    indexed_changed |= open.refresh_indexed_exchange(
                        store,
                        &self.session_id,
                        id,
                        self.heading_display,
                    )?;
                } else if matches!(self.timeline.entry(id),
                    Some(TimelineEntry::Exchange { exchange, .. }) if exchange.is_finished())
                {
                    resident.push((
                        id.as_str(),
                        store.settled_task_notices(&self.session_id, id)?,
                    ));
                }
            }
            Ok(())
        })?;
        let patch = self
            .timeline
            .refresh_settled_task_notices(resident, indexed_changed)?;
        self.project_patch(&patch);
        Ok(patch)
    }

    pub(crate) fn refresh_rolled_back_exchanges(
        &mut self,
        store: &SqliteStore,
        ids: &[String],
    ) -> Result<TimelinePatch> {
        let mut changed = false;
        for id in ids {
            self.timeline.discard_completed_exchange(id);
            if let Some(open) = self
                .open
                .as_mut()
                .filter(|open| open.agent_scope.is_none() && open.failure.is_none())
            {
                changed |= open.refresh_indexed_exchange(
                    store,
                    &self.session_id,
                    id,
                    self.heading_display,
                )?;
            }
        }
        let patch = self.timeline.indexed_document_change(changed)?;
        self.project_patch(&patch);
        Ok(patch)
    }

    pub(crate) fn publish_task_start(
        &mut self,
        exchange: &Exchange,
        event: crate::timeline::SessionEventRecord,
        status: &SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self
            .timeline
            .publish_task_start(exchange, event, status, status_thoughts)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    /// Project a committed root opening and its working status together.
    pub(crate) fn admit_root_exchange(
        &mut self,
        exchange: Exchange,
        status: &SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self
            .timeline
            .admit_root_exchange(exchange, status, status_thoughts)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    /// Project the steering rows already committed by the exchange owner.
    pub(crate) fn publish_parked_steering(
        &mut self,
        scope: &crate::provider::InvocationScope,
        source: &Exchange,
        source_start: usize,
        status: &SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let committed = self.timeline.publish_parked_steering(
            scope,
            source,
            source_start,
            status,
            status_thoughts,
        )?;
        if let Some(patch) = &committed {
            self.project_patch(patch);
        }
        Ok(committed)
    }

    /// Project committed read rows for their addressed exchange.
    pub(crate) fn append_read_rows(
        &mut self,
        source: &Exchange,
        source_start: usize,
        root_status: Option<(&SessionPhase, bool)>,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self
            .timeline
            .append_read_rows(source, source_start, root_status)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    pub(crate) fn append_retained_read_rows(
        &mut self,
        address: &crate::provider::TurnAddress,
        edit: crate::storage::CommittedReadRows,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self.timeline.append_retained_read_rows(address, edit)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    /// Apply a committed user acknowledgement to the retained root and its staging view.
    pub(crate) fn publish_root_input_acceptance(
        &mut self,
        source: &Exchange,
        input_id: &str,
        scope: &crate::provider::InvocationScope,
        placement: &crate::exchange::CommittedInputPlacement,
        status: &SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self.timeline.publish_root_input_acceptance(
            source,
            input_id,
            scope,
            placement,
            status,
            status_thoughts,
        )?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    pub(crate) fn update_root_native_input(
        &mut self,
        source: &Exchange,
        update: &crate::exchange::MessageUpdate,
        edit: &crate::exchange::NativeInputHistoryEdit,
        status: &SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self.timeline.update_root_native_input(
            source,
            update,
            edit,
            status,
            status_thoughts,
        )?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    /// Project a committed child spawn and its queued status together.
    pub(crate) fn publish_child_spawn(
        &mut self,
        parent: &Exchange,
        run: crate::agent::Agent,
        child: Exchange,
        status: &SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let patch =
            self.timeline
                .publish_child_spawn(parent, run, child, status, status_thoughts)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    /// Publish the source-tail rows and lifecycle of a live plan submission.
    pub(crate) fn publish_plan_submission(
        &mut self,
        exchange: &Exchange,
        source_start: usize,
        lifecycle: crate::plan::PlanLifecycleRecord,
        status: &SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self.timeline.publish_plan_submission(
            exchange,
            source_start,
            lifecycle,
            status,
            status_thoughts,
        )?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    /// Project a committed execution amendment under its retained exchange.
    pub(crate) fn publish_execution_review(
        &mut self,
        exchange: &Exchange,
        source_start: usize,
        execution_id: &str,
        lifecycle: crate::plan::execution::PlanExecutionLifecycleRecord,
        status: &SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self.timeline.publish_execution_review(
            exchange,
            source_start,
            execution_id,
            lifecycle,
            status,
            status_thoughts,
        )?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    /// Publish a checklist revision and any tool lifecycle in the same timeline patch.
    pub(crate) fn update_provider_retry(
        &mut self,
        source: &Exchange,
        address: &crate::provider::TurnAddress,
        previous: Option<&crate::provider::retry::ProviderRetry>,
        status: Option<(&SessionPhase, bool)>,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self
            .timeline
            .update_provider_retry(source, address, previous, status)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    pub(crate) fn update_exchange_checklist(
        &mut self,
        source: &Exchange,
        address: &crate::provider::TurnAddress,
        previous_revision: Option<u64>,
        tool: Option<&crate::exchange::ToolLifecycleUpdate>,
        root_status: Option<(&SessionPhase, bool)>,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self.timeline.update_exchange_checklist(
            source,
            address,
            previous_revision,
            tool,
            root_status,
        )?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    /// Publish an older checklist without changing the current status projection.
    pub(crate) fn update_retained_checklist(
        &mut self,
        address: &crate::provider::TurnAddress,
        edit: crate::storage::CommittedChecklist,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self.timeline.update_retained_checklist(address, edit)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    pub(crate) fn update_turn_metadata(
        &mut self,
        exchange_id: &str,
        edit: &crate::turn::TurnMetadataEdit,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self.timeline.update_turn_metadata(exchange_id, edit)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    pub(crate) fn update_terminal_turn(
        &mut self,
        exchange_id: &str,
        terminal: &crate::exchange::TerminalTurn,
        live_root_status: Option<(&SessionPhase, bool)>,
    ) -> Result<Option<TimelinePatch>> {
        if let Some(exchange) = self
            .retracted_exchange
            .as_deref_mut()
            .filter(|exchange| exchange.id == exchange_id)
        {
            anyhow::ensure!(
                exchange.can_apply_terminal_turn(terminal),
                "retracted exchange terminal predecessor changed"
            );
            exchange.apply_terminal_turn(terminal);
            return Ok(None);
        }
        let patch = self
            .timeline
            .update_terminal_turn(exchange_id, terminal, live_root_status)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    pub(crate) fn update_exchange_usage(
        &mut self,
        exchange_id: &str,
        turn_count: usize,
        elapsed_ms: u64,
        mutation: crate::exchange::UsageMutation,
    ) -> Result<Option<TimelinePatch>> {
        let patch =
            self.timeline
                .update_exchange_usage(exchange_id, turn_count, elapsed_ms, mutation)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    pub(crate) fn start_exchange_turn(
        &mut self,
        source: &Exchange,
        status: &SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self
            .timeline
            .start_exchange_turn(source, status, status_thoughts)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    pub(crate) fn update_exchange_compaction(
        &mut self,
        source: &Exchange,
        position: usize,
        status: &SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let patch =
            self.timeline
                .update_exchange_compaction(source, position, status, status_thoughts)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    /// Refresh a finished exchange's compaction and its status when it owns that phase.
    pub(crate) fn update_retained_exchange_compaction(
        &mut self,
        status_root: (&str, crate::exchange::ExchangeState),
        edit: &crate::storage::RetainedCompaction,
        settled_phase: Option<SessionPhase>,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self.timeline.update_retained_exchange_compaction(
            status_root,
            edit,
            settled_phase,
            status_thoughts,
        )?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    pub(crate) fn pause_exchange_clock(
        &mut self,
        source: &Exchange,
        previous: crate::exchange::ExchangeClock,
        status: &SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let patch =
            self.timeline
                .pause_exchange_clock(source, previous, status, status_thoughts)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    /// Publish the affected heading, tool presentation, and status for one approval.
    pub(crate) fn update_approval_observation(
        &mut self,
        source: &Exchange,
        event: &crate::provider::PermissionApprovalEvent,
        previous: &crate::exchange::ApprovalObservationEdit,
        live_root_status: Option<(&SessionPhase, bool)>,
    ) -> Result<Option<TimelinePatch>> {
        let patch =
            self.timeline
                .update_approval_observation(source, event, previous, live_root_status)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    /// Publish a child-wait heading and status without replacing the projected exchange.
    pub(crate) fn update_agent_wait(
        &mut self,
        source: &Exchange,
        previous: crate::exchange::WaitBlockerState,
        status: &SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self
            .timeline
            .update_agent_wait(source, previous, status, status_thoughts)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    /// Publish committed question waits without replacing the projected exchange.
    pub(crate) fn update_question_waits(
        &mut self,
        source: &Exchange,
        status: &SessionPhase,
        status_thoughts: bool,
        questions: Option<crate::question::QuestionRows>,
    ) -> Result<Option<TimelinePatch>> {
        let patch =
            self.timeline
                .update_question_waits(source, status, status_thoughts, questions)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    /// Project a resumed root without replacing its retained source rows.
    pub(crate) fn resume_root_exchange(
        &mut self,
        source: &Exchange,
        previous: &crate::exchange::ExchangeResumePredecessor<'_>,
        status: &SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let patch =
            self.timeline
                .resume_root_exchange(source, previous, status, status_thoughts)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    /// Project a status-only patch while preserving the root transcript entry.
    pub(crate) fn publish_root_status(
        &mut self,
        source: &Exchange,
        status: &SessionPhase,
        status_thoughts: bool,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self
            .timeline
            .publish_root_status(source, status, status_thoughts)?;
        if let Some(patch) = &patch {
            self.project_patch(patch);
        }
        Ok(patch)
    }

    pub fn update_live(
        &mut self,
        interaction: Option<Exchange>,
        status: SessionPhase,
        status_thoughts: bool,
    ) -> Result<TimelinePatch> {
        self.update_live_with_questions(interaction, status, status_thoughts, None)
    }

    pub(crate) fn update_live_with_questions(
        &mut self,
        interaction: Option<Exchange>,
        status: SessionPhase,
        status_thoughts: bool,
        questions: Option<crate::question::QuestionRows>,
    ) -> Result<TimelinePatch> {
        let settled = interaction
            .as_ref()
            .and_then(|exchange| self.resident_settlement_id(exchange));
        let patch = self.timeline.update_live_with_questions(
            interaction,
            status,
            status_thoughts,
            questions,
        )?;
        self.keep_resident_expansions(settled.as_deref());
        self.project_patch(&patch);
        Ok(patch)
    }

    pub(crate) fn replace_owned_exchange(
        &mut self,
        exchange: Exchange,
        status: SessionPhase,
        status_thoughts: bool,
        questions: Option<crate::question::QuestionRows>,
    ) -> Result<Option<TimelinePatch>> {
        let settled = self.resident_settlement_id(&exchange);
        let patch =
            self.timeline
                .replace_owned_exchange(exchange, status, status_thoughts, questions)?;
        if let Some(patch) = &patch {
            self.keep_resident_expansions(settled.as_deref());
            self.project_patch(patch);
        }
        Ok(patch)
    }

    fn resident_settlement_id(&self, exchange: &Exchange) -> Option<String> {
        (exchange.is_finished() && self.timeline.owns_live_exchange(&exchange.id))
            .then(|| exchange.id.clone())
    }

    fn keep_resident_expansions(&mut self, settled: Option<&str>) {
        let (Some(id), Some(open)) = (settled, self.open.as_mut()) else {
            return;
        };
        if open.history.is_some() && open.agent_scope.is_none() && open.failure.is_none() {
            let folds = open.sections.expanded_folds(id);
            open.sections.keep_expansions(&folds);
        }
    }

    pub(crate) fn update_question_rows(
        &mut self,
        exchange_id: &str,
        questions: crate::question::QuestionRows,
    ) -> Result<()> {
        let patch = self.timeline.update_question_rows(exchange_id, questions)?;
        self.project_patch(&patch);
        Ok(())
    }

    /// Get the newest presented exchange that has not finished, as the transcript draws it.
    pub(crate) fn unfinished_exchange(&self) -> Option<&Exchange> {
        use crate::exchange::{ExchangeState, HistoryDisposition};

        self.timeline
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
                | ExchangeState::Interrupted => 0,
            })
    }

    /// Render the same resident status rows as the session status split at the card's width.
    pub(crate) fn inline_thread_status(
        &self,
        width: &WidthProfile,
    ) -> Result<Option<InlineThreadStatus>> {
        width.validate()?;
        let Some(exchange) = self.unfinished_exchange() else {
            return Ok(None);
        };
        let id = format!("{}:status", self.session_id);
        let Some(entry) = self.timeline.entry(&id) else {
            return Ok(None);
        };
        let super::status::StatusProjection::Replace { rendered, .. } =
            super::status::StatusProjection::render(entry, width, self.clock.now_ms())?
        else {
            return Ok(None);
        };
        Ok(rendered.block.map(|block| InlineThreadStatus {
            exchange_id: exchange.id.clone(),
            block,
        }))
    }

    /// Check whether a later open root superseded the parked exchange's continuation.
    pub(crate) fn permits_parked_resume(&self, exchange_id: &str) -> bool {
        self.timeline
            .root_exchanges()
            .next_back()
            .is_some_and(|latest| latest.id == exchange_id || latest.is_finished())
    }

    /// Borrow a root exchange whose outcome is waiting for its closing writes.
    pub(crate) fn finalizing_exchange(&self) -> Option<&Exchange> {
        self.timeline
            .root_exchanges()
            .rev()
            .find(|exchange| exchange.state() == crate::exchange::ExchangeState::Finalizing)
    }

    pub fn open(
        &mut self,
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
    ) -> Result<PresentationOpen> {
        self.open_projected(document, view, width, None)
    }

    /// Open the local collapsed transcript when the supplied store owns indexed history.
    pub(crate) fn open_with_history(
        &mut self,
        store: &SqliteStore,
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
    ) -> Result<PresentationOpen> {
        let indexed = if self.open.is_none() {
            store.indexed_transcript_summaries_with_usage(
                &self.session_id,
                &width,
                self.heading_display,
            )?
        } else {
            None
        };
        self.open_projected(document, view, width, indexed)
    }

    fn open_projected(
        &mut self,
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
        indexed: Option<DocumentPage>,
    ) -> Result<PresentationOpen> {
        self.flush_document()?;
        let now_ms = self.clock.now_ms();
        let started = std::time::Instant::now();
        let mut startup_timing = std::collections::BTreeMap::new();
        document.validate()?;
        if let Some(open) = self.open.as_mut() {
            ensure!(
                open.transcript_id == document,
                "session presentation is already owned by another document lifetime"
            );
            if open.transcript.views.open(view.clone(), width)? {
                reflow(
                    open,
                    &self.timeline,
                    self.timeline.revision(),
                    now_ms,
                    self.heading_display,
                )?;
                flush_open_document(open, &self.timeline, &self.session_id, now_ms)?;
            }
            open.sections.register(view.clone());
            open.input.entry(view).or_insert(InputSequence(0));
            return Ok(PresentationOpen {
                can_interrupt_steering: Self::can_interrupt_steering(
                    self.steering_availability.as_ref(),
                    open,
                ),
                exchange_speed: timeline_speed(&self.timeline, open.agent_scope.as_deref()),
                diff_view: open.diff.view.committed(),
                status: open.status.snapshot(),
                syntax_pending: syntax_pending(open),
                transcript: open.sections.document.snapshot()?,
                startup_timing: std::collections::BTreeMap::from([(
                    "reuse_ms",
                    started.elapsed().as_secs_f64() * 1000.0,
                )]),
                activity_due_in_ms: self
                    .activity_due_ms
                    .map(|due_ms| due_ms.saturating_sub(now_ms).max(0) as u64),
            });
        }
        let (mut history, mut projected) = match indexed {
            Some(mut page) => {
                exclude_live_exchanges(&self.timeline, &mut page);
                let entries = page
                    .entries
                    .iter()
                    .map(|entry| entry.entry.id.clone())
                    .collect();
                let history = IndexedHistory {
                    root: page.history_root,
                    entries,
                    expanded: HashMap::new(),
                    body: HashMap::new(),
                    text_body: HashMap::new(),
                };
                (Some(history), page.entries)
            }
            None => (None, Vec::new()),
        };
        let mut status = super::status::StatusDocument::new(&document)?;
        let mut display = super::identity::DisplayRegistry::default();
        let live = self.timeline.recent_response_exchanges(None);
        let unsettled = if history.is_some() {
            settle_indexed_responses(&mut projected, live)
        } else {
            live
        };
        let mut visible_entry = projected.iter().any(|entry| {
            entry
                .entry
                .block
                .iter()
                .any(|block| block.text.row_count() > 0)
        });
        for entry in self.timeline.entry_list() {
            if matches!(entry, TimelineEntry::Status { .. }) {
                status.apply(super::status::StatusProjection::render(entry, &width, now_ms)?)?;
                if entry.active_comparison().is_none() {
                    continue;
                }
            }
            if history.is_some()
                && !matches!(
                    entry,
                    TimelineEntry::Status { .. } | TimelineEntry::Exchange { .. }
                )
            {
                continue;
            }
            let mut entry = project_with_options(
                ProjectionSource::Entry(entry),
                &width,
                now_ms,
                ProjectionOptions {
                    excerpts: &Default::default(),
                    leading_separator: visible_entry,
                    heading_display: self.heading_display,
                },
                &HashMap::new(),
                &HashMap::new(),
                &mut display,
            )?;
            if !unsettled.contains(&entry.entry.id) {
                settle_responses(&mut entry);
            }
            visible_entry |= entry
                .entry
                .block
                .iter()
                .any(|block| block.text.row_count() > 0);
            projected.push(entry);
        }
        startup_timing.insert(
            "entries_projected_ms",
            started.elapsed().as_secs_f64() * 1000.0,
        );
        let mut entry = HashMap::new();
        let mut action = HashMap::new();
        let mut syntax = HashMap::new();
        let mut suggestion = HashMap::new();
        let mut tool = HashMap::new();
        let mut block = Vec::new();
        let mut staging = staging::Staging::new(&self.timeline);
        for mut projected in projected {
            for tool in projected.tool.values_mut() {
                tool.own(&projected.entry.id);
            }
            entry.insert(
                projected.entry.id.clone(),
                entry_presentation(&mut projected),
            );
            if history
                .as_ref()
                .is_some_and(|history| history.entries.contains(&projected.entry.id))
            {
                staging.retain_summary_inputs(&projected.entry.id, &projected.entry.block);
            }
            block.push(projected.entry);
            action.extend(projected.action);
            syntax.extend(projected.syntax);
            suggestion.extend(projected.suggestion);
            tool.extend(projected.tool);
            if let Some(history) = &mut history {
                history.text_body.extend(projected.text_body);
            }
        }
        if history.is_some() {
            block.sort_by_key(|item| {
                let order = entry[&item.id].order;
                (order.is_none(), order)
            });
        }
        let mut transcript = TranscriptDocument::initialize(
            document.clone(),
            self.session_id.clone(),
            self.timeline.revision(),
            block,
        )?;
        transcript.views.open(view.clone(), width.clone())?;
        startup_timing.insert(
            "transcript_created_ms",
            started.elapsed().as_secs_f64() * 1000.0,
        );
        let mut sections =
            super::sections::SectionProjection::new(&mut transcript, document.clone())?;
        sections.register(view.clone());
        sections.nodes.tool = tool;
        startup_timing.insert(
            "sections_created_ms",
            started.elapsed().as_secs_f64() * 1000.0,
        );
        let snapshot = sections.document.snapshot()?;
        startup_timing.insert(
            "snapshot_created_ms",
            started.elapsed().as_secs_f64() * 1000.0,
        );
        let syntax_pending = !syntax.is_empty();
        let mut open = OpenPresentation {
            diff: diff_view::TimelineDiffStore::default(),
            status,
            display,
            unsettled_exchange: unsettled,
            syntax_done: HashSet::new(),
            syntax_in_flight: HashSet::new(),
            syntax_worker: std::sync::Weak::new(),
            excerpts: {
                let mut cache = super::source_excerpt::ExcerptCache::default();
                cache.suggestion = suggestion;
                cache
            },
            syntax,
            agent_scope: None,
            saved_agent_scope: false,
            last_width: width,
            transcript,
            sections,
            transcript_id: document,
            history,
            submission_sequence: 0,
            selection_sequence: 0,
            pending_submission: None,
            accepted_submission: None,
            staging,
            entry,
            action,
            output: HashMap::new(),
            pending: VecDeque::new(),
            pending_bytes: 0,
            check_runs: self.check_runs.clone(),
            batch_section_refresh: self.batch_section_refresh,
            section_refresh_pending: false,
            status_refresh_pending: false,
            input: HashMap::from([(view, InputSequence(0))]),
            failure: None,
        };
        open.staging.replace_pending(
            self.pending_input.take(),
            &self.timeline,
            &open.last_width,
            &mut open.status,
        )?;
        open.refresh_staging(&self.timeline)?;
        self.activity_due_ms = activity_label_due(&open, self.timeline.ticking_entries(), now_ms);
        let opened = PresentationOpen {
            can_interrupt_steering: Self::can_interrupt_steering(
                self.steering_availability.as_ref(),
                &open,
            ),
            exchange_speed: timeline_speed(&self.timeline, None),
            diff_view: forge_diff::view::DiffViewOptions::default(),
            status: open.status.snapshot(),
            syntax_pending,
            transcript: snapshot,
            startup_timing,
            activity_due_in_ms: self
                .activity_due_ms
                .map(|due_ms| due_ms.saturating_sub(now_ms).max(0) as u64),
        };
        self.open = Some(open);
        Ok(opened)
    }

    /// Refresh a read-only transcript from committed history, then serve its pending patches.
    pub(crate) fn sync_with_history(
        &mut self,
        store: &SqliteStore,
        document: &DocumentId,
        revision: DocumentRevision,
    ) -> Result<PresentationSync<'_>> {
        let open = OpenPresentation::document_mut(&mut self.open, document)?;
        open.refresh_saved_history(
            store,
            &self.session_id,
            &self.timeline,
            self.heading_display,
        )?;
        self.sync(document, revision)
    }

    /// Publish inherited rows to an already open fork after its source turn is pinned.
    pub(crate) fn refresh_fork_history(&mut self, store: &SqliteStore) -> Result<TimelinePatch> {
        let mut changed = false;
        if let Some(open) = self.open.as_mut().filter(|open| {
            open.history.is_some() && open.agent_scope.is_none() && open.failure.is_none()
        }) {
            let previous = open.transcript.document.revision();
            open.refresh_saved_history(
                store,
                &self.session_id,
                &self.timeline,
                self.heading_display,
            )?;
            changed = previous != open.transcript.document.revision();
        }
        let patch = self.timeline.indexed_document_change(changed)?;
        self.project_patch(&patch);
        Ok(patch)
    }

    /// Get the retained patch chain or a replacement transcript when its revision is missing.
    pub fn sync(
        &mut self,
        document: &DocumentId,
        revision: DocumentRevision,
    ) -> Result<PresentationSync<'_>> {
        if let Some(failure) = &self.document(document)?.failure {
            return Err(super::TranscriptProjectionFailure::new(failure.clone()).into());
        }
        let now_ms = self.clock.now_ms();
        let open = self
            .open
            .as_mut()
            .context("session presentation is not open")?;
        // Labels rendered with their entries are current until the measured instant. A clock set
        // backward cannot postpone the refresh past one label interval.
        if self.activity_due_ms.is_some_and(|due_ms| {
            now_ms >= due_ms || due_ms.saturating_sub(now_ms) > ACTIVITY_LABEL_INTERVAL_MS
        }) {
            refresh_activity(
                open,
                self.timeline.ticking_entries(),
                now_ms,
                self.heading_display,
            )?;
        }
        self.activity_due_ms = activity_label_due(open, self.timeline.ticking_entries(), now_ms);
        let activity_due_in_ms = self
            .activity_due_ms
            .map(|due_ms| due_ms.saturating_sub(now_ms).max(0) as u64);
        self.flush_document()?;
        let open = self.document(document)?;
        let current = open.sections.document.document.revision();
        let exchange_speed = timeline_speed(&self.timeline, open.agent_scope.as_deref());
        ensure!(
            revision <= current,
            "transcript revision is ahead of its native owner"
        );
        let mut cursor = revision;
        let mut patch = Vec::new();
        for (candidate, _) in &open.pending {
            if candidate.next <= cursor {
                continue;
            }
            if candidate.base != cursor {
                break;
            }
            cursor = candidate.next;
            patch.push(candidate);
        }
        let snapshot = if cursor == current {
            None
        } else {
            patch.clear();
            Some(open.sections.document.snapshot()?)
        };
        Ok(PresentationSync {
            can_interrupt_steering: Self::can_interrupt_steering(
                self.steering_availability.as_ref(),
                open,
            ),
            exchange_speed,
            diff_view: open.diff.view.committed(),
            status: open.status.snapshot(),
            syntax_pending: syntax_pending(open),
            patch,
            snapshot,
            activity_due_in_ms,
        })
    }

    /// Reserve the live document's syntax queue while a worker owns the returned token.
    pub(crate) fn reserve_syntax(&mut self) -> Option<(DocumentId, Arc<()>)> {
        let open = self.open.as_mut()?;
        if open.syntax_worker.upgrade().is_some() {
            return None;
        }
        let token = Arc::new(());
        open.syntax_worker = Arc::downgrade(&token);
        Some((open.transcript_id.clone(), token))
    }

    /// Reject late results after closing or replacing a presentation, even with the same ID.
    pub(crate) fn owns_syntax(&self, token: &Arc<()>) -> bool {
        self.open.as_ref().is_some_and(|open| {
            open.syntax_worker.ptr_eq(&Arc::downgrade(token))
        })
    }

    /// Capture one syntax source while keeping asynchronous work outside the presentation lock.
    pub(crate) fn capture_syntax(
        &mut self,
        document: &DocumentId,
    ) -> Result<Option<super::syntax::TranscriptSyntax>> {
        self.flush_document()?;
        let open = OpenPresentation::document_mut(&mut self.open, document)?;
        // Prefer targets no earlier capture has taken. A captured target stays unfinished until
        // `apply_syntax` settles it, so a failed analysis is retried by a later request once no
        // untaken work remains, without starving the targets behind it.
        let select = |include_in_flight: bool| {
            let eligible = |target: &TargetId| {
                !open.syntax_done.contains(target)
                    && (include_in_flight || !open.syntax_in_flight.contains(target))
            };
            open.action
                .iter()
                .find_map(|(target, action)| match action {
                    TranscriptAction::Diff {
                        text, syntax: true, ..
                    } if eligible(target)
                        && !open.diff.root.contains_key(target)
                        && open.sections.expansion(&target.0) == Some(true) =>
                    {
                        Some(super::syntax::TranscriptSyntax::Diff(
                            super::syntax::SavedDiffSyntax {
                                target: target.clone(),
                                text: text.clone(),
                            },
                        ))
                    }
                    _ => None,
                })
                .or_else(|| {
                    open.syntax.iter().find_map(|(target, job)| {
                        eligible(target)
                            .then(|| super::syntax::TranscriptSyntax::Markdown(job.clone()))
                    })
                })
        };
        let selected = select(false).or_else(|| select(true));
        if let Some(job) = &selected {
            open.syntax_in_flight.insert(job.target().clone());
        }
        Ok(selected)
    }

    /// Publish syntax decorations only into the document and source that admitted analysis.
    pub(crate) fn apply_syntax(
        &mut self,
        document: &DocumentId,
        job: &super::syntax::TranscriptSyntax,
        highlighted: super::syntax::SyntaxAnalysis,
    ) -> Result<()> {
        let Some(open) = self
            .open
            .as_mut()
            .filter(|open| &open.transcript_id == document)
        else {
            return Ok(());
        };
        // A later delta may append prose or another fence while this one is being analyzed.
        // Accept each result only if the current message still contains that exact fence.
        if let super::syntax::TranscriptSyntax::Markdown(job) = job
            && open.syntax.get(&job.target) == Some(job)
        {
            open.excerpts.code.extend(highlighted.code);
        }
        if let super::syntax::TranscriptSyntax::Markdown(job) = job
            && (!highlighted.excerpt.is_empty() || !highlighted.math.is_empty())
            && let Some(current) = open.syntax.get(&job.target)
            && let Some(message) = current.message.clone()
        {
            let role = current.role;
            let indent = current.indent;
            let exact = current == job;
            let mut matched = false;
            for (fence, context) in highlighted.excerpt {
                if current.linked_fence.contains(&fence) {
                    open.excerpts.remember(&job.block, fence, context);
                    matched = true;
                }
            }
            // A conversion can change row count and table widths. Apply only to the source and
            // layout that requested it, then run syntax analysis against the replacement rows.
            if exact && !highlighted.math.is_empty() {
                open.excerpts
                    .math
                    .entry(job.block.clone())
                    .or_default()
                    .extend(highlighted.math);
                matched = true;
            }
            if matched && let Some(previous) = open.transcript.document.block(&job.block) {
                let width = open.transcript.views.profile().unwrap_or(&open.last_width);
                let mut replacement = super::projection::reproject_message(
                    previous,
                    &message,
                    Some(role),
                    indent,
                    width,
                    &open.excerpts,
                )?;
                streaming::set_origin(&mut replacement, current.origin);
                let owner = open
                    .entry
                    .values_mut()
                    .find(|entry| entry.syntax.contains(&job.target))
                    .context("linked excerpt has no transcript entry")?;
                let retired: HashSet<_> = previous
                    .metadata
                    .target
                    .iter()
                    .map(|target| &target.id)
                    .collect();
                owner.target.retain(|target| !retired.contains(target));
                for target in retired {
                    open.action.remove(target);
                }
                owner.target.extend(replacement.action.keys().cloned());
                open.action.extend(replacement.action);
                owner.syntax.retain(|target| target != &job.target);
                owner.syntax.extend(replacement.syntax.keys().cloned());
                open.syntax.remove(&job.target);
                open.syntax.extend(replacement.syntax);
                open.syntax_done.remove(&job.target);
                open.syntax_in_flight.remove(&job.target);
                if replacement.block != *previous
                    && let Some(patch) = open.transcript.append(replacement.block)?
                {
                    retain_patches(open, vec![patch])?;
                }
                return Ok(());
            }
        }
        let current_source = match job {
            super::syntax::TranscriptSyntax::Diff(job) => {
                matches!(open.action.get(&job.target), Some(TranscriptAction::Diff { text, syntax: true, .. }) if text == &job.text)
            }
            super::syntax::TranscriptSyntax::Markdown(job) => {
                open.syntax.get(&job.target) == Some(job)
            }
        };
        if !current_source {
            return Ok(());
        }
        // A highlight that no longer lines up with the displayed blocks is settled as done, as an
        // applied one is; only a failure before this point leaves the target retryable.
        'apply: {
            let mut edits = Vec::new();
            for syntax in highlighted.block {
                let Some(index) = open.transcript.document.block_index(&syntax.id) else {
                    break 'apply;
                };
                let current = open
                    .transcript
                    .document
                    .blocks(open.transcript.document.revision(), index..index + 1)?
                    .next()
                    .context("highlighted block is unavailable")?;
                if current.text.row_count() != syntax.text.row_count() {
                    break 'apply;
                }
                let mut replacement = current.clone();
                for mut span in syntax.metadata.visible_decoration {
                    let row = span.range.start.row;
                    let Some((source, displayed)) = syntax.text.row(row).zip(current.text.row(row))
                    else {
                        break 'apply;
                    };
                    let Some(prefix) = displayed.strip_suffix(source) else {
                        break 'apply;
                    };
                    span.range.start.column += prefix.len();
                    span.range.end.column += prefix.len();
                    replacement.metadata.visible_decoration.push(span);
                }
                if replacement == *current {
                    continue;
                }
                open.transcript.mark_block_dirty(&syntax.id);
                edits.push(forge_buffer::sequence::SequenceEdit {
                    range: index..index + 1,
                    block: vec![replacement],
                });
            }
            if let Some(patch) = open.transcript.document.edit_many(edits)? {
                retain_patches(open, vec![patch])?;
            }
        }
        open.syntax_in_flight.remove(job.target());
        match job {
            super::syntax::TranscriptSyntax::Markdown(source) => {
                // A partial suggestion still needs the authored reply to reflow the next page.
                let partial = open.excerpts.suggestion.contains_key(&source.block)
                    && open.transcript.document.block(&source.block).is_some_and(|block| {
                        block.metadata.section.iter().any(|section| section.more && section.id.0 != source.block.0)
                    });
                if partial {
                    open.syntax_done.insert(source.target.clone());
                } else {
                    open.syntax.remove(job.target());
                }
            }
            super::syntax::TranscriptSyntax::Diff(_) => {
                open.syntax_done.insert(job.target().clone());
            }
        }
        Ok(())
    }

    pub fn snapshot(&self, document: &DocumentId) -> Result<BufferSnapshot> {
        let open = self
            .open
            .as_ref()
            .context("session presentation is not open")?;
        if let Some(output) = open.output.get(document) {
            Ok(output.snapshot())
        } else if open.status.id() == document {
            Ok(open.status.snapshot())
        } else {
            self.document(document)?.sections.document.snapshot()
        }
    }

    pub fn action(&mut self, input: DocumentInput) -> Result<TranscriptAction> {
        let session_id = self.session_id.clone();
        let open = self.validate_input(&input)?;
        let target = input
            .target
            .as_ref()
            .context("transcript input has no action")?;
        let action = open
            .diff
            .action(target)
            .or_else(|| open.action.get(target).cloned())
            .context("transcript target is not actionable")?;
        if let TranscriptAction::SavedQuestion {
            exchange_id,
            question_set_id,
        } = action
        {
            let history = open
                .history
                .as_ref()
                .context("question target has no saved history")?;
            let store = crate::storage::HistoryReader::current(&history.root)?;
            let questions =
                store.indexed_question_set(&session_id, exchange_id, &question_set_id)?;
            return Ok(TranscriptAction::HistoricalQuestions {
                question_set_id,
                questions,
            });
        }
        if let TranscriptAction::SourceLine { url, prefix } = action {
            let block = open
                .sections
                .document
                .document
                .block(&input.block)
                .context("source row is unavailable")?;
            let padding = block
                .metadata
                .layout
                .as_ref()
                .map_or(0, |layout| layout.source_indent);
            return Ok(TranscriptAction::Url {
                url,
                column: Some(input.position.column.saturating_sub(padding + prefix)),
            });
        }
        if matches!(action, TranscriptAction::File { .. })
            && let Some(captured) = diff_view::captured_file_action(open, &input.block)
        {
            return Ok(captured);
        }
        Ok(action)
    }

    fn validate_input(&mut self, input: &DocumentInput) -> Result<&mut OpenPresentation> {
        self.flush_document()?;
        input.validate()?;
        let open = self
            .open
            .as_mut()
            .context("session presentation is not open")?;
        ensure!(
            input.document == open.transcript_id
                && input.revision <= open.sections.document.document.revision(),
            "transcript input revision changed"
        );
        let sequence = open
            .input
            .get_mut(&input.view)
            .context("unknown transcript view")?;
        ensure!(
            input.sequence > *sequence,
            "stale transcript input sequence"
        );
        let block = open
            .sections
            .document
            .document
            .block(&input.block)
            .context("transcript input block disappeared")?;
        // These targets name the same tool, child, or destination across refreshes. A changed
        // Markdown destination gets a new identity even when its label and position stay put.
        let stable_target = input.action == "activate"
            && input.target.as_ref().is_some_and(|target| {
                let action = open.action.get(target);
                block.metadata.target.iter().any(|candidate| {
                    if &candidate.id != target {
                        return false;
                    }
                    match action {
                        Some(TranscriptAction::SourceLine { .. }) => block
                            .text
                            .row(candidate.range.start.row)
                            .is_some_and(|row| row.is_char_boundary(input.position.column)),
                        Some(
                            TranscriptAction::Tool { .. }
                            | TranscriptAction::Agent { .. }
                            | TranscriptAction::AgentExchange { .. }
                            | TranscriptAction::Url { .. },
                        ) => true,
                        _ => false,
                    }
                })
            });
        if input.revision == open.sections.document.document.revision() {
            let row = block
                .text
                .row(input.position.row)
                .context("transcript input row disappeared")?;
            ensure!(
                row.is_char_boundary(input.position.column),
                "transcript input column changed"
            );
            let target = block.target_at(input.position);
            ensure!(
                input.target.as_ref() == target,
                "transcript input target changed"
            );
        } else {
            ensure!(stable_target, "transcript input revision changed");
        }
        *sequence = input.sequence;
        Ok(open)
    }

    fn navigate_prompt(
        &mut self,
        input: DocumentInput,
        previous: bool,
    ) -> Result<serde_json::Value> {
        let open = self.validate_input(&input)?;
        let current = open
            .transcript
            .document
            .block_index(&input.block)
            .context("transcript block disappeared")?;
        let mut prompt = open
            .entry
            .values()
            .flat_map(|entry| &entry.prompt)
            .filter_map(|id| {
                open.transcript
                    .document
                    .block_index(id)
                    .map(|index| (index, id))
            })
            .collect::<Vec<_>>();
        prompt.sort_by_key(|(index, _)| *index);
        let selected = if previous {
            prompt
                .iter()
                .rev()
                .find(|(index, _)| *index < current)
                .or_else(|| prompt.first())
        } else {
            prompt
                .iter()
                .find(|(index, _)| *index > current)
                .or_else(|| prompt.last())
        };
        Ok(
            serde_json::json!({"input":input,"anchor":selected.map(|(_, id)| forge_buffer::block::BlockAnchor {
                block:(*id).clone(),position:forge_buffer::block::TextPosition {row:0,column:0}
            })}),
        )
    }

    pub fn begin_submission(
        &mut self,
        document: &DocumentId,
        token: u64,
        text: &str,
    ) -> Result<()> {
        ensure!(!text.trim().is_empty(), "prompt requires nonempty text");
        let open = OpenPresentation::document_mut(&mut self.open, document)?;
        ensure!(
            open.pending_submission.is_none(),
            "prompt submission is already pending"
        );
        ensure!(
            token > open.submission_sequence && token <= forge_buffer::MAX_COUNTER,
            "prompt submission token is stale or invalid"
        );
        open.submission_sequence = token;
        open.pending_submission = Some(token);
        open.accepted_submission = None;
        Ok(())
    }

    pub fn complete_submission(
        &mut self,
        document: &DocumentId,
        token: u64,
        admitted: bool,
    ) -> Result<Option<serde_json::Value>> {
        let Some(open) = self.open.as_mut() else {
            return Ok(None);
        };
        if &open.transcript_id != document || open.pending_submission != Some(token) {
            return Ok(None);
        }
        open.pending_submission = None;
        if !admitted {
            return Ok(None);
        }
        open.accepted_submission = Some(token);
        Ok(Some(
            serde_json::json!({"document":document,"token":token,"state":"accepted"}),
        ))
    }

    pub fn retract_submission(
        &mut self,
        document: &DocumentId,
        token: u64,
    ) -> Result<Option<serde_json::Value>> {
        let Some(open) = self.open.as_mut() else {
            return Ok(None);
        };
        if &open.transcript_id != document || open.accepted_submission != Some(token) {
            return Ok(None);
        }
        open.accepted_submission = None;
        Ok(Some(
            serde_json::json!({"document":document,"token":token,"state":"retracted"}),
        ))
    }

    pub fn close(&mut self, document: &DocumentId) -> Result<()> {
        if let Some(open) = self.open.as_mut()
            && let Some(output) = open.output.get_mut(document)
        {
            output.close()?;
            open.output.remove(document);
            return Ok(());
        }
        let open = OpenPresentation::document_mut(&mut self.open, document)?;
        for output in open.output.values_mut() {
            output.close()?;
        }
        self.open = None;
        Ok(())
    }

    pub fn close_all(&mut self) -> Result<()> {
        if let Some(open) = &self.open {
            self.close(&open.transcript_id.clone())?;
        }
        Ok(())
    }

    pub fn export_tool(
        &mut self,
        document: &DocumentId,
        trace: std::sync::Arc<crate::trace::TraceStore>,
        session_id: &str,
    ) -> Result<std::path::PathBuf> {
        self.open
            .as_mut()
            .context("session presentation is not open")?
            .output
            .get_mut(document)
            .context("unknown tool output document")?
            .export(trace, session_id)
    }

    fn document(&self, document: &DocumentId) -> Result<&OpenPresentation> {
        let open = self
            .open
            .as_ref()
            .context("session presentation is not open")?;
        ensure!(
            &open.transcript_id == document,
            "transcript document identity changed"
        );
        Ok(open)
    }

    fn project_patch(&mut self, patch: &TimelinePatch) {
        self.project_patch_with_settlements(patch, &HashSet::new());
    }

    fn project_patch_with_settlements(&mut self, patch: &TimelinePatch, settled: &HashSet<String>) {
        if patch.is_empty() {
            return;
        }
        let now_ms = self.clock.now_ms();
        let Some(open) = self.open.as_mut() else {
            return;
        };
        if open.failure.is_some() {
            return;
        }
        let staging_changed =
            open.staging
                .update_history(&self.timeline, &patch.operation, settled);
        let response_layout_changed = patch.operation.iter().any(|operation| match operation {
            TimelineOperation::ToolOutput { .. }
            | TimelineOperation::ToolOutputReplaced { .. }
            | TimelineOperation::ToolLifecycle { .. }
            | TimelineOperation::ClockPaused { .. }
            | TimelineOperation::AgentWait { .. }
            | TimelineOperation::ExchangeUsage { .. } => false,
            TimelineOperation::Message { layout_changed, .. } => *layout_changed,
            TimelineOperation::Insert { entry, .. } | TimelineOperation::Replace { entry, .. } => {
                entry.changed_exchange.is_none()
                    && matches!(
                        entry.detail,
                        crate::timeline::stream::EntryDetail::Exchange { .. }
                    )
            }
            TimelineOperation::Remove { .. } => true,
        });
        let unsettled = (response_layout_changed
            || (open.history.is_some() && patch.operation.is_empty()))
        .then(|| open.recent_response_window(&self.timeline));
        let applied = if open.saved_agent_scope {
            reflow(
                open,
                &self.timeline,
                self.timeline.revision(),
                now_ms,
                self.heading_display,
            )
        } else if open.agent_scope.is_some() {
            if patch.operation.iter().all(|operation| {
                matches!(
                    operation,
                    TimelineOperation::ToolOutput { .. }
                        | TimelineOperation::ToolOutputReplaced { .. }
                        | TimelineOperation::ToolLifecycle { .. }
                        | TimelineOperation::ClockPaused { .. }
                        | TimelineOperation::AgentWait { .. }
                        | TimelineOperation::ExchangeUsage { .. }
                        | TimelineOperation::Message { .. }
                ) || matches!(
                    operation,
                    TimelineOperation::Replace {
                        entry: crate::timeline::stream::EntryPublication {
                            detail: crate::timeline::stream::EntryDetail::Status { .. },
                            ..
                        },
                        ..
                    } | TimelineOperation::Replace {
                        entry: crate::timeline::stream::EntryPublication {
                            changed_exchange: Some(_),
                            ..
                        },
                        ..
                    }
                )
            }) {
                let filtered: Vec<_> = patch
                    .operation
                    .iter()
                    .filter(|operation| match operation {
                        TimelineOperation::ToolOutput {
                            entry_id,
                            exchange_id,
                            call,
                            ..
                        }
                        | TimelineOperation::ToolOutputReplaced {
                            entry_id,
                            exchange_id,
                            call,
                            ..
                        } => open
                            .tool_display(entry_id, exchange_id, call)
                            .is_some_and(|id| open.sections.nodes.tool.contains_key(&id)),
                        TimelineOperation::Message { exchange_id, .. }
                        | TimelineOperation::ExchangeUsage { exchange_id, .. }
                        | TimelineOperation::ToolLifecycle { exchange_id, .. } => {
                            open.transcript.entry_position(exchange_id).is_some()
                        }
                        TimelineOperation::Replace { entry, .. } => entry
                            .changed_exchange
                            .as_deref()
                            .is_some_and(|owner| open.transcript.entry_position(owner).is_some()),
                        _ => false,
                    })
                    .collect();
                apply_projection(
                    open,
                    &self.timeline,
                    patch,
                    filtered.iter().copied(),
                    unsettled.as_deref(),
                    now_ms,
                    self.heading_display,
                )
            } else {
                reflow(
                    open,
                    &self.timeline,
                    self.timeline.revision(),
                    now_ms,
                    self.heading_display,
                )
            }
        } else {
            apply_projection(
                open,
                &self.timeline,
                patch,
                patch.operation.iter().filter(|operation| {
                    !matches!(operation, TimelineOperation::Remove { id, .. } if settled.contains(id))
                }),
                unsettled.as_deref(),
                now_ms,
                self.heading_display,
            )
        };
        if let Err(error) = applied.and_then(|()| {
            if staging_changed {
                open.refresh_staging(&self.timeline)?;
            }
            Ok(())
        }) {
            open.failure = Some(format!("{error:#}"));
            open.pending.clear();
            open.pending_bytes = 0;
        }
    }
}

/// Identify unanalysed sources without inspecting their potentially large bodies.
fn syntax_pending(open: &OpenPresentation) -> bool {
    open.action.iter().any(|(target, action)| {
        matches!(action, TranscriptAction::Diff { syntax: true, .. })
            && !open.syntax_done.contains(target)
            && !open.diff.root.contains_key(target)
            && open.sections.expansion(&target.0) == Some(true)
    }) || open.syntax.keys().any(|target| !open.syntax_done.contains(target))
}

fn entry_presentation(projected: &mut ProjectedEntry) -> EntryPresentation {
    EntryPresentation {
        streams: HashMap::new(),
        order: projected.order,
        prompt: projected.prompt.clone(),
        response: projected
            .entry
            .block
            .iter()
            .filter(|block| {
                block.metadata.node.as_ref().is_some_and(|node| {
                    node.kind == forge_buffer::node::NodeKind::Message
                        && node.lifecycle == forge_buffer::node::NodeLifecycle::Live
                })
            })
            .map(|block| block.id.clone())
            .collect(),
        response_exchange: response_exchange(projected),
        response_tail: projected.response_tail.take(),
        checklist_tail: projected.checklist_tail.take(),
        activity_tail: projected.activity_tail.take(),
        target: projected.action.keys().cloned().collect(),
        syntax: projected.syntax.keys().cloned().collect(),
        tool: projected.tool.keys().cloned().collect(),
        activity: super::projection::ActivityHeadings {
            tool_group: std::mem::take(&mut projected.tool_groups),
            exchange: std::mem::take(&mut projected.exchange_headings),
        },
        message_tail: std::mem::take(&mut projected.message_tail),
    }
}

fn response_exchange(projected: &ProjectedEntry) -> Option<bool> {
    let mut exchange = false;
    for block in &projected.entry.block {
        if block.metadata.transcript_exchange.as_deref() != Some(projected.entry.id.as_str()) {
            continue;
        }
        exchange = true;
        if block
            .metadata
            .layout
            .as_ref()
            .and_then(|layout| layout.marker.as_ref())
            .is_some_and(|marker| marker.capture == "ForgeHarnessResponse")
        {
            return Some(true);
        }
    }
    exchange.then_some(false)
}

/// Keep the newest exchange and the two preceding exchanges with a final response open.
fn indexed_response_window<'entry>(
    mut live: Vec<String>,
    mut saved: impl Iterator<Item = (&'entry str, bool)>,
) -> Vec<String> {
    if live.is_empty()
        && let Some((last, _)) = saved.next()
    {
        live.push(last.to_owned());
    }
    for (id, response) in saved {
        if live.len() >= 3 {
            break;
        }
        if response && !live.iter().any(|active| active == id) {
            live.push(id.to_owned());
        }
    }
    live
}

fn settle_responses(projected: &mut ProjectedEntry) {
    for block in &mut projected.entry.block {
        super::message::settle(block);
    }
}

fn settle_indexed_responses(projected: &mut [ProjectedEntry], live: Vec<String>) -> Vec<String> {
    let unsettled = indexed_response_window(
        live,
        projected.iter().rev().filter_map(|projection| {
            let id = projection.entry.id.as_str();
            response_exchange(projection).map(|response| (id, response))
        }),
    );
    for projection in projected {
        if !unsettled.contains(&projection.entry.id) {
            settle_responses(projection);
        }
    }
    unsettled
}

/// Create a read-only snapshot through the live transcript's section projection.
pub(crate) fn preview_snapshot(
    session_id: &str,
    mut projected: Vec<ProjectedEntry>,
) -> Result<BufferSnapshot> {
    settle_indexed_responses(&mut projected, Vec::new());
    let document = DocumentId("session-preview".into());
    let mut source = TranscriptDocument::initialize(
        document.clone(),
        session_id.to_owned(),
        0,
        projected
            .into_iter()
            .map(|projection| projection.entry)
            .collect(),
    )?;
    super::sections::SectionProjection::new(&mut source, document)?
        .document
        .snapshot()
}

/// Render a longer saved message through the indexed text renderer.
pub(crate) fn saved_text_page(
    block: &mut forge_buffer::block::BufferBlock,
    body: &DocumentTextBody,
    width: &WidthProfile,
) -> Result<()> {
    *block = project_indexed_text(block, body, width, &Default::default())?.block;
    Ok(())
}

/// Replace the reserved detail block with the loaded saved Markdown.
pub(crate) fn saved_summary_page(
    block: &mut [forge_buffer::block::BufferBlock],
    heading: usize,
    text: &str,
    more: bool,
    width: &WidthProfile,
) -> Result<()> {
    let (head, tail) = block.split_at_mut(heading + 1);
    let heading = &mut head[heading];
    let body = tail.first_mut().context("saved summary body is missing")?;
    *body = project_indexed_summary(body, text, width, &Default::default())?.block;
    heading.metadata.node.as_mut().context("saved summary heading has no node")?.more = more;
    for fold in &mut heading.metadata.fold {
        if fold.end.block == body.id {
            fold.end.position.row = body.text.row_count();
        }
    }
    Ok(())
}

/// Select the newest exchange before checking its metrics, so older speeds cannot leak forward.
fn timeline_speed(timeline: &TimelineStream, agent: Option<&str>) -> Option<String> {
    let exchange = match agent {
        Some(run_id) => timeline.agent_exchanges(run_id)?.next_back()?,
        None => timeline.latest_root_exchange()?,
    };
    super::projection::exchange_speed(exchange)
}

/// Find when a running elapsed label of `source` next shows a new value.
fn activity_label_due<'source>(
    open: &OpenPresentation,
    source: impl IntoIterator<Item = &'source TimelineEntry>,
    now_ms: i64,
) -> Option<i64> {
    let mut due = super::duration::LabelDue::default();
    for entry in source {
        if open.agent_scope.is_none() {
            super::status::StatusProjection::label_due(entry, now_ms, &mut due);
        }
        let entry_id = entry.id();
        super::projection::timing_label_due(
            entry,
            now_ms,
            &open.sections.nodes.tool,
            &open.display,
            |exchange_id| activity_headings(open, &entry_id, exchange_id),
            &mut due,
        );
    }
    due.due_ms()
}

fn activity_headings<'projection>(
    open: &'projection OpenPresentation,
    entry_id: &str,
    exchange_id: &str,
) -> Option<(
    &'projection str,
    &'projection super::projection::ActivityHeadings,
)> {
    let owner = if open.agent_scope.is_some() {
        exchange_id
    } else {
        entry_id
    };
    open.entry
        .get_key_value(owner)
        .map(|(id, entry)| (id.as_str(), &entry.activity))
}

fn refresh_activity<'source>(
    open: &mut OpenPresentation,
    source: impl IntoIterator<Item = &'source TimelineEntry>,
    now_ms: i64,
    heading_display: HeadingDisplay,
) -> Result<()> {
    let width = open
        .transcript
        .views
        .profile()
        .unwrap_or(&open.last_width)
        .clone();
    let mut blocks = Vec::new();
    let mut status = Vec::new();
    for entry in source {
        if open.agent_scope.is_none() && matches!(entry, TimelineEntry::Status { .. }) {
            if open.batch_section_refresh {
                open.status_refresh_pending = true;
            } else {
                status.push(super::status::StatusProjection::render(
                    entry, &width, now_ms,
                )?);
            }
        }
        let entry_id = entry.id();
        blocks.extend(super::projection::timing_blocks(
            entry,
            super::projection::TimingProjection {
                width: &width,
                now_ms,
                heading_display,
            },
            &open.transcript.document,
            &open.sections.nodes,
            &open.display,
            |exchange_id| activity_headings(open, &entry_id, exchange_id),
        )?);
    }
    let mut patches = Vec::new();
    for block in blocks {
        if let Some(patch) = open.transcript.append(block)? {
            patches.push(patch);
        }
    }
    retain_patches(open, patches)?;
    for update in status {
        open.status.apply(update)?;
    }
    Ok(())
}

enum InlineOutputChange {
    Expansion(bool),
    Replacement,
}

fn render_inline_output(
    open: &mut OpenPresentation,
    call_id: &super::identity::DisplayId,
    change: InlineOutputChange,
    limit: usize,
    now_ms: i64,
) -> Result<()> {
    use forge_buffer::identity::BlockId;
    let expanded = match change {
        InlineOutputChange::Expansion(expanded) => expanded,
        InlineOutputChange::Replacement => true,
    };
    let source = open
        .sections
        .nodes
        .tool
        .get_mut(call_id)
        .context("inline tool source is missing")?;
    let heading_id = BlockId(format!("{call_id}:tool"));
    let previous_heading = open
        .transcript
        .document
        .block(&heading_id)
        .context("inline heading is missing")?;
    let was_expanded = previous_heading
        .metadata
        .node
        .as_ref()
        .is_some_and(|node| node.expansion == Some(true));
    if expanded {
        source.load_check_log();
    }
    let owner = source.owner().to_owned();
    let (call, captured) = source
        .header()
        .context("inline tool heading source is missing")?;
    let layout = previous_heading.metadata.layout.clone();
    let width = open.transcript.views.profile().unwrap_or(&open.last_width);
    let renderer = super::transcript::TranscriptRenderer::new(super::projection::heading_width(
        width,
        previous_heading,
    ))?;
    let mut tool_heading = crate::buffer::transcript::ToolHeading::of(
        call,
        crate::turn::ToolInstant {
            wall_ms: now_ms,
            active_ms: captured.active_ms,
        },
        expanded,
    );
    if let Some(state) = source.heading_state() {
        tool_heading.state = state;
    }
    let mut heading = renderer.tool_header(
        heading_id,
        previous_heading.metadata.target[0].id.clone(),
        tool_heading,
    )?;
    heading.metadata.layout = layout.clone();
    heading.metadata.fold = previous_heading.metadata.fold.clone();
    heading.metadata.node = previous_heading.metadata.node.clone();
    heading.metadata.transcript_exchange = previous_heading.metadata.transcript_exchange.clone();
    let body_layout = layout.map(|mut layout| {
        layout.marker = None;
        layout
    });
    let chunks = if expanded {
        source.inline_prefix_chunks(limit)?
    } else {
        1
    };
    if let Some(node) = &mut heading.metadata.node {
        node.more = expanded && (chunks < source.inline_chunks()?);
        node.resolve(Some(expanded));
    }
    let identity = |chunk| {
        BlockId(if chunk == 0 {
            format!("{call_id}:preview")
        } else {
            format!("{call_id}:output:{chunk}")
        })
    };
    let hidden_id = BlockId(format!("{call_id}:hidden"));
    let removed_chunks = open
        .transcript
        .document
        .block_index(&hidden_id)
        .context("inline hidden anchor is missing")?
        - open
            .transcript
            .document
            .block_index(&identity(0))
            .context("inline body anchor is missing")?;
    let first_chunk =
        if expanded && was_expanded && matches!(change, InlineOutputChange::Expansion(_)) {
            removed_chunks.min(chunks)
        } else {
            0
        };
    let mut retired_target = HashSet::new();
    for chunk in first_chunk..removed_chunks {
        let block = open
            .transcript
            .document
            .block(&identity(chunk))
            .context("inline body is missing")?;
        retired_target.extend(block.metadata.target.iter().map(|target| target.id.clone()));
    }
    let previous_hidden = open
        .transcript
        .document
        .block(&hidden_id)
        .context("inline hidden counter is missing")?;
    retired_target.extend(
        previous_hidden
            .metadata
            .target
            .iter()
            .map(|target| target.id.clone()),
    );
    let mut body = Vec::new();
    for chunk in first_chunk..chunks {
        let mut block = if !expanded && call.kind == "check" {
            forge_buffer::block::BufferBlock {
                id: identity(chunk),
                text: Default::default(),
                metadata: Default::default(),
            }
        } else {
            renderer.tool_body(call_id, source, expanded, chunk)?
        };
        block.metadata.layout = body_layout.clone();
        body.push(block);
    }
    let mut hidden = if !expanded && call.kind == "check" {
        forge_buffer::block::BufferBlock {
            id: BlockId(format!("{call_id}:hidden")),
            text: Default::default(),
            metadata: Default::default(),
        }
    } else {
        renderer.tool_hidden(call_id, source, expanded)?
    };
    hidden.metadata.layout = body_layout;
    let target = body
        .iter()
        .chain(std::iter::once(&hidden))
        .flat_map(|block| block.metadata.target.iter().map(|target| target.id.clone()))
        .collect::<Vec<_>>();
    let mut changes = vec![TranscriptChange::Block {
        block: (heading).into(),
    }];
    if !body.is_empty() || first_chunk < removed_chunks {
        changes.push(TranscriptChange::ToolBody {
            owner: owner.clone(),
            node: forge_buffer::identity::FoldId(format!("{call_id}:tool")),
            anchor: if first_chunk < removed_chunks {
                identity(first_chunk)
            } else {
                hidden_id
            },
            removed: removed_chunks - first_chunk,
            block: body,
        });
    }
    changes.push(TranscriptChange::Block {
        block: (hidden).into(),
    });
    let patches = match open.transcript.tool_layout(changes) {
        Ok(patches) => patches,
        Err(failure) => {
            let diagnostic = format!("{failure:#}");
            open.failure = Some(diagnostic.clone());
            return Err(super::TranscriptProjectionFailure::new(diagnostic).into());
        }
    };
    for target in &retired_target {
        open.action.remove(target);
    }
    for target in &target {
        open.action
            .insert(target.clone(), TranscriptAction::Tool { call_id: *call_id });
    }
    let entry = open
        .entry
        .get_mut(&owner)
        .context("inline entry owner is missing")?;
    entry
        .target
        .retain(|target| !retired_target.contains(target));
    entry.target.extend(target);
    let node = format!("{call_id}:tool");
    if expanded {
        open.sections.nodes.tool_limit.insert(node, limit);
    } else {
        open.sections.nodes.tool_limit.remove(&node);
    }
    let _ = patches;
    Ok(())
}

/// Advance a reply's comparison without loading the surrounding exchange or consulting the worktree.
fn advance_suggestion(open: &mut OpenPresentation, identity: &str) -> Result<bool> {
    let Some(id) = open.sections.nodes.anchor(identity).cloned() else { return Ok(false) };
    let Some(previous) = open.transcript.document.block(&id) else { return Ok(false) };
    let Some(section) = previous.metadata.section.iter()
        .find(|section| section.id.0 == identity && section.more && section.id.0 != id.0)
    else { return Ok(false) };
    if !open.excerpts.suggestion.contains_key(&id) {
        return Ok(false);
    }
    let syntax = open.syntax.get(&TargetId(format!("{}:markdown-syntax", id.0)))
        .context("missing suggestion source")?;
    let message = syntax.message.as_deref().context("missing suggestion reply")?;
    let width = open.transcript.views.profile().unwrap_or(&open.last_width);
    let extent = usize::try_from(section.revision)?.checked_add(1).context("suggestion extent overflow")?;
    let prior = open.excerpts.suggestion_extent.insert(id.clone(), extent);
    let result = super::projection::reproject_message(
        previous, message, Some(syntax.role), syntax.indent, width, &open.excerpts,
    ).and_then(|projected| install_indexed_body(open, projected, None));
    if let Err(error) = result {
        open.excerpts.suggestion_extent.insert(id.clone(), prior.unwrap_or(1));
        open.excerpts.suggestion_stream.lock().unwrap().remove(&id);
        return Err(error);
    }
    Ok(true)
}

fn render_indexed_text(open: &mut OpenPresentation, identity: &str, more: bool) -> Result<bool> {
    let id = BlockId(identity.to_owned());
    let Some(history) = open.history.as_mut() else {
        return Ok(false);
    };
    let Some(source) = history.text_body.get_mut(&id) else {
        return Ok(false);
    };
    if more {
        if !source.has_more() {
            return Ok(false);
        }
        *source = source.load_more(&history.root)?;
    } else if !source.release_prefix() {
        return Ok(false);
    }
    let previous = open
        .transcript
        .document
        .block(&id)
        .context("authored body is missing")?;
    let width = open.transcript.views.profile().unwrap_or(&open.last_width);
    let rendered = project_indexed_text(previous, source, width, &open.excerpts)?;
    install_indexed_body(open, rendered, None)?;
    Ok(true)
}

/// Resolve suggestion targets for saved response bodies from the fully loaded
/// prompt body of the same exchange, so a reopened timeline previews the same
/// suggestion without reading turn or event rows.
fn record_indexed_suggestions(
    excerpts: &mut super::source_excerpt::ExcerptCache,
    text_body: &HashMap<BlockId, DocumentTextBody>,
    blocks: &[forge_buffer::block::BufferBlock],
) {
    let mut prompts = HashMap::new();
    for block in blocks {
        if let Some(body) = text_body.get(&block.id)
            && matches!(body.role, DocumentTextRole::Prompt)
            && !body.has_more()
            && let Some(exchange) = &block.metadata.transcript_exchange
            && let Ok(text) = body.text()
        {
            prompts.insert(exchange.as_str(), text);
        }
    }
    for block in blocks {
        let Some(body) = text_body.get(&block.id) else {
            continue;
        };
        if !matches!(body.role, DocumentTextRole::Response) {
            continue;
        }
        let Some(prompt) = block
            .metadata
            .transcript_exchange
            .as_deref()
            .and_then(|exchange| prompts.get(exchange))
        else {
            continue;
        };
        if let Some(target) = forge_buffer::suggestion::SuggestionTarget::resolve(prompt, None) {
            excerpts.suggestion.insert(block.id.clone(), Arc::new(target));
        }
    }
}

fn project_indexed_text(
    previous: &forge_buffer::block::BufferBlock,
    body: &DocumentTextBody,
    width: &WidthProfile,
    excerpts: &super::source_excerpt::ExcerptCache,
) -> Result<super::projection::ProjectedMessage> {
    use super::projection::MarkdownRole;

    let indent = previous
        .metadata
        .layout
        .as_ref()
        .map_or(2, |layout| layout.indent);
    let role = match body.role {
        DocumentTextRole::Prompt => None,
        DocumentTextRole::Response => Some(MarkdownRole::Response),
        DocumentTextRole::Commentary => Some(MarkdownRole::Commentary),
    };
    let mut rendered = if let Some(label) = body.access_label.as_deref() {
        let renderer = super::transcript::TranscriptRenderer::new(width)?;
        let mut block =
            renderer.prompt_with_access(previous.id.clone(), body.text()?, Some(label))?;
        block.metadata.node.clone_from(&previous.metadata.node);
        block
            .metadata
            .transcript_exchange
            .clone_from(&previous.metadata.transcript_exchange);
        block
            .metadata
            .prompt_input_id
            .clone_from(&previous.metadata.prompt_input_id);
        super::layout::materialize(&mut block)?;
        super::message::prepare(&mut block, width)?;
        super::projection::ProjectedMessage {
            block,
            action: HashMap::new(),
            syntax: HashMap::new(),
            message_tail: None,
        }
    } else {
        super::projection::reproject_message(previous, body.text()?, role, indent, width, excerpts)?
    };
    if let Some(node) = &mut rendered.block.metadata.node {
        node.more = body.has_more();
    }
    Ok(rendered)
}

fn render_indexed_summary(
    open: &mut OpenPresentation,
    session_id: &str,
    identity: &str,
    more: bool,
) -> Result<bool> {
    let session_id = open.saved_agent_session().unwrap_or(session_id);
    let Some(history) = open.history.as_ref().filter(|_| {
        identity.starts_with("notice:")
            || identity.starts_with("compaction:")
            || identity.ends_with(":start")
            || identity.ends_with(":origin")
            || identity.ends_with(":prompt")
    }) else {
        return Ok(false);
    };
    let heading_id = BlockId(identity.to_owned());
    if open
        .transcript
        .document
        .block(&BlockId(format!("{identity}:summary")))
        .is_none()
    {
        return Ok(false);
    }
    let loaded = history.body.get(identity);
    let offset = match loaded {
        None => 0,
        Some(loaded) if more => {
            let Some(offset) = loaded.next_offset else {
                return Ok(false);
            };
            offset
        }
        Some(_) => return Ok(false),
    };
    let page = SqliteStore::indexed_transcript_body(
        &history.root,
        session_id,
        &heading_id,
        offset,
        super::sections::PAGE_BYTES,
    )?
    .context("retained summary is outside the visible transcript")?;
    let bytes = loaded.map_or_else(Vec::new, |loaded| loaded.bytes.clone());
    install_indexed_summary_page(open, identity, bytes, page)?;
    Ok(true)
}

fn install_indexed_summary_page(
    open: &mut OpenPresentation,
    identity: &str,
    mut bytes: Vec<u8>,
    page: DocumentBodyPage,
) -> Result<()> {
    let heading_id = BlockId(identity.to_owned());
    let summary_id = BlockId(format!("{identity}:summary"));
    let previous = open
        .transcript
        .document
        .block(&summary_id)
        .context("retained summary body is missing")?;
    bytes.extend_from_slice(&page.bytes);
    let text = DocumentBodyPage::visible_text(&bytes, page.next_offset.is_some())?;
    let width = open.transcript.views.profile().unwrap_or(&open.last_width);
    let rendered = project_indexed_summary(previous, text, width, &open.excerpts)?;
    let mut heading = open
        .transcript
        .document
        .block(&heading_id)
        .context("retained summary heading is missing")?
        .clone();
    heading
        .metadata
        .node
        .as_mut()
        .context("retained summary heading has no node")?
        .more = page.next_offset.is_some();
    install_indexed_body(open, rendered, Some(heading))?;
    let history = open.history.as_mut().expect("indexed history is open");
    history.body.insert(
        identity.to_owned(),
        IndexedBodyPrefix {
            bytes: if page.next_offset.is_some() {
                bytes
            } else {
                Vec::new()
            },
            next_offset: page.next_offset,
        },
    );
    Ok(())
}

fn project_indexed_summary(
    previous: &forge_buffer::block::BufferBlock,
    text: &str,
    width: &WidthProfile,
    excerpts: &super::source_excerpt::ExcerptCache,
) -> Result<super::projection::ProjectedMessage> {
    let indent = previous.metadata.layout.as_ref().map_or(2, |layout| layout.indent);
    super::projection::reproject_message(
        previous, text, Some(super::projection::MarkdownRole::Detail), indent, width, excerpts,
    )
}

fn release_indexed_summary(open: &mut OpenPresentation, identity: &str) -> Result<()> {
    let Some(history) = open.history.as_mut() else {
        return Ok(());
    };
    if history.body.remove(identity).is_none() {
        return Ok(());
    }
    let heading = open
        .transcript
        .document
        .block(&BlockId(identity.to_owned()))
        .context("retained summary heading is missing")?;
    let mut heading = heading.clone();
    heading
        .metadata
        .node
        .as_mut()
        .context("retained summary heading has no node")?
        .more = true;
    let body = open
        .transcript
        .document
        .block(&BlockId(format!("{identity}:summary")))
        .context("retained summary body is missing")?;
    let mut block = body.clone();
    block.text = Default::default();
    block.metadata.decoration.clear();
    block.metadata.target.clear();
    install_indexed_body(
        open,
        super::projection::ProjectedMessage {
            block,
            action: HashMap::new(),
            syntax: HashMap::new(),
            message_tail: None,
        },
        Some(heading),
    )
}

fn install_indexed_body(
    open: &mut OpenPresentation,
    rendered: super::projection::ProjectedMessage,
    heading: Option<forge_buffer::block::BufferBlock>,
) -> Result<()> {
    let id = &rendered.block.id;
    let previous = open
        .transcript
        .document
        .block(id)
        .context("indexed body is missing")?;
    let retired = previous
        .metadata
        .target
        .iter()
        .map(|target| target.id.clone())
        .collect::<Vec<_>>();
    let owner = open
        .transcript
        .block_owner(id)
        .context("indexed body has no entry")?;
    let entry = open
        .entry
        .get_mut(owner)
        .context("indexed entry is missing")?;
    let syntax = TargetId(format!("{}:markdown-syntax", id.0));
    let changes = heading
        .into_iter()
        .chain([rendered.block])
        .map(|block| TranscriptChange::Block {
            block: Box::new(block),
        })
        .collect();
    open.transcript.tool_layout(changes)?;
    for target in &retired {
        open.action.remove(target);
        entry.target.remove(target);
    }
    entry.target.extend(rendered.action.keys().cloned());
    open.action.extend(rendered.action);
    open.syntax.remove(&syntax);
    open.syntax_done.remove(&syntax);
    open.syntax_in_flight.remove(&syntax);
    entry.syntax.remove(&syntax);
    entry.syntax.extend(rendered.syntax.keys().cloned());
    open.syntax.extend(rendered.syntax);
    Ok(())
}

fn exclude_live_exchanges(timeline: &TimelineStream, page: &mut DocumentPage) {
    let live: HashSet<&str> = timeline
        .entry_list()
        .iter()
        .filter_map(|entry| match entry {
            TimelineEntry::Exchange { exchange, .. } => Some(exchange.id.as_str()),
            _ => None,
        })
        .collect();
    page.entries.retain(|entry| {
        !entry.entry.block.iter().any(|block| {
            block
                .metadata
                .transcript_exchange
                .as_deref()
                .is_some_and(|exchange| live.contains(exchange))
        })
    });
}

/// Rewrap only the authored blocks already materialized in the indexed document.
fn reflow_indexed_markdown(open: &mut OpenPresentation, width: &WidthProfile) -> Result<()> {
    let Some(history) = open.scoped_saved_history() else {
        return Ok(());
    };
    let mut replacement = Vec::new();
    for (id, body) in &history.text_body {
        if matches!(
            body.role,
            DocumentTextRole::Response | DocumentTextRole::Commentary
        ) && let Some(block) = open.transcript.document.block(id)
        {
            replacement.push(project_indexed_text(block, body, width, &open.excerpts)?);
        }
    }
    for rendered in replacement {
        install_indexed_body(open, rendered, None)?;
    }
    Ok(())
}

fn reflow(
    open: &mut OpenPresentation,
    timeline: &TimelineStream,
    timeline_revision: u64,
    now_ms: i64,
    heading_display: HeadingDisplay,
) -> Result<()> {
    let source = match open.agent_scope.as_deref() {
        None => timeline
            .entry_list()
            .iter()
            .filter(|entry| {
                open.history.as_ref().is_none_or(|history| match entry {
                    TimelineEntry::Status { .. } | TimelineEntry::Exchange { .. } => true,
                    TimelineEntry::AgentLifecycle { .. } => false,
                    _ => {
                        let id = entry.id();
                        !history.entries.contains(&id)
                            && open.transcript.entry_position(&id).is_some()
                    }
                })
            })
            .map(ProjectionSource::Entry)
            .collect::<Vec<_>>(),
        Some(run_id) => timeline
            .agent_exchanges(run_id)
            .into_iter()
            .flatten()
            .filter(|exchange| {
                !open.saved_agent_scope
                    || open
                        .history
                        .as_ref()
                        .is_none_or(|history| !history.entries.contains(&exchange.id))
            })
            .map(ProjectionSource::Exchange)
            .collect::<Vec<_>>(),
    };
    let width = open
        .transcript
        .views
        .profile()
        .unwrap_or(&open.last_width)
        .clone();
    if width != open.last_width {
        reflow_indexed_markdown(open, &width)?;
    }
    let mut projected = Vec::new();
    let mut status = super::status::StatusProjection::Unchanged;
    let unsettled = open.recent_response_window(timeline);
    let mut blocks = Vec::new();
    if let Some(history) = open.scoped_saved_history() {
        for id in open
            .transcript
            .entry_ids()
            .filter(|id| history.entries.contains(*id))
        {
            let source = open.transcript.source_entry(id)?;
            let mut block = source.block.into_iter().cloned().collect::<Vec<_>>();
            for block in &mut block {
                super::message::prepare(block, &width)?;
            }
            blocks.push(TranscriptEntry {
                id: source.id.to_owned(),
                block,
            });
        }
    }
    let preserved: Vec<_> = blocks.iter().map(|entry| entry.id.clone()).collect();
    let mut visible_entry = blocks
        .iter()
        .any(|entry| entry.block.iter().any(|block| block.text.row_count() > 0));
    for entry in source {
        if let ProjectionSource::Entry(state @ TimelineEntry::Status { .. }) = entry {
            if !open.batch_section_refresh {
                status = super::status::StatusProjection::render(state, &width, now_ms)?;
            }
            if state.active_comparison().is_none() {
                continue;
            }
        }
        let mut entry = project_with_options(
            entry,
            &width,
            now_ms,
            ProjectionOptions {
                excerpts: &open.excerpts,
                leading_separator: visible_entry,
                heading_display,
            },
            &open.sections.nodes.choice,
            &open.sections.nodes.tool_limit,
            &mut open.display,
        )?;
        if open.entry.contains_key(&entry.entry.id) {
            entry.require_workspace_preview()?;
        }
        open.diff.overlay(&open.transcript, &mut entry)?;
        if !unsettled.contains(&entry.entry.id) {
            settle_responses(&mut entry);
        }
        visible_entry |= entry
            .entry
            .block
            .iter()
            .any(|block| block.text.row_count() > 0);
        projected.push(entry);
    }
    let mut entry = HashMap::new();
    let mut action = HashMap::new();
    let mut syntax = HashMap::new();
    let mut tool = HashMap::new();
    for mut projection in projected {
        for tool in projection.tool.values_mut() {
            tool.own(&projection.entry.id);
        }
        entry.insert(
            projection.entry.id.clone(),
            entry_presentation(&mut projection),
        );
        action.extend(projection.action);
        syntax.extend(projection.syntax);
        tool.extend(projection.tool);
        blocks.push(projection.entry);
    }
    if open.history.is_some() && open.agent_scope.is_none() {
        blocks.sort_by_key(|entry| {
            open.transcript
                .entry_position(&entry.id)
                .unwrap_or(usize::MAX)
        });
    }
    let patch = open.transcript.replace_scope(blocks, timeline_revision)?;
    for id in preserved {
        if let Some(previous) = open.entry.remove(&id) {
            for target in &previous.target {
                if let Some(value) = open.action.remove(target) {
                    action.insert(target.clone(), value);
                }
                if let Some(value) = open.syntax.remove(target) {
                    syntax.insert(target.clone(), value);
                }
            }
            for call in &previous.tool {
                if let Some(value) = open.sections.nodes.tool.remove(call) {
                    tool.insert(*call, value);
                }
            }
            entry.insert(id, previous);
        }
    }
    for (id, output) in &mut tool {
        if let Some(mut previous) = open.sections.nodes.tool.remove(id)
            && previous.retain(output)
        {
            *output = previous;
        }
    }
    open.syntax_done.clear();
    open.syntax_in_flight.clear();
    open.entry = entry;
    open.action = action;
    open.syntax = syntax;
    open.sections.nodes.tool = tool;
    let staging_width_changed = open.last_width != width;
    open.last_width = width;
    open.unsettled_exchange = unsettled;
    retain_patches(open, patch)?;
    if open.batch_section_refresh {
        open.status_refresh_pending = true;
    } else if matches!(status, super::status::StatusProjection::Unchanged) {
        open.status.clear()?;
    } else {
        open.status.apply(status)?;
    }
    if staging_width_changed {
        open.refresh_staging(timeline)?;
    }
    Ok(())
}

fn apply_projection<'operation>(
    open: &mut OpenPresentation,
    timeline: &TimelineStream,
    patch: &TimelinePatch,
    operations: impl Iterator<Item = &'operation TimelineOperation> + Clone,
    unsettled: Option<&[String]>,
    now_ms: i64,
    heading_display: HeadingDisplay,
) -> Result<()> {
    let width = open
        .transcript
        .views
        .profile()
        .unwrap_or(&open.last_width)
        .clone();
    let mut projected = Vec::new();
    let mut status = Vec::new();
    let mut retired_comparison = None;
    let mut changed = Vec::new();
    let indexed_root = open.history.is_some() && open.agent_scope.is_none();
    let operations =
        operations.filter(|operation| !indexed_root || indexed_root_projects(timeline, operation));
    if let Some(unsettled) = unsettled.filter(|&unsettled| open.unsettled_exchange != unsettled) {
        for id in open
            .unsettled_exchange
            .iter()
            .filter(|id| !unsettled.contains(id))
        {
            let Some(entry) = open.entry.get_mut(id) else {
                continue;
            };
            for response in entry.response.drain(..) {
                if let Some(previous) = open.transcript.document.block(&response) {
                    let mut block = previous.clone();
                    super::message::settle(&mut block);
                    changed.push(TranscriptChange::Block {
                        block: block.into(),
                    });
                }
            }
        }
        open.unsettled_exchange = unsettled.to_vec();
    }
    let mut starts = Vec::new();
    for operation in operations.clone() {
        let mut rebuild_message = false;
        if let TimelineOperation::Message {
            index, entry_id, exchange_id, turn, item, block_id, message_kind, layout_changed, append, ..
        } = operation
            && message_kind.is_assistant_prose()
            && let Some(message) = timeline.projected_message(*index, exchange_id, turn, item)
        {
            let owner = if open.agent_scope.is_some() { exchange_id } else { entry_id };
            let id = BlockId(block_id.clone());
            let stream = open.entry.get(owner).and_then(|entry| entry.streams.get(&id)).copied();
            if message.state() == crate::turn::MessageState::Streaming {
                if !*layout_changed && let Some(delta) = append
                    && let Some(change) = streaming::extend(
                        open, owner, &id, message.text(), &delta.0, &width,
                    )?
                {
                    changed.push(change);
                    continue;
                }
                if *layout_changed || stream.is_some() || open.transcript.document.block(&id).is_none() {
                    starts.push((owner.clone(), id, message.text()));
                }
            }
            // A final classification, source correction or new global dependency restores
            // the canonical message and retires all of its continuation blocks atomically.
            rebuild_message = stream.is_some();
        }
        if let Some(change) = refresh_observed_user_prompt(open, timeline, operation, &width)? {
            changed.push(change);
            continue;
        }
        if !rebuild_message && let TimelineOperation::Message {
            index,
            entry_id,
            exchange_id,
            turn,
            block_id,
            layout_changed: true,
            ..
        } = operation
            && let Some(exchange) = timeline.projected_exchange(*index, exchange_id)
        {
            if let Some(changes) =
                append_first_response(open, entry_id, exchange, turn, block_id, &width)?
            {
                changed.extend(changes);
                continue;
            }
            let change = if entry_id != exchange_id
                && open.agent_scope.is_none()
                && timeline.projects_observed_exchange(*index, exchange_id)
            {
                first_observed_activity_message(open, entry_id, exchange, turn, block_id, &width)?
            } else if let Some(change) =
                classify_activity_commentary(open, entry_id, exchange, turn, block_id, &width)?
            {
                Some(change)
            } else {
                append_activity_message(open, entry_id, exchange, turn, block_id, &width)?
            };
            if let Some(change) = change {
                changed.push(change);
                continue;
            }
        }
        if let TimelineOperation::ExchangeUsage {
            index,
            entry,
            exchange_id,
        } = operation
            && let Some(exchange) = timeline.projected_exchange(*index, exchange_id)
        {
            let owner = if open.agent_scope.is_some() {
                exchange_id
            } else {
                &entry.id
            };
            if let Some(heading) = open
                .entry
                .get(owner)
                .and_then(|presentation| presentation.activity.exchange.get(&exchange.id))
                && let Some(previous) =
                    open.transcript
                        .document
                        .block(&forge_buffer::identity::BlockId(format!(
                            "{}:summary",
                            exchange.id
                        )))
            {
                let block = heading.refresh(
                    ConversationSection::whole(exchange),
                    previous,
                    &width,
                    now_ms,
                    heading_display,
                )?;
                changed.push(TranscriptChange::Block {
                    block: Box::new(block),
                });
                continue;
            }
        }
        if let TimelineOperation::ToolLifecycle {
            index,
            entry,
            exchange_id,
            call,
        } = operation
            && let Some(exchange) = timeline.projected_exchange(*index, exchange_id)
        {
            let owner = if open.agent_scope.is_some() {
                exchange_id
            } else {
                &entry.id
            };
            let retained_owner = owner.as_str() == exchange.id.as_str()
                || (open.agent_scope.is_none()
                    && timeline.projects_observed_exchange(*index, exchange_id));
            if let Some(changes) = update_file_change(
                open,
                owner,
                exchange,
                call,
                &width,
                now_ms,
                heading_display,
            )? {
                changed.extend(changes);
                continue;
            }
            if let Some(blocks) = refresh_tool_lifecycle(
                open,
                owner,
                exchange,
                call,
                &width,
                now_ms,
                heading_display,
            )? {
                changed.extend(blocks.map(|block| TranscriptChange::Block {
                    block: Box::new(block),
                }));
                continue;
            }
            if retained_owner
                && let Some(changes) = append_visible_tool(
                    open,
                    owner,
                    exchange,
                    call,
                    &width,
                    now_ms,
                    heading_display,
                )?
            {
                changed.extend(changes);
                continue;
            }
            if let Some(changes) = begin_commentary_tool_group(
                open,
                owner,
                exchange,
                call,
                &width,
                now_ms,
                heading_display,
            )? {
                changed.extend(changes);
                continue;
            }
            if retained_owner
                && let Some(change) = begin_visible_tool_group(
                    open,
                    owner,
                    exchange,
                    call,
                    &width,
                    now_ms,
                    heading_display,
                )?
            {
                changed.push(change);
                continue;
            }
        }
        if let TimelineOperation::AgentWait { index, entry } = operation
            && let Some(exchange) = timeline.projected_exchange(*index, &entry.id)
            && let Some(heading) = open
                .entry
                .get_mut(&entry.id)
                .and_then(|presentation| presentation.activity.exchange.get_mut(&entry.id))
            && let Some(previous) =
                open.transcript
                    .document
                    .block(&forge_buffer::identity::BlockId(format!(
                        "{}:summary",
                        entry.id
                    )))
        {
            let block = heading.refresh_activity(
                ConversationSection::whole(exchange),
                previous,
                &width,
                now_ms,
                heading_display,
            )?;
            changed.push(TranscriptChange::Block {
                block: Box::new(block),
            });
            continue;
        }
        if let TimelineOperation::ClockPaused { index, entry } = operation
            && let Some(exchange) = timeline.projected_exchange(*index, &entry.id)
            && let Some(presentation) = open.entry.get_mut(&entry.id)
            && let Some(heading) = presentation.activity.exchange.get_mut(&exchange.id)
            && let Some(previous) =
                open.transcript
                    .document
                    .block(&forge_buffer::identity::BlockId(format!(
                        "{}:summary",
                        exchange.id
                    )))
            && let Some(block) =
                heading.refresh_after_pause(exchange, previous, &width, now_ms, heading_display)?
        {
            changed.push(TranscriptChange::Block {
                block: Box::new(block),
            });
            continue;
        }
        if let TimelineOperation::Replace { entry, .. } = operation
            && (entry
                .accepted_input
                .as_ref()
                .is_some_and(|input| input.awaiting_consumption)
                || entry
                    .consumed_inputs
                    .as_ref()
                    .is_some_and(|input| !input.transcript_changed))
        {
            continue;
        }
        if let TimelineOperation::Replace { index, entry } = operation
            && entry.checklist_only
            && let Some(exchange_id) = entry.changed_exchange.as_deref()
        {
            // Standalone checklist publications address roots and managed children.
            // A managed child's checklist appears only in that child's transcript.
            if open.agent_scope.is_none() && entry.id != exchange_id {
                continue;
            }
            if let Some(exchange) = timeline.projected_exchange(*index, exchange_id)
                && let Some(change) = update_checklist_blocks(open, &entry.id, exchange, &width)?
            {
                changed.push(change);
                continue;
            }
        }
        let changed_entry = match operation {
            TimelineOperation::Replace {
                index,
                entry:
                    crate::timeline::stream::EntryPublication {
                        id,
                        changed_exchange: Some(owner),
                        ..
                    },
            } => Some(reproject_exchange(open, timeline, *index, id, owner)?),
            TimelineOperation::Insert { index, entry }
            | TimelineOperation::Replace { index, entry }
            | TimelineOperation::AgentWait { index, entry }
            | TimelineOperation::ClockPaused { index, entry } => {
                let entry = timeline
                    .entry(&entry.id)
                    .context("changed timeline entry is missing")?;
                Some((
                    *index,
                    ProjectionSource::Entry(entry),
                    matches!(operation, TimelineOperation::Insert { .. }),
                ))
            }
            TimelineOperation::ExchangeUsage {
                index,
                entry,
                exchange_id,
            }
            | TimelineOperation::ToolLifecycle {
                index,
                entry,
                exchange_id,
                ..
            } => Some(reproject_exchange(
                open,
                timeline,
                *index,
                &entry.id,
                exchange_id,
            )?),
            TimelineOperation::Message {
                index,
                entry_id,
                exchange_id,
                block_id,
                message_kind,
                layout_changed,
                ..
            } if *message_kind == crate::turn::MessageKind::User
                || (message_kind.is_assistant_prose()
                    && (rebuild_message || *layout_changed
                        || open
                            .transcript
                            .document
                            .block(&forge_buffer::identity::BlockId(block_id.clone()))
                            .is_none())) =>
            {
                Some(reproject_exchange(
                    open,
                    timeline,
                    *index,
                    entry_id,
                    exchange_id,
                )?)
            }
            _ => None,
        };
        if let Some((index, source, insert)) = changed_entry {
            let insert = if let ProjectionSource::Entry(state @ TimelineEntry::Status { id, .. }) = source {
                if open.batch_section_refresh {
                    open.status_refresh_pending = true;
                } else {
                    status.push(super::status::StatusProjection::render(state, &width, now_ms)?);
                }
                let present = open.entry.contains_key(id);
                if state.active_comparison().is_none() {
                    if present {
                        retired_comparison = Some(id.clone());
                        changed.push(TranscriptChange::Remove { index, id: id.clone() });
                    }
                    continue;
                }
                !present
            } else {
                insert
            };
            let mut entry = project_with_options(
                source,
                &width,
                now_ms,
                ProjectionOptions {
                    excerpts: &open.excerpts,
                    leading_separator: index > 0
                        || indexed_root
                            && open
                                .history
                                .as_ref()
                                .is_some_and(|history| !history.entries.is_empty()),
                    heading_display,
                },
                &open.sections.nodes.choice,
                &open.sections.nodes.tool_limit,
                &mut open.display,
            )?;
            if open.entry.contains_key(&entry.entry.id) {
                entry.require_workspace_preview()?;
            }
            open.diff.overlay(&open.transcript, &mut entry)?;
            if !open.unsettled_exchange.contains(&entry.entry.id) {
                settle_responses(&mut entry);
            }
            open.excerpts
                .suggestion
                .extend(std::mem::take(&mut entry.suggestion));
            let info = entry_presentation(&mut entry);
            projected.push((
                entry.entry.id.clone(),
                info,
                entry.action,
                entry.tool,
                entry.syntax,
            ));
            changed.push(if insert {
                TranscriptChange::Insert {
                    index,
                    entry: entry.entry,
                }
            } else {
                TranscriptChange::Replace {
                    index,
                    entry: entry.entry,
                }
            });
            continue;
        }
        match operation {
            TimelineOperation::Message {
                index,
                entry_id,
                exchange_id,
                block_id,
                turn,
                item,
                message_kind,
                append,
                ..
            } => {
                if !message_kind.is_assistant_prose() {
                    continue;
                }
                let block_id = forge_buffer::identity::BlockId(block_id.clone());
                let previous = open
                    .transcript
                    .document
                    .block(&block_id)
                    .context("streamed message block is missing")?;
                let owner = if open.agent_scope.is_some() {
                    exchange_id
                } else {
                    entry_id
                };
                if let Some(append) = append
                    && let Some(tail) = open
                        .entry
                        .get_mut(owner)
                        .and_then(|entry| entry.message_tail.get_mut(&block_id))
                {
                    match tail.append(previous, &append.0, &width)? {
                        super::message::TailEdit::Replace(block) => {
                            changed.push(TranscriptChange::Block { block });
                            continue;
                        }
                        super::message::TailEdit::Unchanged => continue,
                        super::message::TailEdit::Reparse => {}
                    }
                }
                let message = timeline
                    .projected_message(*index, exchange_id, turn, item)
                    .context("streamed message has no timeline owner")?;
                let mut reparsed = None;
                if let Some(append) = append
                    && let Some(tail) = open
                        .entry
                        .get(owner)
                        .and_then(|entry| entry.message_tail.get(&block_id))
                    && let Some((suffix, next_tail)) =
                        tail.resolve_source(previous, message.text(), &append.0, &width)?
                {
                    let start_row = suffix.start_row;
                    reparsed = super::projection::message_suffix_block(previous, suffix, &width)?
                        .map(|mut replacement| {
                            replacement.message_tail = Some(next_tail);
                            (replacement, start_row)
                        });
                }
                let (mut replacement, retained_prefix) = if let Some(reparsed) = reparsed {
                    reparsed
                } else {
                    (
                        super::projection::message_block(
                            previous,
                            message.text(),
                            message.kind() == crate::turn::MessageKind::User,
                            &width,
                            &open.excerpts,
                        )?,
                        0,
                    )
                };
                if !open.unsettled_exchange.contains(owner) {
                    super::message::settle(&mut replacement.block);
                }
                let previous_targets = previous
                    .metadata
                    .target
                    .iter()
                    .filter(|target| target.range.start.row >= retained_prefix)
                    .map(|target| target.id.clone())
                    .collect::<Vec<_>>();
                for target in &previous_targets {
                    open.action.remove(target);
                    open.syntax_done.remove(target);
                    open.syntax_in_flight.remove(target);
                }
                let syntax_target = TargetId(format!("{}:markdown-syntax", block_id.0));
                open.syntax.remove(&syntax_target);
                open.syntax_done.remove(&syntax_target);
                open.syntax_in_flight.remove(&syntax_target);
                if let Some(entry) = open.entry.get_mut(owner) {
                    if let Some(tail) = replacement.message_tail.take() {
                        entry.message_tail.insert(block_id.clone(), tail);
                    } else {
                        entry.message_tail.remove(&block_id);
                    }
                    entry
                        .target
                        .retain(|target| !previous_targets.contains(target));
                    entry.target.extend(replacement.action.keys().cloned());
                    entry.syntax.retain(|target| target != &syntax_target);
                    entry.syntax.extend(replacement.syntax.keys().cloned());
                    entry.response.retain(|response| response != &block_id);
                    if replacement
                        .block
                        .metadata
                        .node
                        .as_ref()
                        .is_some_and(|node| {
                            node.kind == forge_buffer::node::NodeKind::Message
                                && node.lifecycle == forge_buffer::node::NodeLifecycle::Live
                        })
                    {
                        entry.response.push(replacement.block.id.clone());
                    }
                }
                open.action.extend(replacement.action);
                open.syntax.extend(replacement.syntax);
                changed.push(TranscriptChange::Block {
                    block: (replacement.block).into(),
                });
            }
            TimelineOperation::ToolOutputReplaced {
                entry_id,
                exchange_id,
                call,
                output,
                ..
            } => {
                let Some(call_id) = open.tool_display(entry_id, exchange_id, call) else {
                    continue;
                };
                let Some(source) = open.sections.nodes.tool.get_mut(&call_id) else {
                    continue;
                };
                source.replace_committed(output);
                if !source.group.is_empty() {
                    let node_id = format!("{call_id}:tool");
                    if open.sections.expansion(&node_id) == Some(true) {
                        let limit = open
                            .sections
                            .nodes
                            .tool_limit
                            .get(&node_id)
                            .copied()
                            .unwrap_or(super::tool::INITIAL_INLINE_BYTES);
                        render_inline_output(
                            open,
                            &call_id,
                            InlineOutputChange::Replacement,
                            limit,
                            now_ms,
                        )?;
                    }
                }
            }
            TimelineOperation::ToolOutput {
                entry_id,
                exchange_id,
                call,
                offset,
                delta,
                ..
            } => {
                let Some(call_id) = open.tool_display(entry_id, exchange_id, call) else {
                    continue;
                };
                let node_id = format!("{call_id}:tool");
                let expanded = open.sections.expansion(&node_id) == Some(true);
                let limit = open
                    .sections
                    .nodes
                    .tool_limit
                    .get(&node_id)
                    .copied()
                    .unwrap_or(super::tool::INITIAL_INLINE_BYTES);
                let Some(source) = open.sections.nodes.tool.get_mut(&call_id) else {
                    continue;
                };
                let old_chunks = if expanded {
                    source.inline_prefix_chunks(limit)?
                } else {
                    1
                };
                let first_chunk = if expanded { source.inline_tail()? } else { 0 };
                if !source.apply_append(*offset, delta)? {
                    continue;
                }
                if source.group.is_empty() || !expanded {
                    continue;
                }
                let block_id = forge_buffer::identity::BlockId(format!("{call_id}:tool"));
                let previous = open
                    .transcript
                    .document
                    .block(&block_id)
                    .context("streamed tool block is missing")?;
                let layout = previous.metadata.layout.clone().map(|mut layout| {
                    layout.marker = None;
                    layout
                });
                let renderer = super::transcript::TranscriptRenderer::new(
                    super::projection::heading_width(&width, previous),
                )?;
                let owner = if open.agent_scope.is_some() {
                    exchange_id
                } else {
                    entry_id
                };
                let chunks = if expanded {
                    source.inline_prefix_chunks(limit)?
                } else {
                    1
                };
                if expanded && let Some(node) = &previous.metadata.node {
                    let more = chunks < source.inline_chunks()?;
                    if node.more != more {
                        let mut heading = previous.clone();
                        let mut node = node.clone();
                        node.more = more;
                        heading.metadata.node = Some(node);
                        changed.push(TranscriptChange::Block {
                            block: (heading).into(),
                        });
                    }
                }
                let identity = |chunk| {
                    forge_buffer::identity::BlockId(if chunk == 0 {
                        format!("{call_id}:preview")
                    } else {
                        format!("{call_id}:output:{chunk}")
                    })
                };
                let mut block = Vec::new();
                for chunk in first_chunk..chunks {
                    let mut replacement = renderer.tool_body(&call_id, source, expanded, chunk)?;
                    replacement.metadata.layout = layout.clone();
                    if let Some(layout) = &mut replacement.metadata.layout {
                        layout.source_indent = 0;
                    }
                    super::layout::materialize(&mut replacement)?;
                    let previous = open.transcript.document.block(&replacement.id);
                    let new_target =
                        previous.is_none_or(|previous| previous.metadata.target.is_empty());
                    if let Some(previous) = previous {
                        for target in &previous.metadata.target {
                            open.action.remove(&target.id);
                        }
                    }
                    for target in &replacement.metadata.target {
                        open.action
                            .insert(target.id.clone(), TranscriptAction::Tool { call_id });
                        if let Some(entry) = open.entry.get_mut(owner)
                            && new_target
                        {
                            entry.target.insert(target.id.clone());
                        }
                    }
                    block.push(replacement);
                }
                let hidden_id = forge_buffer::identity::BlockId(format!("{call_id}:hidden"));
                let mut hidden = renderer.tool_hidden(&call_id, source, expanded)?;
                hidden.metadata.layout = layout;
                if let Some(layout) = &mut hidden.metadata.layout {
                    layout.source_indent = 0;
                }
                super::layout::materialize(&mut hidden)?;
                let previous_hidden = open
                    .transcript
                    .document
                    .block(&hidden_id)
                    .context("tool hidden counter is missing")?;
                let new_hidden_target = previous_hidden.metadata.target.is_empty();
                for target in &previous_hidden.metadata.target {
                    open.action.remove(&target.id);
                }
                for target in &hidden.metadata.target {
                    open.action
                        .insert(target.id.clone(), TranscriptAction::Tool { call_id });
                    if let Some(entry) = open.entry.get_mut(owner)
                        && new_hidden_target
                    {
                        entry.target.insert(target.id.clone());
                    }
                }
                if first_chunk < chunks {
                    changed.push(TranscriptChange::ToolBody {
                        owner: owner.clone(),
                        node: forge_buffer::identity::FoldId(format!("{call_id}:tool")),
                        anchor: if first_chunk < old_chunks {
                            identity(first_chunk)
                        } else {
                            hidden_id
                        },
                        removed: old_chunks.saturating_sub(first_chunk),
                        block,
                    });
                }
                changed.push(TranscriptChange::Block {
                    block: (hidden).into(),
                });
            }
            TimelineOperation::Insert { .. }
            | TimelineOperation::Replace { .. }
            | TimelineOperation::ClockPaused { .. }
            | TimelineOperation::AgentWait { .. }
            | TimelineOperation::ExchangeUsage { .. }
            | TimelineOperation::ToolLifecycle { .. } => {
                unreachable!("entry changes were projected above")
            }
            TimelineOperation::Remove { index, id } => {
                if open.batch_section_refresh {
                    open.status_refresh_pending |= *id == format!("{}:status", patch.session_id);
                } else {
                    status.push(super::status::StatusProjection::Remove { source: id.clone() });
                }
                if id == &format!("{}:status", patch.session_id) && !open.entry.contains_key(id) {
                    continue;
                }
                changed.push(TranscriptChange::Remove {
                    index: *index,
                    id: id.clone(),
                });
            }
        }
    }
    let (changed, removed_history) = if indexed_root {
        indexed_root_changes(open, timeline, changed)?
    } else {
        (changed, Vec::new())
    };
    if let Some(history) = &mut open.history {
        for id in &removed_history {
            history.entries.remove(id);
            history.expanded.remove(id);
            for block in open.transcript.source_entry(id)?.block {
                history.text_body.remove(&block.id);
                history.body.remove(&block.id.0);
            }
        }
    }
    let patches = open.transcript.apply_event(
        &patch.session_id,
        patch.base_revision,
        patch.revision,
        changed,
    )?;
    let mut retained_tool = HashMap::new();
    let mut removed = Vec::new();
    if let Some(id) = &retired_comparison {
        open.sections.retire_entry(id);
        removed.push(id);
    }
    for operation in operations {
        if let TimelineOperation::Remove { id, .. } = operation {
            if indexed_root
                && open
                    .history
                    .as_ref()
                    .is_some_and(|history| history.entries.contains(id))
            {
                continue;
            }
            open.sections.retire_entry(id);
            removed.push(id);
        }
    }
    for id in removed
        .into_iter()
        .chain(projected.iter().map(|entry| &entry.0))
    {
        if let Some(previous) = open.entry.remove(id) {
            for target in previous.target {
                open.syntax_done.remove(&target);
                open.syntax_in_flight.remove(&target);
                open.action.remove(&target);
            }
            for call in previous.tool {
                if let Some(tool) = open.sections.nodes.tool.remove(&call) {
                    retained_tool.insert(call, tool);
                }
            }
            for target in previous.syntax {
                open.syntax_done.remove(&target);
                open.syntax_in_flight.remove(&target);
                open.syntax.remove(&target);
            }
        }
    }
    for (id, entry, action, mut tool, syntax) in projected {
        if indexed_root && open.transcript.entry_position(&id).is_none() {
            continue;
        }
        for (call, output) in &mut tool {
            output.own(&id);
            if let Some(mut previous) = retained_tool.remove(call)
                && previous.retain(output)
            {
                *output = previous;
            }
        }
        open.entry.insert(id, entry);
        open.action.extend(action);
        open.sections.nodes.tool.extend(tool);
        open.syntax.extend(syntax);
    }
    for (owner, id, text) in starts {
        if let Some(change) = streaming::begin(open, &owner, &id, text, &width)? {
            open.transcript.tool_layout(vec![change])?;
            open.transcript.combine_section_changes();
        }
    }
    retain_patches(open, patches)?;
    for update in status {
        open.status.apply(update)?;
    }
    Ok(())
}

/// Keep top-level managed runs available for selection while Main displays their assigning rows.
fn indexed_root_projects(timeline: &TimelineStream, operation: &TimelineOperation) -> bool {
    let id = match operation {
        TimelineOperation::Insert { entry, .. }
        | TimelineOperation::Replace { entry, .. }
        | TimelineOperation::ToolLifecycle { entry, .. }
        | TimelineOperation::ClockPaused { entry, .. }
        | TimelineOperation::AgentWait { entry, .. }
        | TimelineOperation::ExchangeUsage { entry, .. } => &entry.id,
        TimelineOperation::ToolOutput { entry_id, .. }
        | TimelineOperation::ToolOutputReplaced { entry_id, .. }
        | TimelineOperation::Message { entry_id, .. } => entry_id,
        TimelineOperation::Remove { .. } => return true,
    };
    !matches!(
        timeline.entry(id),
        Some(TimelineEntry::AgentLifecycle { .. })
    )
}

/// Merge incoming live rows into the same chronology as indexed history.
fn indexed_root_changes(
    open: &OpenPresentation,
    timeline: &TimelineStream,
    changes: Vec<TranscriptChange>,
) -> Result<(Vec<TranscriptChange>, Vec<String>)> {
    let history = open
        .history
        .as_ref()
        .context("indexed root history is missing")?;
    let read_order = || {
        open.transcript
            .entry_ids()
            .map(str::to_owned)
            .collect::<Vec<_>>()
    };
    let index_of = |order: Option<&[String]>, id: &str| {
        order.map_or_else(
            || open.transcript.entry_position(id),
            |entries| entries.iter().position(|entry| entry == id),
        )
    };
    let mut order = None;
    let mut removed_history = HashSet::new();
    let mut projected = Vec::with_capacity(changes.len());
    let mut changes = changes.into_iter();
    while let Some(change) = changes.next() {
        let change = match change {
            TranscriptChange::Insert { entry, .. } => {
                if let Some(index) = index_of(order.as_deref(), &entry.id) {
                    if history.entries.contains(&entry.id)
                        && matches!(
                            timeline.entry(&entry.id),
                            Some(TimelineEntry::Exchange { .. })
                        )
                    {
                        removed_history.insert(entry.id.clone());
                    }
                    projected.push(TranscriptChange::Replace { index, entry });
                    continue;
                }
                let rank = timeline
                    .entry_position(&entry.id)
                    .context("new live entry is missing")?;
                let key = timeline.entry(&entry.id).and_then(TimelineEntry::display_order);
                let precedes = |existing: &str| {
                    let previous = open.entry.get(existing).and_then(|entry| entry.order)
                        .or_else(|| timeline.entry(existing).and_then(TimelineEntry::display_order));
                    match (previous, key) {
                        (Some(previous), Some(key)) => previous <= key,
                        _ => timeline.entry_position(existing).is_none_or(|index| index <= rank),
                    }
                };
                // A single insertion can search the document directly. Only subsequent
                // changes in the same patch need a working copy of the shifted positions.
                let position = if order.is_none() && changes.len() == 0 {
                    open.transcript.insertion_index(precedes)
                } else {
                    let entries = order.get_or_insert_with(read_order);
                    let position = entries.partition_point(|id| precedes(id));
                    entries.insert(position, entry.id.clone());
                    position
                };
                TranscriptChange::Insert {
                    index: position,
                    entry,
                }
            }
            TranscriptChange::Replace { entry, .. } => {
                let Some(index) = index_of(order.as_deref(), &entry.id) else {
                    continue;
                };
                TranscriptChange::Replace { index, entry }
            }
            TranscriptChange::Remove { id, .. } => {
                let Some(index) = index_of(order.as_deref(), &id) else {
                    continue;
                };
                if history.entries.contains(&id) {
                    // A reordered live notice keeps its saved display position.
                    if timeline.entry(&id).is_some() {
                        continue;
                    }
                    removed_history.insert(id.clone());
                }
                if changes.len() > 0 {
                    order.get_or_insert_with(read_order).remove(index);
                }
                TranscriptChange::Remove { index, id }
            }
            change => change,
        };
        projected.push(change);
    }
    Ok((projected, removed_history.into_iter().collect()))
}

/// Splice a standalone provider checklist without rebuilding its exchange.
fn update_checklist_blocks(
    open: &mut OpenPresentation,
    entry_id: &str,
    exchange: &Exchange,
    width: &WidthProfile,
) -> Result<Option<TranscriptChange>> {
    let owner = if open.agent_scope.is_some() {
        &exchange.id
    } else {
        entry_id
    };
    if owner != exchange.id.as_str() {
        return Ok(None);
    }
    let Some(entry) = open.entry.get_mut(owner) else {
        return Ok(None);
    };
    let section = ConversationSection::whole(exchange);
    let section_id = section.id();
    let heading = forge_buffer::identity::BlockId(format!("{section_id}:provider-checklist"));
    let present = exchange
        .checklist
        .as_ref()
        .is_some_and(|checklist| !checklist.current.is_empty());
    let (removed, order) = if let Some(previous) = open.transcript.document.block(&heading) {
        let Some((removed, last)) = open.transcript.checklist_extent(owner, &heading) else {
            return Ok(None);
        };
        if previous.metadata.transcript_exchange.as_deref() != Some(section_id.as_ref())
            || (!present && !open.transcript.is_entry_tail(owner, &last))
        {
            return Ok(None);
        }
        let node = previous
            .metadata
            .node
            .as_ref()
            .context("retained checklist has no node")?;
        (removed, node.order)
    } else if present {
        let Some(tail) = entry.checklist_tail.as_ref().filter(|tail| {
            tail.section_id == section_id.as_ref()
                && open.transcript.is_entry_tail(owner, &tail.after)
        }) else {
            return Ok(None);
        };
        (0, tail.order)
    } else {
        (0, 0)
    };
    let block = super::projection::checklist_blocks(section, order, width)?;
    if let Some(response) = &mut entry.response_tail
        && response.section_id == section_id.as_ref()
    {
        if removed == 0 && present {
            response.order += 1;
        } else if removed != 0 && !present {
            response.order -= 1;
        }
    }
    Ok(Some(TranscriptChange::Checklist {
        owner: owner.to_owned(),
        heading,
        removed,
        block,
    }))
}

/// Verify the empty summary owned by the first activity item of a live observed exchange.
fn observed_activity_leaf(
    open: &OpenPresentation,
    owner: &str,
    section: ConversationSection<'_>,
) -> Option<(
    forge_buffer::block::BufferBlock,
    Vec<forge_buffer::identity::BlockId>,
)> {
    use forge_buffer::{
        block::TextPosition,
        identity::BlockId,
        node::{NodeKind, NodeLifecycle},
    };

    if section.is_finished()
        || section.collection().is_some()
        || section.tool_clock().clock.started_at_ms().is_none()
    {
        return None;
    }
    let section_id = section.id();
    if !open
        .entry
        .get(owner)?
        .activity
        .exchange
        .contains_key(section_id.as_ref())
    {
        return None;
    }
    let document = &open.transcript.document;
    let anchor = BlockId(format!("{section_id}:summary"));
    let position = document.block_index(&anchor)?;
    let heading = document.block(&anchor)?;
    let node = heading.metadata.node.as_ref()?;
    if !heading.metadata.fold.is_empty()
        || node.kind != NodeKind::Exchange
        || node.lifecycle != NodeLifecycle::Live
        || open.transcript.block_owner(&anchor) != Some(owner)
    {
        return None;
    }
    let mut parent = Some(node.parent.as_ref()?);
    let mut ancestors = Vec::new();
    while let Some(id) = parent {
        let block_id = open.sections.nodes.anchor(&id.0)?;
        let block = document.block(block_id)?;
        let node = block.metadata.node.as_ref()?;
        let fold = block.metadata.fold.iter().find(|fold| &fold.id == id)?;
        if node.id != *id
            || open.transcript.block_owner(block_id) != Some(owner)
            || open.transcript.block_owner(&fold.end.block) != Some(owner)
            || document.block_index(block_id)? >= position
            || document.block_index(&fold.end.block)? < position
            || (fold.end.block == anchor
                && fold.end.position
                    != (TextPosition {
                        row: heading.text.row_count(),
                        column: 0,
                    }))
            || (ancestors.is_empty()
                && (node.kind != NodeKind::Group || node.lifecycle != NodeLifecycle::Live))
        {
            return None;
        }
        ancestors.push(block_id.clone());
        parent = node.parent.as_ref();
    }
    Some((heading.clone(), ancestors))
}

/// Materialize the first prose below an already retained observed child summary.
fn first_observed_activity_message(
    open: &mut OpenPresentation,
    owner: &str,
    exchange: &Exchange,
    address: &crate::provider::TurnAddress,
    block_id: &str,
    width: &WidthProfile,
) -> Result<Option<TranscriptChange>> {
    use crate::turn::{MessageDelivery, TurnState};
    use forge_buffer::identity::BlockId;
    use forge_provider_api::AgentMessageRole;

    if exchange.turn.len() != 1
        || !exchange
            .turn
            .last()
            .is_some_and(|turn| turn.provider() == address && turn.state() == TurnState::Running)
    {
        return Ok(None);
    }
    let Some(section) = exchange.conversation_section_for_node(block_id) else {
        return Ok(None);
    };
    let mut nodes = section.nodes();
    let Some(node) = nodes.next().filter(|node| node.id() == block_id) else {
        return Ok(None);
    };
    let Some(message) = exchange
        .message_for_node(node)
        .filter(|message| message.has_visible_text && message.pending_check_results.is_empty())
    else {
        return Ok(None);
    };
    let commentary = message.role() == Some(AgentMessageRole::Commentary);
    let id = BlockId(block_id.to_owned());
    if nodes.next().is_some()
        || (!commentary && message.delivery() != MessageDelivery::Unknown)
        || open.transcript.document.block(&id).is_some()
    {
        return Ok(None);
    }
    let Some((previous, parent)) = observed_activity_leaf(open, owner, section) else {
        return Ok(None);
    };
    let rendered = if commentary {
        super::projection::commentary_activity_block(
            &id,
            &previous,
            message.text(),
            0,
            width,
            &open.excerpts,
        )?
    } else {
        super::projection::unclassified_activity_block(
            &id,
            &previous,
            message.text(),
            0,
            width,
            &open.excerpts,
        )?
    };
    let heading = super::projection::activity_heading_with_child(&previous, &rendered.block)?;
    let entry = open
        .entry
        .get_mut(owner)
        .expect("verified observed activity entry");
    if let Some(tail) = rendered.message_tail {
        entry.message_tail.insert(id, tail);
    }
    entry.target.extend(rendered.action.keys().cloned());
    entry.syntax.extend(rendered.syntax.keys().cloned());
    open.action.extend(rendered.action);
    open.syntax.extend(rendered.syntax);
    Ok(Some(TranscriptChange::ReplaceFoldLeaf {
        owner: owner.to_owned(),
        anchor: previous.id,
        parent,
        block: vec![heading, rendered.block],
    }))
}

/// Insert first-visible prose below the section's retained activity heading.
fn append_activity_message(
    open: &mut OpenPresentation,
    entry_id: &str,
    exchange: &Exchange,
    address: &crate::provider::TurnAddress,
    block_id: &str,
    width: &WidthProfile,
) -> Result<Option<TranscriptChange>> {
    use crate::turn::{MessageDelivery, MessageState, TurnState};
    use forge_buffer::{identity::BlockId, node::NodeKind};
    use forge_provider_api::AgentMessageRole;

    let owner = if open.agent_scope.is_some() {
        &exchange.id
    } else {
        entry_id
    };
    if owner != exchange.id.as_str()
        || !exchange
            .turn
            .last()
            .is_some_and(|turn| turn.provider() == address && turn.state() == TurnState::Running)
    {
        return Ok(None);
    }
    let Some(section) = exchange.conversation_section_for_node(block_id) else {
        return Ok(None);
    };
    let Some(node) = section
        .nodes()
        .next_back()
        .filter(|node| node.id() == block_id)
    else {
        return Ok(None);
    };
    let Some(message) = exchange
        .message_for_node(node)
        .filter(|message| message.state() == MessageState::Streaming && message.has_visible_text)
    else {
        return Ok(None);
    };
    let commentary = message.role() == Some(AgentMessageRole::Commentary);
    if (!commentary && message.delivery() != MessageDelivery::Unknown)
        || (commentary && !message.pending_check_results.is_empty())
    {
        return Ok(None);
    }
    let id = BlockId(block_id.to_owned());
    if open.transcript.document.block(&id).is_some() {
        return Ok(None);
    }
    let section_id = section.id();
    let Some(entry) = open.entry.get_mut(owner) else {
        return Ok(None);
    };
    if commentary
        && entry
            .activity
            .exchange
            .get(section_id.as_ref())
            .is_none_or(|heading| heading.has_clock_sensitive_fold())
    {
        return Ok(None);
    }
    let Some(tail) = entry
        .activity_tail
        .as_mut()
        .filter(|tail| tail.section_id == section_id.as_ref())
    else {
        return Ok(None);
    };
    let summary = BlockId(format!("{section_id}:summary"));
    let document = &open.transcript.document;
    let Some(heading) = document.block(&summary).filter(|heading| {
        open.transcript.block_owner(&summary) == Some(owner)
            && heading.metadata.transcript_exchange.as_deref() == Some(section_id.as_ref())
            && heading
                .metadata
                .node
                .as_ref()
                .is_some_and(|node| node.kind == NodeKind::Exchange && node.parent.is_none())
    }) else {
        return Ok(None);
    };
    let end = heading
        .metadata
        .fold
        .iter()
        .find(|fold| {
            heading
                .metadata
                .node
                .as_ref()
                .is_some_and(|node| node.id == fold.id)
        })
        .map(|fold| fold.end.block.clone());
    if end.as_ref() == Some(&summary) {
        return Ok(None);
    }
    if end.is_none()
        && (tail.next_order != 0
            || !heading.metadata.fold.is_empty()
            || !open.transcript.is_entry_tail(owner, &summary))
    {
        return Ok(None);
    }
    let projected = if commentary {
        super::projection::commentary_activity_block(
            &id,
            heading,
            message.text(),
            tail.next_order,
            width,
            &open.excerpts,
        )?
    } else {
        super::projection::unclassified_activity_block(
            &id,
            heading,
            message.text(),
            tail.next_order,
            width,
            &open.excerpts,
        )?
    };
    let after = end.clone().unwrap_or_else(|| summary.clone());
    let change = match end {
        Some(anchor) => TranscriptChange::AppendFoldChild {
            owner: owner.to_owned(),
            anchor,
            parent: vec![summary],
            block: vec![projected.block],
        },
        None => TranscriptChange::ActivateActivity {
            owner: owner.to_owned(),
            anchor: summary,
            block: vec![
                super::projection::activity_heading_with_child(heading, &projected.block)?,
                projected.block,
            ],
        },
    };
    if let Some(checklist) = &mut entry.checklist_tail
        && checklist.section_id == section_id.as_ref()
        && checklist.after == after
    {
        checklist.after = id.clone();
    }
    tail.next_order += 1;
    if let Some(message_tail) = projected.message_tail {
        entry.message_tail.insert(id, message_tail);
    }
    entry.target.extend(projected.action.keys().cloned());
    entry.syntax.extend(projected.syntax.keys().cloned());
    open.action.extend(projected.action);
    open.syntax.extend(projected.syntax);
    Ok(Some(change))
}

/// Restyle the trailing unclassified leaf when it becomes standalone commentary.
fn classify_activity_commentary(
    open: &mut OpenPresentation,
    entry_id: &str,
    exchange: &Exchange,
    address: &crate::provider::TurnAddress,
    block_id: &str,
    width: &WidthProfile,
) -> Result<Option<TranscriptChange>> {
    use crate::turn::TurnState;
    use forge_buffer::{block::TextPosition, identity::BlockId, node::NodeKind};
    use forge_provider_api::AgentMessageRole;

    let owner = if open.agent_scope.is_some() {
        &exchange.id
    } else {
        entry_id
    };
    if owner != exchange.id
        || !exchange
            .turn
            .last()
            .is_some_and(|turn| turn.provider() == address && turn.state() == TurnState::Running)
    {
        return Ok(None);
    }
    let Some(section) = exchange.conversation_section_for_node(block_id) else {
        return Ok(None);
    };
    let Some(node) = section
        .nodes()
        .next_back()
        .filter(|node| node.id() == block_id)
    else {
        return Ok(None);
    };
    let Some(message) = exchange.message_for_node(node).filter(|message| {
        message.role() == Some(AgentMessageRole::Commentary)
            && message.has_visible_text
            && message.pending_check_results.is_empty()
    }) else {
        return Ok(None);
    };

    let id = BlockId(block_id.to_owned());
    let section_id = section.id();
    let summary = BlockId(format!("{section_id}:summary"));
    let transcript = &open.transcript;
    let Some(previous) = transcript.document.block(&id).filter(|block| {
        block.metadata.fold.is_empty()
            && block
                .metadata
                .layout
                .as_ref()
                .is_some_and(|layout| layout.marker.is_none())
    }) else {
        return Ok(None);
    };
    let Some(child) = previous
        .metadata
        .node
        .as_ref()
        .filter(|node| node.kind == NodeKind::Message)
    else {
        return Ok(None);
    };
    let Some(heading) = transcript.document.block(&summary) else {
        return Ok(None);
    };
    let Some(parent) = heading
        .metadata
        .node
        .as_ref()
        .filter(|node| node.kind == NodeKind::Exchange && node.parent.is_none())
    else {
        return Ok(None);
    };
    if child.parent.as_ref() != Some(&parent.id)
        || [heading, previous].into_iter().any(|block| {
            transcript.block_owner(&block.id) != Some(owner)
                || block.metadata.transcript_exchange.as_deref() != Some(section_id.as_ref())
        })
        || !heading.metadata.fold.iter().any(|fold| {
            fold.id == parent.id
                && fold.end.block == id
                && fold.end.position
                    == (TextPosition {
                        row: previous.text.row_count(),
                        column: 0,
                    })
        })
    {
        return Ok(None);
    }
    let Some(entry) = open.entry.get_mut(owner) else {
        return Ok(None);
    };
    if entry.activity_tail.as_ref().is_none_or(|tail| {
        tail.section_id != section_id.as_ref()
            || child.order.checked_add(1) != Some(tail.next_order)
    }) || entry
        .activity
        .exchange
        .get(section_id.as_ref())
        .is_none_or(|heading| heading.has_clock_sensitive_fold())
    {
        return Ok(None);
    }
    let mut projected = super::projection::commentary_activity_block(
        &id,
        heading,
        message.text(),
        child.order,
        width,
        &open.excerpts,
    )?;
    if projected.block.text == previous.text {
        projected.block.text = previous.text.clone();
    }

    for target in &previous.metadata.target {
        entry.target.remove(&target.id);
        open.action.remove(&target.id);
        open.syntax_done.remove(&target.id);
        open.syntax_in_flight.remove(&target.id);
    }
    let syntax = TargetId(format!("{block_id}:markdown-syntax"));
    entry.syntax.remove(&syntax);
    open.syntax.remove(&syntax);
    open.syntax_done.remove(&syntax);
    open.syntax_in_flight.remove(&syntax);
    entry.message_tail.remove(&id);
    if let Some(tail) = projected.message_tail {
        entry.message_tail.insert(id.clone(), tail);
    }
    entry.target.extend(projected.action.keys().cloned());
    entry.syntax.extend(projected.syntax.keys().cloned());
    open.action.extend(projected.action);
    open.syntax.extend(projected.syntax);
    Ok(Some(TranscriptChange::ReplaceFoldLeaf {
        owner: owner.to_owned(),
        anchor: id,
        parent: vec![summary],
        block: vec![projected.block],
    }))
}

/// Publish the first answer in its retained response slot.
fn append_first_response(
    open: &mut OpenPresentation,
    entry_id: &str,
    exchange: &crate::exchange::Exchange,
    address: &crate::provider::TurnAddress,
    block_id: &str,
    width: &WidthProfile,
) -> Result<Option<Vec<TranscriptChange>>> {
    let owner = if open.agent_scope.is_some() {
        &exchange.id
    } else {
        entry_id
    };
    if owner != exchange.id.as_str() || exchange.turn.len() != 1 {
        return Ok(None);
    }
    let Some(turn) = exchange.turn.last().filter(|turn| {
        turn.provider() == address && turn.state() == crate::turn::TurnState::Running
    }) else {
        return Ok(None);
    };
    let Some(section) = exchange.conversation_section_for_node(block_id) else {
        return Ok(None);
    };
    let section_id = section.id();
    let Some(node) = section
        .nodes()
        .next_back()
        .filter(|node| node.id() == block_id)
    else {
        return Ok(None);
    };
    // A result-dependent answer can change the exchange layout and needs full projection.
    if exchange
        .message_for_node(node)
        .is_none_or(|message| !message.pending_check_results.is_empty())
    {
        return Ok(None);
    }
    let Some((node, response)) = section
        .response()
        .filter(|(response_node, _)| response_node.id() == node.id())
    else {
        return Ok(None);
    };
    let Some(entry) = open.entry.get_mut(owner) else {
        return Ok(None);
    };
    let Some(tail) = entry.response_tail.as_ref().filter(|tail| {
        tail.section_id == section_id.as_ref() && tail.turn_id.as_deref() == Some(turn.id())
    }) else {
        return Ok(None);
    };
    let id = forge_buffer::identity::BlockId(node.id().to_owned());
    let settles_activity = entry
        .activity
        .exchange
        .get(section_id.as_ref())
        .is_some_and(|heading| heading.has_clock_sensitive_fold());
    let settlement = if settles_activity {
        if open.transcript.document.block(&id).is_some()
            || !response.pending_check_results.is_empty()
        {
            return Ok(None);
        }
        let Some(settlement) =
            response_activity_to_settle(&open.transcript, entry, owner, &section_id)?
        else {
            return Ok(None);
        };
        Some(settlement)
    } else {
        None
    };
    let promotion = if let Some(previous) = open.transcript.document.block(&id) {
        let Some(activity) = entry
            .activity_tail
            .as_ref()
            .filter(|activity| activity.section_id == section_id.as_ref())
        else {
            return Ok(None);
        };
        if previous
            .metadata
            .layout
            .as_ref()
            .is_none_or(|layout| layout.marker.is_some())
            || previous.metadata.node.as_ref().is_none_or(|node| {
                node.kind != forge_buffer::node::NodeKind::Message
                    || node.order.checked_add(1) != Some(activity.next_order)
            })
        {
            return Ok(None);
        }
        let summary = forge_buffer::identity::BlockId(format!("{section_id}:summary"));
        let Some(heading) = open
            .transcript
            .activity_heading_before_promotion(owner, &summary, &id, None)?
        else {
            return Ok(None);
        };
        let targets = previous
            .metadata
            .target
            .iter()
            .map(|target| target.id.clone())
            .collect::<Vec<_>>();
        Some((heading, targets))
    } else {
        None
    };
    let projected = super::projection::response_tail_block(
        &id,
        &section_id,
        response.text(),
        tail.order,
        width,
        &open.excerpts,
    )?;
    let mut changes = Vec::new();
    if let Some((thought, group)) = settlement {
        entry
            .activity
            .tool_group
            .get_mut(&group.id.0)
            .expect("checked tool group")
            .settle_current();
        entry
            .activity
            .exchange
            .get_mut(section_id.as_ref())
            .expect("checked activity heading")
            .settle_current_activity();
        changes.extend([thought, group].map(|block| TranscriptChange::Block {
            block: Box::new(block),
        }));
    }
    let heading = promotion.map(|(heading, targets)| {
        for target in targets {
            entry.target.remove(&target);
            open.action.remove(&target);
        }
        let syntax = TargetId(format!("{}:markdown-syntax", id.0));
        entry.syntax.remove(&syntax);
        open.syntax.remove(&syntax);
        open.syntax_done.remove(&syntax);
        open.syntax_in_flight.remove(&syntax);
        entry.message_tail.remove(&id);
        entry
            .activity_tail
            .as_mut()
            .expect("checked activity tail")
            .next_order -= 1;
        // The promoted identity is no longer the predecessor of a checklist after activity.
        entry.checklist_tail = None;
        heading
    });
    entry.response_tail = None;
    let unsettled = open.unsettled_exchange.contains(&exchange.id);
    if unsettled {
        entry.response.push(id.clone());
    }
    let mut block = projected.block;
    if !unsettled {
        super::message::settle(&mut block);
    }
    if let Some(tail) = projected.message_tail {
        entry.message_tail.insert(id, tail);
    }
    entry.target.extend(projected.action.keys().cloned());
    entry.syntax.extend(projected.syntax.keys().cloned());
    open.action.extend(projected.action);
    open.syntax.extend(projected.syntax);
    changes.push(match heading {
        Some(heading) => TranscriptChange::PromoteActivityMessage {
            owner: owner.to_owned(),
            heading: Box::new(heading),
            response: Box::new(block),
        },
        None => TranscriptChange::AppendBlock {
            owner: owner.to_owned(),
            block: Box::new(block),
        },
    });
    Ok(Some(changes))
}

/// Certify the single completed Tools branch whose current Thought closes when the answer starts.
fn response_activity_to_settle(
    transcript: &TranscriptDocument,
    entry: &EntryPresentation,
    owner: &str,
    section: &str,
) -> Result<
    Option<(
        forge_buffer::block::BufferBlock,
        forge_buffer::block::BufferBlock,
    )>,
> {
    use forge_buffer::{
        identity::BlockId,
        node::{NodeDisplay, NodeKind, NodeLifecycle},
    };

    if entry
        .activity_tail
        .as_ref()
        .is_none_or(|tail| tail.section_id != section || tail.next_order != 1)
    {
        return Ok(None);
    }
    let document = &transcript.document;
    let summary = BlockId(format!("{section}:summary"));
    let Some(position) = document.block_index(&summary) else {
        return Ok(None);
    };
    let Some(heading) = document.block(&summary) else {
        return Ok(None);
    };
    let Some(root) = heading
        .metadata
        .node
        .as_ref()
        .filter(|node| node.kind == NodeKind::Exchange && node.parent.is_none())
    else {
        return Ok(None);
    };
    let Some(activity_fold) = heading.metadata.fold.iter().find(|fold| fold.id == root.id) else {
        return Ok(None);
    };
    if !transcript.is_entry_tail(owner, &activity_fold.end.block)
        || document
            .block_index(&activity_fold.end.block)
            .is_none_or(|end| end <= position + 2)
    {
        return Ok(None);
    }
    let mut child = document.blocks(document.revision(), position + 1..position + 3)?;
    let Some(thought) = child.next().cloned() else {
        return Ok(None);
    };
    let Some(group) = child.next().cloned() else {
        return Ok(None);
    };
    let (mut thought, mut group) = (thought, group);
    let Some(thought_node) = thought.metadata.node.as_mut().filter(|node| {
        node.kind == NodeKind::Thought
            && node.parent.as_ref() == Some(&root.id)
            && node.lifecycle == NodeLifecycle::Live
    }) else {
        return Ok(None);
    };
    let Some(group_node) = group.metadata.node.as_mut().filter(|node| {
        node.kind == NodeKind::ToolGroup
            && node.parent.as_ref() == Some(&thought_node.id)
            && node.lifecycle == NodeLifecycle::Live
    }) else {
        return Ok(None);
    };
    if [&summary, &thought.id, &group.id]
        .into_iter()
        .any(|id| transcript.block_owner(id) != Some(owner))
        || entry
            .activity
            .tool_group
            .get(&group.id.0)
            .is_none_or(|group| !group.can_settle_current())
        || group
            .metadata
            .fold
            .iter()
            .all(|fold| fold.id != group_node.id || fold.end != activity_fold.end)
    {
        return Ok(None);
    }
    let Some(thought_fold) = thought
        .metadata
        .fold
        .iter_mut()
        .find(|fold| fold.id == thought_node.id && fold.end == activity_fold.end)
    else {
        return Ok(None);
    };
    thought_fold.closed = true;
    thought_node.default_display = NodeDisplay::Heading;
    thought_node.lifecycle = NodeLifecycle::Settled;
    thought_node.resolve(None);
    group_node.lifecycle = NodeLifecycle::Settled;
    Ok(Some((thought, group)))
}

/// Refresh a retained foreign prompt without replacing its surrounding exchange.
fn refresh_observed_user_prompt(
    open: &OpenPresentation,
    timeline: &TimelineStream,
    operation: &TimelineOperation,
    width: &WidthProfile,
) -> Result<Option<TranscriptChange>> {
    use crate::turn::MessageKind;
    use forge_buffer::identity::BlockId;
    use forge_buffer::node::{NodeDisplay, NodeKind};

    let TimelineOperation::Message {
        index,
        entry_id,
        exchange_id,
        turn,
        item,
        block_id,
        message_kind: MessageKind::User,
        layout_changed: false,
        ..
    } = operation
    else {
        return Ok(None);
    };
    let owner = if open.agent_scope.is_some() {
        exchange_id
    } else {
        entry_id
    };
    let block_id = BlockId(block_id.clone());
    if !timeline.projects_observed_exchange(*index, exchange_id)
        || open.transcript.block_owner(&block_id) != Some(owner.as_str())
    {
        return Ok(None);
    }
    let Some(message) = timeline
        .projected_message(*index, exchange_id, turn, item)
        .filter(|message| message.kind() == MessageKind::User && message.submission_id().is_none())
    else {
        return Ok(None);
    };
    let Some(previous) = open.transcript.document.block(&block_id) else {
        return Ok(None);
    };
    let Some(layout) = previous.metadata.layout.as_ref().filter(|layout| {
        layout.source_indent == 0
            && layout
                .marker
                .as_ref()
                .is_some_and(|marker| marker.capture == "ForgeHarnessPrompt")
    }) else {
        return Ok(None);
    };
    let Some(node) = previous.metadata.node.as_ref().filter(|node| {
        node.kind == NodeKind::Message && node.default_display == NodeDisplay::Preview
    }) else {
        return Ok(None);
    };
    if previous.metadata.markdown
        || previous.metadata.fold.iter().any(|fold| fold.id != node.id)
        || !previous.metadata.target.is_empty()
        || !previous.metadata.visible_decoration.is_empty()
        || !previous.metadata.source_highlight.is_empty()
        || !previous.metadata.source_overlay.is_empty()
        || !previous.metadata.gutter.is_empty()
        || !previous.metadata.editable_region.is_empty()
    {
        return Ok(None);
    }
    // The retained indent includes the prompt's two marker cells and each enclosing margin.
    let mut replacement = super::transcript::TranscriptRenderer::new(
        super::projection::heading_width(width, previous),
    )?
    .prompt(block_id, message.text())?;
    let Some(prompt_layout) = replacement.metadata.layout.as_mut() else {
        return Ok(None);
    };
    prompt_layout.indent = layout.indent;
    replacement.metadata = forge_buffer::block::BlockMetadata {
        layout: replacement.metadata.layout,
        decoration: replacement.metadata.decoration,
        conceal: replacement.metadata.conceal,
        fold: Vec::new(),
        ..previous.metadata.clone()
    };
    super::message::prepare(&mut replacement, width)?;
    if replacement.metadata.fold.is_empty() != previous.metadata.fold.is_empty() {
        return Ok(None);
    }
    Ok(Some(TranscriptChange::Block {
        block: Box::new(replacement),
    }))
}

/// Reproject an exchange whose timeline update changed its transcript layout.
fn reproject_exchange<'timeline>(
    open: &OpenPresentation,
    timeline: &'timeline TimelineStream,
    index: usize,
    entry_id: &str,
    exchange_id: &str,
) -> Result<(usize, ProjectionSource<'timeline>, bool)> {
    let (id, source) = if open.agent_scope.is_some() {
        (
            exchange_id,
            ProjectionSource::Exchange(
                timeline
                    .projected_exchange(index, exchange_id)
                    .context("changed child exchange is missing")?,
            ),
        )
    } else {
        (
            entry_id,
            ProjectionSource::Entry(
                timeline
                    .entry(entry_id)
                    .context("changed timeline entry is missing")?,
            ),
        )
    };
    let position = open
        .transcript
        .entry_position(id)
        .context("changed exchange has no transcript entry")?;
    Ok((position, source, false))
}

/// Refresh a running file change or install its completed diff at the same activity leaf.
fn update_file_change(
    open: &mut OpenPresentation,
    owner: &str,
    exchange: &Exchange,
    call: &crate::turn::ToolAddress,
    width: &WidthProfile,
    now_ms: i64,
    heading_display: HeadingDisplay,
) -> Result<Option<Vec<TranscriptChange>>> {
    use crate::turn::ToolState;
    use forge_buffer::{identity::BlockId, node::NodeKind};

    let Some((turn_id, tool, _)) = exchange.tool_history_record(call) else {
        return Ok(None);
    };
    if tool.kind != "file_change" {
        return Ok(None);
    }
    let source = format!("{turn_id}:content:{}", call.item_id);
    let Some(section) = exchange.conversation_section_for_node(&source) else {
        return Ok(None);
    };
    let section_id = section.id();
    let anchor = BlockId(format!("{source}:operation:changes"));
    let summary_id = BlockId(format!("{section_id}:summary"));
    let transcript = &open.transcript;
    let document = &transcript.document;
    let Some(previous) = document.block(&anchor).filter(|block| {
        block.metadata.node.is_none()
            && block.metadata.target.is_empty()
            && block.text.row_count() == 1
    }) else {
        return Ok(None);
    };
    let Some(group_id) = previous
        .metadata
        .content_node
        .as_ref()
        .and_then(|node| open.sections.nodes.anchor(&node.0).cloned())
    else {
        return Ok(None);
    };
    let Some(group) = document.block(&group_id).filter(|block| {
        block
            .metadata
            .node
            .as_ref()
            .is_some_and(|node| node.kind == NodeKind::Changes)
    }) else {
        return Ok(None);
    };
    let Some(summary) = document.block(&summary_id) else {
        return Ok(None);
    };
    let owns =
        |block: &forge_buffer::block::BufferBlock| transcript.block_owner(&block.id) == Some(owner);
    if [previous, group, summary]
        .into_iter()
        .any(|block| !owns(block))
    {
        return Ok(None);
    }
    let Some(entry) = open.entry.get_mut(owner) else {
        return Ok(None);
    };
    let Some(heading) = entry.activity.exchange.get_mut(section_id.as_ref()) else {
        return Ok(None);
    };
    let complete = tool.state() == ToolState::Completed;
    let name = tool.title.split('(').next().unwrap_or_default().trim();
    let tail = heading
        .current_file_change
        .as_ref()
        .filter(|tail| tail.anchor == anchor);
    if complete
        && (tail.is_none()
            || section.is_finished()
            || section.collection().is_some()
            || section.tool_clock().clock.started_at_ms().is_none()
            || name.ends_with("agent_spawn")
            || name.ends_with("question_ask")
            || group
                .metadata
                .fold
                .iter()
                .all(|fold| fold.end.block != anchor))
    {
        return Ok(None);
    }
    let mut parent = Vec::new();
    let mut ancestor = Some(group_id);
    while let Some(id) = ancestor {
        let Some(node) = document
            .block(&id)
            .filter(|block| owns(block))
            .and_then(|block| block.metadata.node.as_ref())
        else {
            return Ok(None);
        };
        ancestor = if let Some(parent) = &node.parent {
            let Some(parent) = open.sections.nodes.anchor(&parent.0) else {
                return Ok(None);
            };
            Some(parent.clone())
        } else {
            None
        };
        parent.push(id);
    }
    if parent.last() != Some(&summary_id) {
        return Ok(None);
    }
    let order = tail.map_or(0, |tail| tail.order);
    let Some(tree) = super::projection::file_change_blocks(
        tool,
        &exchange.session_id,
        previous,
        group,
        order,
        width,
    )?
    else {
        return Ok(None);
    };
    let settled = if complete {
        let settled = super::projection::settle_file_change_group(group, width, order + 1)?;
        if settled.text.row_count() != group.text.row_count() {
            return Ok(None);
        }
        Some(settled)
    } else {
        None
    };
    let mut change = Vec::new();
    let summary = if let Some(settled) = settled {
        change.push(TranscriptChange::Block {
            block: Box::new(settled),
        });
        heading.refresh_file_change(section, summary, width, now_ms, heading_display)?
    } else {
        heading.refresh(section, summary, width, now_ms, heading_display)?
    };
    entry.target.extend(tree.action.keys().cloned());
    open.action.extend(tree.action);
    if let Some(tail) = &mut entry.checklist_tail
        && tail.section_id == section_id.as_ref()
        && tail.after == anchor
        && let Some(last) = tree.block.last()
    {
        tail.after = last.id.clone();
    }
    change.push(TranscriptChange::Block {
        block: Box::new(summary),
    });
    change.push(TranscriptChange::ReplaceFoldLeaf {
        owner: owner.to_owned(),
        anchor,
        parent,
        block: tree.block,
    });
    Ok(Some(change))
}

fn refresh_tool_lifecycle(
    open: &mut OpenPresentation,
    owner: &str,
    exchange: &Exchange,
    call: &crate::turn::ToolAddress,
    width: &WidthProfile,
    now_ms: i64,
    heading_display: HeadingDisplay,
) -> Result<Option<[forge_buffer::block::BufferBlock; 3]>> {
    use super::transcript::{ToolHeading, TranscriptRenderer};
    use crate::turn::ToolState;
    use forge_buffer::{identity::BlockId, node::NodeLifecycle};

    let Some(call_id) = open.tool_display(owner, &exchange.id, call) else {
        return Ok(None);
    };
    let Some(output) = open.sections.nodes.tool.get_mut(&call_id) else {
        return Ok(None);
    };
    let Some((before, _)) = output.header() else {
        return Ok(None);
    };
    let Some((turn_id, after, execution)) = exchange.tool_history_record(call) else {
        return Ok(None);
    };
    let name = after.title.split('(').next().unwrap_or_default().trim();
    let stable = before.state() == ToolState::Running
        && (after.state() == ToolState::Running
            || (after.state() == ToolState::Completed
                && output.outcome().is_none()
                && !execution.has_output_snapshot()
                && !name.ends_with("agent_spawn")
                && !name.ends_with("question_ask")));
    if !stable {
        return Ok(None);
    }
    let Some(section) =
        exchange.conversation_section_for_node(&format!("{turn_id}:content:{}", call.item_id))
    else {
        return Ok(None);
    };
    let section_id = section.id();
    let Some(entry) = open.entry.get_mut(owner) else {
        return Ok(None);
    };
    let Some(group) = entry.activity.tool_group.get_mut(&output.group) else {
        return Ok(None);
    };
    let Some(summary) = entry.activity.exchange.get_mut(section_id.as_ref()) else {
        return Ok(None);
    };
    let document = &open.transcript.document;
    let Some(previous_tool) = document.block(&BlockId(format!("{call_id}:tool"))) else {
        return Ok(None);
    };
    let Some(previous_group) = document.block(&BlockId(output.group.clone())) else {
        return Ok(None);
    };
    let Some(previous_summary) = document.block(&BlockId(format!("{section_id}:summary"))) else {
        return Ok(None);
    };
    if before.id != after.id
        || before.kind != after.kind
        || previous_tool.metadata.target.is_empty()
    {
        return Ok(None);
    }
    let clock = section.tool_clock();
    let executing = !section.is_finished()
        && (clock.clock.started_at_ms().is_some() || section.collection().is_some());
    if !group.replace(before, after, executing) {
        return Ok(None);
    }
    let instant = clock.instant(now_ms);
    let expanded = previous_tool
        .metadata
        .node
        .as_ref()
        .is_some_and(|node| node.expansion == Some(true));
    let mut heading = ToolHeading::of(after, instant, expanded);
    if let Some(state) = output.heading_state() {
        heading.state = state;
    }
    let profile = super::projection::heading_width(width, previous_tool);
    let mut tool =
        TranscriptRenderer::new(profile)?.refresh_tool_heading(previous_tool, heading)?;
    if let Some(node) = &mut tool.metadata.node {
        node.lifecycle = if after.state() == ToolState::Running {
            NodeLifecycle::Live
        } else {
            NodeLifecycle::Settled
        };
    }
    TranscriptRenderer::resolve_marker(&mut tool)?;
    let group = group.refresh(previous_group, width, instant)?;
    let summary = summary.refresh(section, previous_summary, width, now_ms, heading_display)?;
    output.heading(after, instant);
    Ok(Some([tool, group, summary]))
}

/// Insert an ordinary call after the previous child of an already visible Tools group.
fn append_visible_tool(
    open: &mut OpenPresentation,
    owner: &str,
    exchange: &Exchange,
    call: &crate::turn::ToolAddress,
    width: &WidthProfile,
    now_ms: i64,
    heading_display: HeadingDisplay,
) -> Result<Option<[TranscriptChange; 3]>> {
    use forge_buffer::identity::BlockId;
    use forge_buffer::node::NodeKind;

    if open.tool_display(owner, &exchange.id, call).is_some() {
        return Ok(None);
    }
    let Some((turn_id, tool, _)) = exchange.tool_history_record(call) else {
        return Ok(None);
    };
    if tool.state() != crate::turn::ToolState::Running || tool.kind == "file_change" {
        return Ok(None);
    }
    let Some(turn) = exchange.turn_by_address(&call.turn) else {
        return Ok(None);
    };
    let Some(previous) = exchange.tool_predecessor_in_group(call) else {
        return Ok(None);
    };
    let tail = format!("{turn_id}:content:{}", call.item_id);
    let preceding = format!("{turn_id}:content:{}", previous.item_id);
    let Some(section) = exchange.conversation_section_for_node(&tail) else {
        return Ok(None);
    };
    let mut source_tail = section.nodes().rev();
    if turn.state() != crate::turn::TurnState::Running
        || source_tail.next().is_none_or(|node| node.id() != tail)
        || source_tail.next().is_none_or(|node| node.id() != preceding)
    {
        return Ok(None);
    }
    let Some(previous_id) = open.tool_display(owner, &exchange.id, &previous) else {
        return Ok(None);
    };
    let Some(previous_output) = open.sections.nodes.tool.get(&previous_id) else {
        return Ok(None);
    };
    let group_id = previous_output.group.clone();
    let document = &open.transcript.document;
    let Some(group) = document.block(&BlockId(group_id.clone())) else {
        return Ok(None);
    };
    let Some(previous_tool) = document.block(&BlockId(format!("{previous_id}:tool"))) else {
        return Ok(None);
    };
    let section_id = section.id();
    let owns = |id: &BlockId| open.transcript.block_owner(id) == Some(owner);
    if !owns(&group.id) || !owns(&previous_tool.id) {
        return Ok(None);
    }
    let (Some(group_node), Some(previous_node)) =
        (&group.metadata.node, &previous_tool.metadata.node)
    else {
        return Ok(None);
    };
    if group_node.kind != NodeKind::ToolGroup
        || previous_node.parent.as_ref() != Some(&group_node.id)
    {
        return Ok(None);
    }
    let (Some(group_fold), Some(previous_fold)) = (
        group
            .metadata
            .fold
            .iter()
            .find(|fold| fold.id == group_node.id),
        previous_tool
            .metadata
            .fold
            .iter()
            .find(|fold| fold.id == previous_node.id),
    ) else {
        return Ok(None);
    };
    if group_fold.end != previous_fold.end {
        return Ok(None);
    }
    let anchor = group_fold.end.block.clone();
    if !owns(&anchor) {
        return Ok(None);
    }
    let mut parent = vec![group.id.clone()];
    let mut current = group_node;
    while let Some(id) = &current.parent {
        let Some(block) = open
            .sections
            .nodes
            .anchor(&id.0)
            .and_then(|id| document.block(id))
        else {
            return Ok(None);
        };
        if !owns(&block.id) {
            return Ok(None);
        }
        let Some(node) = &block.metadata.node else {
            return Ok(None);
        };
        parent.push(block.id.clone());
        current = node;
    }
    let Some(summary) = document
        .block(&BlockId(format!("{section_id}:summary")))
        .filter(|block| {
            owns(&block.id)
                && parent.contains(&block.id)
                && block.metadata.transcript_exchange == previous_tool.metadata.transcript_exchange
        })
    else {
        return Ok(None);
    };
    let Some(entry) = open.entry.get_mut(owner) else {
        return Ok(None);
    };
    let (Some(group_heading), Some(exchange_heading)) = (
        entry.activity.tool_group.get_mut(&group_id),
        entry.activity.exchange.get_mut(section_id.as_ref()),
    ) else {
        return Ok(None);
    };
    if !group_heading.accepts_append() {
        return Ok(None);
    }
    let tool = crate::exchange::ThoughtCall {
        id: &tail,
        turn,
        tool,
    };
    let mut projected = super::projection::tool_append_blocks(
        section,
        &tool,
        owner,
        &group_id,
        previous_tool,
        width,
        now_ms,
        &mut open.display,
    )?;
    group_heading.append(tool.tool);
    let instant = section.tool_clock().instant(now_ms);
    let group = group_heading.refresh(group, width, instant)?;
    let summary = exchange_heading.refresh(section, summary, width, now_ms, heading_display)?;
    projected.output.own(owner);
    open.sections
        .nodes
        .tool
        .insert(projected.call, projected.output);
    if let Some(tail) = &mut entry.checklist_tail
        && tail.section_id == section_id.as_ref()
        && tail.after == anchor
        && let Some(last) = projected.block.last()
    {
        tail.after = last.id.clone();
    }
    entry.tool.push(projected.call);
    entry.target.extend(projected.action.keys().cloned());
    open.action.extend(projected.action);
    Ok(Some([
        TranscriptChange::Block {
            block: Box::new(summary),
        },
        TranscriptChange::Block {
            block: Box::new(group),
        },
        TranscriptChange::AppendFoldChild {
            owner: owner.to_owned(),
            anchor,
            parent,
            block: projected.block,
        },
    ]))
}

/// Activate the current Thought's first Tools group without rerendering its commentary.
fn begin_commentary_tool_group(
    open: &mut OpenPresentation,
    owner: &str,
    exchange: &Exchange,
    call: &crate::turn::ToolAddress,
    width: &WidthProfile,
    now_ms: i64,
    heading_display: HeadingDisplay,
) -> Result<Option<[TranscriptChange; 2]>> {
    use crate::turn::{ToolState, TurnState};
    use forge_buffer::{block::TextPosition, identity::BlockId, node::NodeKind};
    use forge_provider_api::AgentMessageRole;

    if owner != exchange.id || open.tool_display(owner, &exchange.id, call).is_some() {
        return Ok(None);
    }
    let Some(turn) = exchange
        .turn
        .last()
        .filter(|turn| turn.provider() == &call.turn && turn.state() == TurnState::Running)
    else {
        return Ok(None);
    };
    let Some((turn_id, tool, _)) = exchange.tool_history_record(call) else {
        return Ok(None);
    };
    let name = tool.title.split('(').next().unwrap_or_default().trim();
    if tool.state() != ToolState::Running
        || tool.kind == "file_change"
        || name.ends_with("agent_spawn")
        || name.ends_with("question_ask")
    {
        return Ok(None);
    }
    let tool_id = format!("{turn_id}:content:{}", call.item_id);
    let Some(section) = exchange.conversation_section_for_node(&tool_id) else {
        return Ok(None);
    };
    if section.collection().is_some() || section.tool_clock().clock.started_at_ms().is_none() {
        return Ok(None);
    }
    let mut nodes = section.nodes().rev();
    if nodes.next().is_none_or(|node| node.id() != tool_id) {
        return Ok(None);
    }
    let Some(thought) = nodes.next().filter(|node| {
        exchange.message_for_node(node).is_some_and(|message| {
            message.role() == Some(AgentMessageRole::Commentary) && message.has_visible_text
        }) && exchange.tool_history_location(turn_id, &call.item_id) == Some((node.id(), 0, 0))
    }) else {
        return Ok(None);
    };
    let anchor = BlockId(thought.id().to_owned());
    let section_id = section.id();
    let summary = BlockId(format!("{section_id}:summary"));
    let transcript = &open.transcript;
    let Some(heading) = transcript.document.block(&summary) else {
        return Ok(None);
    };
    let Some(parent) = heading
        .metadata
        .node
        .as_ref()
        .filter(|node| node.kind == NodeKind::Exchange && node.parent.is_none())
    else {
        return Ok(None);
    };
    let Some(previous) = transcript.document.block(&anchor).filter(|block| {
        block.metadata.fold.is_empty()
            && block.metadata.node.as_ref().is_some_and(|node| {
                node.kind == NodeKind::Thought && node.parent.as_ref() == Some(&parent.id)
            })
    }) else {
        return Ok(None);
    };
    let at_section_end = heading.metadata.fold.iter().any(|fold| {
        fold.id == parent.id
            && fold.end.block == anchor
            && fold.end.position
                == (TextPosition {
                    row: previous.text.row_count(),
                    column: 0,
                })
    });
    if !at_section_end
        || [heading, previous].into_iter().any(|block| {
            transcript.block_owner(&block.id) != Some(owner)
                || block.metadata.transcript_exchange.as_deref() != Some(section_id.as_ref())
        })
    {
        return Ok(None);
    }
    let Some(entry) = open.entry.get_mut(owner) else {
        return Ok(None);
    };
    if entry.activity_tail.as_ref().is_none_or(|tail| {
        tail.section_id != section_id.as_ref()
            || previous
                .metadata
                .node
                .as_ref()
                .and_then(|node| node.order.checked_add(1))
                != Some(tail.next_order)
    }) {
        return Ok(None);
    }
    let Some(exchange_heading) = entry.activity.exchange.get_mut(section_id.as_ref()) else {
        return Ok(None);
    };
    let placement = super::projection::FirstToolGroup::Commentary(crate::exchange::ThoughtCall {
        id: &tool_id,
        turn,
        tool,
    });
    let Some(mut projected) = super::projection::first_tool_group(
        section,
        placement,
        owner,
        previous,
        width,
        now_ms,
        heading_display,
        &mut open.display,
    )?
    else {
        return Ok(None);
    };
    exchange_heading.attach_live_tool();
    let heading = exchange_heading.refresh(section, heading, width, now_ms, heading_display)?;
    if let Some(tail) = &mut entry.checklist_tail
        && tail.section_id == section_id.as_ref()
        && tail.after == anchor
        && let Some(last) = projected.branch.block.last()
    {
        tail.after = last.id.clone();
    }
    entry
        .activity
        .tool_group
        .insert(projected.group_id, projected.group);
    projected.branch.output.own(owner);
    open.sections
        .nodes
        .tool
        .insert(projected.branch.call, projected.branch.output);
    entry.tool.push(projected.branch.call);
    entry.target.extend(projected.branch.action.keys().cloned());
    open.action.extend(projected.branch.action);
    Ok(Some([
        TranscriptChange::Block {
            block: Box::new(heading),
        },
        TranscriptChange::ReplaceFoldLeaf {
            owner: owner.to_owned(),
            anchor,
            parent: vec![summary],
            block: projected.branch.block,
        },
    ]))
}

/// Fill the current section's empty activity tail with its first ordinary running tool.
fn begin_visible_tool_group(
    open: &mut OpenPresentation,
    owner: &str,
    exchange: &Exchange,
    call: &crate::turn::ToolAddress,
    width: &WidthProfile,
    now_ms: i64,
    heading_display: HeadingDisplay,
) -> Result<Option<TranscriptChange>> {
    use forge_buffer::{identity::BlockId, node::NodeKind};

    let nested = owner != exchange.id;
    if open.tool_display(owner, &exchange.id, call).is_some() {
        return Ok(None);
    }
    let Some((turn_id, tool, _)) = exchange.tool_history_record(call) else {
        return Ok(None);
    };
    if tool.state() != crate::turn::ToolState::Running || tool.kind == "file_change" {
        return Ok(None);
    }
    let tail = format!("{turn_id}:content:{}", call.item_id);
    let Some(section) = exchange.conversation_section_for_node(&tail) else {
        return Ok(None);
    };
    if exchange.turn.len() != 1
        || !exchange.turn.last().is_some_and(|turn| {
            turn.provider() == &call.turn && turn.state() == crate::turn::TurnState::Running
        })
    {
        return Ok(None);
    }
    let mut nodes = section.nodes();
    let Some(node) = nodes.next().filter(|node| node.id() == tail) else {
        return Ok(None);
    };
    if nodes.next().is_some() {
        return Ok(None);
    }
    let section_id = section.id();
    let anchor = BlockId(format!("{section_id}:summary"));
    let (previous, parent) =
        if nested {
            let Some((previous, parent)) = observed_activity_leaf(open, owner, section) else {
                return Ok(None);
            };
            (previous, parent)
        } else {
            if !open.transcript.is_entry_tail(owner, &anchor) {
                return Ok(None);
            }
            let Some(previous) = open.transcript.document.block(&anchor).filter(|block| {
                block.metadata.fold.is_empty()
                    && block.metadata.node.as_ref().is_some_and(|node| {
                        node.kind == NodeKind::Exchange && node.parent.is_none()
                    })
            }) else {
                return Ok(None);
            };
            (previous.clone(), Vec::new())
        };
    let Some(entry) = open.entry.get_mut(owner) else {
        return Ok(None);
    };
    let Some(mut projected) = super::projection::first_tool_group(
        section,
        super::projection::FirstToolGroup::EmptyActivity(node),
        owner,
        &previous,
        width,
        now_ms,
        heading_display,
        &mut open.display,
    )?
    else {
        return Ok(None);
    };
    if let Some(tail) = &mut entry.checklist_tail
        && tail.section_id == section_id.as_ref()
        && tail.after == anchor
        && let Some(last) = projected.branch.block.last()
    {
        tail.after = last.id.clone();
    }
    if let Some(tail) = &mut entry.activity_tail
        && tail.section_id == section_id.as_ref()
        && let Some(root) = projected
            .branch
            .block
            .first()
            .and_then(|block| block.metadata.node.as_ref())
    {
        tail.next_order = projected
            .branch
            .block
            .iter()
            .filter(|block| {
                block
                    .metadata
                    .node
                    .as_ref()
                    .is_some_and(|node| node.parent.as_ref() == Some(&root.id))
            })
            .count();
    }
    entry.activity.exchange.insert(
        section_id.to_string(),
        projected
            .heading
            .context("first tool group lost its exchange heading")?,
    );
    entry
        .activity
        .tool_group
        .insert(projected.group_id, projected.group);
    projected.branch.output.own(owner);
    open.sections
        .nodes
        .tool
        .insert(projected.branch.call, projected.branch.output);
    entry.tool.push(projected.branch.call);
    entry.target.extend(projected.branch.action.keys().cloned());
    open.action.extend(projected.branch.action);
    let block = projected.branch.block;
    Ok(Some(if nested {
        TranscriptChange::ReplaceFoldLeaf {
            owner: owner.to_owned(),
            anchor,
            parent,
            block,
        }
    } else {
        TranscriptChange::ActivateActivity {
            owner: owner.to_owned(),
            anchor,
            block,
        }
    }))
}

fn retain_patch(open: &mut OpenPresentation, patch: BufferPatch) -> Result<()> {
    let bytes = crate::limits::serialized_size(&patch)?;
    while open.pending.len() >= 64 || open.pending_bytes + bytes > MAX_PENDING_BYTES {
        let Some((_, removed)) = open.pending.pop_front() else {
            break;
        };
        open.pending_bytes -= removed;
    }
    if bytes <= MAX_PENDING_BYTES {
        open.pending_bytes += bytes;
        open.pending.push_back((patch, bytes));
    } else {
        open.pending.clear();
        open.pending_bytes = 0;
    }
    Ok(())
}

fn retain_patches(open: &mut OpenPresentation, _source_patches: Vec<BufferPatch>) -> Result<()> {
    if open.batch_section_refresh {
        open.section_refresh_pending = true;
        return Ok(());
    }
    refresh_sections(open)
}

fn flush_open_document(
    open: &mut OpenPresentation,
    timeline: &TimelineStream,
    session_id: &str,
    now_ms: i64,
) -> Result<()> {
    if open.section_refresh_pending {
        open.transcript.combine_section_changes();
        refresh_sections(open)?;
    }
    if open.status_refresh_pending {
        let status = open
            .agent_scope
            .is_none()
            .then(|| timeline.entry(&format!("{session_id}:status")))
            .flatten();
        if let Some(entry) = status {
            let width = open.transcript.views.profile().unwrap_or(&open.last_width);
            let projection = super::status::StatusProjection::render(entry, width, now_ms)?;
            open.status.apply(projection)?;
        } else {
            open.status.clear()?;
        }
        open.status_refresh_pending = false;
    }
    Ok(())
}

fn refresh_sections(open: &mut OpenPresentation) -> Result<()> {
    open.section_refresh_pending = false;
    if let Some(failure) = &open.failure {
        return Err(super::TranscriptProjectionFailure::new(failure.clone()).into());
    }
    let patches = match open.sections.refresh(&mut open.transcript) {
        Ok(patches) => patches,
        Err(failure) => {
            let diagnostic = format!("loaded section projection: {failure:#}");
            open.failure = Some(diagnostic.clone());
            return Err(super::TranscriptProjectionFailure::new(diagnostic).into());
        }
    };
    for patch in patches {
        retain_patch(open, patch)?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Preserve input meaning separately from queue or steering delivery.
    #[derive(Clone, Debug, Deserialize, PartialEq, Eq)]
    #[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
    pub enum StagedContent {
        Message,
        QuestionResponse {
            responses: Vec<forge_provider_api::QuestionReply>,
        },
    }

    #[derive(Clone, Debug, Deserialize, PartialEq, Eq)]
    #[serde(untagged)]
    pub enum StagedInput {
        Text(String),
        Message {
            id: String,
            text: String,
            content: StagedContent,
            #[serde(default)]
            failed: bool,
            failure_notice: Option<String>,
        },
    }

    impl From<&str> for StagedInput {
        fn from(text: &str) -> Self {
            Self::Text(text.into())
        }
    }

    impl From<String> for StagedInput {
        fn from(text: String) -> Self {
            Self::Text(text)
        }
    }

    fn set_staging(
        owner: &mut SessionPresentation,
        document: &DocumentId,
        queue: Vec<StagedInput>,
        steering: Vec<StagedInput>,
        paused: Option<String>,
        questions: &crate::question::QuestionSnapshot,
    ) -> Result<()> {
        let rows = staging::PendingInputRows::resolve(queue, steering, paused, questions)?;
        let open = OpenPresentation::document_mut(&mut owner.open, document)?;
        let width = open.transcript.views.profile().unwrap_or(&open.last_width);
        open.staging
            .replace_pending(rows, &owner.timeline, width, &mut open.status)
    }

    #[test]
    fn only_active_declaration_comparisons_add_transcript_content() -> Result<()> {
        use crate::session::state_machine::{ExecutionStatus, WorkflowActivity};

        let mut owner = SessionPresentation::new("session".into());
        owner.initialize(Vec::new())?;
        let document = DocumentId("comparison".into());
        let opened = owner.open(
            document.clone(),
            ViewId("comparison".into()),
            WidthProfile::default(),
        )?;
        owner.update_live(None, SessionPhase::Idle, false)?;
        owner.sync(&document, opened.transcript.revision)?;
        assert_eq!(owner.snapshot(&document)?.revision, opened.transcript.revision);
        let working = SessionPhase::Working {
            duration_ms: 0,
            started_at_ms: None,
            activity: WorkflowActivity::Implementing,
            reasoning_summary: None,
            running_tool: None,
            execution: Some(Box::new(ExecutionStatus {
                id: "execution".into(),
                progress: crate::plan::execution::SemanticProgress {
                    missing: vec!["src/main.rs: entry point".into()],
                    ..Default::default()
                },
            })),
        };
        owner.update_live(None, working, false)?;
        owner.sync(&document, opened.transcript.revision)?;
        let comparison = owner.snapshot(&document)?;
        assert!(comparison.block.iter().flat_map(|block| block.text.rows())
            .any(|row| row.contains("Declaration comparison")));
        owner.update_live(None, SessionPhase::Idle, false)?;
        owner.sync(&document, comparison.revision)?;
        assert_eq!(owner.document(&document)?.transcript.entry_ids().count(), 0);
        Ok(())
    }

    #[test]
    fn live_insertions_use_creation_time_then_numeric_identity() -> Result<()> {
        let mut owner = SessionPresentation::new("session".into());
        owner.initialize(Vec::new())?;
        let document = DocumentId("chronology".into());
        owner.open(
            document.clone(),
            ViewId("chronology".into()),
            WidthProfile::default(),
        )?;
        for (id, time) in [("10", 20), ("2", 20), ("12", 10)] {
            let TimelineEntry::Exchange { mut exchange, .. } = interaction_entry(id) else {
                unreachable!()
            };
            exchange.created_at_ms = time;
            owner.update_live(Some(*exchange), SessionPhase::Idle, false)?;
        }
        assert_eq!(
            owner.document(&document)?.transcript.entry_ids().collect::<Vec<_>>(),
            ["12", "2", "10"],
        );
        Ok(())
    }

    #[test]
    fn indexed_history_keeps_its_position_when_the_live_entries_change() -> Result<()> {
        use crate::timeline::{SessionEventKind, SessionEventRecord, TimelineOwner};

        let history_root = tempfile::tempdir()?;
        let width = WidthProfile::default();
        let retained = super::super::transcript::TranscriptRenderer::new(&width)?.literal(
            BlockId("history-event:1".into()),
            "Saved prompt",
            0,
        )?;
        let omitted = || TimelineEntry::SessionEvent {
            id: "old-task-progress".into(),
            created_at_ms: 0,
            event: SessionEventRecord {
                id: "old-task-progress".into(),
                created_at_ms: 0,
                session_id: "session".into(),
                owner: TimelineOwner::session("session"),
                detail: SessionEventKind::TaskAdvancement {
                    message: "Old task progress".into(),
                },
            },
        };
        let mut owner = SessionPresentation::new("session".into());
        owner.initialize(vec![omitted(), interaction_entry("kept")])?;
        let document = DocumentId("indexed-order".into());
        let opened = owner.open_projected(
            document.clone(),
            ViewId("indexed-order".into()),
            width.clone(),
            Some(DocumentPage {
                entries: vec![ProjectedEntry::retained_block(retained, &width, false)?],
                next: None,
                history_root: history_root.path().to_path_buf(),
            }),
        )?;
        let mut revised = interaction_entry("kept");
        let TimelineEntry::Exchange { exchange, .. } = &mut revised else {
            unreachable!()
        };
        exchange.prompt = "Updated live prompt".into();
        exchange.opening = crate::exchange::ExchangeOpening::user_text(exchange.prompt.clone());
        owner.reconcile(vec![interaction_entry("added"), omitted(), revised])?;
        owner.sync(&document, opened.transcript.revision)?;
        assert_eq!(
            owner
                .document(&document)?
                .transcript
                .entry_ids()
                .collect::<Vec<_>>(),
            ["history-event:1", "added", "kept"],
        );
        let current = owner.snapshot(&document)?;
        assert!(
            current
                .block
                .iter()
                .flat_map(|block| block.text.rows())
                .any(|row| row.contains("Updated live prompt"))
        );

        owner.reconcile(vec![interaction_entry("newer")])?;
        owner.sync(&document, current.revision)?;
        assert_eq!(
            owner
                .document(&document)?
                .transcript
                .entry_ids()
                .collect::<Vec<_>>(),
            ["history-event:1", "newer"],
        );
        Ok(())
    }

    #[test]
    fn suggestion_pages_follow_the_reply_without_reloading_the_parent() -> Result<()> {
        use super::super::nodes::{NodeAction, NodeRequest};
        let mut exchange: Exchange = serde_json::from_value(serde_json::json!({
            "id":"suggest", "session_id":"session", "agent_id":"primary", "ordinal":1,
            "prompt": "```lua a.lua#L1-L1\none\n```", "state":"running", "created_at_ms":0,
            "attributed_matches_checkpoint":false, "node_list":[]
        }))?;
        exchange.resume(0)?;
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 0)?;
        let reply = format!("Before.\n\n```suggestion 1-1\n{}```\n\nAfter.", "two\n".repeat(260));
        exchange.observe_event(&crate::turn::test_support::message(
            &address, "answer", Some(forge_provider_api::AgentMessageRole::Response), &reply,
        ), 1)?;
        exchange.observe_event(&crate::turn::test_support::message_completed(
            &address, "answer", &reply,
        ), 2)?;
        let mut owner = SessionPresentation::new(exchange.session_id.clone());
        owner.update_live(Some(exchange), SessionPhase::Idle, false)?;
        let document = DocumentId("suggestion".into());
        let view = ViewId("suggestion-view".into());
        let width = WidthProfile::default();
        let mut frame = owner.open(document.clone(), view.clone(), width.clone())?.transcript;
        for sequence in 1..=3 {
            let block = frame.block.iter().find(|block| !block.metadata.gutter.is_empty())
                .context("missing embedded suggestion")?;
            assert_eq!(block.metadata.gutter.len(), (sequence * 128).min(261));
            assert!(block.text.rows().any(|row| row.contains("After.")));
            if sequence == 3 {
                assert!(block.metadata.section.is_empty());
                break;
            }
            let section = &block.metadata.section[0];
            assert_eq!(section.revision, sequence as u64);
            owner.dispatch(PresentationRequest::Node {
                request: NodeRequest {
                    document: document.clone(), view: view.clone(), sequence: sequence as u64,
                    node: section.id.0.clone(), generation: block.metadata.node.as_ref().unwrap().generation,
                    action: NodeAction::LoadMore, rows: 40, width: width.clone(),
                },
            })?;
            let sync = owner.sync(&document, frame.revision)?;
            assert!(sync.snapshot.is_none());
            assert!(!sync.patch.is_empty());
            frame = owner.snapshot(&document)?;
        }
        Ok(())
    }

    /// Materialize the final source state when a document sync joins several live edits.
    #[test]
    fn document_sync_flushes_pending_section_changes() -> Result<()> {
        let mut presentation = SessionPresentation::new("session".into());
        presentation.enable_document_batching();
        presentation.initialize(vec![interaction_entry("first")])?;
        let document = DocumentId("batched-sections".into());
        let opened = presentation.open(
            document.clone(),
            ViewId("batched-sections".into()),
            WidthProfile::default(),
        )?;

        presentation.reconcile(vec![
            interaction_entry("first"),
            interaction_entry("second"),
        ])?;
        presentation.reconcile(vec![
            interaction_entry("second"),
            interaction_entry("third"),
        ])?;
        let open = presentation.document(&document)?;
        assert_eq!(
            open.transcript.entry_ids().collect::<Vec<_>>(),
            ["second", "third"]
        );
        assert_eq!(
            open.sections.document.entry_ids().collect::<Vec<_>>(),
            ["first"]
        );

        let sync = presentation.sync(&document, opened.transcript.revision)?;
        assert!(sync.snapshot.is_none());
        let revision = sync.patch.last().context("missing section patches")?.next;
        let open = presentation.document(&document)?;
        assert_eq!(
            open.sections.document.entry_ids().collect::<Vec<_>>(),
            ["second", "third"]
        );
        assert!(presentation.sync(&document, revision)?.patch.is_empty());
        Ok(())
    }

    /// Expand an existing group while a new tool and commentary are waiting to render.
    #[test]
    fn expanding_tool_group_synchronizes_pending_tool_and_commentary() -> Result<()> {
        use super::super::nodes::{NodeAction, NodeRequest};
        use forge_buffer::node::NodeKind;
        use forge_provider_api::{
            AgentMessageRole, AgentMessageStart, InspectableArguments, ItemEvent, ItemId,
            ItemStart, MessageClassification, ProviderEvent, TextUpdate, ToolDescriptor,
            ToolItemEvent,
        };

        let mut exchange = crate::storage::test::running_exchange("batch-tool-group");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 40)?;
        let scope = address.scope.clone().into();
        let event = |id, event| ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: id,
            event,
        };
        let tool = |title: &str| {
            ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                semantics: Default::default(),
                name: "shell".into(),
                title: title.into(),
                arguments: InspectableArguments::new(serde_json::json!({})),
            }))
        };
        exchange.observe_provider_evidence(
            &scope,
            &event(ItemId::new("first")?, tool("First tool")),
            41,
            Vec::new(),
        )?;

        let mut owner = SessionPresentation::new(exchange.session_id.clone());
        owner.enable_document_batching();
        owner.update_live(Some(exchange.clone()), SessionPhase::Idle, false)?;
        let document = DocumentId("batch-tool-group".into());
        let view = ViewId("batch-tool-group-view".into());
        let width = WidthProfile::default();
        let opened = owner.open(document.clone(), view.clone(), width.clone())?;
        let group = opened
            .transcript
            .block
            .iter()
            .find_map(|block| {
                block
                    .metadata
                    .node
                    .as_ref()
                    .filter(|node| node.kind == NodeKind::ToolGroup)
            })
            .context("missing folded tool group")?;

        let second = exchange.observe_provider_evidence(
            &scope,
            &event(ItemId::new("second")?, tool("Pending tool")),
            42,
            Vec::new(),
        )?;
        owner.update_tool_lifecycle(&exchange, &second.tool_lifecycle.context("pending tool")?)?;
        let message = exchange.observe_provider_evidence(
            &scope,
            &event(
                ItemId::new("commentary")?,
                ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                    text: Arc::new("Pending commentary".to_owned()),
                    classification: MessageClassification::Known(AgentMessageRole::Commentary),
                })),
            ),
            43,
            Vec::new(),
        )?;
        owner.update_message(&exchange, &message.message.context("pending commentary")?)?;
        assert_eq!(
            owner.snapshot(&document)?.revision,
            opened.transcript.revision
        );

        owner.dispatch(PresentationRequest::Node {
            request: NodeRequest {
                document: document.clone(),
                view: view.clone(),
                sequence: 1,
                node: group.id.0.clone(),
                generation: group.generation,
                action: NodeAction::SetExpansion { expanded: true },
                rows: 80,
                width: width.clone(),
            },
        })?;
        let sync = owner.sync(&document, opened.transcript.revision)?;
        assert!(sync.snapshot.is_none());
        let revision = sync.patch.last().context("missing combined update")?.next;
        let snapshot = owner.snapshot(&document)?;
        let transcript = serde_json::to_string(&snapshot)?;
        assert!(transcript.contains("Pending tool"), "{transcript}");
        assert!(transcript.contains("Pending commentary"), "{transcript}");
        assert_eq!(snapshot.revision, revision);

        let call = crate::turn::ToolAddress {
            turn: address.clone(),
            item_id: ItemId::new("second")?,
        };
        let output = |text: &str| ItemEvent::Tool {
            event: ToolItemEvent::Output(TextUpdate::Append(text.into())),
        };
        let started = exchange.observe_provider_evidence(
            &scope,
            &event(
                call.item_id.clone(),
                ItemEvent::Tool {
                    event: ToolItemEvent::ExecutionStarted,
                },
            ),
            44,
            Vec::new(),
        )?;
        owner.update_tool_lifecycle(
            &exchange,
            &started.tool_lifecycle.context("tool execution")?,
        )?;
        let seed = exchange.observe_provider_evidence(
            &scope,
            &event(call.item_id.clone(), output("initial output\n")),
            45,
            Vec::new(),
        )?;
        owner.append_tool_output(&exchange, seed.tool_output.context("initial output")?)?;
        owner.sync(&document, revision)?;
        let open = owner.document(&document)?;
        let display = open
            .tool_display(&exchange.id, &exchange.id, &call)
            .context("tool display")?;
        let id = format!("{display}:tool");
        let generation = open
            .sections
            .nodes
            .generation(&id)
            .context("tool generation")?;
        owner.dispatch(PresentationRequest::Node {
            request: NodeRequest {
                document: document.clone(),
                view,
                sequence: 2,
                node: id.clone(),
                generation,
                action: NodeAction::SetExpansion { expanded: true },
                rows: 80,
                width,
            },
        })?;
        owner.sync(&document, revision)?;
        let snapshot = owner.snapshot(&document)?;
        let tool = |snapshot: &BufferSnapshot| {
            snapshot
                .block
                .iter()
                .filter_map(|block| block.metadata.node.as_ref())
                .find(|node| node.id.0 == id)
                .map(|node| node.content_revision)
                .context("missing tool heading")
        };
        let content_revision = tool(&snapshot)?;
        for text in ["first held output\n", "second held output\n"] {
            let observed = exchange.observe_provider_evidence(
                &scope,
                &event(call.item_id.clone(), output(text)),
                46,
                Vec::new(),
            )?;
            owner.append_tool_output(&exchange, observed.tool_output.context("held output")?)?;
        }
        owner.sync(&document, snapshot.revision)?;
        let snapshot = owner.snapshot(&document)?;
        assert_eq!(tool(&snapshot)?, content_revision + 1);
        let transcript = serde_json::to_string(&snapshot)?;
        assert!(transcript.contains("first held output"), "{transcript}");
        assert!(transcript.contains("second held output"), "{transcript}");
        Ok(())
    }

    #[test]
    fn saved_child_action_loads_its_exact_history_without_a_live_run() -> Result<()> {
        let root = tempfile::tempdir()?;
        #[expect(
            clippy::disallowed_methods,
            reason = "initialize an isolated history fixture"
        )]
        let store = SqliteStore::open(root.path())?;
        #[expect(
            clippy::disallowed_methods,
            reason = "seed committed display rows without operational events"
        )]
        let connection = rusqlite::Connection::open(
            crate::storage::state::directory(root.path()).join("state.sqlite3"),
        )?;
        connection.execute_batch(
            "PRAGMA foreign_keys = ON;
             INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
                 settings, deleted, created_at_ms, updated_at_ms)
             VALUES ('parent', '.', 'Parent', 0, NULL, 'mock', '{}', 0, 1, 3),
                    ('child', '.', 'Child', 4, 'parent', 'mock', '{}', 0, 1, 3);
             INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms,
                 opening_kind, opening_stream_id, opening_text, opening_text_end_byte)
             VALUES (1, 'parent', 3, 1, 3, 0, 'parent-text', 'Main', 4),
                    (2, 'child', 3, 1, 2, 0, 'first-text', 'Task', 4),
                    (3, 'child', 3, 2, 3, 0, 'later-text', 'Next', 4);
             INSERT INTO exchange_summary (
                 exchange_id, opening_text_end_byte, thinking_has_detail,
                 tool_count, tool_success_count, tool_failure_count, tool_denial_count,
                 check_has_detail, check_run_count, check_definition_count,
                 check_definition_passed_count, check_case_count, check_case_passed_count,
                 checklist_item_count, checklist_completed_count, checklist_superseded_count,
                 timeline_has_notices
             )
             SELECT id, 4, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
             FROM exchange;",
        )?;
        let width = WidthProfile::default();
        let mut owner = SessionPresentation::new("parent".into());
        let document = DocumentId("saved-child".into());
        let block = super::super::transcript::TranscriptRenderer::new(&width)?.literal(
            BlockId("assignment".into()),
            "First assignment",
            0,
        )?;
        let mut entry = ProjectedEntry::retained_block(block, &width, false)?;
        super::super::projection::retained_row_action(
            &mut entry,
            TranscriptAction::AgentExchange {
                session_id: "child".into(),
                exchange_id: "2".into(),
            },
        );
        owner.open_projected(
            document.clone(),
            ViewId("view".into()),
            width,
            Some(DocumentPage {
                entries: vec![entry],
                next: None,
                history_root: root.path().to_path_buf(),
            }),
        )?;
        let select = |exchange_id: Option<&str>, sequence| PresentationRequest::SelectAgent {
            document: document.clone(),
            sequence,
            run_id: exchange_id.map(|_| "child".into()),
            exchange_id: exchange_id.map(str::to_owned),
        };
        assert!(owner.dispatch(select(Some("3"), 1)).is_err());
        assert_eq!(owner.document(&document)?.agent_scope, None);
        owner.dispatch(select(Some("2"), 2))?;
        assert_eq!(
            owner
                .document(&document)?
                .transcript
                .entry_ids()
                .collect::<Vec<_>>(),
            ["2", "3"]
        );
        assert_eq!(
            owner.document(&document)?.saved_agent_session(),
            Some("child")
        );
        owner.dispatch(select(None, 3))?;
        assert_eq!(owner.document(&document)?.saved_agent_session(), None);
        assert_eq!(
            owner
                .document(&document)?
                .transcript
                .entry_ids()
                .collect::<Vec<_>>(),
            ["1"]
        );
        drop(store);
        Ok(())
    }

    #[test]
    fn transcript_sync_borrows_retained_patches_and_returns_a_snapshot_for_a_gap() -> Result<()> {
        let mut owner = SessionPresentation::new("session".into());
        owner.initialize(vec![interaction_entry("first")])?;
        let document = DocumentId("retained-patches".into());
        let opened = owner.open(
            document.clone(),
            ViewId("retained-patches".into()),
            WidthProfile::default(),
        )?;
        owner.reconcile(vec![
            interaction_entry("first"),
            interaction_entry("second"),
        ])?;
        owner.reconcile(vec![
            interaction_entry("first"),
            interaction_entry("second"),
            interaction_entry("third"),
        ])?;

        let open = owner.document(&document)?;
        let first = std::ptr::from_ref(&open.pending.front().context("retained patch")?.0);
        let current = open.sections.document.document.revision();
        let response = owner.sync(&document, opened.transcript.revision)?;
        assert!(response.snapshot.is_none());
        assert!(std::ptr::eq(response.patch[0], first));
        let replica = response
            .patch
            .into_iter()
            .try_fold(opened.transcript, |replica, patch| {
                forge_buffer::patch::apply_snapshot_reference(&replica, patch)
            })?;
        assert_eq!(replica.revision, current);

        // Leave the earlier retained patch in place while the caller misses a later revision.
        let open = owner.open.as_mut().context("open transcript")?;
        let (_, bytes) = open.pending.pop_back().context("last retained patch")?;
        open.pending_bytes -= bytes;
        let earlier = open.pending.front().context("retained prefix")?.0.base;
        let response = owner.sync(&document, earlier)?;
        assert!(response.patch.is_empty());
        assert_eq!(response.snapshot.context("gap snapshot")?.revision, current);
        Ok(())
    }

    #[test]
    fn live_read_rows_reach_only_their_retained_document_owner() -> Result<()> {
        use crate::agent::Agent;
        use crate::exchange::{ExchangeNode, ExchangePhase};
        use crate::provider::{HarnessEvent, HostEvent};
        use forge_buffer::identity::BlockId;
        use forge_provider_api::{InstructionRead, ItemId, ProviderEvent, TurnEvent};

        let mut root = crate::storage::test::running_exchange("read-root");
        let root_turn = crate::turn::test_support::address(&root, "root-turn");
        root.start_turn(root_turn.clone(), 30)?;
        let run = Agent::pending(&root.session_id, "reader", "Read the skill", 30);
        root.append_delegation(&run.id, "spawn", "Read the skill", 30)?;
        let Some(ExchangeNode::AgentReference { agent }) = root.node_list.last() else {
            anyhow::bail!("missing child delegation");
        };
        let mut child = Exchange::delegated(&root.session_id, agent, 1);
        child.phase = ExchangePhase::Running;
        child.resume(30)?;
        let child_turn = crate::turn::test_support::address(&child, "child-turn");
        child.start_turn(child_turn.clone(), 30)?;
        let mut retained_root = crate::storage::test::running_exchange("read-root");
        retained_root.start_turn(root_turn.clone(), 30)?;
        retained_root.append_content_node(ExchangeNode::AgentReference {
            agent: agent.clone(),
        });
        let mut retained_child = Exchange::delegated(&root.session_id, agent, 1);
        retained_child.phase = ExchangePhase::Running;
        retained_child.resume(30)?;
        retained_child.start_turn(child_turn.clone(), 30)?;

        let run_id = run.id.clone();
        let status_id = format!("{}:status", root.session_id);
        let status = SessionPhase::resolve_status(None, None, Some(&root));
        let mut owner = SessionPresentation::new(root.session_id.clone());
        owner.initialize(vec![
            TimelineEntry::Exchange {
                id: root.id.clone(),
                created_at_ms: 0,
                exchange: Box::new(retained_root),
                agent_by_id: HashMap::from([(
                    run_id.clone(),
                    TimelineEntry::AgentLifecycle {
                        id: run_id.clone(),
                        created_at_ms: run.created_at_ms,
                        run: Box::new(run),
                        exchange: vec![retained_child],
                        agent: Vec::new(),
                    },
                )]),
            },
            TimelineEntry::Status {
                id: status_id,
                created_at_ms: 0,
                status: status.clone(),
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            },
        ])?;
        let retained_child = owner
            .timeline
            .projected_exchange(0, &child.id)
            .unwrap()
            .id
            .as_ptr();
        let retained_root = owner
            .timeline
            .projected_exchange(0, &root.id)
            .unwrap()
            .id
            .as_ptr();
        let document = DocumentId("live-reads".into());
        owner.open(
            document.clone(),
            ViewId("view".into()),
            WidthProfile::default(),
        )?;
        owner.dispatch(PresentationRequest::SelectAgent {
            document: document.clone(),
            sequence: 1,
            run_id: Some(run_id),
            exchange_id: None,
        })?;

        let read_root = crate::provider::test_support::native_event(
            root_turn.scope.clone(),
            ProviderEvent::Turn {
                thread_id: root_turn.thread_id.clone(),
                turn_id: root_turn.turn_id.clone(),
                event: TurnEvent::InstructionRead(InstructionRead {
                    path: "/fixture/AGENTS.md".into(),
                    file_name: "AGENTS.md".into(),
                }),
            },
        );
        let root_start = root.source_node_count();
        assert!(root.observe_event(&read_root, 40)?);
        let root_patch = owner
            .append_read_rows(&root, root_start, Some((&status, false)))?
            .context("compatible root read")?;
        let [TimelineOperation::Replace { entry, .. }] = root_patch.operation.as_slice() else {
            anyhow::bail!("expected one root read update");
        };
        assert_eq!(entry.changed_exchange.as_deref(), Some(root.id.as_str()));
        let wire = serde_json::to_value(&root_patch.operation[0])?;
        assert_eq!(wire["kind"], "replace");
        assert!(wire["entry"].get("changed_exchange").is_none());
        let root_read = BlockId(root.node_list.last().unwrap().id().to_owned());
        assert!(
            owner
                .document(&document)?
                .transcript
                .document
                .block(&root_read)
                .is_none()
        );

        let read_child = HarnessEvent::Host {
            scope: child_turn.scope.clone().into(),
            event: HostEvent::SkillRead {
                thread_id: child_turn.thread_id.clone(),
                turn_id: child_turn.turn_id.clone(),
                item_id: ItemId::new("skill-tool")?,
                read: vec![crate::skill::SkillRead {
                    resource_id: "recipe".into(),
                    name: "Recipe".into(),
                    path: "/fixture/SKILL.md".into(),
                    tool_id: "skill-tool".into(),
                }],
            },
        };
        let child_start = child.source_node_count();
        assert!(child.observe_event(&read_child, 41)?);
        let child_patch = owner
            .append_read_rows(&child, child_start, None)?
            .context("compatible child read")?;
        let [TimelineOperation::Replace { entry, .. }] = child_patch.operation.as_slice() else {
            anyhow::bail!("expected one child read update");
        };
        assert_eq!(entry.changed_exchange.as_deref(), Some(child.id.as_str()));
        let child_read = BlockId(child.node_list.last().unwrap().id().to_owned());
        assert!(
            owner
                .document(&document)?
                .transcript
                .document
                .block(&child_read)
                .is_some()
        );
        assert_eq!(
            owner
                .timeline
                .projected_exchange(0, &child.id)
                .unwrap()
                .id
                .as_ptr(),
            retained_child
        );
        assert_eq!(
            owner
                .timeline
                .projected_exchange(0, &root.id)
                .unwrap()
                .id
                .as_ptr(),
            retained_root
        );
        assert!(owner.append_read_rows(&child, child_start, None)?.is_none());

        owner.dispatch(PresentationRequest::SelectAgent {
            document: document.clone(),
            sequence: 2,
            run_id: None,
            exchange_id: None,
        })?;
        assert!(
            owner
                .document(&document)?
                .transcript
                .document
                .block(&root_read)
                .is_some()
        );
        Ok(())
    }

    #[test]
    fn standalone_checklist_splices_only_its_branch_and_retains_fold_choice() -> Result<()> {
        use crate::exchange::{ChecklistItem, ChecklistSnapshot};
        use crate::provider::ChecklistStatus;
        use forge_buffer::{identity::BlockId, text::BufferText};

        let mut source = crate::storage::test::running_exchange("checklist-splice");
        let mut retained = crate::storage::test::running_exchange(&source.id);
        let address = crate::turn::test_support::address(&source, "turn");
        source.start_turn(address.clone(), 30)?;
        retained.start_turn(address.clone(), 30)?;
        let mut owner = SessionPresentation::new(source.session_id.clone());
        owner.initialize(Vec::new())?;
        owner.update_live(Some(retained), SessionPhase::Idle, false)?;
        let document = DocumentId("checklist-splice".into());
        let view = ViewId("checklist-view".into());
        owner.open(document.clone(), view.clone(), WidthProfile::default())?;
        let prompt = BlockId(format!("{}:prompt", source.id));
        let heading = BlockId(format!("{}:provider-checklist", source.id));
        let item_id = BlockId(format!("{}:item", heading.0));
        let removed_id = BlockId(format!("{}:removed", heading.0));
        let open = owner.open.as_mut().context("open transcript")?;
        for transcript in [&mut open.transcript, &mut open.sections.document] {
            let mut block = transcript
                .document
                .block(&prompt)
                .context("checklist prompt")?
                .clone();
            block.text = BufferText::from_rows(["Retained prompt"])?;
            transcript.document.replace_block(block)?;
        }
        let item = |id: &str, status| ChecklistItem {
            id: id.into(),
            provider_id: Some(id.into()),
            title: id.into(),
            priority: None,
            status,
            provider_ordinal: 0,
            attributed: false,
        };
        let mut generation = None;
        for (revision, current) in [
            (
                1,
                vec![
                    item("item", ChecklistStatus::Pending),
                    item("removed", ChecklistStatus::Pending),
                ],
            ),
            (2, vec![item("item", ChecklistStatus::Completed)]),
            (3, Vec::new()),
            (4, vec![item("item", ChecklistStatus::Pending)]),
        ] {
            let previous = source.checklist.as_ref().map(|snapshot| snapshot.revision);
            source.checklist = Some(ChecklistSnapshot {
                scope_id: "native-checklist".into(),
                revision,
                current,
                ..Default::default()
            });
            owner
                .update_exchange_checklist(
                    &source,
                    &address,
                    previous,
                    None,
                    Some((&SessionPhase::Idle, false)),
                )?
                .context("standalone checklist patch")?;
            let open = owner.open.as_mut().context("open transcript")?;
            assert!(open.failure.is_none(), "{:?}", open.failure);
            for transcript in [&open.transcript, &open.sections.document] {
                assert_eq!(
                    transcript
                        .document
                        .block(&prompt)
                        .and_then(|block| block.text.row(0)),
                    Some("Retained prompt")
                );
            }
            assert_eq!(
                open.transcript.document.block(&item_id).is_some(),
                revision != 3
            );
            assert_eq!(
                open.transcript.document.block(&removed_id).is_some(),
                revision == 1
            );
            assert_eq!(
                open.sections.document.document.block(&heading).is_some(),
                revision != 3
            );
            let current_generation = open.sections.nodes.generation(&heading.0);
            match revision {
                1 => {
                    generation = current_generation;
                    open.sections.set(
                        &mut open.transcript,
                        super::super::sections::SectionRequest {
                            view: view.clone(),
                            sequence: 1,
                            id: &heading.0,
                            expanded: false,
                            more: false,
                            page: None,
                        },
                    )?;
                }
                2 => {
                    assert_eq!(current_generation, generation);
                    assert_eq!(open.sections.expansion(&heading.0), Some(false));
                    assert!(open.sections.document.document.block(&item_id).is_none());
                    let row = open
                        .transcript
                        .document
                        .block(&item_id)
                        .context("completed item")?;
                    assert!(row.text.row(0).is_some_and(|line| line.contains("[x]")));
                }
                3 => assert!(current_generation.is_none()),
                4 => {
                    assert_ne!(current_generation, generation);
                    assert!(open.sections.document.document.block(&item_id).is_some());
                }
                _ => unreachable!("scripted checklist revision"),
            }
        }
        Ok(())
    }

    #[test]
    fn unclassified_tail_prose_only_extends_its_activity_fold() -> Result<()> {
        activity_prose_only_extends_its_fold(false)
    }

    #[test]
    fn explicit_commentary_tail_extends_its_activity_without_reprojecting() -> Result<()> {
        activity_prose_only_extends_its_fold(true)
    }

    fn activity_prose_only_extends_its_fold(commentary: bool) -> Result<()> {
        use forge_buffer::{identity::BlockId, text::BufferText};
        use forge_provider_api::{
            AgentMessageRole, AgentMessageStart, InspectableArguments, ItemEvent, ItemId,
            ItemStart, MessageClassification, MessageItemEvent, ProviderEvent, ToolDescriptor,
        };

        struct FixtureClock;
        impl crate::broker::Clock for FixtureClock {
            fn now_ms(&self) -> i64 {
                55
            }
        }

        for with_tool in [false, true]
            .into_iter()
            .filter(|with_tool| !commentary || !with_tool)
        {
            let mut source = crate::storage::test::running_exchange("unclassified-tail");
            let mut retained = crate::storage::test::running_exchange(&source.id);
            let address = crate::turn::test_support::address(&source, "turn");
            source.start_turn(address.clone(), 30)?;
            retained.start_turn(address.clone(), 30)?;
            let scope = address.scope.clone().into();
            let apply = |exchange: &mut Exchange, id: &str, event| {
                exchange.observe_provider_evidence(
                    &scope,
                    &ProviderEvent::Item {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        item_id: ItemId::new(id)?,
                        event,
                    },
                    40,
                    Vec::new(),
                )
            };
            let tool = crate::turn::ToolAddress {
                turn: address.clone(),
                item_id: ItemId::new("existing-tool")?,
            };
            if with_tool {
                for exchange in [&mut source, &mut retained] {
                    apply(
                        exchange,
                        tool.item_id.as_str(),
                        ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                            semantics: Default::default(),
                            name: "shell".into(),
                            title: "echo retained".into(),
                            arguments: InspectableArguments::new(serde_json::json!({})),
                        })),
                    )?;
                }
            }
            let mut owner =
                SessionPresentation::with_clock(source.session_id.clone(), Arc::new(FixtureClock));
            owner.initialize(Vec::new())?;
            owner.update_live(Some(retained), SessionPhase::Idle, false)?;
            let document = DocumentId("unclassified-tail".into());
            let width = WidthProfile::default();
            owner.open(
                document.clone(),
                ViewId("unclassified-view".into()),
                width.clone(),
            )?;
            let prompt = BlockId(format!("{}:prompt", source.id));
            let open = owner.open.as_mut().context("open transcript")?;
            for transcript in [&mut open.transcript, &mut open.sections.document] {
                let mut block = transcript
                    .document
                    .block(&prompt)
                    .context("retained prompt")?
                    .clone();
                block.text = BufferText::from_rows(["Retained prompt"])?;
                transcript.document.replace_block(block)?;
            }
            let prior_group = open
                .tool_display(&source.id, &source.id, &tool)
                .map(|id| BlockId(open.sections.nodes.tool[&id].group.clone()))
                .and_then(|id| open.transcript.document.block(&id).cloned());
            assert_eq!(prior_group.is_some(), with_tool);
            let mut messages = Vec::new();
            for (id, text) in [
                ("first", "One partial message."),
                ("second", "Another **partial** message."),
            ] {
                let hidden = apply(
                    &mut source,
                    id,
                    ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                        text: String::new().into(),
                        classification: if commentary {
                            MessageClassification::Known(AgentMessageRole::Commentary)
                        } else {
                            MessageClassification::Unclassified
                        },
                    })),
                )?
                .message
                .context("unclassified admission")?;
                assert!(
                    owner
                        .update_message(&source, &hidden)?
                        .context("hidden message operation")?
                        .is_empty()
                );
                let first = apply(
                    &mut source,
                    id,
                    ItemEvent::Message {
                        event: MessageItemEvent::Delta(text.into()),
                    },
                )?
                .message
                .context("first visible bytes")?;
                let patch = owner
                    .update_message(&source, &first)?
                    .context("visible message operation")?;
                let [TimelineOperation::Message { block_id, .. }] = patch.operation.as_slice()
                else {
                    anyhow::bail!("expected one visible message operation");
                };
                messages.push(BlockId(block_id.clone()));
            }
            let open = owner.document(&document)?;
            assert!(open.failure.is_none(), "{:?}", open.failure);
            let canonical = open.transcript.source_entry(&source.id)?;
            let expected = project_with_options(
                ProjectionSource::Exchange(&source),
                &width,
                55,
                ProjectionOptions {
                    excerpts: &Default::default(),
                    leading_separator: false,
                    heading_display: HeadingDisplay::default(),
                },
                &HashMap::new(),
                &HashMap::new(),
                &mut open.display.clone(),
            )?;
            assert_eq!(
                canonical.block.len(),
                expected.entry.block.len(),
                "with_tool={with_tool}"
            );
            for (actual, fresh) in canonical.block.iter().zip(&expected.entry.block) {
                if actual.id != prompt {
                    assert_eq!(
                        actual.text, fresh.text,
                        "text of {:?}, with_tool={with_tool}",
                        actual.id
                    );
                    assert_eq!(
                        actual.metadata, fresh.metadata,
                        "metadata of {:?}, with_tool={with_tool}",
                        actual.id
                    );
                }
            }
            let loaded = open.sections.document.source_entry(&source.id)?;
            let preview = super::super::sections::preview(expected.entry)?;
            assert_eq!(
                loaded.block.len(),
                preview.block.len(),
                "with_tool={with_tool}"
            );
            for (actual, fresh) in loaded.block.iter().zip(&preview.block) {
                if actual.id != prompt {
                    assert_eq!(actual.id, fresh.id);
                    assert_eq!(actual.text, fresh.text);
                    assert_eq!(actual.metadata.fold, fresh.metadata.fold);
                }
            }
            for transcript in [&open.transcript, &open.sections.document] {
                assert_eq!(
                    transcript.document.block(&prompt).unwrap().text.row(0),
                    Some("Retained prompt")
                );
            }
            if let Some(group) = &prior_group {
                assert_eq!(open.transcript.document.block(&group.id), Some(group));
            }
            let expected_parent = forge_buffer::identity::FoldId(format!("{}:exchange", source.id));
            for id in messages {
                assert_eq!(
                    open.transcript
                        .document
                        .block(&id)
                        .and_then(|block| block.metadata.node.as_ref())
                        .and_then(|node| node.parent.as_ref()),
                    Some(&expected_parent)
                );
            }
        }
        Ok(())
    }

    #[test]
    fn unclassified_activity_tail_classifies_as_commentary_in_place() -> Result<()> {
        use forge_buffer::{identity::BlockId, node::NodeKind, text::BufferText};
        use forge_provider_api::{
            AgentMessageRole, AgentMessageStart, ItemEvent, ItemId, ItemStart,
            MessageClassification, MessageItemEvent, ProviderEvent,
        };

        struct FixtureClock;
        impl crate::broker::Clock for FixtureClock {
            fn now_ms(&self) -> i64 {
                55
            }
        }

        for expanded in [false, true] {
            let mut source = crate::storage::test::running_exchange("commentary-classification");
            let mut retained = crate::storage::test::running_exchange(&source.id);
            let address = crate::turn::test_support::address(&source, "turn");
            source.start_turn(address.clone(), 30)?;
            retained.start_turn(address.clone(), 30)?;
            let scope = address.scope.clone().into();
            let item = ItemId::new("thinking")?;
            let apply = |exchange: &mut Exchange, event| {
                exchange.observe_provider_evidence(
                    &scope,
                    &ProviderEvent::Item {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        item_id: item.clone(),
                        event,
                    },
                    40,
                    Vec::new(),
                )
            };
            let mut presentation =
                SessionPresentation::with_clock(source.session_id.clone(), Arc::new(FixtureClock));
            presentation.initialize(Vec::new())?;
            presentation.update_live(Some(retained), SessionPhase::Idle, false)?;
            let document = DocumentId("commentary-classification".into());
            let view = ViewId("commentary-classification-view".into());
            let width = WidthProfile::default();
            presentation.open(document.clone(), view.clone(), width.clone())?;
            let admitted = apply(
                &mut source,
                ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                    text: "Inspect \\(λ\\) in [the guide](docs.md).\n\n"
                        .to_owned()
                        .into(),
                    classification: MessageClassification::Unclassified,
                })),
            )?
            .message
            .context("unclassified message")?;
            let patch = presentation
                .update_message(&source, &admitted)?
                .context("unclassified message publication")?;
            let [TimelineOperation::Message { block_id, .. }] = patch.operation.as_slice() else {
                anyhow::bail!("expected one unclassified message operation");
            };
            let id = BlockId(block_id.clone());
            let prompt = BlockId(format!("{}:prompt", source.id));
            let fold = format!("{}:exchange", source.id);
            let open = presentation.open.as_mut().context("open transcript")?;
            let generation = open
                .sections
                .nodes
                .generation(&id.0)
                .context("unclassified generation")?;
            assert_eq!(open.sections.nodes.kind(&id.0), Some(NodeKind::Message));
            let previous = open
                .transcript
                .document
                .block(&id)
                .context("unclassified block")?;
            let before = previous
                .metadata
                .target
                .first()
                .context("unclassified action")?
                .id
                .clone();
            let old_rows = previous.text.row_count();
            open.sections.set(
                &mut open.transcript,
                super::super::sections::SectionRequest {
                    view,
                    sequence: 1,
                    id: &fold,
                    expanded,
                    more: false,
                    page: None,
                },
            )?;
            retain_patches(open, Vec::new())?;
            assert_eq!(
                open.sections.document.document.block(&id).is_some(),
                expanded
            );
            for transcript in [&mut open.transcript, &mut open.sections.document] {
                let mut block = transcript
                    .document
                    .block(&prompt)
                    .context("retained prompt")?
                    .clone();
                block.text = BufferText::from_rows(["Retained prompt"])?;
                transcript.document.replace_block(block)?;
            }
            let classified = apply(
                &mut source,
                ItemEvent::Message {
                    event: MessageItemEvent::Classified(MessageClassification::Known(
                        AgentMessageRole::Commentary,
                    )),
                },
            )?
            .message
            .context("commentary classification")?;
            presentation
                .update_message(&source, &classified)?
                .context("commentary publication")?;
            let open = presentation.document(&document)?;
            assert!(open.failure.is_none(), "{:?}", open.failure);
            assert_eq!(open.sections.nodes.generation(&id.0), Some(generation));
            assert_eq!(open.sections.nodes.kind(&id.0), Some(NodeKind::Thought));
            let classified = open
                .transcript
                .document
                .block(&id)
                .context("classified block")?;
            assert!(classified.text.row_count() < old_rows);
            let after = &classified
                .metadata
                .target
                .first()
                .context("commentary action")?
                .id;
            assert_eq!(&before, after);
            assert!(
                matches!(open.action.get(after), Some(TranscriptAction::Url { url, .. }) if url == "docs.md")
            );
            assert_eq!(
                open.sections.document.document.block(&id).is_some(),
                expanded
            );
            let fresh = project_with_options(
                ProjectionSource::Exchange(&source),
                &width,
                55,
                ProjectionOptions {
                    excerpts: &Default::default(),
                    leading_separator: false,
                    heading_display: HeadingDisplay::default(),
                },
                &HashMap::new(),
                &open.sections.nodes.tool_limit,
                &mut open.display.clone(),
            )?;
            let canonical = open.transcript.source_entry(&source.id)?;
            assert_eq!(canonical.block.len(), fresh.entry.block.len());
            for (actual, expected) in canonical.block.iter().zip(&fresh.entry.block) {
                assert_eq!(actual.id, expected.id);
                if actual.id != prompt {
                    assert_eq!(*actual, expected);
                }
            }
            let preview = super::super::sections::preview_with_intent(
                fresh.entry,
                &open.sections.nodes.choice,
            )?;
            let loaded = open.sections.document.source_entry(&source.id)?;
            assert_eq!(loaded.block.len(), preview.block.len());
            for (actual, expected) in loaded.block.iter().zip(&preview.block) {
                assert_eq!(actual.id, expected.id);
                if actual.id != prompt {
                    assert_eq!(actual.text, expected.text);
                    assert_eq!(actual.metadata.fold, expected.metadata.fold);
                }
            }
            for transcript in [&open.transcript, &open.sections.document] {
                assert_eq!(
                    transcript.document.block(&prompt).unwrap().text.row(0),
                    Some("Retained prompt")
                );
            }
        }
        Ok(())
    }

    #[test]
    fn unclassified_tail_promotes_without_recreating_the_message() -> Result<()> {
        use forge_buffer::{identity::BlockId, text::BufferText};
        use forge_provider_api::{
            AgentMessageRole, AgentMessageStart, ItemEvent, ItemId, ItemStart,
            MessageClassification, MessageItemEvent, ProviderEvent,
        };

        struct FixtureClock;
        impl crate::broker::Clock for FixtureClock {
            fn now_ms(&self) -> i64 {
                55
            }
        }

        for (remaining, closed) in [(false, false), (false, true), (true, false), (true, true)] {
            let mut source = crate::storage::test::running_exchange("activity-promotion");
            let mut retained = crate::storage::test::running_exchange(&source.id);
            let address = crate::turn::test_support::address(&source, "turn");
            source.start_turn(address.clone(), 30)?;
            retained.start_turn(address.clone(), 30)?;
            let scope = address.scope.clone().into();
            let apply = |exchange: &mut Exchange, id: &str, event| {
                exchange.observe_provider_evidence(
                    &scope,
                    &ProviderEvent::Item {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        item_id: ItemId::new(id)?,
                        event,
                    },
                    40,
                    Vec::new(),
                )
            };
            let start = |text: &str| {
                ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                    text: text.to_owned().into(),
                    classification: MessageClassification::Unclassified,
                }))
            };
            let mut owner =
                SessionPresentation::with_clock(source.session_id.clone(), Arc::new(FixtureClock));
            owner.initialize(Vec::new())?;
            owner.update_live(Some(retained), SessionPhase::Idle, false)?;
            let document = DocumentId("activity-promotion".into());
            let view = ViewId("activity-promotion-view".into());
            let width = WidthProfile::default();
            owner.open(document.clone(), view.clone(), width.clone())?;
            if remaining {
                let prior = apply(&mut source, "earlier", start("Earlier unclassified prose."))?
                    .message
                    .context("earlier prose admission")?;
                owner
                    .update_message(&source, &prior)?
                    .context("earlier prose publication")?;
            }
            let response = apply(
                &mut source,
                "answer",
                start("Potential [answer](https://example.test)."),
            )?
            .message
            .context("unclassified response admission")?;
            let patch = owner
                .update_message(&source, &response)?
                .context("unclassified response publication")?;
            let [TimelineOperation::Message { block_id, .. }] = patch.operation.as_slice() else {
                anyhow::bail!("expected one unclassified message operation");
            };
            let answer = BlockId(block_id.clone());
            let prompt = BlockId(format!("{}:prompt", source.id));
            let summary = BlockId(format!("{}:summary", source.id));
            let fold = format!("{}:exchange", source.id);
            let open = owner.open.as_mut().context("open transcript")?;
            let generation = open
                .sections
                .nodes
                .generation(&answer.0)
                .context("message generation")?;
            if closed {
                open.sections.set(
                    &mut open.transcript,
                    super::super::sections::SectionRequest {
                        view,
                        sequence: 1,
                        id: &fold,
                        expanded: false,
                        more: false,
                        page: None,
                    },
                )?;
                retain_patches(open, Vec::new())?;
                let loaded_heading = open
                    .sections
                    .document
                    .document
                    .block(&summary)
                    .context("closed activity heading")?;
                assert!(
                    loaded_heading
                        .metadata
                        .section
                        .iter()
                        .any(|section| { section.id.0 == fold && !section.open })
                );
                assert!(open.transcript.document.block(&answer).is_some());
                assert!(open.sections.document.document.block(&answer).is_none());
            }
            for transcript in [&mut open.transcript, &mut open.sections.document] {
                let mut block = transcript
                    .document
                    .block(&prompt)
                    .context("retained prompt")?
                    .clone();
                block.text = BufferText::from_rows(["Retained prompt"])?;
                transcript.document.replace_block(block)?;
            }
            let classification = apply(
                &mut source,
                "answer",
                ItemEvent::Message {
                    event: MessageItemEvent::Classified(MessageClassification::Known(
                        AgentMessageRole::Response,
                    )),
                },
            )?
            .message
            .context("accepted response classification")?;
            owner
                .update_message(&source, &classification)?
                .context("promoted response publication")?;
            let open = owner.document(&document)?;
            assert!(open.failure.is_none(), "{:?}", open.failure);
            assert_eq!(open.sections.nodes.generation(&answer.0), Some(generation));
            assert!(open.sections.document.document.block(&answer).is_some());
            let activity = open
                .transcript
                .document
                .block(&summary)
                .context("activity heading")?;
            assert_eq!(!activity.metadata.fold.is_empty(), remaining);
            let response = open
                .transcript
                .document
                .block(&answer)
                .context("promoted answer")?;
            assert!(
                response
                    .metadata
                    .node
                    .as_ref()
                    .is_some_and(|node| node.parent.is_none())
            );
            assert!(
                response
                    .metadata
                    .target
                    .iter()
                    .all(|target| open.action.contains_key(&target.id))
            );
            let canonical = open.transcript.source_entry(&source.id)?;
            let expected = project_with_options(
                ProjectionSource::Exchange(&source),
                &width,
                55,
                ProjectionOptions {
                    excerpts: &Default::default(),
                    leading_separator: false,
                    heading_display: HeadingDisplay::default(),
                },
                &HashMap::new(),
                &HashMap::new(),
                &mut open.display.clone(),
            )?;
            assert_eq!(canonical.block.len(), expected.entry.block.len());
            for (actual, fresh) in canonical.block.iter().zip(&expected.entry.block) {
                if actual.id != prompt {
                    assert_eq!(
                        actual.text, fresh.text,
                        "{:?}, remaining={remaining}, closed={closed}",
                        actual.id
                    );
                    assert_eq!(
                        actual.metadata, fresh.metadata,
                        "{:?}, remaining={remaining}, closed={closed}",
                        actual.id
                    );
                }
            }
            let loaded = open.sections.document.source_entry(&source.id)?;
            let preview = super::super::sections::preview_with_intent(
                expected.entry,
                &open.sections.nodes.choice,
            )?;
            assert_eq!(loaded.block.len(), preview.block.len());
            for (actual, fresh) in loaded.block.iter().zip(&preview.block) {
                if actual.id != prompt {
                    assert_eq!(actual.id, fresh.id);
                    assert_eq!(actual.text, fresh.text);
                    assert_eq!(actual.metadata.fold, fresh.metadata.fold);
                }
            }
            for transcript in [&open.transcript, &open.sections.document] {
                assert_eq!(
                    transcript.document.block(&prompt).unwrap().text.row(0),
                    Some("Retained prompt")
                );
            }
        }
        Ok(())
    }

    #[test]
    fn wrapped_empty_activity_keeps_its_heading_fold_through_prose_promotion() -> Result<()> {
        use forge_buffer::identity::BlockId;
        use forge_provider_api::{
            AgentMessageRole, AgentMessageStart, ItemEvent, ItemId, ItemStart,
            MessageClassification, MessageItemEvent, ProviderEvent,
        };

        let mut source = crate::storage::test::running_exchange("wrapped-activity");
        let mut retained = crate::storage::test::running_exchange(&source.id);
        let address = crate::turn::test_support::address(&source, "turn");
        source.start_turn(address.clone(), 30)?;
        retained.start_turn(address.clone(), 30)?;
        let scope = address.scope.clone().into();
        let item = ItemId::new("answer")?;
        let apply = |source: &mut Exchange, event| {
            let committed = source.observe_provider_evidence(
                &scope,
                &ProviderEvent::Item {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    item_id: item.clone(),
                    event,
                },
                40,
                Vec::new(),
            )?;
            committed.message.context("accepted message")
        };
        let mut owner = SessionPresentation::new(retained.session_id.clone());
        owner.initialize(Vec::new())?;
        owner.update_live(Some(retained), SessionPhase::Idle, false)?;
        let document = DocumentId("wrapped-activity".into());
        let width = WidthProfile {
            columns: 8,
            ..WidthProfile::default()
        };
        owner.open(
            document.clone(),
            ViewId("wrapped-activity-view".into()),
            width,
        )?;
        let heading = BlockId("wrapped-activity:summary".into());
        let summary = owner
            .document(&document)?
            .transcript
            .document
            .block(&heading)
            .context("wrapped activity heading")?;
        assert!(summary.text.row_count() > 1);
        assert_eq!(
            summary.metadata.fold.first().map(|fold| &fold.end.block),
            Some(&heading)
        );

        let update = apply(
            &mut source,
            ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                text: "A short answer".to_owned().into(),
                classification: MessageClassification::Unclassified,
            })),
        )?;
        let patch = owner
            .update_message(&source, &update)?
            .context("unclassified patch")?;
        let [TimelineOperation::Message { block_id, .. }] = patch.operation.as_slice() else {
            anyhow::bail!("expected one unclassified message operation");
        };
        let answer = BlockId(block_id.clone());
        let open = owner.document(&document)?;
        assert!(open.failure.is_none(), "{:?}", open.failure);
        assert!(open.sections.document.document.block(&answer).is_some());
        let update = apply(
            &mut source,
            ItemEvent::Message {
                event: MessageItemEvent::Classified(MessageClassification::Known(
                    AgentMessageRole::Response,
                )),
            },
        )?;
        owner
            .update_message(&source, &update)?
            .context("classified patch")?;
        let open = owner.document(&document)?;
        assert!(open.failure.is_none(), "{:?}", open.failure);
        let summary = open
            .transcript
            .document
            .block(&heading)
            .context("preserved activity heading")?;
        assert_eq!(
            summary.metadata.fold.first().map(|fold| &fold.end.block),
            Some(&heading)
        );
        let response = open
            .sections
            .document
            .document
            .block(&answer)
            .context("promoted response")?;
        assert!(
            response
                .metadata
                .node
                .as_ref()
                .is_some_and(|node| node.parent.is_none())
        );
        Ok(())
    }

    #[test]
    fn first_tail_response_inserts_only_its_block() -> Result<()> {
        first_tail_response(None)
    }

    #[test]
    fn first_response_settles_only_its_completed_tool_activity() -> Result<()> {
        for expanded in [false, true] {
            first_tail_response(Some(expanded))?;
        }
        Ok(())
    }

    fn first_tail_response(activity_expanded: Option<bool>) -> Result<()> {
        use crate::turn::test_support;
        use forge_buffer::text::BufferText;
        use forge_buffer::{identity::BlockId, node::NodeLifecycle};
        use forge_provider_api::{
            AgentMessageRole, AgentMessageStart, InspectableArguments, ItemCompletion, ItemEvent,
            ItemId, ItemStart, MessageClassification, MessageItemEvent, ProviderEvent,
            ToolCompletion, ToolDescriptor, ToolItemEvent, ToolOutcome,
        };

        struct FixtureClock;
        impl crate::broker::Clock for FixtureClock {
            fn now_ms(&self) -> i64 {
                32
            }
        }

        let initial_exchange = || -> Result<_> {
            let mut source = crate::storage::test::running_exchange("streamed-answer");
            let address = test_support::address(&source, "turn");
            source.start_turn(address.clone(), 30)?;
            let section_id = source.id.clone();
            if activity_expanded.is_some() {
                test_support::tool(
                    &mut source,
                    &address,
                    "reader",
                    ItemStart::CommandExecution(ToolDescriptor {
                        semantics: Default::default(),
                        name: "shell".into(),
                        title: "Read guide".into(),
                        arguments: InspectableArguments::new(serde_json::json!({})),
                    }),
                    [
                        ItemEvent::Tool {
                            event: ToolItemEvent::ExecutionStarted,
                        },
                        ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
                            outcome: ToolOutcome::Succeeded,
                            descriptor: None,
                            output: None,
                            changes: Default::default(),
                        })),
                    ],
                    30,
                )?;
            }
            Ok((source, address, section_id))
        };
        let (mut source, address, section_id) = initial_exchange()?;
        let (retained, _, _) = initial_exchange()?;
        let mut owner =
            SessionPresentation::with_clock(source.session_id.clone(), Arc::new(FixtureClock));
        owner.initialize(Vec::new())?;
        owner.update_live(Some(retained), SessionPhase::Idle, false)?;
        let document = DocumentId("streamed-answer".into());
        let width = WidthProfile::default();
        let view = ViewId("view".into());
        owner.open(document.clone(), view.clone(), width.clone())?;
        let prompt = BlockId(format!("{}:prompt", source.id));
        let open = owner.open.as_mut().context("open transcript")?;
        let before = if let Some(expanded) = activity_expanded {
            let call = crate::turn::ToolAddress {
                turn: address.clone(),
                item_id: ItemId::new("reader")?,
            };
            let display = open
                .tool_display(&source.id, &source.id, &call)
                .context("fixture tool display")?;
            let tool = BlockId(format!("{display}:tool"));
            let group = BlockId(open.sections.nodes.tool[&display].group.clone());
            let thought = open
                .transcript
                .document
                .block(&group)
                .and_then(|block| block.metadata.node.as_ref())
                .and_then(|node| node.parent.as_ref())
                .context("fixture Thought")?
                .0
                .clone();
            assert_eq!(
                open.sections.nodes.lifecycle(&thought),
                Some(NodeLifecycle::Live)
            );
            open.sections.set(
                &mut open.transcript,
                super::super::sections::SectionRequest {
                    view,
                    sequence: 1,
                    id: &thought,
                    expanded,
                    more: false,
                    page: None,
                },
            )?;
            retain_patches(open, Vec::new())?;
            let text = open
                .transcript
                .document
                .block(&tool)
                .context("fixture tool")?
                .text
                .clone();
            Some((tool, text, BlockId(thought), group))
        } else {
            None
        };
        for transcript in [&mut open.transcript, &mut open.sections.document] {
            let mut block = transcript
                .document
                .block(&prompt)
                .context("prompt")?
                .clone();
            block.text = BufferText::from_rows(["Retained prompt"])?;
            transcript.document.replace_block(block)?;
        }
        let scope = address.scope.clone().into();
        let item = ItemId::new("answer")?;
        let event = |event| ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: item.clone(),
            event,
        };
        let started = source.observe_provider_evidence(
            &scope,
            &event(ItemEvent::Started(ItemStart::AgentMessage(
                AgentMessageStart {
                    text: String::new().into(),
                    classification: MessageClassification::Known(AgentMessageRole::Response),
                },
            ))),
            31,
            Vec::new(),
        )?;
        let hidden = owner
            .update_message(&source, &started.message.context("started message")?)?
            .context("addressed message")?;
        assert!(hidden.is_empty());
        let text = "The first **reply**\n\nIt has more than three display rows.\n\nFinal line.";
        let appended = source.observe_provider_evidence(
            &scope,
            &event(ItemEvent::Message {
                event: MessageItemEvent::Delta(text.into()),
            }),
            32,
            Vec::new(),
        )?;
        let patch = owner
            .update_message(&source, &appended.message.context("accepted append")?)?
            .context("addressed message")?;
        let [TimelineOperation::Message { block_id, .. }] = patch.operation.as_slice() else {
            anyhow::bail!("expected one first-visible message change");
        };
        let id = BlockId(block_id.clone());
        let expected = project_with_options(
            ProjectionSource::Exchange(&source),
            &width,
            32,
            ProjectionOptions {
                excerpts: &Default::default(),
                leading_separator: false,
                heading_display: HeadingDisplay::default(),
            },
            &HashMap::new(),
            &HashMap::new(),
            &mut Default::default(),
        )?;
        let open = owner.document(&document)?;
        assert!(open.failure.is_none(), "{:?}", open.failure);
        assert_eq!(
            open.transcript.document.block(&id),
            expected.entry.block.iter().find(|block| block.id == id),
        );
        let block = open
            .transcript
            .document
            .block(&id)
            .context("first response block")?;
        assert_eq!(
            block.metadata.transcript_exchange.as_deref(),
            Some(section_id.as_str())
        );
        assert!(open.sections.document.document.block(&id).is_some());
        for transcript in [&open.transcript, &open.sections.document] {
            assert_eq!(
                transcript
                    .document
                    .block(&prompt)
                    .and_then(|block| block.text.row(0)),
                Some("Retained prompt"),
            );
        }
        let (_, size) = open.pending.back().context("pending response patch")?;
        assert!(*size > 0);
        let (patch, _) = open.pending.back().context("pending response patch")?;
        if let Some((tool, text, thought, group)) = before {
            let current = open
                .transcript
                .document
                .block(&tool)
                .context("retained tool block")?;
            assert!(std::ptr::eq(
                current.text.row(0).unwrap(),
                text.row(0).unwrap()
            ));
            for id in [thought, group] {
                assert_eq!(
                    open.sections.nodes.lifecycle(&id.0),
                    Some(NodeLifecycle::Settled)
                );
                assert_eq!(
                    open.transcript.document.block(&id),
                    expected.entry.block.iter().find(|block| block.id == id)
                );
            }
            let preview = super::super::sections::preview_with_intent(
                expected.entry,
                &open.sections.nodes.choice,
            )?;
            let actual = open.sections.document.source_entry(&source.id)?;
            assert_eq!(actual.block.len(), preview.block.len());
            for (actual, expected) in actual.block.iter().zip(&preview.block) {
                assert_eq!(actual.id, expected.id);
                if actual.id != prompt {
                    assert_eq!(actual.text, expected.text);
                    assert_eq!(actual.metadata.fold, expected.metadata.fold);
                }
            }
        } else {
            assert!(patch.text_edit.iter().all(|edit| edit.removed_rows == 0));
        }
        Ok(())
    }

    #[test]
    fn usage_updates_the_heading_without_reprojecting_message_rows() -> Result<()> {
        use forge_buffer::identity::BlockId;
        use forge_buffer::text::BufferText;
        use forge_provider_api::usage::TokenUsage;
        use forge_provider_api::{ProviderEvent, TurnEvent, TurnUsageReport, UsageReportId};

        let mut source = crate::storage::test::running_exchange("usage-heading");
        let address = crate::turn::test_support::address(&source, "turn");
        source.start_turn(address.clone(), 30)?;
        let mut retained = crate::storage::test::running_exchange("usage-heading");
        retained.start_turn(address.clone(), 30)?;
        let mut owner = SessionPresentation::new(source.session_id.clone());
        owner.initialize(Vec::new())?;
        owner.update_live(Some(retained), SessionPhase::Idle, false)?;
        let document = DocumentId("usage-heading".into());
        owner.open(
            document.clone(),
            ViewId("usage-view".into()),
            WidthProfile::default(),
        )?;
        let prompt = BlockId(format!("{}:prompt", source.id));
        let heading = BlockId(format!("{}:summary", source.id));
        let open = owner.open.as_mut().context("open transcript")?;
        let mut block = open
            .transcript
            .document
            .block(&prompt)
            .context("prompt")?
            .clone();
        block.text = BufferText::from_rows(["Retained prompt"])?;
        open.transcript.document.replace_block(block)?;

        let event = ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Usage(TurnUsageReport::tokens(
                UsageReportId::new("usage")?,
                None,
                35,
                Some(TokenUsage {
                    output: Some(37),
                    ..Default::default()
                }),
                None,
                None,
            )?),
        };
        let scope = address.scope.clone().into();
        let observed = source.observe_provider_evidence(&scope, &event, 35, Vec::new())?;
        let patch = owner
            .update_exchange_usage(
                &source.id,
                source.turn.len(),
                source.metrics.observed_elapsed_ms,
                observed.usage.context("accepted usage")?,
            )?
            .context("addressed usage projection")?;
        assert!(matches!(
            patch.operation.as_slice(),
            [TimelineOperation::ExchangeUsage { .. }]
        ));
        let projected = owner
            .timeline
            .projected_exchange(0, &source.id)
            .context("exchange projection")?;
        assert_eq!(
            serde_json::to_value(projected)?,
            serde_json::to_value(&source)?
        );
        let open = owner.document(&document)?;
        assert!(open.failure.is_none());
        let buffer = &open.transcript.document;
        assert_eq!(
            buffer.block(&prompt).and_then(|block| block.text.row(0)),
            Some("Retained prompt")
        );
        assert!(
            buffer
                .block(&heading)
                .and_then(|block| block.text.row(0))
                .is_some_and(|row| row.contains("out 37"))
        );
        Ok(())
    }

    #[test]
    fn first_tool_after_standalone_commentary_preserves_the_exchange_opening() -> Result<()> {
        use crate::turn::{ToolAddress, TurnOutcome, test_support};
        use forge_buffer::{identity::BlockId, text::BufferText};
        use forge_provider_api::turn::TurnCompletionReason;
        use forge_provider_api::{
            AgentMessageRole, InspectableArguments, ItemEvent, ItemId, ItemStart, ProviderEvent,
            SubmissionId, ToolDescriptor,
        };

        struct FixtureClock;
        impl crate::broker::Clock for FixtureClock {
            fn now_ms(&self) -> i64 {
                55
            }
        }

        let make_exchange = || -> Result<_> {
            let mut exchange = crate::storage::test::running_exchange("commentary-tools");
            let first = test_support::address(&exchange, "first");
            exchange.start_turn(first.clone(), 10)?;
            exchange.observe_event(
                &test_support::message(
                    &first,
                    "answer",
                    Some(AgentMessageRole::Response),
                    "Original answer.",
                ),
                20,
            )?;
            exchange.observe_event(
                &test_support::message_completed(&first, "answer", "Original answer."),
                21,
            )?;
            exchange.observe_event(
                &test_support::completed_event(
                    &first,
                    TurnOutcome::Completed {
                        stop_reason: TurnCompletionReason::Normal,
                    },
                    30,
                ),
                30,
            )?;
            let address = test_support::address(&exchange, "follow-up");
            exchange.start_turn(address.clone(), 40)?;
            exchange.append_dispatched_input(
                &address.scope,
                Some("steer".into()),
                Some(SubmissionId::try_from("steer")?),
                crate::exchange::InputIntent::user_text("Check another file".into()),
                "Check another file".into(),
                40,
            )?;
            exchange.observe_event(
                &test_support::message(
                    &address,
                    "thought",
                    Some(AgentMessageRole::Commentary),
                    "Inspect [the guide](docs.md).\nThe source rows stay in place λ.",
                ),
                45,
            )?;
            Ok((exchange, address))
        };
        for expanded in [false, true] {
            let (mut exchange, address) = make_exchange()?;
            let (retained, _) = make_exchange()?;
            let turn = exchange
                .turn_by_address(&address)
                .context("fixture follow-up")?;
            let commentary = turn
                .provider_message(&ItemId::new("thought")?)
                .context("native commentary was admitted")?;
            let thought = BlockId(format!("{}:content:{}", turn.id(), commentary.id()));
            let section_id = exchange
                .conversation_section_for_node(&thought.0)
                .context("Thought belongs to the active follow-up")?
                .id()
                .into_owned();
            let summary = format!("{section_id}:exchange");
            let prompt = BlockId(format!("{}:prompt", exchange.id));
            let width = WidthProfile {
                columns: 43,
                ..WidthProfile::default()
            };
            let document = DocumentId("commentary-tools".into());
            let view = ViewId("commentary-tools-view".into());
            let mut presentation = SessionPresentation::with_clock(
                exchange.session_id.clone(),
                Arc::new(FixtureClock),
            );
            presentation.initialize(Vec::new())?;
            presentation.update_live(Some(retained), SessionPhase::Idle, false)?;
            presentation.open(document.clone(), view.clone(), width.clone())?;
            let open = presentation.open.as_mut().context("open transcript")?;
            open.sections.set(
                &mut open.transcript,
                super::super::sections::SectionRequest {
                    view,
                    sequence: 1,
                    id: &summary,
                    expanded,
                    more: false,
                    page: None,
                },
            )?;
            retain_patches(open, Vec::new())?;
            for transcript in [&mut open.transcript, &mut open.sections.document] {
                let mut block = transcript
                    .document
                    .block(&prompt)
                    .context("earlier section prompt")?
                    .clone();
                block.text = BufferText::from_rows(["Retained prompt"])?;
                transcript.document.replace_block(block)?;
            }
            let previous = open
                .transcript
                .document
                .block(&thought)
                .context("standalone Thought")?;
            let original_text = previous.text.clone();
            let target = previous
                .metadata
                .target
                .first()
                .context("Thought link")?
                .id
                .clone();
            assert!(previous.metadata.fold.is_empty());
            assert_eq!(
                open.sections.document.document.block(&thought).is_some(),
                expanded
            );

            let item = ItemId::new("inspect")?;
            let evidence = exchange.observe_provider_evidence(
                &address.scope.clone().into(),
                &ProviderEvent::Item {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    item_id: item.clone(),
                    event: ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                        semantics: Default::default(),
                        name: "shell".into(),
                        title: "echo ready".into(),
                        arguments: InspectableArguments::new(serde_json::json!({})),
                    })),
                },
                50,
                Vec::new(),
            )?;
            let update = evidence.tool_lifecycle.context("first tool admission")?;
            presentation
                .update_tool_lifecycle(&exchange, &update)?
                .context("first tool timeline")?;
            let open = presentation.document(&document)?;
            assert!(open.failure.is_none(), "{:?}", open.failure);
            let call = ToolAddress {
                turn: address,
                item_id: item,
            };
            let display = open
                .tool_display(&exchange.id, &exchange.id, &call)
                .context("new tool display")?;
            assert!(open.sections.nodes.tool.contains_key(&display));
            let actual = open
                .transcript
                .document
                .block(&thought)
                .context("retained Thought")?;
            assert!(std::ptr::eq(
                original_text.row(0).unwrap(),
                actual.text.row(0).unwrap()
            ));
            assert!(
                matches!(open.action.get(&target), Some(TranscriptAction::Url { url, .. }) if url == "docs.md")
            );
            assert_eq!(
                open.sections.document.document.block(&thought).is_some(),
                expanded
            );
            let fresh = project_with_options(
                ProjectionSource::Exchange(&exchange),
                &width,
                55,
                ProjectionOptions {
                    excerpts: &Default::default(),
                    leading_separator: false,
                    heading_display: HeadingDisplay::default(),
                },
                &HashMap::new(),
                &open.sections.nodes.tool_limit,
                &mut open.display.clone(),
            )?;
            let actual = open.transcript.source_entry(&exchange.id)?;
            assert_eq!(actual.block.len(), fresh.entry.block.len());
            for (actual, expected) in actual.block.iter().zip(&fresh.entry.block) {
                assert_eq!(actual.id, expected.id);
                if actual.id != prompt {
                    assert_eq!(
                        *actual, expected,
                        "canonical block {:?}, expanded={expanded}",
                        actual.id
                    );
                }
            }
            let preview = super::super::sections::preview_with_intent(
                fresh.entry,
                &open.sections.nodes.choice,
            )?;
            let loaded = open.sections.document.source_entry(&exchange.id)?;
            assert_eq!(loaded.block.len(), preview.block.len());
            for (actual, expected) in loaded.block.iter().zip(&preview.block) {
                assert_eq!(actual.id, expected.id);
                if actual.id != prompt {
                    assert_eq!(actual.text, expected.text);
                    assert_eq!(actual.metadata.fold, expected.metadata.fold);
                }
            }
            for transcript in [&open.transcript, &open.sections.document] {
                assert_eq!(
                    transcript.document.block(&prompt).unwrap().text.row(0),
                    Some("Retained prompt")
                );
            }
        }
        Ok(())
    }

    #[test]
    fn first_and_next_tools_publish_without_reprojecting_history() -> Result<()> {
        use crate::turn::test_support;
        use forge_buffer::{identity::BlockId, text::BufferText};
        use forge_provider_api::{
            InspectableArguments, ItemEvent, ItemId, ItemStart, ProviderEvent, ToolDescriptor,
        };

        struct FixtureClock;
        impl crate::broker::Clock for FixtureClock {
            fn now_ms(&self) -> i64 {
                55
            }
        }

        for expanded in [false, true] {
            let initial_exchange = || -> Result<_> {
                let mut exchange = crate::storage::test::running_exchange("tool-admission");
                let address = test_support::address(&exchange, "turn");
                exchange.start_turn(address.clone(), 40)?;
                Ok((exchange, address))
            };
            let (mut exchange, address) = initial_exchange()?;
            let (retained, _) = initial_exchange()?;
            let scope = address.scope.clone().into();
            let start = |source: &mut Exchange, call: &crate::turn::ToolAddress, title: &str| {
                source.observe_provider_evidence(
                    &scope,
                    &ProviderEvent::Item {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        item_id: call.item_id.clone(),
                        event: ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                            semantics: Default::default(),
                            name: "shell".into(),
                            title: title.into(),
                            arguments: InspectableArguments::new(serde_json::json!({})),
                        })),
                    },
                    50,
                    Vec::new(),
                )
            };
            let first = crate::turn::ToolAddress {
                turn: address.clone(),
                item_id: ItemId::new("first")?,
            };
            let second = crate::turn::ToolAddress {
                turn: address.clone(),
                item_id: ItemId::new("second")?,
            };
            let mut owner = SessionPresentation::with_clock(
                exchange.session_id.clone(),
                Arc::new(FixtureClock),
            );
            owner.initialize(Vec::new())?;
            owner.update_live(Some(retained), SessionPhase::Idle, false)?;
            let document = DocumentId("tool-admission".into());
            let view = ViewId("tool-view".into());
            let width = WidthProfile::default();
            owner.open(document.clone(), view.clone(), width.clone())?;
            let prompt = BlockId(format!("{}:prompt", exchange.id));
            let open = owner.open.as_mut().context("open transcript")?;
            for transcript in [&mut open.transcript, &mut open.sections.document] {
                let mut retained = transcript
                    .document
                    .block(&prompt)
                    .context("prompt")?
                    .clone();
                retained.text = BufferText::from_rows(["Retained prompt"])?;
                transcript.document.replace_block(retained)?;
            }
            let update = start(&mut exchange, &first, "echo first")?
                .tool_lifecycle
                .context("accepted first tool admission")?;
            owner
                .update_tool_lifecycle(&exchange, &update)?
                .context("first tool timeline")?;
            let open = owner.open.as_mut().context("open transcript")?;
            assert!(open.failure.is_none(), "{:?}", open.failure);
            for transcript in [&open.transcript, &open.sections.document] {
                assert_eq!(
                    transcript.document.block(&prompt).unwrap().text.row(0),
                    Some("Retained prompt"),
                    "first tool, expanded={expanded}"
                );
            }
            let first_id = open
                .tool_display(&exchange.id, &exchange.id, &first)
                .context("first tool display")?;
            let group = open.sections.nodes.tool[&first_id].group.clone();
            assert!(
                open.transcript
                    .document
                    .block(&BlockId(format!("{first_id}:tool")))
                    .is_some()
            );
            assert!(
                open.sections
                    .document
                    .document
                    .block(&BlockId(format!("{first_id}:tool")))
                    .is_none()
            );
            if expanded {
                open.sections.set(
                    &mut open.transcript,
                    super::super::sections::SectionRequest {
                        view,
                        sequence: 1,
                        id: &group,
                        expanded: true,
                        more: false,
                        page: None,
                    },
                )?;
            }
            let update = start(&mut exchange, &second, "echo second")?
                .tool_lifecycle
                .context("accepted tool admission")?;
            owner
                .update_tool_lifecycle(&exchange, &update)?
                .context("tool admission timeline")?;
            let open = owner.document(&document)?;
            assert!(open.failure.is_none(), "{:?}", open.failure);
            let second_id = open
                .tool_display(&exchange.id, &exchange.id, &second)
                .context("second tool display")?;
            let tool = BlockId(format!("{second_id}:tool"));
            let fresh = project_with_options(
                ProjectionSource::Exchange(&exchange),
                &width,
                55,
                ProjectionOptions {
                    excerpts: &Default::default(),
                    leading_separator: false,
                    heading_display: HeadingDisplay::default(),
                },
                &HashMap::new(),
                &open.sections.nodes.tool_limit,
                &mut open.display.clone(),
            )?;
            let transcript = open.transcript.source_entry(&exchange.id)?;
            assert_eq!(
                transcript.block.len(),
                fresh.entry.block.len(),
                "expanded={expanded}"
            );
            for (actual, expected) in transcript.block.iter().zip(&fresh.entry.block) {
                assert_eq!(actual.id, expected.id, "expanded={expanded}");
                if actual.id != prompt {
                    assert_eq!(
                        actual.text, expected.text,
                        "text of {:?}, expanded={expanded}",
                        actual.id
                    );
                    assert_eq!(
                        actual.metadata, expected.metadata,
                        "metadata of {:?}, expanded={expanded}",
                        actual.id
                    );
                }
            }
            let preview = super::super::sections::preview_with_intent(
                fresh.entry,
                &open.sections.nodes.choice,
            )?;
            let loaded = open.sections.document.source_entry(&exchange.id)?;
            let layout = |blocks: &[&forge_buffer::block::BufferBlock]| {
                blocks
                    .iter()
                    .filter(|block| block.id != prompt)
                    .map(|block| {
                        (
                            block.id.clone(),
                            block.text.clone(),
                            block.metadata.fold.clone(),
                        )
                    })
                    .collect::<Vec<_>>()
            };
            assert_eq!(
                layout(&loaded.block),
                layout(&preview.block.iter().collect::<Vec<_>>()),
                "expanded={expanded}"
            );
            assert!(open.transcript.document.block(&tool).is_some());
            assert_eq!(
                open.sections.document.document.block(&tool).is_some(),
                expanded
            );
            for transcript in [&open.transcript, &open.sections.document] {
                assert_eq!(
                    transcript.document.block(&prompt).unwrap().text.row(0),
                    Some("Retained prompt")
                );
            }
        }
        Ok(())
    }

    #[test]
    fn file_change_replaces_only_its_operation_and_retains_diff_actions() -> Result<()> {
        use crate::provider::{ProviderChangeKind, ProviderChangeSet, ProviderFileChange};
        use forge_buffer::{identity::BlockId, text::BufferText};
        use forge_provider_api::{
            InspectableArguments, ItemCompletion, ItemEvent, ItemId, ItemStart, ProviderEvent,
            TextUpdate, ToolCompletion, ToolDescriptor, ToolItemEvent, ToolOutcome,
        };

        struct FixtureClock;
        impl crate::broker::Clock for FixtureClock {
            fn now_ms(&self) -> i64 {
                55
            }
        }

        for (expanded, has_predecessor) in
            [(false, false), (true, false), (false, true), (true, true)]
        {
            let mut exchange = crate::storage::test::running_exchange("file-change-splice");
            let mut retained = crate::storage::test::running_exchange(&exchange.id);
            let address = crate::turn::test_support::address(&exchange, "turn");
            let item = ItemId::new("edit")?;
            let scope = address.scope.clone().into();
            let apply = |exchange: &mut Exchange, event, now_ms| {
                exchange.observe_provider_evidence(
                    &scope,
                    &ProviderEvent::Item {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        item_id: item.clone(),
                        event,
                    },
                    now_ms,
                    Vec::new(),
                )
            };
            for target in [&mut exchange, &mut retained] {
                target.start_turn(address.clone(), 40)?;
                if has_predecessor {
                    crate::turn::test_support::tool(
                        target,
                        &address,
                        "previous-edit",
                        ItemStart::FileChange(ToolDescriptor {
                            semantics: Default::default(),
                            name: "edit".into(),
                            title: "edit".into(),
                            arguments: InspectableArguments::new(serde_json::json!({})),
                        }),
                        [
                            ItemEvent::Tool {
                                event: ToolItemEvent::ExecutionStarted,
                            },
                            ItemEvent::Completed(ItemCompletion::FileChange(ToolCompletion {
                                outcome: ToolOutcome::Succeeded,
                                descriptor: None,
                                output: None,
                                changes: ProviderChangeSet::from(vec![ProviderFileChange {
                                    path: "src/lib.rs".into(),
                                    move_path: None,
                                    kind: ProviderChangeKind::Update,
                                    diff: "@@ -1,2 +1,2 @@\n-before\n previous\n+old\n".into(),
                                }]),
                            })),
                        ],
                        42,
                    )?;
                }
                apply(
                    target,
                    ItemEvent::Started(ItemStart::FileChange(ToolDescriptor {
                        semantics: Default::default(),
                        name: "edit".into(),
                        title: "edit".into(),
                        arguments: InspectableArguments::new(serde_json::json!({})),
                    })),
                    45,
                )?;
                apply(
                    target,
                    ItemEvent::Tool {
                        event: ToolItemEvent::ExecutionStarted,
                    },
                    46,
                )?;
            }
            let mut presentation = SessionPresentation::with_clock(
                exchange.session_id.clone(),
                Arc::new(FixtureClock),
            );
            let width = WidthProfile::default();
            let document = DocumentId("file-change-splice".into());
            let view = ViewId("file-change-view".into());
            presentation.initialize(Vec::new())?;
            presentation.update_live(Some(retained), SessionPhase::Idle, false)?;
            presentation.open(document.clone(), view.clone(), width.clone())?;
            let prompt = BlockId(format!("{}:prompt", exchange.id));
            let call = crate::turn::ToolAddress {
                turn: address.clone(),
                item_id: item.clone(),
            };
            let (turn_id, _, _) = exchange
                .tool_history_record(&call)
                .context("fixture file change")?;
            let group = format!(
                "{turn_id}:content:{}:changes",
                if has_predecessor {
                    "previous-edit"
                } else {
                    item.as_str()
                }
            );
            let operation = BlockId(format!("{turn_id}:content:{item}:operation:changes"));
            let preceding = BlockId(format!("{turn_id}:content:previous-edit:operation:changes"));
            let open = presentation.open.as_mut().context("open transcript")?;
            let original_diff = open
                .transcript
                .document
                .block(&preceding)
                .map(|block| block.text.clone());
            assert_eq!(original_diff.is_some(), has_predecessor);
            if expanded {
                open.sections.set(
                    &mut open.transcript,
                    super::super::sections::SectionRequest {
                        view,
                        sequence: 1,
                        id: &group,
                        expanded: true,
                        more: false,
                        page: None,
                    },
                )?;
                retain_patches(open, Vec::new())?;
            }
            for transcript in [&mut open.transcript, &mut open.sections.document] {
                let mut block = transcript
                    .document
                    .block(&prompt)
                    .context("fixture prompt")?
                    .clone();
                block.text = BufferText::from_rows(["Retained prompt"])?;
                transcript.document.replace_block(block)?;
            }
            let visible = open.sections.document.document.revision();
            let canonical = open.transcript.document.revision();
            let delta = "provider edit log λ\n";
            let output = apply(
                &mut exchange,
                ItemEvent::Tool {
                    event: ToolItemEvent::Output(TextUpdate::Append(delta.into())),
                },
                49,
            )?
            .tool_output
            .context("file change output")?;
            let patch = presentation
                .append_tool_output(&exchange, output)?
                .context("file change output patch")?;
            let [
                TimelineOperation::ToolOutput {
                    index,
                    exchange_id,
                    call: projected_call,
                    offset: 0,
                    delta: bytes,
                    ..
                },
            ] = patch.operation.as_slice()
            else {
                anyhow::bail!("file-change output did not publish its addressed append");
            };
            assert_eq!(bytes, delta);
            assert_eq!(&call, projected_call);
            let (_, tool, _) = presentation
                .timeline
                .projected_exchange(*index, exchange_id)
                .and_then(|target| target.tool_history_record(&call))
                .context("retained file change")?;
            assert_eq!(&*tool.output, delta);
            let open = presentation.document(&document)?;
            assert_eq!(open.transcript.document.revision(), canonical);
            assert_eq!(open.sections.document.document.revision(), visible);
            let update = apply(
                &mut exchange,
                ItemEvent::Tool {
                    event: ToolItemEvent::Changes(ProviderChangeSet::from(vec![
                        ProviderFileChange {
                            path: "src/lib.rs".into(),
                            move_path: None,
                            kind: ProviderChangeKind::Update,
                            diff: "@@ -1 +1 @@\n-old\n+new\n".into(),
                        },
                    ])),
                },
                50,
            )?
            .tool_metadata
            .context("file change metadata")?;
            let patch = presentation
                .update_tool_metadata(&exchange, &update, false)?
                .context("file-change metadata patch")?;
            assert!(
                patch
                    .operation
                    .iter()
                    .any(|operation| matches!(operation, TimelineOperation::ToolLifecycle { .. }))
            );
            let open = presentation.document(&document)?;
            assert!(open.failure.is_none(), "{:?}", open.failure);
            assert!(
                open.transcript
                    .document
                    .block(&operation)
                    .unwrap()
                    .text
                    .row(0)
                    .unwrap()
                    .contains("Changing 1 file")
            );
            for transcript in [&open.transcript, &open.sections.document] {
                assert_eq!(
                    transcript.document.block(&prompt).unwrap().text.row(0),
                    Some("Retained prompt")
                );
            }
            let update = apply(
                &mut exchange,
                ItemEvent::Completed(ItemCompletion::FileChange(ToolCompletion {
                    outcome: ToolOutcome::Succeeded,
                    descriptor: None,
                    output: None,
                    changes: Default::default(),
                })),
                55,
            )?
            .tool_lifecycle
            .context("file change completion")?;
            presentation
                .update_tool_lifecycle(&exchange, &update)?
                .context("file-change completion patch")?;
            let open = presentation.document(&document)?;
            assert!(open.failure.is_none(), "{:?}", open.failure);
            assert!(matches!(open.action.get(&TargetId(operation.0.clone())),
                Some(TranscriptAction::Diff { text, .. }) if text.contains("+new")));
            if let Some(previous) = &original_diff {
                let actual = &open
                    .transcript
                    .document
                    .block(&preceding)
                    .context("preceding diff")?
                    .text;
                assert!(std::ptr::eq(
                    previous.row(0).unwrap(),
                    actual.row(0).unwrap()
                ));
                assert!(matches!(open.action.get(&TargetId(preceding.0.clone())),
                    Some(TranscriptAction::Diff { text, .. }) if text.contains("-before")));
            }
            assert_eq!(
                open.sections.document.document.block(&operation).is_some(),
                expanded
            );
            let fresh = project_with_options(
                ProjectionSource::Exchange(&exchange),
                &width,
                55,
                ProjectionOptions {
                    excerpts: &Default::default(),
                    leading_separator: false,
                    heading_display: HeadingDisplay::default(),
                },
                &HashMap::new(),
                &open.sections.nodes.tool_limit,
                &mut open.display.clone(),
            )?;
            let actual = open.transcript.source_entry(&exchange.id)?;
            assert_eq!(actual.block.len(), fresh.entry.block.len());
            for (actual, expected) in actual.block.iter().zip(&fresh.entry.block) {
                assert_eq!(actual.id, expected.id);
                if actual.id != prompt {
                    assert_eq!(
                        *actual, expected,
                        "canonical block {:?}, expanded={expanded}",
                        actual.id
                    );
                }
            }
            let preview = super::super::sections::preview_with_intent(
                fresh.entry,
                &open.sections.nodes.choice,
            )?;
            let loaded = open.sections.document.source_entry(&exchange.id)?;
            assert_eq!(loaded.block.len(), preview.block.len());
            for (actual, expected) in loaded.block.iter().zip(&preview.block) {
                assert_eq!(actual.id, expected.id);
                if actual.id != prompt {
                    assert_eq!(actual.text, expected.text);
                    assert_eq!(actual.metadata.fold, expected.metadata.fold);
                }
            }
            for transcript in [&open.transcript, &open.sections.document] {
                assert_eq!(
                    transcript.document.block(&prompt).unwrap().text.row(0),
                    Some("Retained prompt")
                );
            }
        }
        Ok(())
    }

    #[test]
    fn existing_tool_lifecycle_revises_only_its_headings() -> Result<()> {
        use forge_buffer::identity::BlockId;
        use forge_buffer::text::BufferText;
        use forge_provider_api::{
            InspectableArguments, ItemCompletion, ItemEvent, ItemId, ItemStart, ProviderEvent,
            ToolCompletion, ToolDescriptor, ToolItemEvent, ToolOutcome,
        };

        struct FixtureClock;
        impl crate::broker::Clock for FixtureClock {
            fn now_ms(&self) -> i64 {
                55
            }
        }
        let mut exchange = crate::storage::test::running_exchange("projected-tool");
        let mut retained = crate::storage::test::running_exchange("projected-tool");
        let address = crate::turn::test_support::address(&exchange, "turn");
        let item = ItemId::new("tool")?;
        let scope = address.scope.clone().into();
        let apply = |exchange: &mut Exchange, event, now_ms| {
            exchange.observe_provider_evidence(
                &scope,
                &ProviderEvent::Item {
                    thread_id: address.thread_id.clone(),
                    turn_id: address.turn_id.clone(),
                    item_id: item.clone(),
                    event,
                },
                now_ms,
                Vec::new(),
            )
        };
        for target in [&mut exchange, &mut retained] {
            target.start_turn(address.clone(), 40)?;
            apply(
                target,
                ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                    semantics: Default::default(),
                    name: "shell".into(),
                    title: "echo ready".into(),
                    arguments: InspectableArguments::new(serde_json::json!({})),
                })),
                50,
            )?;
        }
        let mut presentation =
            SessionPresentation::with_clock(exchange.session_id.clone(), Arc::new(FixtureClock));
        presentation.initialize(Vec::new())?;
        presentation.update_live(
            Some(retained),
            crate::session::state_machine::SessionPhase::Idle,
            false,
        )?;
        presentation.open(
            DocumentId("timeline:tool-headings".into()),
            ViewId("view:tool-headings".into()),
            WidthProfile::default(),
        )?;
        let prompt = BlockId(format!("{}:prompt", exchange.id));
        let call = crate::turn::ToolAddress {
            turn: address.clone(),
            item_id: item.clone(),
        };
        let open = presentation.open.as_mut().context("open transcript")?;
        let mut retained = open
            .transcript
            .document
            .block(&prompt)
            .context("existing prompt")?
            .clone();
        let original = retained.text.row(0).context("visible prompt")?;
        assert!(original.contains("work"));
        retained.text = BufferText::from_rows([original.replace("work", "kept")])?;
        open.transcript.document.replace_block(retained)?;
        let display = open
            .tool_display(&exchange.id, &exchange.id, &call)
            .context("existing tool")?;
        let group = BlockId(open.sections.nodes.tool[&display].group.clone());

        for (event, time) in [
            (
                ItemEvent::Tool {
                    event: ToolItemEvent::ExecutionStarted,
                },
                51,
            ),
            (
                ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
                    outcome: ToolOutcome::Succeeded,
                    descriptor: None,
                    output: None,
                    changes: Default::default(),
                })),
                55,
            ),
        ] {
            let update = apply(&mut exchange, event, time)?
                .tool_lifecycle
                .context("lifecycle")?;
            let patch = presentation
                .update_tool_lifecycle(&exchange, &update)?
                .context("timeline patch")?;
            assert!(!patch.is_empty());
            let open = presentation.open.as_ref().context("open transcript")?;
            assert!(open.failure.is_none(), "{:?}", open.failure);
            let kept = open
                .transcript
                .document
                .block(&prompt)
                .context("retained prompt")?;
            assert!(kept.text.row(0).is_some_and(|row| row.contains("kept")));
        }
        let open = presentation.open.as_ref().context("open transcript")?;
        let tool = open
            .transcript
            .document
            .block(&BlockId(format!("{display}:tool")))
            .context("tool row")?;
        let group = open
            .transcript
            .document
            .block(&group)
            .context("group row")?;
        let thought = open
            .transcript
            .document
            .block(&BlockId(format!("{}:summary", exchange.id)))
            .context("thought row")?;
        assert_eq!(
            tool.metadata.node.as_ref().map(|node| node.lifecycle),
            Some(forge_buffer::node::NodeLifecycle::Settled),
        );
        assert!(
            group
                .text
                .row(0)
                .is_some_and(|row| row.contains("1/1 · 4ms"))
        );
        assert!(
            thought
                .text
                .row(0)
                .is_some_and(|row| row.contains("1/1 tools · 4ms"))
        );
        Ok(())
    }

    #[test]
    fn expanded_background_replacement_redraws_only_the_tool_output() -> Result<()> {
        expanded_tool_output_replacement(false)
    }

    #[test]
    fn expanded_live_replacement_redraws_only_the_tool_output() -> Result<()> {
        expanded_tool_output_replacement(true)
    }

    fn expanded_tool_output_replacement(live: bool) -> Result<()> {
        use super::super::nodes::{NodeAction, NodeRequest};
        use forge_buffer::{identity::BlockId, text::BufferText};
        use forge_provider_api::{
            InspectableArguments, ItemEvent, ItemId, ItemStart, ProviderEvent, TextUpdate,
            ToolDescriptor, ToolItemEvent,
        };

        let mut exchange = crate::storage::test::running_exchange("projected-background");
        let mut retained = crate::storage::test::running_exchange("projected-background");
        let address = crate::turn::test_support::address(&exchange, "turn");
        let item = ItemId::new("tool")?;
        for target in [&mut exchange, &mut retained] {
            target.start_turn(address.clone(), 40)?;
            crate::turn::test_support::tool(
                target,
                &address,
                item.as_str(),
                ItemStart::CommandExecution(ToolDescriptor {
                    semantics: Default::default(),
                    name: "shell".into(),
                    title: "echo ready".into(),
                    arguments: InspectableArguments::new(serde_json::json!({})),
                }),
                [
                    ItemEvent::Tool {
                        event: ToolItemEvent::ExecutionStarted,
                    },
                    ItemEvent::Tool {
                        event: ToolItemEvent::Backgrounded,
                    },
                    ItemEvent::Tool {
                        event: ToolItemEvent::Output(TextUpdate::Append("old\n".into())),
                    },
                ],
                41,
            )?;
        }
        let call = crate::turn::ToolAddress {
            turn: address,
            item_id: item,
        };
        let mut presentation = SessionPresentation::new(exchange.session_id.clone());
        presentation.initialize(Vec::new())?;
        presentation.update_live(
            Some(retained),
            crate::session::state_machine::SessionPhase::Idle,
            false,
        )?;
        let document = DocumentId("timeline:background-tool".into());
        let view = ViewId("view:background-tool".into());
        presentation.open(document.clone(), view.clone(), WidthProfile::default())?;
        let open = presentation.open.as_mut().context("open transcript")?;
        let display = open
            .tool_display(&exchange.id, &exchange.id, &call)
            .context("existing tool")?;
        let tool_node = format!("{display}:tool");
        let generation = open
            .sections
            .nodes
            .generation(&tool_node)
            .context("projected tool generation")?;
        let prompt = BlockId(format!("{}:prompt", exchange.id));
        let mut retained = open
            .transcript
            .document
            .block(&prompt)
            .context("existing prompt")?
            .clone();
        retained.text = BufferText::from_rows(["keep this unrelated block"])?;
        open.transcript.document.replace_block(retained)?;
        presentation.dispatch(PresentationRequest::Node {
            request: NodeRequest {
                document,
                view,
                sequence: 1,
                node: tool_node,
                generation,
                action: NodeAction::SetExpansion { expanded: true },
                rows: 80,
                width: WidthProfile::default(),
            },
        })?;
        let preview = BlockId(format!("{display}:preview"));
        let has_row = |presentation: &SessionPresentation, text: &str| {
            presentation
                .open
                .as_ref()
                .and_then(|open| open.transcript.document.block(&preview))
                .is_some_and(|block| block.text.wire_rows().iter().any(|row| row.contains(text)))
        };
        assert!(has_row(&presentation, "old"));
        let patch = if live {
            let observed = exchange.observe_provider_evidence(
                &call.turn.scope.clone().into(),
                &ProviderEvent::Item {
                    thread_id: call.turn.thread_id.clone(),
                    turn_id: call.turn.turn_id.clone(),
                    item_id: call.item_id.clone(),
                    event: ItemEvent::Tool {
                        event: ToolItemEvent::Output(TextUpdate::Replace("ν replacement\n".into())),
                    },
                },
                42,
                Vec::new(),
            )?;
            let replacement = observed
                .tool_output_replacement
                .context("accepted replacement")?;
            let patch = presentation.replace_live_tool_output(&exchange, &replacement)?;
            let replay = presentation
                .replace_live_tool_output(&exchange, &replacement)?
                .context("replacement replay")?;
            assert!(replay.operation.is_empty());
            patch
        } else {
            presentation
                .update_resident_tool_output(call, &TextUpdate::Replace("ν replacement\n".into()))?
        }
        .context("replacement timeline patch")?;
        assert!(matches!(
            patch.operation.as_slice(),
            [TimelineOperation::ToolOutputReplaced { .. }]
        ));
        assert!(has_row(&presentation, "ν replacement"));
        assert!(!has_row(&presentation, "old"));
        let open = presentation.open.as_ref().context("open transcript")?;
        assert!(open.failure.is_none(), "{:?}", open.failure);
        let kept = open
            .transcript
            .document
            .block(&prompt)
            .context("retained prompt")?;
        assert_eq!(kept.text.row(0), Some("keep this unrelated block"));
        Ok(())
    }

    #[tokio::test]
    async fn timeline_semantic_controls_retain_captured_sources_and_lazy_native_nodes() -> Result<()>
    {
        use super::super::nodes::{NodeAction, NodeRequest};
        use forge_diff::{engine::DiffEngine, syntax::SourceAnalysis};
        let data = tempfile::tempdir()?;
        let workspace = tempfile::tempdir()?;
        let before = "pub fn visible() {\n    previous();\n}\nfn hidden() { old_private(); }\n";
        let after = before
            .replace("previous", "updated")
            .replace("old_private", "new_private");
        let saved_after = after.clone();
        let saved_workspace = workspace.path().to_owned();
        let saved_data = data.path().to_owned();
        let (before_id, after_id) = tokio::task::spawn_blocking(move || -> Result<_> {
            use crate::session::SessionStore;

            forge_git::test_support::init_repository(&saved_workspace);
            let mut store = crate::storage::SqliteStore::open(&saved_data)?;
            let workspace = saved_workspace.to_string_lossy();
            store.save_session(&crate::storage::test::session("session", &workspace))?;
            let mut save = |id: &str, text: &str| {
                store.save_checkpoint(&crate::checkpoint::CheckpointRecord {
                    id: id.into(),
                    session_id: "session".into(),
                    workspace: workspace.to_string(),
                    head: "UNBORN".into(),
                    tree: None,
                    retained: None,
                    file: vec![crate::checkpoint::CheckpointFile {
                        path: "source.rs".into(),
                        object_id: store.objects.put(text.as_bytes())?,
                        mode: 0o100644,
                    }],
                    deleted: Vec::new(),
                    checkout: Default::default(),
                    excluded: Default::default(),
                    created_at_ms: 0,
                })
            };
            Ok((save("before", before)?, save("after", &saved_after)?))
        })
        .await??;
        let patch = format!(
            "--- a/source.rs\n+++ b/source.rs\n@@ -1,4 +1,4 @@\n{}{}",
            before
                .lines()
                .map(|row| format!("-{row}\n"))
                .collect::<String>(),
            after
                .lines()
                .map(|row| format!("+{row}\n"))
                .collect::<String>()
        );
        let mut entry = interaction_entry("semantic-inline");
        let TimelineEntry::Exchange { exchange, .. } = &mut entry else {
            unreachable!()
        };
        exchange.checkpoint_before = Some(before_id.clone());
        exchange.checkpoint_after = Some(after_id);
        exchange.checkpoint_diff_text = Some(patch);
        let document = DocumentId("timeline:semantic".into());
        let view = ViewId("timeline:semantic:view".into());
        let mut owner = SessionPresentation::new("session".into());
        owner.initialize(vec![entry])?;
        owner.open(document.clone(), view.clone(), WidthProfile::default())?;
        let presentation = std::sync::Arc::new(std::sync::Mutex::new(owner));
        let diff = DiffEngine::new(Default::default(), 2);
        let syntax = SourceAnalysis::new(diff.analysis_pool());
        let mut sequence = 0;
        let repositories = Arc::new(forge_git::store::RepositoryStore::default());
        for selector in [
            "changes", "file", "semantic", "public", "visible", "full", "all",
        ] {
            sequence += 1;
            let frame = presentation.lock().unwrap().snapshot(&document)?;
            let request = if selector == "semantic"
                || selector == "public"
                || selector == "full"
                || selector == "all"
            {
                let block = frame
                    .block
                    .iter()
                    .find(|block| {
                        block
                            .metadata
                            .node
                            .as_ref()
                            .is_some_and(|node| node.kind == forge_buffer::node::NodeKind::File)
                    })
                    .context("missing native file heading")?;
                PresentationRequest::DiffInput {
                    input: DocumentInput {
                        document: document.clone(),
                        revision: frame.revision,
                        view: view.clone(),
                        sequence: InputSequence(sequence),
                        action: if selector == "semantic" || selector == "full" {
                            "toggle_presentation".into()
                        } else {
                            "toggle_visibility".into()
                        },
                        block: block.id.clone(),
                        position: forge_buffer::block::TextPosition { row: 0, column: 0 },
                        target: block
                            .metadata
                            .target
                            .first()
                            .map(|target| target.id.clone()),
                    },
                }
            } else {
                let node = frame
                    .block
                    .iter()
                    .find_map(|block| {
                        block.metadata.node.as_ref().filter(|node| match selector {
                            "changes" => node.kind == forge_buffer::node::NodeKind::Changes,
                            "file" => node.kind == forge_buffer::node::NodeKind::File,
                            "visible" => block
                                .text
                                .row(0)
                                .is_some_and(|text| text.contains("pub fn visible()")),
                            _ => false,
                        })
                    })
                    .context("missing native expansion node")?;
                PresentationRequest::Node {
                    request: NodeRequest {
                        document: document.clone(),
                        view: view.clone(),
                        sequence,
                        node: node.id.0.clone(),
                        generation: node.generation,
                        action: NodeAction::SetExpansion { expanded: true },
                        rows: 80,
                        width: WidthProfile::default(),
                    },
                }
            };
            let revision = frame.revision;
            diff_view::update(
                presentation.clone(),
                &request,
                data.path().to_owned(),
                diff.clone(),
                syntax.clone(),
                repositories.clone(),
            )
            .await?
            .context("timeline diff input was not handled")?;
            let frame = presentation.lock().unwrap().snapshot(&document)?;
            let text = frame
                .block
                .iter()
                .flat_map(|block| block.text.wire_rows())
                .collect::<Vec<_>>()
                .join("\n");
            if selector == "changes" {
                assert!(!text.contains("updated();"));
                assert_eq!(syntax.usage().active_jobs, 0);
                std::fs::write(
                    workspace.path().join("source.rs"),
                    "unrelated later worktree content\n",
                )?;
            }
            if selector == "semantic" {
                assert!(text.contains("pub fn visible()"));
                assert!(!text.contains("updated();"));
            }
            if selector == "public" || selector == "visible" || selector == "full" {
                assert!(!text.contains("hidden"));
            }
            if selector == "visible" || selector == "full" || selector == "all" {
                assert!(text.contains("updated();"));
            }
            if selector == "all" {
                assert!(text.contains("new_private();"));
            }
            assert!(!text.contains("unrelated later worktree"));
            presentation.lock().unwrap().sync(&document, revision)?;
        }
        {
            let mut owner = presentation.lock().unwrap();
            owner.snapshot(&document)?;
            owner.dispatch(PresentationRequest::Resize {
                document: document.clone(),
                view: view.clone(),
                width: WidthProfile {
                    columns: 120,
                    ..Default::default()
                },
            })?;
            assert_eq!(
                owner.open.as_ref().unwrap().diff.view.committed(),
                forge_diff::view::DiffViewOptions::default()
            );
            let resized = owner.snapshot(&document)?;
            assert!(resized.block.iter().any(|block| {
                block
                    .text
                    .row(0)
                    .is_some_and(|text| text.contains("updated();"))
            }));
            let recovered = owner.dispatch(PresentationRequest::Snapshot { document })?;
            assert_eq!(
                recovered["diff_view"],
                serde_json::json!({"presentation":"full","visibility":"all"})
            );
        }
        let frame = presentation
            .lock()
            .unwrap()
            .snapshot(&DocumentId("timeline:semantic".into()))?;
        let heading = frame
            .block
            .iter()
            .find(|block| {
                block
                    .metadata
                    .node
                    .as_ref()
                    .is_some_and(|node| node.kind == forge_buffer::node::NodeKind::File)
            })
            .unwrap();
        let public = PresentationRequest::DiffInput {
            input: DocumentInput {
                document: frame.document.clone(),
                revision: frame.revision,
                view: ViewId("timeline:semantic:view".into()),
                sequence: InputSequence(8),
                action: "toggle_visibility".into(),
                block: heading.id.clone(),
                position: forge_buffer::block::TextPosition { row: 0, column: 0 },
                target: heading
                    .metadata
                    .target
                    .first()
                    .map(|target| target.id.clone()),
            },
        };
        diff_view::update(
            presentation.clone(),
            &public,
            data.path().to_owned(),
            diff.clone(),
            syntax.clone(),
            repositories.clone(),
        )
        .await?;
        // Cross two 128-row chunk boundaries in both presentation modes.
        let last_row = 260;
        let later = format!(
            "pub fn visible() {{\n{}}}\nfn hidden() {{ later_private(); }}\n",
            (0..=last_row)
                .map(|index| format!("    later_public_{index}();\n"))
                .collect::<String>()
        );
        let mut store = crate::storage::SqliteStore::open(data.path())?;
        let later_id = store.save_checkpoint(&crate::checkpoint::CheckpointRecord {
            id: "after-next".into(),
            session_id: "session".into(),
            workspace: workspace.path().to_string_lossy().into_owned(),
            head: "UNBORN".into(),
            tree: None,
            retained: None,
            file: vec![crate::checkpoint::CheckpointFile {
                path: "source.rs".into(),
                object_id: store.objects.put(later.as_bytes())?,
                mode: 0o100644,
            }],
            deleted: Vec::new(),
            checkout: Default::default(),
            excluded: Default::default(),
            created_at_ms: 0,
        })?;
        let mut entry = interaction_entry("semantic-inline");
        let TimelineEntry::Exchange { exchange, .. } = &mut entry else {
            unreachable!()
        };
        exchange.checkpoint_before = Some(before_id);
        exchange.checkpoint_after = Some(later_id);
        exchange.checkpoint_diff_text = Some(format!(
            "--- a/source.rs\n+++ b/source.rs\n@@ -1,4 +1,{} @@\n{}{}",
            later.lines().count(),
            before
                .lines()
                .map(|row| format!("-{row}\n"))
                .collect::<String>(),
            later
                .lines()
                .map(|row| format!("+{row}\n"))
                .collect::<String>()
        ));
        presentation.lock().unwrap().reconcile(vec![entry])?;
        let frame = presentation
            .lock()
            .unwrap()
            .snapshot(&DocumentId("timeline:semantic".into()))?;
        assert!(
            frame
                .block
                .iter()
                .flat_map(|block| block.text.wire_rows())
                .any(|text| text.contains("updated();"))
        );
        assert!(
            diff_view::update(
                presentation.clone(),
                &PresentationRequest::Sync {
                    document: frame.document.clone(),
                    revision: frame.revision
                },
                data.path().to_owned(),
                diff.clone(),
                syntax.clone(),
                repositories.clone(),
            )
            .await?
            .is_none()
        );
        let frame = presentation
            .lock()
            .unwrap()
            .snapshot(&DocumentId("timeline:semantic".into()))?;
        let node = frame
            .block
            .iter()
            .find_map(|block| {
                block
                    .metadata
                    .node
                    .as_ref()
                    .filter(|node| node.kind == forge_buffer::node::NodeKind::File)
            })
            .unwrap();
        let expansion = PresentationRequest::Node {
            request: NodeRequest {
                document: frame.document,
                view: ViewId("timeline:semantic:view".into()),
                sequence: 9,
                node: node.id.0.clone(),
                generation: node.generation,
                action: NodeAction::SetExpansion { expanded: true },
                rows: 80,
                width: WidthProfile::default(),
            },
        };
        diff_view::update(
            presentation.clone(),
            &expansion,
            data.path().to_owned(),
            diff.clone(),
            syntax.clone(),
            repositories.clone(),
        )
        .await?;
        let frame = presentation
            .lock()
            .unwrap()
            .snapshot(&DocumentId("timeline:semantic".into()))?;
        let text = frame
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n");
        assert!(text.contains("later_public"));
        assert!(!text.contains("later_private"));
        let mut sequence = 9;
        for semantic in [false, true] {
            if semantic {
                let frame = presentation
                    .lock()
                    .unwrap()
                    .snapshot(&DocumentId("timeline:semantic".into()))?;
                let heading = frame
                    .block
                    .iter()
                    .find(|block| {
                        block
                            .metadata
                            .node
                            .as_ref()
                            .is_some_and(|node| node.kind == forge_buffer::node::NodeKind::File)
                    })
                    .unwrap();
                sequence += 1;
                diff_view::update(
                    presentation.clone(),
                    &PresentationRequest::DiffInput {
                        input: DocumentInput {
                            document: frame.document,
                            revision: frame.revision,
                            view: ViewId("timeline:semantic:view".into()),
                            sequence: InputSequence(sequence),
                            action: "toggle_presentation".into(),
                            block: heading.id.clone(),
                            position: forge_buffer::block::TextPosition { row: 0, column: 0 },
                            target: heading
                                .metadata
                                .target
                                .first()
                                .map(|target| target.id.clone()),
                        },
                    },
                    data.path().to_owned(),
                    diff.clone(),
                    syntax.clone(),
                    repositories.clone(),
                )
                .await?;
            }
            let mut previous = String::new();
            loop {
                let frame = presentation
                    .lock()
                    .unwrap()
                    .snapshot(&DocumentId("timeline:semantic".into()))?;
                let text = frame
                    .block
                    .iter()
                    .flat_map(|block| block.text.wire_rows())
                    .collect::<Vec<_>>()
                    .join("\n");
                assert!(!text.contains("later_private"));
                if text.contains(&format!("later_public_{last_row}();")) {
                    break;
                }
                ensure!(text != previous, "timeline source paging did not advance");
                previous = text;
                let node = frame
                    .block
                    .iter()
                    .filter_map(|block| block.metadata.node.as_ref())
                    .find(|node| {
                        node.more
                            && (node.kind == forge_buffer::node::NodeKind::File
                                || semantic && node.kind == forge_buffer::node::NodeKind::Group)
                    })
                    .context("source continuation is missing")?;
                sequence += 1;
                let action = if node.display == forge_buffer::node::NodeDisplay::Heading {
                    NodeAction::SetExpansion { expanded: true }
                } else {
                    NodeAction::LoadMore
                };
                diff_view::update(
                    presentation.clone(),
                    &PresentationRequest::Node {
                        request: NodeRequest {
                            document: frame.document,
                            view: ViewId("timeline:semantic:view".into()),
                            sequence,
                            node: node.id.0.clone(),
                            generation: node.generation,
                            action,
                            rows: 80,
                            width: WidthProfile::default(),
                        },
                    },
                    data.path().to_owned(),
                    diff.clone(),
                    syntax.clone(),
                    repositories.clone(),
                )
                .await
                .with_context(|| {
                    format!(
                        "timeline paging semantic={semantic} sequence={sequence} node={} rows={}",
                        node.id.0,
                        frame.block.len()
                    )
                })?;
            }
        }
        Ok(())
    }

    /// A captured highlight whose analysis never applies stays retryable, behind untaken work,
    /// instead of being marked done before analysis ran.
    #[test]
    fn failed_syntax_analysis_is_retried_after_untaken_targets() -> Result<()> {
        let document = DocumentId("timeline:syntax".into());
        let mut owner = SessionPresentation::new("session".into());
        owner.initialize(vec![interaction_entry("syntax-retry")])?;
        owner.open(
            document.clone(),
            ViewId("timeline:syntax:view".into()),
            WidthProfile::default(),
        )?;
        let open = owner.open.as_mut().context("presentation is open")?;
        open.syntax.clear();
        let job = |name: &str| super::super::syntax::MarkdownSyntax {
            origin: 0,
            target: TargetId(format!("{name}:markdown-syntax")),
            block: forge_buffer::identity::BlockId(name.into()),
            text: Default::default(),
            code: Default::default(),
            linked_fence: Default::default(),
            message: None,
            math: Default::default(),
            role: super::super::projection::MarkdownRole::Response,
            indent: 2,
            columns: 80,
        };
        for name in ["first", "second"] {
            open.syntax.insert(job(name).target.clone(), job(name));
        }
        let captured = |owner: &mut SessionPresentation| -> Result<Option<String>> {
            Ok(owner
                .capture_syntax(&document)?
                .map(|job| job.target().0.clone()))
        };

        let failed = captured(&mut owner)?.context("first capture")?;
        let untaken = captured(&mut owner)?.context("second capture")?;
        assert_ne!(
            failed, untaken,
            "a taken target was preferred over untaken work"
        );
        let retried = owner
            .capture_syntax(&document)?
            .context("failed analysis was never retried")?;
        assert_eq!(retried.target().0, failed);
        owner.apply_syntax(&document, &retried, Default::default())?;
        assert_eq!(captured(&mut owner)?, Some(untaken));
        Ok(())
    }

    /// A tool row shows how it ended whether it was opened before or after the call stopped.
    ///
    /// Opening a tool loaded only its output body; the outcome line beneath it comes from the
    /// entry's projection, which the tool toggle did not redo. A tool opened after its deadline
    /// stopped it showed `no output` alone until a later turn re-projected the entry, and on Claude
    /// Code, with no later turn, never showed `Failed: timed out` at all.
    #[test]
    fn expanded_tool_shows_its_timeout_when_the_exchange_records_it() -> Result<()> {
        use forge_provider_api::ItemStart;
        // The running tool, then the same exchange once its deadline stopped it.
        let exchange = |timed_out: bool, stopped: bool| -> Result<Exchange> {
            let mut exchange: Exchange = serde_json::from_value(serde_json::json!({
                "id":"held", "session_id":"session", "agent_id":"primary", "ordinal":1,
                "prompt":"Run the held command", "state":"running", "created_at_ms":0,
                "attributed_matches_checkpoint":false, "node_list":[]
            }))?;
            exchange.resume(0)?;
            let address = crate::turn::test_support::address(&exchange, "turn");
            exchange.start_turn(address.clone(), 0)?;
            let start = ItemStart::CommandExecution(forge_provider_api::ToolDescriptor {
                semantics: Default::default(),
                name: "shell".into(),
                title: "sleep 45sec".into(),
                arguments: forge_provider_api::InspectableArguments::new(serde_json::json!({})),
            });
            let updates = if stopped {
                crate::turn::test_support::tool_updates(
                    &start,
                    crate::provider::ToolStatus::Interrupted,
                    None,
                    Default::default(),
                )
            } else {
                Vec::new()
            };
            crate::turn::test_support::tool(&mut exchange, &address, "held", start, updates, 1)?;
            if timed_out {
                exchange
                    .tool_timeout
                    .push(crate::provider::tool_timeout::ToolTimeoutRecord {
                        thread_id: address.thread_id.clone(),
                        turn_id: address.turn_id.clone(),
                        item_id: forge_provider_api::ItemId::new("held")?,
                        title: "sleep 45sec".into(),
                        timeout_ms: 15_000,
                        observed_at_ms: 0,
                    });
            }
            Ok(exchange)
        };
        let document = DocumentId("timeline:timeout".into());
        let view = ViewId("timeline:timeout:view".into());
        let mut owner = SessionPresentation::new("session".into());
        owner.initialize(Vec::new())?;
        owner.update_live(
            Some(exchange(false, false)?),
            crate::session::state_machine::SessionPhase::Idle,
            false,
        )?;
        owner.open(document.clone(), view.clone(), WidthProfile::default())?;
        let text = |owner: &SessionPresentation| -> Result<String> {
            Ok(owner
                .snapshot(&document)?
                .block
                .iter()
                .flat_map(|block| block.text.wire_rows())
                .collect::<Vec<_>>()
                .join(
                    "
",
                ))
        };
        // Open every fold, as a reader expanding the transcript does.
        let mut sequence = 0;
        let mut expand_all = |owner: &mut SessionPresentation| -> Result<()> {
            let mut opened = std::collections::HashSet::new();
            loop {
                let folded = owner
                    .snapshot(&document)?
                    .block
                    .iter()
                    .filter_map(|block| block.metadata.node.clone())
                    .filter(|node| {
                        node.display != forge_buffer::node::NodeDisplay::Full
                            && opened.insert(node.id.0.clone())
                    })
                    .collect::<Vec<_>>();
                if folded.is_empty() {
                    return Ok(());
                }
                for node in folded {
                    sequence += 1;
                    owner.dispatch(PresentationRequest::Node {
                        request: super::super::nodes::NodeRequest {
                            document: document.clone(),
                            view: view.clone(),
                            sequence,
                            node: node.id.0.clone(),
                            generation: node.generation,
                            action: super::super::nodes::NodeAction::SetExpansion {
                                expanded: true,
                            },
                            rows: 80,
                            width: WidthProfile::default(),
                        },
                    })?;
                }
                ensure!(sequence < 64, "expansion never settled");
            }
        };
        expand_all(&mut owner)?;
        let before = text(&owner)?;
        ensure!(
            before.contains("sleep 45sec") && !before.contains("Failed: timed out"),
            "{before}"
        );
        // The broker records the expiry before the provider reports the call it interrupted.
        for stopped in [false, true] {
            owner.update_live(
                Some(exchange(true, stopped)?),
                crate::session::state_machine::SessionPhase::Idle,
                false,
            )?;
            let during = text(&owner)?;
            ensure!(
                during.contains("Failed: timed out after 15s; execution stopped."),
                "the open tool kept its earlier body (stopped: {stopped}): {during}"
            );
        }
        // A reader who opens the tool only after the call stopped sees the same line.
        let mut reopened = SessionPresentation::new("session".into());
        reopened.initialize(Vec::new())?;
        reopened.update_live(
            Some(exchange(true, true)?),
            crate::session::state_machine::SessionPhase::Idle,
            false,
        )?;
        reopened.open(document.clone(), view.clone(), WidthProfile::default())?;
        expand_all(&mut reopened)?;
        let late = text(&reopened)?;
        ensure!(
            late.contains("Failed: timed out after 15s; execution stopped."),
            "a tool opened after it stopped showed no outcome: {late}"
        );
        Ok(())
    }

    /// Presentation time the test sets explicitly.
    struct ManualClock(std::sync::atomic::AtomicI64);
    impl crate::broker::Clock for ManualClock {
        fn now_ms(&self) -> i64 {
            self.0.load(std::sync::atomic::Ordering::Relaxed)
        }
    }

    #[test]
    fn clock_pause_refreshes_the_heading_without_reprojecting_the_prompt() -> Result<()> {
        use forge_buffer::{identity::BlockId, text::BufferText};
        use std::sync::atomic::Ordering;

        let mut exchange = crate::storage::test::running_exchange("pause-heading");
        let retained = crate::storage::test::running_exchange("pause-heading");
        let clock = Arc::new(ManualClock(std::sync::atomic::AtomicI64::new(3_010)));
        let mut owner = SessionPresentation::with_clock(exchange.session_id.clone(), clock.clone());
        owner.initialize(Vec::new())?;
        owner.update_live(Some(retained), SessionPhase::Idle, false)?;
        let document = DocumentId("pause-heading".into());
        owner.open(
            document.clone(),
            ViewId("pause-view".into()),
            WidthProfile::default(),
        )?;
        let prompt = BlockId(format!("{}:prompt", exchange.id));
        let heading = BlockId(format!("{}:summary", exchange.id));
        let open = owner.open.as_mut().context("open transcript")?;
        let mut block = open
            .transcript
            .document
            .block(&prompt)
            .context("prompt")?
            .clone();
        block.text = BufferText::from_rows(["Retained prompt"])?;
        open.transcript.document.replace_block(block)?;

        clock.0.store(5_010, Ordering::Relaxed);
        let previous = exchange.clock;
        exchange.pause(5_010);
        let patch = owner
            .pause_exchange_clock(&exchange, previous, &SessionPhase::Idle, false)?
            .context("targeted clock pause")?;
        assert!(matches!(
            patch.operation.as_slice(),
            [TimelineOperation::ClockPaused { .. }]
        ));
        let open = owner.document(&document)?;
        assert!(open.failure.is_none());
        let buffer = &open.transcript.document;
        assert_eq!(
            buffer
                .block(&prompt)
                .context("retained prompt")?
                .text
                .row(0),
            Some("Retained prompt")
        );
        assert!(
            buffer
                .block(&heading)
                .context("paused heading")?
                .text
                .row(0)
                .is_some_and(|row| row.contains("Thinking 5s"))
        );

        exchange.collection = Some(crate::exchange::ExchangeCollection::TimedOut);
        exchange.cancellation_requested = true;
        let patch = owner
            .pause_exchange_clock(&exchange, exchange.clock, &SessionPhase::Idle, false)?
            .context("targeted collection update")?;
        assert!(matches!(
            patch.operation.as_slice(),
            [TimelineOperation::ClockPaused { .. }]
        ));
        let buffer = &owner.document(&document)?.transcript.document;
        assert_eq!(
            buffer.block(&prompt).and_then(|block| block.text.row(0)),
            Some("Retained prompt")
        );
        assert!(
            buffer
                .block(&heading)
                .and_then(|block| block.text.row(0))
                .is_some_and(|row| row.contains("Cleanup timed out"))
        );
        Ok(())
    }

    #[test]
    fn continuation_clock_updates_one_exchange_heading_and_only_running_tools() -> Result<()> {
        use crate::turn::test_support;
        use forge_buffer::identity::BlockId;
        use forge_buffer::text::BufferText;
        use forge_provider_api::usage::TokenUsage;
        use forge_provider_api::{
            AgentMessageRole, InspectableArguments, ItemCompletion, ItemEvent, ItemId, ItemStart,
            ProviderEvent, SubmissionId, ToolCompletion, ToolDescriptor, ToolItemEvent,
            ToolOutcome, TurnEvent, TurnUsageReport, UsageReportId,
        };

        let command = |title: &str| {
            ItemStart::CommandExecution(ToolDescriptor {
                semantics: Default::default(),
                name: "shell".into(),
                title: title.into(),
                arguments: InspectableArguments::new(serde_json::json!({})),
            })
        };
        let initial_exchange = || -> Result<_> {
            let mut exchange = crate::storage::test::running_exchange("follow-up-clock");
            exchange.resume(0)?;
            let original = test_support::address(&exchange, "original");
            exchange.start_turn(original.clone(), 0)?;
            let execution = ItemEvent::Tool {
                event: ToolItemEvent::ExecutionStarted,
            };
            test_support::tool(
                &mut exchange,
                &original,
                "earlier",
                command("Earlier"),
                [
                    execution.clone(),
                    ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
                        outcome: ToolOutcome::Succeeded,
                        descriptor: None,
                        output: None,
                        changes: Default::default(),
                    })),
                ],
                10,
            )?;
            let answer = test_support::message(
                &original,
                "answer",
                Some(AgentMessageRole::Response),
                "Initial answer",
            );
            exchange.observe_event(&answer, 100)?;
            exchange.observe_event(
                &test_support::message_completed(&original, "answer", "Initial answer"),
                100,
            )?;
            exchange.observe_event(
                &test_support::completed_event(
                    &original,
                    crate::turn::TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                    },
                    200,
                ),
                200,
            )?;
            let follow_up = test_support::address(&exchange, "follow-up");
            exchange.start_turn(follow_up.clone(), 500)?;
            exchange.append_dispatched_input(
                &follow_up.scope,
                Some("steer".into()),
                Some(SubmissionId::try_from("steer")?),
                crate::exchange::InputIntent::user_text("Next request".into()),
                "Next request".into(),
                500,
            )?;
            test_support::tool(
                &mut exchange,
                &follow_up,
                "current",
                command("Current"),
                [execution],
                600,
            )?;
            Ok((exchange, original, follow_up))
        };
        let (mut exchange, original, follow_up) = initial_exchange()?;
        let (retained, _, _) = initial_exchange()?;

        let clock = Arc::new(ManualClock(std::sync::atomic::AtomicI64::new(1_000)));
        let mut owner = SessionPresentation::with_clock(exchange.session_id.clone(), clock.clone());
        owner.initialize(Vec::new())?;
        owner.update_live(
            Some(retained),
            crate::session::state_machine::SessionPhase::Idle,
            false,
        )?;
        let document = DocumentId("follow-up-clock".into());
        owner.open(
            document.clone(),
            ViewId("follow-up-clock-view".into()),
            WidthProfile::default(),
        )?;
        let open = owner.document(&document)?;
        let earlier_tool = open
            .tool_display(
                &exchange.id,
                &exchange.id,
                &crate::turn::ToolAddress {
                    turn: original,
                    item_id: ItemId::new("earlier")?,
                },
            )
            .context("original tool display")?;
        let active_tool = open
            .tool_display(
                &exchange.id,
                &exchange.id,
                &crate::turn::ToolAddress {
                    turn: follow_up.clone(),
                    item_id: ItemId::new("current")?,
                },
            )
            .context("current tool display")?;
        let summary = BlockId(format!("{}:summary", exchange.id));
        let earlier_tool_block = BlockId(format!("{earlier_tool}:tool"));
        let active_tool_block = BlockId(format!("{active_tool}:tool"));
        let group = BlockId(open.sections.nodes.tool[&active_tool].group.clone());
        let row = |open: &OpenPresentation, id: &BlockId| -> Result<String> {
            Ok(open
                .transcript
                .document
                .block(id)
                .context("heading block")?
                .text
                .row(0)
                .context("heading row")?
                .to_owned())
        };
        let initial_summary = row(open, &summary)?;
        let earlier_tool_row = row(open, &earlier_tool_block)?;
        let active = row(open, &active_tool_block)?;
        let group_row = row(open, &group)?;
        assert!(initial_summary.contains("Thinking"));

        let prompt = BlockId(format!("{}:prompt", exchange.id));
        let open = owner.open.as_mut().context("open transcript")?;
        let mut block = open
            .transcript
            .document
            .block(&prompt)
            .context("prompt")?
            .clone();
        block.text = BufferText::from_rows(["Retained prompt"])?;
        open.transcript.document.replace_block(block)?;
        let scope = follow_up.scope.clone().into();
        let usage = exchange.observe_provider_evidence(
            &scope,
            &ProviderEvent::Turn {
                thread_id: follow_up.thread_id.clone(),
                turn_id: follow_up.turn_id.clone(),
                event: TurnEvent::Usage(TurnUsageReport::tokens(
                    UsageReportId::new("continuation-usage")?,
                    None,
                    900,
                    Some(TokenUsage {
                        output: Some(37),
                        ..Default::default()
                    }),
                    None,
                    None,
                )?),
            },
            900,
            Vec::new(),
        )?;
        let patch = owner
            .update_exchange_usage(
                &exchange.id,
                exchange.turn.len(),
                exchange.metrics.observed_elapsed_ms,
                usage.usage.context("accepted usage")?,
            )?
            .context("addressed usage projection")?;
        assert!(matches!(
            patch.operation.as_slice(),
            [TimelineOperation::ExchangeUsage { .. }]
        ));
        let open = owner.document(&document)?;
        assert!(open.failure.is_none());
        assert_eq!(row(open, &prompt)?, "Retained prompt");
        let revision = open.sections.document.document.revision();

        clock.0.store(3_000, std::sync::atomic::Ordering::Relaxed);
        owner.sync(&document, revision)?;
        let open = owner.document(&document)?;
        assert_eq!(row(open, &earlier_tool_block)?, earlier_tool_row);
        assert_ne!(row(open, &summary)?, initial_summary);
        assert_ne!(row(open, &active_tool_block)?, active);
        assert_ne!(row(open, &group)?, group_row);

        let completion = exchange.observe_provider_evidence(
            &scope,
            &ProviderEvent::Item {
                thread_id: follow_up.thread_id.clone(),
                turn_id: follow_up.turn_id.clone(),
                item_id: ItemId::new("current")?,
                event: ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
                    outcome: ToolOutcome::Succeeded,
                    descriptor: None,
                    output: None,
                    changes: Default::default(),
                })),
            },
            3_000,
            Vec::new(),
        )?;
        let patch = owner
            .update_tool_lifecycle(
                &exchange,
                &completion.tool_lifecycle.context("completed tool")?,
            )?
            .context("addressed tool lifecycle projection")?;
        assert!(
            patch
                .operation
                .iter()
                .any(|operation| matches!(operation, TimelineOperation::ToolLifecycle { .. }))
        );
        let open = owner.document(&document)?;
        assert!(open.failure.is_none(), "{:?}", open.failure);
        assert_eq!(row(open, &prompt)?, "Retained prompt");
        assert_eq!(row(open, &earlier_tool_block)?, earlier_tool_row);
        let fresh = project_with_options(
            ProjectionSource::Exchange(&exchange),
            &WidthProfile::default(),
            3_000,
            ProjectionOptions {
                excerpts: &Default::default(),
                leading_separator: false,
                heading_display: HeadingDisplay::default(),
            },
            &open.sections.nodes.choice,
            &open.sections.nodes.tool_limit,
            &mut open.display.clone(),
        )?;
        for id in [&summary, &active_tool_block, &group] {
            let actual = open
                .transcript
                .document
                .block(id)
                .context("updated heading")?;
            let expected = fresh
                .entry
                .block
                .iter()
                .find(|block| &block.id == id)
                .context("fresh heading")?;
            assert_eq!(actual.text, expected.text, "heading {id:?}");
            assert_eq!(
                actual.metadata.transcript_exchange, expected.metadata.transcript_exchange,
                "section of heading {id:?}"
            );
            assert_eq!(
                actual.metadata.node, expected.metadata.node,
                "node of heading {id:?}"
            );
        }
        Ok(())
    }

    /// Change each elapsed label at its own second boundary, whenever the editor asks.
    ///
    /// The host refreshed labels only one second after its previous refresh, and the editor
    /// asked once a second on its own schedule. Two independent one-second gates sample the
    /// clock every 1.04 to 1.08 seconds, so a displayed second was skipped whenever the drift
    /// crossed a boundary. The host now refreshes as soon as any label is due and tells the
    /// editor when the next one is.
    #[test]
    fn elapsed_labels_change_at_every_second_boundary() -> Result<()> {
        let clock = Arc::new(ManualClock(std::sync::atomic::AtomicI64::new(0)));
        let mut owner = SessionPresentation::with_clock("session".into(), clock.clone());
        owner.initialize(vec![TimelineEntry::Status {
            id: "session:status".into(),
            created_at_ms: 0,
            status: crate::session::state_machine::SessionPhase::Working {
                duration_ms: 0,
                started_at_ms: Some(0),
                activity: crate::session::state_machine::WorkflowActivity::Working,
                reasoning_summary: None,
                running_tool: None,
                execution: None,
            },
            status_thoughts: false,
            agents: Vec::new(),
            checks: None,
        }])?;
        let document = DocumentId("elapsed-labels".into());
        owner.open(
            document.clone(),
            ViewId("elapsed-view".into()),
            WidthProfile::default(),
        )?;
        assert_eq!(owner.document(&document)?.transcript.entry_ids().count(), 0);
        let mut samples = Vec::new();
        for now_ms in [990, 1_010, 2_005, 2_990, 3_000] {
            clock.0.store(now_ms, std::sync::atomic::Ordering::Relaxed);
            let revision = owner
                .document(&document)?
                .sections
                .document
                .document
                .revision();
            let synced = owner.sync(&document, revision)?;
            let label = synced.status.block[0].text.wire_rows()[0].to_owned();
            samples.push((now_ms, label, synced.activity_due_in_ms));
        }
        assert_eq!(
            samples,
            [
                (990, "Working · 0s".to_owned(), Some(10)),
                (1_010, "Working · 1s".to_owned(), Some(990)),
                (2_005, "Working · 2s".to_owned(), Some(995)),
                (2_990, "Working · 2s".to_owned(), Some(10)),
                (3_000, "Working · 3s".to_owned(), Some(1_000)),
            ]
        );
        Ok(())
    }

    /// Advance the check heading and a running check row at each second while checks run.
    ///
    /// During a Check phase every timed value in the status split stayed fixed for six seconds
    /// although the editor kept synchronizing, so each sync must render a new status revision.
    #[test]
    fn running_check_labels_change_at_every_second_boundary() -> Result<()> {
        use crate::checks::{CheckActivity, CheckCommandActivity, CheckState};
        let command = |title: &str, state, started_at_ms, completed_at_ms| CheckCommandActivity {
            file: None,
            title: title.into(),
            selection: None,
            started_at_ms: Some(started_at_ms),
            completed_at_ms,
            state,
            output_line: None,
            progress: None,
        };
        let clock = Arc::new(ManualClock(std::sync::atomic::AtomicI64::new(0)));
        let mut owner = SessionPresentation::with_clock("session".into(), clock.clone());
        owner.initialize(vec![TimelineEntry::Status {
            id: "session:status".into(),
            created_at_ms: 0,
            status: crate::session::state_machine::SessionPhase::Idle,
            status_thoughts: false,
            agents: Vec::new(),
            checks: Some(
                CheckActivity {
                    run_id: "run".into(),
                    duration_ms: 400,
                    started_at_ms: Some(500),
                    completed_count: 1,
                    total_count: 2,
                    command_list: vec![
                        command("Type check", CheckState::Passed, 0, Some(400)),
                        command("ESLint", CheckState::Running, 500, None),
                    ],
                }
                .into(),
            ),
        }])?;
        let document = DocumentId("check-labels".into());
        owner.open(
            document.clone(),
            ViewId("check-view".into()),
            WidthProfile::default(),
        )?;
        let mut samples = Vec::new();
        let mut revisions = Vec::new();
        for now_ms in [600, 1_100, 2_100, 3_100] {
            clock.0.store(now_ms, std::sync::atomic::Ordering::Relaxed);
            let revision = owner
                .document(&document)?
                .sections
                .document
                .document
                .revision();
            let synced = owner.sync(&document, revision)?;
            let rows = synced
                .status
                .block
                .iter()
                .flat_map(|block| block.text.wire_rows())
                .map(str::to_owned)
                .collect::<Vec<_>>();
            let heading = rows.first().cloned().unwrap_or_default();
            let running = rows
                .iter()
                .find(|row| row.contains("ESLint"))
                .cloned()
                .unwrap_or_default();
            samples.push((heading, running.trim().to_owned()));
            revisions.push(synced.status.revision);
        }
        assert_eq!(
            samples,
            [
                (
                    "Working · 0s · 1/2 checks finished".to_owned(),
                    "└ ⠋ ESLint · 0s".to_owned()
                ),
                (
                    "Working · 1s · 1/2 checks finished".to_owned(),
                    "└ ⠋ ESLint · 0s".to_owned()
                ),
                (
                    "Working · 2s · 1/2 checks finished".to_owned(),
                    "└ ⠋ ESLint · 1s".to_owned()
                ),
                (
                    "Working · 3s · 1/2 checks finished".to_owned(),
                    "└ ⠋ ESLint · 2s".to_owned()
                ),
            ]
        );
        assert!(
            revisions.windows(2).all(|pair| pair[0] < pair[1]),
            "a changed label kept its status revision: {revisions:?}"
        );
        Ok(())
    }

    /// Use the verification run's clock for the Working heading during the Checking phase.
    #[test]
    fn checking_status_timer_advances_with_its_run() -> Result<()> {
        use crate::session::state_machine::{SessionPhase, WorkflowActivity};
        let clock = Arc::new(ManualClock(std::sync::atomic::AtomicI64::new(0)));
        let mut owner = SessionPresentation::with_clock("session".into(), clock.clone());
        owner.initialize(vec![TimelineEntry::Status {
            id: "session:status".into(),
            created_at_ms: 0,
            status: SessionPhase::Working {
                duration_ms: 0,
                started_at_ms: None,
                activity: WorkflowActivity::Checking,
                reasoning_summary: None,
                running_tool: None,
                execution: None,
            },
            status_thoughts: false,
            agents: Vec::new(),
            checks: None,
        }])?;
        let document = DocumentId("checking-clock".into());
        owner.open(
            document.clone(),
            ViewId("checking-clock-view".into()),
            WidthProfile::default(),
        )?;
        let run: crate::checks::CheckRun = serde_json::from_value(serde_json::json!({
            "id":"run", "owner":{"kind":"session","session_id":"session"},
            "revision":0, "shell":"system", "executable":null, "workspace":".",
            "environment_digest":"fixture", "started_at_ms":1_000, "completed_at_ms":null,
            "state":"running", "progress":crate::plan::execution::SemanticProgress::default(),
            "workspace_identity":null, "workspace_digest":{}, "commands":[]
        }))?;
        clock.0.store(1_000, std::sync::atomic::Ordering::Relaxed);
        owner.update_checks(
            &run,
            crate::checks::CheckActivity::from_run(&run).map(Into::into),
        )?;
        let mut headings = Vec::new();
        for now_ms in [1_000, 2_000, 4_500] {
            clock.0.store(now_ms, std::sync::atomic::Ordering::Relaxed);
            let revision = owner
                .document(&document)?
                .sections
                .document
                .document
                .revision();
            let synced = owner.sync(&document, revision)?;
            headings.push(
                synced
                    .status
                    .block
                    .first()
                    .and_then(|block| block.text.wire_rows().first().map(|row| (*row).to_owned()))
                    .unwrap_or_default(),
            );
        }
        assert!(
            headings == ["Working · 0s", "Working · 1s", "Working · 3s"],
            "the Working heading did not follow the check run: {headings:?}"
        );
        Ok(())
    }

    /// Enter Check with one change of the status height.
    ///
    /// Keep the Working heading during the hand-off and publish the check count and command
    /// rows together once the run starts.
    #[test]
    fn entering_check_changes_the_status_height_once() -> Result<()> {
        use crate::session::state_machine::{SessionPhase, WorkflowActivity};
        let clock = Arc::new(ManualClock(std::sync::atomic::AtomicI64::new(1_000)));
        let mut owner = SessionPresentation::with_clock("session".into(), clock.clone());
        owner.initialize(vec![TimelineEntry::Status {
            id: "session:status".into(),
            created_at_ms: 0,
            status: SessionPhase::Working {
                duration_ms: 0,
                started_at_ms: None,
                activity: WorkflowActivity::ChecksStarting,
                reasoning_summary: None,
                running_tool: None,
                execution: None,
            },
            status_thoughts: false,
            agents: Vec::new(),
            checks: None,
        }])?;
        let document = DocumentId("entering-check".into());
        owner.open(
            document.clone(),
            ViewId("entering-check-view".into()),
            WidthProfile::default(),
        )?;
        let status_rows = |owner: &mut SessionPresentation| -> Result<Vec<String>> {
            let revision = owner
                .document(&document)?
                .sections
                .document
                .document
                .revision();
            let synced = owner.sync(&document, revision)?;
            Ok(synced
                .status
                .block
                .iter()
                .flat_map(|block| block.text.wire_rows())
                .map(str::to_owned)
                .collect())
        };
        let pending = status_rows(&mut owner)?;
        assert_eq!(
            pending,
            ["Working · 0s"],
            "the pending run changed the status heading"
        );
        let command = |id: &str| {
            serde_json::json!({"id":id, "command":id, "state":"pending", "selected":true,
                "started_at_ms":null, "completed_at_ms":null, "exit_code":null, "error":null,
                "stdout":"unused", "stderr":"unused", "output":"unused", "output_bytes":0,
                "preview":""})
        };
        let run: crate::checks::CheckRun = serde_json::from_value(serde_json::json!({
            "id":"run", "owner":{"kind":"session","session_id":"session"},
            "revision":0, "shell":"system", "executable":null, "workspace":".",
            "environment_digest":"fixture", "started_at_ms":1_000, "completed_at_ms":null,
            "state":"running", "progress":crate::plan::execution::SemanticProgress::default(),
            "workspace_identity":null, "workspace_digest":{},
            "commands":[command("typecheck"), command("lint")]
        }))?;
        owner.update_checks(
            &run,
            crate::checks::CheckActivity::from_run(&run).map(Into::into),
        )?;
        let checking = status_rows(&mut owner)?;
        assert!(
            checking[0] == "Working · 0s · 0/2 checks finished" && checking.len() == 3,
            "the run's first record did not publish its count with its rows: {checking:?}"
        );
        Ok(())
    }

    fn interaction_entry(identity: &str) -> TimelineEntry {
        let mut interaction = Exchange {
            finalization_error: None,
            collection: None,
            cancellation_requested: false,
            stop_unrecorded_provider_work: false,
            check_owner: None,
            input_message_id: None,
            provider_retry: None,
            agent_id: "primary".into(),
            id: identity.into(),
            session_id: "session".into(),
            ordinal: 1,
            prompt: format!("Prompt {identity}"),
            opening: crate::exchange::ExchangeOpening::user_text(format!("Prompt {identity}")),
            opening_access_label: None,

            approval_mode: None,

            phase: crate::exchange::ExchangePhase::Running,
            checkpoint_before: None,
            checkpoint_after: None,
            attributed_diff_text: None,
            checkpoint_diff_text: None,
            attributed_matches_checkpoint: false,
            provider_checkpoint_id: None,
            approval_resolution: Vec::new(),
            tool_timeout: Vec::new(),
            host_file_changes: Vec::new(),
            check_setup: None,
            turn: Vec::new(),
            turn_by_invocation: Default::default(),
            created_at_ms: 0,
            entry: Default::default(),
            tool_counter: Default::default(),
            content_index: Default::default(),
            node_list: Default::default(),
            metrics: crate::exchange::ExchangeMetrics::default(),
            comment: Vec::new(),
            checklist: None,
            closed_input_consumption: Vec::new(),

            question: crate::exchange::ExchangeQuestion::None,
            clock: crate::exchange::ExchangeClock::Paused { elapsed_ms: 1 },
        };
        let address = crate::turn::test_support::address(&interaction, identity);
        interaction.start_turn(address.clone(), 0).unwrap();
        let event = crate::turn::test_support::reasoning(
            &address,
            "thought",
            forge_provider_api::ReasoningKind::Full,
            "Completed thought\nwith details",
        );
        interaction.observe_event(&event, 0).unwrap();
        crate::turn::test_support::tool(
            &mut interaction,
            &address,
            "tool",
            forge_provider_api::ItemStart::CommandExecution(forge_provider_api::ToolDescriptor {
                semantics: Default::default(),
                title: "Read output".into(),
                name: "read".into(),
                arguments: forge_provider_api::InspectableArguments::new(serde_json::json!({})),
            }),
            crate::turn::test_support::tool_updates(
                &(forge_provider_api::ItemStart::CommandExecution(
                    forge_provider_api::ToolDescriptor {
                        semantics: Default::default(),
                        title: "Read output".into(),
                        name: "read".into(),
                        arguments: forge_provider_api::InspectableArguments::new(
                            serde_json::json!({}),
                        ),
                    },
                )),
                crate::provider::ToolStatus::Succeeded,
                Some("first\nsecond\nthird\nfourth\nfifth\nsixth".into()),
                Default::default(),
            ),
            1,
        )
        .unwrap();
        let event = crate::turn::test_support::completed_event(
            &(address),
            crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            1,
        );
        interaction.observe_event(&event, 1).unwrap();
        interaction
            .finish(crate::exchange::ExchangeOutcome::Complete, 1)
            .unwrap();
        TimelineEntry::Exchange {
            id: identity.into(),

            created_at_ms: 0,

            agent_by_id: HashMap::new(),
            exchange: (interaction).into(),
        }
    }

    /// `Enter` on a spawn row opens its child even when the transcript changed after the editor
    /// captured the row. While children run, their events revise the transcript several times a
    /// second, so the captured revision is usually older than the current one; the input was then
    /// refused as "transcript input revision changed" and nothing opened.
    #[test]
    fn spawn_row_opens_its_child_after_the_transcript_changes() -> Result<()> {
        let mut entry = interaction_entry("parent");
        let TimelineEntry::Exchange { exchange, .. } = &mut entry else {
            unreachable!()
        };
        let delegation = crate::agent::Delegation {
            id: "delegation".into(),
            parent_exchange_id: "parent".into(),
            parent_turn_id: None,
            child_agent_id: "child-agent".into(),
            child_exchange_id: "child-exchange".into(),
            task: "Inspect the parser".into(),
            created_at_ms: 0,
        };
        // Children run while their parent waits for them, so the parent's thought stays open.
        exchange.phase = crate::exchange::ExchangePhase::Running;
        exchange
            .node_list
            .push(crate::exchange::ExchangeNode::AgentReference { agent: delegation });
        let document = DocumentId("timeline:spawn".into());
        let view = ViewId("timeline:spawn:view".into());
        let mut owner = SessionPresentation::new("session".into());
        owner.initialize(vec![entry])?;
        owner.open(document.clone(), view.clone(), WidthProfile::default())?;
        let captured = owner.snapshot(&document)?;
        let spawn = captured
            .block
            .iter()
            .find(|block| block.text.wire_rows()[0].starts_with("◇ Spawned"))
            .context("spawn row is missing")?;
        let target = spawn
            .metadata
            .target
            .first()
            .map(|target| target.id.clone())
            .context("spawn row has no action target")?;
        let TimelineEntry::Exchange {
            exchange: later, ..
        } = interaction_entry("later")
        else {
            unreachable!()
        };
        owner.update_live(Some(*later), SessionPhase::Idle, false)?;
        let current = owner.snapshot(&document)?;
        assert!(current.revision > captured.revision);
        let action = owner.action(DocumentInput {
            document: document.clone(),
            revision: captured.revision,
            view,
            sequence: InputSequence(1),
            action: "activate".into(),
            block: spawn.id.clone(),
            position: forge_buffer::block::TextPosition { row: 0, column: 0 },
            target: Some(target),
        })?;
        assert!(
            matches!(&action, TranscriptAction::Agent { run_id } if run_id == "child-agent"),
            "{action:?}"
        );
        Ok(())
    }

    /// Keep a failed queue entry actionable after the transcript adopts its text.
    #[test]
    fn unresolved_input_keeps_a_status_notice_without_repeating_its_text() -> Result<()> {
        let prompt = "Prompt awaiting delivery evidence";
        let exchange: Exchange = serde_json::from_value(serde_json::json!({
            "id": "exchange", "session_id": "session", "agent_id": "primary", "ordinal": 1,
            "prompt": prompt, "state": "failed", "created_at_ms": 0, "input_message_id": "failed",
            "attributed_matches_checkpoint": false, "node_list": []
        }))?;
        let mut owner = SessionPresentation::new("session".into());
        owner.initialize(vec![TimelineEntry::Exchange {
            id: exchange.id.clone(),
            created_at_ms: 0,
            agent_by_id: HashMap::new(),
            exchange: exchange.into(),
        }])?;
        let document = DocumentId("timeline:unresolved-input".into());
        owner.open(
            document.clone(),
            ViewId("timeline:unresolved-input:view".into()),
            WidthProfile::default(),
        )?;
        set_staging(
            &mut owner,
            &document,
            vec![StagedInput::Message {
                id: "failed".into(),
                content: StagedContent::Message,
                text: prompt.into(),
                failed: true,
                failure_notice: None,
            }],
            Vec::new(),
            None,
            &Default::default(),
        )?;
        let status =
            serde_json::to_string(&owner.open.as_ref().context("open")?.status.snapshot())?;
        assert!(status.contains("Queued follow-up inputs"), "{status}");
        assert!(status.contains("Input needs recovery"), "{status}");
        assert!(!status.contains(prompt), "{status}");
        Ok(())
    }

    /// The status section shows each steering message once, from staging through acknowledgement,
    /// without Lua staging, until consumption moves it into the transcript.
    #[test]
    fn steering_keeps_one_visible_copy_through_consumption() -> Result<()> {
        let steer = "keep it short";
        let initial_exchange = || -> Result<_> {
            let mut exchange: Exchange = serde_json::from_value(serde_json::json!({
                "id":"steered", "session_id":"session", "agent_id":"primary", "ordinal":1,
                "prompt":"Summarize", "state":"running", "created_at_ms":0,
                "attributed_matches_checkpoint":false, "node_list":[]
            }))?;
            exchange.resume(0)?;
            let address = crate::turn::test_support::address(&exchange, "turn");
            exchange.start_turn(address.clone(), 0)?;
            Ok((exchange, address))
        };
        let (mut exchange, address) = initial_exchange()?;
        let (retained, _) = initial_exchange()?;
        let mut owner = SessionPresentation::new("session".into());
        owner.initialize(vec![
            TimelineEntry::Exchange {
                id: exchange.id.clone(),
                created_at_ms: 0,
                agent_by_id: HashMap::new(),
                exchange: Box::new(retained),
            },
            TimelineEntry::Status {
                id: "session:status".into(),
                created_at_ms: 0,
                status: SessionPhase::Idle,
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            },
        ])?;
        let document = DocumentId("timeline:steering".into());
        owner.open(
            document.clone(),
            ViewId("timeline:steering:view".into()),
            WidthProfile::default(),
        )?;
        let text = |snapshot: BufferSnapshot| {
            snapshot
                .block
                .iter()
                .flat_map(|block| block.text.wire_rows())
                .collect::<Vec<_>>()
                .join("\n")
        };
        let visible = |owner: &SessionPresentation| -> Result<(usize, usize)> {
            let status = text(owner.open.as_ref().context("open")?.status.snapshot());
            let transcript = text(owner.snapshot(&document)?);
            Ok((
                status.matches(steer).count(),
                transcript.matches(steer).count(),
            ))
        };
        let staged = || {
            vec![StagedInput::Message {
                id: "steer".into(),
                content: StagedContent::Message,
                text: steer.into(),
                failed: false,
                failure_notice: None,
            }]
        };

        set_staging(
            &mut owner,
            &document,
            Vec::new(),
            staged(),
            None,
            &Default::default(),
        )?;
        assert_eq!(visible(&owner)?, (1, 0));
        let clean_revision = owner.snapshot(&document)?.revision;
        let retained = owner
            .timeline
            .projected_exchange(0, &exchange.id)
            .unwrap()
            .id
            .as_ptr();
        let submission = forge_provider_api::SubmissionId::try_from("steer-submission".to_owned())?;
        let prepared = exchange.prepare_accepted_input(
            &address.scope,
            "steer".into(),
            submission.clone(),
            crate::exchange::InputIntent::user_text(steer.into()),
            steer.into(),
            crate::provider::session_execution::AcceptedInputDelivery::Steering,
            1,
        )?;
        let placement = exchange
            .accepted_input_source_edit(&prepared)
            .context("tail input placement")?
            .committed();
        exchange.apply_prepared_input(prepared);
        let patch = owner
            .publish_root_input_acceptance(
                &exchange,
                "steer",
                &address.scope,
                &placement,
                &SessionPhase::Idle,
                false,
            )?
            .context("compatible tail acknowledgement")?;
        let [TimelineOperation::Replace { entry, .. }] = patch.operation.as_slice() else {
            anyhow::bail!("expected one input replacement");
        };
        assert!(
            entry
                .accepted_input
                .as_ref()
                .is_some_and(|input| input.awaiting_consumption)
        );
        assert!(serde_json::to_value(entry)?.get("accepted_input").is_none());
        assert_eq!(owner.snapshot(&document)?.revision, clean_revision);
        assert_eq!(
            owner
                .timeline
                .projected_exchange(0, &exchange.id)
                .unwrap()
                .id
                .as_ptr(),
            retained
        );
        assert!(
            owner
                .publish_root_input_acceptance(
                    &exchange,
                    "steer",
                    &address.scope,
                    &placement,
                    &SessionPhase::Idle,
                    false,
                )?
                .is_none()
        );
        assert_eq!(
            visible(&owner)?,
            (1, 0),
            "acknowledgement duplicated or dropped"
        );
        set_staging(
            &mut owner,
            &document,
            Vec::new(),
            Vec::new(),
            None,
            &Default::default(),
        )?;
        assert_eq!(
            visible(&owner)?,
            (1, 0),
            "durable waiting needed Lua staging"
        );
        let status = text(owner.open.as_ref().context("open")?.status.snapshot());
        assert!(status.contains("Steering active turn"), "{status}");

        // A presentation opened while the steer waits lists it with no editor staging.
        owner.close(&document)?;
        let reopened = DocumentId("timeline:steering:reopened".into());
        let opened = owner.open(
            reopened.clone(),
            ViewId("timeline:steering:reopened:view".into()),
            WidthProfile::default(),
        )?;
        assert_eq!(
            serde_json::to_string(&opened.status)?
                .matches(steer)
                .count(),
            1
        );
        let document = reopened;

        let crate::provider::HarnessEvent::Native { scope, event, .. } =
            crate::turn::test_support::item_event(
                &address,
                "echo",
                forge_provider_api::ItemEvent::Started(forge_provider_api::ItemStart::UserMessage(
                    forge_provider_api::UserMessageStart {
                        text: steer.into(),
                        submission_id: Some(submission),
                    },
                )),
            )
        else {
            unreachable!("native user fixture");
        };
        let observed = exchange.observe_provider_evidence(&scope, &event, 2, Vec::new())?;
        let patch = owner
            .update_root_native_input(
                &exchange,
                &observed.message.context("native user item")?,
                &observed.native_input.context("consumption edit")?,
                &SessionPhase::Idle,
                false,
            )?
            .context("compatible native consumption")?;
        let [TimelineOperation::Replace { entry, .. }] = patch.operation.as_slice() else {
            anyhow::bail!("expected one consumption replacement");
        };
        let consumed = entry
            .consumed_inputs
            .as_ref()
            .context("consumed staging row")?;
        assert_eq!(consumed.ids, ["steer"]);
        assert!(consumed.transcript_changed);
        assert!(
            serde_json::to_value(entry)?
                .get("consumed_inputs")
                .is_none()
        );
        let status = text(owner.open.as_ref().context("open")?.status.snapshot());
        let transcript = text(owner.snapshot(&document)?);
        assert_eq!(status.matches(steer).count(), 0, "{status}");
        assert_eq!(transcript.matches(steer).count(), 1, "{transcript}");
        Ok(())
    }

    #[test]
    fn consumed_tail_acknowledgement_reprojects_the_retained_root() -> Result<()> {
        let mut exchange = crate::storage::test::running_exchange("tail-input");
        let address = crate::turn::test_support::address(&exchange, "next");
        let mut owner = SessionPresentation::new(exchange.session_id.clone());
        owner.initialize(vec![
            TimelineEntry::Exchange {
                id: exchange.id.clone(),
                created_at_ms: exchange.created_at_ms,
                agent_by_id: HashMap::new(),
                exchange: Box::new(crate::storage::test::running_exchange("tail-input")),
            },
            TimelineEntry::Status {
                id: format!("{}:status", exchange.session_id),
                created_at_ms: 0,
                status: SessionPhase::Idle,
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            },
        ])?;
        let document = DocumentId("tail-input-document".into());
        owner.open(
            document.clone(),
            ViewId("tail-input-view".into()),
            WidthProfile::default(),
        )?;
        let text = "a freshly dispatched prompt";
        let prepared = exchange.prepare_accepted_input(
            &address.scope,
            "prompt".into(),
            forge_provider_api::SubmissionId::try_from("prompt-receipt".to_owned())?,
            crate::exchange::InputIntent::user_text(text.into()),
            text.into(),
            crate::provider::session_execution::AcceptedInputDelivery::TurnPrompt,
            32,
        )?;
        let placement = exchange
            .accepted_input_source_edit(&prepared)
            .context("tail input placement")?
            .committed();
        let prompt = exchange.apply_prepared_input(prepared);
        assert!(prompt.consumption.is_consumed());
        let prompt_id = prompt.id.clone();
        owner
            .publish_root_input_acceptance(
                &exchange,
                &prompt_id,
                &address.scope,
                &placement,
                &SessionPhase::Idle,
                false,
            )?
            .context("compatible dispatched acknowledgement")?;
        let snapshot = serde_json::to_string(&owner.snapshot(&document)?)?;
        assert_eq!(snapshot.matches(text).count(), 1);
        Ok(())
    }

    #[test]
    fn staging_is_retained_through_unrelated_transcript_patches_and_rewrapped_on_resize()
    -> Result<()> {
        use super::super::status::STAGING_BLOCK;
        use forge_buffer::{identity::BlockId, text::BufferText};

        let mut owner = SessionPresentation::new("session".into());
        let document = DocumentId("timeline:retained-staging".into());
        let view = ViewId("view:retained-staging".into());
        owner.open(document.clone(), view.clone(), WidthProfile::default())?;
        set_staging(
            &mut owner,
            &document,
            vec![StagedInput::Text("queued text".into())],
            Vec::new(),
            None,
            &Default::default(),
        )?;
        let staging_id = BlockId(STAGING_BLOCK.into());
        let open = owner.open.as_mut().context("open")?;
        let mut retained = open
            .status
            .snapshot()
            .block
            .into_iter()
            .find(|block| block.id == staging_id)
            .context("staging")?;
        retained.metadata = Default::default();
        retained.text = BufferText::from_rows(["already rendered"])?;
        open.status.set_staging(Some(retained))?;

        let exchange = crate::storage::test::running_exchange("unrelated");
        let status = SessionPhase::resolve_status(None, None, Some(&exchange));
        owner.update_live(Some(exchange), status, false)?;
        let open = owner.open.as_ref().context("open")?;
        let snapshot = open.status.snapshot();
        assert!(
            snapshot.block.iter().any(
                |block| block.id == staging_id && block.text.row(0) == Some("already rendered")
            )
        );
        assert!(
            snapshot
                .block
                .iter()
                .any(|block| block.id.0.ends_with(":staging-gap"))
        );

        let width = WidthProfile {
            columns: 50,
            ..WidthProfile::default()
        };
        let resized = owner.open(document, view, width)?;
        let staging = resized
            .status
            .block
            .iter()
            .find(|block| block.id == staging_id)
            .context("staging after width change")?;
        assert!(
            staging
                .text
                .wire_rows()
                .iter()
                .any(|row| row.contains("queued text"))
        );
        Ok(())
    }

    /// Mark a paused queue in its heading with the key that resumes it.
    ///
    /// An interrupt pauses delivery and leaves follow-ups looking like ordinary queued rows, so
    /// nothing told the user the queue would not run or how to resume it.
    #[test]
    fn paused_queue_heading_names_the_resume_hint() -> Result<()> {
        let mut owner = SessionPresentation::new("session".into());
        let document = DocumentId("paused-staging".into());
        owner.open(
            document.clone(),
            ViewId("paused-view".into()),
            WidthProfile::default(),
        )?;
        let queued = || -> Result<Vec<StagedInput>> {
            Ok(vec![serde_json::from_value(serde_json::json!({
                "id":"queued", "text":"Follow-up", "failed":false, "content":{"kind":"message"},
            }))?])
        };
        let status = |owner: &SessionPresentation| -> Result<String> {
            Ok(owner
                .open
                .as_ref()
                .context("open")?
                .status
                .snapshot()
                .block
                .iter()
                .flat_map(|block| block.text.wire_rows())
                .collect::<Vec<_>>()
                .join(
                    "
",
                ))
        };
        set_staging(
            &mut owner,
            &document,
            queued()?,
            Vec::new(),
            Some("<M-r> resume".into()),
            &Default::default(),
        )?;
        let paused = status(&owner)?;
        assert!(
            paused.contains("Queued follow-up inputs · paused · <M-r> resume"),
            "{paused}"
        );
        set_staging(
            &mut owner,
            &document,
            queued()?,
            Vec::new(),
            None,
            &Default::default(),
        )?;
        let running = status(&owner)?;
        assert!(running.contains("Queued follow-up inputs"), "{running}");
        assert!(!running.contains("paused"), "{running}");
        Ok(())
    }

    /// A queue row that handed over to its turn stays hidden when a Stop removes that turn.
    ///
    /// The editor keeps a claimed follow-up staged until the provider accepts it, and the row is
    /// hidden while the turn's exchange shows the prompt. A Stop that returned the prompt to the
    /// composer removed the exchange, and the staging sent before the Stop then listed the
    /// follow-up in the paused queue until the editor's next staging arrived.
    #[test]
    fn staged_entry_stays_hidden_when_a_stop_removes_its_exchange() -> Result<()> {
        let exchange: Exchange = serde_json::from_value(serde_json::json!({
            "id": "north-turn", "session_id": "session", "agent_id": "primary", "ordinal": 1,
            "prompt": "Reply north", "state": "running", "created_at_ms": 0,
            "input_message_id": "north", "attributed_matches_checkpoint": false, "node_list": []
        }))?;
        let mut owner = SessionPresentation::new("session".into());
        owner.initialize(vec![TimelineEntry::Exchange {
            id: exchange.id.clone(),
            created_at_ms: 0,
            agent_by_id: HashMap::new(),
            exchange: exchange.into(),
        }])?;
        let document = DocumentId("timeline:retired-staging".into());
        owner.open(
            document.clone(),
            ViewId("timeline:retired-staging:view".into()),
            WidthProfile::default(),
        )?;
        let staged = |ids: &[&str]| -> Result<Vec<StagedInput>> {
            ids.iter()
                .map(|id| {
                    Ok(serde_json::from_value(serde_json::json!({
                        "id": id, "text": format!("Reply {id}"), "failed": false,
                        "content": {"kind": "message"},
                    }))?)
                })
                .collect()
        };
        let status = |owner: &SessionPresentation| -> Result<String> {
            Ok(owner
                .open
                .as_ref()
                .context("open")?
                .status
                .snapshot()
                .block
                .iter()
                .flat_map(|block| block.text.wire_rows())
                .collect::<Vec<_>>()
                .join(
                    "
",
                ))
        };
        set_staging(
            &mut owner,
            &document,
            staged(&["north", "south"])?,
            Vec::new(),
            None,
            &Default::default(),
        )?;
        let handed_over = status(&owner)?;
        assert!(handed_over.contains("Reply south"), "{handed_over}");
        assert!(!handed_over.contains("Reply north"), "{handed_over}");

        // The Stop removes the exchange before the editor has staged the queue it left.
        owner.reconcile(Vec::new())?;
        let stopped = status(&owner)?;
        assert!(stopped.contains("Reply south"), "{stopped}");
        assert!(!stopped.contains("Reply north"), "{stopped}");

        // Staging the editor sent before it heard of the Stop still lists the row.
        set_staging(
            &mut owner,
            &document,
            staged(&["north", "south"])?,
            Vec::new(),
            Some("<M-r> resume".into()),
            &Default::default(),
        )?;
        let paused = status(&owner)?;
        assert!(paused.contains("paused"), "{paused}");
        assert!(!paused.contains("Reply north"), "{paused}");

        // Once the editor stops listing the identity, a later entry that carries it is drawn.
        set_staging(
            &mut owner,
            &document,
            staged(&["south"])?,
            Vec::new(),
            None,
            &Default::default(),
        )?;
        set_staging(
            &mut owner,
            &document,
            staged(&["north", "south"])?,
            Vec::new(),
            None,
            &Default::default(),
        )?;
        let listed = status(&owner)?;
        assert!(listed.contains("Reply north"), "{listed}");
        Ok(())
    }

    #[test]
    fn question_staging_requires_category_and_preserves_failed_delivery() -> Result<()> {
        assert!(
            serde_json::from_value::<StagedInput>(serde_json::json!({
                "id":"answer", "text":"Tabs", "failed":false,
            }))
            .is_err()
        );
        assert!(
            serde_json::from_value::<StagedInput>(serde_json::json!({
                "id":"answer", "text":"Tabs", "content":{"kind":"question_response"},
            }))
            .is_err()
        );
        let mut owner = SessionPresentation::new("session".into());
        let document = DocumentId("question-staging".into());
        owner.open(
            document.clone(),
            ViewId("question-view".into()),
            WidthProfile::default(),
        )?;
        let staged: StagedInput = serde_json::from_value(serde_json::json!({
            "id":"answer", "text":"Delivery failed: Tabs", "failed":true,
            "content":{"kind":"question_response", "responses":[{
                "question_id":"layout", "revision":1, "message_id":"answer-layout", "question":"Which layout?",
                "response":{"kind":"answer", "answer":"Tabs", "required_questions_remain":false}
            }]}
        }))?;
        let questions = serde_json::from_value(serde_json::json!({
            "revision":1, "questions":[{
                "id":"layout", "exchange_id":"source", "task_id":null, "phase":null,
                "requirement":"optional", "content":{"revision":1,"header":"Layout","question":"Which layout?","options":[]},
                "previous":[], "resolution":{"kind":"pending"}, "discussion":[]
            }]
        }))?;
        set_staging(
            &mut owner,
            &document,
            Vec::new(),
            vec![staged],
            None,
            &questions,
        )?;
        let snapshot = owner.open.as_ref().context("open")?.status.snapshot();
        let text = snapshot
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n");
        assert!(text.contains("Question replies"), "{text}");
        assert!(text.contains("Delivery failed: Tabs"), "{text}");
        assert!(!text.contains("Steering active turn"), "{text}");
        assert!(snapshot.block.iter().any(|block| {
            block
                .metadata
                .decoration
                .iter()
                .any(|decoration| decoration.capture == "DiagnosticError")
        }));
        Ok(())
    }

    #[test]
    fn submission_admission_rejects_stale_tokens_and_closed_lifetimes() -> Result<()> {
        let mut owner = SessionPresentation::new("session".into());
        let document = DocumentId("transcript:admission".into());
        owner.open(
            document.clone(),
            ViewId("view:admission".into()),
            WidthProfile::default(),
        )?;
        assert!(owner.begin_submission(&document, 0, "draft").is_err());
        assert!(owner.begin_submission(&document, 1, " ").is_err());
        assert!(
            owner
                .begin_submission(&document, 1, &"\n".repeat(4096))
                .is_err()
        );
        owner.begin_submission(&document, 1, &"complete λ\n\ndraft\n".repeat(8193))?;
        assert!(
            owner
                .begin_submission(&document, 2, "duplicate pending")
                .is_err()
        );
        assert!(owner.complete_submission(&document, 2, true)?.is_none());
        assert!(owner.complete_submission(&document, 1, false)?.is_none());
        assert!(owner.begin_submission(&document, 1, "stale token").is_err());
        owner.begin_submission(&document, 2, "next draft")?;
        assert_eq!(
            owner.complete_submission(&document, 2, true)?,
            Some(serde_json::json!({"document":document,"token":2,"state":"accepted"}))
        );
        assert!(owner.complete_submission(&document, 2, true)?.is_none());
        assert_eq!(
            owner.retract_submission(&document, 2)?,
            Some(serde_json::json!({"document":document,"token":2,"state":"retracted"}))
        );
        assert!(owner.retract_submission(&document, 2)?.is_none());
        owner.begin_submission(&document, 3, "pending at close")?;
        owner.close(&document)?;
        assert!(owner.begin_submission(&document, 4, "late prompt").is_err());
        assert!(owner.complete_submission(&document, 3, true)?.is_none());
        let replacement = DocumentId("transcript:replacement".into());
        owner.open(
            replacement.clone(),
            ViewId("view:replacement".into()),
            WidthProfile::default(),
        )?;
        owner.begin_submission(&replacement, 1, "new lifetime")?;
        assert!(owner.complete_submission(&document, 3, true)?.is_none());
        assert!(owner.retract_submission(&document, 2)?.is_none());
        assert!(owner.complete_submission(&replacement, 1, true)?.is_some());
        Ok(())
    }
}
