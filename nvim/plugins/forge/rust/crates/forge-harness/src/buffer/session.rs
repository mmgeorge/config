use std::collections::{HashMap, HashSet};

use std::sync::Arc;

use crate::error::{Context, Result, ensure};
use forge_buffer::identity::{
    BlockId, DocumentId, DocumentRevision, FoldId, InputSequence, TargetId, ViewId,
};
use forge_buffer::input::DocumentInput;
use forge_buffer::patch::{BufferPatch, BufferSnapshot};
use forge_buffer::width::WidthProfile;
use forge_harness_storage::fork_lineage::ForkNotice;
use serde::{Deserialize, Serialize};

#[derive(Serialize)]
#[serde(untagged)]
pub enum PresentationReply {
    Empty {},
    Closed {
        closed: bool,
    },
    Updated {
        updated: bool,
    },
    Open(Box<PresentationOpen>),
    Sync(Box<PresentationSync<BufferPatch>>),
    Snapshot {
        #[serde(flatten)]
        snapshot: Box<BufferSnapshot>,
        #[serde(skip_serializing_if = "Option::is_none")]
        diff_view: Option<forge_diff_view::view::DiffViewOptions>,
    },
    Navigation(Box<forge_session_view::presentation::PromptNavigation>),
    Action(Box<TranscriptAction>),
    ToolOutput {
        snapshot: Box<BufferSnapshot>,
        more: bool,
        title: String,
    },
    Demand(Box<forge_session_view::output::OutputDelivery>),
    Diff {
        kind: DiffTarget,
    },
}

#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
pub enum DiffTarget {
    Diff,
}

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
    ProjectedEntry, ProjectionOptions, ProjectionSource, RenderedTail, TranscriptAction,
    project_with_options,
};
use forge_transcript::heading::HeadingDisplay;

pub mod diff_view;
mod staging;
mod streaming;

pub struct SessionPresentation {
    session_id: String,
    timeline: TimelineStream,
    retracted_exchange: Option<Box<Exchange>>,
    open: Option<OpenSession>,
    known_root_history: bool,
    /// Changes to saved history that a prepared page cannot reconcile from live entries.
    history_revision: u64,
    empty_history: Option<std::path::PathBuf>,
    fork_prefix: Option<ForkPresentationPrefix>,
    provisional_fork_lineage: Option<forge_harness_storage::fork_lineage::PreparedLineage>,
    check_runs: crate::checks::ResidentCheckRuns,
    batch_section_refresh: bool,
    pending_input: Option<staging::PendingInputRows>,
    todos: Vec<forge_provider_api::Todo>,
    steering_availability: Option<SteeringAvailability>,
    heading_display: HeadingDisplay,
    /// Supplies presentation time for settled elapsed labels and live clock anchors.
    clock: Arc<dyn crate::broker::Clock>,
}

/// Committed rows captured before provider I/O, with independent child metadata.
pub(crate) struct ForkPresentationPrefix {
    width: WidthProfile,
    heading_display: HeadingDisplay,
    page: DocumentPage,
}

/// Capture only the immutable window parameters before releasing the presentation lock.
pub(crate) struct AttachmentHistory {
    session_id: String,
    width: WidthProfile,
    heading_display: HeadingDisplay,
    known_root: bool,
    provisional_fork_lineage: Option<forge_harness_storage::fork_lineage::PreparedLineage>,
    viewport_rows: Option<usize>,
    revision: u64,
}

pub(crate) struct PreparedAttachmentHistory {
    capture: AttachmentHistory,
    page: DocumentPage,
}

impl AttachmentHistory {
    /// Read and render the captured saved rows without the resident presentation lock.
    pub(crate) fn read(self, store: &SqliteStore) -> Result<PreparedAttachmentHistory> {
        let page = if let Some(rows) = self.viewport_rows {
            let mut page = store.collapsed_document_window_with_lineage(
                &self.session_id,
                &self.width,
                self.heading_display,
                self.known_root,
                None,
                Some(rows),
                self.provisional_fork_lineage.as_ref(),
            )?;
            while let Some(before) = page.before {
                let visible_rows: usize = page
                    .entries
                    .iter()
                    .flat_map(|entry| &entry.entry.block)
                    .map(|block| block.text.row_count())
                    .sum();
                if visible_rows >= rows {
                    break;
                }
                let mut older = store.collapsed_document_window_with_lineage(
                    &self.session_id,
                    &self.width,
                    self.heading_display,
                    self.known_root,
                    Some(before),
                    Some(rows),
                    self.provisional_fork_lineage.as_ref(),
                )?;
                older.entries.append(&mut page.entries);
                page = older;
            }
            page
        } else {
            store.collapsed_document_window_with_lineage(
                &self.session_id,
                &self.width,
                self.heading_display,
                self.known_root,
                None,
                None,
                self.provisional_fork_lineage.as_ref(),
            )?
        };
        Ok(PreparedAttachmentHistory {
            capture: self,
            page,
        })
    }
}

struct SteeringAvailability {
    exchange: forge_provider_api::ExchangeId,
    candidates: Vec<crate::exchange::command::InputId>,
}

/// Rendered status rows tagged with their resident exchange.
#[derive(Serialize, serde::Deserialize)]
pub struct InlineThreadStatus {
    pub exchange_id: String,
    pub block: forge_buffer::block::BufferBlock,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub response: Option<InlineResponse>,
}

/// Current answer from the same resident exchange as the progress row.
#[derive(Serialize, serde::Deserialize)]
pub struct InlineResponse {
    pub stream_id: String,
    pub text: String,
}

struct OpenSession {
    diff: diff_view::TimelineDiffStore,
    status: super::status::StatusDocument,
    view: forge_session_view::presentation::OpenPresentation<super::projection::ActivityHeadings>,
    unsettled_exchange: Vec<String>,
    syntax_done: HashSet<TargetId>,
    /// Targets captured for analysis whose highlight has not been applied yet.
    syntax_in_flight: HashSet<TargetId>,
    /// One worker per open document, independent of the number of editor syncs.
    syntax_worker: std::sync::Weak<()>,
    excerpts: super::source_excerpt::ExcerptCache,
    syntax: HashMap<TargetId, super::syntax::MarkdownSyntax>,
    agent_scope: Option<String>,
    observed_scope: Option<crate::agent::ObservedAgent>,
    history: Option<IndexedHistory>,
    history_before: Option<forge_exchange::timeline::order::DisplayOrder>,
    history_page_rows: usize,
    saved_exchanges: HashMap<String, (String, bool)>,
    staging: staging::Staging,
    action: HashMap<TargetId, TranscriptAction>,
    check_runs: crate::checks::ResidentCheckRuns,
    status_refresh_pending: bool,
    published_status_revision: Option<DocumentRevision>,
}

use forge_session_view::history::{IndexedBodyPrefix, LivePosition};
use forge_session_view::presentation::Activation;
type IndexedHistory = forge_session_view::history::IndexedHistory<DocumentTextBody>;

type EntryPresentation =
    forge_session_view::entry::EntryPresentation<super::projection::ActivityHeadings>;

/// Elapsed milestones for opening a new transcript or reusing its existing presentation.
#[derive(Serialize)]
#[serde(untagged)]
pub enum PresentationStartupTiming {
    Created {
        entries_projected_ms: f64,
        transcript_created_ms: f64,
        sections_created_ms: f64,
        snapshot_created_ms: f64,
    },
    Reused {
        reuse_ms: f64,
    },
}

#[derive(Serialize)]
pub struct PresentationOpen {
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub can_interrupt_steering: bool,
    /// Throughput for the newest exchange on this timeline, independent of heading verbosity.
    pub exchange_speed: Option<String>,
    pub diff_view: forge_diff_view::view::DiffViewOptions,
    pub status: BufferSnapshot,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub suggestion_paths: Vec<String>,
    pub syntax_pending: bool,
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub history_pending: bool,
    pub transcript: BufferSnapshot,
    pub startup_timing: PresentationStartupTiming,
    /// Milliseconds until a pending steer becomes visible, absent during normal work.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub activity_due_in_ms: Option<u64>,
}

/// Sync handlers borrow retained patches unless the reply outlives the presentation lock.
#[derive(Serialize)]
pub struct PresentationSync<Patch> {
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub can_interrupt_steering: bool,
    /// Current exchange throughput, absent until the provider reports complete timing.
    pub exchange_speed: Option<String>,
    pub diff_view: forge_diff_view::view::DiffViewOptions,
    /// Updated status document, omitted when the client already holds the current revision.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub status: Option<BufferSnapshot>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub suggestion_paths: Vec<String>,
    pub syntax_pending: bool,
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub history_pending: bool,
    pub patch: Vec<Patch>,
    pub snapshot: Option<BufferSnapshot>,
    /// Milliseconds until a pending steer becomes visible, absent during normal work.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub activity_due_in_ms: Option<u64>,
}

impl PresentationSync<&BufferPatch> {
    pub(crate) fn into_owned(self) -> PresentationSync<BufferPatch> {
        PresentationSync {
            can_interrupt_steering: self.can_interrupt_steering,
            exchange_speed: self.exchange_speed,
            diff_view: self.diff_view,
            status: self.status,
            suggestion_paths: self.suggestion_paths,
            syntax_pending: self.syntax_pending,
            history_pending: self.history_pending,
            patch: self.patch.into_iter().cloned().collect(),
            snapshot: self.snapshot,
            activity_due_in_ms: self.activity_due_in_ms,
        }
    }
}

#[derive(Deserialize, Serialize)]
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
        generation: Box<crate::generation::TextGenerationConfig>,
        opening_exchange_id: Option<String>,
    },
    TerminateTerminal {
        id: String,
    },
    Highlight {
        document: DocumentId,
    },
    SuggestionRefresh {
        document: DocumentId,
        path: String,
        source: Option<String>,
        applied: Option<TargetId>,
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
    HistoryBefore {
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

impl OpenSession {
    fn scoped_saved_history(&self) -> Option<&IndexedHistory> {
        self.history.as_ref().filter(|_| self.agent_scope.is_none())
    }

    fn materialize_indexed_fold(
        &mut self,
        session_id: &str,
        node: &str,
        expanded: bool,
        heading_display: HeadingDisplay,
    ) -> Result<bool> {
        use forge_buffer::node::NodeKind;

        if self.agent_scope.is_some() {
            return Ok(false);
        }
        let Some(owner) = self.view.sections.entry_owner(node) else {
            return Ok(false);
        };
        let fold_kind = self.view.sections.nodes.kind(node);
        if !matches!(
            fold_kind,
            Some(NodeKind::Exchange | NodeKind::Thought | NodeKind::ToolGroup)
        ) && !(fold_kind == Some(NodeKind::Group)
            && (node.strip_suffix(":agents") == Some(owner)
                || node.strip_suffix(":questions") == Some(owner)
                || node.ends_with(":results:checks")
                || node
                    .strip_prefix(owner)
                    .is_some_and(|suffix| suffix.starts_with(":question-set:"))
                || (owner.parse::<i64>().is_ok()
                    && node.strip_prefix("notice:").is_some_and(|id| !id.contains(':')))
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
        let width = self
            .view
            .transcript
            .views
            .profile()
            .unwrap_or(&self.view.last_width);
        let Some(mut projected) = store.indexed_transcript_expansion_with_checks(
            session_id,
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
        let replaces = self.view.transcript.entry_position(&id).is_some();
        let history = self
            .history
            .as_ref()
            .context("indexed history is not open")?;
        let settling = replaces && !history.entries.contains(&id);
        let mut previous_blocks = Vec::new();
        let mut unloaded_nodes = HashSet::new();
        if replaces {
            for block in self.view.transcript.source_entry(&id)?.block {
                previous_blocks.push(block.id.clone());
                if let Some(node) = &block.metadata.node {
                    unloaded_nodes.insert(node.id.clone());
                }
                unloaded_nodes.extend(block.metadata.fold.iter().map(|fold| fold.id.clone()));
            }
        }
        let width = self
            .view
            .transcript
            .views
            .profile()
            .unwrap_or(&self.view.last_width);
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
        self.diff.overlay(self, &mut projected.entry.block, projected.action.keys())?;
        let mut retained_syntax = HashSet::new();
        for block in &mut projected.entry.block {
            let target = TargetId(format!("{}:markdown-syntax", block.id.0));
            if let Some(syntax) = projected.syntax.get(&target)
                && self.syntax.get(&target) == Some(syntax)
                && let Some(previous) = self.view.transcript.document.block(&block.id)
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
            let index = self.view.transcript.insertion_index(|existing| {
                self.view
                    .entry
                    .get(existing)
                    .and_then(|entry| entry.order)
                    .is_some_and(|order| Some(order) <= entry.order)
            });
            self.view
                .transcript
                .insert_history(index, vec![projected.entry])?;
        } else {
            self.view
                .transcript
                .replace_entries(vec![projected.entry])?;
        }
        for node in unloaded_nodes {
            if settling {
                self.view.sections.nodes.retire(&node.0);
            } else {
                self.view.sections.nodes.release_source(&node.0);
            }
        }
        if let Some(previous) = self.view.entry.insert(id.clone(), entry) {
            for target in previous.target {
                if !projected.action.contains_key(&target) {
                    self.diff.retire(&target);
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
                if let Some(mut retained) = self.view.sections.nodes.tool.remove(&call)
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
                (self.view.sections.expansion(&node) == Some(true)).then(|| {
                    let limit = self
                        .view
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
        self.excerpts.retain_suggestions(projected.suggestion);
        self.view.sections.nodes.tool.extend(projected.tool);
        let history = self
            .history
            .as_mut()
            .context("indexed history is not open")?;
        for block in previous_blocks {
            history.text_body.remove(&block);
            history.body.remove(&block.0);
        }
        if settling {
            self.view.display.retire_owner(&id);
        }
        if let Some(position) = projected.saved_exchange {
            self.saved_exchanges.insert(id.clone(), position);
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
        let width = self
            .view
            .transcript
            .views
            .profile()
            .unwrap_or(&self.view.last_width);
        let expanded = history
            .expanded
            .get(id)
            .cloned()
            .unwrap_or_else(|| self.view.sections.expanded_folds(id));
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
        let folds = self.view.sections.expanded_folds(&exchange.id);
        if !folds.is_empty() {
            let mut indexed = store.indexed_transcript_fold_aliases(exchange, &folds)?;
            for (source, call) in self.view.display.tools(&exchange.id) {
                if folds.contains(&FoldId(format!("{call}:tool")))
                    && let Some(opening) =
                        store.indexed_tool_opening(&exchange.session_id, source)?
                {
                    let call = super::identity::DisplayId::indexed(opening);
                    indexed.insert(FoldId(format!("{call}:tool")));
                }
            }
            self.view.sections.keep_expansions(&indexed);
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
        let Some(index) = self.view.transcript.entry_position(id) else {
            return Ok(false);
        };
        for block in self.view.transcript.source_entry(id)?.block {
            history.text_body.remove(&block.id);
            history.body.remove(&block.id.0);
        }
        self.view
            .transcript
            .tool_layout(vec![TranscriptChange::Remove {
                index,
                id: id.to_owned(),
            }])?;
        self.staging.retire_summary_inputs(id);
        history.entries.remove(id);
        history.expanded.remove(id);
        self.saved_exchanges.remove(id);
        self.view.sections.retire_entry(id);
        if let Some(previous) = self.view.entry.remove(id) {
            for target in previous.target.into_iter().chain(previous.syntax) {
                self.diff.retire(&target);
                self.action.remove(&target);
                self.syntax.remove(&target);
                self.syntax_done.remove(&target);
                self.syntax_in_flight.remove(&target);
            }
            for call in previous.tool {
                self.view.sections.nodes.tool.remove(&call);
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
            .view
            .transcript
            .views
            .profile()
            .unwrap_or(&self.view.last_width)
            .clone();
        let Some(mut page) =
            store.indexed_transcript_summaries_with_usage(session_id, &width, heading_display)?
        else {
            return Ok(());
        };
        exclude_live_exchanges(timeline, &mut page);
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
        self.history_before = page.before;
        history.entries.clear();
        self.saved_exchanges.clear();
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
        let width = self
            .view
            .transcript
            .views
            .profile()
            .unwrap_or(&self.view.last_width);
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
            settle_indexed_responses(&mut entries, timeline.recent_response_exchanges());
        self.history_before = None;
        for entry in entries {
            self.replace_indexed_entry(entry)?;
        }
        self.view
            .apply_projection()
            .map_err(crate::HarnessError::from)
    }

    fn is_viewing_observed_child(&self, parent_exchange_id: &str, history_key: &str) -> bool {
        self.agent_scope.as_deref() == Some(history_key)
            && self
                .observed_scope
                .as_ref()
                .is_some_and(|agent| agent.parent_scope().exchange_id.as_str() == parent_exchange_id)
    }

    fn recent_response_window(&self, timeline: &TimelineStream) -> Vec<String> {
        if self.agent_scope.is_some() {
            let Some(agent) = self.observed_scope.as_ref() else {
                return Vec::new();
            };
            let Some(latest) = agent.exchanges().last() else {
                return Vec::new();
            };
            return std::iter::once(latest.id.clone())
                .chain(
                    agent
                        .exchanges()
                        .iter()
                        .rev()
                        .skip(1)
                        .filter(|exchange| exchange.has_final_assistant())
                        .take(2)
                        .map(|exchange| exchange.id.clone()),
                )
                .collect();
        }
        let live = timeline.recent_response_exchanges();
        let Some(history) = self.history.as_ref() else {
            return live;
        };
        indexed_response_window(
            live,
            self.view.transcript.entry_ids().rev().filter_map(|id| {
                if !history.entries.contains(id) {
                    return None;
                }
                self.view
                    .entry
                    .get(id)?
                    .response_exchange
                    .map(|response| (id, response))
            }),
        )
    }

    fn refresh_staging(&mut self, timeline: &TimelineStream) -> Result<()> {
        let width = self
            .view
            .transcript
            .views
            .profile()
            .unwrap_or(&self.view.last_width);
        self.staging.refresh(timeline, width, &mut self.status)
    }

    fn tool_display(
        &self,
        entry: &str,
        exchange: &str,
        source: &crate::turn::ToolAddress,
    ) -> Option<super::identity::DisplayId> {
        self.view.display.tool(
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
            &open.view.transcript_id == document,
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
    ) -> Result<Option<TimelinePatch>> {
        let patch = self.timeline.update_tool_metadata(exchange, update)?;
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

    pub(crate) fn dispatch(&mut self, request: PresentationRequest) -> Result<PresentationReply> {
        if !matches!(
            &request,
            PresentationRequest::Sync { .. } | PresentationRequest::Close { .. }
        ) {
            self.flush_document()?;
        }
        let now_ms = self.clock.now_ms();
        match request {
            PresentationRequest::SuggestionRefresh {
                document,
                path,
                source,
                applied,
            } => {
                let open = OpenSession::document_mut(&mut self.open, &document)?;
                let buffer = source.map(Arc::<str>::from);
                for job in open.syntax.values_mut() {
                    if let Some(proposal) = &job.suggestion
                        && proposal.edit.path == path
                    {
                        job.refresh += 1;
                        job.buffer = buffer.clone();
                        job.applied = applied.as_ref() == Some(&proposal.target);
                        open.syntax_done.remove(&job.target);
                    }
                }
                Ok(PresentationReply::Empty {})
            }
            PresentationRequest::DiffInput { .. } => {
                crate::error::bail!("timeline diff controls require the asynchronous service owner")
            }
            PresentationRequest::StatusAction {
                document,
                status,
                revision,
                view,
                sequence,
                target,
            } => {
                let open = OpenSession::document_mut(&mut self.open, &document)?;
                let action = open.view.status_action(&view, sequence, || {
                    open.status.action(&status, revision, &target)
                })?;
                Ok(PresentationReply::Action(Box::new(action)))
            }
            PresentationRequest::Node { request } => {
                use super::nodes::NodeAction;
                let open = OpenSession::document_mut(&mut self.open, &request.document)?;
                if !open.view.sections.admit(
                    &request.view,
                    request.sequence,
                    &request.node,
                    request.generation,
                )? {
                    return Ok(PresentationReply::Empty {});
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
                    && open.view.sections.nodes.tool.contains_key(&call)
                    && (more || open.view.sections.expansion(&request.node) != Some(expanded))
                {
                    let limit = if more {
                        open.view
                            .sections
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
                    && (!more || open.view.sections.expansion(&request.node) != Some(false))
                    && if more
                        && (advance_suggestion(open, &request.node)?
                            || render_indexed_text(open, &request.node, true)?)
                    {
                        true
                    } else {
                        render_indexed_summary(open, &self.session_id, &request.node, more)?
                    };
                open.view.sections.set_after_source_page(
                    &mut open.view.transcript,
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
                open.view.apply_projection()?;
                Ok(PresentationReply::Empty {})
            }
            PresentationRequest::Highlight { .. } => {
                crate::error::bail!("syntax requires the asynchronous service owner")
            }
            PresentationRequest::PlanOpen { .. }
            | PresentationRequest::PlanBody { .. }
            | PresentationRequest::PlanAction { .. }
            | PresentationRequest::PlanDefinition { .. }
            | PresentationRequest::PlanSaveAnnotations { .. }
            | PresentationRequest::PlanView { .. }
            | PresentationRequest::PlanClose { .. } => {
                crate::error::bail!("plan review requires the physical storage owner")
            }
            PresentationRequest::OpenView {
                document,
                view,
                width,
            } => {
                let open = OpenSession::document_mut(&mut self.open, &document)?;
                if open.view.transcript.views.open(view.clone(), width)? {
                    reflow(
                        open,
                        &self.timeline,
                        &self.todos,
                        now_ms,
                        self.heading_display,
                    )?;
                }
                open.view.register(view);
                Ok(PresentationReply::Empty {})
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
                    open.view.transcript_id == document,
                    "transcript document lifetime changed"
                );
                if sequence <= open.view.selection_sequence {
                    return Ok(PresentationReply::Empty {});
                }
                let mut observed = None;
                match (run_id.as_deref(), exchange_id.as_deref()) {
                    (Some(key), Some(exchange)) => {
                        // The picker can select a resident child even while its
                        // parent fold is closed. Storage validates the viewer and
                        // original exchange for a saved picker destination.
                        observed = Some(
                            if let Some(agent) = self.timeline.observed_child(exchange, key) {
                                agent.clone()
                            } else {
                                let history =
                                    open.history.as_ref().context("saved history is not open")?;
                                let store = crate::storage::HistoryReader::current(&history.root)?;
                                store.observed_child(&self.session_id, key, exchange)?
                            },
                        );
                    }
                    (Some(run_id), None) => {
                        ensure!(!run_id.is_empty(), "invalid agent identity");
                        crate::error::bail!("agent history is unavailable");
                    }
                    (None, Some(_)) => {
                        crate::error::bail!("a saved child exchange requires an agent identity")
                    }
                    (None, None) if open.agent_scope.is_some() => open.restore_indexed_scope(
                        &self.session_id,
                        &self.timeline,
                        self.heading_display,
                    )?,
                    (None, None) => {}
                }
                let previous_observed = std::mem::replace(&mut open.observed_scope, observed);
                let previous = std::mem::replace(&mut open.agent_scope, run_id);
                if let Err(failure) = reflow(
                    open,
                    &self.timeline,
                    &self.todos,
                    now_ms,
                    self.heading_display,
                ) {
                    open.agent_scope = previous;
                    open.observed_scope = previous_observed;
                    return Err(failure);
                }
                open.view.selection_sequence = sequence;
                Ok(PresentationReply::Empty {})
            }
            PresentationRequest::NavigatePrompt { input, previous } => Ok(
                PresentationReply::Navigation(Box::new(self.navigate_prompt(input, previous)?)),
            ),
            PresentationRequest::ToolOpen { input, document } => {
                document.validate()?;
                let TranscriptAction::Tool { call_id } = self.action(input)? else {
                    crate::error::bail!("transcript target is not a tool output");
                };
                let open = self
                    .open
                    .as_mut()
                    .context("session presentation is not open")?;
                ensure!(
                    !open.view.output.contains_key(&document)
                        && document != open.view.transcript_id,
                    "tool document identity is already used"
                );
                let tool = open
                    .view
                    .sections
                    .nodes
                    .tool
                    .get(&call_id)
                    .context("saved tool output is unavailable")?;
                let source = tool.complete_snapshot();
                let output = OutputDocument::new(document.clone(), source)?;
                let snapshot = output.snapshot();
                open.view.output.insert(document, output);
                Ok(PresentationReply::ToolOutput {
                    snapshot: Box::new(snapshot),
                    more: true,
                    title: format!("Tool output {call_id}"),
                })
            }
            PresentationRequest::ToolDemand { document, revision } => {
                let open = self
                    .open
                    .as_mut()
                    .context("session presentation is not open")?;
                let output = open
                    .view
                    .output
                    .get_mut(&document)
                    .context("unknown tool output document")?;
                Ok(PresentationReply::Demand(Box::new(
                    output.demand(revision)?,
                )))
            }
            PresentationRequest::ToolExport { .. } => {
                crate::error::bail!("tool export requires the initialized session service")
            }
            PresentationRequest::BackgroundTerminals
            | PresentationRequest::TerminateTerminal { .. }
            | PresentationRequest::Recap { .. }
            | PresentationRequest::SessionName { .. } => {
                crate::error::bail!("provider operation requires the provider owner")
            }
            PresentationRequest::Open {
                document,
                view,
                width,
            } => Ok(PresentationReply::Open(Box::new(
                self.open(document, view, width)?,
            ))),
            PresentationRequest::Sync { document, revision } => Ok(PresentationReply::Sync(
                Box::new(self.sync(&document, revision)?.into_owned()),
            )),
            PresentationRequest::HistoryBefore { document, revision } => {
                self.refill_history(&document)?;
                Ok(PresentationReply::Sync(Box::new(
                    self.sync(&document, revision)?.into_owned(),
                )))
            }
            PresentationRequest::Snapshot { document } => {
                let snapshot = Box::new(self.snapshot(&document)?);
                let diff_view = self
                    .open
                    .as_ref()
                    .filter(|open| open.view.transcript_id == document)
                    .map(|open| open.diff.view.committed());
                Ok(PresentationReply::Snapshot {
                    snapshot,
                    diff_view,
                })
            }
            PresentationRequest::Input { input } => match self.action(input)? {
                TranscriptAction::Diff { .. }
                | TranscriptAction::CheckpointDiff { .. }
                | TranscriptAction::ProviderChanges { .. }
                | TranscriptAction::IndexedPlanPatch { .. } => Ok(PresentationReply::Diff {
                    kind: DiffTarget::Diff,
                }),
                action => Ok(PresentationReply::Action(Box::new(action))),
            },
            PresentationRequest::Close { document } => {
                self.close(&document)?;
                Ok(PresentationReply::Closed { closed: true })
            }
            PresentationRequest::Resize {
                document,
                view,
                width,
            } => {
                let open = OpenSession::document_mut(&mut self.open, &document)?;
                if open.view.transcript.views.resize(&view, width)? {
                    reflow(
                        open,
                        &self.timeline,
                        &self.todos,
                        now_ms,
                        self.heading_display,
                    )?;
                }
                Ok(PresentationReply::Updated { updated: true })
            }
            PresentationRequest::CloseView { document, view } => {
                let open = OpenSession::document_mut(&mut self.open, &document)?;
                if open.view.close_view(&view)? {
                    reflow(
                        open,
                        &self.timeline,
                        &self.todos,
                        now_ms,
                        self.heading_display,
                    )?;
                }
                Ok(PresentationReply::Closed { closed: true })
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
            known_root_history: false,
            history_revision: 0,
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
    pub(crate) fn set_todos(&mut self, todos: &[forge_provider_api::Todo]) -> Result<()> {
        if self.todos == todos {
            return Ok(());
        }
        if let Some(open) = self.open.as_mut().filter(|open| open.agent_scope.is_none()) {
            open.status.set_todos(todos)?;
        }
        self.todos = todos.to_vec();
        Ok(())
    }

    pub fn initialize(&mut self, entry: Vec<TimelineEntry>) -> Result<()> {
        self.initialize_with_status(entry, None)
    }

    pub fn initialize_with_status(
        &mut self,
        entry: Vec<TimelineEntry>,
        status: Option<crate::timeline::StatusState>,
    ) -> Result<()> {
        self.history_revision += 1;
        self.timeline.initialize_with_status(entry, status)
    }

    pub fn revision(&self) -> u64 {
        self.timeline.revision()
    }

    /// Defer rendering loaded sections to the session's visual publication boundary.
    pub(crate) fn enable_document_batching(&mut self) {
        self.batch_section_refresh = true;
        if let Some(open) = &mut self.open {
            open.view.batch_section_refresh = true;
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
            if let Some(exchange) = steering_exchange.filter(|_| !input.suspended) {
                let candidates = crate::input::interrupt_candidates(
                    Some(&exchange),
                    self.live_exchange(exchange.as_str()),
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
        let pending = staging::PendingInputRows::from_input(admitted, input, automatic_route);
        if let Some(open) = self.open.as_mut() {
            let width = open
                .view
                .transcript
                .views
                .profile()
                .unwrap_or(&open.view.last_width);
            open.staging
                .replace_pending(pending, &self.timeline, width, &mut open.status)?;
        } else {
            self.pending_input = pending;
        }
        Ok(())
    }

    /// Recheck the selected IDs against patches received since the latest queue snapshot.
    fn can_interrupt_steering(
        timeline: &TimelineStream,
        availability: Option<&SteeringAvailability>,
        open: &OpenSession,
    ) -> bool {
        open.agent_scope.is_none()
            && availability.is_some_and(|available| {
                crate::input::interrupt_available(
                    timeline.retained_exchange(available.exchange.as_str()),
                    &available.candidates,
                )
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
            .filter(|open| open.agent_scope.is_none() && open.view.failure.is_none())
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

    /// Publish a native child into the flat store without replacing the parent exchange.
    pub(crate) fn publish_observed_child(
        &mut self,
        record: &crate::agent::ObservedAgent,
        change: Option<(forge_provider_api::TurnId, crate::exchange::ExchangeChange)>,
    ) -> Result<TimelinePatch> {
        let parent_id = record.parent_scope().exchange_id.as_str();
        let history_key = record.history_key();
        let viewing_child = self
            .open
            .as_ref()
            .is_some_and(|open| open.is_viewing_observed_child(parent_id, &history_key));
        let patch = self
            .timeline
            .publish_observed_child(record, change, viewing_child)?;
        if viewing_child {
            let now_ms = self.clock.now_ms();
            if let Some(open) = self.open.as_mut()
                && open.view.failure.is_none()
            {
                if let Err(error) = reflow(
                    open,
                    &self.timeline,
                    &self.todos,
                    now_ms,
                    self.heading_display,
                ) {
                    open.view.failure = Some(format!("{error:#}"));
                    open.view.clear_pending();
                }
            }
        } else if !patch.is_empty() {
            self.project_patch(&patch);
        }
        Ok(patch)
    }

    /// Capture the resident observations for inspection and full timeline reconciliation.
    pub(crate) fn observed_children(&self) -> Vec<crate::agent::ObservedAgent> {
        self.timeline.observed_children()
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

    pub fn reconcile_with_status(
        &mut self,
        entry: Vec<TimelineEntry>,
        status: Option<crate::timeline::StatusState>,
    ) -> Result<TimelinePatch> {
        let patch = self.timeline.reconcile_with_status(entry, status)?;
        self.project_patch(&patch);
        Ok(patch)
    }

    /// Applies the current visibility preference to snapshots captured before a toggle.
    pub(crate) fn reconcile_with_status_thoughts(
        &mut self,
        store: &SqliteStore,
        entry: Vec<TimelineEntry>,
        mut next_status: Option<crate::timeline::StatusState>,
        enabled: bool,
        retired_task_notices: Vec<String>,
    ) -> Result<TimelinePatch> {
        if let Some(state) = next_status.as_mut() {
            state.status_thoughts = enabled;
        }
        let mut document_changed = self.retire_indexed_task_notices(retired_task_notices)?;
        let mut settled = HashSet::new();
        if let Some(open) = self.open.as_mut().filter(|open| {
            open.history.is_some() && open.agent_scope.is_none() && open.view.failure.is_none()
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
            .reconcile_presentation(entry, next_status, document_changed)?;
        self.project_patch_with_settlements(&patch, &settled);
        Ok(patch)
    }

    fn retire_indexed_task_notices(&mut self, retired: Vec<String>) -> Result<bool> {
        if !retired.is_empty() {
            self.history_revision += 1;
        }
        let Some(open) = self
            .open
            .as_mut()
            .filter(|open| open.agent_scope.is_none() && open.view.failure.is_none())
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
                    let store = crate::storage::HistoryReader::current(&history.root)?;
                    open.refresh_saved_history(&store, &self.session_id, &self.timeline, enabled)?;
                }
                reflow(
                    open,
                    &self.timeline,
                    &self.todos,
                    self.clock.now_ms(),
                    enabled,
                )?;
            }
            self.heading_display = enabled;
        }
        Ok(())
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
        self.history_revision += 1;
        if !store.has_exchange_summary(&self.session_id, id)? {
            self.timeline.discard_completed_exchange(id);
        }
        let changed = if let Some(open) = self
            .open
            .as_mut()
            .filter(|open| open.agent_scope.is_none() && open.view.failure.is_none())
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
        self.history_revision += 1;
        let mut changed = false;
        if let Some(open) = self.open.as_mut().filter(|open| {
            open.history.is_some() && open.agent_scope.is_none() && open.view.failure.is_none()
        }) {
            let width = open
                .view
                .transcript
                .views
                .profile()
                .unwrap_or(&open.view.last_width);
            if let Some(notice) = store.indexed_transcript_compaction(
                &self.session_id,
                thread_id,
                operation_id,
                width,
            )? {
                let id = notice.entry.id.clone();
                let reload = open.view.sections.expansion(&id) == Some(true)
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
        self.history_revision += 1;
        let mut changed = false;
        if let Some(open) = self.open.as_mut().filter(|open| {
            open.history.is_some() && open.agent_scope.is_none() && open.view.failure.is_none()
        }) {
            let width = open
                .view
                .transcript
                .views
                .profile()
                .unwrap_or(&open.view.last_width);
            let detail = forge_transcript::compaction::compaction_detail(compaction);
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
                    && open.view.sections.expansion(&id) == Some(true)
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
        if !exchange_ids.is_empty() {
            self.history_revision += 1;
        }
        let mut indexed_changed = false;
        let mut resident = Vec::new();
        store.read_snapshot(|| {
            let mut open = self
                .open
                .as_mut()
                .filter(|open| open.agent_scope.is_none() && open.view.failure.is_none());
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
        if !ids.is_empty() {
            self.history_revision += 1;
        }
        let mut changed = false;
        for id in ids {
            self.timeline.discard_completed_exchange(id);
            if let Some(open) = self
                .open
                .as_mut()
                .filter(|open| open.agent_scope.is_none() && open.view.failure.is_none())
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
        self.empty_history = None;
        self.fork_prefix = None;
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

    /// Project appended activity rows for their addressed exchange.
    pub(crate) fn append_activity_rows(
        &mut self,
        source: &Exchange,
        source_start: usize,
        root_status: Option<(&SessionPhase, bool)>,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self
            .timeline
            .append_activity_rows(source, source_start, root_status)?;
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

    /// Refresh the retry state of the addressed turn.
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
            crate::error::ensure!(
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

    /// A new or removed heading needs a splice. A further edit can refresh just that heading.
    pub(crate) fn update_reported_edits(
        &mut self,
        exchange_id: &str,
        edits: Arc<forge_exchange::change::replay::ReportedEdits>,
        plan_revision: Option<usize>,
    ) -> Result<Option<TimelinePatch>> {
        let Some(patch) =
            self.timeline
                .update_reported_edits(exchange_id, Arc::clone(&edits), plan_revision)?
        else {
            return Ok(None);
        };
        if plan_revision.is_none()
            && let Some(open) = self.open.as_mut()
            && open.agent_scope.is_none()
            && open.view.failure.is_none()
            && refresh_reported_edits(open, &patch, exchange_id, &edits)?
        {
            return Ok(Some(patch));
        }
        self.project_patch(&patch);
        Ok(Some(patch))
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

    pub(crate) fn update_exchange_context(
        &mut self,
        change: &crate::exchange::metrics::context::ContextChange,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self.timeline.update_exchange_context(change)?;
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
        self.update_exchange_compaction_with_context(
            source,
            position,
            status,
            status_thoughts,
            None,
        )
    }

    pub(crate) fn update_exchange_compaction_with_context(
        &mut self,
        source: &Exchange,
        position: usize,
        status: &SessionPhase,
        status_thoughts: bool,
        context: Option<&crate::exchange::metrics::context::ContextChange>,
    ) -> Result<Option<TimelinePatch>> {
        let patch = self.timeline.update_exchange_compaction_with_context(
            source,
            position,
            status,
            status_thoughts,
            context,
        )?;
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
        if open.history.is_some() && open.agent_scope.is_none() && open.view.failure.is_none() {
            let folds = open.view.sections.expanded_folds(id);
            open.view.sections.keep_expansions(&folds);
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
                | ExchangeState::Interrupted
                | ExchangeState::Unknown => 0,
            })
    }

    /// Include the resident exchange's tool totals alongside its working status.
    pub(crate) fn inline_thread_status(
        &self,
        width: &WidthProfile,
    ) -> Result<Option<InlineThreadStatus>> {
        width.validate()?;
        let Some(exchange) = self.unfinished_exchange() else {
            return Ok(None);
        };
        let Some(state) = self.timeline.status() else {
            return Ok(None);
        };
        let view = super::status::StatusView::from_status(state);
        let rendered = view.render_rows(
            width,
            self.clock.now_ms(),
            Some(exchange.tool_counter.into()),
        )?;
        Ok(rendered.block.map(|block| InlineThreadStatus {
            exchange_id: exchange.id.clone(),
            block,
            response: exchange.response().map(|(_, message)| InlineResponse {
                stream_id: forge_harness_storage::message::entity::stream_id(message.id()),
                text: message.text().to_owned(),
            }),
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
        self.open_projected(document, view, width, None, 0)
    }

    /// Skip lineage lookup after startup validates that this conversation has no parent.
    pub(crate) fn mark_root_history(&mut self) {
        self.known_root_history = true;
    }

    /// A newly created session has no indexed predecessors. Live entries arrive via the owner.
    pub(crate) fn stage_empty_history(&mut self, root: std::path::PathBuf) {
        self.empty_history = Some(root);
    }

    /// Capture a complete collapsed prefix through an already validated exchange.
    ///
    /// Set `keep_inherited_prefix` only when the selected turn is this session's exact
    /// durable pin. A different inherited pin requires the lineage reader.
    pub(crate) fn capture_fork_prefix(
        &self,
        boundary_exchange_id: &str,
        keep_inherited_prefix: bool,
    ) -> Option<ForkPresentationPrefix> {
        let open = self.open.as_ref().filter(|open| {
            open.agent_scope.is_none()
                && open.view.failure.is_none()
                && open.history_before.is_none()
        })?;
        let history = open.history.as_ref()?;
        let (source, closed) = open.saved_exchanges.get(boundary_exchange_id)?;
        let inherited_pin = source != &self.session_id;
        if !closed || (inherited_pin && !keep_inherited_prefix) {
            return None;
        }
        let boundary_order = open.view.entry.get(boundary_exchange_id)?.order?;
        let width = open
            .view
            .transcript
            .views
            .profile()
            .unwrap_or(&open.view.last_width);
        let mut entries = Vec::new();
        let mut saw_boundary = false;
        for id in open
            .view
            .transcript
            .entry_ids()
            .filter(|id| history.entries.contains(*id))
        {
            let Some((owner, true)) = open.saved_exchanges.get(id) else {
                continue;
            };
            let presentation = open.view.entry.get(id)?;
            let order = presentation.order?;
            if owner == &self.session_id && (inherited_pin || order > boundary_order) {
                continue;
            }
            // Expanded detail can carry local actions and loaded body pages.
            if history
                .expanded
                .get(id)
                .is_some_and(|folds| !folds.is_empty())
            {
                return None;
            }
            let source = open.view.transcript.source_entry(id).ok()?;
            let separator = format!("{id}:separator");
            let mut blocks = source.block.into_iter().cloned().collect::<Vec<_>>();
            if entries.is_empty() {
                blocks.retain(|block| block.id.0 != separator);
            } else if blocks.first().is_some_and(|block| block.id.0 != separator) {
                return None;
            }
            let text_body = blocks
                .iter()
                .filter_map(|block| {
                    history
                        .text_body
                        .get(&block.id)
                        .cloned()
                        .map(|body| (block.id.clone(), body))
                })
                .collect();
            let action = presentation
                .target
                .iter()
                .filter_map(|id| {
                    open.action
                        .get(id)
                        .cloned()
                        .map(|action| (id.clone(), action))
                })
                .collect();
            let syntax = presentation
                .syntax
                .iter()
                .filter_map(|id| {
                    open.syntax
                        .get(id)
                        .cloned()
                        .map(|syntax| (id.clone(), syntax))
                })
                .collect();
            entries.push(ProjectedEntry::fork_copy(
                TranscriptEntry {
                    id: id.to_owned(),
                    block: blocks,
                },
                Some(order),
                owner.clone(),
                action,
                syntax,
                text_body,
            ));
            saw_boundary |= id == boundary_exchange_id;
        }
        saw_boundary.then(|| ForkPresentationPrefix {
            width: width.clone(),
            heading_display: self.heading_display,
            page: DocumentPage {
                entries,
                history_root: history.root.clone(),
                before: None,
            },
        })
    }

    /// Stage a captured prefix and the child marker before its first document opens.
    pub(crate) fn stage_fork_prefix(
        &mut self,
        mut prefix: ForkPresentationPrefix,
        notice: Option<&ForkNotice>,
    ) -> Result<()> {
        if self.open.is_some() {
            return Ok(());
        }
        if let Some(notice) = notice {
            for entry in &mut prefix.page.entries {
                if let Some(order) = &mut entry.order {
                    order.1 = forge_exchange::timeline::order::DisplayKind::InheritedExchange;
                }
            }
            let marker = crate::storage::fork_notice(
                &self.session_id,
                notice,
                &prefix.width,
                !prefix.page.entries.is_empty(),
            )?;
            prefix.page.entries.push(marker);
        }
        self.fork_prefix = Some(prefix);
        Ok(())
    }

    pub(crate) fn stage_fork_lineage(
        &mut self,
        lineage: forge_harness_storage::fork_lineage::PreparedLineage,
    ) {
        self.provisional_fork_lineage = Some(lineage);
    }

    pub(crate) fn commit_fork_lineage(&mut self) {
        self.provisional_fork_lineage = None;
    }

    /// Open the local collapsed transcript when the supplied store owns indexed history.
    pub(crate) fn open_with_history(
        &mut self,
        store: &SqliteStore,
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
    ) -> Result<PresentationOpen> {
        // A separate document request can follow arbitrary committed work.
        self.empty_history = None;
        self.open_attachment(store, document, view, width)
    }

    /// Only the initial bundled reply can rely on the creation-time empty history.
    pub(crate) fn open_attachment(
        &mut self,
        store: &SqliteStore,
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
    ) -> Result<PresentationOpen> {
        self.open_attachment_window(store, document, view, width, None)
    }

    /// Attach the newest bounded saved window, preserving its older-page cursor.
    pub(crate) fn open_attachment_window(
        &mut self,
        store: &SqliteStore,
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
        viewport_rows: Option<usize>,
    ) -> Result<PresentationOpen> {
        let prepared = self
            .capture_attachment_history(&width, viewport_rows)
            .map(|capture| capture.read(store))
            .transpose()?;
        self.open_prepared_attachment(document, view, width, viewport_rows, prepared)
    }

    /// Capture a cold history read only when no cached or empty presentation can satisfy the attachment.
    pub(crate) fn capture_attachment_history(
        &self,
        width: &WidthProfile,
        viewport_rows: Option<usize>,
    ) -> Option<AttachmentHistory> {
        if self.open.is_some()
            || self.empty_history.is_some()
            || self.fork_prefix.as_ref().is_some_and(|prefix| {
                prefix.width == *width && prefix.heading_display == self.heading_display
            })
        {
            return None;
        }
        Some(AttachmentHistory {
            session_id: self.session_id.clone(),
            width: width.clone(),
            heading_display: self.heading_display,
            known_root: self.known_root_history,
            provisional_fork_lineage: self.provisional_fork_lineage.clone(),
            viewport_rows: viewport_rows.map(|rows| rows.max(3)),
            revision: self.history_revision,
        })
    }

    /// Refresh a captured page only when its saved-history boundary or display settings changed.
    pub(crate) fn recapture_attachment_history(
        &self,
        width: &WidthProfile,
        viewport_rows: Option<usize>,
        prepared: Option<&PreparedAttachmentHistory>,
    ) -> Option<AttachmentHistory> {
        self.capture_attachment_history(width, viewport_rows)
            .filter(|current| {
                prepared.is_none_or(|prepared| {
                    let capture = &prepared.capture;
                    current.session_id != capture.session_id
                        || current.width != capture.width
                        || current.heading_display != capture.heading_display
                        || current.known_root != capture.known_root
                        || current.provisional_fork_lineage != capture.provisional_fork_lineage
                        || current.viewport_rows != capture.viewport_rows
                        || current.revision != capture.revision
                })
            })
    }

    pub(crate) fn open_prepared_attachment(
        &mut self,
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
        viewport_rows: Option<usize>,
        prepared: Option<PreparedAttachmentHistory>,
    ) -> Result<PresentationOpen> {
        ensure!(
            self.recapture_attachment_history(&width, viewport_rows, prepared.as_ref())
                .is_none(),
            "saved history changed during attachment"
        );
        let page_rows = viewport_rows.map(|rows| rows.max(3));
        let indexed = if self.open.is_some() {
            None
        } else if let Some(prefix) = self.fork_prefix.take().filter(|prefix| {
            prefix.width == width && prefix.heading_display == self.heading_display
        }) {
            Some(prefix.page)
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
        self.open_projected(document, view, width, indexed, page_rows.unwrap_or(0))
    }

    fn open_projected(
        &mut self,
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
        indexed: Option<DocumentPage>,
        history_page_rows: usize,
    ) -> Result<PresentationOpen> {
        self.flush_document()?;
        let now_ms = self.clock.now_ms();
        let started = std::time::Instant::now();
        document.validate()?;
        if let Some(open) = self.open.as_mut() {
            ensure!(
                open.view.transcript_id == document,
                "session presentation is already owned by another document lifetime"
            );
            if open.view.transcript.views.open(view.clone(), width)? {
                reflow(
                    open,
                    &self.timeline,
                    &self.todos,
                    now_ms,
                    self.heading_display,
                )?;
                flush_open_document(open, &self.timeline, &self.session_id, now_ms)?;
            }
            open.view.register(view);
            let status_snapshot = open.status.snapshot();
            open.published_status_revision = Some(status_snapshot.revision);
            return Ok(PresentationOpen {
                can_interrupt_steering: Self::can_interrupt_steering(
                    &self.timeline,
                    self.steering_availability.as_ref(),
                    open,
                ),
                exchange_speed: timeline_speed(open, &self.timeline),
                diff_view: open.diff.view.committed(),
                status: status_snapshot,
                suggestion_paths: suggestion_paths(open),
                syntax_pending: syntax_pending(open, &self.timeline),
                history_pending: open.history_before.is_some() && open.agent_scope.is_none(),
                transcript: open.view.sections.document.snapshot()?,
                startup_timing: PresentationStartupTiming::Reused {
                    reuse_ms: started.elapsed().as_secs_f64() * 1000.0,
                },
                activity_due_in_ms: open.staging.due_in_ms(),
            });
        }
        let history_before = indexed.as_ref().and_then(|page| page.before);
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
        status.set_todos(&self.todos)?;
        if let Some(state) = self.timeline.status() {
            status.apply(super::status::StatusProjection::render(
                state, &width, now_ms,
            )?)?;
        }
        let mut display = super::identity::DisplayRegistry::default();
        let live = self.timeline.recent_response_exchanges();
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
            if history.is_some() && !matches!(entry, TimelineEntry::Exchange { .. }) {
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
        if let Some((id, execution)) = self.timeline.active_comparison() {
            let entry = project_with_options(
                ProjectionSource::Comparison { id, execution },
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
            projected.push(entry);
        }
        let entries_projected_ms = started.elapsed().as_secs_f64() * 1000.0;
        let mut entry = HashMap::new();
        let mut action = HashMap::new();
        let mut syntax = HashMap::new();
        let mut suggestion = HashMap::new();
        let mut tool = HashMap::new();
        let mut block = Vec::new();
        let mut staging = staging::Staging::new(&self.timeline);
        let mut saved_exchanges = HashMap::new();
        for mut projected in projected {
            if let Some(position) = projected.saved_exchange.take() {
                saved_exchanges.insert(projected.entry.id.clone(), position);
            }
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
        let transcript = TranscriptDocument::open_projected(
            document.clone(),
            self.session_id.clone(),
            self.timeline.revision(),
            block,
            view.clone(),
            width.clone(),
        )?;
        let transcript_created_ms = started.elapsed().as_secs_f64() * 1000.0;
        let mut presentation = forge_session_view::presentation::OpenPresentation::new(
            document,
            view,
            width,
            transcript,
            display,
            self.batch_section_refresh,
        )?;
        presentation.sections.nodes.tool = tool;
        presentation.entry = entry;
        let sections_created_ms = started.elapsed().as_secs_f64() * 1000.0;
        let syntax_pending = !syntax.is_empty();
        let mut open = OpenSession {
            diff: diff_view::TimelineDiffStore::default(),
            status,
            view: presentation,
            unsettled_exchange: unsettled,
            syntax_done: HashSet::new(),
            syntax_in_flight: HashSet::new(),
            syntax_worker: std::sync::Weak::new(),
            excerpts: {
                let mut cache = super::source_excerpt::ExcerptCache::default();
                cache.retain_suggestions(suggestion);
                cache
            },
            syntax,
            agent_scope: None,
            observed_scope: None,
            history,
            history_before,
            history_page_rows,
            saved_exchanges,
            staging,
            action,
            check_runs: self.check_runs.clone(),
            status_refresh_pending: false,
            published_status_revision: None,
        };
        open.staging.replace_pending(
            self.pending_input.take(),
            &self.timeline,
            &open.view.last_width,
            &mut open.status,
        )?;
        open.refresh_staging(&self.timeline)?;
        flush_open_document(&mut open, &self.timeline, &self.session_id, now_ms)?;
        let snapshot = open.view.sections.document.snapshot()?;
        let snapshot_created_ms = started.elapsed().as_secs_f64() * 1000.0;
        let status_snapshot = open.status.snapshot();
        open.published_status_revision = Some(status_snapshot.revision);
        let opened = PresentationOpen {
            can_interrupt_steering: Self::can_interrupt_steering(
                &self.timeline,
                self.steering_availability.as_ref(),
                &open,
            ),
            exchange_speed: timeline_speed(&open, &self.timeline),
            diff_view: forge_diff_view::view::DiffViewOptions::default(),
            status: status_snapshot,
            suggestion_paths: suggestion_paths(&open),
            syntax_pending,
            history_pending: open.history_before.is_some(),
            transcript: snapshot,
            startup_timing: PresentationStartupTiming::Created {
                entries_projected_ms,
                transcript_created_ms,
                sections_created_ms,
                snapshot_created_ms,
            },
            activity_due_in_ms: open.staging.due_in_ms(),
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
    ) -> Result<PresentationSync<&BufferPatch>> {
        let open = OpenSession::document_mut(&mut self.open, document)?;
        open.refresh_saved_history(
            store,
            &self.session_id,
            &self.timeline,
            self.heading_display,
        )?;
        self.sync(document, revision)
    }

    /// Prepend the next older saved window without replacing resident rows or their fold state.
    fn refill_history(&mut self, document: &DocumentId) -> Result<()> {
        let open = OpenSession::document_mut(&mut self.open, document)?;
        let Some(before) = open.history_before.filter(|_| open.agent_scope.is_none()) else {
            return Ok(());
        };
        let history = open.history.as_ref().context("saved history is not open")?;
        let store = crate::storage::HistoryReader::current(&history.root)?;
        let width = open
            .view
            .transcript
            .views
            .profile()
            .unwrap_or(&open.view.last_width)
            .clone();
        let mut page = store.collapsed_document_window_with_lineage(
            &self.session_id,
            &width,
            self.heading_display,
            self.known_root_history,
            Some(before),
            Some(open.history_page_rows),
            self.provisional_fork_lineage.as_ref(),
        )?;
        exclude_live_exchanges(&self.timeline, &mut page);
        // Recent answers may lie behind many notices or detached exchanges. As the older
        // window becomes visible, extend the expansion window using its actual saved answers.
        open.unsettled_exchange = indexed_response_window(
            open.recent_response_window(&self.timeline),
            page.entries.iter().rev().filter_map(|entry| {
                response_exchange(entry).map(|response| (entry.entry.id.as_str(), response))
            }),
        );
        for mut projected in page.entries {
            if !open.unsettled_exchange.contains(&projected.entry.id) {
                settle_responses(&mut projected);
            }
            open.replace_indexed_entry(projected)?;
        }
        open.view.apply_projection()?;
        open.history_before = page.before;
        Ok(())
    }

    /// Get the retained patch chain or a replacement transcript when its revision is missing.
    pub fn sync(
        &mut self,
        document: &DocumentId,
        revision: DocumentRevision,
    ) -> Result<PresentationSync<&BufferPatch>> {
        if let Some(failure) = &self.document(document)?.view.failure {
            return Err(super::TranscriptProjectionFailure::new(failure.clone()).into());
        }
        self.flush_document()?;
        let open = OpenSession::document_mut(&mut self.open, document)?;
        let status_revision = open.status.revision();
        let status_changed = open.published_status_revision != Some(status_revision);
        let status = if status_changed {
            open.published_status_revision = Some(status_revision);
            Some(open.status.snapshot())
        } else {
            None
        };
        let open = self.document(document)?;
        let exchange_speed = timeline_speed(open, &self.timeline);
        let (patch, snapshot) = open.view.sync(revision)?;
        let status = match status {
            Some(status) => Some(status),
            None if snapshot.is_some() => Some(open.status.snapshot()),
            None => None,
        };
        Ok(PresentationSync {
            can_interrupt_steering: Self::can_interrupt_steering(
                &self.timeline,
                self.steering_availability.as_ref(),
                open,
            ),
            exchange_speed,
            diff_view: open.diff.view.committed(),
            status,
            suggestion_paths: suggestion_paths(open),
            syntax_pending: syntax_pending(open, &self.timeline),
            history_pending: open.history_before.is_some() && open.agent_scope.is_none(),
            patch,
            snapshot,
            activity_due_in_ms: open.staging.due_in_ms(),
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
        Some((open.view.transcript_id.clone(), token))
    }

    /// Reject late results after closing or replacing a presentation, even with the same ID.
    pub(crate) fn owns_syntax(&self, token: &Arc<()>) -> bool {
        self.open
            .as_ref()
            .is_some_and(|open| open.syntax_worker.ptr_eq(&Arc::downgrade(token)))
    }

    /// Capture one syntax source while keeping asynchronous work outside the presentation lock.
    pub(crate) fn capture_syntax(
        &mut self,
        document: &DocumentId,
    ) -> Result<Option<super::syntax::TranscriptSyntax>> {
        self.flush_document()?;
        let open = OpenSession::document_mut(&mut self.open, document)?;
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
                        && open.view.sections.expansion(&target.0) == Some(true) =>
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
                        (eligible(target) && markdown_syntax_ready(job, open, &self.timeline)).then(
                            || super::syntax::TranscriptSyntax::Markdown {
                                source: job.clone(),
                                exchange: linked_diff_exchange(job, open).map(str::to_owned),
                            },
                        )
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
            .filter(|open| &open.view.transcript_id == document)
        else {
            return Ok(());
        };
        // A later delta may append prose or another fence while this one is being analyzed.
        // Accept each result only if the current message still contains that exact fence.
        if let super::syntax::TranscriptSyntax::Markdown { source: job, .. } = job
            && open.syntax.get(&job.target) == Some(job)
        {
            open.excerpts.code.extend(highlighted.code);
        }
        if let super::syntax::TranscriptSyntax::Markdown { source: job, .. } = job
            && (highlighted.suggestion.is_some()
                || !highlighted.excerpt.is_empty()
                || !highlighted.math.is_empty()
                || !highlighted.linked_diff.is_empty())
            && let Some(current) = open.syntax.get(&job.target)
            && let Some(message) = current.message.clone()
        {
            let role = current.role;
            let indent = current.indent;
            let exact = current == job;
            let mut matched = false;
            if exact
                && let (Some(proposal), Some(preview)) = (&job.suggestion, highlighted.suggestion)
            {
                open.excerpts
                    .preview_set(job.block.clone(), proposal.clone(), preview);
                matched = true;
            }
            if exact && !highlighted.linked_diff.is_empty() {
                open.excerpts
                    .linked_diff
                    .entry(job.block.clone())
                    .or_default()
                    .extend(highlighted.linked_diff);
                matched = true;
            }
            for (fence, context) in highlighted.excerpt {
                if current.linked_fence.contains(&fence) {
                    match context {
                        Ok(context) => {
                            open.excerpts.remember(&job.block, fence, context);
                            matched = true;
                        }
                        Err(error) => open.excerpts.remember_failure(&job.block, fence, error),
                    }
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
            if matched && let Some(previous) = open.view.transcript.document.block(&job.block) {
                let width = open
                    .view
                    .transcript
                    .views
                    .profile()
                    .unwrap_or(&open.view.last_width);
                let mut replacement = super::projection::reproject_message(
                    previous,
                    &message,
                    Some(role),
                    indent,
                    width,
                    &open.excerpts,
                )?;
                streaming::set_origin(&mut replacement, current.origin);
                if let Some(next) = replacement.syntax.get_mut(&job.target) {
                    next.refresh = current.refresh;
                    if !exact {
                        next.buffer = current.buffer.clone();
                        next.applied = current.applied;
                    }
                }
                let owner = open
                    .view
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
                if exact && job.suggestion.is_some() {
                    open.syntax_done.insert(job.target.clone());
                }
                open.syntax_in_flight.remove(&job.target);
                if replacement.block != *previous
                    && open.view.transcript.append(replacement.block)?.is_some()
                {
                    open.view.apply_projection()?;
                }
                return Ok(());
            }
        }
        let current_source = match job {
            super::syntax::TranscriptSyntax::Diff(job) => {
                matches!(open.action.get(&job.target), Some(TranscriptAction::Diff { text, syntax: true, .. }) if text == &job.text)
            }
            super::syntax::TranscriptSyntax::Markdown { source: job, .. } => {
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
                let Some(index) = open.view.transcript.document.block_index(&syntax.id) else {
                    break 'apply;
                };
                let current = open
                    .view
                    .transcript
                    .document
                    .blocks(open.view.transcript.document.revision(), index..index + 1)?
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
                open.view.transcript.mark_block_dirty(&syntax.id);
                edits.push(forge_buffer::sequence::SequenceEdit {
                    range: index..index + 1,
                    block: vec![replacement],
                });
            }
            if open.view.transcript.document.edit_many(edits)?.is_some() {
                open.view.apply_projection()?;
            }
        }
        open.syntax_in_flight.remove(job.target());
        match job {
            super::syntax::TranscriptSyntax::Markdown { source, .. } => {
                // A partial suggestion still needs the authored reply to reflow the next page.
                let partial = open.excerpts.has_suggestion(&source.block)
                    && open
                        .view
                        .transcript
                        .document
                        .block(&source.block)
                        .is_some_and(|block| {
                            block
                                .metadata
                                .section
                                .iter()
                                .any(|section| section.more && section.id.0 != source.block.0)
                        });
                let excerpt = open
                    .view
                    .transcript
                    .document
                    .block(&source.block)
                    .is_some_and(|block| {
                        block
                            .metadata
                            .gaps
                            .iter()
                            .any(|gap| gap.id.starts_with("excerpt:"))
                    });
                if partial || excerpt {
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
        if let Some(output) = open.view.output.get(document) {
            Ok(output.snapshot())
        } else if open.status.id() == document {
            Ok(open.status.snapshot())
        } else {
            self.document(document)?
                .view
                .sections
                .document
                .snapshot()
                .map_err(crate::HarnessError::from)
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
                .view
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

    fn validate_input(&mut self, input: &DocumentInput) -> Result<&mut OpenSession> {
        self.flush_document()?;
        input.validate()?;
        let open = self
            .open
            .as_mut()
            .context("session presentation is not open")?;
        open.view
            .validate_input(input, |target| match open.action.get(target) {
                Some(TranscriptAction::SourceLine { .. }) => Activation::SourceLine,
                Some(
                    TranscriptAction::Tool { .. }
                    | TranscriptAction::Agent { .. }
                    | TranscriptAction::AgentExchange { .. }
                    | TranscriptAction::Url { .. },
                ) => Activation::Stable,
                _ => Activation::CurrentRevision,
            })?;
        Ok(open)
    }

    fn navigate_prompt(
        &mut self,
        input: DocumentInput,
        previous: bool,
    ) -> Result<forge_session_view::presentation::PromptNavigation> {
        let open = self.validate_input(&input)?;
        open.view
            .navigate_prompt(input, previous)
            .map_err(crate::HarnessError::from)
    }
    pub fn begin_submission(
        &mut self,
        document: &DocumentId,
        token: u64,
        text: &str,
    ) -> Result<()> {
        ensure!(!text.trim().is_empty(), "prompt requires nonempty text");
        let open = OpenSession::document_mut(&mut self.open, document)?;
        open.view
            .begin_submission(token)
            .map_err(crate::HarnessError::from)
    }

    pub fn complete_submission(
        &mut self,
        document: &DocumentId,
        token: u64,
        admitted: bool,
    ) -> Result<Option<forge_session_view::presentation::SubmissionUpdate>> {
        let Some(open) = self.open.as_mut() else {
            return Ok(None);
        };
        open.view
            .complete_submission(document, token, admitted)
            .map_err(crate::HarnessError::from)
    }

    pub fn retract_submission(
        &mut self,
        document: &DocumentId,
        token: u64,
    ) -> Result<Option<forge_session_view::presentation::SubmissionUpdate>> {
        let Some(open) = self.open.as_mut() else {
            return Ok(None);
        };
        open.view
            .retract_submission(document, token)
            .map_err(crate::HarnessError::from)
    }

    pub fn close(&mut self, document: &DocumentId) -> Result<()> {
        if let Some(open) = self.open.as_mut()
            && let Some(output) = open.view.output.get_mut(document)
        {
            output.close()?;
            open.view.output.remove(document);
            return Ok(());
        }
        let open = OpenSession::document_mut(&mut self.open, document)?;
        for output in open.view.output.values_mut() {
            output.close()?;
        }
        self.open = None;
        Ok(())
    }

    pub fn close_all(&mut self) -> Result<()> {
        if let Some(open) = &self.open {
            self.close(&open.view.transcript_id.clone())?;
        }
        Ok(())
    }

    pub fn export_tool(&mut self, document: &DocumentId) -> Result<std::path::PathBuf> {
        self.open
            .as_mut()
            .context("session presentation is not open")?
            .view
            .output
            .get_mut(document)
            .context("unknown tool output document")?
            .export()
            .map_err(crate::HarnessError::from)
    }

    fn document(&self, document: &DocumentId) -> Result<&OpenSession> {
        let open = self
            .open
            .as_ref()
            .context("session presentation is not open")?;
        ensure!(
            &open.view.transcript_id == document,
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
        if !settled.is_empty()
            || patch.operation.iter().any(|operation| match operation {
                TimelineOperation::Remove { .. } => true,
                TimelineOperation::Insert { entry, .. }
                | TimelineOperation::Replace { entry, .. } => {
                    matches!(
                        entry.detail,
                        crate::timeline::stream::EntryDetail::Exchange { finished: true, .. }
                    ) || matches!(
                        self.timeline.entry(&entry.id),
                        Some(TimelineEntry::SessionEvent { .. } | TimelineEntry::Inherited { .. })
                    )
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
        if open.view.failure.is_some() {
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
            | TimelineOperation::ExchangeUsage { .. }
            | TimelineOperation::AgentSummaries { .. } => false,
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
        let applied = if open.agent_scope.is_some() {
            if patch.operation.iter().all(|operation| {
                matches!(
                    operation,
                    TimelineOperation::ToolOutput { .. }
                        | TimelineOperation::ToolOutputReplaced { .. }
                        | TimelineOperation::ToolLifecycle { .. }
                        | TimelineOperation::ClockPaused { .. }
                        | TimelineOperation::AgentWait { .. }
                        | TimelineOperation::ExchangeUsage { .. }
                        | TimelineOperation::AgentSummaries { .. }
                        | TimelineOperation::Message { .. }
                ) || matches!(
                    operation,
                    TimelineOperation::Replace {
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
                            .is_some_and(|id| open.view.sections.nodes.tool.contains_key(&id)),
                        TimelineOperation::Message { exchange_id, .. }
                        | TimelineOperation::ExchangeUsage { exchange_id, .. }
                        | TimelineOperation::ToolLifecycle { exchange_id, .. } => {
                            open.view.transcript.entry_position(exchange_id).is_some()
                        }
                        TimelineOperation::Replace { entry, .. } => {
                            entry.changed_exchange.as_deref().is_some_and(|owner| {
                                open.view.transcript.entry_position(owner).is_some()
                            })
                        }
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
                    &self.todos,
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
            open.view.failure = Some(format!("{error:#}"));
            open.view.clear_pending();
        }
    }
}

/// Identify unanalysed sources without inspecting their potentially large bodies.
fn syntax_pending(open: &OpenSession, timeline: &TimelineStream) -> bool {
    open.action.iter().any(|(target, action)| {
        matches!(action, TranscriptAction::Diff { syntax: true, .. })
            && !open.syntax_done.contains(target)
            && !open.diff.root.contains_key(target)
            && open.view.sections.expansion(&target.0) == Some(true)
    }) || open.syntax.iter().any(|(target, job)| {
        !open.syntax_done.contains(target) && markdown_syntax_ready(job, open, timeline)
    })
}

fn suggestion_paths(open: &OpenSession) -> Vec<String> {
    open.syntax
        .values()
        .filter_map(|job| job.suggestion.as_ref())
        .map(|suggestion| suggestion.edit.path.clone())
        .collect()
}

fn markdown_syntax_ready(
    job: &forge_session_view::source_excerpt::MarkdownSyntax,
    open: &OpenSession,
    timeline: &TimelineStream,
) -> bool {
    let pending = job.suggestion.is_some()
        || !job.code.is_empty()
        || !job.linked_fence.is_empty()
        || !job.linked_diff.is_empty()
        || !job.math.is_empty();
    pending
        && !linked_diff_exchange(job, open)
            .is_some_and(|exchange| timeline.owns_live_exchange(exchange))
}

fn linked_diff_exchange<'a>(
    job: &super::syntax::MarkdownSyntax,
    open: &'a OpenSession,
) -> Option<&'a str> {
    if job.linked_diff.is_empty() {
        return None;
    }
    open.view
        .transcript
        .document
        .block(&job.block)?
        .metadata
        .transcript_exchange
        .as_deref()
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
        activity_tail: projected.activity_tail.take(),
        target: projected.action.keys().cloned().collect(),
        syntax: projected.syntax.keys().cloned().collect(),
        tool: projected.tool.keys().cloned().collect(),
        activity: super::projection::ActivityHeadings {
            fork: projected.fork.take(),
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
        .map_err(crate::HarnessError::from)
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
    heading
        .metadata
        .node
        .as_mut()
        .context("saved summary heading has no node")?
        .more = more;
    for fold in &mut heading.metadata.fold {
        if fold.end.block == body.id {
            fold.end.position.row = body.text.row_count();
        }
    }
    Ok(())
}

/// Select the newest exchange before checking its metrics, so older speeds cannot leak forward.
fn timeline_speed(open: &OpenSession, timeline: &TimelineStream) -> Option<String> {
    let exchange = if open.agent_scope.is_some() {
        open.observed_scope.as_ref()?.exchanges().last()?
    } else {
        timeline.latest_root_exchange()?
    };
    super::projection::exchange_speed(exchange)
}

enum InlineOutputChange {
    Expansion(bool),
    Replacement,
}

fn render_inline_output(
    open: &mut OpenSession,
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
        .view
        .sections
        .nodes
        .tool
        .get_mut(call_id)
        .context("inline tool source is missing")?;
    let heading_id = BlockId(format!("{call_id}:tool"));
    let previous_heading = open
        .view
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
    let width = open
        .view
        .transcript
        .views
        .profile()
        .unwrap_or(&open.view.last_width);
    let output = forge_transcript::inline::InlineOutput::new(
        width,
        previous_heading,
        *call_id,
        source,
        expanded,
        limit,
    )?;
    let heading = output.heading(now_ms)?;
    let chunks = output.chunks();
    let identity = |chunk| output.identity(chunk);
    let hidden_id = BlockId(format!("{call_id}:hidden"));
    let removed_chunks = open
        .view
        .transcript
        .document
        .block_index(&hidden_id)
        .context("inline hidden anchor is missing")?
        - open
            .view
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
            .view
            .transcript
            .document
            .block(&identity(chunk))
            .context("inline body is missing")?;
        retired_target.extend(block.metadata.target.iter().map(|target| target.id.clone()));
    }
    let previous_hidden = open
        .view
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
    let body = (first_chunk..chunks)
        .map(|chunk| output.body(chunk).map_err(crate::error::HarnessError::from))
        .collect::<Result<Vec<_>>>()?;
    let hidden = output.hidden()?;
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
    let patches = match open.view.transcript.tool_layout(changes) {
        Ok(patches) => patches,
        Err(failure) => {
            let diagnostic = format!("{failure:#}");
            open.view.failure = Some(diagnostic.clone());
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
        .view
        .entry
        .get_mut(&owner)
        .context("inline entry owner is missing")?;
    entry
        .target
        .retain(|target| !retired_target.contains(target));
    entry.target.extend(target);
    let node = format!("{call_id}:tool");
    if expanded {
        open.view.sections.nodes.tool_limit.insert(node, limit);
    } else {
        open.view.sections.nodes.tool_limit.remove(&node);
    }
    let _ = patches;
    Ok(())
}

/// Advance a reply's comparison without loading the surrounding exchange or consulting the worktree.
fn advance_suggestion(open: &mut OpenSession, identity: &str) -> Result<bool> {
    let Some(id) = open.view.sections.nodes.anchor(identity).cloned() else {
        return Ok(false);
    };
    let Some(previous) = open.view.transcript.document.block(&id) else {
        return Ok(false);
    };
    let Some(section) = previous
        .metadata
        .section
        .iter()
        .find(|section| section.id.0 == identity && section.more && section.id.0 != id.0)
    else {
        return Ok(false);
    };
    if !open.excerpts.has_suggestion(&id) {
        return Ok(false);
    }
    let syntax = open
        .syntax
        .get(&TargetId(format!("{}:markdown-syntax", id.0)))
        .context("missing suggestion source")?;
    let message = syntax
        .message
        .as_deref()
        .context("missing suggestion reply")?;
    let width = open
        .view
        .transcript
        .views
        .profile()
        .unwrap_or(&open.view.last_width);
    let prior = open.excerpts.advance_suggestion(&id, section.revision)?;
    let result = super::projection::reproject_message(
        previous,
        message,
        Some(syntax.role),
        syntax.indent,
        width,
        &open.excerpts,
    )
    .and_then(|projected| install_indexed_body(open, projected, None));
    if let Err(error) = result {
        open.excerpts.restore_suggestion(&id, prior);
        return Err(error);
    }
    Ok(true)
}

fn render_indexed_text(open: &mut OpenSession, identity: &str, more: bool) -> Result<bool> {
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
        .view
        .transcript
        .document
        .block(&id)
        .context("authored body is missing")?;
    let width = open
        .view
        .transcript
        .views
        .profile()
        .unwrap_or(&open.view.last_width);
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
        if let Some(target) = forge_markdown::suggestion::SuggestionTarget::resolve(prompt, None) {
            excerpts.retain_suggestions([(block.id.clone(), Arc::new(target))]);
        }
    }
}

fn project_indexed_text(
    previous: &forge_buffer::block::BufferBlock,
    body: &DocumentTextBody,
    width: &WidthProfile,
    excerpts: &super::source_excerpt::ExcerptCache,
) -> Result<super::projection::ProjectedMessage> {
    use forge_transcript::message::MarkdownRole;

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
        block
            .metadata
            .prompt_input_id
            .clone_from(&previous.metadata.prompt_input_id);
        forge_transcript::message::replace(previous, &mut block, width)?;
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
    open: &mut OpenSession,
    session_id: &str,
    identity: &str,
    more: bool,
) -> Result<bool> {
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
        .view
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
    open: &mut OpenSession,
    identity: &str,
    mut bytes: Vec<u8>,
    page: DocumentBodyPage,
) -> Result<()> {
    let heading_id = BlockId(identity.to_owned());
    let summary_id = BlockId(format!("{identity}:summary"));
    let previous = open
        .view
        .transcript
        .document
        .block(&summary_id)
        .context("retained summary body is missing")?;
    bytes.extend_from_slice(&page.bytes);
    let text = DocumentBodyPage::visible_text(&bytes, page.next_offset.is_some())?;
    let width = open
        .view
        .transcript
        .views
        .profile()
        .unwrap_or(&open.view.last_width);
    let rendered = project_indexed_summary(previous, text, width, &open.excerpts)?;
    let mut heading = open
        .view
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
    let indent = previous
        .metadata
        .layout
        .as_ref()
        .map_or(2, |layout| layout.indent);
    super::projection::reproject_message(
        previous,
        text,
        Some(forge_transcript::message::MarkdownRole::Detail),
        indent,
        width,
        excerpts,
    )
}

fn release_indexed_summary(open: &mut OpenSession, identity: &str) -> Result<()> {
    let Some(history) = open.history.as_mut() else {
        return Ok(());
    };
    if history.body.remove(identity).is_none() {
        return Ok(());
    }
    let heading = open
        .view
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
        .view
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
    open: &mut OpenSession,
    rendered: super::projection::ProjectedMessage,
    heading: Option<forge_buffer::block::BufferBlock>,
) -> Result<()> {
    let id = &rendered.block.id;
    let previous = open
        .view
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
        .view
        .transcript
        .block_owner(id)
        .context("indexed body has no entry")?;
    let entry = open
        .view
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
    open.view.transcript.tool_layout(changes)?;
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
fn reflow_indexed_content(open: &mut OpenSession, width: &WidthProfile) -> Result<()> {
    // Rebuild from the original parent name, even after a narrower view clipped it.
    for (id, entry) in &open.view.entry {
        if let Some(notice) = &entry.activity.fork {
            let session = id.strip_prefix("fork-notice:").context("invalid fork entry")?;
            let divider = crate::storage::fork_notice(session, notice, width, false)?;
            open.view.transcript.tool_layout(divider.entry.block.into_iter()
                .map(|block| TranscriptChange::Block { block: Box::new(block) })
                .collect())?;
        }
    }
    let Some(history) = open.scoped_saved_history() else {
        return Ok(());
    };
    let mut replacement = Vec::new();
    for (id, body) in &history.text_body {
        if matches!(
            body.role,
            DocumentTextRole::Response | DocumentTextRole::Commentary
        ) && let Some(block) = open.view.transcript.document.block(id)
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
    open: &mut OpenSession,
    timeline: &TimelineStream,
    todos: &[forge_provider_api::Todo],
    now_ms: i64,
    heading_display: HeadingDisplay,
) -> Result<()> {
    if let Some(agent) = &open.observed_scope
        && let Some(key) = open.agent_scope.as_deref()
        && let Some(live) =
            timeline.observed_child(agent.parent_scope().exchange_id.as_str(), key)
    {
        open.observed_scope = Some(live.clone());
    }
    let width = open
        .view
        .transcript
        .views
        .profile()
        .unwrap_or(&open.view.last_width)
        .clone();
    if width != open.view.last_width {
        reflow_indexed_content(open, &width)?;
    }
    let observed = open.observed_scope.as_ref();
    // Keep the observation heading and frozen clock for an incomplete run.
    // That entry already renders any child exchanges beneath the heading.
    let partial = observed.filter(|agent| {
        agent.exchanges().is_empty()
            || agent.availability() == crate::agent::ObservedAgentAvailability::Unavailable
    });
    let source = match open.agent_scope.as_deref() {
        None => timeline
            .entry_list()
            .iter()
            .filter(|entry| {
                open.history.as_ref().is_none_or(|history| match entry {
                    TimelineEntry::Exchange { .. } => true,
                    _ => {
                        let id = entry.id();
                        !history.entries.contains(&id)
                            && open.view.transcript.entry_position(&id).is_some()
                    }
                })
            })
            .map(ProjectionSource::Entry)
            .collect::<Vec<_>>(),
        Some(_) if partial.is_some() => partial
            .into_iter()
            .map(ProjectionSource::ObservedAgent)
            .collect(),
        Some(_) => observed
            .into_iter()
            .flat_map(|agent| agent.exchanges().iter())
            .map(ProjectionSource::Exchange)
            .collect(),
    };
    let mut projected = Vec::new();
    let mut status = super::status::StatusProjection::Unchanged;
    let unsettled = open.recent_response_window(timeline);
    let mut blocks = Vec::new();
    if let Some(history) = open.scoped_saved_history() {
        for id in open
            .view
            .transcript
            .entry_ids()
            .filter(|id| history.entries.contains(*id))
        {
            let source = open.view.transcript.source_entry(id)?;
            let mut block = source.block.into_iter().cloned().collect::<Vec<_>>();
            if width != open.view.last_width && let Some(entry) = open.view.entry.get(id) {
                open.diff.overlay(open, &mut block, &entry.target)?;
            }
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
    if open.agent_scope.is_none()
        && !open.view.batch_section_refresh
        && let Some(state) = timeline.status()
    {
        status = super::status::StatusProjection::render(state, &width, now_ms)?;
    }
    for entry in source {
        let mut entry = project_with_options(
            entry,
            &width,
            now_ms,
            ProjectionOptions {
                excerpts: &open.excerpts,
                leading_separator: visible_entry,
                heading_display,
            },
            &open.view.sections.nodes.choice,
            &open.view.sections.nodes.tool_limit,
            &mut open.view.display,
        )?;
        if open.view.entry.contains_key(&entry.entry.id) {
            entry.require_workspace_preview()?;
        }
        open.diff.overlay(open, &mut entry.entry.block, entry.action.keys())?;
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
    if open.agent_scope.is_none()
        && let Some((id, execution)) = timeline.active_comparison()
    {
        let entry = project_with_options(
            ProjectionSource::Comparison { id, execution },
            &width,
            now_ms,
            ProjectionOptions {
                excerpts: &open.excerpts,
                leading_separator: visible_entry,
                heading_display,
            },
            &open.view.sections.nodes.choice,
            &open.view.sections.nodes.tool_limit,
            &mut open.view.display,
        )?;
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
    open.view.reflow(
        blocks,
        timeline.revision(),
        open.history.is_some() && open.agent_scope.is_none(),
    )?;
    for id in preserved {
        if let Some(previous) = open.view.entry.remove(&id) {
            for target in &previous.target {
                if let Some(value) = open.action.remove(target) {
                    action.insert(target.clone(), value);
                }
                if let Some(value) = open.syntax.remove(target) {
                    syntax.insert(target.clone(), value);
                }
            }
            for call in &previous.tool {
                if let Some(value) = open.view.sections.nodes.tool.remove(call) {
                    tool.insert(*call, value);
                }
            }
            entry.insert(id, previous);
        }
    }
    open.syntax_done.clear();
    open.syntax_in_flight.clear();
    open.view.entry = entry;
    open.action = action;
    open.syntax = syntax;
    let staging_width_changed = open.view.reflow_tools(tool, width);
    open.unsettled_exchange = unsettled;
    open.view.apply_projection()?;
    if open.view.batch_section_refresh {
        open.status_refresh_pending = true;
    } else if matches!(status, super::status::StatusProjection::Unchanged) {
        open.status.clear()?;
    } else {
        open.status.apply(status)?;
    }
    let visible_todos = if open.agent_scope.is_none() {
        todos
    } else {
        &[]
    };
    open.status.set_todos(visible_todos)?;
    if staging_width_changed {
        open.refresh_staging(timeline)?;
    }
    Ok(())
}

fn apply_projection<'operation>(
    open: &mut OpenSession,
    timeline: &TimelineStream,
    patch: &TimelinePatch,
    operations: impl Iterator<Item = &'operation TimelineOperation> + Clone,
    unsettled: Option<&[String]>,
    now_ms: i64,
    heading_display: HeadingDisplay,
) -> Result<()> {
    let width = open
        .view
        .transcript
        .views
        .profile()
        .unwrap_or(&open.view.last_width)
        .clone();
    let mut projected = Vec::new();
    let mut status = Vec::new();
    let mut retired_comparison = None;
    let mut changed = Vec::new();
    let indexed_root = open.history.is_some() && open.agent_scope.is_none();
    if let Some(unsettled) = unsettled.filter(|&unsettled| open.unsettled_exchange != unsettled) {
        for id in open
            .unsettled_exchange
            .iter()
            .filter(|id| !unsettled.contains(id))
        {
            let Some(entry) = open.view.entry.get_mut(id) else {
                continue;
            };
            for response in entry.response.drain(..) {
                if let Some(previous) = open.view.transcript.document.block(&response) {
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
            index,
            entry_id,
            exchange_id,
            turn,
            item,
            block_id,
            message_kind,
            layout_changed,
            append,
            ..
        } = operation
            && message_kind.is_assistant_prose()
            && let Some(message) = timeline.projected_message(*index, exchange_id, turn, item)
        {
            let owner = if open.agent_scope.is_some() {
                exchange_id
            } else {
                entry_id
            };
            let id = BlockId(block_id.clone());
            let stream = open
                .view
                .entry
                .get(owner)
                .and_then(|entry| entry.streams.get(&id))
                .copied();
            if message.state() == crate::turn::MessageState::Streaming {
                if !*layout_changed
                    && let Some(delta) = append
                    && let Some(change) =
                        streaming::extend(open, owner, &id, message.text(), &delta.0, &width)?
                {
                    changed.push(change);
                    continue;
                }
                if *layout_changed
                    || stream.is_some()
                    || open.view.transcript.document.block(&id).is_none()
                {
                    starts.push((owner.clone(), id, message.text()));
                }
            }
            // A final classification, source correction or new global dependency restores
            // the canonical message and retires all of its continuation blocks atomically.
            rebuild_message = stream.is_some();
        }
        if !rebuild_message
            && let TimelineOperation::Message {
                index,
                entry_id,
                exchange_id,
                turn,
                block_id,
                layout_changed: true,
                ..
            } = operation
            && let Some(exchange) = timeline.projected_exchange(*index, exchange_id)
            && let Some(changes) =
                append_first_reply(open, entry_id, exchange, turn, block_id, &width)?
        {
            changed.extend(changes);
            continue;
        }
        if let TimelineOperation::AgentSummaries { activity_changed: false, entry_id, .. } = operation
            && let Some(TimelineEntry::Exchange {
                agent_summaries, ..
            }) = timeline.entry(entry_id)
            && let Some(blocks) = super::projection::refresh_agent_summary_blocks(
                entry_id,
                agent_summaries,
                &open.view.transcript.document,
                &width,
                heading_display,
            )?
        {
            changed.extend(blocks.into_iter().map(|block| TranscriptChange::Block {
                block: Box::new(block),
            }));
            continue;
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
                .view
                .entry
                .get(owner)
                .and_then(|presentation| presentation.activity.exchange.get(&exchange.id))
                && let Some(previous) =
                    open.view
                        .transcript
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
            let retained_owner = owner.as_str() == exchange.id.as_str();
            if let Some(changes) =
                update_file_change(open, owner, exchange, call, &width, now_ms, heading_display)?
            {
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
                .view
                .entry
                .get_mut(&entry.id)
                .and_then(|presentation| presentation.activity.exchange.get_mut(&entry.id))
            && let Some(previous) =
                open.view
                    .transcript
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
            && let Some(presentation) = open.view.entry.get_mut(&entry.id)
            && let Some(heading) = presentation.activity.exchange.get_mut(&exchange.id)
            && let Some(previous) =
                open.view
                    .transcript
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
            TimelineOperation::AgentSummaries { index, entry_id, .. } => Some(reproject_exchange(
                open, timeline, *index, entry_id, entry_id,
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
                    && (rebuild_message
                        || *layout_changed
                        || open
                            .view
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
                &open.view.sections.nodes.choice,
                &open.view.sections.nodes.tool_limit,
                &mut open.view.display,
            )?;
            if open.view.entry.contains_key(&entry.entry.id) {
                entry.require_workspace_preview()?;
            }
            open.diff.overlay(open, &mut entry.entry.block, entry.action.keys())?;
            if !open.unsettled_exchange.contains(&entry.entry.id) {
                settle_responses(&mut entry);
            }
            open.excerpts
                .retain_suggestions(std::mem::take(&mut entry.suggestion));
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
                    .view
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
                        .view
                        .entry
                        .get_mut(owner)
                        .and_then(|entry| entry.message_tail.get_mut(&block_id))
                {
                    match tail.append_at(previous, &append.0, 0, &width)? {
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
                        .view
                        .entry
                        .get(owner)
                        .and_then(|entry| entry.message_tail.get(&block_id))
                    && let Some((suffix, next_tail)) =
                        tail.reparse(previous, message.text(), &append.0, &width)?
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
                if let Some(entry) = open.view.entry.get_mut(owner) {
                    if let Some(tail) = replacement.message_tail.take() {
                        entry.message_tail.insert(
                            block_id.clone(),
                            RenderedTail::capture(&replacement.block, &width, tail),
                        );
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
                let Some(source) = open.view.sections.nodes.tool.get_mut(&call_id) else {
                    continue;
                };
                source.replace_committed(output);
                if !source.group.is_empty() {
                    let node_id = format!("{call_id}:tool");
                    if open.view.sections.expansion(&node_id) == Some(true) {
                        let limit = open
                            .view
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
                let expanded = open.view.sections.expansion(&node_id) == Some(true);
                let limit = open
                    .view
                    .sections
                    .nodes
                    .tool_limit
                    .get(&node_id)
                    .copied()
                    .unwrap_or(super::tool::INITIAL_INLINE_BYTES);
                let Some(source) = open.view.sections.nodes.tool.get_mut(&call_id) else {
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
                    .view
                    .transcript
                    .document
                    .block(&block_id)
                    .context("streamed tool block is missing")?;
                let output = forge_transcript::inline::InlineOutput::new(
                    &width, previous, call_id, source, expanded, limit,
                )?;
                let owner = if open.agent_scope.is_some() {
                    exchange_id
                } else {
                    entry_id
                };
                let chunks = output.chunks();
                if let Some(heading) = output.paging_change()? {
                    changed.push(TranscriptChange::Block {
                        block: heading.into(),
                    });
                }
                let mut block = Vec::new();
                for chunk in first_chunk..chunks {
                    let mut replacement = output.body(chunk)?;
                    if let Some(layout) = &mut replacement.metadata.layout {
                        layout.source_indent = 0;
                    }
                    super::layout::materialize(&mut replacement)?;
                    let previous = open.view.transcript.document.block(&replacement.id);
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
                        if let Some(entry) = open.view.entry.get_mut(owner)
                            && new_target
                        {
                            entry.target.insert(target.id.clone());
                        }
                    }
                    block.push(replacement);
                }
                let hidden_id = forge_buffer::identity::BlockId(format!("{call_id}:hidden"));
                let mut hidden = output.hidden()?;
                if let Some(layout) = &mut hidden.metadata.layout {
                    layout.source_indent = 0;
                }
                super::layout::materialize(&mut hidden)?;
                let previous_hidden = open
                    .view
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
                    if let Some(entry) = open.view.entry.get_mut(owner)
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
                            output.identity(first_chunk)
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
            | TimelineOperation::AgentSummaries { .. }
            | TimelineOperation::ToolLifecycle { .. } => {
                unreachable!("entry changes were projected above")
            }
            TimelineOperation::Remove { index, id } => {
                changed.push(TranscriptChange::Remove {
                    index: *index,
                    id: id.clone(),
                });
            }
        }
    }
    if patch.status.is_some() && open.agent_scope.is_none() {
        if open.view.batch_section_refresh {
            open.status_refresh_pending = true;
        } else if let Some(state) = timeline.status() {
            status.push(super::status::StatusProjection::render(
                state, &width, now_ms,
            )?);
        } else {
            status.push(super::status::StatusProjection::Remove {
                source: format!("{}:status", patch.session_id),
            });
        }
        let status_id = format!("{}:status", patch.session_id);
        let present = open.view.entry.contains_key(&status_id);
        if let Some((id, execution)) = timeline.active_comparison() {
            let mut entry = project_with_options(
                ProjectionSource::Comparison { id, execution },
                &width,
                now_ms,
                ProjectionOptions {
                    excerpts: &open.excerpts,
                    leading_separator: open
                        .view
                        .transcript
                        .entry_ids()
                        .any(|existing| existing != id),
                    heading_display,
                },
                &open.view.sections.nodes.choice,
                &open.view.sections.nodes.tool_limit,
                &mut open.view.display,
            )?;
            let index = open
                .view
                .transcript
                .entry_position(id)
                .unwrap_or_else(|| open.view.transcript.entry_ids().count());
            let info = entry_presentation(&mut entry);
            projected.push((
                entry.entry.id.clone(),
                info,
                entry.action,
                entry.tool,
                entry.syntax,
            ));
            changed.push(if present {
                TranscriptChange::Replace {
                    index,
                    entry: entry.entry,
                }
            } else {
                TranscriptChange::Insert {
                    index,
                    entry: entry.entry,
                }
            });
        } else if present {
            let index = open
                .view
                .transcript
                .entry_position(&status_id)
                .expect("present comparison position");
            retired_comparison = Some(status_id.clone());
            changed.push(TranscriptChange::Remove {
                index,
                id: status_id,
            });
        }
    }
    let changed = if indexed_root {
        open.history
            .as_mut()
            .context("indexed root history is missing")?
            .merge(&open.view, changed, |id| {
                let entry = timeline.entry(id)?;
                Some(LivePosition {
                    rank: timeline.entry_position(id)?,
                    order: entry.display_order(),
                    exchange: matches!(entry, TimelineEntry::Exchange { .. }),
                })
            })?
    } else {
        changed
    };
    open.view.transcript.apply_event(
        &patch.session_id,
        patch.base_revision,
        patch.revision,
        changed,
    )?;
    let mut retained_tool = HashMap::new();
    let mut removed = Vec::new();
    if let Some(id) = &retired_comparison {
        open.view.sections.retire_entry(id);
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
            open.view.sections.retire_entry(id);
            removed.push(id);
        }
    }
    for id in removed
        .into_iter()
        .chain(projected.iter().map(|entry| &entry.0))
    {
        if let Some(previous) = open.view.entry.remove(id) {
            for target in previous.target {
                open.syntax_done.remove(&target);
                open.syntax_in_flight.remove(&target);
                open.action.remove(&target);
            }
            for call in previous.tool {
                if let Some(tool) = open.view.sections.nodes.tool.remove(&call) {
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
        if indexed_root && open.view.transcript.entry_position(&id).is_none() {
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
        open.view.entry.insert(id, entry);
        open.action.extend(action);
        open.view.sections.nodes.tool.extend(tool);
        open.syntax.extend(syntax);
    }
    for (owner, id, text) in starts {
        if let Some(change) = streaming::begin(open, &owner, &id, text, &width)? {
            open.view.transcript.tool_layout(vec![change])?;
            open.view.transcript.combine_section_changes();
        }
    }
    open.view.apply_projection()?;
    for update in status {
        open.status.apply(update)?;
    }
    Ok(())
}

/// Keep child activity in its selected transcript scope.
/// Fill the vacant reply slot without projecting the preceding activity.
fn append_first_reply(
    open: &mut OpenSession,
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
    if !super::layout::streams_output(section) || !exchange.displays_node(node) {
        return Ok(None);
    }
    let Some(response) = exchange
        .message_for_node(node)
        .filter(|message| message.kind().is_assistant_prose() && message.has_visible_text)
    else {
        return Ok(None);
    };
    let role = super::layout::output_role(section, node, response);
    let Some(entry) = open.view.entry.get_mut(owner) else {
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
        let Some(settlement) =
            response_activity_to_settle(&open.view.transcript, entry, owner, &section_id)?
        else {
            return Ok(None);
        };
        Some(settlement)
    } else {
        None
    };
    let projected = super::projection::response_tail_block(
        &id,
        &section_id,
        response.text(),
        role,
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
    entry.response_tail = None;
    entry.activity_tail = None;
    if let Some(heading) = entry.activity.exchange.get_mut(section_id.as_ref()) {
        heading.output = Some(block_id.to_owned());
        heading.next_order += 1;
    }
    let unsettled = open.unsettled_exchange.contains(&exchange.id);
    if unsettled && matches!(role, super::projection::MarkdownRole::Response) {
        entry.response.push(id.clone());
    }
    let mut block = projected.block;
    if !unsettled {
        super::message::settle(&mut block);
    }
    if let Some(tail) = projected.message_tail {
        entry
            .message_tail
            .insert(id, RenderedTail::capture(&block, width, tail));
    }
    entry.target.extend(projected.action.keys().cloned());
    entry.syntax.extend(projected.syntax.keys().cloned());
    open.action.extend(projected.action);
    open.syntax.extend(projected.syntax);
    changes.push(TranscriptChange::AppendBlock {
        owner: owner.to_owned(),
        block: Box::new(block),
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

/// Reproject an exchange whose timeline update changed its transcript layout.
fn reproject_exchange<'timeline>(
    open: &OpenSession,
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
        .view
        .transcript
        .entry_position(id)
        .context("changed exchange has no transcript entry")?;
    Ok((position, source, false))
}

/// Preserve the expanded diff branch. Its existing refresh path compares the new source on sync.
fn refresh_reported_edits(
    open: &mut OpenSession,
    patch: &TimelinePatch,
    exchange_id: &str,
    edits: &forge_exchange::change::replay::ReportedEdits,
) -> Result<bool> {
    use super::projection::workspace::{self, Checkpoint, Edits};
    use forge_transcript::transcript::TranscriptRenderer;

    let target = TargetId(format!("{exchange_id}:results:edits"));
    if edits.stats.file_count == 0 || edits.patch.is_empty() {
        open.diff.retire(&target);
        return Ok(false);
    }
    if !open.action.contains_key(&target) {
        return Ok(false);
    }
    let Some(previous) = open
        .view
        .transcript
        .document
        .block(&BlockId(target.0.clone()))
    else {
        return Ok(false);
    };
    let width = open
        .view
        .transcript
        .views
        .profile()
        .unwrap_or(&open.view.last_width);
    let renderer = TranscriptRenderer::new(width)?;
    let Some(row) = workspace::rows(
        &renderer,
        exchange_id,
        Some(Edits::resident(edits)),
        Checkpoint::Absent,
    )?
    .pop() else {
        return Ok(false);
    };
    let mut result = workspace::retained(row, width, exchange_id)?;
    let mut block = result.entry.block.remove(0);
    if previous.text.row_count() != block.text.row_count() {
        return Ok(false);
    }
    block.metadata.node.clone_from(&previous.metadata.node);
    block.metadata.fold.clone_from(&previous.metadata.fold);
    open.view.transcript.apply_event(
        &patch.session_id,
        patch.base_revision,
        patch.revision,
        vec![TranscriptChange::Block {
            block: Box::new(block),
        }],
    )?;
    open.action.extend(result.action);
    open.view.apply_projection()?;
    Ok(true)
}

/// Refresh a running file change or install its completed diff at the same activity leaf.
fn update_file_change(
    open: &mut OpenSession,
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
    let transcript = &open.view.transcript;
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
        .and_then(|node| open.view.sections.nodes.anchor(&node.0).cloned())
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
    let Some(entry) = open.view.entry.get_mut(owner) else {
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
            let Some(parent) = open.view.sections.nodes.anchor(&parent.0) else {
                return Ok(None);
            };
            Some(parent.clone())
        } else {
            None
        };
        parent.push(id);
    }
    if parent.last() != Some(&summary_id)
        && !parent
            .last()
            .and_then(|id| document.block(id))
            .is_some_and(is_progress)
    {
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
    if let Some(settled) = settled {
        change.push(TranscriptChange::Block {
            block: Box::new(settled),
        });
    }
    let summary = heading.refresh(section, summary, width, now_ms, heading_display)?;
    entry.target.extend(tree.action.keys().cloned());
    open.action.extend(tree.action);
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
    open: &mut OpenSession,
    owner: &str,
    exchange: &Exchange,
    call: &crate::turn::ToolAddress,
    width: &WidthProfile,
    now_ms: i64,
    heading_display: HeadingDisplay,
) -> Result<Option<[forge_buffer::block::BufferBlock; 3]>> {
    use crate::turn::ToolState;
    use forge_buffer::identity::BlockId;

    let Some(call_id) = open.tool_display(owner, &exchange.id, call) else {
        return Ok(None);
    };
    let Some(output) = open.view.sections.nodes.tool.get_mut(&call_id) else {
        return Ok(None);
    };
    let Some((before, _)) = output.header() else {
        return Ok(None);
    };
    let Some((turn_id, after, execution)) = exchange.tool_history_record(call) else {
        return Ok(None);
    };
    if before.state() != ToolState::Running || before.id != after.id || before.kind != after.kind {
        return Ok(None);
    }
    let name = after.title.split('(').next().unwrap_or_default().trim();
    if after.state() != ToolState::Running
        && (name.ends_with("agent_spawn") || name.ends_with("question_ask"))
    {
        return Ok(None);
    }
    let Some(turn) = exchange.turn_by_address(&call.turn) else {
        return Ok(None);
    };
    let thought_call_id = format!("{turn_id}:content:{}", call.item_id);
    let Some(section) = exchange.conversation_section_for_node(&thought_call_id) else {
        return Ok(None);
    };
    let section_id = section.id();
    let Some(entry) = open.view.entry.get_mut(owner) else {
        return Ok(None);
    };
    let Some(group) = entry.activity.tool_group.get_mut(&output.group) else {
        return Ok(None);
    };
    let Some(summary) = entry.activity.exchange.get_mut(section_id.as_ref()) else {
        return Ok(None);
    };
    let document = &open.view.transcript.document;
    let Some(previous_tool) = document.block(&BlockId(format!("{call_id}:tool"))) else {
        return Ok(None);
    };
    let Some(previous_group) = document.block(&BlockId(output.group.clone())) else {
        return Ok(None);
    };
    let Some(previous_summary) = document.block(&BlockId(format!("{section_id}:summary"))) else {
        return Ok(None);
    };
    if previous_tool.metadata.target.is_empty() {
        return Ok(None);
    }
    let expanded = previous_tool
        .metadata
        .node
        .as_ref()
        .is_some_and(|node| node.expansion == Some(true));
    let thought_call = crate::exchange::ThoughtCall {
        id: &thought_call_id,
        turn,
        tool: after,
    };
    let outcome = super::tool_outcome::outcome_line(exchange, &thought_call);
    let timed_out = super::tool_outcome::timed_out(exchange, &thought_call).is_some();
    if after.state() != ToolState::Running
        && expanded
        && (after.state() == ToolState::Denied
            || execution.has_output_snapshot()
            || outcome.is_some())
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
    let ticking = !section.is_finished() && clock.running && clock.clock.started_at_ms().is_some();
    if after.state() != ToolState::Running {
        if after.state() == ToolState::Denied {
            let mut replacement = super::tool::ToolOutputView::new(
                call_id,
                outcome.as_deref().unwrap_or("Permission denied"),
            );
            replacement.own(owner);
            replacement.group = output.group.clone();
            *output = replacement;
        } else if execution.has_output_snapshot() {
            let mut replacement =
                super::tool::ToolOutputView::from_stream(call_id, after.output.clone());
            replacement.own(owner);
            replacement.group = output.group.clone();
            *output = replacement;
        }
        output.conclude(
            outcome.filter(|_| after.state() != ToolState::Denied),
            timed_out.then_some(ToolState::Failed),
        );
    }
    let tool = forge_transcript::inline::refresh_call(
        previous_tool,
        width,
        after,
        output,
        instant,
        ticking,
    )?;
    let group = group.refresh_with_clock(previous_group, width, instant, ticking)?;
    let summary = summary.refresh(section, previous_summary, width, now_ms, heading_display)?;
    output.heading(after, instant);
    Ok(Some([tool, group, summary]))
}

/// Insert an ordinary call after the previous child of an already visible Tools group.
fn append_visible_tool(
    open: &mut OpenSession,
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
    let Some(previous_output) = open.view.sections.nodes.tool.get(&previous_id) else {
        return Ok(None);
    };
    let group_id = previous_output.group.clone();
    let document = &open.view.transcript.document;
    let Some(group) = document.block(&BlockId(group_id.clone())) else {
        return Ok(None);
    };
    let Some(previous_tool) = document.block(&BlockId(format!("{previous_id}:tool"))) else {
        return Ok(None);
    };
    let section_id = section.id();
    let owns = |id: &BlockId| open.view.transcript.block_owner(id) == Some(owner);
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
            .view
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
                && (parent.contains(&block.id)
                    || parent
                        .last()
                        .and_then(|id| document.block(id))
                        .is_some_and(is_progress))
                && block.metadata.transcript_exchange == previous_tool.metadata.transcript_exchange
        })
    else {
        return Ok(None);
    };
    let Some(entry) = open.view.entry.get_mut(owner) else {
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
        &mut open.view.display,
    )?;
    group_heading.append(tool.tool);
    let clock = section.tool_clock();
    let instant = clock.instant(now_ms);
    let ticking = !section.is_finished() && clock.running && clock.clock.started_at_ms().is_some();
    let group = group_heading.refresh_with_clock(group, width, instant, ticking)?;
    let summary = exchange_heading.refresh(section, summary, width, now_ms, heading_display)?;
    projected.output.own(owner);
    open.view
        .sections
        .nodes
        .tool
        .insert(projected.call, projected.output);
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

fn is_progress(block: &forge_buffer::block::BufferBlock) -> bool {
    use forge_buffer::node::{NodeKind, NodeLifecycle};
    block.metadata.node.as_ref().is_some_and(|node| {
        node.kind == NodeKind::Thought
            && node.parent.is_none()
            && node.lifecycle == NodeLifecycle::Live
    })
}

/// Activate the current Thought's first Tools group without rerendering its commentary.
fn begin_commentary_tool_group(
    open: &mut OpenSession,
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
    let transcript = &open.view.transcript;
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
            && (is_progress(block)
                || block.metadata.node.as_ref().is_some_and(|node| {
                    node.kind == NodeKind::Thought && node.parent.as_ref() == Some(&parent.id)
                }))
    }) else {
        return Ok(None);
    };
    let progress = is_progress(previous);
    let at_section_end = if progress {
        transcript.is_entry_tail(owner, &anchor)
    } else {
        heading.metadata.fold.iter().any(|fold| {
            fold.id == parent.id
                && fold.end.block == anchor
                && fold.end.position
                    == (TextPosition {
                        row: previous.text.row_count(),
                        column: 0,
                    })
        })
    };
    if !at_section_end
        || [heading, previous].into_iter().any(|block| {
            transcript.block_owner(&block.id) != Some(owner)
                || block.metadata.transcript_exchange.as_deref() != Some(section_id.as_ref())
        })
    {
        return Ok(None);
    }
    let Some(entry) = open.view.entry.get_mut(owner) else {
        return Ok(None);
    };
    if !progress
        && entry.activity_tail.as_ref().is_none_or(|tail| {
            tail.section_id != section_id.as_ref()
                || previous
                    .metadata
                    .node
                    .as_ref()
                    .and_then(|node| node.order.checked_add(1))
                    != Some(tail.next_order)
        })
    {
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
        &mut open.view.display,
    )?
    else {
        return Ok(None);
    };
    exchange_heading.attach_live_tool();
    if progress {
        super::projection::mark_progress(&mut projected.branch.block[0])?;
    }
    let heading = exchange_heading.refresh(section, heading, width, now_ms, heading_display)?;
    entry
        .activity
        .tool_group
        .insert(projected.group_id, projected.group);
    projected.branch.output.own(owner);
    open.view
        .sections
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
            parent: if progress { Vec::new() } else { vec![summary] },
            block: projected.branch.block,
        },
    ]))
}

/// Fill the current section's empty activity tail with its first ordinary running tool.
fn begin_visible_tool_group(
    open: &mut OpenSession,
    owner: &str,
    exchange: &Exchange,
    call: &crate::turn::ToolAddress,
    width: &WidthProfile,
    now_ms: i64,
    heading_display: HeadingDisplay,
) -> Result<Option<TranscriptChange>> {
    use forge_buffer::{identity::BlockId, node::NodeKind};

    if owner != exchange.id || open.tool_display(owner, &exchange.id, call).is_some() {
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
    if !exchange.turn.last().is_some_and(|turn| {
        turn.provider() == &call.turn && turn.state() == crate::turn::TurnState::Running
    }) {
        return Ok(None);
    }
    let mut nodes = section
        .nodes()
        .filter(|node| exchange.displays_node(node));
    let Some(node) = nodes.next().filter(|node| node.id() == tail) else {
        return Ok(None);
    };
    if nodes.next().is_some() {
        return Ok(None);
    }
    let section_id = section.id();
    let anchor = BlockId(format!("{section_id}:summary"));
    if !open.view.transcript.is_entry_tail(owner, &anchor) {
        return Ok(None);
    }
    let Some(previous) = open
        .view
        .transcript
        .document
        .block(&anchor)
        .filter(|block| {
            block.metadata.fold.is_empty()
                && block
                    .metadata
                    .node
                    .as_ref()
                    .is_some_and(|node| node.kind == NodeKind::Exchange && node.parent.is_none())
        })
        .cloned()
    else {
        return Ok(None);
    };
    let Some(entry) = open.view.entry.get_mut(owner) else {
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
        &mut open.view.display,
    )?
    else {
        return Ok(None);
    };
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
    open.view
        .sections
        .nodes
        .tool
        .insert(projected.branch.call, projected.branch.output);
    entry.tool.push(projected.branch.call);
    entry.target.extend(projected.branch.action.keys().cloned());
    open.action.extend(projected.branch.action);
    let block = projected.branch.block;
    Ok(Some(TranscriptChange::ActivateActivity {
        owner: owner.to_owned(),
        anchor,
        block,
    }))
}

fn flush_open_document(
    open: &mut OpenSession,
    timeline: &TimelineStream,
    _session_id: &str,
    now_ms: i64,
) -> Result<()> {
    if open.staging.due_in_ms() == Some(0) {
        open.refresh_staging(timeline)?;
    }
    open.view.flush()?;
    if open.status_refresh_pending {
        let status = open
            .agent_scope
            .is_none()
            .then(|| timeline.status())
            .flatten();
        if let Some(state) = status {
            let width = open
                .view
                .transcript
                .views
                .profile()
                .unwrap_or(&open.view.last_width);
            let projection = super::status::StatusProjection::render(state, width, now_ms)?;
            open.status.apply(projection)?;
        } else {
            open.status.clear()?;
        }
        open.status_refresh_pending = false;
    }
    Ok(())
}

impl forge_protocol::HostRequest for PresentationRequest {
    fn method(&self) -> &'static str {
        "session.active.document"
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::exchange::{ExchangeChange, ExchangeObservation as _, ToolEdit, fixture};

    /// Presentation time the test sets explicitly.
    struct ManualClock(std::sync::atomic::AtomicI64);
    impl crate::broker::Clock for ManualClock {
        fn now_ms(&self) -> i64 {
            self.0.load(std::sync::atomic::Ordering::Relaxed)
        }
    }

    #[test]
    fn file_change_replaces_only_its_operation_and_retains_diff_actions() -> Result<()> {
        use crate::provider::{ProviderChangeKind, ProviderChangeSet, ProviderFileChange};
        use forge_buffer::{identity::BlockId, text::BufferText};
        use forge_provider_api::{
            InspectableArguments, ItemCompletion, ItemEvent, ItemId, ItemStart, ProviderEvent,
            TextUpdate, ToolCompletion, ToolDescriptor, ToolItemEvent, ToolOutcome,
        };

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
                            arguments: InspectableArguments::empty(),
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
                        arguments: InspectableArguments::empty(),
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
                Arc::new(ManualClock(std::sync::atomic::AtomicI64::new(55))),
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
                .view
                .transcript
                .document
                .block(&preceding)
                .map(|block| block.text.clone());
            assert_eq!(original_diff.is_some(), has_predecessor);
            if expanded {
                open.view.sections.set(
                    &mut open.view.transcript,
                    super::super::sections::SectionRequest {
                        view: view.clone(),
                        sequence: 1,
                        id: &format!("{}:exchange", exchange.id),
                        expanded: true,
                        more: false,
                        page: None,
                    },
                )?;
                open.view.apply_projection()?;
                open.view.sections.set(
                    &mut open.view.transcript,
                    super::super::sections::SectionRequest {
                        view,
                        sequence: 2,
                        id: &group,
                        expanded: true,
                        more: false,
                        page: None,
                    },
                )?;
                open.view.apply_projection()?;
            }
            for transcript in [&mut open.view.transcript, &mut open.view.sections.document] {
                let mut block = transcript
                    .document
                    .block(&prompt)
                    .context("fixture prompt")?
                    .clone();
                block.text = BufferText::from_rows(["Retained prompt"])?;
                transcript.document.replace_block(block)?;
            }
            let visible = open.view.sections.document.document.revision();
            let canonical = open.view.transcript.document.revision();
            let delta = "provider edit log λ\n";
            let ExchangeChange::Tool(ToolEdit::Append(output)) = apply(
                &mut exchange,
                ItemEvent::Tool {
                    event: ToolItemEvent::Output(TextUpdate::Append(delta.into())),
                },
                49,
            )?
            else {
                crate::error::bail!("expected tool append");
            };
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
                crate::error::bail!("file-change output did not publish its addressed append");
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
            assert_eq!(open.view.transcript.document.revision(), canonical);
            assert_eq!(open.view.sections.document.document.revision(), visible);
            let ExchangeChange::Tool(ToolEdit::Metadata(update)) = apply(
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
            else {
                crate::error::bail!("expected tool metadata");
            };
            let patch = presentation
                .update_tool_metadata(&exchange, &update)?
                .context("file-change metadata patch")?;
            assert!(
                patch
                    .operation
                    .iter()
                    .any(|operation| matches!(operation, TimelineOperation::ToolLifecycle { .. }))
            );
            let open = presentation.document(&document)?;
            assert!(open.view.failure.is_none(), "{:?}", open.view.failure);
            assert!(
                open.view
                    .transcript
                    .document
                    .block(&operation)
                    .unwrap()
                    .text
                    .row(0)
                    .unwrap()
                    .contains("Changing 1 file")
            );
            for transcript in [&open.view.transcript, &open.view.sections.document] {
                assert_eq!(
                    transcript.document.block(&prompt).unwrap().text.row(0),
                    Some("Retained prompt")
                );
            }
            let update = fixture::lifecycle(apply(
                &mut exchange,
                ItemEvent::Completed(ItemCompletion::FileChange(ToolCompletion {
                    outcome: ToolOutcome::Succeeded,
                    descriptor: None,
                    output: None,
                    changes: Default::default(),
                })),
                55,
            )?)
            .context("file change completion")?;
            presentation
                .update_tool_lifecycle(&exchange, &update)?
                .context("file-change completion patch")?;
            let open = presentation.document(&document)?;
            assert!(open.view.failure.is_none(), "{:?}", open.view.failure);
            assert!(matches!(open.action.get(&TargetId(operation.0.clone())),
                Some(TranscriptAction::Diff { text, .. }) if text.contains("+new")));
            if let Some(previous) = &original_diff {
                let actual = &open
                    .view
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
                open.view
                    .sections
                    .document
                    .document
                    .block(&operation)
                    .is_some(),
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
                &open.view.sections.nodes.tool_limit,
                &mut open.view.display.clone(),
            )?;
            let actual = open.view.transcript.source_entry(&exchange.id)?;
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
                &open.view.sections.nodes.choice,
            )?;
            let loaded = open.view.sections.document.source_entry(&exchange.id)?;
            assert_eq!(loaded.block.len(), preview.block.len());
            for (actual, expected) in loaded.block.iter().zip(&preview.block) {
                assert_eq!(actual.id, expected.id);
                if actual.id != prompt {
                    assert_eq!(actual.text, expected.text);
                    assert_eq!(actual.metadata.fold, expected.metadata.fold);
                }
            }
            for transcript in [&open.view.transcript, &open.view.sections.document] {
                assert_eq!(
                    transcript.document.block(&prompt).unwrap().text.row(0),
                    Some("Retained prompt")
                );
            }
        }
        Ok(())
    }

    mod semantic {
        use super::*;
        use crate::buffer::nodes::{NodeAction, NodeRequest};
        use crate::session::SessionStore;
        use crate::storage::SqliteStore;
        use forge_buffer::node::{NodeDisplay, NodeKind};
        use forge_diff::engine::DiffEngine;
        use forge_diff_view::view::DiffViewAction::{self, TogglePresentation, ToggleVisibility};
        use forge_syntax::syntax::SourceAnalysis;
        use std::sync::Mutex;

        #[tokio::test]
        async fn timeline_semantic_controls_retain_captured_sources_and_lazy_native_nodes()
        -> Result<()> {
            let mut timeline = Timeline::new().await?;
            let files = timeline.expand(NodeKind::Changes).await?;
            assert!(!files.contains("updated();"));
            std::fs::write(
                timeline.workspace.path().join("source.rs"),
                "unrelated later worktree content\n",
            )?;
            timeline.expand(NodeKind::File).await?;
            let semantic = timeline.toggle(TogglePresentation).await?;
            assert!(semantic.contains("pub fn visible()"));
            assert!(!semantic.contains("updated();"));
            let public = timeline.toggle(ToggleVisibility).await?;
            assert!(!public.contains("hidden"));
            let visible = timeline.open_visible_function().await?;
            let full = timeline.toggle(TogglePresentation).await?;
            for text in [visible, full] {
                assert!(text.contains("updated();"));
                assert!(!text.contains("hidden"));
            }
            let all = timeline.toggle(ToggleVisibility).await?;
            assert!(all.contains("updated();"));
            assert!(all.contains("new_private();"));
            Ok(())
        }

        #[tokio::test]
        async fn timeline_gap_uses_captured_context_and_rejects_replay() -> Result<()> {
            let leading = (1..22)
                .map(|index| format!("    keep({index});\n"))
                .collect::<String>();
            let body = |edit: &str| format!("pub fn demo() {{\n{leading}\n{edit}\n}}\n");
            let mut timeline = Timeline::with_sources(body(""), body("    inserted();\n")).await?;
            timeline.expand(NodeKind::Changes).await?;
            std::fs::write(
                timeline.workspace.path().join("source.rs"),
                "unrelated later worktree\n",
            )?;
            timeline.expand(NodeKind::File).await?;
            let frame = timeline.frame()?;
            let (block, gap) = frame
                .block
                .iter()
                .find_map(|block| block.metadata.gaps.first().map(|gap| (block, gap)))
                .context("missing captured context")?;
            assert_eq!(block.text.row(gap.row), Some(""));
            let mut recorded = gap.clone();
            recorded.id = "timeline:gap".into();
            forge_test_support::protocol::assert_matches_recording("timeline-gap.json", &recorded);
            let input = DocumentInput {
                document: frame.document.clone(),
                revision: frame.revision,
                view: timeline.view.clone(),
                sequence: InputSequence(timeline.sequence + 1),
                action: format!("source_gap:up:{}:{}", gap.remaining, gap.id),
                block: block.id.clone(),
                position: forge_buffer::block::TextPosition {
                    row: gap.row,
                    column: 0,
                },
                target: None,
            };
            let rendered = timeline
                .apply(
                    &frame,
                    PresentationRequest::DiffInput {
                        input: input.clone(),
                    },
                )
                .await?;
            assert!(rendered.contains("keep(13);") && !rendered.contains("keep(12);"));
            assert!(
                timeline
                    .update(PresentationRequest::DiffInput { input })
                    .await
                    .is_err()
            );
            let current = timeline.frame()?;
            let bar = current
                .block
                .iter()
                .find(|row| row.id == block.id)
                .context("gap moved")?;
            assert_eq!(bar.metadata.gaps[0].remaining, 12);
            Ok(())
        }

        #[tokio::test]
        async fn resized_timeline_keeps_the_committed_visibility_and_presentation() -> Result<()> {
            let mut timeline = Timeline::new().await?;
            timeline.expand(NodeKind::Changes).await?;
            timeline.expand(NodeKind::File).await?;
            for action in [
                TogglePresentation,
                ToggleVisibility,
                TogglePresentation,
                ToggleVisibility,
            ] {
                timeline.toggle(action).await?;
            }
            let mut owner = timeline.presentation.lock().unwrap();
            let document = timeline.document;
            owner.dispatch(PresentationRequest::Resize {
                document: document.clone(),
                view: timeline.view,
                width: WidthProfile {
                    columns: 120,
                    ..Default::default()
                },
            })?;
            assert_eq!(
                owner.open.as_ref().unwrap().diff.view.committed(),
                forge_diff_view::view::DiffViewOptions::default()
            );
            assert!(text(&owner.snapshot(&document)?).contains("updated();"));
            let recovered = owner.dispatch(PresentationRequest::Snapshot { document })?;
            let PresentationReply::Snapshot { diff_view, .. } = recovered else {
                crate::error::bail!("missing snapshot")
            };
            assert_eq!(diff_view, Some(Default::default()));
            Ok(())
        }

        #[tokio::test]
        async fn replacing_a_checkpoint_keeps_private_rows_hidden_across_source_pages() -> Result<()>
        {
            let mut timeline = Timeline::new().await?;
            timeline.expand(NodeKind::Changes).await?;
            timeline.expand(NodeKind::File).await?;
            timeline.toggle(ToggleVisibility).await?;
            // Cross two 128-row chunk boundaries in both presentation modes.
            let last_row = 260;
            let later = format!(
                "pub fn visible() {{\n{}}}\nfn hidden() {{ later_private(); }}\n",
                (0..=last_row)
                    .map(|index| format!("    later_public_{index}();\n"))
                    .collect::<String>()
            );
            timeline.replace_checkpoint(&later)?;
            let frame = timeline.frame()?;
            assert!(text(&frame).contains("updated();"));
            let sync = PresentationRequest::Sync {
                document: frame.document,
                revision: frame.revision,
            };
            assert!(timeline.update(sync).await?.is_none());
            let first = timeline.expand(NodeKind::File).await?;
            assert!(first.contains("later_public"));
            let last = format!("later_public_{last_row}();");
            timeline.read_public_pages(&last, false).await?;
            let semantic = timeline.toggle(TogglePresentation).await?;
            // Semantic mode starts with collapsed functions. Expand the public group before paging.
            if !semantic.contains("later_public_0();") {
                timeline.open_visible_function().await?;
            }
            timeline.read_public_pages(&last, true).await
        }

        const BEFORE: &str =
            "pub fn visible() {\n    previous();\n}\nfn hidden() { old_private(); }\n";
        const AFTER: &str =
            "pub fn visible() {\n    updated();\n}\nfn hidden() { new_private(); }\n";

        struct Timeline {
            data: tempfile::TempDir,
            workspace: tempfile::TempDir,
            before: String,
            document: DocumentId,
            view: ViewId,
            sequence: u64,
            presentation: Arc<Mutex<SessionPresentation>>,
            diff: Arc<DiffEngine>,
            syntax: Arc<SourceAnalysis>,
            repositories: Arc<forge_git::store::RepositoryStore>,
        }

        impl Timeline {
            async fn new() -> Result<Self> {
                Self::with_sources(BEFORE.to_owned(), AFTER.to_owned()).await
            }

            async fn with_sources(original: String, changed: String) -> Result<Self> {
                let data = tempfile::tempdir()?;
                let workspace = tempfile::tempdir()?;
                let saved_workspace = workspace.path().to_owned();
                let saved_data = data.path().to_owned();
                let (before, initial) = tokio::task::spawn_blocking(move || -> Result<_> {
                    forge_git::test_support::init_repository(&saved_workspace);
                    let mut store = SqliteStore::open(&saved_data)?;
                    let workspace = saved_workspace.to_string_lossy();
                    store.save_session(&crate::storage::test::session("session", &workspace))?;
                    let before = save(&mut store, &workspace, "before", &original)?;
                    let after = save(&mut store, &workspace, "after", &changed)?;
                    let initial = entry(&before, after, &original, &changed);
                    Ok((before, initial))
                })
                .await??;
                let document = DocumentId("timeline:semantic".into());
                let view = ViewId("timeline:semantic:view".into());
                let mut owner = SessionPresentation::new("session".into());
                owner.initialize(vec![initial])?;
                owner.open(document.clone(), view.clone(), WidthProfile::default())?;
                let syntax = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(
                    forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
                        workers: 2,
                        jobs: 2,
                    }),
                ));
                let diff = forge_diff::engine::DiffEngine::new(
                    std::sync::Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())),
                    syntax.clone(),
                    syntax.pool(),
                    2,
                );
                Ok(Self {
                    data,
                    workspace,
                    before,
                    document,
                    view,
                    sequence: 0,
                    presentation: Arc::new(Mutex::new(owner)),
                    syntax,
                    diff,
                    repositories: Arc::new(forge_git::store::RepositoryStore::default()),
                })
            }

            fn frame(&self) -> Result<BufferSnapshot> {
                self.presentation.lock().unwrap().snapshot(&self.document)
            }

            fn replace_checkpoint(&self, later: &str) -> Result<()> {
                let mut store = SqliteStore::open(self.data.path())?;
                let workspace = self.workspace.path().to_string_lossy();
                let id = save(&mut store, &workspace, "after-next", later)?;
                self.presentation.lock().unwrap().reconcile(vec![entry(
                    &self.before,
                    id,
                    BEFORE,
                    later,
                )])?;
                Ok(())
            }

            async fn update(
                &self,
                request: PresentationRequest,
            ) -> Result<Option<diff_view::DiffUpdate>> {
                diff_view::update(
                    self.presentation.clone(),
                    &request,
                    self.data.path().to_owned(),
                    self.diff.clone(),
                    self.syntax.clone(),
                    self.repositories.clone(),
                )
                .await
            }

            async fn apply(
                &self,
                frame: &BufferSnapshot,
                request: PresentationRequest,
            ) -> Result<String> {
                self.update(request)
                    .await?
                    .context("timeline diff input was not handled")?;
                let rendered = text(&self.frame()?);
                assert!(!rendered.contains("unrelated later worktree"));
                self.presentation
                    .lock()
                    .unwrap()
                    .sync(&self.document, frame.revision)?;
                Ok(rendered)
            }

            async fn toggle(&mut self, action: DiffViewAction) -> Result<String> {
                let frame = self.frame()?;
                let block = frame
                    .block
                    .iter()
                    .find(|block| {
                        block
                            .metadata
                            .node
                            .as_ref()
                            .is_some_and(|node| node.kind == NodeKind::File)
                    })
                    .context("missing native file heading")?;
                self.sequence += 1;
                let input = DocumentInput {
                    document: self.document.clone(),
                    revision: frame.revision,
                    view: self.view.clone(),
                    sequence: InputSequence(self.sequence),
                    action: match action {
                        TogglePresentation => "toggle_presentation",
                        DiffViewAction::ToggleContext => "toggle_context",
                        ToggleVisibility => "toggle_visibility",
                        DiffViewAction::ToggleAdds => "toggle_adds",
                        DiffViewAction::ToggleDeletes => "toggle_deletes",
                        DiffViewAction::ToggleModified => "toggle_modified",
                        DiffViewAction::ToggleComments => "toggle_comments",
                        DiffViewAction::ToggleImports => "toggle_imports",
                        DiffViewAction::ToggleTypes => "toggle_types",
                    }
                    .into(),
                    block: block.id.clone(),
                    position: forge_buffer::block::TextPosition { row: 0, column: 0 },
                    target: block
                        .metadata
                        .target
                        .first()
                        .map(|target| target.id.clone()),
                };
                self.apply(&frame, PresentationRequest::DiffInput { input })
                    .await
            }

            async fn expand(&mut self, kind: NodeKind) -> Result<String> {
                let frame = self.frame()?;
                let node = frame
                    .block
                    .iter()
                    .filter_map(|block| block.metadata.node.as_ref())
                    .find(|node| node.kind == kind)
                    .context("missing expansion node")?;
                self.node(&frame, node, NodeAction::SetExpansion { expanded: true })
                    .await
            }

            async fn open_visible_function(&mut self) -> Result<String> {
                let frame = self.frame()?;
                let node = frame
                    .block
                    .iter()
                    .find_map(|block| {
                        block.metadata.node.as_ref().filter(|_| {
                            block
                                .text
                                .row(0)
                                .is_some_and(|row| row.contains("pub fn visible()"))
                        })
                    })
                    .context("missing visible function")?;
                self.node(&frame, node, NodeAction::SetExpansion { expanded: true })
                    .await
            }

            async fn node(
                &mut self,
                frame: &BufferSnapshot,
                node: &forge_buffer::node::NodeState,
                action: NodeAction,
            ) -> Result<String> {
                self.sequence += 1;
                let request = NodeRequest {
                    document: self.document.clone(),
                    view: self.view.clone(),
                    sequence: self.sequence,
                    node: node.id.0.clone(),
                    generation: node.generation,
                    action,
                    rows: 80,
                    width: WidthProfile::default(),
                };
                self.apply(frame, PresentationRequest::Node { request })
                    .await
            }

            async fn read_public_pages(&mut self, last: &str, semantic: bool) -> Result<()> {
                let mut previous = String::new();
                loop {
                    let frame = self.frame()?;
                    let rendered = text(&frame);
                    assert!(!rendered.contains("later_private"));
                    if rendered.contains(last) {
                        return Ok(());
                    }
                    ensure!(
                        rendered != previous,
                        "timeline source paging did not advance"
                    );
                    previous = rendered;
                    let node = frame.block.iter().filter_map(|block| block.metadata.node.as_ref()).find(|node| {
                        node.more && (node.kind == NodeKind::File || semantic && node.kind == NodeKind::Group)
                    }).with_context(|| format!("source continuation is missing (semantic={semantic}, last row={:?})", previous.lines().last()))?;
                    let action = if node.display == NodeDisplay::Heading {
                        NodeAction::SetExpansion { expanded: true }
                    } else {
                        NodeAction::LoadMore
                    };
                    self.node(&frame, node, action).await.with_context(|| {
                        format!("paging semantic={semantic} node={}", node.id.0)
                    })?;
                }
            }
        }

        fn text(frame: &BufferSnapshot) -> String {
            frame
                .block
                .iter()
                .flat_map(|block| block.text.rows())
                .collect::<Vec<_>>()
                .join("\n")
        }

        fn entry(before: &str, after: String, original: &str, source: &str) -> TimelineEntry {
            let mut entry = interaction_entry("semantic-inline");
            let TimelineEntry::Exchange { exchange, .. } = &mut entry else {
                unreachable!()
            };
            exchange.checkpoint_before = Some(before.into());
            exchange.checkpoint_after = Some(after);
            exchange.checkpoint_diff_text = Some(format!(
                "--- a/source.rs\n+++ b/source.rs\n@@ -1,{} +1,{} @@\n{}{}",
                original.lines().count(),
                source.lines().count(),
                original
                    .lines()
                    .map(|row| format!("-{row}\n"))
                    .collect::<String>(),
                source
                    .lines()
                    .map(|row| format!("+{row}\n"))
                    .collect::<String>()
            ));
            entry
        }

        fn save(store: &mut SqliteStore, workspace: &str, id: &str, text: &str) -> Result<String> {
            store.save_checkpoint(&crate::checkpoint::CheckpointRecord {
                id: id.into(),
                session_id: "session".into(),
                workspace: workspace.to_owned(),
                head: "UNBORN".into(),
                tree: None,
                retained: None,
                file: vec![crate::checkpoint::CheckpointFile {
                    directory_link: false,
                    path: "source.rs".into(),
                    object_id: store.objects.put(text.as_bytes())?,
                    mode: 0o100644,
                }],
                deleted: Vec::new(),
                checkout: Default::default(),
                excluded: Default::default(),
                created_at_ms: 0,
            })
        }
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
                arguments: InspectableArguments::empty(),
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
        let group = BlockId(open.view.sections.nodes.tool[&active_tool].group.clone());
        let row = |open: &OpenSession, id: &BlockId| -> Result<String> {
            Ok(open
                .view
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
            .view
            .transcript
            .document
            .block(&prompt)
            .context("prompt")?
            .clone();
        block.text = BufferText::from_rows(["Retained prompt"])?;
        open.view.transcript.document.replace_block(block)?;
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
        let ExchangeChange::Usage(edit) = usage else {
            crate::error::bail!("expected a usage edit");
        };
        let patch = owner
            .update_exchange_usage(
                &exchange.id,
                exchange.turn.len(),
                exchange.metrics.observed_elapsed_ms,
                edit,
            )?
            .context("addressed usage projection")?;
        assert!(matches!(
            patch.operation.as_slice(),
            [TimelineOperation::ExchangeUsage { .. }]
        ));
        let open = owner.document(&document)?;
        assert!(open.view.failure.is_none());
        assert_eq!(row(open, &prompt)?, "Retained prompt");
        let revision = open.view.sections.document.document.revision();

        let summary_block = open
            .view
            .transcript
            .document
            .block(&summary)
            .context("summary block")?;
        let active_block = open
            .view
            .transcript
            .document
            .block(&active_tool_block)
            .context("active tool block")?;
        let group_block = open
            .view
            .transcript
            .document
            .block(&group)
            .context("group block")?;
        let earlier_block = open
            .view
            .transcript
            .document
            .block(&earlier_tool_block)
            .context("earlier tool block")?;
        assert!(earlier_block.metadata.clocks.is_empty());
        assert_eq!(summary_block.metadata.clocks.len(), 2);
        assert_eq!(active_block.metadata.clocks.len(), 1);
        assert_eq!(group_block.metadata.clocks.len(), 1);

        clock.0.store(3_000, std::sync::atomic::Ordering::Relaxed);
        let synced = owner.sync(&document, revision)?;
        assert!(synced.patch.is_empty());
        assert!(synced.status.is_none());
        assert_eq!(synced.activity_due_in_ms, None);
        let open = owner.document(&document)?;
        assert_eq!(row(open, &earlier_tool_block)?, earlier_tool_row);
        assert_eq!(row(open, &active_tool_block)?, active);
        assert_eq!(row(open, &group)?, group_row);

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
                &fixture::lifecycle(completion).context("completed tool")?,
            )?
            .context("addressed tool lifecycle projection")?;
        assert!(
            patch
                .operation
                .iter()
                .any(|operation| matches!(operation, TimelineOperation::ToolLifecycle { .. }))
        );
        let open = owner.document(&document)?;
        assert!(open.view.failure.is_none(), "{:?}", open.view.failure);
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
            &open.view.sections.nodes.choice,
            &open.view.sections.nodes.tool_limit,
            &mut open.view.display.clone(),
        )?;
        for id in [&summary, &active_tool_block, &group] {
            let actual = open
                .view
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
            filter: None,
            selection: None,
            started_at_ms: Some(started_at_ms),
            completed_at_ms,
            state,
            output_line: None,
            progress: None,
        };
        let clock = Arc::new(ManualClock(std::sync::atomic::AtomicI64::new(0)));
        let mut owner = SessionPresentation::with_clock("session".into(), clock.clone());
        owner.initialize_with_status(
            Vec::new(),
            Some(crate::timeline::StatusState {
                id: "session:status".into(),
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
            }),
        )?;
        let document = DocumentId("check-labels".into());
        let opened = owner.open(
            document.clone(),
            ViewId("check-view".into()),
            WidthProfile::default(),
        )?;
        let status_block = &opened.status.block[0];
        let rows = status_block.text.wire_rows();
        assert_eq!(rows[0], "Working · 1/2 checks finished");
        let command_row = rows
            .iter()
            .position(|row| row.contains("ESLint"))
            .context("missing running check")?;
        assert_eq!(rows[command_row].trim(), "└ ⠋ ESLint");
        assert_eq!(status_block.metadata.clocks.len(), 2);
        assert_eq!(status_block.metadata.clocks[0].row, 0);
        assert_eq!(status_block.metadata.clocks[0].column, "Working".len());
        assert_eq!(status_block.metadata.clocks[0].started_at_ms, Some(500));
        assert_eq!(status_block.metadata.clocks[0].base_elapsed_ms, 400);
        assert_eq!(status_block.metadata.clocks[1].row, command_row);
        assert_eq!(status_block.metadata.clocks[1].started_at_ms, Some(500));
        assert_eq!(opened.activity_due_in_ms, None);
        for now_ms in [600, 1_100, 2_100, 3_100] {
            clock.0.store(now_ms, std::sync::atomic::Ordering::Relaxed);
            let revision = owner
                .document(&document)?
                .view
                .sections
                .document
                .document
                .revision();
            let synced = owner.sync(&document, revision)?;
            assert!(
                synced.status.is_none(),
                "unchanged status should be omitted at {now_ms}ms"
            );
            assert!(synced.patch.is_empty());
            assert_eq!(synced.activity_due_in_ms, None);
        }
        Ok(())
    }

    fn interaction_entry(identity: &str) -> TimelineEntry {
        let mut interaction = crate::storage::test::running_exchange(identity);
        interaction.agent_id = "primary".into();
        interaction.prompt = format!("Prompt {identity}");
        interaction.opening =
            crate::exchange::ExchangeOpening::user_text(interaction.prompt.clone());
        interaction.created_at_ms = 0;
        interaction.clock = crate::exchange::ExchangeClock::Paused { elapsed_ms: 1 };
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
                arguments: forge_provider_api::InspectableArguments::empty(),
            }),
            crate::turn::test_support::tool_updates(
                &(forge_provider_api::ItemStart::CommandExecution(
                    forge_provider_api::ToolDescriptor {
                        semantics: Default::default(),
                        title: "Read output".into(),
                        name: "read".into(),
                        arguments: forge_provider_api::InspectableArguments::empty(),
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

            agent_summaries: Vec::new(),
            exchange: (interaction).into(),
        }
    }

    #[test]
    fn observed_child_updates_avoid_parent_replace_and_support_live_select_agent() -> Result<()> {
        use crate::agent::{ObservedAgent, ObservedAgentKey};
        use crate::provider::{InvocationScope, NativeEventSource, ThreadOwner};
        use forge_provider_api::agent::{
            AgentActiveState, AgentDescription, AgentEvent, AgentId, AgentLifecycleEvent,
            AgentOutcome, AgentProfile,
        };
        use forge_provider_api::turn::{TurnOutcome, TurnStarted};
        use forge_provider_api::{
            AgentMessageRole, AgentMessageStart, BindingId, EventSequence, ItemEvent, ItemId,
            ItemStart, MessageClassification, MessageItemEvent, ProviderEvent, TurnAddress,
            TurnEvent,
        };
        use std::sync::Arc;

        let mut parent = crate::storage::test::running_exchange("exchange-parent");
        parent.session_id = "session-orchard".into();
        let parent_turn = crate::turn::test_support::address(&parent, "root-turn");
        parent.start_turn(parent_turn, 10)?;

        let mut presentation = SessionPresentation::new("session-orchard".into());
        presentation.initialize_with_status(
            vec![TimelineEntry::Exchange {
                id: parent.id.clone(),
                created_at_ms: parent.created_at_ms,
                exchange: Box::new(parent),
                agent_summaries: Vec::new(),
            }],
            Some(crate::timeline::StatusState::idle("session-orchard", false)),
        )?;
        let document = DocumentId("transcript:live".into());
        let view = ViewId("transcript:live:view".into());
        presentation.open(document.clone(), view.clone(), WidthProfile::default())?;

        let binding = BindingId::new("binding-alpha")?;
        let agent_id = AgentId::new("child-scout")?;
        let parent_owner = ThreadOwner::root("session-orchard");
        let parent_scope = InvocationScope::new(parent_owner, "exchange-parent");
        let child_owner = ThreadOwner::new("session-orchard".into(), agent_id.clone())?;
        let thread_id = child_owner.thread_id();
        let mut description = AgentDescription {
            model: Some("model-a".to_owned()),
            reasoning_effort: None,
            parent_agent_id: None,
            delegation: None,
            thread_id: Some(thread_id.clone()),
            definition: AgentProfile::Pending,
            nickname: Some("Scout".to_owned()),
            task: None,
        };
        let started_event = AgentEvent::Lifecycle {
            event: AgentLifecycleEvent::Started {
                agent: Arc::new(description.clone()),
                state: AgentActiveState::Running,
            },
        };
        let key = ObservedAgentKey::new(binding.clone(), agent_id.clone());
        let mut child = ObservedAgent::registered(key, parent_scope.clone(), &started_event, 100)?;
        let history_key = child.history_key();
        child.observe(
            &NativeEventSource {
                binding_id: binding.clone(),
                sequence: EventSequence::new(1),
            },
            &parent_scope.clone().into(),
            &ProviderEvent::Agent {
                agent_id: agent_id.clone(),
                event: started_event,
            },
            100,
        )?;
        let patch = presentation.publish_observed_child(&child, None)?;
        assert!(
            patch
                .operation
                .iter()
                .any(|op| matches!(op, TimelineOperation::AgentSummaries { entry_id, .. } if entry_id == "exchange-parent")),
            "expected targeted AgentSummaries op: {patch:?}"
        );
        assert!(
            !patch
                .operation
                .iter()
                .any(|op| matches!(op, TimelineOperation::Replace { entry, .. } if entry.id == "exchange-parent")),
            "child registration must never emit parent Replace: {patch:?}"
        );

        let spawn_id = BlockId(format!("exchange-parent:spawn:{history_key}"));
        let pending = presentation.snapshot(&document)?;
        let open = presentation.open.as_ref().context("open transcript")?;
        assert!(open.view.transcript.document.block(&spawn_id).is_none());
        let pending_text = pending
            .block
            .iter()
            .flat_map(|block| block.text.rows())
            .collect::<Vec<_>>()
            .join("\n");
        assert!(pending_text.contains("Agents ·"), "{pending_text}");
        assert!(!pending_text.contains("Scout"), "{pending_text}");

        description.definition = AgentProfile::Known("explorer".into());
        child.observe(
            &NativeEventSource {
                binding_id: binding.clone(),
                sequence: EventSequence::new(2),
            },
            &parent_scope.clone().into(),
            &ProviderEvent::Agent {
                agent_id: agent_id.clone(),
                event: AgentEvent::Lifecycle {
                    event: AgentLifecycleEvent::Updated {
                        agent: Arc::new(description.clone()),
                        state: AgentActiveState::Running,
                    },
                },
            },
            110,
        )?;
        presentation.publish_observed_child(&child, None)?;
        let open = presentation.open.as_mut().context("open transcript")?;
        open.view.sections.set(
            &mut open.view.transcript,
            super::super::sections::SectionRequest {
                view: view.clone(),
                sequence: 1,
                id: "exchange-parent:exchange",
                expanded: true,
                more: false,
                page: None,
            },
        )?;
        open.view.apply_projection()?;
        let captured = presentation.snapshot(&document)?;
        let spawn = captured
            .block
            .iter()
            .find(|block| block.id == spawn_id)
            .context("spawn row is missing after profile resolution")?;
        assert!(
            spawn
                .text
                .rows()
                .any(|row| row.contains("Spawned Scout · explorer · model-a")),
            "{:?}",
            spawn.text
        );
        let target = spawn
            .metadata
            .target
            .first()
            .context("spawn row has no action target")?
            .id
            .clone();

        // Start a child turn and stream a message delta while viewing Main.
        let child_scope = InvocationScope::new(child_owner, "exchange-parent");
        let child_turn_id = child_scope.turn_id()?;
        let turn_start = ProviderEvent::Turn {
            thread_id: thread_id.clone(),
            turn_id: child_turn_id.clone(),
            event: TurnEvent::Started(TurnStarted {
                started_at_ms: 150,
                native_turn_id: None,
            }),
        };
        let change = child
            .observe(
                &NativeEventSource {
                    binding_id: binding.clone(),
                    sequence: EventSequence::new(3),
                },
                &child_scope.clone().into(),
                &turn_start,
                150,
            )?
            .expect("turn start change");
        let patch =
            presentation.publish_observed_child(&child, Some((child_turn_id.clone(), change)))?;
        assert!(!patch.operation.iter().any(
            |op| matches!(op, TimelineOperation::Replace { entry, .. } if entry.id == "exchange-parent")
        ));

        let item_id = ItemId::new("msg-1")?;
        let msg_start = ProviderEvent::Item {
            thread_id: thread_id.clone(),
            turn_id: child_turn_id.clone(),
            item_id: item_id.clone(),
            event: ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                text: Arc::new("First clue".into()),
                classification: MessageClassification::Known(AgentMessageRole::Response),
            })),
        };
        let change = child
            .observe(
                &NativeEventSource {
                    binding_id: binding.clone(),
                    sequence: EventSequence::new(4),
                },
                &child_scope.clone().into(),
                &msg_start,
                200,
            )?
            .expect("message start change");
        let delta_patch =
            presentation.publish_observed_child(&child, Some((child_turn_id.clone(), change)))?;
        assert!(
            delta_patch.is_empty(),
            "child prose delta while viewing Main must emit no patch: {delta_patch:?}"
        );
        // Main transcript must never embed child prose inline inside Thought.
        let main_text = presentation
            .snapshot(&document)?
            .block
            .iter()
            .flat_map(|block| block.text.rows())
            .collect::<Vec<_>>()
            .join("\n");
        assert!(main_text.contains("Agents ·"), "{main_text}");
        assert!(!main_text.contains("First clue"), "{main_text}");

        let action = presentation.action(DocumentInput {
            document: document.clone(),
            revision: captured.revision,
            view,
            sequence: InputSequence(2),
            action: "activate".into(),
            block: spawn_id,
            position: forge_buffer::block::TextPosition { row: 0, column: 0 },
            target: Some(target),
        })?;
        let TranscriptAction::AgentExchange {
            session_id,
            exchange_id,
        } = action
        else {
            panic!("expected native spawn navigation, got {action:?}");
        };
        assert_eq!(session_id, history_key);
        assert_eq!(exchange_id, "exchange-parent");

        // SelectAgent opens the live child from the flat side store without saved history.
        presentation.dispatch(PresentationRequest::SelectAgent {
            document: document.clone(),
            sequence: 3,
            run_id: Some(session_id),
            exchange_id: Some(exchange_id),
        })?;
        let child_text = presentation
            .snapshot(&document)?
            .block
            .iter()
            .flat_map(|block| block.text.rows())
            .collect::<Vec<_>>()
            .join("\n");
        assert!(child_text.contains("First clue"), "{child_text}");

        // Streaming another delta while SelectAgent is open updates the scoped child view live.
        let msg_delta = ProviderEvent::Item {
            thread_id: thread_id.clone(),
            turn_id: child_turn_id.clone(),
            item_id,
            event: ItemEvent::Message {
                event: MessageItemEvent::Delta(" and second clue".into()),
            },
        };
        let change = child
            .observe(
                &NativeEventSource {
                    binding_id: binding.clone(),
                    sequence: EventSequence::new(5),
                },
                &child_scope.clone().into(),
                &msg_delta,
                250,
            )?
            .expect("message delta change");
        let scoped_patch =
            presentation.publish_observed_child(&child, Some((child_turn_id.clone(), change)))?;
        assert!(
            !scoped_patch.is_empty(),
            "active SelectAgent view must advance revision on live child deltas"
        );
        let child_text = presentation
            .snapshot(&document)?
            .block
            .iter()
            .flat_map(|block| block.text.rows())
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            child_text.contains("First clue and second clue"),
            "{child_text}"
        );

        // Return to Main and finish the child; Agents summary updates in place without parent Replace.
        presentation.dispatch(PresentationRequest::SelectAgent {
            document: document.clone(),
            sequence: 4,
            run_id: None,
            exchange_id: None,
        })?;
        let child_address = TurnAddress {
            scope: child_scope.clone(),
            thread_id: thread_id.clone(),
            turn_id: child_turn_id.clone(),
        };
        let crate::provider::HarnessEvent::Native {
            event: turn_done, ..
        } = crate::turn::test_support::completed_event(
            &child_address,
            TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            500,
        )
        else {
            unreachable!("fixture builds native completion");
        };
        child.observe(
            &NativeEventSource {
                binding_id: binding.clone(),
                sequence: EventSequence::new(6),
            },
            &child_scope.into(),
            turn_done.as_ref(),
            500,
        )?;
        let finished_event = ProviderEvent::Agent {
            agent_id,
            event: AgentEvent::Lifecycle {
                event: AgentLifecycleEvent::Finished {
                    agent: Arc::new(description),
                    outcome: AgentOutcome::Completed,
                },
            },
        };
        child.observe(
            &NativeEventSource {
                binding_id: binding,
                sequence: EventSequence::new(7),
            },
            &parent_scope.into(),
            &finished_event,
            500,
        )?;
        let finish_patch = presentation.publish_observed_child(&child, None)?;
        assert!(finish_patch.operation.iter().any(
            |op| matches!(op, TimelineOperation::AgentSummaries { entry_id, .. } if entry_id == "exchange-parent")
        ));
        assert!(!finish_patch.operation.iter().any(
            |op| matches!(op, TimelineOperation::Replace { entry, .. } if entry.id == "exchange-parent")
        ));
        let main_text = presentation
            .snapshot(&document)?
            .block
            .iter()
            .flat_map(|block| block.text.rows())
            .collect::<Vec<_>>()
            .join("\n");
        assert!(main_text.contains("Agents · ✓ 1/1"), "{main_text}");
        assert!(!main_text.contains("First clue"), "{main_text}");
        Ok(())
    }

    #[test]
    fn sync_omits_status_snapshot_when_status_revision_is_unchanged() -> Result<()> {
        let mut presentation = SessionPresentation::new("omit-status".into());
        presentation.initialize_with_status(
            Vec::new(),
            Some(crate::timeline::StatusState {
                id: "omit-status:status".into(),
                status: SessionPhase::Working {
                    started_at_ms: Some(1_000),
                    duration_ms: 0,
                    activity: crate::session::state_machine::WorkflowActivity::Working,
                    reasoning_summary: None,
                    running_tool: None,
                    execution: None,
                },
                status_thoughts: false,
                agents: Vec::new(),
                checks: None,
            }),
        )?;
        let document = DocumentId("omit-status-doc".into());
        let opened = presentation.open(
            document.clone(),
            ViewId("omit-status-view".into()),
            WidthProfile::default(),
        )?;
        let initial_rev = opened.status.revision;
        let first_sync = presentation.sync(&document, opened.transcript.revision)?;
        assert!(first_sync.status.is_none());
        presentation.update_live(None, SessionPhase::Idle, false)?;
        let second_sync = presentation.sync(&document, opened.transcript.revision)?;
        let updated = second_sync.status.context("changed status must be sent")?;
        assert!(updated.revision > initial_rev);
        let third_sync = presentation.sync(&document, opened.transcript.revision)?;
        assert!(third_sync.status.is_none());
        Ok(())
    }

    #[test]
    fn refresh_tool_lifecycle_updates_completed_tool_with_output_snapshot_in_place() -> Result<()> {
        use forge_provider_api::{
            InspectableArguments, ItemCompletion, ItemEvent, ItemId, ItemStart, ProviderEvent,
            ToolCompletion, ToolDescriptor, ToolItemEvent, ToolOutcome,
        };

        let mut exchange = crate::storage::test::running_exchange("tool-complete-in-place");
        let address = crate::turn::test_support::address(&exchange, "turn");
        let item = ItemId::new("cmd")?;
        let scope = address.scope.clone().into();
        exchange.start_turn(address.clone(), 100)?;
        exchange.observe_provider_evidence(
            &scope,
            &ProviderEvent::Item {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                item_id: item.clone(),
                event: ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                    semantics: Default::default(),
                    name: "shell".into(),
                    title: "cargo check".into(),
                    arguments: InspectableArguments::empty(),
                })),
            },
            110,
            Vec::new(),
        )?;
        exchange.observe_provider_evidence(
            &scope,
            &ProviderEvent::Item {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                item_id: item.clone(),
                event: ItemEvent::Tool {
                    event: ToolItemEvent::ExecutionStarted,
                },
            },
            120,
            Vec::new(),
        )?;
        let clock = Arc::new(ManualClock(std::sync::atomic::AtomicI64::new(150)));
        let mut presentation =
            SessionPresentation::with_clock(exchange.session_id.clone(), clock.clone());
        let document = DocumentId("tool-complete-doc".into());
        presentation.initialize(Vec::new())?;
        presentation.update_live(Some(exchange.clone()), SessionPhase::Idle, false)?;
        presentation.open(
            document.clone(),
            ViewId("tool-complete-view".into()),
            WidthProfile::default(),
        )?;
        exchange.observe_provider_evidence(
            &scope,
            &ProviderEvent::Item {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                item_id: item.clone(),
                event: ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
                    outcome: ToolOutcome::Succeeded,
                    descriptor: None,
                    output: Some("Finished dev profile".into()),
                    changes: Default::default(),
                })),
            },
            2_120,
            Vec::new(),
        )?;
        let call = crate::turn::ToolAddress {
            turn: address,
            item_id: item,
        };
        let open = presentation.open.as_mut().context("open transcript")?;
        let blocks = refresh_tool_lifecycle(
            open,
            &exchange.id,
            &exchange,
            &call,
            &WidthProfile::default(),
            2_120,
            HeadingDisplay::default(),
        )?
        .context("completed tool with output snapshot should update in place")?;
        assert!(blocks[0].metadata.clocks.is_empty());
        assert!(blocks[0].text.wire_rows()[0].contains("2s"), "{:?}", blocks[0].text.wire_rows());
        assert!(blocks[1].metadata.clocks.is_empty());
        assert!(blocks[1].text.wire_rows()[0].contains("1/1"), "{:?}", blocks[1].text.wire_rows());
        Ok(())
    }

    #[test]
    fn begin_visible_tool_group_activates_multi_turn_exchange_in_place() -> Result<()> {
        use forge_provider_api::{
            InspectableArguments, ItemEvent, ItemId, ItemStart, ProviderEvent, ToolDescriptor,
            ToolItemEvent,
        };

        let mut exchange = crate::storage::test::running_exchange("multi-turn-first-group");
        let turn1 = crate::turn::test_support::address(&exchange, "turn-1");
        let turn2 = crate::turn::test_support::address(&exchange, "turn-2");
        exchange.start_turn(turn1.clone(), 100)?;
        let crate::provider::HarnessEvent::Native {
            event: turn1_done, ..
        } = crate::turn::test_support::completed_event(
            &turn1,
            forge_provider_api::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            150,
        )
        else {
            unreachable!("fixture builds native completion");
        };
        exchange.observe_provider_evidence(
            &turn1.scope.clone().into(),
            turn1_done.as_ref(),
            150,
            Vec::new(),
        )?;
        exchange.start_turn(turn2.clone(), 200)?;
        let clock = Arc::new(ManualClock(std::sync::atomic::AtomicI64::new(250)));
        let mut presentation =
            SessionPresentation::with_clock(exchange.session_id.clone(), clock.clone());
        let document = DocumentId("multi-turn-doc".into());
        presentation.initialize(Vec::new())?;
        presentation.update_live(Some(exchange.clone()), SessionPhase::Idle, false)?;
        presentation.open(
            document.clone(),
            ViewId("multi-turn-view".into()),
            WidthProfile::default(),
        )?;
        let item = ItemId::new("cmd-2")?;
        let scope = turn2.scope.clone().into();
        exchange.observe_provider_evidence(
            &scope,
            &ProviderEvent::Item {
                thread_id: turn2.thread_id.clone(),
                turn_id: turn2.turn_id.clone(),
                item_id: item.clone(),
                event: ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                    semantics: Default::default(),
                    name: "shell".into(),
                    title: "cargo test".into(),
                    arguments: InspectableArguments::empty(),
                })),
            },
            260,
            Vec::new(),
        )?;
        exchange.observe_provider_evidence(
            &scope,
            &ProviderEvent::Item {
                thread_id: turn2.thread_id.clone(),
                turn_id: turn2.turn_id.clone(),
                item_id: item.clone(),
                event: ItemEvent::Tool {
                    event: ToolItemEvent::ExecutionStarted,
                },
            },
            270,
            Vec::new(),
        )?;
        let call = crate::turn::ToolAddress {
            turn: turn2,
            item_id: item,
        };
        let open = presentation.open.as_mut().context("open transcript")?;
        assert_eq!(exchange.turn.len(), 2);
        let change = begin_visible_tool_group(
            open,
            &exchange.id,
            &exchange,
            &call,
            &WidthProfile::default(),
            300,
            HeadingDisplay::default(),
        )?;
        assert!(
            matches!(change, Some(TranscriptChange::ActivateActivity { .. })),
            "expected in-place ActivateActivity for multi-turn exchange"
        );
        Ok(())
    }
}
