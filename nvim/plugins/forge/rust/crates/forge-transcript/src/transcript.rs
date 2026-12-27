mod layout;
mod node;

use layout::{Layout, reflow_saved};
pub use node::{NodePage, SavedNode};
use node::{saved_group, summary_heading};

use std::collections::{HashMap, HashSet, VecDeque};
use std::sync::{Arc, Weak};

use crate::error::{Context, Result, ensure};
use forge_buffer::identity::{
    BlockId, DocumentId, DocumentRevision, InputSequence, TargetId, ViewId,
};
use forge_buffer::input::DocumentInput;
use forge_buffer::patch::{BufferPatch, BufferSnapshot};
use forge_buffer::view::DocumentViews;
use forge_buffer::width::WidthProfile;

use forge_buffer::block::{BufferBlock, DiffGap, GapExpansion};
use forge_buffer::identity::FoldId;
use forge_buffer::node::NodeKind;
use forge_buffer::sequence::SequenceEdit;
use forge_exchange::Exchange;
use forge_exchange::agent::ChildHistoryKey;
use forge_exchange::timeline::{TimelineEntry, compaction::compaction_detail};
use forge_history::activity::{DisplayKind, DisplayOrder};

use crate::TranscriptError;
use crate::entry::EntryResources;
use crate::history::entry::{DocumentPage, render_committed_compaction, summary_page};
use crate::history::{SavedBodyPrefix, SavedHistory, render_summary, render_text, saved_response_window};
use crate::nodes::NodeRequest;
use crate::render::{EntrySource, RenderedEntry, RenderedMessage};
use crate::saved::{DocumentBodyPage, DocumentTextBody, DocumentTextRole};
use crate::sections::SectionRequest;
use crate::source_excerpt::ExcerptCache;
use crate::tool_output::INITIAL_INLINE_BYTES;
use crate::action::TranscriptAction;
use crate::entry_document::{EntryDocument, TranscriptChange, TranscriptEntry};
use crate::identity::{DisplayId, DisplayRegistry};
use crate::input_rows::{InputRows, PendingInputRows};
use crate::output_document::{OutputDocument, OutputPage};
use crate::sections::VisibleSections;
use crate::source_excerpt::MarkdownSyntax;
use crate::update::{
    TimelineOperation, TimelineView, TranscriptEdits, apply_edits, settle_departed_responses,
    stage_child, update_entry,
};

const MAX_PENDING_BYTES: usize = 2 * 1024 * 1024;
/// Pair the original navigation input with the closest available prompt.
#[derive(serde::Serialize)]
pub struct PromptNavigation {
    input: DocumentInput,
    anchor: Option<forge_buffer::block::BlockAnchor>,
}

/// Choose what part of the tool output must be rendered again.
pub(crate) enum InlineOutputChange {
    /// Reuse already loaded rows when expanding the same output.
    Expansion(bool),
    /// Replace the previous output rows.
    Replacement,
}

/// Track whether a source has started analysis or received its highlights.
#[derive(Eq, PartialEq)]
pub(crate) enum HighlightState {
    Running,
    Ready,
}

/// State of one open transcript shared by its attached editor views.
pub struct Transcript {
    pub diff: crate::diff_view::TranscriptDiffs,
    pub status: crate::status::StatusDocument,
    pub(crate) input_rows: InputRows,
    pub entry: HashMap<String, crate::entry::EntryState>,
    pub(crate) unsettled_exchange: Vec<String>,
    pub(crate) highlight_state: HashMap<TargetId, HighlightState>,
    highlight_worker: Weak<()>,
    pub excerpts: crate::source_excerpt::ExcerptCache,
    pub syntax: HashMap<TargetId, crate::source_excerpt::MarkdownSyntax>,
    pub selected_child: Option<crate::agent::SelectedChild>,
    pub history: Option<crate::history::SavedHistory>,
    pub action: HashMap<TargetId, crate::action::TranscriptAction>,
    pub status_refresh_pending: bool,
    published_status_revision: Option<DocumentRevision>,
    pub display: DisplayRegistry,
    views: DocumentViews,
    last_width: WidthProfile,
    pub transcript: EntryDocument,
    pub sections: VisibleSections,
    transcript_id: DocumentId,
    output: HashMap<DocumentId, OutputDocument>,
    failure: Option<String>,
    selection_sequence: u64,
    section_refresh_pending: bool,
    pending: VecDeque<(BufferPatch, usize)>,
    pending_bytes: usize,
    input: HashMap<ViewId, InputSequence>,
}

impl Transcript {
    /// Create a transcript with the first view's layout width.
    pub fn new(
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
        transcript: EntryDocument,
        display: DisplayRegistry,
    ) -> Result<Self> {
        let mut views = DocumentViews::default();
        views.open(view.clone(), width.clone())?;
        let mut transcript = transcript;
        let mut sections = VisibleSections::new(&mut transcript, document.clone())?;
        sections.register(view.clone());
        Ok(Self {
            diff: Default::default(),
            input_rows: Default::default(),
            status: crate::status::StatusDocument::new(&document)?,
            entry: HashMap::new(),
            unsettled_exchange: Vec::new(),
            highlight_state: HashMap::new(),
            highlight_worker: Weak::new(),
            excerpts: Default::default(),
            syntax: HashMap::new(),
            selected_child: None,
            history: None,
            action: HashMap::new(),
            status_refresh_pending: false,
            published_status_revision: None,
            display,
            views,
            last_width: width,
            transcript,
            sections,
            transcript_id: document,
            selection_sequence: 0,
            output: HashMap::new(),
            pending: VecDeque::new(),
            pending_bytes: 0,
            section_refresh_pending: false,
            input: HashMap::from([(view, InputSequence(0))]),
            failure: None,
        })
    }

    /// Get the identity shared by the transcript's editor views.
    pub fn id(&self) -> &DocumentId {
        &self.transcript_id
    }

    /// Check whether the selected transcript can load an older saved page.
    pub fn history_pending(&self) -> bool {
        self.scoped_saved_history()
            .is_some_and(|history| history.before.is_some())
    }

    /// Get the width shared by the currently attached views.
    pub fn width(&self) -> &WidthProfile {
        self.views.profile().unwrap_or(&self.last_width)
    }

    /// Get the width used to render the current rows.
    pub(crate) fn rendered_width(&self) -> &WidthProfile {
        &self.last_width
    }
    /// Update saved input state before filtering the rendered timeline changes.
    pub fn update_input_history(
        &mut self,
        timeline: &TimelineView<'_>,
        operations: &[TimelineOperation],
        settled: &HashSet<String>,
    ) -> bool {
        self.input_rows
            .update_history(timeline, operations, settled)
    }

    /// Render changed pending input rows using the current timeline order.
    pub fn replace_pending_inputs(
        &mut self,
        timeline: &TimelineView<'_>,
        now: std::time::Instant,
        pending: Option<PendingInputRows>,
    ) -> Result<()> {
        let width = self.views.profile().unwrap_or(&self.last_width);
        self.input_rows
            .replace_pending(timeline, now, pending, width, &mut self.status)
    }

    /// Render current input rows after acceptance, consumption, resize or a timer wake.
    pub fn refresh_pending_inputs(
        &mut self,
        timeline: &TimelineView<'_>,
        now: std::time::Instant,
    ) -> Result<()> {
        let width = self.views.profile().unwrap_or(&self.last_width);
        self.input_rows
            .refresh(timeline, now, width, &mut self.status)
    }

    /// Get the delay until a deferred steering row becomes visible.
    pub fn activity_due_in_ms(&self, now: std::time::Instant) -> Option<u64> {
        self.input_rows.due_in_ms(now)
    }
    /// Check whether a source has already received its highlights.
    pub fn highlight_ready(&self, target: &TargetId) -> bool {
        self.highlight_state.get(target) == Some(&HighlightState::Ready)
    }

    /// Check whether a source was selected before so new sources can run first.
    pub fn highlight_running(&self, target: &TargetId) -> bool {
        self.highlight_state.get(target) == Some(&HighlightState::Running)
    }

    /// Record selection of a source before analyzing it outside the transcript lock.
    pub fn start_highlight(&mut self, target: TargetId) {
        self.highlight_state.insert(target, HighlightState::Running);
    }

    /// Mark the matched source highlighted after installing its result.
    pub fn complete_highlight(&mut self, target: TargetId) {
        self.highlight_state.insert(target, HighlightState::Ready);
    }

    /// Retain an analyzed Markdown source if another suggestion or excerpt page can open.
    pub fn complete_markdown_highlight(&mut self, source: MarkdownSyntax) {
        let more = self
            .transcript
            .document
            .block(&source.block)
            .is_some_and(|block| {
                let suggestion_pages = self.excerpts.has_suggestion(&source.block)
                    && block
                        .metadata
                        .section
                        .iter()
                        .any(|section| section.more && section.id.0 != source.block.0);
                suggestion_pages
                    || block
                        .metadata
                        .gaps
                        .iter()
                        .any(|gap| gap.id.starts_with("excerpt:"))
            });
        if more {
            self.complete_highlight(source.target);
        } else {
            self.syntax.remove(&source.target);
            self.highlight_state.remove(&source.target);
        }
    }

    /// Update suggestion sources for a file and invalidate any completed highlights.
    pub fn refresh_suggestions(
        &mut self,
        path: &str,
        source: Option<String>,
        applied: Option<&TargetId>,
    ) {
        let buffer = source.map(Arc::<str>::from);
        for job in self.syntax.values_mut() {
            let Some(proposal) = &job.suggestion else {
                continue;
            };
            if proposal.edit.path != path {
                continue;
            }
            job.refresh += 1;
            job.buffer = buffer.clone();
            job.applied = applied == Some(&proposal.target);
            if self.highlight_state.get(&job.target) == Some(&HighlightState::Ready) {
                self.highlight_state.remove(&job.target);
            }
        }
    }

    /// Claim the current document's highlight queue until the caller drops the token.
    pub fn reserve_highlight_worker(&mut self) -> Option<(DocumentId, Arc<()>)> {
        if self.highlight_worker.upgrade().is_some() {
            return None;
        }
        let token = Arc::new(());
        self.highlight_worker = Arc::downgrade(&token);
        Some((self.id().clone(), token))
    }

    /// Check whether the token still belongs to this document's highlight worker.
    pub fn owns_highlight_worker(&self, token: &Arc<()>) -> bool {
        self.highlight_worker.ptr_eq(&Arc::downgrade(token))
    }

    /// Check whether a scope selection follows the latest applied selection.
    pub fn selection_is_newer(&self, sequence: u64) -> bool {
        sequence > self.selection_sequence
    }

    /// Record the sequence of a scope selection that finished successfully.
    pub fn record_selection(&mut self, sequence: u64) {
        self.selection_sequence = sequence;
    }

    /// Render source changes into the visible document at the next flush.
    pub fn queue_section_refresh(&mut self) {
        self.section_refresh_pending = true;
    }

    /// Get the reason the transcript must be reopened.
    pub fn failure(&self) -> Option<&str> {
        self.failure.as_deref()
    }

    /// Mark the transcript for reopening after an edit fails to produce a consistent view.
    pub fn invalidate(&mut self, diagnostic: String) -> TranscriptError {
        self.pending.clear();
        self.pending_bytes = 0;
        self.failure = Some(diagnostic.clone());
        TranscriptError::RequiresReopen(diagnostic)
    }

    /// Open a tool output document for a retained call within this transcript.
    pub fn open_tool_output(
        &mut self,
        document: DocumentId,
        call: DisplayId,
    ) -> Result<BufferSnapshot> {
        ensure!(
            document != self.transcript_id && !self.output.contains_key(&document),
            "tool document identity is already used"
        );
        let tool = self
            .sections
            .nodes
            .tool
            .get(&call)
            .context("saved tool output is unavailable")?;
        let output = OutputDocument::new(document.clone(), tool.complete_snapshot())?;
        let snapshot = output.snapshot();
        self.output.insert(document, output);
        Ok(snapshot)
    }

    /// Get the current tool output frame if this document belongs to a retained call.
    pub fn tool_output_snapshot(&self, document: &DocumentId) -> Option<BufferSnapshot> {
        self.output.get(document).map(OutputDocument::snapshot)
    }

    /// Append the next available tool output page at the requested revision.
    pub fn demand_tool_output(
        &mut self,
        document: &DocumentId,
        revision: DocumentRevision,
    ) -> Result<OutputPage> {
        self.output
            .get_mut(document)
            .context("unknown tool output document")?
            .demand(revision)
    }

    /// Export the retained output to a file owned by the tool document.
    pub fn export_tool_output(&mut self, document: &DocumentId) -> Result<std::path::PathBuf> {
        self.output
            .get_mut(document)
            .context("unknown tool output document")?
            .export()
    }

    /// Check whether a tool output opened from this transcript has this document.
    pub fn has_tool_output(&self, document: &DocumentId) -> bool {
        self.output.contains_key(document)
    }

    /// Release one tool document and its export if it belongs to this transcript.
    pub fn close_tool_output(&mut self, document: &DocumentId) -> Result<bool> {
        let Some(output) = self.output.get_mut(document) else {
            return Ok(false);
        };
        output.close()?;
        self.output.remove(document);
        Ok(true)
    }

    /// Release owned tool documents and exports before closing the transcript.
    pub fn close_tool_outputs(&mut self) -> Result<()> {
        for output in self.output.values_mut() {
            output.close()?;
        }
        self.output.clear();
        Ok(())
    }

    /// Attach a view and report whether its width requires reflow.
    pub fn open_view(&mut self, view: ViewId, width: WidthProfile) -> Result<bool> {
        let reflow = self.views.open(view.clone(), width)?;
        self.sections.register(view.clone());
        self.input.entry(view).or_insert(InputSequence(0));
        Ok(reflow)
    }

    /// Update a view's width and report whether it owns a changed layout width.
    pub fn resize_view(&mut self, view: &ViewId, width: WidthProfile) -> Result<bool> {
        Ok(self.views.resize(view, width)?)
    }

    /// Retire a view and report whether a remaining view takes over the layout.
    pub fn close_view(&mut self, view: &ViewId) -> bool {
        self.input.remove(view);
        self.sections.close(&mut self.transcript, view);
        self.queue_section_refresh();
        self.views.close(view) && self.views.profile().is_some()
    }

    /// Resolve an input against the open document, preferring an expanded comparison's action.
    pub fn activate(&mut self, input: &DocumentInput) -> Result<TranscriptAction> {
        self.validate_input(input)?;
        let target = input
            .target
            .as_ref()
            .context("transcript input has no action")?;
        let action = self
            .diff
            .action(target)
            .or_else(|| self.action.get(target).cloned())
            .context("transcript target is not actionable")?;
        match action {
            TranscriptAction::SourceLine { url, prefix } => {
                let block = self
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
                Ok(TranscriptAction::Url {
                    url,
                    column: Some(input.position.column.saturating_sub(padding + prefix)),
                })
            }
            file @ TranscriptAction::File { .. } => {
                Ok(crate::diff_view::captured_file_action(self, &input.block).unwrap_or(file))
            }
            action => Ok(action),
        }
    }

    /// Admit a newer instruction from its view after checking the visible block and target.
    pub fn validate_input(&mut self, input: &DocumentInput) -> Result<()> {
        let document = &self.sections.document.document;
        ensure!(
            input.document == self.transcript_id && input.revision <= document.revision(),
            "transcript input revision changed"
        );
        let sequence = self
            .input
            .get_mut(&input.view)
            .context("unknown transcript view")?;
        ensure!(
            input.sequence > *sequence,
            "stale transcript input sequence"
        );
        let block = document
            .block(&input.block)
            .context("transcript input block disappeared")?;
        if input.revision == document.revision() {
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
            ensure!(
                can_activate_stale_target(input, block, &self.action),
                "transcript input revision changed"
            );
        }
        *sequence = input.sequence;
        Ok(())
    }

    /// Find the nearest prompt and leave Previous unanchored when older history is needed.
    pub fn navigate_prompt(
        &self,
        input: DocumentInput,
        previous: bool,
    ) -> Result<PromptNavigation> {
        let current = self
            .transcript
            .document
            .block_index(&input.block)
            .context("transcript block disappeared")?;
        let prompts = self
            .entry
            .values()
            .flat_map(|entry| &entry.prompt)
            .filter_map(|id| {
                self.transcript
                    .document
                    .block_index(id)
                    .map(|index| (index, id))
            });
        let selected = if previous {
            let before = prompts
                .clone()
                .filter(|(index, _)| *index < current)
                .max_by_key(|(index, _)| *index);
            if before.is_some() || self.history_pending() {
                before
            } else {
                prompts.min_by_key(|(index, _)| *index)
            }
        } else {
            prompts
                .clone()
                .filter(|(index, _)| *index > current)
                .min_by_key(|(index, _)| *index)
                .or_else(|| prompts.max_by_key(|(index, _)| *index))
        };
        Ok(PromptNavigation {
            input,
            anchor: selected.map(|(_, id)| forge_buffer::block::BlockAnchor {
                block: id.clone(),
                position: forge_buffer::block::TextPosition { row: 0, column: 0 },
            }),
        })
    }

    /// Capture the first visible document and mark the accompanying status as published.
    pub fn open_snapshots(&mut self) -> Result<(BufferSnapshot, BufferSnapshot)> {
        let transcript = self.sections.document.snapshot()?;
        let status = self.status.snapshot();
        self.published_status_revision = Some(status.revision);
        Ok((transcript, status))
    }

    /// Supply edits or a replacement snapshot and include status only when required.
    pub fn sync(
        &mut self,
        revision: DocumentRevision,
    ) -> Result<(
        Vec<&BufferPatch>,
        Option<BufferSnapshot>,
        Option<BufferSnapshot>,
    )> {
        let current = self.sections.document.document.revision();
        ensure!(
            revision <= current,
            "transcript revision is ahead of the current buffer"
        );
        let mut cursor = revision;
        let mut patch = Vec::new();
        for (candidate, _) in &self.pending {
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
            Some(self.sections.document.snapshot()?)
        };
        let revision = self.status.revision();
        let status = (snapshot.is_some() || self.published_status_revision != Some(revision))
            .then(|| self.status.snapshot());
        self.published_status_revision = Some(revision);
        Ok((patch, snapshot, status))
    }

    /// Reconcile a replacement scope with the canonical order of loaded history.
    fn reflow(
        &mut self,
        mut entries: Vec<TranscriptEntry>,
        revision: u64,
        saved: bool,
    ) -> Result<()> {
        if saved {
            entries.sort_by_key(|entry| {
                self.transcript
                    .entry_position(&entry.id)
                    .unwrap_or(usize::MAX)
            });
        }
        self.transcript.replace_scope(entries, revision)
    }

    /// Release a replaced or deleted entry's targets, syntax jobs and tool cursors.
    pub(crate) fn retire_resources(
        &mut self,
        id: &str,
        retained_syntax: &HashSet<TargetId>,
        retained_tools: &mut HashMap<DisplayId, crate::tool_output::ToolOutputView>,
    ) {
        let Some(previous) = self.entry.remove(id) else {
            return;
        };
        for target in previous.target {
            self.action.remove(&target);
            if !retained_syntax.contains(&target) {
                self.highlight_state.remove(&target);
            }
        }
        for target in previous.syntax {
            self.syntax.remove(&target);
            if !retained_syntax.contains(&target) {
                self.highlight_state.remove(&target);
            }
        }
        for call in previous.tool {
            if let Some(tool) = self.sections.nodes.tool.remove(&call) {
                retained_tools.insert(call, tool);
            }
        }
    }

    /// Update the rendered tool rows and their action targets together.
    pub(crate) fn render_inline_output(
        &mut self,
        call_id: &DisplayId,
        change: InlineOutputChange,
        limit: usize,
        now_ms: i64,
    ) -> Result<()> {
        let expanded = match change {
            InlineOutputChange::Expansion(expanded) => expanded,
            InlineOutputChange::Replacement => true,
        };
        let source = self
            .sections
            .nodes
            .tool
            .get_mut(call_id)
            .context("inline tool source is missing")?;
        let heading_id = BlockId(format!("{call_id}:tool"));
        let previous_heading = self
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
        let entry_id = source.entry_id().to_owned();
        let width = self.views.profile().unwrap_or(&self.last_width);
        let output = crate::inline::InlineOutput::new(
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
        let removed_chunks = self
            .transcript
            .document
            .block_index(&hidden_id)
            .context("inline hidden anchor is missing")?
            - self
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
            let block = self
                .transcript
                .document
                .block(&identity(chunk))
                .context("inline body is missing")?;
            retired_target.extend(block.metadata.target.iter().map(|target| target.id.clone()));
        }
        let previous_hidden = self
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
            .map(|chunk| output.body(chunk))
            .collect::<Result<Vec<_>>>()?;
        let hidden = output.hidden()?;
        let target = body
            .iter()
            .chain(std::iter::once(&hidden))
            .flat_map(|block| block.metadata.target.iter().map(|target| target.id.clone()))
            .collect::<Vec<_>>();
        let mut changes = vec![TranscriptChange::Block {
            block: heading.into(),
        }];
        if !body.is_empty() || first_chunk < removed_chunks {
            changes.push(TranscriptChange::ToolBody {
                entry_id: entry_id.clone(),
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
            block: hidden.into(),
        });
        if let Err(failure) = self.transcript.edit(changes) {
            return Err(self.invalidate(format!("{failure:#}")));
        }
        let node = format!("{call_id}:tool");
        if expanded {
            self.sections.nodes.tool_limit.insert(node, limit);
        } else {
            self.sections.nodes.tool_limit.remove(&node);
        }
        let entry = self
            .entry
            .get_mut(&entry_id)
            .context("inline output entry is missing")?;
        for retired in retired_target {
            self.action.remove(&retired);
            entry.target.remove(&retired);
        }
        for added in target {
            entry.target.insert(added.clone());
            self.action.insert(
                added,
                crate::action::TranscriptAction::Tool { call_id: *call_id },
            );
        }
        Ok(())
    }

    /// Render queued source changes into the visible document.
    pub fn flush(&mut self) -> Result<()> {
        if !self.section_refresh_pending {
            return Ok(());
        }
        self.section_refresh_pending = false;
        self.transcript.combine_section_changes();
        if let Some(failure) = &self.failure {
            return Err(TranscriptError::RequiresReopen(failure.clone()));
        }
        let patches = match self.sections.refresh(&mut self.transcript) {
            Ok(patches) => patches,
            Err(failure) => {
                return Err(self
                    .invalidate(format!("updating visible sections: {failure:#}"))
                    .into());
            }
        };
        for patch in patches {
            self.retain_patch(patch);
        }
        Ok(())
    }

    fn retain_patch(&mut self, patch: BufferPatch) {
        let bytes = estimate_patch_bytes(&patch);
        while self.pending.len() >= 64 || self.pending_bytes + bytes > MAX_PENDING_BYTES {
            let Some((_, removed)) = self.pending.pop_front() else {
                break;
            };
            self.pending_bytes -= removed;
        }
        if bytes <= MAX_PENDING_BYTES {
            self.pending_bytes += bytes;
            self.pending.push_back((patch, bytes));
        } else {
            self.pending.clear();
            self.pending_bytes = 0;
        }
    }

    /// Render the initial document without retaining the session's exchange records.
    pub fn open(
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
        timeline: &TimelineView<'_>,
        saved: Option<DocumentPage>,
        mut recent: Vec<String>,
    ) -> Result<Self> {
        let mut input_rows = InputRows::new(timeline.entries.iter().filter_map(|entry| {
            let TimelineEntry::Exchange { id, exchange, .. } = entry else {
                return None;
            };
            Some((id.as_str(), exchange.as_ref()))
        }));
        let mut layout = Layout::default();
        let mut excerpts = ExcerptCache::default();
        let history = saved
            .map(|page| layout.load_history(page, &mut input_rows, &mut excerpts, &mut recent));
        let mut display = DisplayRegistry::default();
        let saved_count = layout.blocks.len();
        layout.render_on_open(
            timeline,
            &width,
            history.is_some(),
            &recent,
            &mut display,
            &mut excerpts,
        )?;
        if history.is_some() && layout.blocks.len() > saved_count {
            let order_by_id: HashMap<_, _> = layout
                .entries
                .iter()
                .map(|entry| (entry.id.as_str(), entry.state.order))
                .collect();
            layout.blocks.sort_by_key(|row| {
                let order = order_by_id[row.id.as_str()];
                (order.is_none(), order)
            });
        }
        let blocks = EntryDocument::initialize(
            document.clone(),
            timeline.session_id.to_owned(),
            timeline.revision,
            layout.blocks,
        )?;
        let mut open = Self::new(document, view, width, blocks, display)?;
        let mut retained_tools = HashMap::new();
        for resources in layout.entries {
            resources.install(&mut open, &mut retained_tools);
        }
        open.excerpts = excerpts;
        open.unsettled_exchange = recent;
        open.history = history;
        open.input_rows = input_rows;
        Ok(open)
    }

    /// Rebuild the selected scope at the current width without reloading saved content.
    /// Report a width change so the session can refresh its pending input rows.
    pub fn redraw(
        &mut self,
        timeline: &TimelineView<'_>,
        child: Option<&crate::agent::ChildView<'_>>,
        unsettled: Vec<String>,
    ) -> Result<bool> {
        let width = self.width().clone();
        if &width != self.rendered_width() {
            reflow_saved(self, &width, timeline.now_ms)?;
        }
        let mut layout = Layout::default();
        layout.keep_saved_blocks(self, &width)?;
        self.unsettled_exchange = unsettled;
        if self.selected_child.is_none() {
            for entry in timeline.entries {
                if self.includes_live(entry) {
                    layout.render(self, timeline, &width, EntrySource::from(entry))?;
                }
            }
        } else if let Some(child) = child {
            // An incomplete run includes its own heading and frozen clock.
            if child.exchanges.is_empty() || child.unavailable_at_ms.is_some() {
                layout.render(self, timeline, &width, EntrySource::Child(child))?;
            } else {
                for exchange in child.exchanges {
                    layout.render(self, timeline, &width, EntrySource::standalone(exchange))?;
                }
            }
        }
        let saved = self.scoped_saved_history().is_some();
        self.reflow(std::mem::take(&mut layout.blocks), timeline.revision, saved)?;
        let mut retained_tools = HashMap::new();
        let history = self.scoped_saved_history();
        let replaced: Vec<_> = self
            .entry
            .keys()
            .filter(|id| !history.is_some_and(|history| history.entries.contains_key(*id)))
            .cloned()
            .collect();
        for id in replaced {
            self.retire_resources(&id, &Default::default(), &mut retained_tools);
        }
        for resources in layout.entries {
            resources.install(self, &mut retained_tools);
        }
        self.highlight_state.clear();
        let width_changed = self.last_width != width;
        self.last_width = width;
        self.queue_section_refresh();
        Ok(width_changed)
    }

    fn includes_live(&self, entry: &TimelineEntry) -> bool {
        let Some(history) = &self.history else {
            return true;
        };
        if entry.exchange().is_some() {
            return true;
        }
        let id = entry.id();
        !history.entries.contains_key(&id) && self.transcript.entry_position(&id).is_some()
    }

    /// Recalculate recent responses only when content or a saved page could change that set.
    pub fn needs_response_window(
        &self,
        timeline: &TimelineView<'_>,
        operations: &[TimelineOperation],
    ) -> bool {
        (self.history.is_some() && operations.is_empty())
            || operations
                .iter()
                .any(|operation| operation.changes_responses(timeline))
    }

    /// Render changed rows and commit the visible edits as a single revision.
    pub fn update<'operation>(
        &mut self,
        timeline: &TimelineView<'_>,
        base_revision: u64,
        operations: impl Iterator<Item = &'operation TimelineOperation>,
        unsettled: Option<&[String]>,
    ) -> Result<()> {
        let width = self.width().clone();
        let mut edits = TranscriptEdits::default();
        settle_departed_responses(self, unsettled, &mut edits.changed);
        for operation in operations {
            update_entry(self, timeline, operation, &width, &mut edits)?;
        }
        apply_edits(self, timeline, base_revision, &width, edits)
    }

    /// Apply a child message or tool append without rebuilding its siblings.
    /// Reject changes that require rebuilding the selected scope.
    pub fn update_child(
        &mut self,
        timeline: &TimelineView<'_>,
        base_revision: u64,
        exchange: &Exchange,
        change: &forge_exchange::ExchangeChange,
    ) -> Result<()> {
        let width = self.width().clone();
        let mut edits = TranscriptEdits::default();
        stage_child(self, timeline, exchange, change, &width, &mut edits)?;
        apply_edits(self, timeline, base_revision, &width, edits)
    }

    /// Install an in-memory standalone compaction in Main and refresh its open body.
    pub fn update_compaction(
        &mut self,
        row_id: i64,
        display_at_ms: i64,
        compaction: &forge_provider_api::Compaction,
    ) -> Result<bool> {
        let Some(history) = self.scoped_saved_history() else {
            return Ok(false);
        };
        if self.failure().is_some() {
            return Ok(false);
        }
        let detail = compaction_detail(compaction);
        let detail = detail.as_deref().unwrap_or_default().as_bytes();
        let summary = compaction
            .result
            .summary_content
            .as_deref()
            .unwrap_or_default()
            .as_bytes();
        let has_body = !detail.is_empty() || !summary.is_empty();
        let Some(mut heading) =
            render_committed_compaction(self.width(), row_id, compaction, has_body)?
        else {
            return Ok(false);
        };
        heading.order = Some(DisplayOrder(display_at_ms, DisplayKind::Compaction, row_id));
        let id = heading.entry.id.clone();
        let reload = has_body
            && self.sections.expansion(&id) == Some(true)
            && history.body.contains_key(&id);
        self.replace_saved_entry(heading)?;
        if reload {
            self.install_summary_page(&id, Vec::new(), summary_page(detail, summary))?;
        }
        Ok(true)
    }

    /// Replace the displayed summary and remember its prefix for the next page.
    pub fn install_summary_page(
        &mut self,
        identity: &str,
        mut bytes: Vec<u8>,
        page: DocumentBodyPage,
    ) -> Result<()> {
        let heading_id = BlockId(identity.to_owned());
        let summary_id = BlockId(format!("{identity}:summary"));
        let previous = self
            .transcript
            .document
            .block(&summary_id)
            .context("retained summary body is missing")?;
        bytes.extend_from_slice(&page.bytes);
        let text = DocumentBodyPage::visible_text(&bytes, page.next_offset.is_some())?;
        let width = self.width();
        let rendered = render_summary(previous, text, width, &self.excerpts)?;
        let mut heading = self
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
        self.replace_message(rendered.into(), Some(heading))?;
        let history = self.history.as_mut().expect("saved history is open");
        history.body.insert(
            identity.to_owned(),
            SavedBodyPrefix {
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

    /// Get the loaded parent history when the transcript shows the parent.
    pub fn scoped_saved_history(&self) -> Option<&SavedHistory> {
        self.history
            .as_ref()
            .filter(|_| self.selected_child.is_none())
    }

    /// Extend the live response window with visible, saved exchanges in newest-first order.
    pub fn recent_response_window(&self, live: Vec<String>) -> Vec<String> {
        let Some(history) = self.history.as_ref() else {
            return live;
        };
        saved_response_window(
            live,
            self.transcript.entry_ids().rev().filter_map(|id| {
                if !history.entries.contains_key(id) {
                    return None;
                }
                self.entry
                    .get(id)?
                    .response_exchange
                    .map(|response| (id, response))
            }),
        )
    }

    /// Replace Main's saved rows while retaining live entries and expanded folds.
    pub fn refresh_history(&mut self, page: DocumentPage, recent: Vec<String>) -> Result<()> {
        let history = self.history.as_mut().context("saved history is not open")?;
        if self.selected_child.is_some() {
            // The child took over the buffer. Main's block resources no longer exist.
            history.entries.clear();
            history.body.clear();
            history.text_body.clear();
        } else {
            let current: HashSet<_> = page
                .entries
                .iter()
                .map(|row| row.entry.id.as_str())
                .collect();
            let removed: Vec<_> = history
                .entries
                .keys()
                .filter(|id| !current.contains(id.as_str()))
                .cloned()
                .collect();
            for id in removed {
                self.remove_saved_entry(&id)?;
            }
        }
        self.install_page(page, recent)
    }

    /// Install saved rows alongside existing entries and advance the cursor after the edit.
    pub fn install_page(&mut self, mut page: DocumentPage, recent: Vec<String>) -> Result<()> {
        self.history.as_ref().context("saved history is not open")?;
        let unsettled = page.settle_responses(recent);
        for row in page.entries {
            self.replace_saved_entry(row)?;
        }
        if self.selected_child.is_none() {
            self.queue_section_refresh();
        }
        self.unsettled_exchange = unsettled;
        self.history
            .as_mut()
            .expect("saved page has a history")
            .before = page.before;
        Ok(())
    }

    /// Replace a saved entry and record the exact folds loaded with it.
    pub fn install_saved_entry(
        &mut self,
        mut row: RenderedEntry,
        folds: HashSet<FoldId>,
    ) -> Result<()> {
        let id = row.entry.id.clone();
        let history = self.history.as_ref().context("saved history is not open")?;
        // An exchange newly entering saved history keeps its live response open.
        if history.entries.contains_key(&id) && !self.unsettled_exchange.contains(&id) {
            row.settle_responses();
        }
        self.replace_saved_entry(row)?;
        let history = self.history.as_mut().expect("saved entry has a history");
        if folds.is_empty() {
            history.expanded.remove(&id);
        } else {
            history.expanded.insert(id, folds);
        }
        Ok(())
    }

    pub fn replace_saved_entry(&mut self, mut rendered: RenderedEntry) -> Result<()> {
        let id = rendered.entry.id.clone();
        let replaces = self.transcript.entry_position(&id).is_some();
        let history = self.history.as_ref().context("saved history is not open")?;
        let settling = replaces && !history.entries.contains_key(&id);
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
        let local = rendered
            .source_session
            .as_deref()
            .is_some_and(|source| self.transcript.session_id() == Some(source));
        let width = self.width();
        for block in &mut rendered.entry.block {
            let Some(body) = rendered.text_body.get_mut(&block.id) else {
                continue;
            };
            let retained = history
                .text_body
                .get(&block.id)
                .is_some_and(|previous| body.retain_prefix(previous));
            let has_suggestion = self.excerpts.has_suggestion(&block.id);
            let rendered_suggestion = rendered.suggestion.contains_key(&block.id);
            if !retained
                && (!replaces
                    || body.role == DocumentTextRole::Prompt
                    || (rendered_suggestion && !has_suggestion))
            {
                continue;
            }
            let body = &rendered.text_body[&block.id];
            let prompt = if local
                && body.role == DocumentTextRole::Response
                && !body.has_more()
                && !has_suggestion
            {
                saved_prompt(&rendered.text_body, &id)?
            } else {
                None
            };
            let message: RenderedMessage =
                render_text(block, body, width, &self.excerpts, prompt)?.into();
            for target in &block.metadata.target {
                rendered.action.remove(&target.id);
            }
            rendered
                .syntax
                .remove(&TargetId(format!("{}:markdown-syntax", block.id.0)));
            rendered.action.extend(message.action);
            rendered.syntax.extend(message.syntax);
            if let Some(source) = message.suggestion_source {
                rendered.suggestion.insert(block.id.clone(), source);
            }
            *block = message.block;
        }
        self.diff.overlay(
            &self.transcript,
            self.width(),
            self.rendered_width(),
            &mut rendered.entry.block,
            rendered.action.keys(),
        )?;
        let mut retained_syntax = HashSet::new();
        for block in &mut rendered.entry.block {
            let target = TargetId(format!("{}:markdown-syntax", block.id.0));
            if let Some(syntax) = rendered.syntax.get(&target)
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
        for block in &rendered.entry.block {
            if let Some(node) = &block.metadata.node {
                unloaded_nodes.remove(&node.id);
            }
            for fold in &block.metadata.fold {
                unloaded_nodes.remove(&fold.id);
            }
        }
        self.input_rows
            .retain_summary_inputs(&id, &rendered.entry.block);
        let resources = EntryResources::take(&mut rendered);
        if !replaces {
            let index = self.transcript.insertion_index(|existing| {
                self.entry
                    .get(existing)
                    .and_then(|entry| entry.order)
                    .is_some_and(|order| Some(order) <= resources.state.order)
            });
            self.transcript
                .insert_history(index, vec![rendered.entry])?;
        } else {
            self.transcript.replace_entries(vec![rendered.entry])?;
        }
        for node in unloaded_nodes {
            if settling {
                self.sections.nodes.retire(&node.0);
            } else {
                self.sections.nodes.release_source(&node.0);
            }
        }
        if let Some(previous) = self.entry.get(&id) {
            for target in &previous.target {
                if !resources.action.contains_key(target) {
                    self.diff.retire(target);
                }
            }
        }
        let mut retained_tools = HashMap::new();
        self.retire_resources(&id, &retained_syntax, &mut retained_tools);
        let expanded_tools: Vec<_> = resources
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
                        .unwrap_or(crate::tool_output::INITIAL_INLINE_BYTES);
                    (call, limit)
                })
            })
            .collect();
        resources.install(self, &mut retained_tools);
        self.excerpts.retain_suggestions(rendered.suggestion);
        let history = self.history.as_mut().context("saved history is not open")?;
        for block in previous_blocks {
            if !rendered.text_body.contains_key(&block) {
                self.excerpts.retire_suggestion(&block);
            }
            history.text_body.remove(&block);
            history.body.remove(&block.0);
        }
        if settling {
            self.display.retire_entry(&id);
        }
        history.entries.insert(id, rendered.source_session);
        history.text_body.extend(rendered.text_body);
        for (call, limit) in expanded_tools {
            self.render_inline_output(&call, InlineOutputChange::Expansion(true), limit, 0)?;
        }
        Ok(())
    }

    pub fn remove_saved_entry(&mut self, id: &str) -> Result<bool> {
        let Some(history) = self
            .history
            .as_mut()
            .filter(|history| history.entries.contains_key(id))
        else {
            return Ok(false);
        };
        let Some(index) = self.transcript.entry_position(id) else {
            return Ok(false);
        };
        for block in self.transcript.source_entry(id)?.block {
            self.excerpts.retire_suggestion(&block.id);
            history.text_body.remove(&block.id);
            history.body.remove(&block.id.0);
        }
        self.transcript.edit(vec![TranscriptChange::Remove {
            index,
            id: id.to_owned(),
        }])?;
        self.input_rows.retire_summary_inputs(id);
        history.entries.remove(id);
        history.expanded.remove(id);
        self.sections.retire_entry(id);
        if let Some(previous) = self.entry.get(id) {
            for target in previous.target.iter().chain(&previous.syntax) {
                self.diff.retire(target);
            }
        }
        self.retire_resources(id, &Default::default(), &mut HashMap::new());
        Ok(true)
    }

    pub fn shows_child(
        &self,
        parent_exchange_id: &forge_provider_api::ExchangeId,
        history_key: &ChildHistoryKey,
    ) -> bool {
        self.selected_child.as_ref().is_some_and(|child| {
            &child.key == history_key && &child.parent_id == parent_exchange_id
        })
    }

    pub fn document_mut<'presentation>(
        slot: &'presentation mut Option<Self>,
        document: &DocumentId,
    ) -> Result<&'presentation mut Self> {
        let open = slot.as_mut().context("transcript is not open")?;
        ensure!(
            open.id() == document,
            "transcript document identity changed"
        );
        Ok(open)
    }

    /// Reject stale intent before requesting any saved content.
    pub fn admit_node(&self, request: &NodeRequest) -> Result<bool> {
        if !self.sections.admit(
            &request.view,
            request.sequence,
            &request.node,
            request.generation,
        )? {
            return Ok(false);
        }
        ensure!(
            (1..=8192).contains(&request.rows),
            "node row budget exceeds layout limits"
        );
        request.width.validate()?;
        Ok(true)
    }

    /// Capture just the fold or byte cursor that must remain current while reading.
    pub fn saved_node(&self, request: &NodeRequest) -> Option<SavedNode> {
        let history = self.scoped_saved_history()?;
        let node = &request.node;
        let (expanded, more) = request.intent();
        if !more && let Some(fold) = self.saved_fold(node, expanded) {
            return Some(fold);
        }
        if !expanded || (more && self.sections.expansion(node) == Some(false)) {
            return None;
        }
        if more
            && let Some(text) = history.text_body.get(&BlockId(node.clone()))
            && text.has_more()
        {
            return Some(SavedNode::Text(text.clone()));
        }
        self.summary_offset(node, more).map(SavedNode::Summary)
    }

    /// Install the selected source and update the visible sections in the same edit.
    pub fn apply_node(&mut self, request: NodeRequest, page: NodePage, now_ms: i64) -> Result<()> {
        let (expanded, more) = request.intent();
        if let Some((row, choices)) = page.fold {
            self.install_saved_entry(*row, choices)?;
        }
        if !expanded {
            self.update_saved_text(&request.node, None)?;
            self.release_saved_summary(&request.node)?;
        }
        self.expand_tool(&request.node, expanded, more, now_ms)?;
        let source_advanced = if let Some(text) = page.text {
            self.update_saved_text(&request.node, Some(text))?;
            true
        } else if let Some(summary) = page.summary {
            self.install_summary(&request.node, summary)?;
            true
        } else {
            more && self.sections.expansion(&request.node) != Some(false)
                && self.advance_suggestion(&request.node)?
        };
        self.sections.set_after_source_page(
            &mut self.transcript,
            SectionRequest {
                view: request.view,
                sequence: request.sequence,
                id: &request.node,
                expanded,
                more,
                page: Some((request.rows, request.width)),
            },
            source_advanced,
        )?;
        self.queue_section_refresh();
        Ok(())
    }

    /// Advance a reply's comparison without loading the surrounding exchange or consulting the worktree.
    fn advance_suggestion(&mut self, identity: &str) -> Result<bool> {
        let Some(id) = self.sections.nodes.anchor(identity).cloned() else {
            return Ok(false);
        };
        let Some(previous) = self.transcript.document.block(&id) else {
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
        if !self.excerpts.has_suggestion(&id) {
            return Ok(false);
        }
        let syntax = self
            .syntax
            .get(&TargetId(format!("{}:markdown-syntax", id.0)))
            .context("missing suggestion source")?;
        let message = syntax
            .message
            .as_deref()
            .context("missing suggestion reply")?;
        let prior = self.excerpts.advance_suggestion(&id, section.revision)?;
        let width = self.width();
        let result = crate::render::replace_message_block(
            previous,
            message,
            Some(syntax.role),
            syntax.indent,
            width,
            &self.excerpts,
        )
        .and_then(|rendered| self.replace_message(rendered, None));
        if let Err(error) = result {
            self.excerpts.restore_suggestion(&id, prior);
            return Err(error);
        }
        Ok(true)
    }

    fn release_saved_summary(&mut self, identity: &str) -> Result<()> {
        let Some(history) = self.history.as_mut() else {
            return Ok(());
        };
        if history.body.remove(identity).is_none() {
            return Ok(());
        }
        let heading = self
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
        let body = self
            .transcript
            .document
            .block(&BlockId(format!("{identity}:summary")))
            .context("retained summary body is missing")?;
        let mut block = body.clone();
        block.text = Default::default();
        block.metadata.decoration.clear();
        block.metadata.target.clear();
        self.replace_message(
            crate::render::RenderedMessage {
                block,
                action: HashMap::new(),
                syntax: HashMap::new(),
                message_tail: None,
                suggestion_source: None,
            },
            Some(heading),
        )?;
        Ok(())
    }

    fn expand_tool(&mut self, node: &str, expanded: bool, more: bool, now_ms: i64) -> Result<()> {
        let Some(call) = DisplayId::from_node(node) else {
            return Ok(());
        };
        if !self.sections.nodes.tool.contains_key(&call)
            || (!more && self.sections.expansion(node) == Some(expanded))
        {
            return Ok(());
        }
        let limit = if more {
            self.sections
                .nodes
                .tool_limit
                .get(node)
                .copied()
                .unwrap_or(INITIAL_INLINE_BYTES)
                .saturating_add(INITIAL_INLINE_BYTES)
        } else {
            INITIAL_INLINE_BYTES
        };
        self.render_inline_output(
            &call,
            InlineOutputChange::Expansion(expanded),
            limit,
            now_ms,
        )
    }

    fn saved_fold(&self, node: &str, expanded: bool) -> Option<SavedNode> {
        let history = self.history.as_ref()?;
        let exchange_id = self.sections.entry_for_node(node)?;
        if !history.entries.contains_key(exchange_id) {
            return None;
        }
        match self.sections.nodes.kind(node)? {
            // The outer exchange already loaded nested commentary and tool groups.
            NodeKind::Exchange => {}
            NodeKind::Group if saved_group(node, exchange_id) => {}
            _ => return None,
        }
        let fold = FoldId(node.to_owned());
        let mut choices = history
            .expanded
            .get(exchange_id)
            .cloned()
            .unwrap_or_default();
        let changed = if expanded {
            choices.insert(fold)
        } else {
            choices.remove(&fold)
        };
        changed.then(|| SavedNode::Fold {
            exchange: exchange_id.to_owned(),
            choices,
        })
    }

    fn update_saved_text(&mut self, node: &str, next: Option<DocumentTextBody>) -> Result<()> {
        let id = BlockId(node.to_owned());
        let Some(history) = self.history.as_mut() else {
            return Ok(());
        };
        let Some(source) = history.text_body.get_mut(&id) else {
            return Ok(());
        };
        if let Some(next) = next {
            *source = next;
        } else if !source.release_prefix() {
            return Ok(());
        }
        if source.role == DocumentTextRole::Response && source.has_more() {
            self.excerpts.retire_suggestion(&id);
        }
        let history = self
            .history
            .as_ref()
            .expect("authored body has saved history");
        let source = &history.text_body[&id];
        let previous = self
            .transcript
            .document
            .block(&id)
            .context("authored body is missing")?;
        let exchange_id = self
            .transcript
            .entry_for_block(&id)
            .context("authored body has no exchange")?;
        let local = history
            .entries
            .get(exchange_id)
            .and_then(Option::as_deref)
            .is_some_and(|session| self.transcript.session_id() == Some(session));
        let prompt = if local && source.role == DocumentTextRole::Response && !source.has_more() {
            saved_prompt(&history.text_body, exchange_id)?
        } else {
            None
        };
        let completed_opening = (local
            && !source.has_more()
            && source.role == DocumentTextRole::Prompt
            && id.0 == format!("{exchange_id}:prompt"))
        .then(|| exchange_id.to_owned());
        let rendered = render_text(previous, source, self.width(), &self.excerpts, prompt)?;
        self.replace_message(rendered.into(), None)?;
        if let Some(exchange_id) = completed_opening {
            self.refresh_saved_suggestion(&exchange_id)?;
        }
        Ok(())
    }

    fn refresh_saved_suggestion(&mut self, exchange_id: &str) -> Result<()> {
        use forge_markdown::suggestion::SUGGESTION_LANGUAGE;

        let history = self.history.as_ref().expect("saved opening has a history");
        let Some(prompt) = saved_prompt(&history.text_body, exchange_id)? else {
            return Ok(());
        };
        for block in self.transcript.source_entry(exchange_id)?.block {
            let Some(body) = history.text_body.get(&block.id) else {
                continue;
            };
            if body.role != DocumentTextRole::Response
                || body.has_more()
                || self.excerpts.has_suggestion(&block.id)
                || !body.text()?.contains(SUGGESTION_LANGUAGE)
            {
                continue;
            }
            let rendered: RenderedMessage =
                render_text(block, body, self.width(), &self.excerpts, Some(prompt))?.into();
            if rendered.suggestion_source.is_some() {
                self.replace_message(rendered, None)?;
                return Ok(());
            }
        }
        Ok(())
    }

    /// Get the next offset for a visible deferred summary, if the request can advance it.
    pub(crate) fn summary_offset(&self, node: &str, more: bool) -> Option<usize> {
        let history = self.scoped_saved_history()?;
        if !summary_heading(node) {
            return None;
        }
        self.transcript
            .document
            .block(&BlockId(format!("{node}:summary")))?;
        match history.body.get(node) {
            None => Some(0),
            Some(body) if more => body.next_offset,
            Some(_) => None,
        }
    }

    /// Append bytes to the current summary and keep its next cursor with the rendered text.
    pub(crate) fn install_summary(&mut self, node: &str, page: DocumentBodyPage) -> Result<()> {
        let history = self
            .scoped_saved_history()
            .context("saved history is not open")?;
        let bytes = history
            .body
            .get(node)
            .map_or_else(Vec::new, |body| body.bytes.clone());
        self.install_summary_page(node, bytes, page)
    }

    /// Expose another page of the captured source excerpt.
    pub fn expand_excerpt(
        &mut self,
        block: &BlockId,
        gap: &DiffGap,
        expansion: &GapExpansion,
    ) -> Result<()> {
        let prior = self
            .excerpts
            .expand_source_gap(block, gap, expansion)?
            .context("source excerpt is no longer retained")?;
        if let Err(error) = self.replace_excerpt(block) {
            self.excerpts.restore_source_gap(block, &gap.id, prior);
            return Err(error);
        }
        self.queue_section_refresh();
        Ok(())
    }

    /// Replace a message and its action and syntax targets. Report whether source rows changed.
    pub fn replace_message(
        &mut self,
        rendered: RenderedMessage,
        heading: Option<BufferBlock>,
    ) -> Result<bool> {
        let id = &rendered.block.id;
        let previous = self
            .transcript
            .document
            .block(id)
            .context("message block is missing")?;
        let entry_id = self
            .transcript
            .entry_for_block(id)
            .context("message has no entry")?;
        let entry = self
            .entry
            .get_mut(entry_id)
            .context("message entry is missing")?;
        let retired: Vec<_> = previous
            .metadata
            .target
            .iter()
            .map(|target| target.id.clone())
            .collect();
        let syntax = TargetId(format!("{}:markdown-syntax", id.0));
        let suggestion = rendered
            .suggestion_source
            .map(|source| (id.clone(), source));
        let message = (rendered.block != *previous).then_some(rendered.block);
        let heading =
            heading.filter(|block| self.transcript.document.block(&block.id) != Some(block));
        let changed = heading.is_some() || message.is_some();
        if changed {
            self.transcript
                .edit(
                    heading
                        .into_iter()
                        .chain(message)
                        .map(|block| TranscriptChange::Block {
                            block: Box::new(block),
                        }),
                )?;
        }
        self.excerpts.retain_suggestions(suggestion);
        for target in &retired {
            self.action.remove(target);
            entry.target.remove(target);
        }
        entry.target.extend(rendered.action.keys().cloned());
        self.action.extend(rendered.action);
        self.syntax.remove(&syntax);
        self.highlight_state.remove(&syntax);
        entry.syntax.remove(&syntax);
        entry.syntax.extend(rendered.syntax.keys().cloned());
        self.syntax.extend(rendered.syntax);
        Ok(changed)
    }

    /// Apply the highlight batch if its spans still align with the current rows.
    pub fn apply_highlights(&mut self, highlighted: Vec<BufferBlock>) -> Result<()> {
        let mut edits = Vec::new();
        for syntax in highlighted {
            let Some(index) = self.transcript.document.block_index(&syntax.id) else {
                return Ok(());
            };
            let current = self
                .transcript
                .document
                .blocks(self.transcript.document.revision(), index..index + 1)?
                .next()
                .context("highlighted block is unavailable")?;
            if current.text.row_count() != syntax.text.row_count() {
                return Ok(());
            }
            if syntax.metadata.visible_decoration.is_empty() {
                continue;
            }
            let Some(block) = align_highlights(current, syntax) else {
                return Ok(());
            };
            edits.push(SequenceEdit {
                range: index..index + 1,
                block: vec![block],
            });
        }
        for edit in &edits {
            self.transcript.mark_block_dirty(&edit.block[0].id);
        }
        if self.transcript.document.apply_source_edits(edits)? {
            self.queue_section_refresh();
        }
        Ok(())
    }

    fn replace_excerpt(&mut self, block: &BlockId) -> Result<()> {
        let target = TargetId(format!("{}:markdown-syntax", block.0));
        let source = self.syntax.get(&target).context("missing excerpt source")?;
        let message = source
            .message
            .as_deref()
            .context("missing excerpt message")?;
        let previous = self
            .transcript
            .document
            .block(block)
            .context("missing excerpt block")?;
        let rendered = self
            .excerpts
            .render_message(
                previous,
                message,
                Some(source.role),
                source.indent,
                self.width(),
                None,
            )?
            .at_message_offset(source.origin);
        self.replace_message(rendered.into(), None)?;
        Ok(())
    }
}

/// Check whether the same target can be activated after its block has moved.
fn can_activate_stale_target(
    input: &DocumentInput,
    block: &forge_buffer::block::BufferBlock,
    actions: &HashMap<TargetId, TranscriptAction>,
) -> bool {
    if input.action != "activate" {
        return false;
    }
    let Some(target) = &input.target else {
        return false;
    };
    let Some(action) = actions.get(target) else {
        return false;
    };
    block.metadata.target.iter().any(|candidate| {
        if &candidate.id != target {
            return false;
        }
        match action {
            TranscriptAction::SourceLine { .. } => block
                .text
                .row(candidate.range.start.row)
                .is_some_and(|row| row.is_char_boundary(input.position.column)),
            TranscriptAction::Tool { .. }
            | TranscriptAction::AgentExchange { .. }
            | TranscriptAction::Url { .. } => true,
            _ => false,
        }
    })
}

/// Borrow the whole authored opening when the loaded body reaches its pinned extent.
fn saved_prompt<'a>(
    bodies: &'a HashMap<BlockId, DocumentTextBody>,
    exchange: &str,
) -> Result<Option<&'a str>> {
    bodies
        .get(&BlockId(format!("{exchange}:prompt")))
        .filter(|body| !body.has_more())
        .map(DocumentTextBody::text)
        .transpose()
}

fn align_highlights(current: &BufferBlock, mut syntax: BufferBlock) -> Option<BufferBlock> {
    let spans = &mut syntax.metadata.visible_decoration;
    for span in spans.iter_mut() {
        let row = span.range.start.row;
        let prefix = current.text.row(row)?.strip_suffix(syntax.text.row(row)?)?;
        span.range.start.column += prefix.len();
        span.range.end.column += prefix.len();
    }
    let mut block = current.clone();
    block.metadata.visible_decoration.append(spans);
    Some(block)
}

/// Estimate wire byte size in O(1) per edit from patch field sizes without JSON serialization.
fn estimate_patch_bytes(patch: &BufferPatch) -> usize {
    const PATCH_BASE_OVERHEAD: usize = 160;
    const TEXT_EDIT_OVERHEAD: usize = 80;
    const ROW_JSON_OVERHEAD: usize = 4;
    const BLOCK_EDIT_OVERHEAD: usize = 64;
    const BLOCK_ID_OVERHEAD: usize = 3;
    const METADATA_EDIT_OVERHEAD: usize = 128;
    const METADATA_ITEM_OVERHEAD: usize = 96;
    const FOLD_ITEM_OVERHEAD: usize = 128;

    let mut bytes = PATCH_BASE_OVERHEAD.saturating_add(patch.document.0.len());
    for edit in &patch.text_edit {
        bytes = bytes
            .saturating_add(TEXT_EDIT_OVERHEAD)
            .saturating_add(edit.text.byte_count())
            .saturating_add(edit.text.row_count().saturating_mul(ROW_JSON_OVERHEAD));
    }
    for edit in &patch.block_edit {
        bytes = bytes.saturating_add(BLOCK_EDIT_OVERHEAD);
        for id in &edit.inserted {
            bytes = bytes
                .saturating_add(id.0.len())
                .saturating_add(BLOCK_ID_OVERHEAD);
        }
    }
    for id in &patch.removed_block {
        bytes = bytes
            .saturating_add(id.0.len())
            .saturating_add(BLOCK_ID_OVERHEAD);
    }
    for edit in &patch.metadata_edit {
        let meta = &edit.metadata;
        let item_count = meta
            .decoration
            .len()
            .saturating_add(meta.visible_decoration.len())
            .saturating_add(meta.source_highlight.len())
            .saturating_add(meta.target.len())
            .saturating_add(meta.markdown_segment.len())
            .saturating_add(meta.thought.len())
            .saturating_add(meta.conceal.len())
            .saturating_add(meta.source_overlay.len())
            .saturating_add(meta.editable_region.len())
            .saturating_add(meta.gutter.len())
            .saturating_add(meta.collapse.len())
            .saturating_add(meta.section.len())
            .saturating_add(meta.source_lines.len())
            .saturating_add(meta.gaps.len());
        bytes = bytes
            .saturating_add(METADATA_EDIT_OVERHEAD)
            .saturating_add(edit.block.0.len())
            .saturating_add(item_count.saturating_mul(METADATA_ITEM_OVERHEAD))
            .saturating_add(meta.fold.len().saturating_mul(FOLD_ITEM_OVERHEAD))
            .saturating_add(meta.prompt_preview.as_ref().map_or(0, String::len));
    }
    bytes
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_buffer::block::BlockMetadata;
    use forge_buffer::identity::BlockId;
    use forge_buffer::patch::{BlockOrderEdit, MetadataEdit, TextEdit};
    use forge_buffer::text::BufferText;

    fn sample_patch(base: u64, text_len: usize) -> BufferPatch {
        let text = BufferText::from_rows([&"x".repeat(text_len)]).unwrap();
        BufferPatch {
            document: DocumentId("doc".into()),
            base: DocumentRevision(base),
            next: DocumentRevision(base + 1),
            base_rows: 1,
            next_rows: 1,
            base_blocks: 1,
            next_blocks: 1,
            text_edit: vec![TextEdit {
                start_row: 0,
                removed_rows: 1,
                text,
                append_column: None,
            }],
            metadata_edit: vec![MetadataEdit {
                block: BlockId("block-1".into()),
                row_count: 1,
                metadata: BlockMetadata::default(),
            }],
            removed_block: Vec::new(),
            block_edit: vec![BlockOrderEdit {
                start_block: 0,
                removed_blocks: 1,
                inserted: vec![BlockId("block-1".into())],
            }],
        }
    }

    #[test]
    fn estimate_patch_bytes_tracks_text_and_evicts_over_budget() -> Result<()> {
        let small = sample_patch(0, 128);
        let large = sample_patch(1, 512 * 1024);
        assert!(estimate_patch_bytes(&large) > estimate_patch_bytes(&small));
        assert!(estimate_patch_bytes(&large) >= 512 * 1024);

        let transcript =
            EntryDocument::initialize(DocumentId("doc".into()), "session".into(), 0, Vec::new())?;
        let mut presentation = Transcript::new(
            DocumentId("doc".into()),
            ViewId("view".into()),
            WidthProfile::default(),
            transcript,
            DisplayRegistry::default(),
        )?;

        for index in 0..6u64 {
            presentation.retain_patch(sample_patch(index, 512 * 1024));
            assert!(presentation.pending_bytes <= MAX_PENDING_BYTES);
        }
        assert!(presentation.pending.len() < 6);

        presentation.retain_patch(sample_patch(6, MAX_PENDING_BYTES + 1));
        assert!(presentation.pending.is_empty());
        assert_eq!(presentation.pending_bytes, 0);
        Ok(())
    }
}
