mod blocks;
mod layout;
mod node;

pub use layout::OpenTimes;
pub use node::{NodePage, SavedNode};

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

use crate::TranscriptError;
use crate::action::TranscriptAction;
use crate::entry_document::{TranscriptChange, EntryDocument, TranscriptEntry};
use crate::identity::{DisplayId, DisplayRegistry};
use crate::output_document::{OutputDocument, OutputPage};
use crate::sections::VisibleSections;
use crate::source_excerpt::MarkdownSyntax;
use crate::input_rows::{InputRows, PendingInputRows};
use crate::update::{TimelineOperation, TimelineView};
const MAX_PENDING_BYTES: usize = 2 * 1024 * 1024;
/// Identify the prompt document, when present, and the attempt whose state changed.
#[derive(Clone, Debug, Eq, PartialEq, serde::Deserialize, serde::Serialize)]
pub struct SubmissionUpdate {
    pub document: Option<String>,
    pub token: u64,
    pub state: SubmissionStatus,
}

/// Describe how a submission changes the editor's pending draft.
#[derive(Clone, Copy, Debug, Eq, PartialEq, serde::Deserialize, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub enum SubmissionStatus {
    Accepted,
    Rejected,
    #[serde(rename = "retracted")]
    Withdrawn,
}

/// Pair the original navigation input with the closest available prompt.
#[derive(serde::Serialize)]
pub struct PromptNavigation {
    input: DocumentInput,
    anchor: Option<forge_buffer::block::BlockAnchor>,
}

/// Choose what part of the tool output must be rendered again.
pub enum InlineOutputChange {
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
    pub(crate) entry: HashMap<String, crate::entry::EntryState>,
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
    batch_section_refresh: bool,
    failure: Option<String>,
    selection_sequence: u64,
    section_refresh_pending: bool,
    submission_sequence: u64,
    pending_submission: Option<u64>,
    accepted_submission: Option<u64>,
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
            batch_section_refresh: false,
            views,
            last_width: width,
            transcript,
            sections,
            transcript_id: document,
            submission_sequence: 0,
            selection_sequence: 0,
            pending_submission: None,
            accepted_submission: None,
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
    pub fn rendered_width(&self) -> &WidthProfile {
        &self.last_width
    }
    /// Update indexed input state before filtering the rendered timeline changes.
    pub fn update_input_history(
        &mut self,
        timeline: &TimelineView<'_>,
        operations: &[TimelineOperation],
        settled: &HashSet<String>,
    ) -> bool {
        self.input_rows.update_history(timeline, operations, settled)
    }

    /// Render changed pending input rows using the current timeline order.
    pub fn replace_pending_inputs(
        &mut self,
        timeline: &TimelineView<'_>,
        now: std::time::Instant,
        pending: Option<PendingInputRows>,
    ) -> Result<()> {
        let width = self.views.profile().unwrap_or(&self.last_width);
        self.input_rows.replace_pending(timeline, now, pending, width, &mut self.status)
    }

    /// Render current input rows after acceptance, consumption, resize or a timer wake.
    pub fn refresh_pending_inputs(
        &mut self,
        timeline: &TimelineView<'_>,
        now: std::time::Instant,
    ) -> Result<()> {
        let width = self.views.profile().unwrap_or(&self.last_width);
        self.input_rows.refresh(timeline, now, width, &mut self.status)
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
        let more = self.transcript.document.block(&source.block).is_some_and(|block| {
            let suggestion_pages = self.excerpts.has_suggestion(&source.block)
                && block.metadata.section.iter().any(|section| {
                    section.more && section.id.0 != source.block.0
                });
            suggestion_pages || block.metadata.gaps.iter().any(|gap| gap.id.starts_with("excerpt:"))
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

    /// Defer visible section updates until the next flush.
    pub fn enable_batching(&mut self) {
        self.batch_section_refresh = true;
    }

    /// Check whether pending source changes can be combined before rendering.
    pub fn batches_changes(&self) -> bool {
        self.batch_section_refresh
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
    pub fn close_view(&mut self, view: &ViewId) -> Result<bool> {
        self.input.remove(view);
        self.sections.close(&mut self.transcript, view);
        self.update_sections()?;
        Ok(self.views.close(view) && self.views.profile().is_some())
    }

    /// Resolve an input against the open document, preferring an expanded comparison's action.
    pub fn activate(&mut self, input: &DocumentInput) -> Result<TranscriptAction> {
        self.validate_input(input)?;
        let target = input.target.as_ref().context("transcript input has no action")?;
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

    pub fn begin_submission(&mut self, token: u64) -> Result<()> {
        ensure!(
            self.pending_submission.is_none(),
            "prompt submission is already pending"
        );
        ensure!(
            token > self.submission_sequence && token <= forge_buffer::MAX_COUNTER,
            "prompt submission token is stale or invalid"
        );
        self.submission_sequence = token;
        self.pending_submission = Some(token);
        self.accepted_submission = None;
        Ok(())
    }
    /// Record whether the queued request was admitted and release the pending attempt.
    pub fn resolve_submission(
        &mut self,
        document: &DocumentId,
        token: u64,
        admitted: bool,
    ) -> Result<Option<SubmissionUpdate>> {
        if &self.transcript_id != document || self.pending_submission != Some(token) {
            return Ok(None);
        }
        self.pending_submission = None;
        if !admitted {
            return Ok(None);
        }
        self.accepted_submission = Some(token);
        Ok(Some(SubmissionUpdate {
            document: Some(document.0.clone()),
            token,
            state: SubmissionStatus::Accepted,
        }))
    }
    /// Notify the composer that the accepted attempt should release its draft.
    pub fn withdraw_submission(
        &mut self,
        document: &DocumentId,
        token: u64,
    ) -> Result<Option<SubmissionUpdate>> {
        if &self.transcript_id != document || self.accepted_submission != Some(token) {
            return Ok(None);
        }
        self.accepted_submission = None;
        Ok(Some(SubmissionUpdate {
            document: Some(document.0.clone()),
            token,
            state: SubmissionStatus::Withdrawn,
        }))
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
    ) -> Result<(Vec<&BufferPatch>, Option<BufferSnapshot>, Option<BufferSnapshot>)> {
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
        indexed: bool,
    ) -> Result<()> {
        if indexed {
            entries.sort_by_key(|entry| {
                self.transcript
                    .entry_position(&entry.id)
                    .unwrap_or(usize::MAX)
            });
        }
        self.transcript.replace_scope(entries, revision)
    }

    /// Preserve the output cursor when a width change reuses the same captured tool.
    fn reflow_tools(
        &mut self,
        mut tools: HashMap<crate::identity::DisplayId, crate::tool_output::ToolOutputView>,
        width: WidthProfile,
    ) -> bool {
        for (id, output) in &mut tools {
            if let Some(mut previous) = self.sections.nodes.tool.remove(id)
                && previous.retain(output)
            {
                *output = previous;
            }
        }
        self.sections.nodes.tool = tools;
        let changed = self.last_width != width;
        self.last_width = width;
        changed
    }

    /// Update the rendered tool rows and their action targets together.
    pub fn render_inline_output(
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
        let entry = self.entry.get_mut(&entry_id).context("inline output entry is missing")?;
        for retired in retired_target {
            self.action.remove(&retired);
            entry.target.remove(&retired);
        }
        for added in target {
            entry.target.insert(added.clone());
            self.action.insert(added, crate::action::TranscriptAction::Tool { call_id: *call_id });
        }
        Ok(())
    }

    pub fn apply_activity(&mut self, blocks: Vec<forge_buffer::block::BufferBlock>) -> Result<()> {
        for block in blocks {
            self.transcript.replace_block(block)?;
        }
        self.update_sections()
    }

    pub fn flush(&mut self) -> Result<()> {
        if self.section_refresh_pending {
            self.transcript.combine_section_changes();
            self.refresh_sections()?;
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

    /// Publish only visible section changes, coalescing source edits while batching.
    pub fn update_sections(&mut self) -> Result<()> {
        if self.batch_section_refresh {
            self.section_refresh_pending = true;
            return Ok(());
        }
        self.refresh_sections()
    }

    fn refresh_sections(&mut self) -> Result<()> {
        self.section_refresh_pending = false;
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
            | TranscriptAction::Agent { .. }
            | TranscriptAction::AgentExchange { .. }
            | TranscriptAction::Url { .. } => true,
            _ => false,
        }
    })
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

        let transcript = EntryDocument::initialize(
            DocumentId("doc".into()),
            "session".into(),
            0,
            Vec::new(),
        )?;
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
