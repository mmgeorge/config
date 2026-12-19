use std::collections::{HashMap, VecDeque};

use crate::error::{Context, Result, ensure};
use forge_buffer::identity::{DocumentId, DocumentRevision, InputSequence, TargetId, ViewId};
use forge_buffer::input::DocumentInput;
use forge_buffer::patch::{BufferPatch, BufferSnapshot};
use forge_buffer::width::WidthProfile;

use crate::document::{TranscriptDocument, TranscriptEntry};
use crate::identity::DisplayRegistry;
use crate::output::OutputDocument;
use crate::sections::SectionProjection;
const MAX_PENDING_BYTES: usize = 2 * 1024 * 1024;
/// Identify the prompt document, when present, and the attempt whose state changed.
#[derive(Clone, Debug, Eq, PartialEq, serde::Deserialize, serde::Serialize)]
pub struct SubmissionUpdate {
    pub document: Option<String>,
    pub token: u64,
    pub state: SendAttemptState,
}

/// Describe how a submission changes the editor's pending draft.
#[derive(Clone, Copy, Debug, Eq, PartialEq, serde::Deserialize, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub enum SendAttemptState {
    Accepted,
    Rejected,
    Retracted,
}

/// Pair the original navigation input with the closest available prompt.
#[derive(serde::Serialize)]
pub struct PromptNavigation {
    input: DocumentInput,
    anchor: Option<forge_buffer::block::BlockAnchor>,
}

/// Whether a target keeps its identity across a document revision.
pub enum Activation {
    CurrentRevision,
    Stable,
    SourceLine,
}

/// State of one open transcript shared by its attached editor views.
pub struct OpenPresentation<Activity> {
    pub entry: HashMap<String, crate::entry::EntryPresentation<Activity>>,
    pub display: DisplayRegistry,
    pub last_width: WidthProfile,
    pub transcript: TranscriptDocument,
    pub sections: SectionProjection,
    pub transcript_id: DocumentId,
    pub output: HashMap<DocumentId, OutputDocument>,
    pub batch_section_refresh: bool,
    pub failure: Option<String>,
    pub selection_sequence: u64,
    section_refresh_pending: bool,
    submission_sequence: u64,
    pending_submission: Option<u64>,
    accepted_submission: Option<u64>,
    pending: VecDeque<(BufferPatch, usize)>,
    pending_bytes: usize,
    input: HashMap<ViewId, InputSequence>,
}

impl<Activity> OpenPresentation<Activity> {
    pub fn new(
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
        transcript: TranscriptDocument,
        display: DisplayRegistry,
        batch_section_refresh: bool,
    ) -> Result<Self> {
        let mut transcript = transcript;
        let mut sections = SectionProjection::new(&mut transcript, document.clone())?;
        sections.register(view.clone());
        Ok(Self {
            display,
            entry: HashMap::new(),
            batch_section_refresh,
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

    pub fn register(&mut self, view: ViewId) {
        self.sections.register(view.clone());
        self.input.entry(view).or_insert(InputSequence(0));
    }

    pub fn close_view(&mut self, view: &ViewId) -> Result<bool> {
        self.input.remove(view);
        self.sections.close(&mut self.transcript, view);
        self.apply_projection()?;
        Ok(self.transcript.views.close(view) && self.transcript.views.profile().is_some())
    }

    pub fn status_action<T, E: From<crate::SessionViewError>>(
        &mut self,
        view: &ViewId,
        sequence: InputSequence,
        resolve: impl FnOnce() -> Result<T, E>,
    ) -> Result<T, E> {
        let previous = self
            .input
            .get_mut(view)
            .context("unknown status action view")?;
        if sequence <= *previous {
            return Err(
                crate::SessionViewError::Rejected("stale status action sequence".into()).into(),
            );
        }
        let action = resolve()?;
        *previous = sequence;
        Ok(action)
    }

    pub fn validate_input(
        &mut self,
        input: &DocumentInput,
        activation: impl Fn(&TargetId) -> Activation,
    ) -> Result<()> {
        ensure!(
            input.document == self.transcript_id
                && input.revision <= self.sections.document.document.revision(),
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
        let block = self
            .sections
            .document
            .document
            .block(&input.block)
            .context("transcript input block disappeared")?;
        // These targets name the same tool, child, or destination across refreshes. A changed
        // Markdown destination gets a new identity even when its label and position stay put.
        let stable_target = input.action == "activate"
            && input.target.as_ref().is_some_and(|target| {
                let action = activation(target);
                block.metadata.target.iter().any(|candidate| {
                    if &candidate.id != target {
                        return false;
                    }
                    match action {
                        Activation::SourceLine => block
                            .text
                            .row(candidate.range.start.row)
                            .is_some_and(|row| row.is_char_boundary(input.position.column)),
                        Activation::Stable => true,
                        Activation::CurrentRevision => false,
                    }
                })
            });
        if input.revision == self.sections.document.document.revision() {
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
        Ok(())
    }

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
        let mut prompt = self
            .entry
            .values()
            .flat_map(|entry| &entry.prompt)
            .filter_map(|id| {
                self.transcript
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
        Ok(PromptNavigation {
            input,
            anchor: selected.map(|(_, id)| forge_buffer::block::BlockAnchor {
                block: (*id).clone(),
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
    pub fn complete_submission(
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
            state: SendAttemptState::Accepted,
        }))
    }
    pub fn retract_submission(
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
            state: SendAttemptState::Retracted,
        }))
    }
    pub fn sync(
        &self,
        revision: DocumentRevision,
    ) -> Result<(Vec<&BufferPatch>, Option<BufferSnapshot>)> {
        let current = self.sections.document.document.revision();
        ensure!(
            revision <= current,
            "transcript revision is ahead of its native owner"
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
        Ok((patch, snapshot))
    }
    pub fn clear_pending(&mut self) {
        self.pending.clear();
        self.pending_bytes = 0;
    }

    /// Reconcile a replacement scope with the canonical order of loaded history.
    pub fn reflow(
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
        self.transcript.replace_scope(entries, revision)?;
        Ok(())
    }

    /// Preserve the output cursor when a width change reuses the same captured tool.
    pub fn reflow_tools(
        &mut self,
        mut tools: HashMap<
            forge_transcript::identity::DisplayId,
            forge_transcript::tool::ToolOutputView,
        >,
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

    pub fn apply_activity(&mut self, blocks: Vec<forge_buffer::block::BufferBlock>) -> Result<()> {
        for block in blocks {
            self.transcript.append(block)?;
        }
        self.apply_projection()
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
    pub fn apply_projection(&mut self) -> Result<()> {
        if self.batch_section_refresh {
            self.section_refresh_pending = true;
            return Ok(());
        }
        self.refresh_sections()
    }

    fn refresh_sections(&mut self) -> Result<()> {
        self.section_refresh_pending = false;
        if let Some(failure) = &self.failure {
            return Err(super::TranscriptProjectionFailure::new(failure.clone()).into());
        }
        let patches = match self.sections.refresh(&mut self.transcript) {
            Ok(patches) => patches,
            Err(failure) => {
                let diagnostic = format!("loaded section projection: {failure:#}");
                self.failure = Some(diagnostic.clone());
                return Err(super::TranscriptProjectionFailure::new(diagnostic).into());
            }
        };
        for patch in patches {
            self.retain_patch(patch);
        }
        Ok(())
    }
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

        let transcript = TranscriptDocument::open_projected(
            DocumentId("doc".into()),
            "session".into(),
            0,
            Vec::new(),
            ViewId("view".into()),
            WidthProfile::default(),
        )?;
        let mut presentation = OpenPresentation::<()>::new(
            DocumentId("doc".into()),
            ViewId("view".into()),
            WidthProfile::default(),
            transcript,
            DisplayRegistry::default(),
            false,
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
