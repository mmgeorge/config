use std::collections::{BTreeMap, HashMap, HashSet};
use std::sync::Arc;

use crate::Transcript;
use crate::action::{DiffSource, TranscriptAction};
use crate::entry_document::{DiffSubtreeEdit, EntryDocument};
use crate::error::{Context, Result, ensure};
use crate::nodes::{NodeAction, NodeRequest};
use crate::sections::SectionRequest;
use forge_buffer::{
    block::{BlockAnchor, BufferBlock, ContentLayout, GapExpansion, TextPosition},
    identity::{BlockId, FoldId, TargetId},
    node::{NodeDisplay, NodeKind, NodeState},
    width::{LayoutWidth, WidthProfile},
};
use forge_diff::DiffVisibility;
use forge_diff_view::{
    saved_diff::{SavedDiffFrame, SavedDiffView, SavedDiffTarget, SavedExpansionState},
    view::{DiffCapabilities, DiffViewState, expansion::ExpansionState},
};

/// Content column of a block that carries no layout: the reserved marker column alone.
const UNNESTED_INDENT: usize = 2;

/// Options, rendered models and expansion choices for transcript comparisons.
pub struct TranscriptDiffs {
    pub view: DiffViewState,
    root: BTreeMap<TargetId, RetainedDiff>,
    folded: BTreeMap<TargetId, SavedExpansionState>,
    pub expansion: ExpansionState,
}

impl Default for TranscriptDiffs {
    fn default() -> Self {
        Self {
            view: DiffViewState::new(DiffCapabilities::Source, DiffVisibility::All),
            root: BTreeMap::new(),
            folded: BTreeMap::new(),
            expansion: ExpansionState::default(),
        }
    }
}

impl TranscriptDiffs {
    /// Retire a comparison together with its folded display choices.
    pub fn retire(&mut self, target: &TargetId) {
        self.root.remove(target);
        self.folded.remove(target);
    }

    /// Restore already rendered branches into a newly rendered entry.
    pub fn overlay<'target>(
        &self,
        transcript: &EntryDocument,
        width: &WidthProfile,
        rendered_width: &WidthProfile,
        blocks: &mut Vec<BufferBlock>,
        targets: impl IntoIterator<Item = &'target TargetId>,
    ) -> Result<()> {
        for id in targets {
            let Some(retained) = self.root.get(id) else {
                continue;
            };
            let Some(nesting) = blocks
                .iter()
                .find(|block| {
                    block.id.0 == id.0 && block.metadata.fold.iter().any(|fold| fold.id.0 == id.0)
                })
                .map(diff_indent)
            else {
                continue;
            };
            let block = if width == rendered_width
                && let Some(block) = retained_branch(transcript, id, nesting)?
            {
                block
            } else {
                let frame = render_frame(id, &retained.model, width, nesting)?;
                nest_branch(id, frame.block, nesting)?
            };
            replace_tree(blocks, id, block)?;
        }
        Ok(())
    }

    /// Check whether the target owns an expanded comparison.
    pub fn contains(&self, target: &TargetId) -> bool {
        self.root.contains_key(target)
    }

    /// Get retained comparison details for an editor request.
    pub fn retained(&self, target: &TargetId) -> Option<&RetainedDiff> {
        self.root.get(target)
    }

    /// Get the expansion choices saved when the comparison was collapsed.
    pub fn folded(&self, target: &TargetId) -> Option<&SavedExpansionState> {
        self.folded.get(target)
    }

    /// Check whether a comparison's source changed since it was rendered.
    pub fn needs_refresh(&self, actions: &HashMap<TargetId, TranscriptAction>) -> bool {
        self.root.iter().any(|(id, retained)| {
            actions
                .get(id)
                .is_some_and(|action| action.diff_source() != Some(&retained.source))
        })
    }

    /// Resolve a target in an expanded comparison.
    pub fn action(&self, target: &TargetId) -> Option<TranscriptAction> {
        let retained = self
            .root
            .iter()
            .find(|(id, retained)| *id == target || retained.target.contains_key(target))?
            .1;
        Some(TranscriptAction::Diff {
            source: retained.source.clone(),
            syntax: false,
        })
    }
}

/// Rendered model and target mapping pinned to a source.
pub struct RetainedDiff {
    source: DiffSource,
    model: Arc<SavedDiffView>,
    target: BTreeMap<TargetId, SavedDiffTarget>,
}

impl RetainedDiff {
    /// Get the source whose contents the view rendered.
    pub fn source(&self) -> &DiffSource {
        &self.source
    }

    /// Share the current model with a worker that needs to prepare a replacement.
    pub fn model(&self) -> &Arc<SavedDiffView> {
        &self.model
    }

    /// Get the file or declaration at a retained target.
    pub fn target(&self, id: &TargetId) -> Option<&SavedDiffTarget> {
        self.target.get(id)
    }
}

/// A comparison fitted to the width and nesting of a document.
pub struct RenderedDiff {
    id: TargetId,
    retained: RetainedDiff,
    block: Vec<BufferBlock>,
    width: WidthProfile,
    nesting: usize,
}

impl RenderedDiff {
    /// Fit a comparison model to the captured layout and bind its native nodes.
    pub fn render(
        id: TargetId,
        source: DiffSource,
        model: SavedDiffView,
        width: WidthProfile,
        nesting: usize,
    ) -> Result<Self> {
        let frame = render_frame(&id, &model, &width, nesting)?;
        Ok(Self {
            id,
            retained: RetainedDiff {
                source,
                model: Arc::new(model),
                target: frame.target,
            },
            block: frame.block,
            width,
            nesting,
        })
    }

    fn refit(&mut self, width: &WidthProfile, nesting: usize) -> Result<()> {
        let frame = render_frame(&self.id, &self.retained.model, width, nesting)?;
        self.retained.target = frame.target;
        self.block = frame.block;
        self.width.clone_from(width);
        self.nesting = nesting;
        Ok(())
    }
}

/// Render existing comparison models again after a change to document layout.
pub struct DiffRefit {
    prepared: Vec<RenderedDiff>,
    width: WidthProfile,
    changed: Vec<(usize, usize)>,
}

impl DiffRefit {
    /// Refit only the branches whose layout changed, without loading or analyzing sources again.
    pub fn render(self) -> Result<Vec<RenderedDiff>> {
        let Self {
            mut prepared,
            width,
            changed,
        } = self;
        for (index, nesting) in changed {
            prepared[index].refit(&width, nesting)?;
        }
        Ok(prepared)
    }
}

/// Stable placement of a requested gap in a captured comparison.
pub struct DiffGapRequest {
    pub root: TargetId,
    pub generation: u64,
    pub block: BlockId,
    pub row: usize,
    pub expansion: GapExpansion,
}

impl DiffGapRequest {
    /// Reject a folded or replaced interval both before preparation and at publication.
    pub fn validate(&self, open: &Transcript) -> Result<()> {
        let retained = open
            .diff
            .root
            .get(&self.root)
            .context("timeline diff retired")?;
        ensure!(
            open.sections.nodes.generation(&self.root.0) == Some(self.generation)
                && open
                    .action
                    .get(&self.root)
                    .and_then(TranscriptAction::diff_source)
                    == Some(&retained.source)
                && retained
                    .target
                    .contains_key(&TargetId(self.block.0.clone())),
            "timeline comparison changed"
        );
        let block = open
            .sections
            .document
            .document
            .block(&self.block)
            .context("timeline gap is no longer visible")?;
        ensure!(
            block.metadata.gaps.iter().any(|gap| {
                gap.row == self.row
                    && gap.id == self.expansion.id
                    && gap.remaining == self.expansion.remaining
            }),
            "timeline gap changed"
        );
        Ok(())
    }
}

/// Install current comparisons or return the models to refit outside the document lock.
pub fn install(open: &mut Transcript, prepared: Vec<RenderedDiff>) -> Result<Option<DiffRefit>> {
    let width = open.width();
    let mut changed = Vec::new();
    for (index, diff) in prepared.iter().enumerate() {
        let RenderedDiff {
            id,
            retained,
            block: _,
            width: rendered_width,
            nesting,
        } = diff;
        ensure!(
            open.action.get(id).and_then(TranscriptAction::diff_source)
                == Some(&retained.source),
            "timeline captured comparison changed while loading"
        );
        let current_nesting = diff_nesting(open, id);
        if rendered_width != width || *nesting != current_nesting {
            changed.push((index, current_nesting));
        }
    }
    if !changed.is_empty() {
        return Ok(Some(DiffRefit {
            prepared,
            width: width.clone(),
            changed,
        }));
    }
    let mut edits = Vec::new();
    let mut retained_roots = Vec::new();
    for RenderedDiff {
        id,
        retained,
        block,
        width: _,
        nesting,
    } in prepared
    {
        let heading = BlockId(id.0.clone());
        if let Some(heading_block) = open.transcript.document.block(&heading)
            && let Some(fold) = heading_block
                .metadata
                .fold
                .iter()
                .find(|fold| fold.id.0 == id.0)
        {
            edits.push(DiffSubtreeEdit {
                block: nest_branch(&id, block, nesting)?,
                heading,
                previous_end: fold.end.block.clone(),
            });
        }
        retained_roots.push((id, retained));
    }
    let changed = open.transcript.replace_diff_subtrees(edits)?;
    if let Err(failure) = open
        .sections
        .replace_diff_branches(&mut open.transcript, changed)
    {
        let diagnostic = format!("could not install diff sections: {failure:#}");
        return Err(open.invalidate(diagnostic).into());
    }
    for (id, retained) in retained_roots {
        open.diff.folded.remove(&id);
        open.diff.root.insert(id, retained);
    }
    Ok(None)
}

/// Apply an expansion request after installing its prepared comparison.
pub fn expand_node(
    open: &mut Transcript,
    request: &NodeRequest,
    root: &TargetId,
    path: Option<&str>,
) -> Result<()> {
    let translated = if open
        .transcript
        .document
        .block(&BlockId(request.node.clone()))
        .is_some()
    {
        None
    } else if let Some(path) = path {
        let retained = open
            .diff
            .root
            .get(root)
            .context("timeline diff disappeared")?;
        let key = retained
            .model
            .key_for_path(path)
            .context("captured file identity is ambiguous")?;
        retained
            .target
            .iter()
            .find(|(target, value)| {
                value.file == key
                    && open
                        .transcript
                        .document
                        .block(&BlockId(target.0.clone()))
                        .is_some_and(|block| {
                            block
                                .metadata
                                .node
                                .as_ref()
                                .is_some_and(|node| node.kind == NodeKind::File)
                        })
            })
            .map(|(target, _)| target.0.clone())
    } else {
        None
    };
    let node = translated.as_deref().unwrap_or(&request.node);
    let (expanded, more) = match request.action {
        NodeAction::SetExpansion { expanded } => (expanded, false),
        NodeAction::LoadMore => (true, true),
        NodeAction::RetryLoading => (true, false),
    };
    open.sections.set(
        &mut open.transcript,
        SectionRequest {
            view: request.view.clone(),
            sequence: request.sequence,
            id: node,
            expanded,
            more,
            page: Some((request.rows, request.width.clone())),
        },
    )?;
    open.update_sections()
}

/// Check whether the target belongs to a workspace edits group.
pub fn in_edit_group(open: &Transcript, target: &TargetId) -> bool {
    let document = &open.transcript.document;
    document
        .block(&BlockId(target.0.clone()))
        .and_then(|block| block.metadata.node.as_ref())
        .and_then(|node| node.parent.as_ref())
        .and_then(|parent| open.sections.nodes.anchor(&parent.0))
        .and_then(|anchor| document.block(anchor))
        .and_then(|block| block.metadata.node.as_ref())
        .is_some_and(|node| node.kind == NodeKind::Changes)
}

/// Find the captured comparison that owns a transcript node.
pub fn node_root(open: &Transcript, node: &str) -> Option<TargetId> {
    if let Some((id, _)) = open
        .diff
        .root
        .iter()
        .find(|(_, retained)| retained.target.contains_key(&TargetId(node.into())))
    {
        return Some(id.clone());
    }
    let id = TargetId(node.into());
    if open
        .action
        .get(&id)
        .and_then(TranscriptAction::diff_source)
        .is_some()
    {
        return Some(id);
    }
    let position = open
        .transcript
        .document
        .block_index(&BlockId(node.into()))?;
    open.action
        .iter()
        .filter_map(|(id, action)| {
            action.diff_source()?;
            let start = open
                .transcript
                .document
                .block_index(&BlockId(id.0.clone()))?;
            let heading = open
                .transcript
                .document
                .block(&BlockId(id.0.clone()))?;
            let end = heading
                .metadata
                .fold
                .iter()
                .find(|fold| fold.id.0 == id.0)
                .and_then(|fold| open.transcript.document.block_index(&fold.end.block))?;
            (start <= position && position <= end).then_some((start, id.clone()))
        })
        .max_by_key(|(start, _)| *start)
        .map(|(_, id)| id)
}

/// Collapse a saved comparison and preserve its nested expansion choices.
pub fn release_indexed_root(
    open: &mut Transcript,
    request: &NodeRequest,
    root: &TargetId,
) -> Result<()> {
    ensure!(
        (1..=8192).contains(&request.rows),
        "section row budget exceeds layout limits"
    );
    if open.diff.root.contains_key(root) {
        let heading = BlockId(root.0.clone());
        let previous = open
            .transcript
            .document
            .block(&heading)
            .context("indexed diff heading is missing")?;
        let fold = previous
            .metadata
            .fold
            .iter()
            .find(|fold| fold.id.0 == root.0)
            .context("indexed diff heading has no fold")?;
        let changes = open.transcript.replace_diff_subtrees(vec![
            DiffSubtreeEdit {
                block: nest_branch(root, Vec::new(), diff_indent(previous))?,
                heading,
                previous_end: fold.end.block.clone(),
            },
        ])?;
        open
            .sections
            .replace_diff_branches(&mut open.transcript, changes)?;
        if let Some(retained) = open.diff.root.remove(root) {
            open.diff
                .folded
                .insert(root.clone(), retained.model.expansion_state());
        }
    }
    open.sections.set(
        &mut open.transcript,
        SectionRequest {
            view: request.view.clone(),
            sequence: request.sequence,
            id: &request.node,
            expanded: false,
            more: false,
            page: Some((request.rows, request.width.clone())),
        },
    )?;
    open
        .update_sections()
        .map_err(crate::TranscriptError::from)
}

/// Resolve a file in a captured comparison to its saved source.
pub fn captured_file_action(
    open: &Transcript,
    block: &BlockId,
) -> Option<TranscriptAction> {
    let root = node_root(open, &block.0)?;
    open.action.get(&root).cloned()
}

fn render_frame(
    id: &TargetId,
    model: &SavedDiffView,
    width: &WidthProfile,
    nesting: usize,
) -> Result<SavedDiffFrame> {
    let mut frame = model.render_fitted(
        &format!("{}:shared", id.0),
        LayoutWidth::from(width).inset(nesting),
    )?;
    native_nodes(&mut frame.block, id, &frame.target);
    Ok(frame)
}

fn native_nodes(
    block: &mut Vec<BufferBlock>,
    root: &TargetId,
    target: &BTreeMap<TargetId, SavedDiffTarget>,
) {
    // Native sections own continuation markers and compare the final materialized source row.
    block.retain(|block| !block.id.0.ends_with(":more"));
    let position = block
        .iter()
        .enumerate()
        .map(|(index, block)| (block.id.clone(), index))
        .collect::<HashMap<_, _>>();
    let mut parent = Vec::<(usize, FoldId)>::new();
    for (index, block) in block.iter_mut().enumerate() {
        while parent.last().is_some_and(|(end, _)| *end <= index) {
            parent.pop();
        }
        let section = block.metadata.section.first().cloned();
        let descriptor = section
            .as_ref()
            .map(|section| (section.id.clone(), section.open, section.more))
            .or_else(|| {
                block
                    .metadata
                    .fold
                    .first()
                    .map(|fold| (fold.id.clone(), !fold.closed, false))
            });
        if let Some((id, expanded, more)) = descriptor {
            let kind = match target.get(&TargetId(id.0.clone())) {
                Some(target) if target.declaration.is_some() => NodeKind::Group,
                Some(_) => NodeKind::File,
                None => NodeKind::Hunk,
            };
            let mut node = NodeState::new(
                id.clone(),
                kind,
                if expanded {
                    NodeDisplay::Full
                } else {
                    NodeDisplay::Heading
                },
            );
            node.parent = Some(
                parent
                    .last()
                    .map_or_else(|| FoldId(root.0.clone()), |(_, id)| id.clone()),
            );
            node.more = more;
            block.metadata.node = Some(node);
            if let Some(end) = block
                .metadata
                .fold
                .first()
                .and_then(|fold| position.get(&fold.end.block))
            {
                parent.push((*end, id));
            }
        }
        block.metadata.section.clear();
    }
}

fn retained_branch(
    transcript: &crate::entry_document::EntryDocument,
    id: &TargetId,
    nesting: usize,
) -> Result<Option<Vec<BufferBlock>>> {
    let heading = BlockId(id.0.clone());
    let Some(block) = transcript
        .document
        .block(&heading)
        .filter(|block| diff_indent(block) == nesting)
    else {
        return Ok(None);
    };
    let boundary = BlockId(format!("{}:shared:boundary", id.0));
    if !block
        .metadata
        .fold
        .iter()
        .any(|fold| fold.id.0 == id.0 && fold.end.block == boundary)
    {
        return Ok(None);
    }
    let start = transcript
        .document
        .block_index(&heading)
        .context("retained diff heading disappeared")?;
    let end = transcript
        .document
        .block_index(&boundary)
        .context("retained diff boundary disappeared")?;
    ensure!(end > start, "retained diff boundary precedes its heading");
    Ok(Some(
        transcript
            .document
            .blocks(transcript.document.revision(), start + 1..end + 1)?
            .cloned()
            .collect(),
    ))
}

/// Get the comparison heading's content column, including the transcript markers.
pub fn diff_nesting(open: &Transcript, id: &TargetId) -> usize {
    open.transcript
        .document
        .block(&BlockId(id.0.clone()))
        .map_or(UNNESTED_INDENT, diff_indent)
}

/// Get a block's content column, defaulting to the transcript marker width.
pub fn diff_indent(heading: &BufferBlock) -> usize {
    heading
        .metadata
        .layout
        .as_ref()
        .map_or(UNNESTED_INDENT, |layout| layout.indent)
}

/// Align the diff with its heading while preserving indentation within the diff.
pub fn nest_branch(
    id: &TargetId,
    mut block: Vec<BufferBlock>,
    nesting: usize,
) -> Result<Vec<BufferBlock>> {
    // Both layouts reserve the same marker cells in Neovim's status column.
    let padding = nesting
        .checked_sub(UNNESTED_INDENT)
        .context("diff heading has no room for the transcript marker")?;
    for block in &mut block {
        block
            .metadata
            .layout
            .get_or_insert(ContentLayout {
                indent: UNNESTED_INDENT,
                marker: None,
                source_indent: 0,
            })
            .indent += padding;
        crate::layout::materialize_diff(block)?;
    }
    block.push(BufferBlock {
        id: BlockId(format!("{}:shared:boundary", id.0)),
        text: Default::default(),
        metadata: Default::default(),
    });
    Ok(block)
}

pub fn replace_tree(
    block: &mut Vec<BufferBlock>,
    id: &TargetId,
    replacement: Vec<BufferBlock>,
) -> Result<()> {
    let Some(start) = block.iter().position(|block| block.id.0 == id.0) else {
        return Ok(());
    };
    let Some(fold) = block[start]
        .metadata
        .fold
        .iter()
        .find(|fold| fold.id.0 == id.0)
    else {
        return Ok(());
    };
    let end = block
        .iter()
        .position(|block| block.id == fold.end.block)
        .context("timeline diff boundary disappeared")?;
    ensure!(end >= start, "timeline diff boundary precedes its heading");
    let removed = block[start + 1..=end]
        .iter()
        .map(|block| block.id.clone())
        .collect::<HashSet<_>>();
    let anchor = BlockAnchor {
        block: replacement
            .last()
            .context("timeline diff replacement has no boundary")?
            .id
            .clone(),
        position: TextPosition { row: 0, column: 0 },
    };
    let replacement_end = start + replacement.len();
    block.splice(start + 1..=end, replacement);
    for (index, block) in block.iter_mut().enumerate() {
        if index > start && index <= replacement_end {
            continue;
        }
        for fold in &mut block.metadata.fold {
            if (index == start && fold.id.0 == id.0) || removed.contains(&fold.end.block) {
                fold.end = anchor.clone();
            }
        }
    }
    Ok(())
}
