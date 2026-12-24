use std::collections::{BTreeMap, HashMap, HashSet};
use std::ops::Range;

use crate::error::{Context, Result, ensure};
use forge_buffer::block::{BlockAnchor, BufferBlock, TextPosition};
use forge_buffer::document::BufferDocument;
use forge_buffer::identity::{BlockId, DocumentId};
use forge_buffer::patch::{BufferPatch, BufferSnapshot};
use forge_buffer::sequence::SequenceEdit;

pub struct TranscriptEntry {
    pub id: String,
    pub block: Vec<BufferBlock>,
}

impl TranscriptEntry {
    /// Check for a final response. Non-exchange rows do not count toward the response window.
    pub(crate) fn has_exchange_response(&self) -> Option<bool> {
        let mut exchange = false;
        for block in &self.block {
            if block.metadata.transcript_exchange.as_deref() != Some(self.id.as_str()) {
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
}

/// Borrow canonical blocks for display without copying hidden bodies.
pub struct TranscriptSource<'source> {
    pub id: &'source str,
    pub block: Vec<&'source BufferBlock>,
}

pub enum TranscriptChange {
    Block {
        block: Box<BufferBlock>,
    },
    AppendBlock {
        entry_id: String,
        block: Box<BufferBlock>,
    },
    AppendFoldChild {
        entry_id: String,
        anchor: BlockId,
        parent: Vec<BlockId>,
        block: Vec<BufferBlock>,
    },
    ActivateActivity {
        entry_id: String,
        anchor: BlockId,
        block: Vec<BufferBlock>,
    },
    ReplaceFoldLeaf {
        entry_id: String,
        anchor: BlockId,
        parent: Vec<BlockId>,
        block: Vec<BufferBlock>,
    },
    ToolBody {
        entry_id: String,
        node: forge_buffer::identity::FoldId,
        anchor: BlockId,
        removed: usize,
        block: Vec<BufferBlock>,
    },
    Insert {
        index: usize,
        entry: TranscriptEntry,
    },
    Replace {
        index: usize,
        entry: TranscriptEntry,
    },
    Remove {
        index: usize,
        id: String,
    },
}

struct EntryPosition {
    id: String,
    first: BlockId,
    blocks: usize,
}

/// Identifies a source splice without retaining another copy of its text.
pub(crate) struct BodyChange {
    pub entry_id: String,
    pub node: forge_buffer::identity::FoldId,
    pub anchor: BlockId,
    pub removed: Vec<BlockId>,
    pub inserted: Vec<BlockId>,
}

/// Replace a captured diff body while retaining its heading.
pub struct DiffSubtreeEdit {
    pub heading: BlockId,
    pub previous_end: BlockId,
    pub block: Vec<BufferBlock>,
}

/// Identify a committed diff branch for the visible section.
pub struct DiffSubtreeChange {
    pub entry_id: String,
    pub heading: BlockId,
    pub removed: Vec<BlockId>,
    pub retired_sections: Vec<String>,
    inserted: Vec<BlockId>,
}

/// Identifies changes to the transcript entry order.
pub(crate) enum EntryOrderChange {
    Edited(HashSet<String>),
    Scope,
}

impl EntryOrderChange {
    fn mark(&mut self, entry_id: &str) {
        if let Self::Edited(entries) = self {
            entries.insert(entry_id.to_owned());
        }
    }
}

impl Default for EntryOrderChange {
    fn default() -> Self {
        Self::Edited(HashSet::new())
    }
}

pub(crate) struct FoldChildAppend {
    pub entry_id: String,
    pub parent: Vec<BlockId>,
    pub block: Vec<BlockId>,
}

pub(crate) struct ActivityActivation {
    pub entry_id: String,
    pub anchor: BlockId,
    pub block: Vec<BlockId>,
}

pub(crate) struct FoldLeafReplacement {
    pub entry_id: String,
    pub anchor: BlockId,
    pub parent: Vec<BlockId>,
    pub block: Vec<BlockId>,
}

/// Record the canonical edits that still need to reach the visible buffer.
#[derive(Default)]
pub(crate) struct SourceChanges {
    /// Entries whose visible block list needs rebuilding.
    pub dirty: HashSet<String>,
    /// Individual blocks whose contents changed without changing membership.
    pub block_dirty: HashSet<BlockId>,
    /// New blocks appended to existing entries.
    pub appended: Vec<(String, BlockId)>,
    /// Branches appended beneath an existing fold.
    pub appended_fold_child: Vec<FoldChildAppend>,
    /// Existing activity headings that gained a body.
    pub activated_activity: Vec<ActivityActivation>,
    /// Fold leaves replaced in place.
    pub replaced_fold_leaf: Vec<FoldLeafReplacement>,
    /// Body splices with stable node identities.
    pub body_dirty: Vec<BodyChange>,
    /// Entry additions, removals or selection changes.
    pub entry_order: EntryOrderChange,
}

impl SourceChanges {
    /// Discard edits incorporated into a fresh visible buffer.
    pub(crate) fn clear(&mut self) {
        self.dirty.clear();
        self.block_dirty.clear();
        self.appended.clear();
        self.appended_fold_child.clear();
        self.activated_activity.clear();
        self.replaced_fold_leaf.clear();
        self.body_dirty.clear();
        self.clear_entry_order();
    }

    /// Reset membership tracking after the visible order catches up.
    fn clear_entry_order(&mut self) {
        match &mut self.entry_order {
            EntryOrderChange::Edited(entries) => entries.clear(),
            EntryOrderChange::Scope => self.entry_order = EntryOrderChange::Edited(HashSet::new()),
        }
    }
}

struct SourceState {
    session_id: String,
    revision: u64,
    changes: SourceChanges,
}

/// Index rendered blocks by their ordered transcript entries.
pub struct EntryDocument {
    source: Option<Box<SourceState>>,
    pub document: BufferDocument,
    entry: Vec<EntryPosition>,
    entry_index: HashMap<String, usize>,
    synchronized: bool,
    entry_by_block: HashMap<BlockId, String>,
}

impl EntryDocument {
    pub fn initialize(
        document_id: DocumentId,
        session_id: String,
        timeline_revision: u64,
        entry: Vec<TranscriptEntry>,
    ) -> Result<Self> {
        ensure!(
            !session_id.is_empty(),
            "invalid transcript session identity"
        );
        ensure!(
            timeline_revision <= forge_buffer::MAX_COUNTER,
            "invalid timeline revision"
        );
        let mut document = Self::visible(document_id, entry)?;
        document.source = Some(Box::new(SourceState {
            session_id,
            revision: timeline_revision,
            changes: SourceChanges::default(),
        }));
        Ok(document)
    }

    /// Index visible entries without allocating a journal for derived edits.
    pub(crate) fn visible(document_id: DocumentId, entry: Vec<TranscriptEntry>) -> Result<Self> {
        let (position, block) = prepare_entries(entry)?;
        let entry_index = position
            .iter()
            .enumerate()
            .map(|(index, entry)| (entry.id.clone(), index))
            .collect();
        let entry_by_block = index_block_entries(&position, &block);
        Ok(Self {
            entry_by_block,
            document: BufferDocument::new(document_id, block)?,
            source: None,
            entry: position,
            entry_index,
            synchronized: true,
        })
    }

    pub fn mark_block_dirty(&mut self, block: &BlockId) {
        if self.entry_by_block.contains_key(block)
            && let Some(source) = &mut self.source
        {
            source.changes.block_dirty.insert(block.clone());
        }
    }

    /// Rebuild an entry when multiple structural edits were staged against its earlier layout.
    pub fn combine_section_changes(&mut self) {
        let Some(source) = &mut self.source else {
            return;
        };
        let changes = &mut source.changes;
        let structural_entries = changes
            .replaced_fold_leaf
            .iter()
            .map(|change| &change.entry_id)
            .chain(
                changes
                    .activated_activity
                    .iter()
                    .map(|change| &change.entry_id),
            )
            .chain(
                changes
                    .appended_fold_child
                    .iter()
                    .map(|change| &change.entry_id),
            )
            .chain(changes.appended.iter().map(|(entry_id, _)| entry_id))
            .chain(changes.body_dirty.iter().map(|change| &change.entry_id));
        let mut seen = HashSet::new();
        for entry_id in structural_entries {
            if !seen.insert(entry_id) {
                changes.dirty.insert(entry_id.clone());
            }
        }
    }

    pub fn entry_position(&self, id: &str) -> Option<usize> {
        self.entry_index.get(id).copied()
    }

    pub fn entry_for_block(&self, id: &BlockId) -> Option<&str> {
        self.entry_by_block.get(id).map(String::as_str)
    }

    /// Get the session owning the editable entries in this transcript.
    pub(crate) fn session_id(&self) -> Option<&str> {
        self.source.as_deref().map(|source| source.session_id.as_str())
    }

    /// Check that the entry ends in this block without visiting its preceding blocks.
    pub fn is_entry_tail(&self, entry_id: &str, block: &BlockId) -> bool {
        self.entry_position(entry_id)
            .and_then(|index| self.entry_range(index).ok())
            .zip(self.document.block_index(block))
            .is_some_and(|(range, block)| range.end.checked_sub(1) == Some(block))
    }

    /// Find the first entry after the insertion point, keeping chronological appends constant time.
    pub fn insertion_index(&self, precedes: impl Fn(&str) -> bool) -> usize {
        if self.entry.last().is_none_or(|entry| precedes(&entry.id)) {
            return self.entry.len();
        }
        self.entry.partition_point(|entry| precedes(&entry.id))
    }

    /// Iterate entry identities in document order without taking ownership.
    pub fn entry_ids(&self) -> impl DoubleEndedIterator<Item = &str> {
        self.entry.iter().map(|entry| entry.id.as_str())
    }

    /// Borrow edits that have not reached the visible buffer.
    pub(crate) fn changes(&self) -> &SourceChanges {
        &self.source.as_ref().expect("source transcript").changes
    }

    /// Borrow edits that have not reached the visible buffer.
    pub(crate) fn changes_mut(&mut self) -> &mut SourceChanges {
        &mut self.source.as_mut().expect("source transcript").changes
    }

    pub fn source_entry(&self, id: &str) -> Result<TranscriptSource<'_>> {
        let index = *self.entry_index.get(id).context("unknown source entry")?;
        Ok(TranscriptSource {
            id: &self.entry[index].id,
            block: self
                .document
                .blocks(self.document.revision(), self.entry_range(index)?)?
                .collect(),
        })
    }

    fn block_ids(&self, range: Range<usize>) -> Result<Vec<BlockId>> {
        Ok(self
            .document
            .blocks(self.document.revision(), range)?
            .map(|block| block.id.clone())
            .collect())
    }

    fn index_blocks(&mut self, entry_id: &str, blocks: &[BlockId]) {
        self.entry_by_block
            .extend(blocks.iter().map(|id| (id.clone(), entry_id.to_owned())));
    }

    fn remove_blocks(&mut self, blocks: &[BlockId]) {
        for id in blocks {
            self.entry_by_block.remove(id);
        }
    }

    pub fn snapshot(&self) -> Result<BufferSnapshot> {
        ensure!(
            self.synchronized,
            "transcript requires a new canonical snapshot"
        );
        Ok(self.document.snapshot())
    }

    /// Replace selected source entries after validating all their identities.
    pub fn replace_entries(&mut self, entry: Vec<TranscriptEntry>) -> Result<()> {
        ensure!(
            self.synchronized,
            "transcript requires a new canonical snapshot"
        );
        let mut identity = HashSet::new();
        let mut prepared = Vec::with_capacity(entry.len());
        for entry in entry {
            ensure!(
                identity.insert(entry.id.clone()),
                "duplicate transcript replacement identity"
            );
            let index = self
                .entry_position(&entry.id)
                .context("transcript entry to replace disappeared")?;
            validate_entry(&entry)?;
            prepared.push(TranscriptChange::Replace { index, entry });
        }
        self.apply_changes(prepared, drop)
    }

    /// Publish captured diff subtrees and their enclosing endpoints as one canonical edit.
    pub fn replace_diff_subtrees(
        &mut self,
        edits: Vec<DiffSubtreeEdit>,
    ) -> Result<Vec<DiffSubtreeChange>> {
        ensure!(
            self.synchronized,
            "transcript requires a new canonical snapshot"
        );
        // Certify each body against its retained heading and entry before preparing metadata.
        let mut entries = BTreeMap::<usize, Vec<(Range<usize>, DiffSubtreeEdit)>>::new();
        for edit in edits {
            let entry_index = self
                .entry_for_block(&edit.heading)
                .and_then(|id| self.entry_position(id))
                .context("timeline diff entry is missing")?;
            let start = self
                .document
                .block_index(&edit.heading)
                .context("timeline diff heading is missing")?;
            let end = self
                .document
                .block_index(&edit.previous_end)
                .context("timeline diff boundary disappeared")?;
            let entry = self.entry_range(entry_index)?;
            ensure!(
                entry.contains(&start) && entry.contains(&end) && end >= start,
                "timeline diff boundary exceeds its entry"
            );
            entries
                .entry(entry_index)
                .or_default()
                .push((start + 1..end + 1, edit));
        }

        let mut document_edits = Vec::new();
        let mut changes = Vec::new();
        let mut block_counts = Vec::with_capacity(entries.len());
        for (entry_index, mut bodies) in entries {
            bodies.sort_unstable_by_key(|(range, _)| range.start);
            ensure!(
                bodies
                    .windows(2)
                    .all(|pair| pair[0].0.end < pair[1].0.start),
                "timeline diff bodies overlap",
            );
            let entry = &self.entry[entry_index];
            let mut block_count = entry.blocks;
            let mut endpoints = HashMap::new();
            let mut headings = HashMap::new();
            for (range, edit) in &bodies {
                let boundary = edit
                    .block
                    .last()
                    .context("timeline diff replacement has no boundary")?
                    .id
                    .clone();
                headings.insert(edit.heading.clone(), boundary.clone());
                let mut removed = Vec::with_capacity(range.len());
                let mut retired_sections = Vec::new();
                for block in self
                    .document
                    .blocks(self.document.revision(), range.clone())?
                {
                    removed.push(block.id.clone());
                    if let Some(node) = &block.metadata.node {
                        retired_sections.push(node.id.0.clone());
                    }
                    retired_sections
                        .extend(block.metadata.fold.iter().map(|fold| fold.id.0.clone()));
                    endpoints.insert(block.id.clone(), boundary.clone());
                }
                block_count = block_count - range.len() + edit.block.len();
                changes.push(DiffSubtreeChange {
                    entry_id: entry.id.clone(),
                    heading: edit.heading.clone(),
                    removed,
                    retired_sections,
                    inserted: edit.block.iter().map(|block| block.id.clone()).collect(),
                });
            }
            block_counts.push((entry_index, block_count));

            // Borrow the gaps between bodies and copy only blocks whose fold endpoints move.
            let entry_range = self.entry_range(entry_index)?;
            let mut cursor = entry_range.start;
            for (index, gap_end) in bodies
                .iter()
                .map(|(range, _)| range.start)
                .chain(std::iter::once(entry_range.end))
                .enumerate()
            {
                for (offset, block) in self
                    .document
                    .blocks(self.document.revision(), cursor..gap_end)?
                    .enumerate()
                {
                    let boundary = |fold: &forge_buffer::block::FoldRange| {
                        headings
                            .get(&block.id)
                            .filter(|_| fold.id.0 == block.id.0)
                            .or_else(|| endpoints.get(&fold.end.block))
                            .filter(|boundary| {
                                *boundary != &fold.end.block
                                    || fold.end.position.row != 0
                                    || fold.end.position.column != 0
                            })
                    };
                    if !block
                        .metadata
                        .fold
                        .iter()
                        .any(|fold| boundary(fold).is_some())
                    {
                        continue;
                    }
                    let mut replacement = block.clone();
                    for fold in &mut replacement.metadata.fold {
                        if let Some(boundary) = boundary(fold) {
                            fold.end = BlockAnchor {
                                block: boundary.clone(),
                                position: TextPosition { row: 0, column: 0 },
                            };
                        }
                    }
                    let position = cursor + offset;
                    document_edits.push(SequenceEdit {
                        range: position..position + 1,
                        block: vec![replacement],
                    });
                }
                if let Some((body, _)) = bodies.get(index) {
                    cursor = body.end;
                }
            }
            document_edits.extend(bodies.into_iter().map(|(range, edit)| SequenceEdit {
                range,
                block: edit.block,
            }));
        }

        // Commit all source ranges before updating the entry and node indexes.
        self.document.edit_many(document_edits)?;
        for change in &changes {
            for id in &change.removed {
                self.entry_by_block.remove(id);
            }
        }
        for change in &changes {
            for id in &change.inserted {
                self.entry_by_block.insert(id.clone(), change.entry_id.clone());
            }
        }
        for (entry_index, count) in block_counts {
            self.entry[entry_index].blocks = count;
        }
        Ok(changes)
    }

    /// Insert saved entries at their chronological position.
    pub fn insert_history(
        &mut self,
        index: usize,
        entries: Vec<TranscriptEntry>,
    ) -> Result<()> {
        ensure!(self.synchronized, "transcript document is out of sync");
        ensure!(index <= self.entry.len(), "invalid history position");
        let offset = match self.entry.get(index) {
            Some(entry) => self
                .document
                .block_index(&entry.first)
                .context("transcript entry lost its first block")?,
            None => self.document.block_count(),
        };
        let (position, blocks) = prepare_entries(entries)?;
        ensure!(
            position
                .iter()
                .all(|entry| !self.entry_index.contains_key(&entry.id)),
            "duplicate transcript entry identity"
        );
        ensure!(
            blocks
                .iter()
                .all(|block| !self.entry_by_block.contains_key(&block.id)),
            "duplicate transcript block identity"
        );
        let entries = position
            .iter()
            .flat_map(|entry| std::iter::repeat_n(entry.id.as_str(), entry.blocks));
        let block_entries: Vec<_> = blocks
            .iter()
            .zip(entries)
            .map(|(block, entry_id)| (block.id.clone(), entry_id.to_owned()))
            .collect();
        self.document.edit(offset..offset, blocks)?;
        for entry in &position {
            let changes = self.changes_mut();
            changes.entry_order.mark(&entry.id);
            changes.dirty.insert(entry.id.clone());
        }
        self.entry_by_block.extend(block_entries);
        self.entry.splice(index..index, position);
        for (index, entry) in self.entry.iter().enumerate().skip(index) {
            self.entry_index.insert(entry.id.clone(), index);
        }
        Ok(())
    }

    /// Rebuild the source entries and record the revision of the selected scope.
    pub fn replace_scope(
        &mut self,
        entry: Vec<TranscriptEntry>,
        timeline_revision: u64,
    ) -> Result<()> {
        ensure!(
            self.synchronized && timeline_revision <= forge_buffer::MAX_COUNTER,
            "invalid transcript scope revision"
        );
        if entry.len() == self.entry.len()
            && self
                .entry
                .iter()
                .zip(&entry)
                .all(|(current, replacement)| current.id == replacement.id)
        {
            self.replace_entries(entry)?;
        } else {
            let (position, block) = prepare_entries(entry)?;
            let entry_by_block = index_block_entries(&position, &block);
            self.document.edit(0..self.document.block_count(), block)?;
            let changes = self.changes_mut();
            changes.entry_order = EntryOrderChange::Scope;
            changes.dirty = position.iter().map(|entry| entry.id.clone()).collect();
            self.entry_by_block = entry_by_block;
            self.entry = position;
            self.entry_index = self
                .entry
                .iter()
                .enumerate()
                .map(|(index, entry)| (entry.id.clone(), index))
                .collect();
        }
        self.source.as_mut().expect("source transcript").revision = timeline_revision;
        Ok(())
    }

    /// Apply one ordered provider event to its changed source entry ranges.
    pub fn apply_event(
        &mut self,
        session_id: &str,
        base: u64,
        next: u64,
        changes: Vec<TranscriptChange>,
    ) -> Result<()> {
        let source = self.source.as_ref().context("expected transcript source")?;
        ensure!(
            self.synchronized && session_id == source.session_id,
            "transcript event belongs to another session lifetime"
        );
        ensure!(
            base == source.revision
                && next == base.checked_add(1).context("timeline revision exhausted")?
                && next <= forge_buffer::MAX_COUNTER,
            "transcript event revision gap"
        );
        self.apply_changes(changes, drop)?;
        self.source.as_mut().expect("validated source").revision = next;
        Ok(())
    }

    /// Replace a block in its current entry while retaining its exchange identity.
    pub fn replace_block(&mut self, mut block: BufferBlock) -> Result<Option<BufferPatch>> {
        ensure!(
            self.synchronized,
            "transcript requires a new canonical snapshot"
        );
        if let Some(previous) = self.document.block(&block.id) {
            block
                .metadata
                .transcript_exchange
                .clone_from(&previous.metadata.transcript_exchange);
            block.metadata.exchange_opened_at_ms = previous.metadata.exchange_opened_at_ms;
        }
        let id = block.id.clone();
        let patch = self.document.replace_block(block)?;
        self.mark_block_dirty(&id);
        Ok(patch)
    }

    /// Edit source entries without advancing the source revision.
    pub fn edit(
        &mut self,
        changes: impl IntoIterator<Item = TranscriptChange>,
    ) -> Result<()> {
        self.apply_changes(changes, drop)
    }

    /// Edit visible entries and collect the patches sent to the editor.
    pub(crate) fn edit_with_patches(
        &mut self,
        changes: impl IntoIterator<Item = TranscriptChange>,
    ) -> Result<Vec<BufferPatch>> {
        let mut patches = Vec::new();
        self.apply_changes(changes, |patch| patches.push(patch))?;
        Ok(patches)
    }

    fn apply_changes(
        &mut self,
        changes: impl IntoIterator<Item = TranscriptChange>,
        mut keep_patch: impl FnMut(BufferPatch),
    ) -> Result<()> {
        ensure!(
            self.synchronized,
            "transcript requires a new canonical snapshot"
        );
        for change in changes {
            match self.apply_change(change) {
                Ok(Some(patch)) => keep_patch(patch),
                Ok(None) => {}
                Err(failure) => {
                    self.synchronized = false;
                    return Err(failure);
                }
            }
        }
        Ok(())
    }

    fn apply_change(&mut self, change: TranscriptChange) -> Result<Option<BufferPatch>> {
        match change {
            TranscriptChange::AppendFoldChild {
                entry_id,
                anchor,
                parent,
                block,
            } => {
                let ids = block_ids(&block);
                let patch = self.append_fold_child(&entry_id, &anchor, &parent, block)?;
                self.index_blocks(&entry_id, &ids);
                if let Some(source) = &mut self.source {
                    source.changes.appended_fold_child.push(FoldChildAppend {
                        entry_id,
                        parent,
                        block: ids,
                    });
                }
                Ok(patch)
            }
            TranscriptChange::ActivateActivity {
                entry_id,
                anchor,
                block,
            } => {
                ensure!(
                    self.is_entry_tail(&entry_id, &anchor)
                        && block.first().is_some_and(|block| block.id == anchor),
                    "activity activation changed its heading anchor"
                );
                let index = self.entry_position(&entry_id).expect("checked activity entry");
                let position = self.entry_range(index)?.end - 1;
                let ids = block_ids(&block);
                let patch = self.document.edit(position..position + 1, block)?;
                self.entry[index].blocks += ids.len() - 1;
                self.index_blocks(&entry_id, &ids);
                if let Some(source) = &mut self.source {
                    source.changes.activated_activity.push(ActivityActivation {
                        entry_id,
                        anchor,
                        block: ids,
                    });
                }
                Ok(patch)
            }
            TranscriptChange::ReplaceFoldLeaf {
                entry_id,
                anchor,
                parent,
                block,
            } => {
                let ids = block_ids(&block);
                let patch = self.replace_fold_leaf(&entry_id, &anchor, &parent, block)?;
                self.index_blocks(&entry_id, &ids);
                if let Some(source) = &mut self.source {
                    source.changes.replaced_fold_leaf.push(FoldLeafReplacement {
                        entry_id,
                        anchor,
                        parent,
                        block: ids,
                    });
                }
                Ok(patch)
            }
            TranscriptChange::AppendBlock { entry_id, block } => {
                let index = self
                    .entry_position(&entry_id)
                    .context("entry to append to is missing")?;
                let end = self.entry_range(index)?.end;
                let id = block.id.clone();
                let patch = self.document.splice(end..end, vec![*block])?;
                self.entry[index].blocks += 1;
                self.entry_by_block.insert(id.clone(), entry_id.clone());
                if let Some(source) = &mut self.source {
                    source.changes.appended.push((entry_id, id));
                }
                Ok(patch)
            }
            TranscriptChange::ToolBody {
                entry_id,
                anchor,
                removed,
                mut block,
                node,
            } => {
                let index = *self
                    .entry_index
                    .get(&entry_id)
                    .context("tool body entry is missing")?;
                let start = self
                    .document
                    .block_index(&anchor)
                    .context("tool body anchor is missing")?;
                let entry = self.entry_range(index)?;
                ensure!(
                    start >= entry.start && start + removed <= entry.end,
                    "tool body exceeds its entry"
                );
                let exchange = &self
                    .document
                    .block(&anchor)
                    .context("tool body anchor is missing")?
                    .metadata
                    .transcript_exchange;
                for block in &mut block {
                    block.metadata.transcript_exchange.clone_from(exchange);
                }
                let range = start..start + removed;
                let retired = self.block_ids(range.clone())?;
                let inserted = block_ids(&block);
                let patch = self.document.splice(range, block)?;
                self.entry[index].blocks = self.entry[index].blocks - removed + inserted.len();
                self.remove_blocks(&retired);
                self.index_blocks(&entry_id, &inserted);
                if let Some(source) = &mut self.source {
                    source.changes.body_dirty.push(BodyChange {
                        entry_id,
                        node,
                        anchor,
                        removed: retired,
                        inserted,
                    });
                }
                Ok(patch)
            }
            TranscriptChange::Block { block } => self.replace_block(*block),
            TranscriptChange::Insert { index, entry } => {
                validate_entry(&entry)?;
                ensure!(
                    index <= self.entry.len() && !self.entry_index.contains_key(&entry.id),
                    "invalid transcript insertion"
                );
                let start = if index == self.entry.len() {
                    self.document.block_count()
                } else {
                    self.entry_range(index)?.start
                };
                let position = EntryPosition {
                    id: entry.id,
                    first: entry.block[0].id.clone(),
                    blocks: entry.block.len(),
                };
                let ids = block_ids(&entry.block);
                let patch = self.document.edit(start..start, entry.block)?;
                self.index_blocks(&position.id, &ids);
                if let Some(source) = &mut self.source {
                    source.changes.entry_order.mark(&position.id);
                    source.changes.dirty.insert(position.id.clone());
                }
                self.entry_index.insert(position.id.clone(), index);
                self.entry.insert(index, position);
                self.reindex_suffix(index + 1);
                Ok(patch)
            }
            TranscriptChange::Replace { index, entry } => {
                validate_entry(&entry)?;
                ensure!(
                    self.entry
                        .get(index)
                        .is_some_and(|existing| existing.id == entry.id),
                    "transcript replacement identity differs"
                );
                let range = self.entry_range(index)?;
                let previous = self
                    .document
                    .blocks(self.document.revision(), range.clone())?
                    .collect::<Vec<_>>();
                let prefix = previous
                    .iter()
                    .copied()
                    .zip(&entry.block)
                    .take_while(|(left, right)| left == right)
                    .count();
                let suffix = previous[prefix..]
                    .iter()
                    .rev()
                    .copied()
                    .zip(entry.block[prefix..].iter().rev())
                    .take_while(|(left, right)| left == right)
                    .count();
                let retired = previous[prefix..previous.len() - suffix]
                    .iter()
                    .map(|block| block.id.clone())
                    .collect::<Vec<_>>();
                let position = EntryPosition {
                    id: entry.id,
                    first: entry.block[0].id.clone(),
                    blocks: entry.block.len(),
                };
                let end = entry.block.len() - suffix;
                let inserted = block_ids(&entry.block[prefix..end]);
                let changed = entry
                    .block
                    .into_iter()
                    .skip(prefix)
                    .take(end - prefix)
                    .collect();
                let patch = self
                    .document
                    .edit(range.start + prefix..range.end - suffix, changed)?;
                self.remove_blocks(&retired);
                self.index_blocks(&position.id, &inserted);
                if let Some(source) = &mut self.source {
                    source.changes.dirty.insert(position.id.clone());
                }
                self.entry[index] = position;
                Ok(patch)
            }
            TranscriptChange::Remove { index, id } => {
                ensure!(
                    self.entry.get(index).is_some_and(|entry| entry.id == id),
                    "transcript removal identity differs"
                );
                let range = self.entry_range(index)?;
                let retired = self.block_ids(range.clone())?;
                let patch = self.document.edit(range, Vec::new())?;
                self.remove_blocks(&retired);
                if let Some(source) = &mut self.source {
                    source.changes.entry_order.mark(&id);
                    source.changes.dirty.remove(&id);
                }
                self.entry.remove(index);
                self.entry_index.remove(&id);
                self.reindex_suffix(index);
                Ok(patch)
            }
        }
    }

    fn reindex_suffix(&mut self, start: usize) {
        for (offset, entry) in self.entry[start..].iter().enumerate() {
            *self.entry_index.get_mut(&entry.id).expect("indexed entry") = start + offset;
        }
    }

    /// Extend only the selected enclosing folds when appending a sibling branch.
    fn append_fold_child(
        &mut self,
        entry_id: &str,
        anchor: &BlockId,
        parent: &[BlockId],
        block: Vec<BufferBlock>,
    ) -> Result<Option<BufferPatch>> {
        use forge_buffer::block::{BlockAnchor, TextPosition};
        use forge_buffer::sequence::SequenceEdit;

        let entry_index = self
            .entry_position(entry_id)
            .context("fold child entry is missing")?;
        let entry = self.entry_range(entry_index)?;
        let anchor_index = self
            .document
            .block_index(anchor)
            .context("fold child anchor is missing")?;
        ensure!(
            entry.contains(&anchor_index),
            "fold child anchor belongs to a different entry"
        );
        let prior_end = TextPosition {
            row: self
                .document
                .block(anchor)
                .context("fold child anchor is missing")?
                .text
                .row_count(),
            column: 0,
        };
        let last = block.last().context("fold child append has no blocks")?;
        let new_end = BlockAnchor {
            block: last.id.clone(),
            position: TextPosition {
                row: last.text.row_count(),
                column: 0,
            },
        };
        let rows: usize = block.iter().map(|block| block.text.row_count()).sum();
        let bytes: usize = block.iter().map(|block| block.text.byte_count()).sum();
        let count = block.len();
        let mut edits = Vec::with_capacity(parent.len() + 1);
        for id in parent {
            let index = self
                .document
                .block_index(id)
                .context("fold child parent is missing")?;
            ensure!(
                entry.contains(&index) && index <= anchor_index,
                "fold child parent belongs to a different entry"
            );
            let mut parent = self
                .document
                .block(id)
                .context("fold child parent is missing")?
                .clone();
            let node = parent
                .metadata
                .node
                .as_mut()
                .context("fold child parent has no node")?;
            let fold = parent
                .metadata
                .fold
                .iter_mut()
                .find(|fold| fold.id == node.id)
                .context("fold child parent has no fold")?;
            if &fold.end.block == anchor && fold.end.position == prior_end {
                fold.end = new_end.clone();
            }
            if let Some(section) = parent
                .metadata
                .section
                .iter_mut()
                .find(|section| section.id == node.id)
            {
                node.loaded_rows += rows;
                node.loaded_bytes += bytes;
                section.revision = self.document.revision().0 + 1;
            }
            edits.push(SequenceEdit {
                range: index..index + 1,
                block: vec![parent],
            });
        }
        edits.push(SequenceEdit {
            range: anchor_index + 1..anchor_index + 1,
            block,
        });
        let patch = self.document.edit_many(edits)?;
        self.entry[entry_index].blocks += count;
        Ok(patch)
    }

    fn replace_fold_leaf(
        &mut self,
        entry_id: &str,
        anchor: &BlockId,
        parent: &[BlockId],
        block: Vec<BufferBlock>,
    ) -> Result<Option<BufferPatch>> {
        use forge_buffer::block::{BlockAnchor, TextPosition};
        use forge_buffer::sequence::SequenceEdit;

        let entry_id = self
            .entry_position(entry_id)
            .context("fold leaf entry is missing")?;
        let entry = self.entry_range(entry_id)?;
        let position = self
            .document
            .block_index(anchor)
            .context("fold leaf anchor is missing")?;
        ensure!(
            entry.contains(&position) && block.first().is_some_and(|first| first.id == *anchor),
            "fold leaf anchor belongs to a different entry"
        );
        let previous = self
            .document
            .block(anchor)
            .context("fold leaf anchor is missing")?;
        let prior_end = TextPosition {
            row: previous.text.row_count(),
            column: 0,
        };
        let last = block.last().context("fold leaf has no replacement")?;
        let end = BlockAnchor {
            block: last.id.clone(),
            position: TextPosition {
                row: last.text.row_count(),
                column: 0,
            },
        };
        let count = block.len();
        let rows: usize = block.iter().map(|block| block.text.row_count()).sum();
        let bytes: usize = block.iter().map(|block| block.text.byte_count()).sum();
        let mut edits = Vec::with_capacity(parent.len() + 1);
        for id in parent {
            let index = self
                .document
                .block_index(id)
                .context("fold leaf ancestor is missing")?;
            ensure!(
                entry.contains(&index) && index < position,
                "fold leaf ancestor belongs to a different entry"
            );
            let mut ancestor = self
                .document
                .block(id)
                .context("fold leaf ancestor is missing")?
                .clone();
            let node = ancestor
                .metadata
                .node
                .as_mut()
                .context("fold leaf ancestor has no node")?;
            if let Some(fold) = ancestor
                .metadata
                .fold
                .iter_mut()
                .find(|fold| fold.id == node.id)
                && fold.end.block == *anchor
                && fold.end.position == prior_end
            {
                fold.end = end.clone();
            }
            if let Some(section) = ancestor
                .metadata
                .section
                .iter_mut()
                .find(|section| section.id == node.id)
            {
                node.loaded_rows =
                    node.loaded_rows.saturating_sub(previous.text.row_count()) + rows;
                node.loaded_bytes =
                    node.loaded_bytes.saturating_sub(previous.text.byte_count()) + bytes;
                section.revision = self.document.revision().0 + 1;
            }
            edits.push(SequenceEdit {
                range: index..index + 1,
                block: vec![ancestor],
            });
        }
        edits.push(SequenceEdit {
            range: position..position + 1,
            block,
        });
        let patch = self.document.edit_many(edits)?;
        self.entry[entry_id].blocks += count - 1;
        Ok(patch)
    }

    fn entry_range(&self, index: usize) -> Result<Range<usize>> {
        let entry = self.entry.get(index).context("unknown transcript entry")?;
        let start = self
            .document
            .block_index(&entry.first)
            .context("transcript entry lost its first block")?;
        Ok(start..start + entry.blocks)
    }
}

fn block_ids(blocks: &[BufferBlock]) -> Vec<BlockId> {
    blocks.iter().map(|block| block.id.clone()).collect()
}

fn index_block_entries(entry: &[EntryPosition], blocks: &[BufferBlock]) -> HashMap<BlockId, String> {
    let entries = entry
        .iter()
        .flat_map(|entry| std::iter::repeat_n(entry.id.as_str(), entry.blocks));
    blocks
        .iter()
        .zip(entries)
        .map(|(block, entry_id)| (block.id.clone(), entry_id.to_owned()))
        .collect()
}

fn prepare_entries(entry: Vec<TranscriptEntry>) -> Result<(Vec<EntryPosition>, Vec<BufferBlock>)> {
    let mut identities = HashSet::new();
    let mut position = Vec::new();
    let mut block = Vec::new();
    for entry in entry {
        validate_entry(&entry)?;
        ensure!(
            identities.insert(entry.id.clone()),
            "duplicate transcript entry identity"
        );
        position.push(EntryPosition {
            id: entry.id,
            first: entry.block[0].id.clone(),
            blocks: entry.block.len(),
        });
        block.extend(entry.block);
    }
    Ok((position, block))
}

fn validate_entry(entry: &TranscriptEntry) -> Result<()> {
    ensure!(
        !entry.id.is_empty() && !entry.block.is_empty(),
        "invalid transcript entry"
    );
    for block in &entry.block {
        block.validate()?;
    }
    Ok(())
}
