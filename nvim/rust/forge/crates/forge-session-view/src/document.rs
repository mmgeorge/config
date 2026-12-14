use std::collections::{BTreeMap, HashMap, HashSet};
use std::ops::Range;

use crate::error::{Context, Result, ensure};
use forge_buffer::block::{BlockAnchor, BufferBlock, TextPosition};
use forge_buffer::document::BufferDocument;
use forge_buffer::identity::{BlockId, DocumentId};
use forge_buffer::patch::{BufferPatch, BufferSnapshot};
use forge_buffer::sequence::SequenceEdit;
use forge_buffer::view::DocumentViews;

pub struct TranscriptEntry {
    pub id: String,
    pub block: Vec<BufferBlock>,
}

/// Borrows canonical blocks for read-only projection without copying hidden bodies.
pub struct TranscriptSource<'source> {
    pub id: &'source str,
    pub block: Vec<&'source BufferBlock>,
}

pub enum TranscriptChange {
    Block {
        block: Box<BufferBlock>,
    },
    AppendBlock {
        owner: String,
        block: Box<BufferBlock>,
    },
    AppendFoldChild {
        owner: String,
        anchor: BlockId,
        parent: Vec<BlockId>,
        block: Vec<BufferBlock>,
    },
    ActivateActivity {
        owner: String,
        anchor: BlockId,
        block: Vec<BufferBlock>,
    },
    PromoteActivityMessage {
        owner: String,
        heading: Box<BufferBlock>,
        response: Box<BufferBlock>,
    },
    ReplaceFoldLeaf {
        owner: String,
        anchor: BlockId,
        parent: Vec<BlockId>,
        block: Vec<BufferBlock>,
    },
    ToolBody {
        owner: String,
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
    pub owner: String,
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

/// Identify a committed diff branch for the loaded section projection.
pub struct DiffSubtreeChange {
    pub owner: String,
    pub heading: BlockId,
    pub removed: Vec<BlockId>,
    pub retired_sections: Vec<String>,
    inserted: Vec<BlockId>,
}

/// Identifies changed entry membership for the loaded transcript projection.
pub(crate) enum EntryOrderChange {
    Edited(HashSet<String>),
    Scope,
}

impl EntryOrderChange {
    fn mark(&mut self, owner: &str) {
        if let Self::Edited(owners) = self {
            owners.insert(owner.to_owned());
        }
    }
}

enum TrackingChange {
    Block(BlockId),
    AppendBlock {
        owner: String,
        block: BlockId,
    },
    AppendFoldChild(FoldChildAppend),
    ActivateActivity(ActivityActivation),
    PromoteActivityMessage(ActivityPromotion),
    ReplaceFoldLeaf(FoldLeafReplacement),
    Body(BodyChange),
    Entry {
        owner: String,
        removed: Vec<BlockId>,
        inserted: Vec<BlockId>,
        structural: bool,
    },
    Remove {
        owner: String,
        removed: Vec<BlockId>,
    },
}

pub(crate) struct FoldChildAppend {
    pub owner: String,
    pub parent: Vec<BlockId>,
    pub block: Vec<BlockId>,
}

pub(crate) struct ActivityActivation {
    pub owner: String,
    pub anchor: BlockId,
    pub block: Vec<BlockId>,
}

/// Locates a retained message promoted out of its original activity fold.
pub(crate) struct ActivityPromotion {
    pub owner: String,
    pub heading: BlockId,
    pub response: BlockId,
}

pub(crate) struct FoldLeafReplacement {
    pub owner: String,
    pub anchor: BlockId,
    pub parent: Vec<BlockId>,
    pub block: Vec<BlockId>,
}

pub struct TranscriptDocument {
    session_id: String,
    timeline_revision: u64,
    pub document: BufferDocument,
    entry: Vec<EntryPosition>,
    entry_index: HashMap<String, usize>,
    synchronized: bool,
    pub(crate) dirty: HashSet<String>,
    pub(crate) block_dirty: HashSet<BlockId>,
    pub(crate) appended: Vec<(String, BlockId)>,
    pub(crate) appended_fold_child: Vec<FoldChildAppend>,
    pub(crate) activated_activity: Vec<ActivityActivation>,
    pub(crate) promoted_activity: Vec<ActivityPromotion>,
    pub(crate) replaced_fold_leaf: Vec<FoldLeafReplacement>,
    pub(crate) body_dirty: Vec<BodyChange>,
    pub(crate) entry_order: EntryOrderChange,
    block_owner: HashMap<BlockId, String>,
    pub views: DocumentViews,
}

impl TranscriptDocument {
    /// Initialize the canonical entries and establish the first window width together.
    pub fn open_projected(
        id: DocumentId,
        session: String,
        revision: u64,
        entries: Vec<TranscriptEntry>,
        view: forge_buffer::identity::ViewId,
        width: forge_buffer::width::WidthProfile,
    ) -> Result<Self> {
        let mut transcript = Self::initialize(id, session, revision, entries)?;
        transcript.views.open(view, width)?;
        Ok(transcript)
    }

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
        let (position, block) = prepare_entries(entry)?;
        let entry_index = position
            .iter()
            .enumerate()
            .map(|(index, entry)| (entry.id.clone(), index))
            .collect();
        let mut block_owner = HashMap::new();
        let mut offset = 0;
        for entry in &position {
            for block in &block[offset..offset + entry.blocks] {
                block_owner.insert(block.id.clone(), entry.id.clone());
            }
            offset += entry.blocks;
        }
        Ok(Self {
            block_owner,
            dirty: position.iter().map(|entry| entry.id.clone()).collect(),
            block_dirty: HashSet::new(),
            appended: Vec::new(),
            appended_fold_child: Vec::new(),
            activated_activity: Vec::new(),
            promoted_activity: Vec::new(),
            replaced_fold_leaf: Vec::new(),
            body_dirty: Vec::new(),
            entry_order: EntryOrderChange::Scope,
            document: BufferDocument::new(document_id, block)?,
            session_id,
            timeline_revision,
            entry: position,
            entry_index,
            synchronized: true,
            views: DocumentViews::default(),
        })
    }

    pub fn mark_block_dirty(&mut self, block: &BlockId) {
        if self.block_owner.contains_key(block) {
            self.block_dirty.insert(block.clone());
        }
    }

    /// Reproject an entry when multiple structural edits were staged against its earlier layout.
    pub fn combine_section_changes(&mut self) {
        let structural_owners = self
            .promoted_activity
            .iter()
            .map(|change| &change.owner)
            .chain(self.replaced_fold_leaf.iter().map(|change| &change.owner))
            .chain(self.activated_activity.iter().map(|change| &change.owner))
            .chain(self.appended_fold_child.iter().map(|change| &change.owner))
            .chain(self.appended.iter().map(|(owner, _)| owner))
            .chain(self.body_dirty.iter().map(|change| &change.owner));
        let mut seen = HashSet::new();
        for owner in structural_owners {
            if !seen.insert(owner) {
                self.dirty.insert(owner.clone());
            }
        }
    }

    pub fn entry_position(&self, id: &str) -> Option<usize> {
        self.entry_index.get(id).copied()
    }

    pub fn block_owner(&self, id: &BlockId) -> Option<&str> {
        self.block_owner.get(id).map(String::as_str)
    }

    /// Check that the owner ends in this block without visiting its preceding blocks.
    pub fn is_entry_tail(&self, owner: &str, block: &BlockId) -> bool {
        self.entry_position(owner)
            .and_then(|index| self.entry_range(index).ok())
            .zip(self.document.block_index(block))
            .is_some_and(|(range, block)| range.end.checked_sub(1) == Some(block))
    }

    /// Find the first entry after a new owner, keeping chronological appends constant time.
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

    /// Clear membership changes after projecting the current source revision.
    pub(crate) fn clear_entry_order(&mut self) {
        match &mut self.entry_order {
            EntryOrderChange::Edited(owners) => owners.clear(),
            EntryOrderChange::Scope => self.entry_order = EntryOrderChange::Edited(HashSet::new()),
        }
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

    fn entry_block_ids(&self, id: &str) -> Result<Vec<BlockId>> {
        let Some(index) = self.entry_index.get(id).copied() else {
            return Ok(Vec::new());
        };
        Ok(self
            .document
            .blocks(self.document.revision(), self.entry_range(index)?)?
            .map(|block| block.id.clone())
            .collect())
    }

    fn prepare_tracking(&self, change: &TranscriptChange) -> Result<TrackingChange> {
        Ok(match change {
            TranscriptChange::Block { block } => TrackingChange::Block(block.id.clone()),
            TranscriptChange::AppendBlock { owner, block } => TrackingChange::AppendBlock {
                owner: owner.clone(),
                block: block.id.clone(),
            },
            TranscriptChange::AppendFoldChild {
                owner,
                parent,
                block,
                ..
            } => TrackingChange::AppendFoldChild(FoldChildAppend {
                owner: owner.clone(),
                parent: parent.clone(),
                block: block.iter().map(|block| block.id.clone()).collect(),
            }),
            TranscriptChange::ActivateActivity {
                owner,
                anchor,
                block,
            } => TrackingChange::ActivateActivity(ActivityActivation {
                owner: owner.clone(),
                anchor: anchor.clone(),
                block: block.iter().map(|block| block.id.clone()).collect(),
            }),
            TranscriptChange::PromoteActivityMessage {
                owner,
                heading,
                response,
            } => TrackingChange::PromoteActivityMessage(ActivityPromotion {
                owner: owner.clone(),
                heading: heading.id.clone(),
                response: response.id.clone(),
            }),
            TranscriptChange::ReplaceFoldLeaf {
                owner,
                anchor,
                parent,
                block,
            } => TrackingChange::ReplaceFoldLeaf(FoldLeafReplacement {
                owner: owner.clone(),
                anchor: anchor.clone(),
                parent: parent.clone(),
                block: block.iter().map(|block| block.id.clone()).collect(),
            }),
            TranscriptChange::ToolBody {
                owner,
                node,
                anchor,
                removed,
                block,
            } => {
                let start = self
                    .document
                    .block_index(anchor)
                    .context("tool body anchor is missing")?;
                let removed = self
                    .document
                    .blocks(self.document.revision(), start..start + removed)?
                    .map(|block| block.id.clone())
                    .collect();
                TrackingChange::Body(BodyChange {
                    owner: owner.clone(),
                    node: node.clone(),
                    anchor: anchor.clone(),
                    removed,
                    inserted: block.iter().map(|block| block.id.clone()).collect(),
                })
            }
            TranscriptChange::Insert { entry, .. } | TranscriptChange::Replace { entry, .. } => {
                TrackingChange::Entry {
                    owner: entry.id.clone(),
                    removed: self.entry_block_ids(&entry.id)?,
                    inserted: entry.block.iter().map(|block| block.id.clone()).collect(),
                    structural: matches!(change, TranscriptChange::Insert { .. }),
                }
            }
            TranscriptChange::Remove { id, .. } => TrackingChange::Remove {
                owner: id.clone(),
                removed: self.entry_block_ids(id)?,
            },
        })
    }

    fn commit_tracking(&mut self, change: TrackingChange) {
        match change {
            TrackingChange::Block(block) => self.mark_block_dirty(&block),
            TrackingChange::AppendBlock { owner, block } => {
                self.block_owner.insert(block.clone(), owner.clone());
                self.appended.push((owner, block));
            }
            TrackingChange::AppendFoldChild(change) => {
                for block in &change.block {
                    self.block_owner.insert(block.clone(), change.owner.clone());
                }
                self.appended_fold_child.push(change);
            }
            TrackingChange::ActivateActivity(change) => {
                for block in &change.block {
                    self.block_owner.insert(block.clone(), change.owner.clone());
                }
                self.activated_activity.push(change);
            }
            TrackingChange::PromoteActivityMessage(change) => {
                self.block_owner
                    .insert(change.response.clone(), change.owner.clone());
                self.promoted_activity.push(change);
            }
            TrackingChange::ReplaceFoldLeaf(change) => {
                for block in &change.block {
                    self.block_owner.insert(block.clone(), change.owner.clone());
                }
                self.replaced_fold_leaf.push(change);
            }
            TrackingChange::Body(change) => {
                for id in &change.removed {
                    self.block_owner.remove(id);
                }
                for id in &change.inserted {
                    self.block_owner.insert(id.clone(), change.owner.clone());
                }
                self.body_dirty.push(change);
            }
            TrackingChange::Entry {
                owner,
                removed,
                inserted,
                structural,
            } => {
                if structural {
                    self.entry_order.mark(&owner);
                }
                self.dirty.insert(owner.clone());
                for id in removed {
                    self.block_owner.remove(&id);
                }
                for id in inserted {
                    self.block_owner.insert(id, owner.clone());
                }
            }
            TrackingChange::Remove { owner, removed } => {
                self.entry_order.mark(&owner);
                self.dirty.remove(&owner);
                for id in removed {
                    self.block_owner.remove(&id);
                }
            }
        }
    }
    pub fn snapshot(&self) -> Result<BufferSnapshot> {
        ensure!(
            self.synchronized,
            "transcript requires a new canonical snapshot"
        );
        Ok(self.document.snapshot())
    }

    pub fn apply_layout(&mut self, entry: Vec<TranscriptEntry>) -> Result<Vec<BufferPatch>> {
        ensure!(
            self.synchronized && entry.len() == self.entry.len(),
            "layout source differs from canonical timeline"
        );
        for (current, replacement) in self.entry.iter().zip(&entry) {
            ensure!(
                current.id == replacement.id,
                "layout changed a timeline entry identity"
            );
            validate_entry(replacement)?;
        }
        self.replace_entries(entry)
    }

    pub fn replace_entries(&mut self, entry: Vec<TranscriptEntry>) -> Result<Vec<BufferPatch>> {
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
                .context("transcript replacement owner disappeared")?;
            validate_entry(&entry)?;
            prepared.push((index, entry));
        }
        let mut patch = Vec::new();
        for (index, entry) in prepared {
            match self.apply_change(TranscriptChange::Replace { index, entry }) {
                Ok(Some(applied)) => patch.push(applied),
                Ok(None) => {}
                Err(failure) => {
                    self.synchronized = false;
                    return Err(failure);
                }
            }
        }
        Ok(patch)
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
        let mut owners = BTreeMap::<usize, Vec<(Range<usize>, DiffSubtreeEdit)>>::new();
        for edit in edits {
            let owner = self
                .block_owner(&edit.heading)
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
            let entry = self.entry_range(owner)?;
            ensure!(
                entry.contains(&start) && entry.contains(&end) && end >= start,
                "timeline diff boundary exceeds its entry"
            );
            owners
                .entry(owner)
                .or_default()
                .push((start + 1..end + 1, edit));
        }

        let mut document_edits = Vec::new();
        let mut changes = Vec::new();
        let mut block_counts = Vec::with_capacity(owners.len());
        for (owner, mut bodies) in owners {
            bodies.sort_unstable_by_key(|(range, _)| range.start);
            ensure!(
                bodies
                    .windows(2)
                    .all(|pair| pair[0].0.end < pair[1].0.start),
                "timeline diff bodies overlap",
            );
            let entry = &self.entry[owner];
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
                    owner: entry.id.clone(),
                    heading: edit.heading.clone(),
                    removed,
                    retired_sections,
                    inserted: edit.block.iter().map(|block| block.id.clone()).collect(),
                });
            }
            block_counts.push((owner, block_count));

            // Borrow the gaps between bodies and copy only blocks whose fold endpoints move.
            let entry_range = self.entry_range(owner)?;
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

        // Commit all source ranges before advancing the owner and node indexes.
        self.document.edit_many(document_edits)?;
        for change in &changes {
            for id in &change.removed {
                self.block_owner.remove(id);
            }
        }
        for change in &changes {
            for id in &change.inserted {
                self.block_owner.insert(id.clone(), change.owner.clone());
            }
        }
        for (owner, count) in block_counts {
            self.entry[owner].blocks = count;
        }
        Ok(changes)
    }

    /// Insert saved entries at their chronological position.
    pub fn insert_history(
        &mut self,
        index: usize,
        entries: Vec<TranscriptEntry>,
    ) -> Result<Option<BufferPatch>> {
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
                .all(|block| !self.block_owner.contains_key(&block.id)),
            "duplicate transcript block identity"
        );
        let owners = position
            .iter()
            .flat_map(|entry| std::iter::repeat_n(entry.id.as_str(), entry.blocks));
        let ownership: Vec<_> = blocks
            .iter()
            .zip(owners)
            .map(|(block, owner)| (block.id.clone(), owner.to_owned()))
            .collect();
        let patch = self.document.edit(offset..offset, blocks)?;
        for entry in &position {
            self.entry_order.mark(&entry.id);
            self.dirty.insert(entry.id.clone());
        }
        self.block_owner.extend(ownership);
        self.entry.splice(index..index, position);
        for (index, entry) in self.entry.iter().enumerate().skip(index) {
            self.entry_index.insert(entry.id.clone(), index);
        }
        Ok(patch)
    }

    pub fn replace_scope(
        &mut self,
        entry: Vec<TranscriptEntry>,
        timeline_revision: u64,
    ) -> Result<Vec<BufferPatch>> {
        ensure!(
            self.synchronized && timeline_revision <= forge_buffer::MAX_COUNTER,
            "invalid transcript scope revision"
        );
        let patch = if entry.len() == self.entry.len()
            && self
                .entry
                .iter()
                .zip(&entry)
                .all(|(current, replacement)| current.id == replacement.id)
        {
            self.apply_layout(entry)?
        } else {
            let (position, block) = prepare_entries(entry)?;
            let mut block_owner = HashMap::new();
            let mut start = 0;
            for entry in &position {
                for block in &block[start..start + entry.blocks] {
                    block_owner.insert(block.id.clone(), entry.id.clone());
                }
                start += entry.blocks;
            }
            let patch = self.document.edit(0..self.document.block_count(), block)?;
            self.entry_order = EntryOrderChange::Scope;
            self.dirty = position.iter().map(|entry| entry.id.clone()).collect();
            self.block_owner = block_owner;
            self.entry = position;
            self.entry_index = self
                .entry
                .iter()
                .enumerate()
                .map(|(index, entry)| (entry.id.clone(), index))
                .collect();
            patch.into_iter().collect()
        };
        self.timeline_revision = timeline_revision;
        Ok(patch)
    }

    /// Applies one ordered provider event, touching only its changed entry ranges.
    pub fn apply_event(
        &mut self,
        session_id: &str,
        base: u64,
        next: u64,
        changes: Vec<TranscriptChange>,
    ) -> Result<Vec<BufferPatch>> {
        ensure!(
            self.synchronized && session_id == self.session_id,
            "transcript event belongs to another session lifetime"
        );
        ensure!(
            base == self.timeline_revision
                && next == base.checked_add(1).context("timeline revision exhausted")?
                && next <= forge_buffer::MAX_COUNTER,
            "transcript event revision gap"
        );
        let result = changes
            .into_iter()
            .try_fold(Vec::new(), |mut patch, change| {
                if let Some(applied) = self.apply_change(change)? {
                    patch.push(applied);
                }
                Ok::<_, crate::SessionViewError>(patch)
            });
        match result {
            Ok(patch) => {
                self.timeline_revision = next;
                Ok(patch)
            }
            Err(error) => {
                self.synchronized = false;
                Err(error)
            }
        }
    }

    /// Replaces the active block without traversing unrelated transcript entries.
    pub fn append(&mut self, block: BufferBlock) -> Result<Option<BufferPatch>> {
        ensure!(
            self.synchronized,
            "transcript requires a new canonical snapshot"
        );
        self.mark_block_dirty(&block.id);
        self.replace_block(block)
    }

    fn replace_block(&mut self, mut block: BufferBlock) -> Result<Option<BufferPatch>> {
        if let Some(previous) = self.document.block(&block.id) {
            block
                .metadata
                .transcript_exchange
                .clone_from(&previous.metadata.transcript_exchange);
            block.metadata.exchange_opened_at_ms = previous.metadata.exchange_opened_at_ms;
        }
        Ok(self.document.replace_block(block)?)
    }

    /// Changes tool layout without advancing the canonical timeline or scanning other entries.
    pub fn tool_layout(&mut self, changes: Vec<TranscriptChange>) -> Result<Vec<BufferPatch>> {
        ensure!(
            self.synchronized,
            "transcript requires a new canonical snapshot"
        );
        let mut patches = Vec::new();
        for change in changes {
            match self.apply_change(change) {
                Ok(Some(patch)) => patches.push(patch),
                Ok(None) => {}
                Err(failure) => {
                    self.synchronized = false;
                    return Err(failure);
                }
            }
        }
        Ok(patches)
    }

    fn apply_change(&mut self, change: TranscriptChange) -> Result<Option<BufferPatch>> {
        let tracking = self.prepare_tracking(&change)?;
        let patch: Result<Option<BufferPatch>> = match change {
            TranscriptChange::AppendFoldChild {
                owner,
                anchor,
                parent,
                block,
            } => self.append_fold_child(&owner, &anchor, &parent, block),
            TranscriptChange::ActivateActivity {
                owner,
                anchor,
                block,
            } => {
                ensure!(
                    self.is_entry_tail(&owner, &anchor)
                        && block.first().is_some_and(|block| block.id == anchor),
                    "activity activation changed its heading anchor"
                );
                let index = self.entry_position(&owner).expect("checked activity owner");
                let position = self.entry_range(index)?.end - 1;
                let added = block.len() - 1;
                let patch = self.document.edit(position..position + 1, block)?;
                self.entry[index].blocks += added;
                Ok(patch)
            }
            TranscriptChange::PromoteActivityMessage {
                owner,
                heading,
                response,
            } => self.promote_activity_message(&owner, *heading, *response),
            TranscriptChange::ReplaceFoldLeaf {
                owner,
                anchor,
                parent,
                block,
            } => self.replace_fold_leaf(&owner, &anchor, &parent, block),
            TranscriptChange::AppendBlock { owner, block } => {
                let index = self
                    .entry_position(&owner)
                    .context("append owner is missing")?;
                let end = self.entry_range(index)?.end;
                let patch = self.document.splice(end..end, vec![*block])?;
                self.entry[index].blocks += 1;
                Ok(patch)
            }
            TranscriptChange::ToolBody {
                owner,
                anchor,
                removed,
                mut block,
                ..
            } => {
                let index = *self
                    .entry_index
                    .get(&owner)
                    .context("tool body entry is missing")?;
                let start = self
                    .document
                    .block_index(&anchor)
                    .context("tool body anchor is missing")?;
                let entry = self.entry_range(index)?;
                ensure!(
                    start >= entry.start && start + removed <= entry.end,
                    "tool body exceeds its owner"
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
                let inserted = block.len();
                let patch = self.document.splice(start..start + removed, block)?;
                self.entry[index].blocks = self.entry[index].blocks - removed + inserted;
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
                let patch = self.document.edit(start..start, entry.block)?;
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
                let mut prefix = 0;
                let mut suffix = 0;
                {
                    let previous = self
                        .document
                        .blocks(self.document.revision(), range.clone())?
                        .collect::<Vec<_>>();
                    while prefix < previous.len().min(entry.block.len())
                        && previous[prefix] == &entry.block[prefix]
                    {
                        prefix += 1;
                    }
                    while suffix < (previous.len() - prefix).min(entry.block.len() - prefix)
                        && previous[previous.len() - suffix - 1]
                            == &entry.block[entry.block.len() - suffix - 1]
                    {
                        suffix += 1;
                    }
                }
                let position = EntryPosition {
                    id: entry.id,
                    first: entry.block[0].id.clone(),
                    blocks: entry.block.len(),
                };
                let end = entry.block.len() - suffix;
                let changed = entry
                    .block
                    .into_iter()
                    .skip(prefix)
                    .take(end - prefix)
                    .collect();
                let patch = self
                    .document
                    .edit(range.start + prefix..range.end - suffix, changed)?;
                self.entry[index] = position;
                Ok(patch)
            }
            TranscriptChange::Remove { index, id } => {
                ensure!(
                    self.entry.get(index).is_some_and(|entry| entry.id == id),
                    "transcript removal identity differs"
                );
                let range = self.entry_range(index)?;
                let patch = self.document.edit(range, Vec::new())?;
                self.entry.remove(index);
                self.entry_index.remove(&id);
                self.reindex_suffix(index);
                Ok(patch)
            }
        };
        let patch = patch?;
        self.commit_tracking(tracking);
        Ok(patch)
    }

    fn reindex_suffix(&mut self, start: usize) {
        for (offset, entry) in self.entry[start..].iter().enumerate() {
            *self.entry_index.get_mut(&entry.id).expect("indexed entry") = start + offset;
        }
    }

    /// Shorten the activity fold at its last child before promoting that child's block.
    pub fn activity_heading_before_promotion(
        &self,
        owner: &str,
        id: &BlockId,
        response: &BlockId,
        source_remains: Option<bool>,
    ) -> Result<Option<BufferBlock>> {
        use forge_buffer::block::{BlockAnchor, TextPosition};

        if self.block_owner(id) != Some(owner) {
            return Ok(None);
        }
        let Some(mut heading) = self.document.block(id).cloned() else {
            return Ok(None);
        };
        let Some(node) = &mut heading.metadata.node else {
            return Ok(None);
        };
        if node.more {
            return Ok(None);
        }
        let (last, remains) = if let Some(child) = self.document.block(response) {
            if !self.is_entry_tail(owner, response)
                || child
                    .metadata
                    .node
                    .as_ref()
                    .and_then(|child| child.parent.as_ref())
                    != Some(&node.id)
            {
                return Ok(None);
            }
            let Some(fold) = heading
                .metadata
                .fold
                .iter_mut()
                .find(|fold| fold.id == node.id)
            else {
                return Ok(None);
            };
            if &fold.end.block != response
                || fold.end.position
                    != (TextPosition {
                        row: child.text.row_count(),
                        column: 0,
                    })
            {
                return Ok(None);
            }
            let Some(previous) = self
                .document
                .block_index(response)
                .and_then(|index| index.checked_sub(1))
            else {
                return Ok(None);
            };
            let mut blocks = self
                .document
                .blocks(self.document.revision(), previous..previous + 1)?;
            let Some(previous) = blocks.next() else {
                return Ok(None);
            };
            let remains = &previous.id != id;
            node.loaded_rows = node.loaded_rows.saturating_sub(child.text.row_count());
            node.loaded_bytes = node.loaded_bytes.saturating_sub(child.text.byte_count());
            (
                Some(BlockAnchor {
                    block: previous.id.clone(),
                    position: TextPosition {
                        row: previous.text.row_count(),
                        column: 0,
                    },
                }),
                remains,
            )
        } else {
            let Some(remains) = source_remains else {
                return Ok(None);
            };
            if !self.is_entry_tail(owner, id)
                || heading.metadata.section.iter().any(|section| section.open)
            {
                return Ok(None);
            }
            (None, remains)
        };
        if source_remains.is_some_and(|source| source != remains) {
            return Ok(None);
        }
        if !remains && heading.text.row_count() > 1 {
            return Ok(None);
        }
        if remains {
            let node_id = &node.id;
            if let Some(last) = last
                && let Some(fold) = heading
                    .metadata
                    .fold
                    .iter_mut()
                    .find(|fold| &fold.id == node_id)
            {
                fold.end = last;
            }
            if let Some(section) = heading
                .metadata
                .section
                .iter_mut()
                .find(|section| &section.id == node_id)
            {
                section.revision = self.document.revision().0 + 1;
            }
        } else {
            heading.metadata.fold.retain(|fold| fold.id != node.id);
            heading
                .metadata
                .section
                .retain(|section| section.id != node.id);
            if let Some(marker) = heading
                .metadata
                .layout
                .as_mut()
                .and_then(|layout| layout.marker.as_mut())
            {
                marker.text = "●".into();
            }
            forge_transcript::transcript::TranscriptRenderer::resolve_marker(&mut heading)?;
        }
        Ok(Some(heading))
    }

    fn promote_activity_message(
        &mut self,
        owner: &str,
        heading: BufferBlock,
        response: BufferBlock,
    ) -> Result<Option<BufferPatch>> {
        use forge_buffer::sequence::SequenceEdit;

        let owner_index = self
            .entry_position(owner)
            .context("promoted message owner is missing")?;
        let range = self.entry_range(owner_index)?;
        let heading_index = self
            .document
            .block_index(&heading.id)
            .context("promoted activity heading is missing")?;
        ensure!(
            range.contains(&heading_index),
            "promoted message has a foreign activity heading"
        );
        let old = self.document.block_index(&response.id);
        ensure!(
            old.is_none_or(|index| index + 1 == range.end && index > heading_index),
            "promoted message is not the activity tail"
        );
        let replacement = old.unwrap_or(range.end)..range.end;
        let patch = self.document.edit_many(vec![
            SequenceEdit {
                range: heading_index..heading_index + 1,
                block: vec![heading],
            },
            SequenceEdit {
                range: replacement,
                block: vec![response],
            },
        ])?;
        self.entry[owner_index].blocks += usize::from(old.is_none());
        Ok(patch)
    }

    /// Extend only the selected enclosing folds when appending a sibling branch.
    fn append_fold_child(
        &mut self,
        owner: &str,
        anchor: &BlockId,
        parent: &[BlockId],
        block: Vec<BufferBlock>,
    ) -> Result<Option<BufferPatch>> {
        use forge_buffer::block::{BlockAnchor, TextPosition};
        use forge_buffer::sequence::SequenceEdit;

        let entry_index = self
            .entry_position(owner)
            .context("fold child owner is missing")?;
        let entry = self.entry_range(entry_index)?;
        let anchor_index = self
            .document
            .block_index(anchor)
            .context("fold child anchor is missing")?;
        ensure!(
            entry.contains(&anchor_index),
            "fold child anchor differs from its owner"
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
                "fold child parent differs from its owner"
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
        owner: &str,
        anchor: &BlockId,
        parent: &[BlockId],
        block: Vec<BufferBlock>,
    ) -> Result<Option<BufferPatch>> {
        use forge_buffer::block::{BlockAnchor, TextPosition};
        use forge_buffer::sequence::SequenceEdit;

        let owner = self
            .entry_position(owner)
            .context("fold leaf owner is missing")?;
        let entry = self.entry_range(owner)?;
        let position = self
            .document
            .block_index(anchor)
            .context("fold leaf anchor is missing")?;
        ensure!(
            entry.contains(&position) && block.first().is_some_and(|first| first.id == *anchor),
            "fold leaf anchor differs from its owner"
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
                "fold leaf ancestor differs from its owner"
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
        self.entry[owner].blocks += count - 1;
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
