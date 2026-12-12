use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use anyhow::{Context, Result, ensure};
use forge_buffer::block::{BlockAnchor, BlockMetadata, BufferBlock, DeferredSection, TextPosition};
use forge_buffer::identity::{BlockId, DocumentId, FoldId, ViewId};
use forge_buffer::patch::BufferPatch;
use forge_buffer::text::BufferText;
use forge_buffer::width::WidthProfile;

use super::document::{
    ActivityActivation, ActivityPromotion, ChecklistChange, EntryOrderChange, FoldChildAppend,
    FoldLeafReplacement, TranscriptChange, TranscriptDocument, TranscriptEntry, TranscriptSource,
};

pub(crate) const PAGE_BYTES: usize = 64 * 1024;

#[derive(Clone, Copy)]
struct PageQuota<Width = Arc<WidthProfile>> {
    bytes: usize,
    rows: usize,
    width: Option<Width>,
}

pub(super) struct SectionRequest<'request> {
    pub view: ViewId,
    pub sequence: u64,
    pub id: &'request str,
    pub expanded: bool,
    pub more: bool,
    pub page: Option<(usize, WidthProfile)>,
}

#[derive(Clone, Copy)]
struct SectionSource<'source> {
    blocks: &'source [&'source BufferBlock],
    revision: u64,
    intent: &'source HashMap<String, bool>,
    quota: &'source HashMap<String, PageQuota>,
    position: &'source HashMap<&'source BlockId, usize>,
}

impl<Width> PageQuota<Width> {
    fn bytes(bytes: usize) -> Self {
        Self {
            bytes,
            rows: usize::MAX,
            width: None,
        }
    }
}

impl PageQuota {
    fn budget(&self) -> PageQuota<&WidthProfile> {
        PageQuota {
            bytes: self.bytes,
            rows: self.rows,
            width: self.width.as_deref(),
        }
    }
}

impl PageQuota<&WidthProfile> {
    fn consume(&mut self, blocks: &[BufferBlock]) -> Result<()> {
        for block in blocks {
            self.bytes = self.bytes.saturating_sub(block.text.byte_count());
            if let Some(width) = &self.width {
                for row in block.text.rows() {
                    let cells = width.cells(row, 0)?;
                    self.rows = self
                        .rows
                        .saturating_sub(cells.div_ceil(width.columns).max(1));
                }
            } else {
                self.rows = self.rows.saturating_sub(block.text.row_count());
            }
        }
        Ok(())
    }

    fn exhausted(&self) -> bool {
        self.bytes == 0 || self.rows == 0
    }
}

/// Owns the loaded projection independently of the complete Rust transcript.
pub(super) struct SectionProjection {
    pub document: TranscriptDocument,
    view: HashMap<ViewId, u64>,
    pub(super) nodes: super::nodes::NodeMap,
    complete: HashSet<BlockId>,
    owner: HashMap<String, String>,
    file: HashMap<String, Vec<String>>,
    quota: HashMap<String, PageQuota>,
    entry_sections: HashMap<String, HashSet<String>>,
    pending: HashSet<String>,
}

struct ToolBodyChange {
    owner: String,
    node: forge_buffer::identity::FoldId,
    anchor: BlockId,
    removed: usize,
    block: Vec<BufferBlock>,
}

impl SectionProjection {
    pub fn new(source: &mut TranscriptDocument, id: DocumentId) -> Result<Self> {
        let mut owner = HashMap::new();
        let mut file = HashMap::new();
        let mut entry_sections = HashMap::new();
        let mut entry = Vec::new();
        let mut nodes = super::nodes::NodeMap::default();
        let mut complete = HashSet::new();
        for identity in source.entry_ids() {
            let original = source.source_entry(identity)?;
            entry_sections.insert(identity.to_owned(), index(&original, &mut owner, &mut file));
            for block in &original.block {
                nodes.register(block)?;
            }
            let mut rendered = project(
                original,
                source.document.revision().0,
                &HashMap::new(),
                &HashMap::new(),
            )?;
            for block in &mut rendered.block {
                if source
                    .document
                    .block(&block.id)
                    .is_some_and(|source| source.text == block.text)
                {
                    complete.insert(block.id.clone());
                }
                nodes.project(block);
            }
            entry.push(rendered);
        }
        let projection = Self {
            document: TranscriptDocument::initialize(id, "loaded-transcript".into(), 0, entry)?,
            view: HashMap::new(),
            nodes,
            complete,
            owner,
            file,
            quota: HashMap::new(),
            entry_sections,
            pending: HashSet::new(),
        };
        source.dirty.clear();
        source.block_dirty.clear();
        source.appended.clear();
        source.appended_fold_child.clear();
        source.activated_activity.clear();
        source.promoted_activity.clear();
        source.checklist_dirty.clear();
        source.replaced_fold_leaf.clear();
        source.body_dirty.clear();
        source.clear_entry_order();
        Ok(projection)
    }

    /// Register only the canonical diff branches whose materialized bodies changed.
    pub(super) fn replace_diff_branches(
        &mut self,
        source: &mut TranscriptDocument,
        changes: Vec<super::document::DiffSubtreeChange>,
    ) -> Result<()> {
        for change in changes {
            if source.dirty.contains(&change.owner) {
                continue;
            }
            if self.nodes.anchor(&change.heading.0).is_none() {
                source.dirty.insert(change.owner);
                continue;
            }
            let branch = Self::subtree(&self.nodes, source, &change.heading.0)?;
            for block in &branch.block {
                self.nodes.register(block)?;
            }
            let sections = index(&branch, &mut self.owner, &mut self.file);
            let retained = self.entry_sections.entry(change.owner.clone()).or_default();
            for id in change.retired_sections {
                if !sections.contains(&id) && self.owner.get(&id) == Some(&change.owner) {
                    retained.remove(&id);
                    self.owner.remove(&id);
                    self.file.remove(&id);
                    self.quota.remove(&id);
                    self.pending.remove(&id);
                    self.nodes.retire(&id);
                }
            }
            retained.extend(sections);
            for id in change.removed {
                self.complete.remove(&id);
            }
            self.pending.insert(change.heading.0);
        }
        Ok(())
    }

    pub fn refresh(&mut self, source: &mut TranscriptDocument) -> Result<Vec<BufferPatch>> {
        let mut patch = Vec::new();
        for change in std::mem::take(&mut source.promoted_activity) {
            if source.dirty.contains(&change.owner) {
                continue;
            }
            if let Some(patches) = self.promote_activity_message(source, &change)? {
                patch.extend(patches);
            } else {
                source.dirty.insert(change.owner);
            }
        }
        for change in std::mem::take(&mut source.replaced_fold_leaf) {
            if !source.dirty.contains(&change.owner) {
                if let Some(patches) = self.replace_fold_leaf(source, &change)? {
                    patch.extend(patches);
                } else {
                    source.dirty.insert(change.owner);
                }
            }
        }
        for change in std::mem::take(&mut source.checklist_dirty) {
            if source.dirty.contains(&change.owner) {
                continue;
            }
            if let Some(patches) = self.update_checklist(source, &change)? {
                patch.extend(patches);
            } else {
                source.dirty.insert(change.owner);
            }
        }
        for change in std::mem::take(&mut source.activated_activity) {
            if source.dirty.contains(&change.owner) {
                continue;
            }
            if self.document.is_entry_tail(&change.owner, &change.anchor) {
                patch.extend(self.activate_activity(source, change)?);
            } else {
                source.dirty.insert(change.owner);
            }
        }
        for change in std::mem::take(&mut source.appended_fold_child) {
            if source.dirty.contains(&change.owner)
                || change
                    .block
                    .iter()
                    .any(|block| source.block_owner(block) != Some(change.owner.as_str()))
            {
                continue;
            }
            if let Some(patches) = self.append_fold_child(source, &change)? {
                patch.extend(patches);
            } else {
                source.dirty.insert(change.owner);
            }
        }
        let mut appended = Vec::new();
        for (owner, id) in std::mem::take(&mut source.appended) {
            if source.dirty.contains(&owner) || source.block_owner(&id) != Some(owner.as_str()) {
                continue;
            }
            let block = source
                .document
                .block(&id)
                .context("appended block is missing")?;
            let node = block
                .metadata
                .node
                .as_ref()
                .context("appended response has no node")?;
            self.nodes.register(block)?;
            let sections = self.entry_sections.entry(owner.clone()).or_default();
            for fold in &block.metadata.fold {
                self.owner.insert(fold.id.0.clone(), owner.clone());
                sections.insert(fold.id.0.clone());
            }
            let mut rendered =
                super::message::project(block, node, self.nodes.choice.get(&node.id.0).copied())?;
            forge_buffer::region::project_children(&mut rendered, |id| self.nodes.choice.get(id).copied())?;
            if rendered.text == block.text {
                self.complete.insert(id);
            }
            self.nodes.project(&mut rendered);
            appended.push(TranscriptChange::AppendBlock {
                owner,
                block: Box::new(rendered),
            });
        }
        let mut splices = Vec::new();
        let mut node_updates = Vec::new();
        let mut replaced_bodies = HashSet::new();
        for change in std::mem::take(&mut source.body_dirty) {
            let node_id = &change.node.0;
            if source.dirty.contains(&change.owner) {
                // The final entry rebuild replaces the splice but still changes its loaded body.
                if source.block_owner(&BlockId(node_id.clone())) == Some(change.owner.as_str())
                    && replaced_bodies.insert(node_id.clone())
                {
                    self.nodes.advance(node_id)?;
                }
                continue;
            }
            let mut heading = self
                .document
                .document
                .block(&BlockId(node_id.clone()))
                .cloned();
            self.nodes.advance(node_id)?;
            if self.document.document.block_index(&change.anchor).is_none() {
                continue;
            }
            if change.removed.iter().any(|id| !self.complete.contains(id)) {
                self.pending.insert(node_id.clone());
                continue;
            }
            let blocks = change
                .inserted
                .iter()
                .map(|id| {
                    source
                        .document
                        .block(id)
                        .cloned()
                        .context("streaming splice source is missing")
                })
                .collect::<Result<Vec<_>>>()?;
            let removed_bytes: usize = change
                .removed
                .iter()
                .filter_map(|id| self.document.document.block(id))
                .map(|block| block.text.byte_count())
                .sum();
            let inserted_bytes: usize = blocks.iter().map(|block| block.text.byte_count()).sum();
            if let Some(heading) = &mut heading
                && let Some(node) = &mut heading.metadata.node
            {
                let next_bytes = node.loaded_bytes.saturating_sub(removed_bytes) + inserted_bytes;
                let maximum = self
                    .quota
                    .get(&node.id.0)
                    .map_or(PAGE_BYTES, |quota| quota.bytes);
                if next_bytes > maximum {
                    self.pending.insert(node.id.0.clone());
                    continue;
                }
                node.loaded_bytes = next_bytes;
                let removed_rows: usize = change
                    .removed
                    .iter()
                    .filter_map(|id| self.document.document.block(id))
                    .map(|block| block.text.row_count())
                    .sum();
                node.loaded_rows = node.loaded_rows.saturating_sub(removed_rows)
                    + blocks
                        .iter()
                        .map(|block| block.text.row_count())
                        .sum::<usize>();
                let maximum_rows = self.quota.get(&node.id.0).map_or(48, |quota| quota.rows);
                if node.loaded_rows > maximum_rows {
                    self.pending.insert(node.id.0.clone());
                    continue;
                }
                self.nodes.project(heading);
            }
            for id in &change.removed {
                self.complete.remove(id);
            }
            for id in &change.inserted {
                self.complete.insert(id.clone());
            }
            splices.push(ToolBodyChange {
                owner: change.owner,
                node: change.node,
                anchor: change.anchor,
                removed: change.removed.len(),
                block: blocks,
            });
            if let Some(heading) = heading {
                node_updates.push(heading);
            }
        }
        let changed_blocks = std::mem::take(&mut source.block_dirty);
        let mut direct = node_updates;
        for id in changed_blocks {
            let Some(owner) = source.block_owner(&id) else {
                continue;
            };
            if source.dirty.contains(owner) {
                continue;
            }
            if let Some(current) = source.document.block(&id)
                && let Some(node) = &current.metadata.node
                && matches!(
                    node.kind,
                    forge_buffer::node::NodeKind::Thought | forge_buffer::node::NodeKind::ToolGroup
                )
                && node.lifecycle == forge_buffer::node::NodeLifecycle::Settled
                && self.nodes.lifecycle(&node.id.0) == Some(forge_buffer::node::NodeLifecycle::Live)
            {
                self.nodes.register(current)?;
                if node.kind == forge_buffer::node::NodeKind::Thought
                    && let Some(parent) = &node.parent
                {
                    self.pending.insert(parent.0.clone());
                    continue;
                }
            }
            let Some(previous) = self.document.document.block(&id) else {
                continue;
            };
            let Some(current) = source.document.block(&id) else {
                continue;
            };
            if let Some(node) = &current.metadata.node
                && node.kind == forge_buffer::node::NodeKind::Message
            {
                if current.metadata.fold.iter().any(|fold| fold.heading_marker && fold.id != node.id)
                    || current.metadata.fold.is_empty() != previous.metadata.fold.is_empty()
                {
                    source.dirty.insert(owner.to_owned());
                    continue;
                }
                if !current.metadata.fold.is_empty() {
                    self.nodes.register(current)?;
                    self.pending.insert(node.id.0.clone());
                    continue;
                }
            }
            if !self.complete.contains(&id) {
                source.dirty.insert(owner.to_owned());
                continue;
            }
            if let (Some(node), Some(prior)) = (&current.metadata.node, &previous.metadata.node)
                && node.kind == forge_buffer::node::NodeKind::Tool
                && node.more
                && !prior.more
            {
                self.nodes.register(current)?;
                self.pending.insert(node.id.0.clone());
                continue;
            }
            let mut block = current.clone();
            block.metadata.fold.clone_from(&previous.metadata.fold);
            block
                .metadata
                .section
                .clone_from(&previous.metadata.section);
            if let (Some(node), Some(prior)) = (&mut block.metadata.node, &previous.metadata.node) {
                node.loaded_rows = prior.loaded_rows;
                node.loaded_bytes = prior.loaded_bytes;
                node.more = prior.more;
            }
            self.nodes.register(&block)?;
            self.nodes.project(&mut block);
            direct.push(block);
        }
        let dirty = source.dirty.clone();
        let mut projected = HashMap::new();
        let mut prepared_owner = HashMap::new();
        let mut prepared_file = HashMap::new();
        let mut prepared_sections = HashMap::new();
        let mut retired_sections = Vec::new();
        for id in &dirty {
            if source.entry_position(id).is_none() {
                continue;
            }
            let original = source.source_entry(id)?;
            for block in &original.block {
                self.nodes.register(block)?;
            }
            prepared_sections.insert(
                id.clone(),
                index(&original, &mut prepared_owner, &mut prepared_file),
            );
            projected.insert(
                id.clone(),
                project(
                    original,
                    self.document.document.revision().0 + 1,
                    &self.nodes.choice,
                    &self.quota,
                )?,
            );
        }
        for id in &dirty {
            if let Some(previous) = self.entry_sections.remove(id) {
                for section in previous {
                    if self.owner.get(&section) == Some(id) {
                        self.owner.remove(&section);
                        self.file.remove(&section);
                        retired_sections.push(section);
                    }
                }
            }
        }
        self.owner.extend(prepared_owner);
        self.file.extend(prepared_file);
        self.entry_sections.extend(prepared_sections);
        for section in retired_sections {
            if !self.owner.contains_key(&section) {
                self.quota.remove(&section);
            }
        }
        for entry in projected.values_mut() {
            for block in &mut entry.block {
                self.nodes.project(block);
            }
        }
        // Address transfer owners before writing a block into its new owner.
        let mut removals: HashSet<_> = match &source.entry_order {
            EntryOrderChange::Edited(owners) => owners.iter().map(String::as_str).collect(),
            EntryOrderChange::Scope => self
                .document
                .entry_ids()
                .filter(|id| source.entry_position(id).is_none())
                .collect(),
        };
        removals.extend(projected.values().flat_map(|entry| {
            entry.block.iter().filter_map(|block| {
                self.document
                    .block_owner(&block.id)
                    .filter(|owner| *owner != entry.id)
            })
        }));
        let mut removals = removals
            .into_iter()
            .filter_map(|id| {
                self.document
                    .entry_position(id)
                    .map(|position| (position, id.to_owned()))
            })
            .collect::<Vec<_>>();
        removals.sort_unstable_by_key(|(position, _)| std::cmp::Reverse(*position));
        for (_, id) in &removals {
            ensure!(
                source.entry_position(id).is_none() || projected.contains_key(id),
                "transferred section owner was not updated: {id}"
            );
        }

        patch.extend(self.document.tool_layout(appended)?);
        for change in splices {
            if !dirty.contains(&change.owner) {
                patch.extend(self.document.tool_layout(vec![TranscriptChange::ToolBody {
                    owner: change.owner,
                    node: change.node,
                    anchor: change.anchor,
                    removed: change.removed,
                    block: change.block,
                }])?);
            }
        }
        for mut block in direct {
            if source
                .block_owner(&block.id)
                .is_some_and(|owner| !dirty.contains(owner))
            {
                if let Some(current) = self.document.document.block(&block.id) {
                    block.metadata.fold.clone_from(&current.metadata.fold);
                }
                if let Some(update) = self.document.append(block)? {
                    patch.push(update);
                }
            }
        }
        for (index, id) in removals {
            if source.entry_position(&id).is_none()
                && let Some(sections) = self.entry_sections.remove(&id)
            {
                for section in sections {
                    if self.owner.get(&section) == Some(&id) {
                        self.owner.remove(&section);
                        self.file.remove(&section);
                        self.quota.remove(&section);
                    }
                }
            }
            patch.extend(self.remove_entry(index, id)?);
        }

        match &source.entry_order {
            EntryOrderChange::Edited(_) => {
                let mut entries = projected
                    .into_values()
                    .map(|entry| {
                        let index = source
                            .entry_position(&entry.id)
                            .context("section owner disappeared")?;
                        Ok((index, entry))
                    })
                    .collect::<Result<Vec<_>>>()?;
                entries.sort_unstable_by_key(|(index, _)| *index);
                for (index, entry) in entries {
                    patch.extend(self.project_entry_at(source, index, entry)?);
                }
            }
            EntryOrderChange::Scope => {
                for (index, id) in source.entry_ids().enumerate() {
                    if let Some(previous) = self.document.entry_position(id)
                        && previous != index
                    {
                        ensure!(
                            projected.contains_key(id),
                            "moved section source is missing: {id}"
                        );
                        patch.extend(self.remove_entry(previous, id.to_owned())?);
                    }
                    let entry = projected
                        .remove(id)
                        .context("replacement section source is missing")?;
                    patch.extend(self.project_entry_at(source, index, entry)?);
                }
            }
        }
        let mut pending = std::mem::take(&mut self.pending)
            .into_iter()
            .filter_map(|id| {
                let anchor = self.nodes.anchor(&id)?;
                let start = source.document.block_index(anchor)?;
                let end = source
                    .document
                    .block(anchor)?
                    .metadata
                    .fold
                    .iter()
                    .find(|fold| fold.id.0 == id)
                    .and_then(|fold| source.document.block_index(&fold.end.block))
                    .unwrap_or(start);
                Some((start, end, id))
            })
            .collect::<Vec<_>>();
        pending.sort_by_key(|(start, end, _)| (*start, std::cmp::Reverse(*end)));
        let mut covered = None;
        for (source_start, source_end, id) in pending {
            if covered.is_some_and(|end| source_start <= end) {
                continue;
            }
            covered = Some(source_end);
            let mut candidate = project(
                Self::subtree(&self.nodes, source, &id)?,
                self.document.document.revision().0 + 1,
                &self.nodes.choice,
                &self.quota,
            )?;
            if dirty.contains(&candidate.id) {
                continue;
            }
            let Some(anchor) = self.nodes.anchor(&id) else {
                continue;
            };
            let Some(previous) = self.document.document.block(anchor) else {
                continue;
            };
            let start = self
                .document
                .document
                .block_index(anchor)
                .context("loaded node anchor disappeared")?;
            let end = previous
                .metadata
                .fold
                .iter()
                .find(|fold| fold.id.0 == id)
                .and_then(|fold| self.document.document.block_index(&fold.end.block))
                .unwrap_or(start);
            let removed = end + 1 - start;
            for block in self
                .document
                .document
                .blocks(self.document.document.revision(), start..end + 1)?
            {
                self.complete.remove(&block.id);
            }
            for block in &mut candidate.block {
                self.nodes.project(block);
                if source
                    .document
                    .block(&block.id)
                    .is_some_and(|original| original.text == block.text)
                {
                    self.complete.insert(block.id.clone());
                }
            }
            patch.extend(self.document.tool_layout(vec![TranscriptChange::ToolBody {
                owner: candidate.id,
                node: forge_buffer::identity::FoldId(id.to_owned()),
                anchor: anchor.clone(),
                removed,
                block: candidate.block,
            }])?);
        }
        for id in dirty {
            source.dirty.remove(&id);
        }
        source.clear_entry_order();
        self.document.dirty.clear();
        self.document.block_dirty.clear();
        self.document.appended.clear();
        self.document.appended_fold_child.clear();
        self.document.activated_activity.clear();
        self.document.promoted_activity.clear();
        self.document.checklist_dirty.clear();
        self.document.replaced_fold_leaf.clear();
        self.document.body_dirty.clear();
        self.document.clear_entry_order();
        Ok(patch)
    }

    fn remove_entry(&mut self, index: usize, id: String) -> Result<Vec<BufferPatch>> {
        for block in self.document.source_entry(&id)?.block {
            self.complete.remove(&block.id);
        }
        self.document
            .tool_layout(vec![TranscriptChange::Remove { index, id }])
    }

    fn project_entry_at(
        &mut self,
        source: &TranscriptDocument,
        index: usize,
        entry: TranscriptEntry,
    ) -> Result<Vec<BufferPatch>> {
        let previous = self.document.entry_position(&entry.id);
        if let Some(previous) = previous {
            ensure!(
                previous == index,
                "loaded section order differs from source"
            );
            for block in self.document.source_entry(&entry.id)?.block {
                self.complete.remove(&block.id);
            }
        }
        for block in &entry.block {
            if source
                .document
                .block(&block.id)
                .is_some_and(|source| source.text == block.text)
            {
                self.complete.insert(block.id.clone());
            }
        }
        let change = if previous.is_some() {
            TranscriptChange::Replace { index, entry }
        } else {
            TranscriptChange::Insert { index, entry }
        };
        self.document.tool_layout(vec![change])
    }

    /// Keep the message identity while projecting it beyond the activity's loaded fold.
    fn promote_activity_message(
        &mut self,
        source: &TranscriptDocument,
        change: &ActivityPromotion,
    ) -> Result<Option<Vec<BufferPatch>>> {
        let canonical_heading = source
            .document
            .block(&change.heading)
            .context("promoted activity source is missing")?;
        let canonical_response = source
            .document
            .block(&change.response)
            .context("promoted response source is missing")?;
        let owner = &change.owner;
        let Some(mut heading) = self.document.activity_heading_before_promotion(
            owner,
            &change.heading,
            &change.response,
            Some(!canonical_heading.metadata.fold.is_empty()),
        )?
        else {
            return Ok(None);
        };
        self.nodes.register(canonical_heading)?;
        self.nodes.register(canonical_response)?;
        self.nodes.project(&mut heading);
        let node = canonical_response
            .metadata
            .node
            .as_ref()
            .context("promoted response has no node")?;
        let mut response = super::message::project(
            canonical_response,
            node,
            self.nodes.choice.get(&node.id.0).copied(),
        )?;
        forge_buffer::region::project_children(&mut response, |id| self.nodes.choice.get(id).copied())?;
        self.nodes.project(&mut response);
        self.complete.remove(&change.response);
        if response.text == canonical_response.text {
            self.complete.insert(change.response.clone());
        }
        let ids = self.entry_sections.entry(owner.clone()).or_default();
        for fold in &canonical_response.metadata.fold {
            self.owner.insert(fold.id.0.clone(), owner.clone());
            ids.insert(fold.id.0.clone());
        }
        if !canonical_response.metadata.fold.iter().any(|fold| fold.id == node.id)
            && self.owner.get(&node.id.0) == Some(owner)
        {
            self.owner.remove(&node.id.0);
            self.quota.remove(&node.id.0);
            self.pending.remove(&node.id.0);
            ids.remove(&node.id.0);
        }
        self.document
            .tool_layout(vec![TranscriptChange::PromoteActivityMessage {
                owner: owner.clone(),
                heading: Box::new(heading),
                response: Box::new(response),
            }])
            .map(Some)
    }

    /// Register and replace a leaf with its new subtree in the loaded view.
    fn replace_fold_leaf(
        &mut self,
        source: &TranscriptDocument,
        change: &FoldLeafReplacement,
    ) -> Result<Option<Vec<BufferPatch>>> {
        let blocks = change
            .block
            .iter()
            .map(|id| {
                source
                    .document
                    .block(id)
                    .context("replacement fold leaf source is missing")
            })
            .collect::<Result<Vec<_>>>()?;
        let branch = TranscriptSource {
            id: &change.owner,
            block: blocks,
        };
        let rendered = if let Some(previous) = self.document.document.block(&change.anchor) {
            if !self.complete.contains(&change.anchor) {
                return Ok(None);
            }
            let rendered = project(
                TranscriptSource {
                    id: branch.id,
                    block: branch.block.clone(),
                },
                self.document.document.revision().0 + 1,
                &self.nodes.choice,
                &self.quota,
            )?;
            let bytes: usize = rendered
                .block
                .iter()
                .map(|block| block.text.byte_count())
                .sum();
            for id in &change.parent {
                let Some(node) = self
                    .document
                    .document
                    .block(id)
                    .and_then(|block| block.metadata.node.as_ref())
                else {
                    return Ok(None);
                };
                let maximum = self
                    .quota
                    .get(&node.id.0)
                    .map_or(PAGE_BYTES, |quota| quota.bytes);
                if node.more
                    || node.loaded_bytes.saturating_sub(previous.text.byte_count()) + bytes
                        > maximum
                {
                    return Ok(None);
                }
            }
            Some(rendered.block)
        } else {
            None
        };
        for block in &branch.block {
            self.nodes.register(block)?;
        }
        let sections = index(&branch, &mut self.owner, &mut self.file);
        self.entry_sections
            .entry(change.owner.clone())
            .or_default()
            .extend(sections);
        let Some(mut block) = rendered else {
            return Ok(Some(Vec::new()));
        };
        self.complete.remove(&change.anchor);
        for block in &mut block {
            if source
                .document
                .block(&block.id)
                .is_some_and(|original| original.text == block.text)
            {
                self.complete.insert(block.id.clone());
            }
            self.nodes.project(block);
        }
        self.document
            .tool_layout(vec![TranscriptChange::ReplaceFoldLeaf {
                owner: change.owner.clone(),
                anchor: change.anchor.clone(),
                parent: change.parent.clone(),
                block,
            }])
            .map(Some)
    }

    /// Refresh one loaded checklist branch and preserve its expansion and page quota.
    fn update_checklist(
        &mut self,
        source: &TranscriptDocument,
        change: &ChecklistChange,
    ) -> Result<Option<Vec<BufferPatch>>> {
        let owner = &change.owner;
        let removed = if change.removed.is_empty() {
            if self.document.entry_position(owner).is_none() {
                return Ok(None);
            }
            0
        } else {
            let Some((count, _)) = self.document.checklist_extent(owner, &change.heading) else {
                return Ok(None);
            };
            count
        };
        let id = &change.heading.0;
        let block = if change.block.is_empty() {
            self.owner.remove(id);
            self.entry_sections
                .entry(owner.clone())
                .or_default()
                .remove(id);
            self.quota.remove(id);
            self.pending.remove(id);
            self.nodes.retire(id);
            Vec::new()
        } else {
            let blocks = change
                .block
                .iter()
                .map(|id| {
                    source
                        .document
                        .block(id)
                        .context("provider checklist source is missing")
                })
                .collect::<Result<Vec<_>>>()?;
            for block in &blocks {
                self.nodes.register(block)?;
            }
            let branch = TranscriptSource {
                id: owner,
                block: blocks,
            };
            self.entry_sections
                .entry(owner.clone())
                .or_default()
                .extend(index(&branch, &mut self.owner, &mut self.file));
            project(
                branch,
                self.document.document.revision().0 + 1,
                &self.nodes.choice,
                &self.quota,
            )?
            .block
        };
        for id in &change.removed {
            self.complete.remove(id);
        }
        let mut block = block;
        for block in &mut block {
            if source
                .document
                .block(&block.id)
                .is_some_and(|original| original.text == block.text)
            {
                self.complete.insert(block.id.clone());
            }
            self.nodes.project(block);
        }
        self.document
            .tool_layout(vec![TranscriptChange::Checklist {
                owner: owner.clone(),
                heading: change.heading.clone(),
                removed,
                block,
            }])
            .map(Some)
    }

    /// Materialize the first child branch at a previously empty activity heading.
    fn activate_activity(
        &mut self,
        source: &TranscriptDocument,
        change: ActivityActivation,
    ) -> Result<Vec<BufferPatch>> {
        let blocks = change
            .block
            .iter()
            .map(|id| {
                source
                    .document
                    .block(id)
                    .context("activated activity source is missing")
            })
            .collect::<Result<Vec<_>>>()?;
        for block in &blocks {
            self.nodes.register(block)?;
        }
        let branch = TranscriptSource {
            id: &change.owner,
            block: blocks,
        };
        self.entry_sections
            .entry(change.owner.clone())
            .or_default()
            .extend(index(&branch, &mut self.owner, &mut self.file));
        let mut rendered = project(
            branch,
            self.document.document.revision().0 + 1,
            &self.nodes.choice,
            &self.quota,
        )?;
        self.complete.remove(&change.anchor);
        for block in &mut rendered.block {
            if source
                .document
                .block(&block.id)
                .is_some_and(|original| original.text == block.text)
            {
                self.complete.insert(block.id.clone());
            }
            self.nodes.project(block);
        }
        self.document
            .tool_layout(vec![TranscriptChange::ActivateActivity {
                owner: change.owner,
                anchor: change.anchor,
                block: rendered.block,
            }])
    }

    fn append_fold_child(
        &mut self,
        source: &TranscriptDocument,
        change: &FoldChildAppend,
    ) -> Result<Option<Vec<BufferPatch>>> {
        let owner = &change.owner;
        let blocks = change
            .block
            .iter()
            .map(|id| {
                source
                    .document
                    .block(id)
                    .context("appended fold child source is missing")
            })
            .collect::<Result<Vec<_>>>()?;
        let branch = TranscriptSource {
            id: owner,
            block: blocks,
        };
        let parent_id = change
            .parent
            .first()
            .context("appended fold child has no parent")?;
        let rendered = if let Some(parent) = self.document.document.block(parent_id)
            && parent.metadata.section.iter().any(|section| section.open)
        {
            let Some(anchor) = parent
                .metadata
                .fold
                .first()
                .map(|fold| fold.end.block.clone())
            else {
                return Ok(None);
            };
            let rendered = project(
                TranscriptSource {
                    id: branch.id,
                    block: branch.block.clone(),
                },
                self.document.document.revision().0 + 1,
                &self.nodes.choice,
                &self.quota,
            )?;
            let bytes: usize = rendered
                .block
                .iter()
                .map(|block| block.text.byte_count())
                .sum();
            for id in &change.parent {
                let Some(node) = self
                    .document
                    .document
                    .block(id)
                    .and_then(|block| block.metadata.node.as_ref())
                else {
                    return Ok(None);
                };
                let maximum = self
                    .quota
                    .get(&node.id.0)
                    .map_or(PAGE_BYTES, |quota| quota.bytes);
                if node.more || node.loaded_bytes.saturating_add(bytes) > maximum {
                    return Ok(None);
                }
            }
            Some((anchor, rendered.block))
        } else {
            None
        };
        for block in &branch.block {
            self.nodes.register(block)?;
        }
        let sections = index(&branch, &mut self.owner, &mut self.file);
        self.entry_sections
            .entry(owner.clone())
            .or_default()
            .extend(sections);
        let Some((anchor, mut block)) = rendered else {
            return Ok(Some(Vec::new()));
        };
        for block in &mut block {
            if source
                .document
                .block(&block.id)
                .is_some_and(|original| original.text == block.text)
            {
                self.complete.insert(block.id.clone());
            }
            self.nodes.project(block);
        }
        self.document
            .tool_layout(vec![TranscriptChange::AppendFoldChild {
                owner: owner.clone(),
                anchor,
                parent: change.parent.clone(),
                block,
            }])
            .map(Some)
    }

    fn subtree<'source>(
        nodes: &super::nodes::NodeMap,
        document: &'source TranscriptDocument,
        id: &str,
    ) -> Result<TranscriptSource<'source>> {
        let anchor = nodes.anchor(id).context("node anchor is unavailable")?;
        let block = document
            .document
            .block(anchor)
            .context("node source disappeared")?;
        let start = document
            .document
            .block_index(anchor)
            .context("node source position disappeared")?;
        let end = block
            .metadata
            .fold
            .iter()
            .find(|fold| fold.id.0 == id)
            .and_then(|fold| document.document.block_index(&fold.end.block))
            .unwrap_or(start);
        Ok(TranscriptSource {
            id: document
                .block_owner(anchor)
                .context("node owner disappeared")?,
            block: document
                .document
                .blocks(document.document.revision(), start..end + 1)?
                .collect(),
        })
    }

    /// Drops intent only when a canonical entry is deleted, not when the scope changes.
    pub fn retire_entry(&mut self, id: &str) {
        if let Some(nodes) = self.entry_sections.get(id) {
            for node in nodes {
                self.nodes.retire(node);
                self.quota.remove(node);
                self.pending.remove(node);
            }
        }
    }

    pub fn register(&mut self, view: ViewId) {
        self.view.entry(view).or_default();
    }

    pub fn close(&mut self, source: &mut TranscriptDocument, view: &ViewId) {
        self.view.remove(view);
        if self.view.is_empty() {
            for id in self.nodes.choice.keys() {
                if let Some(owner) = self.owner.get(id) {
                    source.dirty.insert(owner.clone());
                }
            }
            self.nodes.choice.clear();
            self.nodes.intent_sequence.clear();
            self.quota.clear();
        }
    }

    /// Shared explicit choices survive parent closure and scope switches.
    pub fn expansion(&self, id: &str) -> Option<bool> {
        self.nodes.choice.get(id).copied()
    }

    pub(super) fn entry_owner(&self, node: &str) -> Option<&str> {
        self.owner.get(node).map(String::as_str)
    }

    pub(super) fn expanded_folds(&self, entry: &str) -> HashSet<FoldId> {
        self.entry_sections
            .get(entry)
            .into_iter()
            .flatten()
            .filter(|node| self.expansion(node) == Some(true))
            .map(|node| FoldId(node.clone()))
            .collect()
    }

    pub(super) fn keep_expansions(&mut self, folds: &HashSet<FoldId>) {
        for fold in folds {
            self.nodes.keep_expansion_on_settlement(fold.0.clone());
        }
    }

    /// Rejects retired identities before any source materialization can occur.
    pub fn admit(&self, view: &ViewId, sequence: u64, id: &str, generation: u64) -> Result<bool> {
        let last = self.view.get(view).context("node view is closed")?;
        ensure!(
            sequence <= forge_buffer::MAX_COUNTER,
            "node sequence exhausted"
        );
        if sequence <= *last
            || self
                .nodes
                .intent_sequence
                .get(id)
                .is_some_and(|prior| sequence <= *prior)
        {
            return Ok(false);
        }
        ensure!(
            self.nodes.generation(id) == Some(generation),
            "node belongs to a retired content generation"
        );
        Ok(true)
    }

    pub fn set(
        &mut self,
        source: &mut TranscriptDocument,
        request: SectionRequest<'_>,
    ) -> Result<()> {
        self.set_after_source_page(source, request, false)
    }

    /// Apply the view intent after a demand source potentially advanced its byte cursor.
    pub(super) fn set_after_source_page(
        &mut self,
        source: &mut TranscriptDocument,
        request: SectionRequest<'_>,
        source_advanced: bool,
    ) -> Result<()> {
        let SectionRequest {
            view,
            sequence,
            id,
            expanded,
            more,
            page,
        } = request;
        let last = self.view.get_mut(&view).context("section view is closed")?;
        ensure!(
            sequence <= forge_buffer::MAX_COUNTER,
            "section sequence exhausted"
        );
        if sequence <= *last || (more && (!expanded || self.nodes.choice.get(id) == Some(&false))) {
            return Ok(());
        }
        self.owner
            .get(id)
            .context("section is no longer available")?;
        let children = self.file.get(id);
        let file = children.is_some();
        let paged = file || self.nodes.kind(id) == Some(forge_buffer::node::NodeKind::Tool);
        let affected = self.nodes.file_owner(id).to_owned();
        let loaded = if more {
            Some(Self::subtree(&self.nodes, &self.document, &affected)?)
        } else {
            None
        };
        if let Some(loaded) = &loaded
            && !loaded.block.iter().any(|block| {
                block
                    .metadata
                    .section
                    .iter()
                    .any(|section| section.id.0 == id && section.more)
            })
        {
            *last = sequence;
            return Ok(());
        }
        if let Some((rows, width)) = &page {
            ensure!(
                (1..=8192).contains(rows),
                "section row budget exceeds layout limits"
            );
            width.validate()?;
        }
        let resized = page.as_ref().is_some_and(|(_, width)| {
            self.quota.get(id).and_then(|quota| quota.width.as_deref()) != Some(width)
        });
        let loaded_rows = if more && paged && resized {
            if let Some((_, width)) = &page {
                let loaded = Self::subtree(&self.nodes, &self.document, &affected)?;
                let start = loaded.block.iter().enumerate().find_map(|(index, block)| {
                    block
                        .metadata
                        .fold
                        .iter()
                        .find(|fold| fold.id.0 == id)
                        .map(|fold| (index, &fold.end.block))
                });
                if let Some((start, end_id)) = start {
                    let end = loaded
                        .block
                        .iter()
                        .position(|block| &block.id == end_id)
                        .unwrap_or(start);
                    let mut rows = 0;
                    for block in &loaded.block[start + 1..end.saturating_add(1).max(start + 1)] {
                        if block.id.0.ends_with(":deferred-body") {
                            continue;
                        }
                        for row in block.text.rows() {
                            rows += width.cells(row, 0)?.div_ceil(width.columns).max(1);
                        }
                    }
                    rows
                } else {
                    0
                }
            } else {
                0
            }
        } else {
            0
        };
        let previous_intent = self.nodes.choice.get(id).copied();
        let previous_quota = self.quota.get(id).cloned();
        if !more {
            self.nodes.choice.insert(id.into(), expanded);
        }
        if !expanded {
            self.quota.remove(id);
        }
        let prepared = (|| -> Result<TranscriptEntry> {
            let next_quota = &mut self.quota;
            if expanded {
                let entry = next_quota.entry(id.into());
                let page = (paged
                    && (more || matches!(&entry, std::collections::hash_map::Entry::Vacant(_))))
                .then(|| {
                    let (rows, width) = page.unwrap_or_else(|| (48, WidthProfile::default()));
                    (rows, Arc::new(width))
                });
                let quota = entry.or_insert_with(|| {
                    if let Some((rows, width)) = &page {
                        PageQuota {
                            bytes: PAGE_BYTES,
                            rows: *rows,
                            width: Some(Arc::clone(width)),
                        }
                    } else {
                        PageQuota::bytes(PAGE_BYTES)
                    }
                });
                if more {
                    if let Some((rows, width)) = page.filter(|_| quota.width.is_some()) {
                        quota.rows = quota.rows.max(loaded_rows).saturating_add(rows);
                        quota.width = Some(width);
                    }
                    quota.bytes = quota.bytes.saturating_add(PAGE_BYTES);
                }
            }
            let candidate = project(
                Self::subtree(&self.nodes, source, &affected)?,
                self.document.document.revision().0 + 1,
                &self.nodes.choice,
                &self.quota,
            )?;
            if let Some(loaded) = &loaded {
                let before = page_boundary(&loaded.block, id);
                let after = page_boundary(&candidate.block.iter().collect::<Vec<_>>(), id);
                ensure!(
                    source_advanced || after.is_none() || after != before,
                    "section loading made no progress for {id}: previous={before:?}, prepared={after:?}"
                );
            }
            Ok(candidate)
        })();
        match prepared {
            Ok(_) => {}
            Err(error) => {
                match previous_intent {
                    Some(value) => {
                        self.nodes.choice.insert(id.into(), value);
                    }
                    None => {
                        self.nodes.choice.remove(id);
                    }
                }
                match previous_quota {
                    Some(value) => {
                        self.quota.insert(id.into(), value);
                    }
                    None => {
                        self.quota.remove(id);
                    }
                }
                return Err(error);
            }
        };
        *last = sequence;
        if !expanded {
            for child in self.nodes.descendants(id) {
                self.quota.remove(&child);
            }
        }
        self.nodes.intent_sequence.insert(id.into(), sequence);
        self.pending.insert(affected);
        Ok(())
    }
}

fn page_boundary(blocks: &[&BufferBlock], id: &str) -> Option<(BlockId, usize)> {
    let boundary = blocks.iter().position(|block| {
        block
            .metadata
            .section
            .iter()
            .any(|section| section.id.0 == id && section.more)
    })?;
    blocks[..boundary]
        .iter()
        .rev()
        .find(|block| {
            block.text.row_count() > 0
                && block
                    .metadata
                    .content_node
                    .as_ref()
                    .is_none_or(|owner| block.id.0.strip_suffix(":end") != Some(owner.0.as_str()))
        })
        .map(|block| (block.id.clone(), block.text.byte_count()))
}

fn index(
    entry: &TranscriptSource<'_>,
    owner: &mut HashMap<String, String>,
    file: &mut HashMap<String, Vec<String>>,
) -> HashSet<String> {
    let mut sections = HashSet::new();
    for (start, block) in entry.block.iter().enumerate() {
        if let Some(node) = &block.metadata.node
            && !matches!(
                node.kind,
                forge_buffer::node::NodeKind::Message | forge_buffer::node::NodeKind::Thought
            )
            && !block.metadata.fold.iter().any(|fold| fold.id == node.id)
        {
            owner.insert(node.id.0.clone(), entry.id.to_owned());
            sections.insert(node.id.0.clone());
        }
        for fold in &block.metadata.fold {
            owner.insert(fold.id.0.clone(), entry.id.to_owned());
            sections.insert(fold.id.0.clone());
            if fold.expand_children {
                let end = entry
                    .block
                    .iter()
                    .position(|block| block.id == fold.end.block)
                    .unwrap_or(start);
                file.insert(
                    fold.id.0.clone(),
                    entry.block[start + 1..end.saturating_add(1).max(start + 1)]
                        .iter()
                        .flat_map(|block| block.metadata.fold.iter().map(|fold| fold.id.0.clone()))
                        .collect(),
                );
            }
        }
    }
    sections
}

#[cfg(test)]
pub(crate) fn preview(entry: TranscriptEntry) -> Result<TranscriptEntry> {
    preview_with_intent(entry, &HashMap::new())
}

/// Render a preview using the supplied fold choices.
#[cfg(test)]
pub(crate) fn preview_with_intent(
    entry: TranscriptEntry,
    intent: &HashMap<String, bool>,
) -> Result<TranscriptEntry> {
    project(
        TranscriptSource {
            id: &entry.id,
            block: entry.block.iter().collect(),
        },
        0,
        intent,
        &HashMap::new(),
    )
}

/// Project a saved section whose authored sources have already been paged.
pub(crate) fn saved_detail(
    entry: TranscriptEntry,
    intent: &HashMap<String, bool>,
) -> Result<TranscriptEntry> {
    let quota = intent.keys().map(|id| (id.clone(), PageQuota::bytes(usize::MAX))).collect();
    project(
        TranscriptSource {
            id: &entry.id,
            block: entry.block.iter().collect(),
        },
        0,
        intent,
        &quota,
    )
}

fn project(
    entry: TranscriptSource<'_>,
    revision: u64,
    intent: &HashMap<String, bool>,
    quota: &HashMap<String, PageQuota>,
) -> Result<TranscriptEntry> {
    let position: HashMap<_, _> = entry
        .block
        .iter()
        .enumerate()
        .map(|(index, block)| (&block.id, index))
        .collect();
    let mut output = Vec::new();
    render(
        SectionSource {
            blocks: &entry.block,
            revision,
            intent,
            quota,
            position: &position,
        },
        0,
        entry.block.len(),
        &mut output,
        PageQuota::bytes(usize::MAX),
        false,
        None,
    )?;
    Ok(TranscriptEntry {
        id: entry.id.to_owned(),
        block: output,
    })
}

fn render(
    context: SectionSource<'_>,
    mut cursor: usize,
    end: usize,
    output: &mut Vec<BufferBlock>,
    mut budget: PageQuota<&WidthProfile>,
    within_file: bool,
    parent_file: Option<&str>,
) -> Result<bool> {
    let SectionSource {
        blocks: source,
        revision,
        intent,
        quota,
        position,
    } = context;
    while cursor < end {
        if budget.exhausted() && source[cursor].text.row_count() > 0 {
            return Ok(true);
        }
        let source_block = source[cursor];
        if let Some(node) = &source_block.metadata.node
            && (node.kind == forge_buffer::node::NodeKind::Message
                && (node.more || !source_block.metadata.fold.is_empty())
                || node.kind == forge_buffer::node::NodeKind::Group
                    && source_block.metadata.fold.first().is_some_and(|fold| {
                        fold.heading_start.is_some() && fold.end.block == source_block.id
                    }))
        {
            let id = &node.id.0;
            let mut block = super::message::project(source_block, node, intent.get(id).copied())?;
            forge_buffer::region::project_children(&mut block, |child| intent.get(child).copied())?;
            let more = node.more
                && block
                    .metadata
                    .node
                    .as_ref()
                    .is_some_and(|node| node.display == forge_buffer::node::NodeDisplay::Full);
            let boundary = more
                .then(|| deferred_body(source_block, &node.id, revision))
                .transpose()?;
            if more {
                let published = block
                    .metadata
                    .node
                    .as_mut()
                    .context("message lost its node")?;
                published.loaded_rows = block.text.row_count();
                published.loaded_bytes = block.text.byte_count();
                if let Some(fold) = block
                    .metadata
                    .fold
                    .iter_mut()
                    .find(|fold| fold.id == node.id)
                {
                    let boundary = boundary
                        .as_ref()
                        .expect("deferred message has a visible boundary");
                    fold.end = BlockAnchor {
                        block: boundary.id.clone(),
                        position: TextPosition {
                            row: boundary.text.row_count(),
                            column: 0,
                        },
                    };
                }
            }
            budget.consume(std::slice::from_ref(&block))?;
            output.push(block);
            output.extend(boundary);
            cursor += 1;
            continue;
        }
        let selected = source_block
            .metadata
            .fold
            .iter()
            .filter_map(|fold| {
                position
                    .get(&fold.end.block)
                    .copied()
                    .map(|last| (last + 1, fold))
            })
            .filter(|(last, _)| *last <= end && *last > cursor + 1)
            .max_by_key(|(last, _)| *last);
        if let Some((after, original)) = selected {
            let id = &original.id.0;
            let file = original.expand_children;
            let expanded = intent.get(id).copied().unwrap_or_else(|| {
                parent_file.is_some_and(|file| intent.get(file) == Some(&true)) || !original.closed
            });
            let heading = output.len();
            let mut block = source_block.clone();
            block.metadata.fold.clear();
            output.push(block);
            let mut remaining = budget;
            remaining.consume(&output[heading..])?;
            let child_budget = if within_file {
                remaining
            } else {
                quota.get(id).map(PageQuota::budget).unwrap_or_else(|| {
                    let mut budget = PageQuota::bytes(PAGE_BYTES);
                    if source_block
                        .metadata
                        .node
                        .as_ref()
                        .is_some_and(|node| node.kind == forge_buffer::node::NodeKind::Tool)
                    {
                        budget.rows = 48;
                    }
                    budget
                })
            };
            let more = expanded
                && (render(
                    context,
                    cursor + 1,
                    after,
                    output,
                    child_budget,
                    within_file || file,
                    if file { Some(id.as_str()) } else { parent_file },
                )? || source_block
                    .metadata
                    .node
                    .as_ref()
                    .is_some_and(|node| node.more));
            let boundary = more && !within_file;
            if boundary {
                output.push(deferred_body(source_block, &original.id, revision)?);
            }
            let last = output[heading + 1..].last().unwrap_or(&output[heading]);
            let mut fold = original.clone();
            fold.end = BlockAnchor {
                block: last.id.clone(),
                position: TextPosition {
                    row: last.text.row_count(),
                    column: 0,
                },
            };
            fold.closed = !expanded;
            if !expanded && let Some(suffix) = fold.collapsed_suffix.take() {
                let mut row = output[heading]
                    .text
                    .rows()
                    .map(str::to_owned)
                    .collect::<Vec<_>>();
                row[fold.start.row].push_str(&suffix);
                output[heading].text = BufferText::from_rows(row)?;
            }
            if original.collapsed_suffix.is_some()
                || output[heading + 1..]
                    .iter()
                    .any(|block| block.text.row_count() > 0)
            {
                output[heading].metadata.fold.push(fold);
            }
            let loaded_rows = output[heading + 1..]
                .iter()
                .map(|block| block.text.row_count())
                .sum();
            let loaded_bytes = output[heading + 1..]
                .iter()
                .map(|block| block.text.byte_count())
                .sum();
            if let Some(node) = &mut output[heading].metadata.node {
                node.resolve(intent.get(id).copied());
                if expanded && node.display == forge_buffer::node::NodeDisplay::Heading {
                    node.display = forge_buffer::node::NodeDisplay::Full;
                }
                node.loaded_rows = loaded_rows;
                node.loaded_bytes = loaded_bytes;
                node.more = more;
                node.content_revision = revision;
            }
            output[heading].metadata.section.push(DeferredSection {
                id: original.id.clone(),
                revision,
                open: expanded,
                more: false,
            });
            if !within_file {
                budget.consume(&output[heading..heading + 1])?;
            } else {
                budget.consume(&output[heading..])?;
            }
            cursor = after;
            if more && within_file {
                return Ok(true);
            }
        } else {
            let block = prefix(source_block, &budget)?;
            let truncated = block.text != source_block.text;
            budget.consume(std::slice::from_ref(&block))?;
            output.push(block);
            if truncated {
                return Ok(true);
            }
            cursor += 1;
        }
    }
    Ok(false)
}

fn deferred_body(source: &BufferBlock, id: &FoldId, revision: u64) -> Result<BufferBlock> {
    Ok(BufferBlock {
        id: BlockId(format!("{}:deferred-body", id.0)),
        text: BufferText::from_rows(["  More content available"])?,
        metadata: BlockMetadata {
            transcript_exchange: source.metadata.transcript_exchange.clone(),
            content_node: Some(id.clone()),
            section: vec![DeferredSection {
                id: id.clone(),
                revision,
                open: true,
                more: true,
            }],
            ..Default::default()
        },
    })
}

fn prefix(source: &BufferBlock, budget: &PageQuota<&WidthProfile>) -> Result<BufferBlock> {
    if source.text.row_count() == 0 {
        return Ok(source.clone());
    }
    if budget.width.is_none()
        && source.text.byte_count() <= budget.bytes
        && source.text.row_count() <= budget.rows
    {
        return Ok(source.clone());
    }
    let mut rows = Vec::new();
    let mut remaining = budget.bytes;
    let mut remaining_rows = budget.rows;
    let mut last_column = 0;
    for row in source.text.rows() {
        if remaining == 0 || remaining_rows == 0 {
            break;
        }
        let mut end = row.len().min(remaining.saturating_sub(1));
        while !row.is_char_boundary(end) {
            end -= 1;
        }
        if let Some(width) = &budget.width {
            let cells = width.cells(&row[..end], 0)?;
            remaining_rows = remaining_rows.saturating_sub(cells.div_ceil(width.columns).max(1));
        } else {
            remaining_rows = remaining_rows.saturating_sub(1);
        }
        rows.push(&row[..end]);
        last_column = end;
        remaining = remaining.saturating_sub(end + 1);
        if end != row.len() {
            break;
        }
    }
    if rows.is_empty() {
        rows.push("");
    }
    let complete_row = source.text.row(rows.len() - 1) == rows.last().copied();
    if rows.len() == source.text.row_count() && complete_row {
        return Ok(source.clone());
    }
    let end = if complete_row {
        TextPosition {
            row: rows.len(),
            column: 0,
        }
    } else {
        TextPosition {
            row: rows.len() - 1,
            column: last_column,
        }
    };
    let metadata = &source.metadata;
    Ok(BufferBlock {
        id: source.id.clone(),
        text: BufferText::from_rows(&rows)?,
        metadata: BlockMetadata {
            markdown_segment: metadata
                .markdown_segment
                .iter()
                .filter_map(|item| item.clipped(Some(end)))
                .collect(),
            thought: metadata
                .thought
                .iter()
                .filter(|range| range.end <= end)
                .cloned()
                .collect(),
            prompt_input_id: metadata.prompt_input_id.clone(),
            change_scope: metadata.change_scope.clone(),
            transcript_exchange: metadata.transcript_exchange.clone(),
            diff_question_anchor: metadata.diff_question_anchor.clone(),
            diff_question_file: metadata.diff_question_file.clone(),
            source_anchor: metadata.source_anchor.clone(),
            status: metadata
                .status
                .as_ref()
                .filter(|status| status.row < rows.len())
                .cloned(),
            node: metadata.node.clone(),
            content_node: metadata.content_node.clone(),
            section: metadata.section.clone(),
            collapse: metadata.collapse.clone(),
            layout: metadata.layout.clone(),
            marker_highlight: metadata.marker_highlight.clone(),
            markdown: metadata.markdown,
            target: metadata
                .target
                .iter()
                .filter(|item| item.range.end <= end)
                .cloned()
                .collect(),
            decoration: metadata
                .decoration
                .iter()
                .filter(|item| item.range.end <= end)
                .cloned()
                .collect(),
            visible_decoration: metadata
                .visible_decoration
                .iter()
                .filter(|item| item.range.end <= end)
                .cloned()
                .collect(),
            source_highlight: metadata
                .source_highlight
                .iter()
                .filter(|item| item.range.end <= end)
                .cloned()
                .collect(),
            conceal: metadata
                .conceal
                .iter()
                .filter(|item| item.range.end <= end)
                .cloned()
                .collect(),
            source_overlay: metadata
                .source_overlay
                .iter()
                .filter(|item| item.range.end <= end)
                .cloned()
                .collect(),
            editable_region: metadata
                .editable_region
                .iter()
                .filter(|item| item.range.end <= end)
                .cloned()
                .collect(),
            fold: metadata
                .fold
                .iter()
                .filter(|item| item.end.block == source.id && item.end.position <= end)
                .cloned()
                .collect(),
            gutter: metadata
                .gutter
                .iter()
                .filter(|item| item.position.row < rows.len() && item.position <= end)
                .cloned()
                .collect(),
        },
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_buffer::identity::FoldId;
    use forge_buffer::node::{NodeDisplay, NodeKind, NodeState};

    #[test]
    fn updating_a_message_preview_does_not_reproject_its_siblings() -> Result<()> {
        let reply = BlockId("reply".into());
        let sibling = BlockId("sibling".into());
        let width = WidthProfile::default();
        let reply_block = |text: &str| -> Result<_> {
            let mut block = super::super::transcript::TranscriptRenderer::new(&width)?
                .response(reply.clone(), text)?
                .block;
            block.metadata.node = Some(NodeState::new(
                FoldId(reply.0.clone()),
                NodeKind::Message,
                NodeDisplay::Preview,
            ));
            super::super::message::prepare(&mut block, &width)?;
            Ok(block)
        };
        let mut source = TranscriptDocument::initialize(
            DocumentId("source".into()),
            "session".into(),
            0,
            vec![TranscriptEntry {
                id: "entry".into(),
                block: vec![
                    BufferBlock {
                        id: sibling.clone(),
                        text: BufferText::from_rows(["Source sibling"])?,
                        metadata: Default::default(),
                    },
                    reply_block("first\nsecond\nthird\nfourth")?,
                ],
            }],
        )?;
        let mut view = SectionProjection::new(&mut source, DocumentId("view".into()))?;
        assert!(!view.complete.contains(&reply));
        let mut retained = view
            .document
            .document
            .block(&sibling)
            .context("sibling")?
            .clone();
        retained.text = BufferText::from_rows(["Retained view sibling"])?;
        view.document.document.replace_block(retained)?;

        source.append(reply_block("updated\nsecond\nthird\nfourth")?)?;
        view.refresh(&mut source)?;

        assert_eq!(
            view.document.document.block(&sibling).unwrap().text.row(0),
            Some("Retained view sibling")
        );
        assert_eq!(
            view.document.document.block(&reply).unwrap().text.row(0),
            Some("updated")
        );
        assert!(!view.complete.contains(&reply));
        Ok(())
    }

    #[test]
    fn structural_edits_address_the_inserted_removed_and_transferred_entries() -> Result<()> {
        let mut source = TranscriptDocument::initialize(
            DocumentId("source".into()),
            "session".into(),
            0,
            vec![
                text_entry("stable", &["stable-block"])?,
                text_entry("former", &["former-block", "transferred-block"])?,
                text_entry("deleted", &["deleted-block"])?,
            ],
        )?;
        let mut view = SectionProjection::new(&mut source, DocumentId("view".into()))?;
        let stable_id = BlockId("stable-block".into());
        let mut stable = view
            .document
            .document
            .block(&stable_id)
            .context("stable block is missing")?
            .clone();
        stable.text = BufferText::from_rows(["retained layout"])?;
        view.document.document.replace_block(stable)?;

        source.apply_event(
            "session",
            0,
            1,
            vec![
                TranscriptChange::Replace {
                    index: 1,
                    entry: text_entry("former", &["former-block"])?,
                },
                TranscriptChange::Remove {
                    index: 2,
                    id: "deleted".into(),
                },
                TranscriptChange::Insert {
                    index: 1,
                    entry: text_entry("recipient", &["transferred-block"])?,
                },
                TranscriptChange::Insert {
                    index: 3,
                    entry: text_entry("tail", &["tail-block"])?,
                },
            ],
        )?;
        view.refresh(&mut source)?;

        assert!(
            view.document
                .entry_ids()
                .eq(["stable", "recipient", "former", "tail"])
        );
        let transferred = BlockId("transferred-block".into());
        assert_eq!(view.document.block_owner(&transferred), Some("recipient"));
        assert!(view.complete.contains(&transferred));
        assert!(!view.complete.contains(&BlockId("deleted-block".into())));
        let stable = view
            .document
            .document
            .block(&stable_id)
            .context("stable block is missing")?;
        assert_eq!(stable.text.row(0), Some("retained layout"));
        assert!(view.refresh(&mut source)?.is_empty());
        Ok(())
    }

    #[test]
    fn replacing_a_scope_reorders_indexed_loaded_entries() -> Result<()> {
        let mut source = TranscriptDocument::initialize(
            DocumentId("source".into()),
            "session".into(),
            0,
            vec![
                text_entry("first", &["first-block"])?,
                text_entry("removed", &["removed-block"])?,
                text_entry("second", &["second-block"])?,
            ],
        )?;
        let mut view = SectionProjection::new(&mut source, DocumentId("view".into()))?;

        source.replace_scope(
            vec![
                text_entry("second", &["second-block"])?,
                text_entry("inserted", &["inserted-block"])?,
                text_entry("first", &["first-block"])?,
            ],
            1,
        )?;
        view.refresh(&mut source)?;

        assert!(
            view.document
                .entry_ids()
                .eq(["second", "inserted", "first"])
        );
        assert_eq!(view.document.entry_position("first"), Some(2));
        assert!(!view.complete.contains(&BlockId("removed-block".into())));
        assert!(view.refresh(&mut source)?.is_empty());
        Ok(())
    }

    fn text_entry(id: &str, blocks: &[&str]) -> Result<TranscriptEntry> {
        Ok(TranscriptEntry {
            id: id.to_owned(),
            block: blocks
                .iter()
                .map(|&block| {
                    Ok(BufferBlock {
                        id: BlockId(block.to_owned()),
                        text: BufferText::from_rows([block])?,
                        metadata: Default::default(),
                    })
                })
                .collect::<Result<_>>()?,
        })
    }
}
