use std::borrow::Borrow;
use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use crate::error::{Context, Result, ensure};
use forge_buffer::block::BufferBlock;
use forge_buffer::identity::{BlockId, DocumentId, FoldId, ViewId};
use forge_buffer::node::{NodeKind, NodeLifecycle};
use forge_buffer::patch::BufferPatch;
use forge_buffer::width::WidthProfile;

use super::entry_document::{
    ActivityActivation, EntryDocument, EntryOrderChange, FoldChildAppend, FoldLeafReplacement,
    SourceChanges, TranscriptChange, TranscriptEntry, TranscriptSource,
};

mod render;
pub use render::{preview, preview_with_intent, saved_detail};
use render::{PageQuota, render_blocks, render_entry};

/// Default byte budget for a section's first page.
pub const PAGE_BYTES: usize = 64 * 1024;

/// One fold expansion or request for its next page.
pub struct SectionRequest<'request> {
    pub view: ViewId,
    pub sequence: u64,
    pub id: &'request str,
    pub expanded: bool,
    pub more: bool,
    pub page: Option<(usize, WidthProfile)>,
}

/// Track folds, page limits and the blocks currently shown in the editor.
pub struct VisibleSections {
    pub document: EntryDocument,
    view: HashMap<ViewId, u64>,
    pub nodes: crate::nodes::NodeMap,
    complete: HashSet<BlockId>,
    entry_by_section: HashMap<String, String>,
    file_sections: HashSet<String>,
    quota: HashMap<String, PageQuota>,
    entry_sections: HashMap<String, HashSet<String>>,
    pending: HashSet<String>,
}

impl VisibleSections {
    /// Render the first visible snapshot and register the source nodes.
    pub fn new(source: &mut EntryDocument, id: DocumentId) -> Result<Self> {
        let mut entry_by_section = HashMap::new();
        let mut file_sections = HashSet::new();
        let mut entry_sections = HashMap::new();
        let mut entry = Vec::new();
        let mut nodes = crate::nodes::NodeMap::default();
        let mut complete = HashSet::new();
        for identity in source.entry_ids() {
            let original = source.source_entry(identity)?;
            entry_sections.insert(
                identity.to_owned(),
                index_sections(&original, &mut entry_by_section, &mut file_sections),
            );
            for block in &original.block {
                nodes.register(block)?;
            }
            let mut rendered = render_entry(
                &original,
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
                nodes.apply_choice(block);
            }
            entry.push(rendered);
        }
        let sections = Self {
            document: EntryDocument::visible(id, entry)?,
            view: HashMap::new(),
            nodes,
            complete,
            entry_by_section,
            file_sections,
            quota: HashMap::new(),
            entry_sections,
            pending: HashSet::new(),
        };
        source.changes_mut().clear();
        Ok(sections)
    }

    /// Refresh the loaded diff branches that changed.
    pub fn replace_diff_branches(
        &mut self,
        source: &mut EntryDocument,
        changes: Vec<super::entry_document::DiffSubtreeChange>,
    ) -> Result<()> {
        for change in changes {
            if source.changes().dirty.contains(&change.entry_id) {
                continue;
            }
            if self.nodes.anchor(&change.heading.0).is_none() {
                source.changes_mut().dirty.insert(change.entry_id);
                continue;
            }
            let branch = Self::subtree(&self.nodes, source, &change.heading.0)?;
            for block in &branch.block {
                self.nodes.register(block)?;
            }
            let sections = index_sections(&branch, &mut self.entry_by_section, &mut self.file_sections);
            let retained = self.entry_sections.entry(change.entry_id.clone()).or_default();
            for id in change.retired_sections {
                if !sections.contains(&id) && self.entry_by_section.get(&id) == Some(&change.entry_id) {
                    retained.remove(&id);
                    self.entry_by_section.remove(&id);
                    self.file_sections.remove(&id);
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

    /// Apply pending source changes and return patches in document revision order.
    pub fn refresh(&mut self, source: &mut EntryDocument) -> Result<Vec<BufferPatch>> {
        let mut changes = std::mem::take(source.changes_mut());
        let patches = self.apply_changes(source, &mut changes);
        if patches.is_ok() {
            changes.clear();
        }
        *source.changes_mut() = changes;
        patches
    }


    /// Drop expansion choices when the source entry is deleted.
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

    pub fn close(&mut self, source: &mut EntryDocument, view: &ViewId) {
        self.view.remove(view);
        if self.view.is_empty() {
            for id in self.nodes.choice.keys() {
                if let Some(entry_id) = self.entry_by_section.get(id) {
                    source.changes_mut().dirty.insert(entry_id.clone());
                }
            }
            self.nodes.choice.clear();
            self.nodes.intent_sequence.clear();
            self.quota.clear();
        }
    }

    /// Read a fold choice retained across parent closure and scope switches.
    pub fn expansion(&self, id: &str) -> Option<bool> {
        self.nodes.choice.get(id).copied()
    }

    pub fn entry_for_node(&self, node: &str) -> Option<&str> {
        self.entry_by_section.get(node).map(String::as_str)
    }

    pub fn expanded_folds(&self, entry: &str) -> HashSet<FoldId> {
        self.entry_sections
            .get(entry)
            .into_iter()
            .flatten()
            .filter(|node| self.expansion(node) == Some(true))
            .map(|node| FoldId(node.clone()))
            .collect()
    }

    pub fn keep_expansions(&mut self, folds: &HashSet<FoldId>) {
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
        source: &mut EntryDocument,
        request: SectionRequest<'_>,
    ) -> Result<()> {
        self.set_after_source_page(source, request, false)
    }

    /// Apply the view intent after a demand source potentially advanced its byte cursor.
    pub fn set_after_source_page(
        &mut self,
        source: &mut EntryDocument,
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
        self.entry_by_section
            .get(id)
            .context("section is no longer available")?;
        let paged = self.file_sections.contains(id) || self.nodes.kind(id) == Some(NodeKind::Tool);
        let affected = self.nodes.enclosing_file(id).to_owned();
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
        let loaded_rows = match (&loaded, &page) {
            (Some(loaded), Some((_, width))) if paged && resized => {
                wrapped_section_rows(&loaded.block, id, width)?
            }
            _ => 0,
        };
        let previous_intent = self.nodes.choice.get(id).copied();
        let previous_quota = self.quota.get(id).cloned();
        if !more {
            self.nodes.choice.insert(id.into(), expanded);
        }
        if !expanded {
            self.quota.remove(id);
        }
        let prepared = (|| -> Result<()> {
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
            let candidate = render_entry(
                &Self::subtree(&self.nodes, source, &affected)?,
                self.document.document.revision().0 + 1,
                &self.nodes.choice,
                &self.quota,
            )?;
            if let Some(loaded) = &loaded {
                let before = page_boundary(&loaded.block, id);
                let after = page_boundary(&candidate.block, id);
                ensure!(
                    source_advanced || after.is_none() || after != before,
                    "section loading made no progress for {id}: previous={before:?}, prepared={after:?}"
                );
            }
            Ok(())
        })();
        if let Err(error) = prepared {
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

    fn apply_changes(
        &mut self,
        source: &EntryDocument,
        changes: &mut SourceChanges,
    ) -> Result<Vec<BufferPatch>> {
        let mut patches = Vec::new();
        self.apply_fold_changes(source, changes, &mut patches)?;
        let appended = self.render_appended_blocks(source, changes)?;
        let (splices, mut blocks) = self.render_body_splices(source, changes)?;
        self.render_changed_blocks(source, changes, &mut blocks)?;
        let dirty = &changes.dirty;
        let rendered = self.render_dirty_entries(source, dirty)?;
        let removals = self.entry_removals(source, &changes.entry_order, &rendered)?;

        patches.extend(self.document.edit_with_patches(appended)?);
        self.apply_body_splices(splices, dirty, &mut patches)?;
        self.apply_changed_blocks(source, dirty, blocks, &mut patches)?;
        for (index, id) in removals {
            if source.entry_position(&id).is_none() {
                self.remove_entry_sections(&id);
            }
            patches.extend(self.remove_entry(index, id)?);
        }
        self.apply_entry_order(source, &changes.entry_order, rendered, &mut patches)?;
        self.refresh_pending_sections(source, dirty, &mut patches)?;
        Ok(patches)
    }

    fn apply_fold_changes(
        &mut self,
        source: &EntryDocument,
        changes: &mut SourceChanges,
        patch: &mut Vec<BufferPatch>,
    ) -> Result<()> {
        for change in std::mem::take(&mut changes.replaced_fold_leaf) {
            if changes.dirty.contains(&change.entry_id) {
                continue;
            }
            if let Some(patches) = self.replace_fold_leaf(source, &change)? {
                patch.extend(patches);
            } else {
                changes.dirty.insert(change.entry_id);
            }
        }
        for change in std::mem::take(&mut changes.activated_activity) {
            if changes.dirty.contains(&change.entry_id) {
                continue;
            }
            if self.document.is_entry_tail(&change.entry_id, &change.anchor) {
                patch.extend(self.activate_activity(source, change)?);
            } else {
                changes.dirty.insert(change.entry_id);
            }
        }
        for change in std::mem::take(&mut changes.appended_fold_child) {
            if changes.dirty.contains(&change.entry_id)
                || change
                    .block
                    .iter()
                    .any(|block| source.entry_for_block(block) != Some(change.entry_id.as_str()))
            {
                continue;
            }
            if let Some(patches) = self.append_fold_child(source, &change)? {
                patch.extend(patches);
            } else {
                changes.dirty.insert(change.entry_id);
            }
        }
        Ok(())
    }

    fn render_appended_blocks(
        &mut self,
        source: &EntryDocument,
        changes: &mut SourceChanges,
    ) -> Result<Vec<TranscriptChange>> {
        let mut appended = Vec::new();
        for (entry_id, id) in std::mem::take(&mut changes.appended) {
            if changes.dirty.contains(&entry_id)
                || source.entry_for_block(&id) != Some(entry_id.as_str())
            {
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
            let sections = self.entry_sections.entry(entry_id.clone()).or_default();
            for fold in &block.metadata.fold {
                self.entry_by_section.insert(fold.id.0.clone(), entry_id.clone());
                sections.insert(fold.id.0.clone());
            }
            let mut rendered =
                crate::message::preview(block, node, self.nodes.choice.get(&node.id.0).copied())?;
            forge_buffer::region::apply_child_folds(&mut rendered, |id| {
                self.nodes.choice.get(id).copied()
            })?;
            if rendered.text == block.text {
                self.complete.insert(id);
            }
            self.nodes.apply_choice(&mut rendered);
            appended.push(TranscriptChange::AppendBlock {
                entry_id,
                block: Box::new(rendered),
            });
        }
        Ok(appended)
    }

    fn render_body_splices(
        &mut self,
        source: &EntryDocument,
        changes: &mut SourceChanges,
    ) -> Result<(Vec<TranscriptChange>, Vec<BufferBlock>)> {
        let mut splices = Vec::new();
        let mut headings = Vec::new();
        let mut replaced_bodies = HashSet::new();
        for change in std::mem::take(&mut changes.body_dirty) {
            let node_id = &change.node.0;
            if changes.dirty.contains(&change.entry_id) {
                // The final entry rebuild replaces the splice but still changes its loaded body.
                if source.entry_for_block(&BlockId(node_id.clone())) == Some(change.entry_id.as_str())
                    && replaced_bodies.insert(node_id.clone())
                {
                    self.nodes.advance(node_id)?;
                }
                continue;
            }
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
            let mut heading = self
                .document
                .document
                .block(&BlockId(node_id.clone()))
                .cloned();
            if let Some(heading) = &mut heading
                && !self.update_splice_heading(heading, &change.removed, &blocks)
            {
                continue;
            }
            for id in &change.removed {
                self.complete.remove(id);
            }
            for id in &change.inserted {
                self.complete.insert(id.clone());
            }
            splices.push(TranscriptChange::ToolBody {
                entry_id: change.entry_id,
                node: change.node,
                anchor: change.anchor,
                removed: change.removed.len(),
                block: blocks,
            });
            if let Some(heading) = heading {
                headings.push(heading);
            }
        }
        Ok((splices, headings))
    }

    fn update_splice_heading(
        &mut self,
        heading: &mut BufferBlock,
        removed: &[BlockId],
        inserted: &[BufferBlock],
    ) -> bool {
        let Some(node) = &mut heading.metadata.node else {
            return true;
        };
        let (removed_bytes, removed_rows) = block_size(
            removed.iter().filter_map(|id| self.document.document.block(id)),
        );
        let (inserted_bytes, inserted_rows) = block_size(inserted.iter());
        let next_bytes = node.loaded_bytes.saturating_sub(removed_bytes) + inserted_bytes;
        let next_rows = node.loaded_rows.saturating_sub(removed_rows) + inserted_rows;
        let quota = self.quota.get(&node.id.0);
        if next_bytes > quota.map_or(PAGE_BYTES, |quota| quota.bytes)
            || next_rows > quota.map_or(48, |quota| quota.rows)
        {
            self.pending.insert(node.id.0.clone());
            return false;
        }
        node.loaded_bytes = next_bytes;
        node.loaded_rows = next_rows;
        self.nodes.apply_choice(heading);
        true
    }

    fn render_changed_blocks(
        &mut self,
        source: &EntryDocument,
        changes: &mut SourceChanges,
        blocks: &mut Vec<BufferBlock>,
    ) -> Result<()> {
        for id in std::mem::take(&mut changes.block_dirty) {
            let Some(entry_id) = source.entry_for_block(&id) else {
                continue;
            };
            if changes.dirty.contains(entry_id) {
                continue;
            }
            let Some(current) = source.document.block(&id) else {
                continue;
            };
            if let Some(block) = self.render_changed_block(current, entry_id, &mut changes.dirty)? {
                blocks.push(block);
            }
        }
        Ok(())
    }

    fn render_changed_block(
        &mut self,
        current: &BufferBlock,
        entry_id: &str,
        dirty: &mut HashSet<String>,
    ) -> Result<Option<BufferBlock>> {
        if let Some(node) = &current.metadata.node
            && matches!(node.kind, NodeKind::Thought | NodeKind::ToolGroup)
            && node.lifecycle == NodeLifecycle::Settled
            && self.nodes.lifecycle(&node.id.0) == Some(NodeLifecycle::Live)
        {
            self.nodes.register(current)?;
            if node.kind == NodeKind::Thought
                && let Some(parent) = &node.parent
            {
                self.pending.insert(parent.0.clone());
                return Ok(None);
            }
        }
        let Some(previous) = self.document.document.block(&current.id) else {
            return Ok(None);
        };
        if let Some(node) = &current.metadata.node
            && node.kind == NodeKind::Message
        {
            if current
                .metadata
                .fold
                .iter()
                .any(|fold| fold.heading_marker && fold.id != node.id)
                || current.metadata.fold.is_empty() != previous.metadata.fold.is_empty()
            {
                dirty.insert(entry_id.to_owned());
                return Ok(None);
            }
            if !current.metadata.fold.is_empty() {
                self.nodes.register(current)?;
                self.pending.insert(node.id.0.clone());
                return Ok(None);
            }
        }
        if !self.complete.contains(&current.id) {
            dirty.insert(entry_id.to_owned());
            return Ok(None);
        }
        if let (Some(node), Some(prior)) = (&current.metadata.node, &previous.metadata.node)
            && node.kind == NodeKind::Tool
            && node.more
            && !prior.more
        {
            self.nodes.register(current)?;
            self.pending.insert(node.id.0.clone());
            return Ok(None);
        }
        let mut block = current.clone();
        block.metadata.fold.clone_from(&previous.metadata.fold);
        block.metadata.section.clone_from(&previous.metadata.section);
        if let (Some(node), Some(prior)) = (&mut block.metadata.node, &previous.metadata.node) {
            node.loaded_rows = prior.loaded_rows;
            node.loaded_bytes = prior.loaded_bytes;
            node.more = prior.more;
        }
        self.nodes.register(&block)?;
        self.nodes.apply_choice(&mut block);
        Ok(Some(block))
    }

    fn render_dirty_entries(
        &mut self,
        source: &EntryDocument,
        dirty: &HashSet<String>,
    ) -> Result<HashMap<String, TranscriptEntry>> {
        let mut rendered = HashMap::new();
        let mut section_entries = HashMap::new();
        let mut file_sections = HashSet::new();
        let mut sections = HashMap::new();
        let mut retired_sections = Vec::new();
        for id in dirty {
            if source.entry_position(id).is_none() {
                continue;
            }
            let original = source.source_entry(id)?;
            for block in &original.block {
                self.nodes.register(block)?;
            }
            sections.insert(
                id.clone(),
                index_sections(&original, &mut section_entries, &mut file_sections),
            );
            rendered.insert(
                id.clone(),
                render_entry(
                    &original,
                    self.document.document.revision().0 + 1,
                    &self.nodes.choice,
                    &self.quota,
                )?,
            );
        }
        for id in dirty {
            if let Some(previous) = self.entry_sections.remove(id) {
                for section in previous {
                    if self.entry_by_section.get(&section) == Some(id) {
                        self.entry_by_section.remove(&section);
                        self.file_sections.remove(&section);
                        retired_sections.push(section);
                    }
                }
            }
        }
        self.entry_by_section.extend(section_entries);
        self.file_sections.extend(file_sections);
        self.entry_sections.extend(sections);
        for section in retired_sections {
            if !self.entry_by_section.contains_key(&section) {
                self.quota.remove(&section);
            }
        }
        for entry in rendered.values_mut() {
            for block in &mut entry.block {
                self.nodes.apply_choice(block);
            }
        }
        Ok(rendered)
    }

    fn entry_removals(
        &self,
        source: &EntryDocument,
        entry_order: &EntryOrderChange,
        rendered: &HashMap<String, TranscriptEntry>,
    ) -> Result<Vec<(usize, String)>> {
        // Remove transferred blocks before inserting them into their destination entry.
        let mut removals: HashSet<_> = match entry_order {
            EntryOrderChange::Edited(entries) => entries.iter().map(String::as_str).collect(),
            EntryOrderChange::Scope => self
                .document
                .entry_ids()
                .filter(|id| source.entry_position(id).is_none())
                .collect(),
        };
        removals.extend(rendered.values().flat_map(|entry| {
            entry.block.iter().filter_map(|block| {
                self.document
                    .entry_for_block(&block.id)
                    .filter(|entry_id| *entry_id != entry.id)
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
                source.entry_position(id).is_none() || rendered.contains_key(id),
                "the entry that lost this section was not updated: {id}"
            );
        }
        Ok(removals)
    }

    fn apply_body_splices(
        &mut self,
        splices: Vec<TranscriptChange>,
        dirty: &HashSet<String>,
        patch: &mut Vec<BufferPatch>,
    ) -> Result<()> {
        for splice in splices {
            if matches!(&splice, TranscriptChange::ToolBody { entry_id, .. } if dirty.contains(entry_id)) {
                continue;
            }
            patch.extend(self.document.edit_with_patches([splice])?);
        }
        Ok(())
    }

    fn apply_changed_blocks(
        &mut self,
        source: &EntryDocument,
        dirty: &HashSet<String>,
        blocks: Vec<BufferBlock>,
        patch: &mut Vec<BufferPatch>,
    ) -> Result<()> {
        for mut block in blocks {
            if source
                .entry_for_block(&block.id)
                .is_some_and(|entry_id| !dirty.contains(entry_id))
            {
                if let Some(current) = self.document.document.block(&block.id) {
                    block.metadata.fold.clone_from(&current.metadata.fold);
                }
                if let Some(update) = self.document.replace_block(block)? {
                    patch.push(update);
                }
            }
        }
        Ok(())
    }

    fn remove_entry_sections(&mut self, id: &str) {
        let Some(sections) = self.entry_sections.remove(id) else {
            return;
        };
        for section in sections {
            if self.entry_by_section.get(&section).is_some_and(|entry| entry == id) {
                self.entry_by_section.remove(&section);
                self.file_sections.remove(&section);
                self.quota.remove(&section);
            }
        }
    }

    fn apply_entry_order(
        &mut self,
        source: &EntryDocument,
        order: &EntryOrderChange,
        mut rendered: HashMap<String, TranscriptEntry>,
        patch: &mut Vec<BufferPatch>,
    ) -> Result<()> {
        match order {
            EntryOrderChange::Edited(_) => {
                let mut entries = rendered
                    .into_values()
                    .map(|entry| {
                        let index = source
                            .entry_position(&entry.id)
                            .context("section entry disappeared")?;
                        Ok((index, entry))
                    })
                    .collect::<Result<Vec<_>>>()?;
                entries.sort_unstable_by_key(|(index, _)| *index);
                for (index, entry) in entries {
                    patch.extend(self.update_visible_entry(source, index, entry)?);
                }
            }
            EntryOrderChange::Scope => {
                for (index, id) in source.entry_ids().enumerate() {
                    if let Some(previous) = self.document.entry_position(id)
                        && previous != index
                    {
                        ensure!(
                            rendered.contains_key(id),
                            "moved section source is missing: {id}"
                        );
                        patch.extend(self.remove_entry(previous, id.to_owned())?);
                    }
                    let entry = rendered
                        .remove(id)
                        .context("replacement section source is missing")?;
                    patch.extend(self.update_visible_entry(source, index, entry)?);
                }
            }
        }
        Ok(())
    }

    fn refresh_pending_sections(
        &mut self,
        source: &EntryDocument,
        dirty: &HashSet<String>,
        patch: &mut Vec<BufferPatch>,
    ) -> Result<()> {
        let mut pending = std::mem::take(&mut self.pending)
            .into_iter()
            .filter_map(|id| {
                let anchor = self.nodes.anchor(&id)?;
                let start = source.document.block_index(anchor)?;
                let end = fold_end(source, source.document.block(anchor)?, &id, start);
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
            let mut candidate = render_entry(
                &Self::subtree(&self.nodes, source, &id)?,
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
            let end = fold_end(&self.document, previous, &id, start);
            let removed = end + 1 - start;
            for block in self
                .document
                .document
                .blocks(self.document.document.revision(), start..end + 1)?
            {
                self.complete.remove(&block.id);
            }
            let anchor = anchor.clone();
            self.mark_loaded_blocks(source, &mut candidate.block);
            patch.extend(self.document.edit_with_patches([TranscriptChange::ToolBody {
                entry_id: candidate.id,
                node: FoldId(id),
                anchor,
                removed,
                block: candidate.block,
            }])?);
        }
        Ok(())
    }

    fn remove_entry(&mut self, index: usize, id: String) -> Result<Vec<BufferPatch>> {
        for block in self.document.source_entry(&id)?.block {
            self.complete.remove(&block.id);
        }
        self.document
            .edit_with_patches([TranscriptChange::Remove { index, id }])
    }

    fn update_visible_entry(
        &mut self,
        source: &EntryDocument,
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
        self.document.edit_with_patches([change])
    }

    /// Register and replace a leaf with its new subtree in the loaded view.
    fn replace_fold_leaf(
        &mut self,
        source: &EntryDocument,
        change: &FoldLeafReplacement,
    ) -> Result<Option<Vec<BufferPatch>>> {
        let branch = branch_source(source, &change.entry_id, &change.block)?;
        let Some(previous) = self.document.document.block(&change.anchor) else {
            self.register_branch(&branch)?;
            return Ok(Some(Vec::new()));
        };
        if !self.complete.contains(&change.anchor) {
            return Ok(None);
        }
        // Validate the splice before changing the indexes used by the full-entry fallback.
        let mut block = self.render_branch(&branch)?;
        if !self.branch_fits(&change.parent, previous.text.byte_count(), &block) {
            return Ok(None);
        }
        self.register_branch(&branch)?;
        self.complete.remove(&change.anchor);
        self.mark_loaded_blocks(source, &mut block);
        self.document
            .edit_with_patches([TranscriptChange::ReplaceFoldLeaf {
                entry_id: change.entry_id.clone(),
                anchor: change.anchor.clone(),
                parent: change.parent.clone(),
                block,
            }])
            .map(Some)
    }

    /// Materialize the first child branch at a previously empty activity heading.
    fn activate_activity(
        &mut self,
        source: &EntryDocument,
        change: ActivityActivation,
    ) -> Result<Vec<BufferPatch>> {
        let branch = branch_source(source, &change.entry_id, &change.block)?;
        // Registration can clear the expansion of a node that just settled.
        self.register_branch(&branch)?;
        let mut block = self.render_branch(&branch)?;
        self.complete.remove(&change.anchor);
        self.mark_loaded_blocks(source, &mut block);
        self.document
            .edit_with_patches([TranscriptChange::ActivateActivity {
                entry_id: change.entry_id,
                anchor: change.anchor,
                block,
            }])
    }

    fn append_fold_child(
        &mut self,
        source: &EntryDocument,
        change: &FoldChildAppend,
    ) -> Result<Option<Vec<BufferPatch>>> {
        let branch = branch_source(source, &change.entry_id, &change.block)?;
        let parent_id = change
            .parent
            .first()
            .context("appended fold child has no parent")?;
        let Some(parent) = self
            .document
            .document
            .block(parent_id)
            .filter(|block| block.metadata.section.iter().any(|section| section.open))
        else {
            self.register_branch(&branch)?;
            return Ok(Some(Vec::new()));
        };
        let Some(fold) = parent.metadata.fold.first() else {
            return Ok(None);
        };
        let mut block = self.render_branch(&branch)?;
        if !self.branch_fits(&change.parent, 0, &block) {
            return Ok(None);
        }
        let anchor = fold.end.block.clone();
        self.register_branch(&branch)?;
        self.mark_loaded_blocks(source, &mut block);
        self.document
            .edit_with_patches([TranscriptChange::AppendFoldChild {
                entry_id: change.entry_id.clone(),
                anchor,
                parent: change.parent.clone(),
                block,
            }])
            .map(Some)
    }

    fn render_branch(&self, branch: &TranscriptSource<'_>) -> Result<Vec<BufferBlock>> {
        render_blocks(
            &branch.block,
            self.document.document.revision().0 + 1,
            &self.nodes.choice,
            &self.quota,
        )
    }

    fn branch_fits(&self, parents: &[BlockId], removed: usize, blocks: &[BufferBlock]) -> bool {
        let bytes = blocks.iter().map(|block| block.text.byte_count()).sum();
        parents.iter().all(|id| {
            let Some(node) = self
                .document
                .document
                .block(id)
                .and_then(|block| block.metadata.node.as_ref())
            else {
                return false;
            };
            let maximum = self
                .quota
                .get(&node.id.0)
                .map_or(PAGE_BYTES, |quota| quota.bytes);
            !node.more && node.loaded_bytes.saturating_sub(removed).saturating_add(bytes) <= maximum
        })
    }

    fn register_branch(&mut self, branch: &TranscriptSource<'_>) -> Result<()> {
        for block in &branch.block {
            self.nodes.register(block)?;
        }
        let sections = index_sections(branch, &mut self.entry_by_section, &mut self.file_sections);
        self.entry_sections.entry(branch.id.to_owned()).or_default().extend(sections);
        Ok(())
    }

    fn mark_loaded_blocks(&mut self, source: &EntryDocument, blocks: &mut [BufferBlock]) {
        for block in blocks {
            if source
                .document
                .block(&block.id)
                .is_some_and(|original| original.text == block.text)
            {
                self.complete.insert(block.id.clone());
            }
            self.nodes.apply_choice(block);
        }
    }

    fn subtree<'source>(
        nodes: &crate::nodes::NodeMap,
        document: &'source EntryDocument,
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
        let end = fold_end(document, block, id, start);
        Ok(TranscriptSource {
            id: document
                .entry_for_block(anchor)
                .context("node entry_id disappeared")?,
            block: document
                .document
                .blocks(document.document.revision(), start..end + 1)?
                .collect(),
        })
    }
}

fn fold_end(document: &EntryDocument, heading: &BufferBlock, id: &str, start: usize) -> usize {
    heading
        .metadata
        .fold
        .iter()
        .find(|fold| fold.id.0 == id)
        .and_then(|fold| document.document.block_index(&fold.end.block))
        .unwrap_or(start)
}

fn block_size<'a>(blocks: impl Iterator<Item = &'a BufferBlock>) -> (usize, usize) {
    blocks.fold((0, 0), |(bytes, rows), block| {
        (bytes + block.text.byte_count(), rows + block.text.row_count())
    })
}

fn wrapped_section_rows(blocks: &[&BufferBlock], id: &str, width: &WidthProfile) -> Result<usize> {
    let Some((start, fold)) = blocks.iter().enumerate().find_map(|(index, block)| {
        block
            .metadata
            .fold
            .iter()
            .find(|fold| fold.id.0 == id)
            .map(|fold| (index, fold))
    }) else {
        return Ok(0);
    };
    let end = blocks.iter().position(|block| block.id == fold.end.block).unwrap_or(start);
    let mut rows = 0;
    for block in &blocks[start + 1..end.saturating_add(1).max(start + 1)] {
        if !block.id.0.ends_with(":deferred-body") {
            for row in block.text.rows() {
                rows += width.cells(row, 0)?.div_ceil(width.columns).max(1);
            }
        }
    }
    Ok(rows)
}

fn branch_source<'source>(
    source: &'source EntryDocument,
    entry_id: &'source str,
    ids: &[BlockId],
) -> Result<TranscriptSource<'source>> {
    let block = ids
        .iter()
        .map(|id| {
            source
                .document
                .block(id)
                .context("fold branch source is missing")
        })
        .collect::<Result<_>>()?;
    Ok(TranscriptSource { id: entry_id, block })
}

fn page_boundary<'a>(
    blocks: &'a [impl Borrow<BufferBlock>],
    id: &str,
) -> Option<(&'a BlockId, usize)> {
    let blocks = blocks.iter().map(Borrow::<BufferBlock>::borrow);
    let boundary = blocks.clone().position(|block| {
        block
            .metadata
            .section
            .iter()
            .any(|section| section.id.0 == id && section.more)
    })?;
    blocks
        .take(boundary)
        .rev()
        .find(|block| {
            block.text.row_count() > 0
                && block
                    .metadata
                    .content_node
                    .as_ref()
                    .is_none_or(|parent| block.id.0.strip_suffix(":end") != Some(parent.0.as_str()))
        })
        .map(|block| (&block.id, block.text.byte_count()))
}

fn index_sections(
    entry: &TranscriptSource<'_>,
    entry_by_section: &mut HashMap<String, String>,
    file_sections: &mut HashSet<String>,
) -> HashSet<String> {
    let mut sections = HashSet::new();
    for block in &entry.block {
        if let Some(node) = &block.metadata.node
            && !matches!(
                node.kind,
                NodeKind::Message | NodeKind::Thought
            )
            && !block.metadata.fold.iter().any(|fold| fold.id == node.id)
        {
            entry_by_section.insert(node.id.0.clone(), entry.id.to_owned());
            sections.insert(node.id.0.clone());
        }
        for fold in &block.metadata.fold {
            entry_by_section.insert(fold.id.0.clone(), entry.id.to_owned());
            sections.insert(fold.id.0.clone());
            if fold.expand_children {
                file_sections.insert(fold.id.0.clone());
            }
        }
    }
    sections
}
