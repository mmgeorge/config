//! Publish block and region edits after validating the resulting document.

use std::collections::HashMap;
use std::ops::Range;

use crate::ContractError;
use crate::block::{BufferBlock, TextPosition};
use crate::identity::{BlockId, DocumentId, DocumentRevision};
use crate::patch::{BlockOrderEdit, BufferPatch, BufferSnapshot, MetadataEdit, TextEdit};
use crate::sequence::{BlockSequence, SequenceEdit};
use crate::text::BufferText;

#[derive(Debug, Clone)]
pub struct BufferDocument {
    id: DocumentId,
    revision: DocumentRevision,
    sequence: BlockSequence,
}

impl<'document> IntoIterator for &'document BufferDocument {
    type Item = &'document BufferBlock;
    type IntoIter = crate::sequence::BlockIter<'document>;

    fn into_iter(self) -> Self::IntoIter {
        self.sequence.blocks()
    }
}

pub struct PreparedDocumentEdit<'document> {
    document: &'document mut BufferDocument,
    changes: ValidatedEdits,
    patch: BufferPatch,
}

impl PreparedDocumentEdit<'_> {
    pub fn commit(self) -> BufferPatch {
        self.changes.commit(self.document, self.patch.next);
        self.patch
    }
}

struct ValidatedEdits {
    edits: Vec<SequenceEdit>,
    next_rows: usize,
    next_bytes: usize,
}

impl ValidatedEdits {
    fn commit(self, document: &mut BufferDocument, revision: DocumentRevision) {
        document
            .sequence
            .apply_validated_edits(self.edits, self.next_rows, self.next_bytes);
        document.revision = revision;
    }
}

impl BufferDocument {
    pub fn new(id: DocumentId, block: Vec<BufferBlock>) -> Result<Self, ContractError> {
        id.validate()?;
        Ok(Self {
            id,
            revision: DocumentRevision(0),
            sequence: BlockSequence::new(block)?,
        })
    }

    pub fn snapshot(&self) -> BufferSnapshot {
        BufferSnapshot {
            document: self.id.clone(),
            revision: self.revision,
            block: self.sequence.blocks().cloned().collect(),
        }
    }

    pub fn block_count(&self) -> usize {
        self.sequence.len()
    }

    pub fn revision(&self) -> DocumentRevision {
        self.revision
    }

    pub fn block_index(&self, id: &BlockId) -> Option<usize> {
        self.sequence.index(id)
    }

    pub fn block(&self, id: &BlockId) -> Option<&BufferBlock> {
        let index = self.sequence.index(id)?;
        self.sequence.range(index..index + 1).ok()?.next()
    }

    /// Replaces one stable block and adjusts folds anchored to its previous end.
    pub fn replace_block(
        &mut self,
        block: BufferBlock,
    ) -> Result<Option<BufferPatch>, ContractError> {
        let edits = self.replacement_edits(block)?;
        self.edit_many(edits)
    }

    /// Prepare a stable block replacement and its enclosing fold edits for one transaction.
    pub fn replacement_edits(&self, block: BufferBlock) -> Result<Vec<SequenceEdit>, ContractError> {
        let previous = self
            .block(&block.id)
            .ok_or(ContractError("replacement block is missing"))?;
        let previous_rows = previous.text.row_count();
        let next_rows = block.text.row_count();
        let mut edits = if previous_rows == next_rows {
            Vec::new()
        } else {
            self.rebase_fold_ends(&block.id, |end| {
                if end.row == previous_rows && end.column == 0 {
                    end.row = next_rows;
                }
            })
        };
        let index = self
            .sequence
            .index(&block.id)
            .expect("indexed replacement block");
        edits.push(SequenceEdit {
            range: index..index + 1,
            block: vec![block],
        });
        Ok(edits)
    }

    /// Replaces a materialized subtree and rebases enclosing fold endpoints atomically.
    /// Fold headers outside the replacement keep their identity when the old endpoint disappears.
    pub fn splice(
        &mut self,
        range: Range<usize>,
        block: Vec<BufferBlock>,
    ) -> Result<Option<BufferPatch>, ContractError> {
        let edits = self.splice_edits(range, block)?;
        self.edit_many(edits)
    }

    /// Prepare a subtree splice and its enclosing fold edits against the current sequence.
    pub fn splice_edits(
        &self,
        range: Range<usize>,
        block: Vec<BufferBlock>,
    ) -> Result<Vec<SequenceEdit>, ContractError> {
        let incoming: HashMap<_, _> = block.iter().map(|block| (&block.id, block)).collect();
        let last = block.last().or_else(|| {
            let previous = range.start.checked_sub(1)?;
            self.sequence.range(previous..previous + 1).ok()?.next()
        });
        let mut headers = HashMap::new();
        for (offset, removed) in self.sequence.range(range.clone())?.enumerate() {
            for header in self.sequence.fold_headers_ending_at(&removed.id) {
                let index = self
                    .sequence
                    .index(&header.id)
                    .ok_or(ContractError("fold header is missing"))?;
                if range.contains(&index) {
                    continue;
                }
                let replacement = headers.entry(index).or_insert_with(|| header.clone());
                for fold in &mut replacement.metadata.fold {
                    if fold.end.block != removed.id {
                        continue;
                    }
                    let at_subtree_end = offset + 1 == range.len()
                        && fold.end.position.row == removed.text.row_count()
                        && fold.end.position.column == 0;
                    if let Some(retained) = incoming.get(&removed.id).filter(|_| !at_subtree_end) {
                        if fold.end.position.row == removed.text.row_count()
                            && fold.end.position.column == 0
                        {
                            fold.end.position.row = retained.text.row_count();
                        }
                    } else {
                        let last =
                            last.ok_or(ContractError("fold endpoint has no retained anchor"))?;
                        fold.end = crate::block::BlockAnchor {
                            block: last.id.clone(),
                            position: crate::block::TextPosition {
                                row: last.text.row_count(),
                                column: 0,
                            },
                        };
                    }
                }
            }
        }
        let mut edits = headers
            .into_iter()
            .filter_map(|(index, replacement)| {
                (self.block(&replacement.id)?.metadata != replacement.metadata).then_some(
                    SequenceEdit {
                        range: index..index + 1,
                        block: vec![replacement],
                    },
                )
            })
            .collect::<Vec<_>>();
        // Exclude matching anchors before consuming the replacement blocks.
        let previous = self
            .sequence
            .range(range.clone())?
            .enumerate()
            .map(|(offset, block)| (&block.id, (range.start + offset, block)))
            .collect::<HashMap<_, _>>();
        let mut old_start = range.start;
        let mut new_start = 0;
        let mut ranges = Vec::new();
        for (new_index, replacement) in block.iter().enumerate() {
            let Some(&(old_index, original)) = previous.get(&replacement.id) else {
                continue;
            };
            if old_index < old_start || original != replacement {
                continue;
            }
            if old_index != old_start || new_index != new_start {
                ranges.push((old_start..old_index, new_start..new_index));
            }
            old_start = old_index + 1;
            new_start = new_index + 1;
        }
        if old_start != range.end || new_start != block.len() {
            ranges.push((old_start..range.end, new_start..block.len()));
        }

        // Move changed blocks into the same admission as the enclosing fold edits.
        let mut remaining = block.into_iter();
        let mut consumed = 0;
        edits.extend(ranges.into_iter().map(|(range, incoming)| {
            remaining
                .by_ref()
                .take(incoming.start - consumed)
                .for_each(drop);
            let block = remaining.by_ref().take(incoming.len()).collect();
            consumed = incoming.end;
            SequenceEdit { range, block }
        }));
        Ok(edits)
    }

    pub fn blocks(
        &self,
        revision: DocumentRevision,
        range: Range<usize>,
    ) -> Result<crate::sequence::BlockIter<'_>, ContractError> {
        if revision != self.revision {
            return Err(ContractError("block selection belongs to a stale revision"));
        }
        self.sequence.range(range)
    }

    /// Returns the exact physical row count without materializing document blocks.
    pub fn row_count(&self) -> usize {
        self.sequence.row_count()
    }

    fn rebase_fold_ends(
        &self,
        block: &BlockId,
        rebase: impl Fn(&mut TextPosition),
    ) -> Vec<SequenceEdit> {
        let mut edits = Vec::new();
        for header in self.sequence.fold_headers_ending_at(block) {
            if &header.id == block {
                continue;
            }
            let mut replacement = None;
            for (index, fold) in header.metadata.fold.iter().enumerate() {
                if &fold.end.block != block {
                    continue;
                }
                let mut end = fold.end.position;
                rebase(&mut end);
                if end != fold.end.position {
                    let next = replacement.get_or_insert_with(|| header.clone());
                    next.metadata.fold[index].end.position = end;
                }
            }
            if let Some(replacement) = replacement {
                let position = self
                    .sequence
                    .index(&header.id)
                    .expect("indexed fold header");
                edits.push(SequenceEdit {
                    range: position..position + 1,
                    block: vec![replacement],
                });
            }
        }
        edits
    }

    pub fn edit(
        &mut self,
        range: Range<usize>,
        block: Vec<BufferBlock>,
    ) -> Result<Option<BufferPatch>, ContractError> {
        self.edit_many(vec![SequenceEdit { range, block }])
    }

    /// Publishes disjoint block changes against one exact base revision.
    /// All ranges and combined identities are validated before any mutation.
    pub fn edit_many(
        &mut self,
        edits: Vec<SequenceEdit>,
    ) -> Result<Option<BufferPatch>, ContractError> {
        Ok(self.prepare_edits(edits)?.map(PreparedDocumentEdit::commit))
    }

    /// Commit canonical source edits without materializing an editor patch.
    /// Advance the revision only when the validated block sequence changes.
    pub fn apply_source_edits(&mut self, edits: Vec<SequenceEdit>) -> Result<bool, ContractError> {
        let changes = self.validate_edits(edits)?;
        let mut changed = false;
        for edit in &changes.edits {
            if !self.sequence.range(edit.range.clone())?.eq(&edit.block) {
                changed = true;
                break;
            }
        }
        if !changed {
            return Ok(false);
        }
        let next = self.revision.next()?;
        changes.commit(self, next);
        Ok(true)
    }

    pub fn prepare_edits(
        &mut self,
        edits: Vec<SequenceEdit>,
    ) -> Result<Option<PreparedDocumentEdit<'_>>, ContractError> {
        let changes = self.validate_edits(edits)?;
        let edits = &changes.edits;
        let mut result: Option<BufferPatch> = None;
        for edit in edits {
            let Some(mut patch) = self.prepare_edit(edit.range.clone(), &edit.block)? else {
                continue;
            };
            if let Some(result) = &mut result {
                result.next_rows = result
                    .next_rows
                    .checked_sub(patch.base_rows.saturating_sub(patch.next_rows))
                    .and_then(|rows| {
                        rows.checked_add(patch.next_rows.saturating_sub(patch.base_rows))
                    })
                    .ok_or(ContractError("transaction row count overflow"))?;
                result.next_blocks = result
                    .next_blocks
                    .checked_sub(patch.base_blocks.saturating_sub(patch.next_blocks))
                    .and_then(|count| {
                        count.checked_add(patch.next_blocks.saturating_sub(patch.base_blocks))
                    })
                    .ok_or(ContractError("transaction block count overflow"))?;
                result.text_edit.append(&mut patch.text_edit);
                result.block_edit.append(&mut patch.block_edit);
                result.metadata_edit.append(&mut patch.metadata_edit);
                result.removed_block.append(&mut patch.removed_block);
            } else {
                result = Some(patch);
            }
        }
        let Some(mut patch) = result else {
            return Ok(None);
        };
        let incoming: std::collections::HashSet<_> = edits
            .iter()
            .flat_map(|edit| edit.block.iter().map(|block| &block.id))
            .collect();
        patch.removed_block.retain(|id| !incoming.contains(id));
        let mut pending = patch.text_edit.into_iter().peekable();
        let mut text_edit = Vec::new();
        while let Some(first) = pending.next() {
            let mut start_row = first.start_row;
            let mut removed_rows = first.removed_rows;
            let mut adjacent = vec![first];
            while pending.peek().is_some_and(|edit| {
                edit.start_row + edit.removed_rows == start_row
                    && (edit.start_row == start_row
                        || (edit.append_column.is_none() && adjacent[0].append_column.is_none()))
            }) {
                let lower = pending.next().expect("peeked edit");
                start_row = lower.start_row;
                removed_rows += lower.removed_rows;
                adjacent.push(lower);
            }
            if adjacent.len() == 1 {
                text_edit.push(adjacent.pop().expect("first edit"));
            } else {
                let text = if adjacent[0].append_column.is_some() {
                    // An insertion before the appended row shares its base coordinate.
                    let (block, offset) = self
                        .sequence
                        .locate(start_row)
                        .ok_or(ContractError("append row is outside the document"))?;
                    let first = adjacent[0].text.row(0).expect("append has a first row");
                    let joined = format!(
                        "{}{first}",
                        block.text.row(offset).expect("append row exists")
                    );
                    BufferText::from_rows(
                        adjacent[1..]
                            .iter()
                            .rev()
                            .flat_map(|edit| edit.text.rows())
                            .chain(std::iter::once(joined.as_str()))
                            .chain(adjacent[0].text.rows().skip(1)),
                    )?
                } else {
                    BufferText::from_rows(adjacent.iter().rev().flat_map(|edit| edit.text.rows()))?
                };
                text_edit.push(TextEdit {
                    start_row,
                    removed_rows,
                    text,
                    append_column: None,
                });
            }
        }
        patch.text_edit = text_edit;
        patch.validate()?;
        Ok(Some(PreparedDocumentEdit {
            document: self,
            changes,
            patch,
        }))
    }

    fn validate_edits(&self, mut edits: Vec<SequenceEdit>) -> Result<ValidatedEdits, ContractError> {
        edits.sort_by_key(|edit| std::cmp::Reverse(edit.range.start));
        let (next_rows, next_bytes) = self.sequence.validate_edits(&edits)?;
        let removed: usize = edits.iter().map(|edit| edit.range.len()).sum();
        let inserted: usize = edits.iter().map(|edit| edit.block.len()).sum();
        let next_blocks = self.sequence.len() - removed + inserted;
        if [self.sequence.row_count(), self.sequence.len(), next_rows, next_blocks]
            .into_iter()
            .any(|count| count > crate::MAX_COUNTER as usize)
        {
            return Err(ContractError("patch count exceeds Lua's exact integer range"));
        }
        Ok(ValidatedEdits {
            edits,
            next_rows,
            next_bytes,
        })
    }

    /// Replace the rows between the common leading and trailing rows of one contiguous span.
    fn row_edit(
        start_row: usize,
        old_rows: &[&str],
        new_rows: &[&str],
    ) -> Result<Option<TextEdit>, ContractError> {
        if old_rows == new_rows {
            return Ok(None);
        }
        let prefix = old_rows
            .iter()
            .zip(new_rows)
            .take_while(|(old, new)| old == new)
            .count();
        let suffix = old_rows[prefix..]
            .iter()
            .rev()
            .zip(new_rows[prefix..].iter().rev())
            .take_while(|(old, new)| old == new)
            .count();
        Ok(Some(TextEdit {
            start_row: start_row + prefix,
            removed_rows: old_rows.len() - prefix - suffix,
            text: BufferText::from_rows(new_rows[prefix..new_rows.len() - suffix].iter())?,
            append_column: None,
        }))
    }

    /// Compare shared row pages before emitting only the changed span of a stable block.
    fn block_row_edit(
        start_row: usize,
        old: &BufferText,
        new: &BufferText,
    ) -> Result<Option<TextEdit>, ContractError> {
        if let Some((column, suffix)) = new.tail_append(old) {
            return Ok(Some(TextEdit {
                start_row: start_row + old.row_count() - 1,
                removed_rows: 1,
                text: suffix.clone(),
                append_column: Some(column),
            }));
        }
        let shared_limit = old.row_count().min(new.row_count());
        let prefix = old.common_rows(new, shared_limit, false);
        if prefix == old.row_count() && prefix == new.row_count() {
            return Ok(None);
        }
        let suffix = old.common_rows(new, shared_limit - prefix, true);
        Ok(Some(TextEdit {
            start_row: start_row + prefix,
            removed_rows: old.row_count() - prefix - suffix,
            text: new.patch_rows(prefix..new.row_count() - suffix)?,
            append_column: None,
        }))
    }

    fn prepare_edit(
        &self,
        range: Range<usize>,
        block: &[BufferBlock],
    ) -> Result<Option<BufferPatch>, ContractError> {
        let old: Vec<_> = self.sequence.range(range.clone())?.collect();
        if old.iter().copied().eq(block.iter()) {
            return Ok(None);
        }
        let start_row = if range.start == self.sequence.len() {
            self.sequence.row_count()
        } else {
            let first = self
                .sequence
                .range(range.start..range.start + 1)?
                .next()
                .expect("existing block");
            self.sequence.position(&first.id).expect("indexed block")
        };
        let next = self.revision.next()?;
        let old_row_count = old
            .iter()
            .map(|block| block.text.row_count())
            .sum::<usize>();
        let new_row_count = block
            .iter()
            .map(|block| block.text.row_count())
            .sum::<usize>();
        let aligned =
            old.len() == block.len() && old.iter().zip(block).all(|(old, new)| old.id == new.id);
        let text_edit = if aligned {
            // Blocks keep their identities, so each changed block gets its own edit. One edit
            // spanning the first to the last changed row would replace every unchanged row
            // between two distant changes, and the editor pays for a replaced row as a change.
            let mut block_start = start_row + old_row_count;
            let mut text_edit = Vec::new();
            for (old, new) in old.iter().zip(block).rev() {
                block_start -= old.text.row_count();
                text_edit.extend(Self::block_row_edit(block_start, &old.text, &new.text)?);
            }
            text_edit
        } else {
            let old_rows: Vec<_> = old.iter().flat_map(|block| block.text.rows()).collect();
            let new_rows: Vec<_> = block.iter().flat_map(|block| block.text.rows()).collect();
            Self::row_edit(start_row, &old_rows, &new_rows)?
                .into_iter()
                .collect()
        };
        let old_block: HashMap<_, _> = old.iter().map(|block| (&block.id, *block)).collect();
        let metadata_edit = block
            .iter()
            .filter(|block| {
                old_block.get(&block.id).is_none_or(|old| {
                    old.metadata != block.metadata || old.text.row_count() != block.text.row_count()
                })
            })
            .map(|block| MetadataEdit {
                block: block.id.clone(),
                row_count: block.text.row_count(),
                metadata: block.metadata.clone(),
            })
            .collect();
        let retained: std::collections::HashSet<_> = block.iter().map(|block| &block.id).collect();
        let patch = BufferPatch {
            document: self.id.clone(),
            base: self.revision,
            next,
            base_rows: self.sequence.row_count(),
            next_rows: self
                .sequence
                .row_count()
                .checked_sub(old_row_count)
                .and_then(|rows| rows.checked_add(new_row_count))
                .ok_or(ContractError("document row count overflow"))?,
            base_blocks: self.sequence.len(),
            next_blocks: self.sequence.len() - old.len() + block.len(),
            text_edit,
            metadata_edit,
            removed_block: old
                .iter()
                .filter(|block| !retained.contains(&block.id))
                .map(|block| block.id.clone())
                .collect(),
            block_edit: if old
                .iter()
                .map(|block| &block.id)
                .eq(block.iter().map(|block| &block.id))
            {
                Vec::new()
            } else {
                vec![BlockOrderEdit {
                    start_block: range.start,
                    removed_blocks: old.len(),
                    inserted: block.iter().map(|block| block.id.clone()).collect(),
                }]
            },
        };
        Ok(Some(patch))
    }
}
