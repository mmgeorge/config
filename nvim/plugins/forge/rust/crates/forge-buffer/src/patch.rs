//! Every edit addresses the same base revision and applies in descending order.

use serde::{Deserialize, Serialize};

use crate::ContractError;
use crate::block::{BlockMetadata, BufferBlock};
use crate::identity::{BlockId, DocumentId, DocumentRevision};
use crate::sequence::BlockSequence;
use crate::text::BufferText;

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct TextEdit {
    pub start_row: usize,
    pub removed_rows: usize,
    pub text: BufferText,
    /// Retain this many bytes of the first base row before inserting the replacement rows.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub append_column: Option<usize>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct MetadataEdit {
    pub block: BlockId,
    pub row_count: usize,
    pub metadata: BlockMetadata,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct BlockOrderEdit {
    pub start_block: usize,
    pub removed_blocks: usize,
    pub inserted: Vec<BlockId>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct BufferPatch {
    pub document: DocumentId,
    pub base: DocumentRevision,
    pub next: DocumentRevision,
    pub base_rows: usize,
    pub next_rows: usize,
    pub base_blocks: usize,
    pub next_blocks: usize,
    pub text_edit: Vec<TextEdit>,
    pub metadata_edit: Vec<MetadataEdit>,
    pub removed_block: Vec<BlockId>,
    pub block_edit: Vec<BlockOrderEdit>,
}

/// Owns the complete document blocks at a recovery boundary.
#[derive(Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct BufferSnapshot {
    pub document: DocumentId,
    pub revision: DocumentRevision,
    pub block: Vec<BufferBlock>,
}

impl BufferSnapshot {
    pub fn validate(&self) -> Result<(), ContractError> {
        self.document.validate()?;
        self.revision.validate()?;
        BlockSequence::validate_snapshot(&self.block)
    }
}

impl BufferPatch {
    pub fn validate(&self) -> Result<(), ContractError> {
        self.document.validate()?;
        if self.base.next()? != self.next {
            return Err(ContractError("patch must advance exactly one revision"));
        }
        if [
            self.base_rows,
            self.next_rows,
            self.base_blocks,
            self.next_blocks,
        ]
        .into_iter()
        .any(|count| count > crate::MAX_COUNTER as usize)
        {
            return Err(ContractError(
                "patch count exceeds Lua's exact integer range",
            ));
        }
        let mut previous_start = None;
        let mut next_rows = self.base_rows;
        for edit in &self.text_edit {
            if let Some(column) = edit.append_column
                && (edit.removed_rows != 1
                    || edit.text.row_count() == 0
                    || column > crate::MAX_COUNTER as usize)
            {
                return Err(ContractError("row append must extend one existing row"));
            }
            let end = edit
                .start_row
                .checked_add(edit.removed_rows)
                .ok_or(ContractError("edit row count overflow"))?;
            if end > self.base_rows
                || previous_start.is_some_and(|start| end > start || edit.start_row == start)
            {
                return Err(ContractError(
                    "edits must be disjoint, descending, and inside the base",
                ));
            }
            next_rows = next_rows
                .checked_sub(edit.removed_rows)
                .and_then(|rows| rows.checked_add(edit.text.row_count()))
                .ok_or(ContractError("result row count overflow"))?;
            previous_start = Some(edit.start_row);
        }
        if next_rows != self.next_rows {
            return Err(ContractError("patch result row count differs"));
        }
        let mut inserted = std::collections::HashSet::new();
        let mut previous_start = None;
        let mut next_blocks = self.base_blocks;
        for edit in &self.block_edit {
            let end = edit
                .start_block
                .checked_add(edit.removed_blocks)
                .ok_or(ContractError("block edit count overflow"))?;
            if end > self.base_blocks
                || previous_start.is_some_and(|start| end > start || edit.start_block == start)
            {
                return Err(ContractError(
                    "block edits must be disjoint, descending, and inside the base",
                ));
            }
            next_blocks = next_blocks
                .checked_sub(edit.removed_blocks)
                .and_then(|count| count.checked_add(edit.inserted.len()))
                .ok_or(ContractError("result block count overflow"))?;
            previous_start = Some(edit.start_block);
            for block in &edit.inserted {
                block.validate()?;
                if !inserted.insert(block) {
                    return Err(ContractError("duplicate inserted block identity"));
                }
            }
        }
        if next_blocks != self.next_blocks {
            return Err(ContractError("patch result block count differs"));
        }
        let mut changed = std::collections::HashSet::new();
        for edit in &self.metadata_edit {
            edit.block.validate()?;
            if !changed.insert(&edit.block) {
                return Err(ContractError("metadata block is repeated"));
            }
        }
        let mut removed = std::collections::HashSet::new();
        for block in &self.removed_block {
            block.validate()?;
            if inserted.contains(block) || changed.contains(block) || !removed.insert(block) {
                return Err(ContractError("removed block is retained or repeated"));
            }
        }
        Ok(())
    }
}
