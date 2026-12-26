//! Apply buffer patches to a scanned copy of the displayed document.

use forge_buffer::ContractError;
use forge_buffer::block::BufferBlock;
use forge_buffer::identity::{DocumentId, DocumentRevision};
use forge_buffer::patch::{BufferPatch, BufferSnapshot};
use forge_buffer::text::BufferText;

/// Rebuild the displayed snapshot, checking block identity, order and metadata.
pub fn apply_snapshot_reference(
    snapshot: &BufferSnapshot,
    patch: &BufferPatch,
) -> Result<BufferSnapshot, ContractError> {
    snapshot.validate()?;
    if snapshot.block.len() != patch.base_blocks {
        return Err(ContractError("patch does not match displayed block count"));
    }
    let rows: Vec<String> = snapshot
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows().into_iter().map(str::to_owned))
        .collect();
    let rows = apply_reference(&snapshot.document, snapshot.revision, &rows, patch)?;
    let mut order: Vec<_> = snapshot
        .block
        .iter()
        .map(|block| block.id.clone())
        .collect();
    for edit in &patch.block_edit {
        order.splice(
            edit.start_block..edit.start_block + edit.removed_blocks,
            edit.inserted.clone(),
        );
    }
    let original: std::collections::HashMap<_, _> = snapshot
        .block
        .iter()
        .map(|block| (&block.id, block))
        .collect();
    let metadata: std::collections::HashMap<_, _> = patch
        .metadata_edit
        .iter()
        .map(|edit| (&edit.block, edit))
        .collect();
    let retained: std::collections::HashSet<_> = order.iter().collect();
    if patch
        .metadata_edit
        .iter()
        .any(|edit| !retained.contains(&edit.block))
    {
        return Err(ContractError("metadata refers to an absent block"));
    }
    let expected_removed: std::collections::HashSet<_> = original
        .keys()
        .copied()
        .filter(|id| !retained.contains(id))
        .collect();
    if expected_removed != patch.removed_block.iter().collect() {
        return Err(ContractError(
            "removed block identities differ from the displayed base",
        ));
    }
    let mut offset: usize = 0;
    let mut block = Vec::with_capacity(order.len());
    for id in order {
        let (row_count, presentation) = if let Some(edit) = metadata.get(&id) {
            (edit.row_count, edit.metadata.clone())
        } else {
            let previous = original
                .get(&id)
                .ok_or(ContractError("inserted block has no metadata"))?;
            (previous.text.row_count(), previous.metadata.clone())
        };
        let after = offset
            .checked_add(row_count)
            .filter(|after| *after <= rows.len())
            .ok_or(ContractError("block rows exceed patched text"))?;
        block.push(BufferBlock {
            id,
            text: BufferText::from_rows(&rows[offset..after])?,
            metadata: presentation,
        });
        offset = after;
    }
    if offset != rows.len() {
        return Err(ContractError("block rows do not cover patched text"));
    }
    let result = BufferSnapshot {
        document: snapshot.document.clone(),
        revision: patch.next,
        block,
    };
    result.validate()?;
    Ok(result)
}

/// Apply text after validating the whole patch against its displayed base.
pub fn apply_reference(
    document: &DocumentId,
    revision: DocumentRevision,
    rows: &[String],
    patch: &BufferPatch,
) -> Result<Vec<String>, ContractError> {
    patch.validate()?;
    if document != &patch.document || revision != patch.base || rows.len() != patch.base_rows {
        return Err(ContractError("patch does not match displayed document"));
    }
    let mut result = rows.to_vec();
    for edit in &patch.text_edit {
        let mut replacement = edit.text.rows().map(str::to_owned).collect::<Vec<_>>();
        if let Some(column) = edit.append_column {
            let base = &rows[edit.start_row];
            if base.len() != column {
                return Err(ContractError("row append byte column differs from base"));
            }
            replacement[0].insert_str(0, base);
        }
        result.splice(
            edit.start_row..edit.start_row + edit.removed_rows,
            replacement,
        );
    }
    Ok(result)
}
