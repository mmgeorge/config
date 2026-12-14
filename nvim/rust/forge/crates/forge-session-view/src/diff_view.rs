use crate::error::{Context, Result, ensure};
use forge_buffer::identity::TargetId;
use forge_buffer::{
    block::{BlockAnchor, BufferBlock, ContentLayout, TextPosition},
    identity::{BlockId, FoldId},
    node::{NodeDisplay, NodeKind, NodeState},
};
use forge_diff_view::saved_projection::SavedDiffTarget;
use std::collections::{BTreeMap, HashMap, HashSet};
/// Content column of a block that carries no layout: the reserved marker column alone.
const UNNESTED_INDENT: usize = 2;

pub fn native_nodes(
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

pub fn retained_branch(
    transcript: &crate::document::TranscriptDocument,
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

/// Get the heading's content column, including the two transcript marker cells.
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
        forge_transcript::layout::materialize_diff(block)?;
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
