use std::collections::{HashMap, HashSet};

use forge_buffer::block::{BlockAnchor, BufferBlock, TextChunk, TextPosition};
use forge_buffer::identity::BlockId;
use forge_diff_view::presentation::FoldPolicy;

use crate::error::{Context, Result};

use super::fold;

/// Remove hidden rows and trim fold boundaries to retained rows.
pub(super) fn filtered_blocks(
    mut block: Vec<BufferBlock>,
    hidden: &HashSet<BlockId>,
    whole_document: bool,
    public_only: bool,
) -> Result<Vec<BufferBlock>> {
    let index: HashMap<_, _> = block
        .iter()
        .enumerate()
        .map(|(index, block)| (block.id.clone(), index))
        .collect();
    let mut retained: Vec<_> = block
        .iter()
        .map(|block| !hidden.contains(&block.id))
        .collect();
    let mut visible_count = vec![0usize];
    for (index, block) in block.iter().enumerate() {
        let declaration = retained[index]
            && !block
                .metadata
                .visible_decoration
                .iter()
                .any(|decoration| decoration.capture == "ForgeHunkBoundary")
            && (block.metadata.fold.is_empty()
                || block
                    .metadata
                    .fold
                    .iter()
                    .any(|fold| fold.collapsed_suffix.is_some()))
            && block
                .text
                .wire_rows()
                .into_iter()
                .any(|row| !row.trim().is_empty());
        visible_count.push(visible_count.last().unwrap() + usize::from(declaration));
    }
    for (start, header) in block.iter().enumerate() {
        if header.id.0.starts_with("plan:section:")
            || crate::review_blocks::change_file(&header.id) == Some(header.id.0.as_str())
            || header
                .id
                .0
                .strip_prefix("plan:tests:file:")
                .is_some_and(|key| !key.contains(':'))
        {
            continue;
        }
        for fold in &header.metadata.fold {
            let end = *index
                .get(&fold.end.block)
                .context("filtered fold endpoint is missing")?;
            let boundary = end + usize::from(fold.end.position.row > 0);
            if !fold.id.0.starts_with("plan:calls:")
                && visible_count[boundary] == visible_count[start + 1]
            {
                retained[start] = false;
            }
        }
    }
    for (start, header) in block.iter().enumerate() {
        if header.id.0.contains(":hunk:") && !header.id.0.contains(":row:") {
            for fold in &header.metadata.fold {
                let end = index[&fold.end.block] + usize::from(fold.end.position.row > 0);
                if !retained[start] {
                    retained[start..end].fill(false);
                    continue;
                }
                let mut preceding = false;
                let mut pending = None;
                for position in start + 1..end {
                    if !retained[position] {
                        continue;
                    }
                    if !block[position].metadata.gaps.is_empty() {
                        if !preceding {
                            retained[position] = false;
                        } else if !block[position].metadata.gaps[0].down
                            || !block[position].metadata.gaps[0].up
                        {
                            pending = Some(position);
                        }
                    } else if block[position]
                        .metadata
                        .visible_decoration
                        .iter()
                        .any(|decoration| decoration.capture == "ForgeHunkBoundary")
                    {
                        if !preceding || pending.is_some() {
                            retained[position] = false;
                        } else {
                            pending = Some(position);
                        }
                    } else if block[position]
                        .text
                        .wire_rows()
                        .iter()
                        .any(|text| !text.trim().is_empty())
                    {
                        preceding = true;
                        pending = None;
                    }
                }
                if let Some(position) = pending {
                    retained[position] = false;
                }
            }
        }
    }
    let mut blank = false;
    for (position, item) in block.iter().enumerate() {
        if !retained[position] {
            continue;
        }
        let empty = is_spacing_row(item);
        // An empty declaration row cannot replace the unhighlighted section spacer.
        let section_separator =
            item.id.0.starts_with("plan:section:") && item.id.0.ends_with(":separator");
        if empty && blank && !section_separator && !item.id.0.ends_with(":hunk:deferred") {
            retained[position] = false;
        }
        blank = empty;
    }
    for (position, item) in block
        .iter()
        .enumerate()
        .rev()
        .take_while(|_| whole_document)
    {
        if !retained[position] {
            continue;
        }
        if is_spacing_row(item) && !item.id.0.ends_with(":hunk:deferred") {
            retained[position] = false;
        } else {
            break;
        }
    }
    let mut previous = Vec::with_capacity(block.len());
    let mut last = None;
    for (index, keep) in retained.iter().enumerate() {
        if *keep {
            last = Some(index);
        }
        previous.push(last);
    }
    let endpoint: Vec<_> = block
        .iter()
        .map(|block| BlockAnchor {
            block: block.id.clone(),
            position: TextPosition {
                row: block.text.row_count(),
                column: 0,
            },
        })
        .collect();
    for (start, header) in block.iter_mut().enumerate() {
        if !retained[start] {
            continue;
        }
        for fold in &mut header.metadata.fold {
            if fold
                .heading_start
                .as_ref()
                .is_some_and(|heading| !retained[index[&heading.block]])
            {
                fold.heading_start = None;
            }
            let end = index[&fold.end.block];
            let boundary = end + usize::from(fold.end.position.row > 0);
            let last = boundary
                .checked_sub(1)
                .and_then(|end| previous[end])
                .context("filtered fold has no retained endpoint")?;
            fold.end = endpoint[last].clone();
        }
    }
    let mut output: Vec<_> = block
        .into_iter()
        .zip(retained)
        .filter_map(|(block, keep)| keep.then_some(block))
        .collect();
    if !whole_document {
        return Ok(output);
    }
    let changes = output
        .iter()
        .position(|block| block.id.0 == "plan:section:changes")
        .context("changes section is missing")?;
    let mut changes_end = output
        .iter()
        .position(|block| block.id.0 == "plan:section:changes:separator")
        .context("changes section separator is missing")?;
    if output[changes + 1..changes_end].iter().all(|block| {
        block
            .text
            .wire_rows()
            .iter()
            .all(|row| row.trim().is_empty())
    }) {
        output.insert(
            changes + 1,
            forge_diff_view::blocks::header(
                BlockId("plan:design:public:empty".into()),
                vec![TextChunk {
                    text: if public_only {
                        "No public declaration changes."
                    } else {
                        "No visible changes."
                    }
                    .into(),
                    capture: "ForgeMuted".into(),
                }],
                0,
            )?,
        );
        changes_end += 1;
    }
    let mut trailing = output.split_off(changes_end);
    output[changes].metadata.fold.clear();
    fold(
        &mut output,
        changes,
        "plan:section:changes",
        FoldPolicy::default(),
    )?;
    output.append(&mut trailing);
    Ok(output)
}

fn is_spacing_row(block: &BufferBlock) -> bool {
    let id = &block.id.0;
    // Flows keep their source rows and use the existing spacing between serialized diagrams.
    let authored = id.starts_with("plan:metadata:") && !id.starts_with("plan:metadata:flows:");
    !authored
        && block.metadata.gaps.is_empty()
        && block.metadata.source_anchor.is_none()
        && !id.starts_with("plan:walkthrough:")
        && block.text.rows().all(|row| row.trim().is_empty())
}
