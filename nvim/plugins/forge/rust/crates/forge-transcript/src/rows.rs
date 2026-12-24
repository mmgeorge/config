//! Format shared activity rows and live exchange headings.

use forge_buffer::block::{BlockAnchor, BufferBlock, FoldRange, TextPosition};
use forge_buffer::identity::{BlockId, FoldId};
use forge_buffer::node::{NodeDisplay, NodeKind, NodeLifecycle, NodeState};
use forge_buffer::width::{LayoutWidth, WidthProfile};

use crate::error::{Context, Result};
use crate::blocks;

pub mod activity;
pub mod changes;
pub mod entry;
pub mod live_heading;
pub mod verification;

/// Render an event row whose heading stays whole, so only its body starts folded.
///
/// Task rows name their task by title, and a closed fold over the heading's own wrapped rows
/// would cut that title mid-phrase. The heading wraps in full instead, as `Plan submitted`
/// does, and the fold covers only the lines after it.
pub fn notice_block(
    width: LayoutWidth<'_>,
    id: BlockId,
    heading: &str,
    body: &str,
) -> Result<(BufferBlock, usize)> {
    let mut block = blocks::notice_heading(width, id, heading)?;
    let heading_rows = block.text.row_count();
    if !body.trim().is_empty() {
        block.text =
            blocks::literal(width, block.id.clone(), &format!("◇ {heading}\n{body}"), 2)?.text;
    }
    Ok((block, heading_rows))
}

/// Resolve the marker and materialize Markdown padding before preparing the preview.
pub fn finalize(block: &mut BufferBlock, width: &WidthProfile) -> Result<()> {
    blocks::resolve_marker(block)?;
    crate::layout::materialize(block)?;
    crate::message::prepare(block, width)
}

/// Draw a plain activity label with the transcript marker.
pub fn activity_literal(width: LayoutWidth<'_>, id: BlockId, text: &str) -> Result<BufferBlock> {
    let mut block = blocks::literal(width, id, text, 2)?;
    blocks::heading_marker(&mut block, "ForgeText");
    Ok(block)
}

/// Render new text and styling while keeping an activity row's relationships and targets.
pub fn refresh_activity_label(
    previous: &BufferBlock,
    text: &str,
    width: &WidthProfile,
) -> Result<BufferBlock> {
    let mut block = activity_literal(
        crate::heading::heading_width(width, previous),
        previous.id.clone(),
        text,
    )?;
    let layout = block.metadata.layout.take().map(|mut layout| {
        if let Some(previous_layout) = &previous.metadata.layout {
            layout.indent = previous_layout.indent;
        }
        layout
    });
    let decoration = std::mem::take(&mut block.metadata.decoration);
    let conceal = std::mem::take(&mut block.metadata.conceal);
    block.metadata = previous.metadata.clone();
    if layout.is_some() {
        block.metadata.layout = layout;
    }
    block.metadata.decoration = decoration;
    block.metadata.conceal = conceal;
    Ok(block)
}

/// Mark commentary as live and show its full text.
pub fn mark_progress(block: &mut BufferBlock) -> Result<()> {
    let marker = block
        .metadata
        .layout
        .as_mut()
        .and_then(|layout| layout.marker.as_mut())
        .context("live commentary has no marker")?;
    marker.text = "●".into();
    marker.capture = "ForgeHarnessProgress".into();
    let node = block
        .metadata
        .node
        .as_mut()
        .context("live commentary has no node")?;
    node.lifecycle = NodeLifecycle::Live;
    node.default_display = NodeDisplay::Full;
    node.display = NodeDisplay::Full;
    for fold in &mut block.metadata.fold {
        if fold.id == node.id {
            fold.closed = false;
        }
    }
    Ok(())
}

/// Locate the end anchor of a block.
pub fn block_end(block: &BufferBlock) -> BlockAnchor {
    BlockAnchor {
        block: block.id.clone(),
        position: TextPosition {
            row: block.text.row_count(),
            column: 0,
        },
    }
}

/// Give a heading a node and add its fold when a body exists.
pub fn fold_heading<'a>(
    heading: &'a mut BufferBlock,
    identity: &str,
    closed: bool,
    kind: NodeKind,
    end: Option<BlockAnchor>,
) -> &'a mut NodeState {
    let node = NodeState::new(
        FoldId(identity.into()),
        kind,
        if closed {
            NodeDisplay::Heading
        } else {
            NodeDisplay::Full
        },
    );
    if let Some(anchor) = end {
        heading.metadata.fold.push(FoldRange {
            collapsed_suffix: None,
            heading_start: None,
            collapse_children: false,
            expand_children: false,
            heading_marker: false,
            id: FoldId(identity.into()),
            start: TextPosition { row: 0, column: 0 },
            end: anchor,
            closed,
        });
        blocks::fold_marker(heading);
    }
    heading.metadata.node.insert(node)
}

/// Give a previously empty activity heading its first materialized child.
pub fn activity_heading_with_child(
    previous: &BufferBlock,
    child: &BufferBlock,
) -> Result<BufferBlock> {
    let mut heading = previous.clone();
    let node = heading
        .metadata
        .node
        .as_ref()
        .context("activity heading has no node")?;
    heading.metadata.fold.push(FoldRange {
        id: node.id.clone(),
        start: TextPosition { row: 0, column: 0 },
        end: block_end(child),
        closed: node.kind == NodeKind::Exchange,
        heading_start: None,
        collapsed_suffix: None,
        collapse_children: false,
        expand_children: false,
        heading_marker: false,
    });
    blocks::fold_marker(&mut heading);
    blocks::resolve_marker(&mut heading)?;
    Ok(heading)
}

/// Apply the timeline's section structure to already materialized history rows.
pub fn finish_retained_activity(blocks: &mut [BufferBlock], id: &str, kind: NodeKind) -> Result<()> {
    let end = blocks.last().context("missing activity heading")?;
    let anchor = block_end(end);
    if kind != NodeKind::ToolGroup {
        crate::layout::nest_retained(&mut blocks[1..], 2)?;
    }
    let heading = &mut blocks[0];
    let more = heading.metadata.node.as_ref().is_some_and(|node| node.more);
    // The activity fold takes over the deferred text preview's identity.
    heading.metadata.fold.retain(|fold| fold.id.0 != id);
    fold_heading(heading, id, true, kind, Some(anchor)).more = more;
    blocks::resolve_marker(heading)?;
    crate::nodes::link(blocks);
    Ok(())
}

/// Attach a retained fold to its stable heading and last loaded block.
pub fn retained_fold(
    blocks: &mut [BufferBlock],
    heading: usize,
    kind: NodeKind,
) -> Result<()> {
    let end = blocks.last().context("retained section has no blocks")?;
    let end = block_end(end);
    let heading = &mut blocks[heading];
    let id = FoldId(heading.id.0.clone());
    let open = kind == NodeKind::Exchange;
    heading.metadata.fold.retain(|fold| fold.id != id);
    heading.metadata.fold.push(FoldRange {
        id: id.clone(),
        start: TextPosition {
            row: heading.text.row_count(),
            column: 0,
        },
        end,
        closed: !open,
        heading_start: Some(BlockAnchor {
            block: heading.id.clone(),
            position: TextPosition { row: 0, column: 0 },
        }),
        collapsed_suffix: None,
        collapse_children: false,
        expand_children: false,
        heading_marker: false,
    });
    heading.metadata.node.get_or_insert_with(|| {
        NodeState::new(
            id,
            kind,
            if open {
                NodeDisplay::Full
            } else {
                NodeDisplay::Heading
            },
        )
    });
    crate::nodes::link(blocks);
    Ok(())
}

/// Bind a whole rendered block to a row-level action.
pub fn whole_target(block: &mut BufferBlock) -> forge_buffer::identity::TargetId {
    let id = forge_buffer::identity::TargetId(block.id.0.clone());
    block.metadata.target.push(forge_buffer::block::TargetRange {
        id: id.clone(),
        range: forge_buffer::block::TextRange {
            start: TextPosition { row: 0, column: 0 },
            end: TextPosition { row: block.text.row_count(), column: 0 },
        },
    });
    id
}
