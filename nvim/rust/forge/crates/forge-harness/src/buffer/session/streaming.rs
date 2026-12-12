//! Project one live message as an immutable prefix and an editable Markdown tail.

use super::{BlockId, OpenPresentation, TargetId, TranscriptChange, WidthProfile};
use crate::buffer::message::TailEdit;
use crate::buffer::projection::{self, MarkdownRole};
use anyhow::{Context, Result};
use forge_buffer::{
    block::{BlockMetadata, BufferBlock},
    markdown::stream::{MarkdownStream, MarkdownUpdate},
    node::NodeKind,
};

/// Name a continuation by its authored byte position, independent of wrapping and syntax.
fn fragment(message: &BlockId, offset: usize) -> BlockId {
    if offset == 0 {
        message.clone()
    } else {
        BlockId(format!("{}:markdown:{offset}", message.0))
    }
}

/// Keep prose-only responses on the existing paragraph and preview path.
/// A fence needs independent ownership so later prose can leave its captures intact.
pub(super) fn begin(
    open: &mut OpenPresentation,
    owner: &str,
    id: &BlockId,
    source: &str,
    width: &WidthProfile,
) -> Result<Option<TranscriptChange>> {
    if !source.contains("```") && !source.contains("~~~") {
        return Ok(None);
    }
    let Some(update) = MarkdownStream::default().update(source, 0) else {
        return Ok(None);
    };
    if !update.has_fence {
        return Ok(None);
    }
    replace(open, owner, id, source, update, width)
}

/// Preserve completed siblings and advance only the block receiving bytes.
pub(super) fn extend(
    open: &mut OpenPresentation,
    owner: &str,
    id: &BlockId,
    source: &str,
    append: &crate::exchange::MessageAppend,
    width: &WidthProfile,
) -> Result<Option<TranscriptChange>> {
    if source.get(append.offset..) != Some(append.text.as_str()) {
        return Ok(None);
    }
    let Some(entry) = open.entry.get_mut(owner) else {
        return Ok(None);
    };
    let Some(stream) = entry.streams.get_mut(id) else {
        if append.text.contains(['`', '~']) {
            return begin(open, owner, id, source, width);
        }
        return Ok(None);
    };
    let active = fragment(id, stream.start());
    let previous = open.transcript.document.block(&active).context("missing Markdown tail")?;
    if let Some(next) = stream.append_prose(source, append.offset)
        && let Some(tail) = entry.message_tail.get_mut(&active)
        && let TailEdit::Replace(block) = tail.append_at(previous, append, stream.start(), width)?
    {
        *stream = next;
        return Ok(Some(TranscriptChange::Block { block }));
    }
    if let Some((next, block)) = stream.extend_code(source, append.offset, previous)? {
        *stream = next;
        return Ok(Some(TranscriptChange::Block { block: Box::new(block) }));
    }
    let Some(update) = stream.update(source, append.offset) else {
        return Ok(None);
    };
    replace(open, owner, id, source, update, width)
}

/// Replace the former tail and publish any newly sealed siblings in the same document edit.
fn replace(
    open: &mut OpenPresentation,
    owner: &str,
    id: &BlockId,
    source: &str,
    update: MarkdownUpdate,
    width: &WidthProfile,
) -> Result<Option<TranscriptChange>> {
    let Some(root) = open.transcript.document.block(id) else {
        return Ok(None);
    };
    let Some(node) = root.metadata.node.as_ref().filter(|node| node.kind == NodeKind::Message) else {
        return Ok(None);
    };
    let anchor = fragment(id, update.ranges[0].start);
    let previous = open.transcript.document.block(&anchor).context("missing Markdown fragment")?;
    let mut parent = Vec::new();
    if let Some(fold) = &node.parent {
        let Some(section) = fold.0.strip_suffix(":exchange") else {
            return Ok(None);
        };
        let heading = BlockId(format!("{section}:summary"));
        if !open.transcript.document.block(&heading).is_some_and(|block| {
            block.metadata.fold.iter().any(|range| range.id == *fold && range.end.block == anchor)
        }) {
            return Ok(None);
        }
        parent.push(heading);
    }
    let mut blocks = Vec::new();
    let mut actions = Vec::new();
    let mut syntax = Vec::new();
    let mut tail = None;
    let indent = root.metadata.layout.as_ref().map_or(2, |layout| layout.indent);
    let trim = root.metadata.layout.as_ref().is_some_and(|layout| layout.marker.is_some());
    for range in update.ranges {
        let last = range.end == source.len();
        let offset = range.start;
        let raw = &source[range];
        let text = if trim && last { raw.trim_end_matches(['\r', '\n']) } else { raw };
        let part = fragment(id, offset);
        open.excerpts.register_fragment(&part, id);
        let mut layout = root.metadata.layout.clone();
        if offset != 0 && let Some(layout) = &mut layout {
            layout.marker = None;
        }
        let base = BufferBlock {
            id: part.clone(),
            text: Default::default(),
            metadata: BlockMetadata {
                layout,
                node: (offset == 0).then(|| node.clone()),
                content_node: if offset == 0 { root.metadata.content_node.clone() } else { Some(node.id.clone()) },
                transcript_exchange: root.metadata.transcript_exchange.clone(),
                ..Default::default()
            },
        };
        let mut rendered = projection::reproject_message(
            &base, text, Some(MarkdownRole::Message), indent, width, &open.excerpts,
        )?;
        set_origin(&mut rendered, offset);
        if last {
            tail = rendered.message_tail.take().map(|tail| (part, tail));
        }
        if !last || !update.stream.open_fence() {
            syntax.extend(rendered.syntax);
        }
        actions.extend(rendered.action);
        blocks.push(rendered.block);
    }
    let entry = open.entry.get_mut(owner).context("missing message owner")?;
    for target in &previous.metadata.target {
        entry.target.remove(&target.id);
        open.action.remove(&target.id);
    }
    let old = TargetId(format!("{}:markdown-syntax", anchor.0));
    entry.syntax.remove(&old);
    open.syntax.remove(&old);
    open.syntax_done.remove(&old);
    open.syntax_in_flight.remove(&old);
    entry.message_tail.remove(&anchor);
    if let Some((part, tail)) = tail {
        entry.message_tail.insert(part, tail);
    }
    for (target, action) in actions {
        entry.target.insert(target.clone());
        open.action.insert(target, action);
    }
    for (target, job) in syntax {
        entry.syntax.insert(target.clone());
        open.syntax.insert(target, job);
    }
    entry.streams.insert(id.clone(), update.stream);
    if let Some(checklist) = entry.checklist_tail.as_mut()
        && checklist.after == anchor
    {
        checklist.after = blocks.last().expect("one active tail").id.clone();
    }
    let stable_parent = parent.is_empty() || previous.text.row_count() == blocks[0].text.row_count();
    Ok(Some(if blocks.len() == 1 && stable_parent {
        TranscriptChange::Block {
            block: Box::new(blocks.pop().expect("one active tail")),
        }
    } else {
        TranscriptChange::ReplaceFoldLeaf {
            owner: owner.to_owned(),
            anchor,
            parent,
            block: blocks,
        }
    }))
}

/// Keep selection coordinates relative to the authored message after asynchronous layout.
pub(super) fn set_origin(rendered: &mut projection::ProjectedMessage, offset: usize) {
    for job in rendered.syntax.values_mut() {
        job.origin = offset;
    }
    for segment in &mut rendered.block.metadata.markdown_segment {
        segment.source.start += offset;
        segment.source.end += offset;
        segment.cell = segment.cell.map(|cell| cell + offset);
    }
}
