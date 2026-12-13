use crate::document::{TranscriptChange, TranscriptDocument};
use crate::error::{Context, Result};
use forge_buffer::identity::BlockId;
use forge_buffer::{
    block::{BlockMetadata, BufferBlock},
    node::NodeKind,
};
use forge_markdown::markdown::stream::MarkdownUpdate;

/// Name a continuation by its authored byte position, independent of wrapping and syntax.
pub fn fragment(message: &BlockId, offset: usize) -> BlockId {
    if offset == 0 {
        message.clone()
    } else {
        BlockId(format!("{}:markdown:{offset}", message.0))
    }
}
/// Replace the former tail and publish newly sealed siblings in the same document edit.
pub fn replace(
    transcript: &TranscriptDocument,
    owner: &str,
    id: &BlockId,
    source: &str,
    update: &MarkdownUpdate,
    mut render: impl FnMut(BufferBlock, &str, usize, usize, bool) -> Result<BufferBlock>,
) -> Result<Option<TranscriptChange>> {
    let Some(root) = transcript.document.block(id) else {
        return Ok(None);
    };
    let Some(node) = root
        .metadata
        .node
        .as_ref()
        .filter(|node| node.kind == NodeKind::Message)
    else {
        return Ok(None);
    };
    let anchor = fragment(id, update.ranges[0].start);
    let previous = transcript
        .document
        .block(&anchor)
        .context("missing Markdown fragment")?;
    let mut parent = Vec::new();
    if let Some(fold) = &node.parent {
        let Some(section) = fold.0.strip_suffix(":exchange") else {
            return Ok(None);
        };
        let heading = BlockId(format!("{section}:summary"));
        if !transcript.document.block(&heading).is_some_and(|block| {
            block
                .metadata
                .fold
                .iter()
                .any(|range| range.id == *fold && range.end.block == anchor)
        }) {
            return Ok(None);
        }
        parent.push(heading);
    }
    let mut blocks = Vec::new();
    let indent = root
        .metadata
        .layout
        .as_ref()
        .map_or(2, |layout| layout.indent);
    let trim = root
        .metadata
        .layout
        .as_ref()
        .is_some_and(|layout| layout.marker.is_some());
    for range in &update.ranges {
        let last = range.end == source.len();
        let offset = range.start;
        let raw = &source[range.clone()];
        let text = if trim && last {
            raw.trim_end_matches(['\r', '\n'])
        } else {
            raw
        };
        let part = fragment(id, offset);
        let mut layout = root.metadata.layout.clone();
        if offset != 0
            && let Some(layout) = &mut layout
        {
            layout.marker = None;
        }
        let base = BufferBlock {
            id: part.clone(),
            text: Default::default(),
            metadata: BlockMetadata {
                layout,
                node: (offset == 0).then(|| node.clone()),
                content_node: if offset == 0 {
                    root.metadata.content_node.clone()
                } else {
                    Some(node.id.clone())
                },
                transcript_exchange: root.metadata.transcript_exchange.clone(),
                ..Default::default()
            },
        };
        blocks.push(render(base, text, indent, offset, last)?);
    }
    let stable_parent =
        parent.is_empty() || previous.text.row_count() == blocks[0].text.row_count();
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
