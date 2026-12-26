use std::collections::HashMap;

use crate::entry_document::{EntryDocument, TranscriptChange};
use crate::error::{Context, Result};
use crate::message::{MarkdownRole, RenderedTail, TailEdit};
use crate::source_excerpt::{ExcerptCache, MarkdownSyntax};
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::width::WidthProfile;
use forge_buffer::{
    block::{BlockMetadata, BufferBlock},
    node::NodeKind,
};
use forge_markdown::markdown::stream::{MarkdownStream, MarkdownUpdate};
use forge_markdown::{markdown::MarkdownLink, suggestion::RenderedSuggestion};

/// Project one live message as an immutable prefix and editable Markdown tail.
#[derive(Default)]
pub(crate) struct MessageStreams {
    streams: HashMap<BlockId, MarkdownStream>,
    tails: HashMap<BlockId, RenderedTail>,
}

/// Buffer edits and, when a fragment is replaced, the editor resources to update.
pub(crate) enum StreamEdit {
    /// Advance the existing block while keeping its targets and syntax.
    Block(TranscriptChange),
    /// Replace a fragment and rebind targets and syntax to its new blocks.
    Fragments {
        /// Edit that installs the new fragments.
        change: TranscriptChange,
        /// Targets owned by the previous fragment.
        retired: Vec<TargetId>,
        /// Syntax job owned by the previous fragment.
        retired_syntax: TargetId,
        /// Links rendered with the new fragments.
        links: Vec<MarkdownLink>,
        /// Suggestion targets retained for editor actions.
        suggestions: Vec<RenderedSuggestion>,
        /// Syntax jobs for the new fragments.
        syntax: Vec<MarkdownSyntax>,
    },
}

impl MessageStreams {
    /// Retain the continuations captured during the entry's initial render.
    pub(crate) fn new(tails: HashMap<BlockId, RenderedTail>) -> Self {
        Self {
            streams: HashMap::new(),
            tails,
        }
    }

    /// Check whether the displayed message has independently managed fragments.
    pub(crate) fn contains(&self, id: &BlockId) -> bool {
        self.streams.contains_key(id)
    }

    /// Borrow the last rendered continuation for an existing block.
    pub(crate) fn tail(&self, id: &BlockId) -> Option<&RenderedTail> {
        self.tails.get(id)
    }

    /// Advance the continuation when an append keeps an existing block layout.
    pub(crate) fn tail_mut(&mut self, id: &BlockId) -> Option<&mut RenderedTail> {
        self.tails.get_mut(id)
    }

    /// Replace or retire the continuation after rendering the whole block.
    pub(crate) fn set_tail(&mut self, id: BlockId, tail: Option<RenderedTail>) {
        if let Some(tail) = tail {
            self.tails.insert(id, tail);
        } else {
            self.tails.remove(&id);
        }
    }

    /// Split a fenced response into independently editable fragments.
    pub(crate) fn begin(
        &mut self,
        transcript: &EntryDocument,
        id: &BlockId,
        source: &str,
        width: &WidthProfile,
        excerpts: &mut ExcerptCache,
    ) -> Result<Option<StreamEdit>> {
        if !source.contains("```") && !source.contains("~~~") {
            return Ok(None);
        }
        let Some(update) = MarkdownStream::default()
            .update(source, 0)
            .filter(|update| update.has_fence)
        else {
            return Ok(None);
        };
        self.replace(transcript, id, source, update, width, excerpts)
    }

    /// Advance the active fragment and keep its completed siblings when possible.
    pub(crate) fn extend(
        &mut self,
        transcript: &EntryDocument,
        id: &BlockId,
        source: &str,
        append_from: usize,
        width: &WidthProfile,
        excerpts: &mut ExcerptCache,
    ) -> Result<Option<StreamEdit>> {
        let Some(stream) = self.streams.get_mut(id) else {
            if source[append_from..].contains(['`', '~']) {
                return self.begin(transcript, id, source, width, excerpts);
            }
            return Ok(None);
        };
        let active = fragment(id, stream.start());
        let previous = transcript
            .document
            .block(&active)
            .context("missing Markdown tail")?;
        if let Some(next) = stream.append_prose(source, append_from)
            && let Some(tail) = self.tails.get_mut(&active)
            && let TailEdit::Replace(block) = tail.append(
                previous,
                &source[stream.start()..],
                append_from - stream.start(),
                width,
            )?
        {
            *stream = next;
            return Ok(Some(StreamEdit::Block(TranscriptChange::Block { block })));
        }
        if let Some((next, block)) = stream.extend_code(source, append_from, previous)? {
            *stream = next;
            return Ok(Some(StreamEdit::Block(TranscriptChange::Block {
                block: Box::new(block),
            })));
        }
        let Some(update) = stream.update(source, append_from) else {
            return Ok(None);
        };
        self.replace(transcript, id, source, update, width, excerpts)
    }

    /// Replace the former tail and publish newly sealed siblings in the same document edit.
    fn replace(
        &mut self,
        transcript: &EntryDocument,
        id: &BlockId,
        source: &str,
        update: MarkdownUpdate,
        width: &WidthProfile,
        excerpts: &mut ExcerptCache,
    ) -> Result<Option<StreamEdit>> {
        let mut links = Vec::new();
        let mut suggestions = Vec::new();
        let mut syntax = Vec::new();
        let mut tail = None;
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
            excerpts.register_fragment(&part, id);
            let mut rendered = excerpts
                .render_message(
                    &base,
                    text,
                    Some(MarkdownRole::Message),
                    indent,
                    width,
                    None,
                )?
                .at_message_offset(offset);
            if last {
                tail = rendered
                    .tail
                    .take()
                    .map(|tail| (part, RenderedTail::capture(&rendered.block, width, tail)));
            }
            if !last || !update.stream.open_fence() {
                syntax.extend(rendered.syntax);
            }
            links.extend(rendered.link);
            suggestions.extend(rendered.suggestion);
            blocks.push(rendered.block);
        }
        let stable_parent =
            parent.is_empty() || previous.text.row_count() == blocks[0].text.row_count();
        let change = if blocks.len() == 1 && stable_parent {
            TranscriptChange::Block {
                block: Box::new(blocks.pop().expect("one active tail")),
            }
        } else {
            TranscriptChange::ReplaceFoldLeaf {
                entry_id: transcript
                    .entry_for_block(id)
                    .context("missing message entry")?
                    .to_owned(),
                anchor: anchor.clone(),
                parent,
                block: blocks,
            }
        };
        let retired = previous
            .metadata
            .target
            .iter()
            .map(|target| target.id.clone())
            .collect();
        let retired_syntax = TargetId(format!("{}:markdown-syntax", anchor.0));
        self.tails.remove(&anchor);
        if let Some((part, tail)) = tail {
            self.tails.insert(part, tail);
        }
        self.streams.insert(id.clone(), update.stream);
        Ok(Some(StreamEdit::Fragments {
            change,
            retired,
            retired_syntax,
            links,
            suggestions,
            syntax,
        }))
    }
}

/// Name a continuation by its authored byte position, independent of wrapping and syntax.
fn fragment(message: &BlockId, offset: usize) -> BlockId {
    if offset == 0 {
        message.clone()
    } else {
        BlockId(format!("{}:markdown:{offset}", message.0))
    }
}
