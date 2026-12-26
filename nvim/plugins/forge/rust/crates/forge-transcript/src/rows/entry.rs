//! Assemble an entry's blocks and establish their fold relationships.

use std::collections::HashMap;

use forge_buffer::block::{BufferBlock, ContentLayout};
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::node::{NodeKind, NodeLifecycle, NodeState};
use forge_buffer::width::LayoutWidth;

use forge_markdown::markdown::MarkdownLink;
use forge_markdown::suggestion::RenderedSuggestion;

use crate::error::Result;
use crate::message::{MarkdownRole, MessageTail};
use crate::source_excerpt::{ExcerptCache, MarkdownSyntax, MessageBlock, SuggestionSource};
use crate::{blocks, nodes};

use super::{block_end, fold_heading};

/// Collect blocks at one layout width before installing them in a transcript.
pub(crate) struct EntryBlocks<'width> {
    width: LayoutWidth<'width>,
    margin: usize,
    blocks: Vec<BufferBlock>,
    notice_headings: Vec<(usize, usize)>,
    excerpts: &'width ExcerptCache,
    markdown: MarkdownResources,
}

/// Source targets and incremental rendering state produced alongside Markdown blocks.
#[derive(Default)]
pub(crate) struct MarkdownResources {
    /// Clickable links with exact displayed target ranges.
    pub(crate) links: Vec<MarkdownLink>,
    /// Verified edits displayed alongside the source text.
    pub(crate) suggestions: Vec<RenderedSuggestion>,
    /// Comparisons to retain for later pages and response reflow.
    pub(crate) suggestion_sources: HashMap<BlockId, Box<SuggestionSource>>,
    /// Unresolved syntax jobs keyed by their displayed target.
    pub(crate) syntax: HashMap<TargetId, MarkdownSyntax>,
    /// Mutable suffixes keyed by the message they extend.
    pub(crate) tails: HashMap<BlockId, MessageTail>,
}

/// The heading and margin of a section being assembled.
#[must_use]
pub(crate) struct Section {
    start: usize,
    indent: usize,
}

impl<'width> EntryBlocks<'width> {
    /// Start an empty entry at the supplied width.
    pub(crate) fn new(width: LayoutWidth<'width>, excerpts: &'width ExcerptCache) -> Self {
        Self {
            width,
            margin: 0,
            blocks: Vec::new(),
            notice_headings: Vec::new(),
            excerpts,
            markdown: MarkdownResources::default(),
        }
    }

    /// Get the width before accounting for section nesting.
    pub(crate) fn width(&self) -> LayoutWidth<'width> {
        self.width
    }

    /// Get the width available to the next block.
    pub(crate) fn content_width(&self) -> LayoutWidth<'width> {
        self.width.inset(self.margin)
    }

    /// Get the layout indent of the next block, including its marker column.
    pub(crate) fn indent(&self) -> usize {
        self.margin + 2
    }

    /// Get the next block position.
    pub(crate) fn len(&self) -> usize {
        self.blocks.len()
    }

    /// Check whether this entry has any blocks.
    pub(crate) fn is_empty(&self) -> bool {
        self.blocks.is_empty()
    }

    /// Edit a block just added to this entry.
    pub(crate) fn block_mut(&mut self, index: usize) -> &mut BufferBlock {
        &mut self.blocks[index]
    }

    /// Edit the last block when an entry contains one.
    pub(crate) fn last_mut(&mut self) -> Option<&mut BufferBlock> {
        self.blocks.last_mut()
    }

    /// Parse Markdown at the current indentation and record its actions and render state.
    pub(crate) fn markdown_block(
        &mut self,
        id: &str,
        text: &str,
        role: MarkdownRole,
        suggestion_prompt: Option<&str>,
    ) -> Result<BufferBlock> {
        let MessageBlock {
            block,
            link,
            syntax,
            tail,
            suggestion,
            suggestion_source,
        } = self.excerpts.render(
            id,
            text,
            role,
            self.content_width(),
            self.indent(),
            suggestion_prompt,
        )?;
        self.markdown.links.extend(link);
        self.markdown.suggestions.extend(suggestion);
        if let Some(source) = suggestion_source {
            self.markdown
                .suggestion_sources
                .insert(block.id.clone(), source);
        }
        if let Some(syntax) = syntax {
            self.markdown.syntax.insert(syntax.target.clone(), syntax);
        }
        if let Some(tail) = tail {
            self.markdown.tails.insert(block.id.clone(), tail);
        }
        Ok(block)
    }

    /// Draw and append Markdown without a suggestion target.
    pub(crate) fn markdown(&mut self, id: &str, text: &str, role: MarkdownRole) -> Result<()> {
        let block = self.markdown_block(id, text, role, None)?;
        self.push(block);
        Ok(())
    }

    /// Draw a plain heading and append it to the entry.
    pub(crate) fn literal(&mut self, id: &str, text: &str) -> Result<&mut BufferBlock> {
        let block = super::activity_literal(self.content_width(), BlockId(id.into()), text)?;
        self.push(block);
        Ok(self.blocks.last_mut().expect("just appended a block"))
    }

    /// Take collected Markdown resources after rendering.
    pub(crate) fn take_markdown(&mut self) -> MarkdownResources {
        std::mem::take(&mut self.markdown)
    }

    /// Append a block, supplying the default layout for unstyled content.
    pub(crate) fn push(&mut self, mut block: BufferBlock) {
        block_layout(&mut block);
        self.blocks.push(block);
    }

    /// Append a notice and preserve every wrapped heading row when its body folds.
    pub(crate) fn push_notice(&mut self, block: BufferBlock, heading_rows: usize) {
        if heading_rows > 1 {
            self.notice_headings.push((self.blocks.len(), heading_rows));
        }
        self.push(block);
    }

    /// Increase the layout inset while assembling a nested section.
    pub(crate) fn enter_indent(&mut self, indent: usize) {
        self.margin += indent;
    }

    /// Restore the previous layout inset.
    pub(crate) fn leave_indent(&mut self, indent: usize) {
        self.margin -= indent;
    }

    /// Add indentation to the blocks that were laid out for a narrower section.
    pub(crate) fn offset_layout(&mut self, start: usize, indent: usize) {
        for block in &mut self.blocks[start..] {
            block
                .metadata
                .layout
                .as_mut()
                .expect("entry block has a layout")
                .indent += indent;
        }
    }

    /// Start the body of a section whose heading has just been added.
    pub(crate) fn begin_section(&mut self, indent: usize) -> Section {
        self.enter_indent(indent);
        Section {
            start: self.blocks.len() - 1,
            indent,
        }
    }

    /// Close a section and link its heading to its last child.
    pub(crate) fn finish_section(
        &mut self,
        section: Section,
        identity: &str,
        closed: bool,
    ) -> &mut NodeState {
        self.leave_indent(section.indent);
        self.offset_layout(section.start + 1, section.indent / 2 * 2);
        self.fold(section.start, identity, closed, NodeKind::Group)
    }

    /// Finish an exchange fold, leaving a live heading unbounded when it has no body.
    pub(crate) fn finish_exchange(&mut self, section: Section, identity: &str, finished: bool) {
        let node = if !finished && self.blocks.len() == section.start + 1 {
            self.leave_indent(section.indent);
            fold_heading(
                &mut self.blocks[section.start],
                identity,
                true,
                NodeKind::Exchange,
                None,
            )
        } else {
            self.finish_section(section, identity, true)
        };
        node.kind = NodeKind::Exchange;
        node.lifecycle = if finished {
            NodeLifecycle::Settled
        } else {
            NodeLifecycle::Live
        };
    }

    /// Give the blocks from `start` to the current end their own fold.
    pub(crate) fn fold(
        &mut self,
        start: usize,
        identity: &str,
        closed: bool,
        kind: NodeKind,
    ) -> &mut NodeState {
        let selected = &self.blocks[start..];
        let has_body = kind == NodeKind::Tool
            || selected
                .iter()
                .map(|block| block.text.row_count())
                .sum::<usize>()
                >= 2;
        let end = has_body.then(|| block_end(selected.last().expect("fold has a heading")));
        fold_heading(&mut self.blocks[start], identity, closed, kind, end)
    }

    /// Finish event folds and connect the entry's nodes before installing its blocks.
    pub(crate) fn take(&mut self) -> Vec<BufferBlock> {
        let mut blocks = std::mem::take(&mut self.blocks);
        let mut headings = self.notice_headings.drain(..).peekable();
        for (index, block) in blocks.iter_mut().enumerate() {
            let heading_rows = headings
                .next_if(|(notice, _)| *notice == index)
                .map_or(1, |(_, rows)| rows);
            blocks::prepare_event(block, heading_rows);
        }
        nodes::link(&mut blocks);
        blocks
    }
}

pub(crate) fn block_layout(block: &mut BufferBlock) -> &mut ContentLayout {
    block.metadata.layout.get_or_insert(ContentLayout {
        indent: 2,
        marker: None,
        source_indent: 0,
    })
}
