use std::collections::HashMap;

use crate::transcript::TranscriptRenderer;
use anyhow::{Context, Result};
use forge_buffer::block::{
    BlockAnchor, BlockMetadata, BufferBlock, Conceal, Decoration, FoldRange, TargetRange,
    TextPosition, TextRange,
};
use forge_buffer::node::{NodeDisplay, NodeKind, NodeLifecycle};
use forge_buffer::text::BufferText;
use forge_buffer::width::WidthProfile;
use forge_buffer::{
    block::{ContentLayout, TextChunk},
    identity::{BlockId, FoldId},
    node::NodeState,
    width::LayoutWidth,
};
use forge_markdown::markdown::{MarkdownLink, RenderedMarkdown};
use forge_markdown::markdown::{MarkdownRenderer, MarkdownSourceTail, MarkdownSuffixReplacement};

/// Choose the Markdown treatment before measuring the prose.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum MarkdownRole {
    Response,
    Commentary,
    Message,
    Detail,
    Comment,
}

impl MarkdownRole {
    /// Keep provisional and ungrouped final prose plain until the exchange places it.
    pub fn activity(message: &forge_exchange::turn::Message, grouped: bool) -> Self {
        if message.role().is_none()
            || (!grouped && message.delivery() == forge_exchange::turn::MessageDelivery::Final)
        {
            Self::Message
        } else {
            Self::Commentary
        }
    }
}

/// Render the authored message at its current margin before projecting source attachments.
pub fn render(
    block_id: BlockId,
    text: &str,
    role: MarkdownRole,
    width: LayoutWidth<'_>,
    math: Option<&HashMap<String, String>>,
) -> Result<RenderedMarkdown> {
    let renderer = TranscriptRenderer::new(width)?.with_math(math);
    let rendered = match role {
        MarkdownRole::Response => renderer.response(block_id, text)?,
        MarkdownRole::Commentary => renderer.commentary(block_id, text)?,
        MarkdownRole::Message => {
            let mut rendered = renderer.render_markdown(block_id, text)?;
            rendered.block.metadata.markdown = true;
            rendered
        }
        MarkdownRole::Detail | MarkdownRole::Comment => match math {
            Some(math) => forge_markdown::markdown::MarkdownRenderer::render_with_math(
                block_id, text, width, math,
            )?,
            None => forge_markdown::markdown::MarkdownRenderer::render(block_id, text, width)?,
        },
    };
    Ok(rendered)
}

/// Apply the role marker and lifecycle after resolving source attachments.
pub fn assign_role(rendered: &mut RenderedMarkdown, id: &str, role: MarkdownRole) {
    if matches!(role, MarkdownRole::Comment) {
        rendered.block.metadata.layout = Some(ContentLayout {
            indent: 4,
            marker: Some(TextChunk {
                text: "◦".into(),
                capture: "Normal".into(),
            }),
            source_indent: 0,
        });
    }
    let mut node = NodeState::new(
        FoldId(id.into()),
        if matches!(role, MarkdownRole::Commentary) {
            NodeKind::Thought
        } else {
            NodeKind::Message
        },
        NodeDisplay::Full,
    );
    if matches!(role, MarkdownRole::Response) {
        node.lifecycle = NodeLifecycle::Live;
    }
    rendered.block.metadata.node = Some(node);
}

/// Reuse a previous message's placement and repair a thought fold after the text changes.
pub fn replace(
    previous: &BufferBlock,
    block: &mut BufferBlock,
    width: &WidthProfile,
) -> Result<()> {
    block.metadata.layout = previous.metadata.layout.clone();
    if let Some(layout) = &mut block.metadata.layout {
        layout.source_indent = 0;
    }
    crate::layout::materialize(block)?;
    block.metadata.node = previous.metadata.node.clone();
    block
        .metadata
        .transcript_exchange
        .clone_from(&previous.metadata.transcript_exchange);
    block.metadata.content_node = previous.metadata.content_node.clone();
    if previous
        .metadata
        .node
        .as_ref()
        .is_some_and(|node| node.kind == NodeKind::Thought)
    {
        block.metadata.fold = previous.metadata.fold.clone();
        for fold in &mut block.metadata.fold {
            if fold.end.block == previous.id {
                fold.end.position = TextPosition {
                    row: block.text.row_count(),
                    column: 0,
                };
            }
        }
    }
    prepare(block, width)
}

/// Combine the sealed prefix with a rendered suffix only when no decorations straddle the cut.
pub fn replace_suffix(
    previous: &BufferBlock,
    replacement: MarkdownSuffixReplacement,
    width: &WidthProfile,
) -> Result<Option<(BufferBlock, Vec<MarkdownLink>)>> {
    let cut = TextPosition {
        row: replacement.start_row,
        column: 0,
    };
    let metadata = &previous.metadata;
    if cut.row >= previous.text.row_count()
        || !metadata.visible_decoration.is_empty()
        || !metadata.source_highlight.is_empty()
        || !metadata.source_overlay.is_empty()
        || !metadata.conceal.is_empty()
        || metadata
            .target
            .iter()
            .any(|target| target.range.start < cut && target.range.end > cut)
        || metadata
            .decoration
            .iter()
            .any(|span| span.range.start < cut && span.range.end > cut)
    {
        return Ok(None);
    }
    let suffix = replacement.suffix;
    let mut block = suffix.block;
    block.metadata.markdown = metadata.markdown;
    block.metadata.layout = metadata.layout.clone();
    if let Some(layout) = &mut block.metadata.layout {
        layout.source_indent = 0;
    }
    crate::layout::materialize(&mut block)?;
    let mut next = previous.clone();
    next.text = previous.text.replace_tail(cut.row, block.text)?;
    let shift = |range: &mut TextRange| {
        range.start.row += cut.row;
        range.end.row += cut.row;
    };
    next.metadata
        .target
        .retain(|target| target.range.end <= cut);
    next.metadata
        .target
        .extend(block.metadata.target.into_iter().map(|mut target| {
            shift(&mut target.range);
            target
        }));
    next.metadata
        .decoration
        .retain(|span| span.range.end <= cut);
    next.metadata
        .decoration
        .extend(block.metadata.decoration.into_iter().map(|mut span| {
            shift(&mut span.range);
            span
        }));
    next.metadata
        .decoration
        .sort_by_key(|span| (span.range.start, span.range.end, span.priority));
    next.metadata
        .markdown_segment
        .retain(|item| item.display.end <= cut);
    next.metadata
        .markdown_segment
        .extend(block.metadata.markdown_segment.into_iter().map(|mut item| {
            shift(&mut item.display);
            item
        }));
    prepare(&mut next, width)?;
    Ok(Some((next, suffix.link)))
}

/// Certify a message's byte-identical append path or its last sealed Markdown boundary.
pub struct MessageTail {
    offset: usize,
    trim_newlines: bool,
    trailing_newlines: usize,
    printable_ascii: bool,
    sealed_fold: Option<TextPosition>,
    source: Option<MarkdownSourceTail>,
    plain: bool,
}

pub enum TailEdit {
    Reparse,
    Unchanged,
    Replace(Box<BufferBlock>),
}

impl MessageTail {
    /// Get the stable preview boundary certified for subsequent appends.
    pub fn sealed_fold(&self) -> Option<TextPosition> {
        self.sealed_fold
    }

    /// Record the proof needed for a later append to reuse displayed text.
    pub fn record_projection(
        text: &str,
        trim_newlines: bool,
        source: Option<MarkdownSourceTail>,
    ) -> Option<Self> {
        let plain = MarkdownRenderer::transcript_identity(text);
        (plain || source.is_some()).then(|| Self {
            offset: text.len(),
            trim_newlines,
            trailing_newlines: text.len() - text.trim_end_matches('\n').len(),
            printable_ascii: always_printable_ascii(text),
            sealed_fold: None,
            source,
            plain,
        })
    }

    /// Reparse only the last top-level block if Markdown dependencies still allow that splice.
    pub fn resolve_source(
        &self,
        previous: &BufferBlock,
        source: &str,
        append: &forge_exchange::MessageAppend,
        width: &WidthProfile,
    ) -> Result<Option<(MarkdownSuffixReplacement, Self)>> {
        let Some(tail) = self.source else {
            return Ok(None);
        };
        if append.offset != self.offset || source.get(append.offset..) != Some(append.text.as_str())
        {
            return Ok(None);
        }
        let trimmed = if self.trim_newlines {
            source.trim_end_matches(['\r', '\n'])
        } else {
            source
        };
        let Some((replacement, tail)) = tail.reparse_projected(
            previous.id.clone(),
            trimmed,
            crate::heading::heading_width(width, previous),
        )?
        else {
            return Ok(None);
        };
        Ok(
            Self::record_projection(source, self.trim_newlines, Some(tail))
                .map(|next| (replacement, next)),
        )
    }

    /// Append bytes directly when the full authored message still projects identically.
    pub fn append(
        &mut self,
        previous: &BufferBlock,
        append: &forge_exchange::MessageAppend,
        width: &WidthProfile,
    ) -> Result<TailEdit> {
        self.append_at(previous, append, 0, width)
    }

    /// Extend an independent paragraph at its original message offset.
    pub fn append_at(
        &mut self,
        previous: &BufferBlock,
        append: &forge_exchange::MessageAppend,
        start_offset: usize,
        width: &WidthProfile,
    ) -> Result<TailEdit> {
        if !self.plain
            || append.offset.checked_sub(start_offset) != Some(self.offset)
            || previous.text.row_count() == 0
        {
            return Ok(TailEdit::Reparse);
        }
        let continuation = self.offset != 0 && self.trailing_newlines == 0;
        let candidate = if continuation {
            append.text.trim_start_matches([' ', '\t'])
        } else {
            &append.text
        };
        if !MarkdownRenderer::transcript_identity(candidate) {
            return Ok(TailEdit::Reparse);
        }
        let Some(offset) = self.offset.checked_add(append.text.len()) else {
            return Ok(TailEdit::Reparse);
        };
        let delta = if self.trim_newlines {
            append.text.trim_end_matches('\n')
        } else {
            &append.text
        };
        if delta.is_empty() {
            self.offset = offset;
            self.trailing_newlines += append.text.len();
            return Ok(TailEdit::Unchanged);
        }

        // Match the source's physical rows and the existing layout padding.
        let rows = previous.text.row_count();
        let padding = " ".repeat(
            previous
                .metadata
                .layout
                .as_ref()
                .map_or(0, |layout| layout.source_indent),
        );
        let after_newline = self.trim_newlines && self.trailing_newlines != 0;
        let start = if after_newline { rows } else { rows - 1 };
        let mut lines = delta.split('\n');
        let first_delta = lines.next().expect("nonempty append");
        let blank_count = if after_newline {
            self.trailing_newlines - 1 + usize::from(self.offset == self.trailing_newlines)
        } else {
            0
        };
        let tail = BufferText::from_row_parts(
            std::iter::repeat_n([padding.as_str(), ""], blank_count)
                .chain(std::iter::once([
                    if after_newline { padding.as_str() } else { "" },
                    first_delta,
                ]))
                .chain(lines.map(|line| [padding.as_str(), line])),
        )?;
        let text = if after_newline {
            previous.text.replace_tail(start, tail)?
        } else {
            previous.text.append_to_last_row(tail)?
        };
        let mut block = BufferBlock {
            id: previous.id.clone(),
            text,
            metadata: previous.metadata.clone(),
        };

        // Translate whole-block styles and preserve any sealed preview boundary.
        let end = TextPosition {
            row: block.text.row_count(),
            column: 0,
        };
        let old_end = TextPosition {
            row: rows,
            column: 0,
        };
        for decoration in &mut block.metadata.decoration {
            if decoration.range.end == old_end {
                decoration.range.end = end;
            }
        }
        let printable_ascii = self.printable_ascii && always_printable_ascii(&append.text);
        let mut stable_preview = false;
        for fold in &mut block.metadata.fold {
            if fold.end.block == block.id && fold.end.position == old_end {
                fold.end.position = end;
            }
            stable_preview |= block.metadata.node.as_ref().is_some_and(|node| {
                node.kind == NodeKind::Message
                    && node.id == fold.id
                    && (start > fold.start.row
                        || (start == fold.start.row
                            && (printable_ascii || self.sealed_fold == Some(fold.start))))
            });
        }
        if !stable_preview {
            self.sealed_fold = prepare_preview(&mut block, width)?;
        }
        self.offset = offset;
        self.printable_ascii = printable_ascii;
        self.trailing_newlines = append.text.len() - append.text.trim_end_matches('\n').len();
        Ok(TailEdit::Replace(Box::new(block)))
    }
}

/// A printable ASCII word only grows in display width when its text is extended.
fn always_printable_ascii(text: &str) -> bool {
    text.bytes()
        .all(|byte| byte == b'\n' || (b' '..=b'~').contains(&byte))
}

/// Marks long prompts and final responses with the source boundary after three display rows.
pub fn prepare(block: &mut BufferBlock, width: &WidthProfile) -> Result<()> {
    prepare_preview(block, width)?;
    if let Some(node) = &block.metadata.node
        && node.kind == NodeKind::Message
        && node.more
        && block.metadata.fold.is_empty()
    {
        if block.text.row_count() == 0 {
            block.text = BufferText::from_rows([""])?;
        }
        let rows = block.text.row_count();
        block.metadata.fold.push(FoldRange {
            id: node.id.clone(),
            start: TextPosition {
                row: rows - 1,
                column: block.text.row(rows - 1).unwrap_or_default().len(),
            },
            end: BlockAnchor {
                block: block.id.clone(),
                position: TextPosition {
                    row: rows,
                    column: 0,
                },
            },
            closed: node.default_display == NodeDisplay::Preview,
            heading_start: Some(BlockAnchor {
                block: block.id.clone(),
                position: TextPosition { row: 0, column: 0 },
            }),
            collapsed_suffix: None,
            collapse_children: false,
            expand_children: false,
            heading_marker: false,
        });
        super::transcript::TranscriptRenderer::fold_marker(block);
    }
    Ok(())
}

fn prepare_preview(block: &mut BufferBlock, width: &WidthProfile) -> Result<Option<TextPosition>> {
    let Some(node) = &block.metadata.node else {
        return Ok(None);
    };
    if node.kind != NodeKind::Message
        || (node.default_display != NodeDisplay::Preview
            && node.lifecycle != NodeLifecycle::Live
            && !node.more)
    {
        return Ok(None);
    }
    let identity = node.id.clone();
    let closed = node.default_display == NodeDisplay::Preview;
    block.metadata.fold.retain(|fold| fold.id != identity);
    let mut remaining = 3;
    let mut boundary = None;
    for row in 0..block.text.row_count() {
        if remaining == 0 {
            boundary = Some((TextPosition { row, column: 0 }, true));
            break;
        }
        let skip = block
            .metadata
            .conceal
            .iter()
            .filter(|conceal| {
                conceal.range.start == TextPosition { row, column: 0 }
                    && conceal.range.end.row == row
            })
            .map(|conceal| conceal.range.end.column)
            .max()
            .unwrap_or(0);
        let preview = width.wrapped_row_preview(&block.text, row, skip, remaining)?;
        remaining -= preview.rows;
        if preview.more {
            boundary = Some((
                TextPosition {
                    row,
                    column: preview.end,
                },
                preview.stable,
            ));
            break;
        }
    }
    if let Some((start, stable)) = boundary {
        // Keep a nested comparison wholly inside or outside the message preview.
        let start = block
            .metadata
            .fold
            .iter()
            .filter(|fold| {
                fold.end.block == block.id && fold.start <= start && start < fold.end.position
            })
            .map(|fold| TextPosition {
                row: fold.start.row.max(1),
                column: 0,
            })
            .min()
            .unwrap_or(start);
        block.metadata.fold.insert(
            0,
            FoldRange {
                id: identity,
                start,
                end: BlockAnchor {
                    block: block.id.clone(),
                    position: TextPosition {
                        row: block.text.row_count(),
                        column: 0,
                    },
                },
                closed,
                heading_start: Some(BlockAnchor {
                    block: block.id.clone(),
                    position: TextPosition { row: 0, column: 0 },
                }),
                collapsed_suffix: None,
                collapse_children: false,
                expand_children: false,
                heading_marker: false,
            },
        );
        super::transcript::TranscriptRenderer::fold_marker(block);
        return Ok(stable.then_some(start));
    }
    Ok(None)
}

/// Collapses a response after it leaves the retained recent-response window.
pub fn settle(block: &mut BufferBlock) {
    if let Some(node) = &mut block.metadata.node
        && node.kind == NodeKind::Message
        && node.lifecycle == NodeLifecycle::Live
    {
        node.lifecycle = NodeLifecycle::Settled;
        if let Some(fold) = block
            .metadata
            .fold
            .iter_mut()
            .find(|fold| fold.id == node.id)
        {
            node.default_display = NodeDisplay::Preview;
            node.resolve(None);
            fold.closed = true;
        }
    }
}

/// Project a message or event preview without changing the full source.
///
/// Response previews omit trailing blank rows but keep at least one row for the fold marker.
pub fn project(
    source: &BufferBlock,
    node: &forge_buffer::node::NodeState,
    expanded: Option<bool>,
) -> Result<BufferBlock> {
    let mut node = node.clone();
    node.resolve(expanded);
    let metadata = &source.metadata;
    let (text, end) = match metadata.fold.iter().find(|fold| fold.id == node.id) {
        Some(fold) if node.display != NodeDisplay::Full => {
            let (text, end) = preview_text(source, fold.start)?;
            node.loaded_rows = text.row_count();
            node.loaded_bytes = text.byte_count();
            node.more = true;
            (text, Some(end))
        }
        _ => (source.text.clone(), None),
    };

    // Build the projected metadata once, after the visible range is known.
    let mut fold = metadata.fold.clone();
    if end.is_some() {
        fold.retain(|range| range.id == node.id);
        fold[0].start = TextPosition { row: 0, column: 0 };
        fold[0].end.position = TextPosition {
            row: text.row_count(),
            column: 0,
        };
        fold[0].closed = true;
        fold[0].heading_start = None;
    } else if node.display == NodeDisplay::Full {
        for fold in &mut fold {
            fold.closed = false;
        }
    }
    let clip = |range: &TextRange| match end {
        Some(end) => {
            let clipped_end = range.end.min(end);
            (range.start < clipped_end).then_some(TextRange {
                start: range.start,
                end: clipped_end,
            })
        }
        None => Some(range.clone()),
    };
    let decorations = |decoration: &[Decoration]| {
        decoration
            .iter()
            .filter_map(|item| {
                Some(Decoration {
                    range: clip(&item.range)?,
                    capture: item.capture.clone(),
                    priority: item.priority,
                })
            })
            .collect()
    };
    Ok(BufferBlock {
        id: source.id.clone(),
        text,
        metadata: BlockMetadata {
            markdown_segment: metadata
                .markdown_segment
                .iter()
                .filter_map(|item| item.clipped(end))
                .collect(),
            thought: metadata.thought.iter().filter_map(clip).collect(),
            prompt_input_id: metadata.prompt_input_id.clone(),
            change_scope: metadata.change_scope.clone(),
            transcript_exchange: metadata.transcript_exchange.clone(),
            diff_question_anchor: metadata.diff_question_anchor.clone(),
            diff_question_file: metadata.diff_question_file.clone(),
            source_anchor: metadata.source_anchor.clone(),
            status: metadata.status.clone(),
            node: Some(node),
            content_node: metadata.content_node.clone(),
            section: metadata.section.clone(),
            collapse: metadata.collapse.clone(),
            layout: metadata.layout.clone(),
            marker_highlight: metadata.marker_highlight.clone(),
            markdown: metadata.markdown,
            target: metadata
                .target
                .iter()
                .filter_map(|item| {
                    Some(TargetRange {
                        range: clip(&item.range)?,
                        id: item.id.clone(),
                    })
                })
                .collect(),
            decoration: decorations(&metadata.decoration),
            visible_decoration: decorations(&metadata.visible_decoration),
            source_highlight: decorations(&metadata.source_highlight),
            conceal: metadata
                .conceal
                .iter()
                .filter_map(|item| {
                    Some(Conceal {
                        range: clip(&item.range)?,
                        replacement: item.replacement.clone(),
                        line: item.line,
                        priority: item.priority,
                    })
                })
                .collect(),
            source_overlay: metadata
                .source_overlay
                .iter()
                .filter(|item| end.is_none_or(|end| item.range.end <= end))
                .cloned()
                .collect(),
            editable_region: metadata.editable_region.clone(),
            fold,
            gutter: metadata
                .gutter
                .iter()
                .filter(|item| end.is_none_or(|end| item.position < end))
                .cloned()
                .collect(),
        },
    })
}

fn preview_text(source: &BufferBlock, mut end: TextPosition) -> Result<(BufferText, TextPosition)> {
    let mut rows = source.text.slice(0..end.row)?;
    let final_prefix = (end.column > 0)
        .then(|| {
            source
                .text
                .row_prefix(end.row, end.column)
                .context("message preview boundary is outside its source")
        })
        .transpose()?;
    if let Some(prefix) = &final_prefix {
        rows.push(prefix.as_ref());
    }
    if source
        .metadata
        .layout
        .as_ref()
        .and_then(|layout| layout.marker.as_ref())
        .is_some_and(|marker| marker.capture == "ForgeHarnessResponse")
    {
        while rows.len() > 1 && rows.last().is_some_and(|row| row.trim().is_empty()) {
            rows.pop();
            end = TextPosition {
                row: rows.len(),
                column: 0,
            };
        }
    }
    Ok((BufferText::from_rows(rows)?, end))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn row_append_patch_matches_editor_recording() -> Result<()> {
        use forge_buffer::document::BufferDocument;
        use forge_buffer::identity::{DocumentId, DocumentRevision};
        use forge_buffer::patch::apply_reference;

        let original = BufferBlock {
            id: BlockId("message".into()),
            text: BufferText::from_rows(["λ"])?,
            metadata: Default::default(),
        };
        let mut next = original.clone();
        next.text = original
            .text
            .append_to_last_row(BufferText::from_rows(["🦀", "next"])?)?;
        let identity = DocumentId("row-append".into());
        let mut document = BufferDocument::new(identity.clone(), vec![original])?;
        let patch = document
            .edit(0..1, vec![next])?
            .expect("message text changed");
        assert_eq!(
            apply_reference(&identity, DocumentRevision(0), &["λ".into()], &patch)?,
            ["λ🦀", "next"]
        );
        forge_protocol_fixtures::assert_matches_recording(
            "buffer-row-append.json",
            &serde_json::to_value(&patch.text_edit)?,
        );
        Ok(())
    }

    #[test]
    fn mapped_markdown_matches_editor_recording() -> Result<()> {
        let width = WidthProfile {
            columns: 15,
            ..WidthProfile::default()
        };
        let block = TranscriptRenderer::new(&width)?
            .response(
                BlockId("mapped-table".into()),
                "| A | B |\n| --- | --- |\n| red | one two |",
            )?
            .block;
        forge_protocol_fixtures::assert_matches_recording(
            "mapped-markdown.json",
            &serde_json::to_value(block)?,
        );
        Ok(())
    }

    #[test]
    fn response_preview_ends_on_nonblank_text() -> Result<()> {
        let width = WidthProfile::default();
        let renderer = TranscriptRenderer::new(&width)?;
        for (text, expected) in [
            ("First\nSecond\n\nFourth", &["First", "Second"][..]),
            ("First\n\n   \nFourth", &["First"][..]),
            ("First\n\nThird\nFourth", &["First", "", "Third"][..]),
            (
                "First\nSecond\nThird\nFourth",
                &["First", "Second", "Third"][..],
            ),
            ("\n\n\nFourth", &[""][..]),
        ] {
            let mut source = renderer.response(BlockId("response".into()), text)?.block;
            let mut node = NodeState::new(
                FoldId("response".into()),
                NodeKind::Message,
                NodeDisplay::Full,
            );
            node.lifecycle = NodeLifecycle::Live;
            source.metadata.node = Some(node.clone());
            prepare(&mut source, &width)?;
            let preview = project(&source, &node, Some(false))?;
            preview.validate()?;
            assert_eq!(preview.text.wire_rows(), expected, "{text:?}");
            let preview_node = preview.metadata.node.context("preview node is missing")?;
            assert_eq!(preview_node.loaded_rows, expected.len());
            assert!(preview_node.more);
            let expanded = project(&source, &node, Some(true))?;
            assert_eq!(expanded.text, source.text);
        }
        Ok(())
    }

    #[test]
    fn message_preview_clips_annotations_and_retains_node_identity() -> Result<()> {
        use forge_buffer::block::{Gutter, MarkdownSegment, SourceOverlay, TextChunk};
        use forge_buffer::identity::TargetId;

        let width = WidthProfile::default();
        let mut source = TranscriptRenderer::new(&width)?
            .response(
                BlockId("annotation-preview".into()),
                "first\nsecond\nthird\nfourth",
            )?
            .block;
        let id = FoldId("annotation-preview".into());
        let mut node = NodeState::new(id.clone(), NodeKind::Message, NodeDisplay::Preview);
        node.generation = 7;
        source.metadata.node = Some(node.clone());
        prepare(&mut source, &width)?;
        let point = |row, column| TextPosition { row, column };
        let crossing = TextRange {
            start: point(2, 0),
            end: point(3, 1),
        };
        let hidden = TextRange {
            start: point(3, 0),
            end: point(3, 1),
        };
        source.metadata.markdown_segment = vec![
            MarkdownSegment {
                display: TextRange {
                    start: point(2, 0),
                    end: point(2, 5),
                },
                source: 13..18,
                cell: Some(13),
                join: " ".into(),
            },
            MarkdownSegment {
                display: hidden.clone(),
                source: 19..20,
                cell: Some(13),
                join: " ".into(),
            },
        ];
        source.metadata.target = vec![
            TargetRange {
                id: TargetId("crossing".into()),
                range: crossing.clone(),
            },
            TargetRange {
                id: TargetId("hidden".into()),
                range: hidden.clone(),
            },
        ];
        source.metadata.visible_decoration = vec![
            Decoration {
                range: crossing.clone(),
                capture: "Visible".into(),
                priority: 10,
            },
            Decoration {
                range: hidden.clone(),
                capture: "Hidden".into(),
                priority: 10,
            },
        ];
        let overlay = |range| SourceOverlay {
            range,
            text: "hint".into(),
            capture: "Hint".into(),
            priority: 10,
        };
        source.metadata.source_overlay = vec![
            overlay(TextRange {
                start: point(0, 0),
                end: point(0, 1),
            }),
            overlay(hidden),
        ];
        let gutter = |position| Gutter {
            position,
            placement: Default::default(),
            chunk: vec![TextChunk {
                text: "hint".into(),
                capture: "Hint".into(),
            }],
            priority: 10,
        };
        source.metadata.gutter = vec![gutter(point(1, 0)), gutter(point(3, 0))];

        let preview = project(&source, &node, Some(false))?;
        preview.validate()?;
        assert_eq!(preview.metadata.target.len(), 1);
        assert_eq!(preview.metadata.target[0].id, TargetId("crossing".into()));
        assert_eq!(preview.metadata.target[0].range.end, point(3, 0));
        assert_eq!(preview.metadata.visible_decoration.len(), 1);
        assert_eq!(
            preview.metadata.visible_decoration[0].range.end,
            point(3, 0)
        );
        assert_eq!(
            preview.metadata.source_overlay,
            source.metadata.source_overlay[..1]
        );
        assert_eq!(preview.metadata.gutter, source.metadata.gutter[..1]);
        assert_eq!(
            preview.metadata.markdown_segment,
            source.metadata.markdown_segment[..1]
        );
        assert_eq!(preview.metadata.fold[0].end.position, point(3, 0));
        let projected_node = preview.metadata.node.unwrap();
        assert_eq!(projected_node.id, id);
        assert_eq!(projected_node.generation, 7);
        assert_eq!(projected_node.loaded_rows, 3);

        let expanded = project(&source, &node, Some(true))?;
        expanded.validate()?;
        assert_eq!(expanded.metadata.target, source.metadata.target);
        assert_eq!(
            expanded.metadata.source_overlay,
            source.metadata.source_overlay
        );
        assert_eq!(
            expanded.metadata.markdown_segment,
            source.metadata.markdown_segment
        );
        assert_eq!(source.metadata.target[0].range, crossing);
        Ok(())
    }

    /// Keep the existing preview boundary for user prompts.
    #[test]
    fn prompt_preview_retains_its_blank_third_line() -> Result<()> {
        let width = WidthProfile::default();
        let mut source = TranscriptRenderer::new(&width)?
            .prompt(BlockId("prompt".into()), "First\nSecond\n\nFourth")?;
        prepare(&mut source, &width)?;
        let node = source
            .metadata
            .node
            .as_ref()
            .context("prompt node is missing")?;
        let preview = project(&source, node, None)?;
        assert_eq!(preview.text.wire_rows(), ["● First", "Second", ""]);
        Ok(())
    }
}
