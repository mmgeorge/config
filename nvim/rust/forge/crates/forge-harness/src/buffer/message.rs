use anyhow::{Context, Result};
use forge_buffer::block::{
    BlockAnchor, BlockMetadata, BufferBlock, Conceal, Decoration, FoldRange, TargetRange,
    TextPosition, TextRange,
};
use forge_buffer::markdown::{
    MarkdownInlineProseTail, MarkdownReferenceTail, MarkdownReferenceUpdate, MarkdownSourceTail, MarkdownSuffixReplacement,
    MarkdownTableTail,
};
use forge_buffer::node::{NodeDisplay, NodeKind, NodeLifecycle};
use forge_buffer::text::BufferText;
use forge_buffer::width::WidthProfile;

use super::markdown_math::{InlineTail, normalize_inline};

/// Track an appendable message whose display rows preserve its Markdown source.
///
/// The editor highlights Markdown syntax in these rows. Constructs that can transform the
/// displayed text or add targets go through the full Markdown renderer.
pub(super) struct MessageTail {
    offset: usize,
    trim_newlines: bool,
    trailing_newlines: usize,
    ends_with_hash: bool,
    printable_ascii: bool,
    literal_fence: Option<LiteralFenceTail>,
    sealed_fold: Option<TextPosition>,
    inline_math: Option<InlineTail>,
    reference: Option<MarkdownReferenceTail>,
    table: Option<MarkdownTableTail>,
    source: Option<MarkdownSourceTail>,
    inline_prose: Option<MarkdownInlineProseTail>,
    plain: bool,
}

#[derive(Clone, Copy)]
struct LiteralFenceTail {
    marker: char,
    marker_count: usize,
    line: FenceLine,
}

#[derive(Clone, Copy)]
enum FenceLine {
    Indent,
    Marker(usize),
    TrailingSpace,
    Body,
}

pub(super) enum TailEdit {
    Reparse,
    Unchanged,
    Replace(Box<BufferBlock>),
}

impl MessageTail {
    /// Retain a source-preserving tail, using the parser's fence offset when available.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn record(
        text: &str,
        trim_newlines: bool,
        tail_fence_start: Option<usize>,
        reference: Option<MarkdownReferenceTail>,
        table: Option<MarkdownTableTail>,
        plain_suffix_start: Option<usize>,
        source: Option<MarkdownSourceTail>,
        inline_prose: Option<MarkdownInlineProseTail>,
    ) -> Option<Self> {
        let literal_fence = tail_fence_start.and_then(|opening| LiteralFenceTail::record(text, opening));
        let inline_math = if trim_newlines && literal_fence.is_none() && !text.contains("#L") {
            InlineTail::default().advance(text).map(|append| append.state)
        } else {
            None
        };
        let plain = text.get(plain_suffix_start.unwrap_or(0)..).is_some_and(preserves_source);
        (literal_fence.is_some() || inline_math.is_some() || reference.is_some() || table.is_some()
            || source.is_some() || inline_prose.is_some() || plain).then(|| Self {
            offset: text.len(),
            trim_newlines,
            trailing_newlines: text.len() - text.trim_end_matches('\n').len(),
            ends_with_hash: text.ends_with('#'),
            printable_ascii: always_printable_ascii(text),
            literal_fence,
            sealed_fold: None,
            inline_math,
            reference,
            table,
            source,
            inline_prose,
            plain,
        })
    }

    /// Resolve one new definition using only the affected source suffix.
    pub(super) fn resolve_reference(
        &self,
        previous: &BufferBlock,
        source: &str,
        append: &crate::exchange::MessageAppend,
        width: &WidthProfile,
    ) -> Result<Option<MarkdownSuffixReplacement>> {
        let Some(reference) = &self.reference else { return Ok(None) };
        if append.offset != self.offset
            || source.get(append.offset..) != Some(append.text.as_str())
            || !reference_source_is_identity(&append.text)
        {
            return Ok(None);
        }
        Ok(reference.resolve_definition(
            previous.id.clone(),
            source.trim_end_matches('\n'),
            width,
        )?)
    }

    /// Carry the reference certificate forward after the block accepts a suffix replacement.
    pub(super) fn retain_reference(mut self, update: MarkdownReferenceUpdate, append: &crate::exchange::MessageAppend) -> Self {
        self.reference.as_mut().expect("resolved reference tail").install(update);
        self.offset += append.text.len();
        let trailing = append.text.len() - append.text.trim_end_matches('\n').len();
        self.trailing_newlines = if trailing == append.text.len() {
            self.trailing_newlines + trailing
        } else {
            trailing
        };
        self.table = None;
        self.source = None;
        self.inline_prose = None;
        self
    }

    /// Reparse a changed delimiter with its sealed header and retain the next partial row state.
    pub(super) fn resolve_table(
        &self,
        previous: &BufferBlock,
        source: &str,
        append: &crate::exchange::MessageAppend,
        width: &WidthProfile,
    ) -> Result<Option<(MarkdownSuffixReplacement, Self)>> {
        let Some(table) = self.table else { return Ok(None) };
        if append.offset != self.offset
            || source.get(append.offset..) != Some(append.text.as_str())
            || !append.text.bytes().all(|byte| matches!(byte, b'-' | b':' | b'|' | b' ' | b'\t' | b'\n'))
        {
            return Ok(None);
        }
        let trimmed = source.trim_end_matches('\n');
        Ok(table.resolve_delimiter(previous.id.clone(), trimmed, width)?.map(|suffix| {
            let next = Self {
                offset: source.len(),
                trim_newlines: self.trim_newlines,
                trailing_newlines: source.len() - trimmed.len(),
                ends_with_hash: false,
                printable_ascii: self.printable_ascii && always_printable_ascii(&append.text),
                literal_fence: None,
                sealed_fold: None,
                inline_math: None,
                reference: None,
                table: Some(table),
                source: self.source,
                inline_prose: None,
                plain: false,
            };
            (suffix, next)
        }))
    }

    /// Reproject structured Markdown beginning at the latest certified source seam.
    pub(super) fn resolve_source(
        &self,
        previous: &BufferBlock,
        source: &str,
        append: &crate::exchange::MessageAppend,
        width: &WidthProfile,
    ) -> Result<Option<(MarkdownSuffixReplacement, Self)>> {
        let Some(tail) = self.source else { return Ok(None) };
        if append.offset != self.offset
            || source.get(append.offset..) != Some(append.text.as_str())
            || !reference_source_is_identity(&append.text)
        {
            return Ok(None);
        }
        let trimmed = source.trim_end_matches('\n');
        let Some((replacement, next)) = tail.reparse(previous.id.clone(), trimmed, width)? else {
            return Ok(None);
        };
        let projection = &replacement.suffix;
        let plain_start = projection.paragraph_tail.as_ref().filter(|paragraph| {
            let boundary = TextPosition { row: paragraph.row, column: 0 };
            projection.block.metadata.target.iter().all(|target| target.range.end <= boundary)
        }).map_or(0, |paragraph| paragraph.byte);
        let plain = tail.source(trimmed)
            .and_then(|suffix| suffix.get(plain_start..))
            .is_some_and(preserves_source);
        let next = Self {
            offset: source.len(),
            trim_newlines: self.trim_newlines,
            trailing_newlines: source.len() - trimmed.len(),
            ends_with_hash: source.ends_with('#'),
            printable_ascii: self.printable_ascii && always_printable_ascii(&append.text),
            literal_fence: None,
            sealed_fold: None,
            inline_math: None,
            reference: None,
            table: None,
            source: Some(next),
            inline_prose: projection.inline_prose_tail,
            plain,
        };
        Ok(Some((replacement, next)))
    }

    pub(super) fn append(
        &mut self,
        previous: &BufferBlock,
        append: &crate::exchange::MessageAppend,
        width: &WidthProfile,
    ) -> Result<TailEdit> {
        let Some(offset) = self.offset.checked_add(append.text.len()) else {
            return Ok(TailEdit::Reparse);
        };
        let inline_prose = self.trailing_newlines == 0
            && self.inline_prose.is_some_and(|tail| tail.accepts(&append.text));
        if append.offset != self.offset || previous.text.row_count() == 0 || self.table.is_some()
            || (!inline_prose && (self.inline_prose.is_some() || self.reference.is_some()
                || (self.source.is_some() && !self.plain)))
        {
            return Ok(TailEdit::Reparse);
        }
        let inline_math = self.inline_math.and_then(|state| state.advance(&append.text));
        let closes_math = inline_math.as_ref().is_some_and(|edit| edit.completed);
        if closes_math
            && (append.text.contains('\n')
                || !previous.metadata.target.is_empty()
                || !previous.metadata.visible_decoration.is_empty()
                || !previous.metadata.source_highlight.is_empty()
                || !previous.metadata.conceal.is_empty())
        {
            return Ok(TailEdit::Reparse);
        }
        let literal_fence = if let Some(fence) = self.literal_fence {
            let Some(next) = fence.advance(&append.text) else {
                return Ok(TailEdit::Reparse);
            };
            Some(next)
        } else {
            if append.text.contains("#L")
                || (self.ends_with_hash && append.text.starts_with('L'))
                || (inline_math.is_none() && !preserves_source(&append.text))
            {
                return Ok(TailEdit::Reparse);
            }
            None
        };
        let delta = if self.trim_newlines {
            append.text.trim_end_matches('\n')
        } else {
            &append.text
        };
        if delta.is_empty() {
            self.offset = offset;
            self.literal_fence = literal_fence;
            self.inline_math = inline_math.map(|edit| edit.state);
            self.trailing_newlines += append.text.len();
            if !append.text.is_empty() {
                self.ends_with_hash = false;
            }
            return Ok(TailEdit::Unchanged);
        }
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
        let pending_math_bytes = self.inline_math.map_or(0, InlineTail::pending_bytes);
        let math_column = if closes_math && !after_newline && pending_math_bytes > 0 {
            Some(previous.text.row_byte_count(start).context("inline math row is missing")?
                .checked_sub(pending_math_bytes).context("inline math opener exceeds the row")?)
        } else { None };
        let normalized_line = if closes_math {
            let mut expression = String::new();
            if let Some(column) = math_column {
                let previous = previous.text.row_suffix(start, column).context("inline math opener splits source")?;
                expression.push_str(&previous);
            }
            expression.push_str(delta);
            Some(normalize_inline(&expression))
        } else { None };
        let mut lines = delta.split('\n');
        let first_delta = lines.next().expect("nonempty append");
        let blank_count = if after_newline {
            self.trailing_newlines - 1
        } else {
            0
        };
        let tail = || BufferText::from_row_parts(
            std::iter::repeat_n([padding.as_str(), ""], blank_count)
                .chain(std::iter::once([
                    if after_newline { padding.as_str() } else { "" },
                    normalized_line.as_deref().unwrap_or(first_delta),
                ]))
                .chain(lines.map(|line| [padding.as_str(), line])),
        );
        let mut block = BufferBlock {
            id: previous.id.clone(),
            text: if let Some(column) = math_column {
                previous.text.replace_last_row_suffix(column, normalized_line.as_deref().expect("completed math"))?
            } else if after_newline {
                previous.text.replace_tail(start, tail()?)?
            } else {
                previous.text.append_to_last_row(tail()?)?
            },
            metadata: previous.metadata.clone(),
        };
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
                node.kind == NodeKind::Message && node.id == fold.id
                    && (start > fold.start.row
                        || (!closes_math && start == fold.start.row
                            && (printable_ascii || self.sealed_fold == Some(fold.start))))
            });
        }
        if !stable_preview {
            self.sealed_fold = prepare_preview(&mut block, width)?;
        }
        self.offset = offset;
        if inline_prose && let Some(reference) = &mut self.reference {
            reference.append_plain_prose(append.text.len());
        }
        if !reference_source_is_identity(&append.text) {
            self.source = None;
        }
        self.literal_fence = literal_fence;
        self.inline_math = inline_math.map(|edit| edit.state);
        self.printable_ascii = printable_ascii;
        self.trailing_newlines = append.text.len() - append.text.trim_end_matches('\n').len();
        self.ends_with_hash = append.text.ends_with('#');
        Ok(TailEdit::Replace(Box::new(block)))
    }
}

impl LiteralFenceTail {
    fn record(text: &str, opening: usize) -> Option<Self> {
        let (header, body) = text.get(opening..)?.split_once('\n')?;
        // The retained raw offset must also hold after math normalization. A linked
        // header or syntax with dependencies earlier in the message needs full projection.
        if !preserves_source(&text[..opening + header.len()]) {
            return None;
        }
        let marker = header.chars().next()?;
        let marker_count = header.chars().take_while(|&character| character == marker).count();
        if !matches!(marker, '`' | '~') || marker_count < 3 {
            return None;
        }
        Self { marker, marker_count, line: FenceLine::Indent }.advance(body)
    }

    /// A candidate closing line invalidates the certificate before either renderer can
    /// reinterpret following rows. The math normalizer accepts Unicode indentation.
    fn advance(mut self, text: &str) -> Option<Self> {
        for character in text.chars() {
            if matches!(character, '\r' | '\0') {
                return None;
            }
            if character == '\n' {
                if self.closing() {
                    return None;
                }
                self.line = FenceLine::Indent;
                continue;
            }
            self.line = match self.line {
                FenceLine::Indent if character == self.marker => FenceLine::Marker(1),
                FenceLine::Indent if character.is_whitespace() => FenceLine::Indent,
                FenceLine::Marker(count) if character == self.marker => FenceLine::Marker(count + 1),
                FenceLine::Marker(count) if count >= self.marker_count && character.is_whitespace() => {
                    FenceLine::TrailingSpace
                }
                FenceLine::TrailingSpace if character.is_whitespace() => FenceLine::TrailingSpace,
                _ => FenceLine::Body,
            };
        }
        (!self.closing()).then_some(self)
    }

    fn closing(self) -> bool {
        matches!(self.line, FenceLine::TrailingSpace)
            || matches!(self.line, FenceLine::Marker(count) if count >= self.marker_count)
    }
}

fn preserves_source(text: &str) -> bool {
    // Entities can encode a fenced source range. Math normalization can also change the rows.
    !text.contains(['[', '<', '&', '\\', '$', '\r', '\0']) && !text.contains("#L")
}

/// Limit suffix projection to source that bypasses math and fence normalization.
pub(super) fn reference_source_is_identity(text: &str) -> bool {
    !text.contains(['\\', '$', '`', '~', '\r', '\0'])
}

/// A printable ASCII word only grows in display width when its text is extended.
fn always_printable_ascii(text: &str) -> bool {
    text.bytes().all(|byte| byte == b'\n' || (b' '..=b'~').contains(&byte))
}

/// Marks long prompts and final responses with the source boundary after three display rows.
pub(super) fn prepare(block: &mut BufferBlock, width: &WidthProfile) -> Result<()> {
    prepare_preview(block, width)?;
    Ok(())
}

fn prepare_preview(block: &mut BufferBlock, width: &WidthProfile) -> Result<Option<TextPosition>> {
    let Some(node) = &block.metadata.node else {
        return Ok(None);
    };
    if node.kind != NodeKind::Message
        || (node.default_display != NodeDisplay::Preview && node.lifecycle != NodeLifecycle::Live)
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
            boundary = Some((TextPosition { row, column: preview.end }, preview.stable));
            break;
        }
    }
    if let Some((start, stable)) = boundary {
        block.metadata.fold.push(FoldRange {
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
        });
        super::transcript::TranscriptRenderer::fold_marker(block);
        return Ok(stable.then_some(start));
    }
    Ok(None)
}

/// Collapses a response after it leaves the retained recent-response window.
pub(super) fn settle(block: &mut BufferBlock) {
    if let Some(node) = &mut block.metadata.node
        && node.kind == NodeKind::Message
        && node.lifecycle == NodeLifecycle::Live
    {
        node.lifecycle = NodeLifecycle::Settled;
        if !block.metadata.fold.is_empty() {
            node.default_display = NodeDisplay::Preview;
            node.resolve(None);
            for fold in &mut block.metadata.fold {
                fold.closed = true;
            }
        }
    }
}

/// Project a message or event preview without changing the full source.
///
/// Response previews omit trailing blank rows but keep at least one row for the fold marker.
pub(super) fn project(
    source: &BufferBlock,
    node: &forge_buffer::node::NodeState,
    expanded: Option<bool>,
) -> Result<BufferBlock> {
    let mut node = node.clone();
    node.resolve(expanded);
    let metadata = &source.metadata;
    let (text, end) = match metadata.fold.first() {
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
            prompt_input_id: metadata.prompt_input_id.clone(),
            change_scope: metadata.change_scope.clone(),
            transcript_exchange: metadata.transcript_exchange.clone(),
            diff_question_anchor: metadata.diff_question_anchor.clone(),
            diff_question_file: metadata.diff_question_file.clone(),
            source_anchor: metadata.source_anchor.clone(),
            status: metadata.status.clone(),
            steering_input_ids: metadata.steering_input_ids.clone(),
            node: Some(node),
            content_node: metadata.content_node.clone(),
            section: metadata.section.clone(),
            collapse: metadata.collapse.clone(),
            layout: metadata.layout.clone(),
            marker_highlight: metadata.marker_highlight.clone(),
            markdown: metadata.markdown,
            target: metadata.target.iter().filter_map(|item| {
                Some(TargetRange {
                    range: clip(&item.range)?,
                    id: item.id.clone(),
                })
            }).collect(),
            decoration: decorations(&metadata.decoration),
            visible_decoration: decorations(&metadata.visible_decoration),
            source_highlight: decorations(&metadata.source_highlight),
            conceal: metadata.conceal.iter().filter_map(|item| {
                Some(Conceal {
                    range: clip(&item.range)?,
                    replacement: item.replacement.clone(),
                    line: item.line,
                    priority: item.priority,
                })
            }).collect(),
            source_overlay: metadata.source_overlay.iter()
                .filter(|item| end.is_none_or(|end| item.range.end <= end))
                .cloned()
                .collect(),
            editable_region: metadata.editable_region.clone(),
            fold,
            gutter: metadata.gutter.iter()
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
            source.text.row_prefix(end.row, end.column)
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
    use crate::buffer::transcript::TranscriptRenderer;
    use forge_buffer::identity::{BlockId, FoldId};
    use forge_buffer::node::NodeState;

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
        next.text = original.text.append_to_last_row(BufferText::from_rows(["🦀", "next"])?)?;
        let identity = DocumentId("row-append".into());
        let mut document = BufferDocument::new(identity.clone(), vec![original])?;
        let patch = document.edit(0..1, vec![next])?.expect("message text changed");
        assert_eq!(apply_reference(&identity, DocumentRevision(0), &["λ".into()], &patch)?, ["λ🦀", "next"]);
        forge_recorded_fixtures::assert_matches_recording(
            "buffer-row-append.json",
            &serde_json::to_value(&patch.text_edit)?,
        );
        Ok(())
    }

    #[test]
    fn wrapped_ascii_preview_matches_full_render_across_tail_appends() -> Result<()> {
        use crate::buffer::projection::message_block;

        let width = WidthProfile { columns: 24, ..WidthProfile::default() };
        let mut template = TranscriptRenderer::new(&width)?
            .response(BlockId("long-response".into()), "template")?.block;
        let mut node = NodeState::new(FoldId(template.id.0.clone()), NodeKind::Message, NodeDisplay::Full);
        node.lifecycle = NodeLifecycle::Live;
        template.metadata.node = Some(node);
        let mut exchange = crate::storage::test::running_exchange("fold-tail");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 2)?;
        let item = forge_provider_api::ItemId::new("response")?;
        for mut text in ["wrapped word ".repeat(18), format!("Word {}", "a".repeat(130))] {
            let mut current = message_block(&template, &text, false, &width, &Default::default())?.block;
            let start = current.metadata.fold[0].start;
            assert_eq!(start.row, 0);
            assert!(start.column > 0);
            let mut tail = MessageTail::record(&text, true, None, None, None, None, None, None).context("ASCII message tail")?;
            for (index, delta) in [" continuing", "embedded", " with spaces", " λ", " ending"].into_iter().enumerate() {
                let append = crate::exchange::MessageAppend {
                    turn: address.clone(), item: item.clone(), turn_id: "turn".into(),
                    message_id: "response".into(), offset: text.len(), sequence: index as u64 + 1,
                    text: delta.into(), elapsed_ms: 0, may_change_input_ownership: false,
                };
                text.push_str(delta);
                let expected = message_block(&current, &text, false, &width, &Default::default())?.block;
                let TailEdit::Replace(next) = tail.append(&current, &append, &width)? else {
                    panic!("the source-preserving message tail must append");
                };
                assert_eq!(*next, expected, "{delta:?}");
                assert_eq!(next.metadata.fold[0].start, start);
                current = *next;
            }
        }
        Ok(())
    }

    #[test]
    fn unicode_preview_keeps_its_sealed_boundary_across_fragmented_appends() -> Result<()> {
        use crate::buffer::projection::message_block;

        let width = WidthProfile { columns: 24, ..WidthProfile::default() };
        let mut template = TranscriptRenderer::new(&width)?
            .response(BlockId("unicode-fold".into()), "template")?.block;
        let mut node = NodeState::new(FoldId(template.id.0.clone()), NodeKind::Message, NodeDisplay::Full);
        node.lifecycle = NodeLifecycle::Live;
        template.metadata.node = Some(node);
        let mut exchange = crate::storage::test::running_exchange("unicode-fold");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 2)?;
        let item = forge_provider_api::ItemId::new("unicode-fold")?;
        for mut text in ["東京の語を含む繰り返し ".repeat(24), "界".repeat(180)] {
            let initial = message_block(&template, &text, false, &width, &Default::default())?;
            let mut block = initial.block;
            let mut tail = initial.message_tail.context("Unicode message has no tail")?;
            let start = block.metadata.fold[0].start;
            for (index, delta) in ["👩", "\u{200d}", "💻", "❤", "\u{fe0f}", "\t終"].into_iter().enumerate() {
                let append = crate::exchange::MessageAppend {
                    turn: address.clone(), item: item.clone(), turn_id: "turn".into(),
                    message_id: "unicode-fold".into(), offset: text.len(), sequence: index as u64 + 1,
                    text: delta.into(), elapsed_ms: 0, may_change_input_ownership: false,
                };
                text.push_str(delta);
                let TailEdit::Replace(next) = tail.append(&block, &append, &width)? else {
                    panic!("source-preserving Unicode tail must append");
                };
                assert_eq!(tail.sealed_fold, Some(start));
                let fresh = message_block(&block, &text, false, &width, &Default::default())?;
                assert_eq!(*next, fresh.block);
                block = *next;
            }
        }
        Ok(())
    }

    #[test]
    fn streamed_message_tail_matches_full_markdown_projection() -> Result<()> {
        use crate::buffer::projection::message_block;
        use forge_buffer::block::ContentLayout;

        let mut exchange = crate::storage::test::running_exchange("tail");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 2)?;
        let item = forge_provider_api::ItemId::new("prose")?;
        let width = WidthProfile::default();
        let renderer = TranscriptRenderer::new(&width)?;
        for (template, trim) in [
            (
                renderer
                    .response(BlockId("response-tail".into()), "template")?
                    .block,
                true,
            ),
            (
                renderer
                    .commentary(BlockId("commentary-tail".into()), "template")?
                    .block,
                true,
            ),
            (
                BufferBlock {
                    id: BlockId("unclassified-tail".into()),
                    text: BufferText::default(),
                    metadata: Default::default(),
                },
                false,
            ),
        ] {
            let mut template = template;
            let commentary = template
                .metadata
                .layout
                .as_ref()
                .and_then(|layout| layout.marker.as_ref())
                .is_some_and(|marker| marker.capture == "ForgeHarnessCommentary");
            let mut node = NodeState::new(
                FoldId(template.id.0.clone()),
                if commentary {
                    NodeKind::Thought
                } else {
                    NodeKind::Message
                },
                NodeDisplay::Full,
            );
            if trim && !commentary {
                node.lifecycle = NodeLifecycle::Live;
            }
            template.metadata.node = Some(node);
            template
                .metadata
                .layout
                .get_or_insert(ContentLayout {
                    indent: 2,
                    source_indent: 0,
                    marker: None,
                })
                .indent = 4;
            let mut text = "**first**\nsecond\nthird\nfourth".to_owned();
            let mut prior =
                message_block(&template, &text, false, &width, &Default::default())?.block;
            let mut tail = MessageTail::record(&text, trim, None, None, None, None, None, None).context("source-preserving fixture")?;
            let initial = prior.text.clone();
            let deltas = [
                "\n\n",
                "# Heading",
                "\n\n| Column | Value |",
                "\n| --- | --- |",
                "\n| λ | `round` |\n\n```rust",
                "\nlet value = 42;",
                "\n```\n\n```rust example.rs#",
            ];
            for (index, delta) in deltas.into_iter().enumerate()
            {
                let append = crate::exchange::MessageAppend {
                    turn: address.clone(),
                    item: item.clone(),
                    turn_id: "turn".into(),
                    message_id: "prose".into(),
                    offset: text.len(),
                    sequence: index as u64 + 1,
                    text: delta.into(),
                    elapsed_ms: 0,
                    may_change_input_ownership: false,
                };
                text.push_str(delta);
                let expected =
                    message_block(&prior, &text, false, &width, &Default::default())?.block;
                match tail.append(&prior, &append, &width)? {
                    TailEdit::Replace(block) => prior = *block,
                    TailEdit::Unchanged => {}
                    TailEdit::Reparse => panic!("source-preserving delta requires Markdown reparse"),
                }
                assert_eq!(prior, expected, "{text:?}");
                assert!(std::ptr::eq(
                    initial.row(0).unwrap(),
                    prior.text.row(0).unwrap()
                ));
            }
            for syntax in [
                "L1-L2",
                "&num;L1-L2",
                "[reference]",
                "<https://example.com>",
                r"\(x\)",
            ] {
                let append = crate::exchange::MessageAppend {
                    turn: address.clone(),
                    item: item.clone(),
                    turn_id: "turn".into(),
                    message_id: "prose".into(),
                    offset: text.len(),
                    sequence: deltas.len() as u64 + 1,
                    text: syntax.into(),
                    elapsed_ms: 0,
                    may_change_input_ownership: false,
                };
                assert!(matches!(
                    tail.append(&prior, &append, &width)?,
                    TailEdit::Reparse
                ));
            }
        }
        Ok(())
    }

    #[test]
    fn literal_fence_tails_match_fresh_projection_until_the_split_close() -> Result<()> {
        use crate::buffer::projection::message_block;

        let width = WidthProfile { columns: 30, ..WidthProfile::default() };
        let mut exchange = crate::storage::test::running_exchange("literal-fence");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 2)?;
        let item = forge_provider_api::ItemId::new("literal")?;
        let renderer = TranscriptRenderer::new(&width)?;
        for (opener, marker) in [("````text", "`"), ("~~~~text", "~")] {
            let mut template = renderer.response(BlockId("literal-fence".into()), "template")?.block;
            let mut node = NodeState::new(FoldId(template.id.0.clone()), NodeKind::Message, NodeDisplay::Full);
            node.lifecycle = NodeLifecycle::Live;
            template.metadata.node = Some(node);
            let mut text = format!("Before the fence\n\n{opener}\n<λ>#");
            let projected = message_block(&template, &text, false, &width, &Default::default())?;
            let mut prior = projected.block;
            let mut tail = projected.message_tail.context("open literal fence has no tail")?;
            let initial = prior.text.clone();
            let partial = format!("\n {marker}{marker}");
            let literal = format!("{marker}{marker}[not a closer]");
            let deltas = [
                "L2 [🦀](not-a-link) &amp; <tag>",
                "\n\\(λ + 2\\) $$[a]$$",
                &partial,
                &literal,
                &partial,
                marker,
                marker,
            ];
            for (index, delta) in deltas.into_iter().enumerate() {
                let append = crate::exchange::MessageAppend {
                    turn: address.clone(),
                    item: item.clone(),
                    turn_id: "turn".into(),
                    message_id: "literal".into(),
                    offset: text.len(),
                    sequence: index as u64 + 1,
                    text: delta.into(),
                    elapsed_ms: 0,
                    may_change_input_ownership: false,
                };
                text.push_str(delta);
                let fresh = message_block(&prior, &text, false, &width, &Default::default())?;
                if index == deltas.len() - 1 {
                    assert!(matches!(tail.append(&prior, &append, &width)?, TailEdit::Reparse));
                    assert!(fresh.message_tail.is_none());
                    assert!(fresh.block.text.row(fresh.block.text.row_count() - 1).is_some_and(
                        |line| line.trim() == marker.repeat(4)
                    ));
                } else {
                    let TailEdit::Replace(next) = tail.append(&prior, &append, &width)? else {
                        panic!("literal body required full projection for {delta:?}");
                    };
                    assert_eq!(*next, fresh.block, "{delta:?}");
                    assert!(std::ptr::eq(initial.row(0).unwrap(), next.text.row(0).unwrap()));
                    prior = *next;
                }
            }
        }
        Ok(())
    }

    #[test]
    fn literal_fences_with_earlier_dependencies_use_full_projection() -> Result<()> {
        use crate::buffer::projection::message_block;

        let width = WidthProfile::default();
        let template = TranscriptRenderer::new(&width)?.response(BlockId("dependencies".into()), "template")?.block;
        for source in [
            "Earlier \\(λ\\)\n\n```text\n<λ>",
            "> ```text\n> <λ>",
            "```rust readme.md#L1\n<λ>",
            "```text\n    ```\n<λ>",
        ] {
            let projected = message_block(&template, source, false, &width, &Default::default())?;
            assert!(projected.message_tail.is_none(), "{source:?}");
        }
        Ok(())
    }

    #[test]
    fn inline_math_closes_on_the_last_row_across_fragmented_delimiters() -> Result<()> {
        use crate::buffer::projection::message_block;

        let width = WidthProfile { columns: 24, ..WidthProfile::default() };
        let renderer = TranscriptRenderer::new(&width)?;
        let mut exchange = crate::storage::test::running_exchange("inline-tail");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 2)?;
        let item = forge_provider_api::ItemId::new("inline-tail")?;
        for (template, initial) in [
            (
                renderer.response(BlockId("response-inline".into()), "template")?.block,
                "Completed row λ\n\nPrevious \\(α\\) then ",
            ),
            (
                renderer.commentary(BlockId("commentary-inline".into()), "template")?.block,
                "Completed row λ\n\nPrevious \\(α\\)\n\n",
            ),
        ] {
            let mut text = initial.to_owned();
            let projected = message_block(&template, &text, false, &width, &Default::default())?;
            let mut block = projected.block;
            let mut tail = projected.message_tail.context("inline math row is not retained")?;
            let retained = block.text.clone();
            for (index, delta) in ["\\", "(", "🦀 + λ", "\\", ")", " and \\(β\\) done"].into_iter().enumerate() {
                let append = crate::exchange::MessageAppend {
                    turn: address.clone(), item: item.clone(), turn_id: "turn".into(),
                    message_id: "inline-tail".into(), offset: text.len(), sequence: index as u64 + 1,
                    text: delta.into(), elapsed_ms: 0, may_change_input_ownership: false,
                };
                text.push_str(delta);
                let TailEdit::Replace(next) = tail.append(&block, &append, &width)? else {
                    panic!("inline math tail required full projection for {delta:?}");
                };
                let fresh = message_block(&block, &text, false, &width, &Default::default())?;
                assert_eq!(*next, fresh.block, "{delta:?}");
                assert!(std::ptr::eq(retained.row(0).unwrap(), next.text.row(0).unwrap()));
                block = *next;
            }
            assert!(block.text.rows().any(|row| row.contains("$🦀 + λ$ and $β$ done")));
        }
        Ok(())
    }

    #[test]
    fn inline_math_close_keeps_the_authored_row_prefix() -> Result<()> {
        use crate::buffer::projection::message_block;
        use forge_buffer::{document::BufferDocument, identity::DocumentId};

        let width = WidthProfile::default();
        let template = TranscriptRenderer::new(&width)?.response(BlockId("math-prefix".into()), "template")?.block;
        let prefix = "Multibyte λ prose 🦀 ".repeat(40);
        let mut text = format!("{prefix}\\(xλ");
        let initial = message_block(&template, &text, false, &width, &Default::default())?;
        let mut block = initial.block;
        let mut tail = initial.message_tail.context("unfinished math has a retained tail")?;
        let retained = block.text.clone();
        let kept = retained.row(0).context("authored prefix row")?.as_ptr();
        let mut document = BufferDocument::new(DocumentId("math-prefix".into()), vec![block.clone()])?;
        let mut exchange = crate::storage::test::running_exchange("math-prefix");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 2)?;
        let item = forge_provider_api::ItemId::new("math-prefix")?;
        for (index, delta) in ["\\", ")", " and \\(y\\)"].into_iter().enumerate() {
            let append = crate::exchange::MessageAppend {
                turn: address.clone(), item: item.clone(), turn_id: "turn".into(),
                message_id: "math-prefix".into(), offset: text.len(), sequence: index as u64 + 1,
                text: delta.into(), elapsed_ms: 0, may_change_input_ownership: false,
            };
            text.push_str(delta);
            let TailEdit::Replace(next) = tail.append(&block, &append, &width)? else {
                anyhow::bail!("certified math fragment reparsed the message");
            };
            let fragment = next.text.row_fragments(0).context("retained fragments")?.next().context("authored prefix")?;
            assert_eq!(fragment.as_ptr(), kept);
            if index >= 1 {
                assert_eq!(fragment, prefix);
            }
            let fresh = message_block(&template, &text, false, &width, &Default::default())?;
            assert_eq!(*next, fresh.block);
            let patch = document.replace_block((*next).clone())?.context("math text patch")?;
            if index == 2 {
                assert_eq!(patch.text_edit[0].append_column, block.text.row_byte_count(0));
                assert_eq!(patch.text_edit[0].text.wire_rows(), [" and $y$"]);
            }
            block = *next;
        }
        Ok(())
    }

    #[test]
    fn inline_math_tail_reparses_for_incompatible_dependencies() -> Result<()> {
        use crate::buffer::projection::message_block;
        use forge_buffer::block::TargetRange;
        use forge_buffer::identity::TargetId;

        let width = WidthProfile::default();
        let template = TranscriptRenderer::new(&width)?.response(BlockId("inline-guard".into()), "template")?.block;
        for text in [
            "[Earlier](path.md)\n\nthen \\(x",
            "\\[\nunfinished display expression\n\nthen \\(x",
            "```text\nthen \\(x",
        ] {
            let projected = message_block(&template, text, false, &width, &Default::default())?;
            assert!(projected.message_tail.is_none_or(|tail| tail.inline_math.is_none()), "{text:?}");
        }
        let mut exchange = crate::storage::test::running_exchange("inline-guard");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 2)?;
        let source = "Before \\(x\\";
        let projected = message_block(&template, source, false, &width, &Default::default())?;
        let mut block = projected.block;
        let mut tail = projected.message_tail.context("pending inline closer was not retained")?;
        block.metadata.target.push(TargetRange {
            id: TargetId("dependent-range".into()),
            range: TextRange {
                start: TextPosition { row: 0, column: 0 },
                end: TextPosition { row: 0, column: 6 },
            },
        });
        let append = crate::exchange::MessageAppend {
            turn: address, item: forge_provider_api::ItemId::new("inline-guard")?, turn_id: "turn".into(),
            message_id: "inline-guard".into(), offset: source.len(), sequence: 1,
            text: ")".into(), elapsed_ms: 0, may_change_input_ownership: false,
        };
        assert!(matches!(tail.append(&block, &append, &width)?, TailEdit::Reparse));
        assert_eq!(tail.offset, source.len());
        Ok(())
    }

    #[test]
    fn late_reference_reuses_prefix_and_keeps_absolute_target_ids() -> Result<()> {
        use crate::buffer::projection::{TranscriptAction, message_block, message_suffix_block};

        let width = WidthProfile::default();
        let template = TranscriptRenderer::new(&width)?.response(BlockId("reference-tail".into()), "template")?.block;
        let mut exchange = crate::storage::test::running_exchange("reference-tail");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 2)?;
        let item = forge_provider_api::ItemId::new("late-reference")?;
        let source = "[Keep](old) α\n\nFirst [new] use\n\nSecond [label][NEW]\n\n[New]:";
        let previous = message_block(&template, source, false, &width, &Default::default())?;
        let tail = previous.message_tail.context("missing reference dependency")?;
        let append = crate::exchange::MessageAppend {
            turn: address, item, turn_id: "turn".into(), message_id: "late-reference".into(),
            offset: source.len(), sequence: 1, text: "\n next".into(), elapsed_ms: 0,
            may_change_input_ownership: false,
        };
        let text = format!("{source}{}", append.text);
        let suffix = tail.resolve_reference(&previous.block, &text, &append, &width)?
            .context("late reference should have a sealed suffix")?;
        assert_eq!(suffix.start_row, 2);
        let result = message_suffix_block(&previous.block, suffix, &width)?
            .context("reference suffix could not retain the prefix")?;
        let fresh = message_block(&previous.block, &text, false, &width, &Default::default())?;
        assert_eq!(result.block, fresh.block);
        assert!(std::ptr::eq(previous.block.text.row(0).unwrap(), result.block.text.row(0).unwrap()));
        let original = &previous.block.metadata.target[0].id;
        assert!(!result.action.contains_key(original));
        assert_eq!(result.action.len(), 2);
        for (target, action) in result.action {
            assert!(matches!(action, TranscriptAction::Url { ref url, .. } if url == "next"));
            assert!(fresh.action.contains_key(&target));
        }
        assert!(result.message_tail.is_none());
        Ok(())
    }

    #[test]
    fn late_reference_falls_back_when_definition_or_projection_is_uncertified() -> Result<()> {
        use crate::buffer::projection::message_block;

        let width = WidthProfile::default();
        let template = TranscriptRenderer::new(&width)?.response(BlockId("reference-guard".into()), "template")?.block;
        for source in [
            "> [new] inside a quote",
            "[new] and Unicode-folded [ſ]",
            "Math \\(x\\) with unresolved [new]",
            "![new] image and [new] text",
        ] {
            let projected = message_block(&template, source, false, &width, &Default::default())?;
            assert!(projected.message_tail.is_none(), "{source:?}");
        }
        let unproven_budget = format!("[keep]: {}\n\n[keep] and [new]", "long-address".repeat(100));
        let projected = message_block(&template, &unproven_budget, false, &width, &Default::default())?;
        assert!(projected.message_tail.is_none());
        let mut exchange = crate::storage::test::running_exchange("reference-guard");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 2)?;
        let item = forge_provider_api::ItemId::new("reference-guard")?;
        let source = "Prefix\n\nFirst [new]\n\nSecond [new]";
        let previous = message_block(&template, source, false, &width, &Default::default())?;
        let tail = previous.message_tail.context("missing reference dependency")?;
        for delta in [
            "\n\n[other]: other\n\n[new]: next".to_owned(),
            format!("\n\n[new]: {}", "long-destination".repeat(100)),
            "\n\n[unknown]: unknown".to_owned(),
        ] {
            let text = format!("{source}{delta}");
            let append = crate::exchange::MessageAppend {
                turn: address.clone(), item: item.clone(), turn_id: "turn".into(), message_id: "reference-guard".into(),
                offset: source.len(), sequence: 1, text: delta, elapsed_ms: 0,
                may_change_input_ownership: false,
            };
            assert!(tail.resolve_reference(&previous.block, &text, &append, &width)?.is_none(), "{text:?}");
        }
        let authoritative = message_block(&previous.block, "Replaced the streamed answer", false, &width, &Default::default())?;
        assert!(authoritative.block.metadata.target.is_empty());
        assert_eq!(authoritative.block.text.wire_rows(), ["Replaced the streamed answer"]);
        assert!(authoritative.message_tail.is_some_and(|tail| tail.reference.is_none()));
        Ok(())
    }

    #[test]
    fn late_reference_suffix_uses_retained_prefix_and_local_definitions() -> Result<()> {
        use crate::buffer::projection::{TranscriptAction, message_block, message_suffix_block};

        let width = WidthProfile::default();
        let template = TranscriptRenderer::new(&width)?.response(BlockId("prefix-refs".into()), "template")?.block;
        let mut exchange = crate::storage::test::running_exchange("prefix-refs");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 2)?;
        let item = forge_provider_api::ItemId::new("prefix-refs")?;
        let source = "[Keep]: old\n\nEarlier [keep] λ\n\nUses [new] and [KEEP]\n\n[Local]: local\n\nElsewhere [local] and [label][NEW]\n\n[New]:";
        let previous = message_block(&template, source, false, &width, &Default::default())?;
        let tail = previous.message_tail.context("retained definitions lost the reference tail")?;
        let append = crate::exchange::MessageAppend {
            turn: address, item, turn_id: "turn".into(), message_id: "prefix-refs".into(),
            offset: source.len(), sequence: 1, text: " next".into(), elapsed_ms: 0,
            may_change_input_ownership: false,
        };
        let text = format!("{source}{}", append.text);
        let suffix = tail.resolve_reference(&previous.block, &text, &append, &width)?
            .context("could not resolve the suffix with retained definitions")?;
        assert_eq!(suffix.start_row, 4);
        let replacement = message_suffix_block(&previous.block, suffix, &width)?
            .context("could not splice the reference suffix")?;
        let fresh = message_block(&previous.block, &text, false, &width, &Default::default())?;
        assert_eq!(replacement.block, fresh.block);
        assert!(std::ptr::eq(previous.block.text.row(2).unwrap(), replacement.block.text.row(2).unwrap()));
        let retained_target = &previous.block.metadata.target[0].id;
        assert!(!replacement.action.contains_key(retained_target));
        let mut url: Vec<_> = replacement.action.iter().map(|(target, action)| {
            let TranscriptAction::Url { url, .. } = action else { panic!("expected a link action") };
            assert!(fresh.action.contains_key(target));
            url.as_str()
        }).collect();
        url.sort_unstable();
        assert_eq!(url, ["local", "next", "next", "old"]);
        Ok(())
    }

    #[test]
    fn late_reference_keeps_first_definition_when_suffix_aliases_exist() -> Result<()> {
        use crate::buffer::projection::{TranscriptAction, message_block, message_suffix_block};

        let width = WidthProfile::default();
        let template = TranscriptRenderer::new(&width)?.response(BlockId("reference-alias".into()), "template")?.block;
        let mut exchange = crate::storage::test::running_exchange("reference-alias");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 2)?;
        let item = forge_provider_api::ItemId::new("reference-alias")?;
        for (alias, proven) in [("old", true), ("other", false)] {
            let source = format!(
                "[Keep]: old\n\nPrior [KEEP]\n\nUses [new] and [keep]\n\n[keep]: {alias}\n\n[New]:"
            );
            let previous = message_block(&template, &source, false, &width, &Default::default())?;
            let tail = previous.message_tail.context("missing alias context")?;
            let append = crate::exchange::MessageAppend {
                turn: address.clone(), item: item.clone(), turn_id: "turn".into(),
                message_id: "reference-alias".into(), offset: source.len(), sequence: 1,
                text: " next".into(), elapsed_ms: 0, may_change_input_ownership: false,
            };
            let text = format!("{source}{}", append.text);
            let suffix = tail.resolve_reference(&previous.block, &text, &append, &width)?;
            assert_eq!(suffix.is_some(), proven);
            let fresh = message_block(&previous.block, &text, false, &width, &Default::default())?;
            if let Some(suffix) = suffix {
                let replacement = message_suffix_block(&previous.block, suffix, &width)?
                    .context("could not splice equal alias suffix")?;
                assert_eq!(replacement.block, fresh.block);
            }
            assert_eq!(fresh.action.values().filter(|action| matches!(
                action, TranscriptAction::Url { url, .. } if url == "old"
            )).count(), 2);
        }
        Ok(())
    }

    #[test]
    fn consecutive_late_references_retain_prefix_and_rebase_suffix_candidates() -> Result<()> {
        use crate::buffer::projection::{message_block, message_suffix_block};

        let width = WidthProfile::default();
        let template = TranscriptRenderer::new(&width)?.response(BlockId("consecutive-refs".into()), "template")?.block;
        let mut exchange = crate::storage::test::running_exchange("consecutive-refs");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 2)?;
        let item = forge_provider_api::ItemId::new("consecutive-refs")?;
        for (first_label, last_label, cuts) in [
            ("one", "two", [2, 4]),
            ("two", "one", [4, 2]),
        ] {
            let mut text = format!(
                "[Kept](old) λ\n\nEarly [{first_label}]\n\nLater [{last_label}] and [one]"
            );
            let initial = message_block(&template, &text, false, &width, &Default::default())?;
            let mut block = initial.block;
            let mut tail = initial.message_tail.context("missing reference certificate")?;
            let retained = block.text.clone();
            for (index, (delta, cut)) in [
                ("\n\n[one]: path-one", cuts[0]),
                ("\n\n[two]: path-two", cuts[1]),
            ].into_iter().enumerate() {
                let append = crate::exchange::MessageAppend {
                    turn: address.clone(), item: item.clone(), turn_id: "turn".into(),
                    message_id: "consecutive-refs".into(), offset: text.len(), sequence: index as u64 + 1,
                    text: delta.into(), elapsed_ms: 0, may_change_input_ownership: false,
                };
                text.push_str(delta);
                let mut suffix = tail.resolve_reference(&block, &text, &append, &width)?
                    .context("definition fell back to full projection")?;
                assert_eq!(suffix.start_row, cut);
                let update = suffix.reference_update.take().context("dependency update was discarded")?;
                let replacement = message_suffix_block(&block, suffix, &width)?
                    .context("could not splice consecutive definition")?;
                let fresh = message_block(&block, &text, false, &width, &Default::default())?;
                assert_eq!(replacement.block, fresh.block);
                assert!(std::ptr::eq(retained.row(0).unwrap(), replacement.block.text.row(0).unwrap()));
                tail = tail.retain_reference(update, &append);
                block = replacement.block;
            }
        }
        Ok(())
    }

    #[test]
    fn table_delimiter_reparses_a_link_bearing_header_from_its_own_row() -> Result<()> {
        use crate::buffer::projection::{message_block, message_suffix_block};

        let width = WidthProfile::default();
        let template = TranscriptRenderer::new(&width)?
            .response(BlockId("table-lookbehind".into()), "template")?.block;
        let mut exchange = crate::storage::test::running_exchange("table-lookbehind");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 2)?;
        let item = forge_provider_api::ItemId::new("table-lookbehind")?;
        let mut text = "[Keep](old) λ\n\n| [label](alpha|beta) | value |".to_owned();
        let initial = message_block(&template, &text, false, &width, &Default::default())?;
        let mut block = initial.block;
        let mut tail = initial.message_tail.context("missing table header owner")?;
        let retained = block.text.clone();
        assert_eq!(block.metadata.target.len(), 2);
        let keep = block.metadata.target[0].id.clone();
        for (index, delta) in ["\n| --- | ---", " | --- |"].into_iter().enumerate() {
            let append = crate::exchange::MessageAppend {
                turn: address.clone(), item: item.clone(), turn_id: "turn".into(),
                message_id: "table-lookbehind".into(), offset: text.len(), sequence: index as u64 + 1,
                text: delta.into(), elapsed_ms: 0, may_change_input_ownership: false,
            };
            text.push_str(delta);
            let (suffix, next) = tail.resolve_table(&block, &text, &append, &width)?
                .context("split delimiter fell back to whole-message projection")?;
            assert_eq!(suffix.start_row, 2);
            let result = message_suffix_block(&block, suffix, &width)?
                .context("table header could not retain the prefix")?;
            let fresh = message_block(&block, &text, false, &width, &Default::default())?;
            assert_eq!(result.block, fresh.block);
            assert!(std::ptr::eq(retained.row(0).unwrap(), result.block.text.row(0).unwrap()));
            assert!(!result.action.contains_key(&keep));
            block = result.block;
            tail = next;
        }
        assert_eq!(block.metadata.target.iter().map(|target| &target.id).collect::<Vec<_>>(), [&keep]);
        assert!(block.text.row(2).unwrap().contains("[label](alpha|beta)"));
        Ok(())
    }

    #[test]
    fn plain_table_delimiter_retains_host_header_metadata() -> Result<()> {
        use crate::buffer::projection::message_block;

        let width = WidthProfile::default();
        let template = TranscriptRenderer::new(&width)?.response(BlockId("plain-table".into()), "template")?.block;
        let mut exchange = crate::storage::test::running_exchange("plain-table");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 2)?;
        let text = "| City | Value |";
        let initial = message_block(&template, text, false, &width, &Default::default())?;
        let mut tail = initial.message_tail.context("plain table header is not appendable")?;
        let append = crate::exchange::MessageAppend {
            turn: address, item: forge_provider_api::ItemId::new("plain-table")?,
            turn_id: "turn".into(), message_id: "plain-table".into(), offset: text.len(), sequence: 1,
            text: "\n| --- | --- |".into(), elapsed_ms: 0, may_change_input_ownership: false,
        };
        let TailEdit::Replace(next) = tail.append(&initial.block, &append, &width)? else {
            panic!("plain delimiter changed host header interpretation");
        };
        let completed = format!("{text}{}", append.text);
        let fresh = message_block(&initial.block, &completed, false, &width, &Default::default())?;
        assert_eq!(*next, fresh.block);
        assert_eq!(next.metadata, initial.block.metadata);
        assert!(std::ptr::eq(initial.block.text.row(0).unwrap(), next.text.row(0).unwrap()));
        let with_definition = "[item]: target\n\n| Header [item] | tail |";
        let projected = message_block(&template, with_definition, false, &width, &Default::default())?;
        assert!(projected.message_tail.is_none());
        Ok(())
    }

    #[test]
    fn plain_paragraph_after_completed_link_streams_with_retained_targets() -> Result<()> {
        use crate::buffer::projection::{TranscriptAction, message_block};
        use forge_buffer::document::BufferDocument;
        use forge_buffer::identity::DocumentId;

        let width = WidthProfile { columns: 24, ..WidthProfile::default() };
        let mut template = TranscriptRenderer::new(&width)?
            .response(BlockId("linked-prefix".into()), "template")?.block;
        let mut node = NodeState::new(FoldId(template.id.0.clone()), NodeKind::Message, NodeDisplay::Full);
        node.lifecycle = NodeLifecycle::Live;
        template.metadata.node = Some(node);
        let mut exchange = crate::storage::test::running_exchange("linked-prefix");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 2)?;
        let item = forge_provider_api::ItemId::new("linked-prefix")?;
        let mut text = format!("[Guide](docs.md) λ\n\n{}", "界".repeat(50));
        let initial = message_block(&template, &text, false, &width, &Default::default())?;
        let mut block = initial.block;
        let original = block.text.clone();
        let targets = block.metadata.target.clone();
        let target = targets[0].id.clone();
        let mut tail = initial.message_tail.context("settled link prevented the plain tail")?;
        let mut document = BufferDocument::new(DocumentId("linked-prefix".into()), vec![block.clone()])?;
        for (index, delta) in [" β", "\nnext 🦀", "\tend"].into_iter().enumerate() {
            let append = crate::exchange::MessageAppend {
                turn: address.clone(), item: item.clone(), turn_id: "turn".into(),
                message_id: "linked-prefix".into(), offset: text.len(), sequence: index as u64 + 1,
                text: delta.into(), elapsed_ms: 0, may_change_input_ownership: false,
            };
            text.push_str(delta);
            let TailEdit::Replace(next) = tail.append(&block, &append, &width)? else {
                panic!("plain suffix ran full projection for {delta:?}");
            };
            let fresh = message_block(&block, &text, false, &width, &Default::default())?;
            assert_eq!(*next, fresh.block);
            assert_eq!(next.metadata.target, targets);
            assert!(matches!(
                fresh.action.get(&target),
                Some(TranscriptAction::Url { url, .. }) if url == "docs.md"
            ));
            assert!(std::ptr::eq(original.row(0).unwrap(), next.text.row(0).unwrap()));
            let patch = document.replace_block((*next).clone())?.context("append needs a patch")?;
            assert_eq!(patch.text_edit.len(), 1);
            assert!(patch.text_edit[0].start_row >= 2);
            if !delta.contains('\n') {
                assert_eq!(
                    patch.text_edit[0].append_column,
                    Some(block.text.row(block.text.row_count() - 1).unwrap().len()),
                );
                assert_eq!(patch.text_edit[0].text.wire_rows(), [delta]);
            }
            block = *next;
        }
        for delta in [" [new]", "<https://example.net>", "\\("] {
            let append = crate::exchange::MessageAppend {
                turn: address.clone(), item: item.clone(), turn_id: "turn".into(),
                message_id: "linked-prefix".into(), offset: text.len(), sequence: 4,
                text: delta.into(), elapsed_ms: 0, may_change_input_ownership: false,
            };
            assert!(matches!(tail.append(&block, &append, &width)?, TailEdit::Reparse));
        }
        Ok(())
    }

    #[test]
    fn same_paragraph_prose_retains_inline_prefix_and_reference_candidates() -> Result<()> {
        use crate::buffer::projection::{TranscriptAction, message_block, message_suffix_block};
        use forge_buffer::{document::BufferDocument, identity::DocumentId};

        let width = WidthProfile::default();
        let template = TranscriptRenderer::new(&width)?.response(BlockId("inline-prose".into()), "template")?.block;
        let mut exchange = crate::storage::test::running_exchange("inline-prose");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 2)?;
        let item = forge_provider_api::ItemId::new("inline-prose")?;
        let append = |offset, sequence, text: &str| crate::exchange::MessageAppend {
            turn: address.clone(), item: item.clone(), turn_id: "turn".into(), message_id: "inline-prose".into(),
            offset, sequence, text: text.into(), elapsed_ms: 0, may_change_input_ownership: false,
        };
        for prefix in ["[Guide](docs.md) more prose", "[aside] more prose", "One &amp; more words", "One & more words"] {
            let mut text = prefix.to_owned();
            let initial = message_block(&template, &text, false, &width, &Default::default())?;
            let mut block = initial.block;
            let mut tail = initial.message_tail.context("final paragraph supplies an inline prose certificate")?;
            assert!(tail.inline_prose.is_some(), "{prefix}");
            let targets = block.metadata.target.clone();
            let mut document = BufferDocument::new(DocumentId("inline-prose".into()), vec![block.clone()])?;
            for (index, delta) in [" continues", " with λ", ", then more words"].into_iter().enumerate() {
                let append = append(text.len(), index as u64 + 1, delta);
                text.push_str(delta);
                let TailEdit::Replace(next) = tail.append(&block, &append, &width)? else {
                    anyhow::bail!("inline prose ran full projection for {prefix:?} and {delta:?}");
                };
                let fresh = message_block(&template, &text, false, &width, &Default::default())?;
                assert_eq!(*next, fresh.block);
                assert_eq!(next.metadata.target, targets);
                if let Some(target) = targets.first() {
                    assert!(matches!(fresh.action.get(&target.id), Some(TranscriptAction::Url { url, .. }) if url == "docs.md"));
                }
                let patch = document.replace_block((*next).clone())?.context("new inline prose patch")?;
                assert_eq!(patch.text_edit[0].append_column, Some(block.text.row(0).unwrap().len()));
                assert_eq!(patch.text_edit[0].text.wire_rows(), [delta]);
                block = *next;
            }
            for delimiter in ["]", "[additional]", "&amp;", "\nnext"] {
                assert!(matches!(tail.append(&block, &append(text.len(), 4, delimiter), &width)?, TailEdit::Reparse));
            }
            if prefix.starts_with("[aside]") {
                let definition = append(text.len(), 4, "\n\n[aside]: later.md");
                assert!(matches!(tail.append(&block, &definition, &width)?, TailEdit::Reparse));
                text.push_str(&definition.text);
                let suffix = tail.resolve_reference(&block, &text, &definition, &width)?
                    .context("plain prose preserved the retained reference candidate")?;
                let result = message_suffix_block(&block, suffix, &width)?.context("reference suffix projection")?;
                let fresh = message_block(&template, &text, false, &width, &Default::default())?;
                assert_eq!(result.block, fresh.block);
                assert!(matches!(result.action.values().next(), Some(TranscriptAction::Url { url, .. }) if url == "later.md"));
            }
        }
        Ok(())
    }

    #[test]
    fn structured_markdown_suffix_reuses_the_sealed_prefix() -> Result<()> {
        use crate::buffer::projection::{TranscriptAction, message_block, message_suffix_block};

        let width = WidthProfile::default();
        let mut template = TranscriptRenderer::new(&width)?
            .response(BlockId("structured-suffix".into()), "template")?.block;
        let mut node = NodeState::new(FoldId(template.id.0.clone()), NodeKind::Message, NodeDisplay::Full);
        node.lifecycle = NodeLifecycle::Live;
        template.metadata.node = Some(node);
        let mut exchange = crate::storage::test::running_exchange("structured-suffix");
        let address = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(address.clone(), 2)?;
        let item = forge_provider_api::ItemId::new("structured-suffix")?;
        let mut text = "[Guide](docs.md) λ and [later]\n\nRead ".to_owned();
        let initial = message_block(&template, &text, false, &width, &Default::default())?;
        let mut block = initial.block;
        let mut tail = initial.message_tail.context("top-level block provides a source seam")?;
        let mut action = initial.action;
        let append = |offset, sequence, delta: &str| crate::exchange::MessageAppend {
            turn: address.clone(), item: item.clone(), turn_id: "turn".into(),
            message_id: "structured-suffix".into(), offset, sequence,
            text: delta.into(), elapsed_ms: 0, may_change_input_ownership: false,
        };
        for (index, (delta, cut)) in [
            ("[details](next.md", 2),
            (") 🦀", 2),
            ("\n\n## Other *section*", 2),
            ("\n\n- [list entry](list.md)", 4),
            ("\n- [another entry](another.md)", 6),
        ].into_iter().enumerate() {
            let append = append(text.len(), index as u64 + 1, delta);
            text.push_str(delta);
            assert!(matches!(tail.append(&block, &append, &width)?, TailEdit::Reparse));
            let (suffix, next) = tail.resolve_source(&block, &text, &append, &width)?
                .context("no global dependency invalidates this suffix")?;
            assert_eq!(suffix.start_row, cut);
            let partial = message_suffix_block(&block, suffix, &width)?
                .context("source suffix preserves the preceding metadata")?;
            let fresh = message_block(&template, &text, false, &width, &Default::default())?;
            assert_eq!(partial.block, fresh.block, "{text:?}");
            for row in 0..cut {
                assert!(std::ptr::eq(block.text.row(row).unwrap(), partial.block.text.row(row).unwrap()));
            }
            for previous in &block.metadata.target {
                if previous.range.start.row >= cut {
                    action.remove(&previous.id);
                }
            }
            action.extend(partial.action);
            assert_eq!(action.len(), fresh.action.len());
            for (target, value) in &fresh.action {
                assert!(matches!((action.get(target), value), (
                    Some(TranscriptAction::Url { url: retained, .. }),
                    TranscriptAction::Url { url: fresh, .. },
                ) if retained == fresh));
            }
            block = partial.block;
            tail = next;
        }
        for delta in ["\n\n[later]: late.md", "\n\n[^note]: footnote", " \\(x\\)"] {
            let append = append(text.len(), 6, delta);
            let candidate = format!("{text}{delta}");
            assert!(tail.resolve_source(&block, &candidate, &append, &width)?.is_none());
        }
        Ok(())
    }

    /// Omit trailing blank preview rows without changing the expanded response.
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
        use forge_buffer::block::{Gutter, SourceOverlay, TextChunk};
        use forge_buffer::identity::TargetId;

        let width = WidthProfile::default();
        let mut source = TranscriptRenderer::new(&width)?
            .response(BlockId("annotation-preview".into()), "first\nsecond\nthird\nfourth")?
            .block;
        let id = FoldId("annotation-preview".into());
        let mut node = NodeState::new(id.clone(), NodeKind::Message, NodeDisplay::Preview);
        node.generation = 7;
        source.metadata.node = Some(node.clone());
        prepare(&mut source, &width)?;
        let point = |row, column| TextPosition { row, column };
        let crossing = TextRange { start: point(2, 0), end: point(3, 1) };
        let hidden = TextRange { start: point(3, 0), end: point(3, 1) };
        source.metadata.target = vec![
            TargetRange { id: TargetId("crossing".into()), range: crossing.clone() },
            TargetRange { id: TargetId("hidden".into()), range: hidden.clone() },
        ];
        source.metadata.visible_decoration = vec![
            Decoration { range: crossing.clone(), capture: "Visible".into(), priority: 10 },
            Decoration { range: hidden.clone(), capture: "Hidden".into(), priority: 10 },
        ];
        let overlay = |range| SourceOverlay {
            range,
            text: "hint".into(),
            capture: "Hint".into(),
            priority: 10,
        };
        source.metadata.source_overlay = vec![
            overlay(TextRange { start: point(0, 0), end: point(0, 1) }),
            overlay(hidden),
        ];
        let gutter = |position| Gutter {
            position,
            placement: Default::default(),
            chunk: vec![TextChunk { text: "hint".into(), capture: "Hint".into() }],
            priority: 10,
        };
        source.metadata.gutter = vec![gutter(point(1, 0)), gutter(point(3, 0))];

        let preview = project(&source, &node, Some(false))?;
        preview.validate()?;
        assert_eq!(preview.metadata.target.len(), 1);
        assert_eq!(preview.metadata.target[0].id, TargetId("crossing".into()));
        assert_eq!(preview.metadata.target[0].range.end, point(3, 0));
        assert_eq!(preview.metadata.visible_decoration.len(), 1);
        assert_eq!(preview.metadata.visible_decoration[0].range.end, point(3, 0));
        assert_eq!(preview.metadata.source_overlay, source.metadata.source_overlay[..1]);
        assert_eq!(preview.metadata.gutter, source.metadata.gutter[..1]);
        assert_eq!(preview.metadata.fold[0].end.position, point(3, 0));
        let projected_node = preview.metadata.node.unwrap();
        assert_eq!(projected_node.id, id);
        assert_eq!(projected_node.generation, 7);
        assert_eq!(projected_node.loaded_rows, 3);

        let expanded = project(&source, &node, Some(true))?;
        expanded.validate()?;
        assert_eq!(expanded.metadata.target, source.metadata.target);
        assert_eq!(expanded.metadata.source_overlay, source.metadata.source_overlay);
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
