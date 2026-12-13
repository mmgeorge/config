//! Identify independently renderable ranges of a growing transcript.

use super::{CodeBlockKind, Event, Parser, SourceExtent, Tag, parser_options, record_span};
use forge_buffer::ContractError;
use forge_buffer::block::{BufferBlock, TextPosition, TextRange};
use forge_buffer::text::BufferText;
use std::ops::Range;

/// Keep only offsets into the owning message. A new reference can invalidate the prefix.
#[derive(Clone, Copy, Default)]
pub struct MarkdownStream {
    start: usize,
    end: usize,
    fence: Option<Fence>,
}

/// Describe the changed part of a stream in authored UTF-8 bytes.
pub struct MarkdownUpdate {
    /// A top-level fenced block requires independent syntax ownership.
    pub has_fence: bool,
    /// Include the previous tail and any newly completed siblings in document order.
    pub ranges: Vec<Range<usize>>,
    /// Retain the new tail for the next append.
    pub stream: MarkdownStream,
}

#[derive(Clone, Copy)]
struct Fence {
    marker: u8,
    width: usize,
    body: usize,
}

impl MarkdownStream {
    /// Get the start of the mutable suffix.
    pub fn start(self) -> usize {
        self.start
    }

    /// Check whether the final fenced source still lacks its closing delimiter.
    pub fn open_fence(self) -> bool {
        self.fence.is_some()
    }

    /// Advance a verified plain append that cannot introduce a block boundary.
    pub fn append_prose(mut self, source: &str, offset: usize) -> Option<Self> {
        if self.end != offset
            || self.fence.is_some()
            || source.get(offset..)?.contains('\n')
            || source.get(..offset)?.ends_with('\n')
        {
            return None;
        }
        self.end = source.len();
        Some(self)
    }

    /// Parse only the unsealed suffix. Decline a splice if a new definition could affect
    /// earlier blocks or if a caller replaced the source instead of extending it.
    pub fn update(self, source: &str, offset: usize) -> Option<MarkdownUpdate> {
        if self.end != offset || offset > source.len() {
            return None;
        }
        let tail = source.get(self.start..)?;
        let parser = Parser::new_ext(tail, parser_options());
        if tail.contains("[^")
            || tail.contains(r"\[")
            || parser.reference_definitions().iter().next().is_some()
        {
            return None;
        }
        let mut depth = 0;
        let mut start = self.start;
        let mut ranges = Vec::new();
        let mut previous = false;
        let mut after_fence = false;
        let mut has_fence = false;
        let mut fence = None;
        for (event, range) in parser.into_offset_iter() {
            match event {
                Event::Start(tag) => {
                    if depth == 0 {
                        let at = self.start + range.start;
                        let prefix = &source[start..at];
                        if (previous && prefix.ends_with("\n\n")
                            || after_fence && prefix.ends_with('\n'))
                            && !prefix.ends_with("\r\n")
                            && !prefix.ends_with("\r\n\n")
                        {
                            ranges.push(start..at - 1);
                            start = at;
                        }
                        after_fence = matches!(tag, Tag::CodeBlock(CodeBlockKind::Fenced(_)));
                        has_fence |= after_fence;
                        previous = matches!(
                            tag,
                            Tag::Paragraph
                                | Tag::Heading { .. }
                                | Tag::CodeBlock(CodeBlockKind::Fenced(_))
                                | Tag::Table(_)
                        );
                        if let Tag::CodeBlock(CodeBlockKind::Fenced(_)) = tag {
                            let raw = tail.get(range.clone())?;
                            let marker = *raw.as_bytes().first()?;
                            let width = raw.bytes().take_while(|&byte| byte == marker).count();
                            let body = at + raw.find('\n').unwrap_or(raw.len());
                            let delimiter = Fence {
                                marker,
                                width,
                                body,
                            };
                            if !raw.contains('\n') || !delimiter.closed(raw) {
                                fence = Some(delimiter);
                            }
                        }
                    }
                    depth += 1;
                }
                Event::End(_) => depth -= 1,
                _ => {}
            }
        }
        ranges.push(start..source.len());
        Some(MarkdownUpdate {
            has_fence,
            ranges,
            stream: Self {
                start,
                end: source.len(),
                fence,
            },
        })
    }

    /// Extend ordinary body text without parsing earlier source or inspecting other blocks.
    fn append_literal(mut self, source: &str, offset: usize) -> Option<Self> {
        let fence = self.fence?;
        if self.end != offset
            || offset <= fence.body
            || source.as_bytes().get(fence.body) != Some(&b'\n')
        {
            return None;
        }
        let delta = source.get(offset..)?;
        if delta
            .bytes()
            .any(|byte| byte == fence.marker || matches!(byte, b'\r' | b'\0'))
        {
            return None;
        }
        self.end = source.len();
        Some(self)
    }

    /// Append to an ordinary unindented code line. Reparse ambiguous delimiters,
    /// linked excerpts, and line boundaries through the normal layout path.
    pub fn extend_code(
        self,
        source: &str,
        offset: usize,
        block: &BufferBlock,
    ) -> Result<Option<(Self, BufferBlock)>, ContractError> {
        let Some(next) = self.append_literal(source, offset) else {
            return Ok(None);
        };
        let delta = &source[offset..];
        if delta.is_empty()
            || delta.contains('\n')
            || source[..offset].ends_with('\n')
            || !block.metadata.target.is_empty()
            || !block.metadata.fold.is_empty()
            || !block.metadata.visible_decoration.is_empty()
        {
            return Ok(None);
        }
        let Some(last) = block.metadata.markdown_segment.last() else {
            return Ok(None);
        };
        let start = last.display.end;
        if last.source.end != offset
            || start.row + 1 != block.text.row_count()
            || block.text.row_byte_count(start.row) != Some(start.column)
            || !block
                .metadata
                .decoration
                .iter()
                .rev()
                .any(|span| span.range.end == start && span.capture == "RenderMarkdownCode")
        {
            return Ok(None);
        }
        let mut replacement = block.clone();
        replacement.text = block
            .text
            .append_to_last_row(BufferText::from_rows([delta])?)?;
        let end = TextPosition {
            row: start.row,
            column: start.column + delta.len(),
        };
        record_span(
            &mut replacement.metadata,
            TextRange { start, end },
            Some(SourceExtent {
                bytes: offset..source.len(),
                identity: true,
            }),
            None,
            &["RenderMarkdownCode"],
            None,
        );
        Ok(Some((next, replacement)))
    }
}

impl Fence {
    /// Check the final physical line. The parser also emits End for unfinished fences.
    fn closed(self, raw: &str) -> bool {
        let line = raw
            .trim_end_matches(['\r', '\n'])
            .rsplit('\n')
            .next()
            .unwrap_or("");
        let closing = line.trim_start_matches(' ');
        line.len() - closing.len() <= 3
            && closing.trim_end().len() >= self.width
            && closing.trim_end().bytes().all(|byte| byte == self.marker)
            && raw.trim_end_matches(['\r', '\n']).contains('\n')
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn streaming_ranges_match_transcript_rows() -> Result<(), ContractError> {
        use crate::markdown::MarkdownRenderer;
        use forge_buffer::{identity::BlockId, width::WidthProfile};
        let width = WidthProfile::default();
        let rows = |source: &str| -> Result<Vec<String>, ContractError> {
            let rendered =
                MarkdownRenderer::render_transcript(BlockId("answer".into()), source, &width)?;
            Ok(rendered
                .block
                .text
                .rows()
                .map(|row| row.to_string())
                .collect())
        };
        for source in [
            "A\n\n```rust\nfn f() {}\n```\n\nMore",
            "```rust\nfn f() {}\n```\nMore",
            "# Title\n\nFirst **strong**\n\nSecond λ\n\n- item\n- item",
        ] {
            let update = MarkdownStream::default().update(source, 0).unwrap();
            let mut actual = Vec::new();
            for range in update.ranges {
                actual.extend(rows(&source[range])?);
            }
            assert_eq!(actual, rows(source)?, "{source}");
        }
        Ok(())
    }

    #[test]
    fn streaming_boundaries_keep_fences_and_containers_intact() {
        let source = "A\n\n```rust\nfn a() {}\n\nfn b() {}\n```\n\nMore";
        let change = MarkdownStream::default().update(source, 0).unwrap();
        assert_eq!(change.ranges.len(), 3);
        assert!(!change.stream.open_fence());
        assert_eq!(&source[change.stream.start()..], "More");
        let extended = format!("{source} prose");
        let next = change.stream.update(&extended, source.len()).unwrap();
        assert_eq!(next.ranges, vec![change.stream.start()..extended.len()]);
        assert!(
            next.stream
                .update(&format!("{extended}\n\n[x]: /doc"), extended.len())
                .is_none()
        );
    }
}
