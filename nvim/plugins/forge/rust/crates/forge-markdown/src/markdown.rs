use std::borrow::Cow;
use std::collections::{HashMap, hash_map::DefaultHasher};
use std::hash::{Hash, Hasher};
use std::ops::Range;

use pulldown_cmark::{CodeBlockKind, Event, HeadingLevel, Options, Parser, Tag, TagEnd};
use unicode_segmentation::UnicodeSegmentation;

use crate::suggestion::SuggestionFence;
use forge_buffer::ContractError;
use forge_buffer::block::{
    BlockMetadata, BufferBlock, Decoration, MarkdownSegment, TargetRange, TextPosition, TextRange,
};
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::text::BufferText;
use forge_buffer::width::{LayoutWidth, WidthProfile};

pub mod stream;
mod table;

/// Connect an activation target in rendered Markdown to its destination.
#[derive(serde::Serialize)]
pub struct MarkdownLink {
    pub target: TargetId,
    pub destination: String,
    pub kind: MarkdownLinkKind,
}

/// Identify the Markdown construct that owns a link's activation range.
#[derive(Clone, Copy, Debug, PartialEq, Eq, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub enum MarkdownLinkKind {
    /// A Markdown link with a visible label.
    Inline,
    /// A fenced source excerpt with its own code highlighting.
    CodeFence,
    /// A verified file row, preceded by this many Markdown container bytes.
    SourceLine { prefix: usize },
}

pub struct RenderedMarkdown {
    pub block: BufferBlock,
    pub link: Vec<MarkdownLink>,
    pub source: Vec<MarkdownSourceRange>,
    pub code: Vec<MarkdownCode>,
    /// Parsed formulae eligible for host conversion.
    pub math: Vec<MarkdownFormula>,
    /// Completed source-linked fences whose authored code remains in the projected text.
    pub linked_fence: Vec<LinkedCodeFence>,
    /// Closed empty fences requesting a Git revision comparison.
    pub linked_diff: Vec<LinkedDiffFence>,
    /// Closed fences whose info string starts with `suggestion`, in source order.
    pub suggestion_fence: Vec<crate::suggestion::SuggestionFence>,
    /// Preview installed by `suggestion::project` for a valid reply suggestion.
    pub suggestion: Option<crate::suggestion::RenderedSuggestion>,
    /// Last top-level block separated from a sealed paragraph or heading by a blank line.
    pub source_tail: Option<MarkdownSourceTail>,
    source_tail_allowed: bool,
}

/// A parsed formula and the authored bytes that own it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct MarkdownFormula {
    /// Formula body without its delimiters.
    pub expression: String,
    /// Delimiter-inclusive UTF-8 source byte range.
    pub source: Range<usize>,
    /// Whether this formula occupies a display block.
    pub display: bool,
}

/// Reprojected rows after a sealed Markdown prefix.
pub struct MarkdownSuffixReplacement {
    /// First output row replaced by the projection.
    pub start_row: usize,
    /// Replacement rows with local positions and original link identities.
    pub suffix: RenderedMarkdown,
}

/// Source seam after a sealed block in a document without global link or footnote definitions.
#[derive(Clone, Copy)]
pub struct MarkdownSourceTail {
    byte: usize,
    row: usize,
}

/// A file comparison between repository revisions.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct LinkedDiffFence {
    pub path: String,
    /// Explicit base revision. When omitted, use the head's first parent.
    pub base: Option<String>,
    /// Commit or branch at the new side.
    pub head: String,
    /// Zero-based, end-exclusive lines on the new side.
    pub lines: Option<Range<usize>>,
    pub row: usize,
}

impl LinkedDiffFence {
    fn parse(info: &str, row: usize) -> Option<Self> {
        let mut fields = info.split_ascii_whitespace();
        if fields.next()? != "diff" {
            return None;
        }
        let destination = fields.next()?;
        if fields.next().is_some() {
            return None;
        }
        let (address, lines) = if destination.contains('#') {
            let (_, address, lines) = source_fence_destination(info)?;
            (address, Some(lines))
        } else {
            (destination, None)
        };
        let (path, revisions) = address.split_once('@')?;
        let (base, head) = if let Some((base, head)) = revisions.split_once("..") {
            (Some(diff_revision(base)?), diff_revision(head)?)
        } else {
            (None, diff_revision(revisions)?)
        };
        let path = crate::suggestion::percent_decode(path)?;
        if path.contains([':', '\\'])
            || path.contains(char::is_control)
            || path.split('/').any(|part| matches!(part, "" | "." | ".."))
        {
            return None;
        }
        Some(Self {
            path,
            base,
            head,
            lines,
            row,
        })
    }
}

/// Accept a branch, tag or object spelling and exclude revision operators.
fn diff_revision(reference: &str) -> Option<String> {
    (!reference.is_empty()
        && !reference.starts_with(['-', '.', '/'])
        && !reference.ends_with(['.', '/'])
        && !reference.contains("//")
        && !reference.contains("..")
        && !reference
            .chars()
            .any(|c| c.is_control() || c.is_whitespace() || "^~:?*[\\@#".contains(c)))
    .then(|| reference.to_owned())
}

/// Authored code and its claimed location in a workspace file.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct LinkedCodeFence {
    /// Percent-encoded workspace-relative path from the fence header.
    pub path: String,
    /// Zero-based, end-exclusive file rows.
    pub source: Range<usize>,
    /// First authored code row in the Markdown block.
    pub first_row: usize,
    /// Byte column of the opening fence before transcript layout padding.
    pub indent: usize,
    /// Literal fenced code with Markdown container prefixes removed.
    pub text: String,
}

/// Literal code rows and their positions after Markdown container prefixes are rendered.
#[derive(Clone, Debug, PartialEq, Eq, serde::Serialize)]
pub struct MarkdownCode {
    pub language: String,
    pub row: Vec<MarkdownCodeRow>,
}

/// One physical code row, independent of native window wrapping.
#[derive(Clone, Debug, PartialEq, Eq, serde::Serialize)]
pub struct MarkdownCodeRow {
    pub position: TextPosition,
    pub text: String,
}

impl MarkdownCode {
    /// Charge retained source and row mapping storage to the presentation owner.
    pub fn retained_bytes(&self) -> usize {
        self.language.capacity()
            + self.row.capacity() * std::mem::size_of::<MarkdownCodeRow>()
            + self
                .row
                .iter()
                .map(|row| row.text.capacity())
                .sum::<usize>()
    }
}

/// Zero-based source rows and the rendered rows that retain their content.
///
/// Wrapped source rows span several output rows. Joined source rows share output rows.
/// Removed delimiters use the next represented row, or the previous row at the end.
/// Interior blank source rows retain their own output rows. Each input row occurs
/// exactly once in the source map.
#[derive(Clone, Debug, PartialEq, Eq, serde::Serialize)]
pub struct MarkdownSourceRange {
    pub source: Range<usize>,
    pub output: Range<usize>,
}

pub struct MarkdownRenderer;

struct RenderState<'profile> {
    profile: LayoutWidth<'profile>,
    table: Option<table::Table>,
    row: Vec<String>,
    metadata: BlockMetadata,
    capture: Vec<&'static str>,
    link: Vec<MarkdownLink>,
    active_link: Vec<TargetId>,
    list: Vec<Option<u64>>,
    quote_depth: usize,
    code: bool,
    code_block: Vec<MarkdownCode>,
    source_row: Range<usize>,
    source_output: Vec<Option<Range<usize>>>,
    pending_source: Option<MarkdownSourceRange>,
}

#[derive(Clone)]
struct SourceExtent {
    bytes: Range<usize>,
    identity: bool,
}

impl SourceExtent {
    fn of(source: &str, bytes: Range<usize>, text: &str) -> Self {
        if let Some(start) = source[bytes.clone()].find(text) {
            let start = bytes.start + start;
            return Self {
                bytes: start..start + text.len(),
                identity: true,
            };
        }
        Self {
            bytes,
            identity: false,
        }
    }

    fn slice(&self, range: Range<usize>) -> Self {
        if self.identity {
            let start = self.bytes.start;
            Self {
                bytes: start + range.start..start + range.end,
                identity: true,
            }
        } else {
            self.clone()
        }
    }
}

fn row_range(row: usize, start: usize, end: usize) -> TextRange {
    TextRange {
        start: TextPosition { row, column: start },
        end: TextPosition { row, column: end },
    }
}

fn heading_highlights(level: HeadingLevel) -> (&'static str, &'static str) {
    match level {
        HeadingLevel::H1 => ("ForgeMarkdownH1", "ForgeMarkdownH1Bg"),
        HeadingLevel::H2 => ("ForgeMarkdownH2", "ForgeMarkdownH2Bg"),
        HeadingLevel::H3 => ("ForgeMarkdownH3", "ForgeMarkdownH3Bg"),
        HeadingLevel::H4 => ("ForgeMarkdownH4", "ForgeMarkdownH4Bg"),
        HeadingLevel::H5 => ("ForgeMarkdownH5", "ForgeMarkdownH5Bg"),
        HeadingLevel::H6 => ("ForgeMarkdownH6", "ForgeMarkdownH6Bg"),
    }
}

fn parser_options() -> Options {
    Options::ENABLE_TABLES
        | Options::ENABLE_STRIKETHROUGH
        | Options::ENABLE_TASKLISTS
        | Options::ENABLE_FOOTNOTES
        | Options::ENABLE_MATH
}

fn normalize_math(source: &str) -> (Cow<'_, str>, Vec<usize>) {
    if !source.contains(r"\(") && !source.contains(r"\[") {
        return (Cow::Borrowed(source), Vec::new());
    }
    let protected: Vec<_> = Parser::new_ext(source, parser_options())
        .into_offset_iter()
        .filter_map(|(event, range)| {
            matches!(
                event,
                Event::Start(Tag::CodeBlock(_))
                    | Event::Code(_)
                    | Event::InlineMath(_)
                    | Event::DisplayMath(_)
            )
            .then_some(range)
        })
        .collect();
    let unescaped = |position| {
        source[..position]
            .bytes()
            .rev()
            .take_while(|&byte| byte == b'\\')
            .count()
            .is_multiple_of(2)
    };
    let mut output = String::new();
    let mut removed = Vec::new();
    let mut copied = 0;
    for (open, marker) in source.match_indices('\\').filter_map(|(start, _)| {
        source
            .as_bytes()
            .get(start + 1)
            .filter(|&&byte| matches!(byte, b'(' | b'['))
            .map(|&byte| (start, byte))
    }) {
        if open < copied || !unescaped(open) {
            continue;
        }
        let (closing, delimiter) = if marker == b'(' {
            (r"\)", "$")
        } else {
            (r"\]", "$$")
        };
        let body = open + 2;
        let Some(close) = source[body..]
            .match_indices(closing)
            .map(|(offset, _)| body + offset)
            .find(|&position| unescaped(position))
        else {
            continue;
        };
        if close == body
            || (marker == b'(' && source[body..close].contains('\n'))
            || protected
                .iter()
                .any(|range| range.start < close + 2 && open < range.end)
        {
            continue;
        }
        output.push_str(&source[copied..open]);
        output.push_str(delimiter);
        if delimiter.len() == 1 {
            removed.push(output.len());
        }
        output.push_str(&source[body..close]);
        output.push_str(delimiter);
        if delimiter.len() == 1 {
            removed.push(output.len());
        }
        copied = close + 2;
    }
    if copied == 0 {
        return (Cow::Borrowed(source), removed);
    }
    output.push_str(&source[copied..]);
    (Cow::Owned(output), removed)
}

fn record_span(
    metadata: &mut BlockMetadata,
    range: TextRange,
    source: Option<SourceExtent>,
    cell: Option<usize>,
    captures: &[&'static str],
    target: Option<&TargetId>,
) {
    for &capture in captures {
        if let Some(previous) = metadata
            .decoration
            .iter_mut()
            .rev()
            .take(captures.len())
            .find(|previous| previous.capture == capture && previous.range.end == range.start)
        {
            previous.range.end = range.end;
        } else {
            metadata.decoration.push(Decoration {
                range: range.clone(),
                capture: capture.to_owned(),
                priority: match capture {
                    "ForgeMarkdownCode" => 90,
                    "ForgeMarkdownLink" => 120,
                    _ => 110,
                },
            });
        }
    }
    if let Some(target) = target {
        if let Some(previous) = metadata
            .target
            .last_mut()
            .filter(|previous| previous.id == *target && previous.range.end == range.start)
        {
            previous.range.end = range.end;
        } else {
            metadata.target.push(TargetRange {
                id: target.clone(),
                range: range.clone(),
            });
        }
    }
    if let Some(source) = source {
        if let Some(previous) = metadata.markdown_segment.last_mut().filter(|previous| {
            source.identity
                && previous.source.end == source.bytes.start
                && previous.display.end == range.start
                && previous.cell == cell
                && previous.source.len()
                    == previous.display.end.column - previous.display.start.column
        }) {
            previous.display.end = range.end;
            previous.source.end = source.bytes.end;
        } else {
            metadata.markdown_segment.push(MarkdownSegment {
                display: range,
                source: source.bytes,
                cell,
                join: String::new(),
            });
        }
    }
}

impl MarkdownRenderer {
    /// Certify rows whose bytes a transcript may display and append directly.
    pub fn transcript_identity(source: &str) -> bool {
        source.split('\n').all(|line| {
            line.chars()
                .next()
                .is_none_or(|first| !first.is_ascii_digit() && !first.is_whitespace())
                && line.chars().all(|character| {
                    !matches!(
                        character,
                        '\0' | '\r'
                            | '#'
                            | '-'
                            | '+'
                            | '*'
                            | '_'
                            | '~'
                            | '>'
                            | '<'
                            | '|'
                            | '`'
                            | '['
                            | ']'
                            | '&'
                            | '\\'
                            | '$'
                            | '='
                    )
                })
        })
    }

    /// Extract the first sentence or standalone heading for a single-line status preview.
    pub fn sentence_preview(source: &str) -> Option<String> {
        let mut prose = String::new();
        let mut first_break = None;
        let mut leading_strong = false;
        let mut closed_heading = false;
        let (normalized, _) = normalize_math(source);
        for event in Parser::new_ext(&normalized, parser_options()) {
            match event {
                Event::Start(Tag::Strong) if closed_heading => break,
                Event::Start(Tag::Strong) if prose.trim().is_empty() => leading_strong = true,
                Event::End(TagEnd::Strong) if leading_strong => {
                    leading_strong = false;
                    closed_heading = true;
                }
                Event::Text(text)
                | Event::Code(text)
                | Event::InlineMath(text)
                | Event::DisplayMath(text) => {
                    if closed_heading && !text.trim().is_empty() {
                        closed_heading = false;
                    }
                    prose.push_str(&text);
                }
                Event::SoftBreak if closed_heading => break,
                Event::SoftBreak => {
                    if !leading_strong && !prose.trim().is_empty() {
                        first_break.get_or_insert(prose.len());
                    }
                    prose.push(' ');
                }
                Event::HardBreak
                | Event::End(TagEnd::Paragraph | TagEnd::Heading(_) | TagEnd::Item)
                    if !prose.trim().is_empty() =>
                {
                    break;
                }
                _ => {}
            }
        }
        let sentence = prose.unicode_sentences().next()?.trim_end();
        let ending = sentence.trim_end_matches(['"', '\'', '’', '”', ')', ']', '}']);
        let sentence = if ending.ends_with(['.', '!', '?', '…', '。', '！', '？']) {
            sentence
        } else {
            sentence
                .get(..first_break.unwrap_or(sentence.len()))
                .unwrap_or(sentence)
        };
        Some(sentence.split_whitespace().collect::<Vec<_>>().join(" "))
    }

    /// Select the first thought sentence and project its inline styles onto a single row.
    pub fn styled_sentence(
        id: BlockId,
        source: &str,
        profile: &WidthProfile,
    ) -> Result<Option<RenderedMarkdown>, ContractError> {
        let Some(sentence) = Self::sentence_preview(source).filter(|sentence| !sentence.is_empty())
        else {
            return Ok(None);
        };
        let mut rendered = Self::render_transcript(id, source, profile)?;
        let mut cursor = 0;
        let mut metadata = BlockMetadata::default();
        for item in &rendered.block.metadata.markdown_segment {
            let range = &item.display;
            let row = rendered
                .block
                .text
                .row(range.start.row)
                .expect("validated display row");
            let content = &row[range.start.column..range.end.column];
            for (offset, character) in content.char_indices() {
                if cursor == sentence.len() {
                    break;
                }
                let visible = if character.is_whitespace() {
                    ' '
                } else {
                    character
                };
                if visible != ' ' && sentence[cursor..].starts_with(' ') {
                    cursor += 1;
                }
                if !sentence[cursor..].starts_with(visible) {
                    continue;
                }
                let column = range.start.column + offset;
                let position = TextPosition {
                    row: range.start.row,
                    column,
                };
                let end = cursor + visible.len_utf8();
                let captures: Vec<_> = rendered
                    .block
                    .metadata
                    .decoration
                    .iter()
                    .filter(|span| span.range.start <= position && position < span.range.end)
                    .collect();
                for span in captures {
                    let display = row_range(0, cursor, end);
                    if let Some(previous) = metadata.decoration.iter_mut().rev().find(|previous| {
                        previous.capture == span.capture && previous.range.end == display.start
                    }) {
                        previous.range.end = display.end;
                    } else {
                        metadata.decoration.push(Decoration {
                            range: display,
                            ..span.clone()
                        });
                    }
                }
                let exact = item.source.len() == content.len();
                let extent = SourceExtent {
                    bytes: item.source.clone(),
                    identity: exact,
                };
                record_span(
                    &mut metadata,
                    row_range(0, cursor, end),
                    Some(extent.slice(offset..offset + character.len_utf8())),
                    None,
                    &[],
                    rendered.block.target_at(position),
                );
                cursor = end;
            }
        }
        rendered.block.text = BufferText::from_rows([sentence])?;
        rendered.block.metadata = metadata;
        rendered.source.clear();
        rendered.code.clear();
        rendered.linked_fence.clear();
        rendered.linked_diff.clear();
        rendered.suggestion_fence.clear();
        rendered.suggestion = None;
        rendered.math.clear();
        rendered.link.retain(|link| {
            rendered
                .block
                .metadata
                .target
                .iter()
                .any(|target| link.target == target.id)
        });
        rendered.block.validate()?;
        Ok(Some(rendered))
    }

    /// Return inline code spans and their byte ranges in the original Markdown.
    pub fn inline_code(source: &str) -> Vec<(Range<usize>, String)> {
        Parser::new_ext(source, Options::all())
            .into_offset_iter()
            .filter_map(|(event, range)| {
                if let Event::Code(text) = event {
                    Some((range, text.into_string()))
                } else {
                    None
                }
            })
            .collect()
    }

    /// Preserves physical source rows and delimiters while decorating Markdown spans.
    ///
    /// Views retain responsibility for soft wrapping. Source and output row identities
    /// remain equal, including blank and trailing rows, so annotations keep exact anchors.
    pub fn source(
        id: BlockId,
        source: &str,
        profile: &WidthProfile,
    ) -> Result<RenderedMarkdown, ContractError> {
        Self::project_source(id, source, profile.into(), false)
    }

    /// Presents labelled links, file and web alike, as their labels, retaining destinations as
    /// link targets and physical rows. A view measures soft wrapping with `linebreak` on the
    /// buffer text, concealed or not, so a destination left in the row would wrap it early.
    /// Linked fences retain their source text and bind the block to its file location.
    pub fn link_labels<'profile>(
        id: BlockId,
        source: &str,
        profile: impl Into<LayoutWidth<'profile>>,
    ) -> Result<RenderedMarkdown, ContractError> {
        Self::project_source(id, source, profile.into(), true)
    }

    fn project_source(
        id: BlockId,
        source: &str,
        profile: LayoutWidth<'_>,
        labels: bool,
    ) -> Result<RenderedMarkdown, ContractError> {
        id.validate()?;
        profile.validate()?;
        if source.contains('\0') {
            return Err(ContractError("Markdown source contains NUL"));
        }
        let row: Vec<_> = source.split('\n').collect();
        let mut offset = 0;
        let start: Vec<_> = row
            .iter()
            .map(|line| {
                let current = offset;
                offset += line.len() + 1;
                current
            })
            .collect();
        let mut metadata = BlockMetadata::default();
        let mut link = Vec::new();
        let position_at = |offset| {
            let row = start
                .partition_point(|row_start| *row_start <= offset)
                .saturating_sub(1);
            TextPosition {
                row,
                column: offset - start[row],
            }
        };
        let mut add_link = |range: &Range<usize>, destination: String, kind| {
            let target = link_target(&id, range.start, &destination);
            metadata.target.push(TargetRange {
                id: target.clone(),
                range: TextRange {
                    start: position_at(range.start),
                    end: position_at(range.end),
                },
            });
            link.push(MarkdownLink {
                target,
                destination,
                kind,
            });
        };
        let mut labelled_link: Option<(Range<usize>, Option<Range<usize>>)> = None;
        let mut omission = Vec::new();
        let mut linked_fence = Vec::new();
        let mut open_fence: Option<LinkedCodeFence> = None;
        let parser = Parser::new_ext(source, Options::all());
        for (event, range) in parser.into_offset_iter() {
            if matches!(event, Event::End(TagEnd::Link)) {
                if let Some((whole, Some(label))) = labelled_link.take() {
                    omission.extend([whole.start..label.start, label.end..whole.end]);
                }
            } else if let Some((_, label)) = &mut labelled_link {
                match label {
                    Some(label) => {
                        label.start = label.start.min(range.start);
                        label.end = label.end.max(range.end);
                    }
                    None => *label = Some(range.clone()),
                }
            }
            let mut heading_background = None;
            let capture = match event {
                Event::Text(ref text) if open_fence.is_some() => {
                    if let Some(fence) = &mut open_fence {
                        fence.text.push_str(text);
                    }
                    continue;
                }
                Event::End(TagEnd::CodeBlock) => {
                    if let Some(fence) = open_fence.take() {
                        let end = position_at(range.end);
                        // An implicitly closed fence ends on its body or at the next row start.
                        if end.column > 0
                            && fence.first_row < end.row
                            && fence.first_row + fence.text.lines().count() == end.row
                        {
                            linked_fence.push(fence);
                        }
                    }
                    continue;
                }
                Event::Start(Tag::Heading { level, .. }) => {
                    let (foreground, background) = heading_highlights(level);
                    heading_background = Some(background);
                    foreground
                }
                Event::Start(Tag::Emphasis) => "@markup.italic.markdown_inline",
                Event::Start(Tag::Strong) => "@markup.strong.markdown_inline",
                Event::Start(Tag::Strikethrough) => "@markup.strikethrough.markdown_inline",
                Event::Start(Tag::CodeBlock(kind)) => {
                    if labels
                        && let CodeBlockKind::Fenced(info) = kind
                        && let Some((destination, path, source)) = source_link(&info)
                    {
                        add_link(&range, destination.to_owned(), MarkdownLinkKind::CodeFence);
                        let opening = position_at(range.start);
                        open_fence = Some(LinkedCodeFence {
                            path: path.to_owned(),
                            source,
                            first_row: opening.row + 1,
                            indent: opening.column,
                            text: String::new(),
                        });
                    }
                    "ForgeMarkdownCode"
                }
                Event::Code(_) => "ForgeMarkdownCodeInline",
                Event::InlineMath(_) | Event::DisplayMath(_) => "ForgeMarkdownMath",
                Event::Html(text) | Event::InlineHtml(text)
                    if text.trim_start().starts_with("<!--") =>
                {
                    "ForgeMarkdownHtmlComment"
                }
                Event::Rule => "ForgeMarkdownDash",
                Event::TaskListMarker(true) => "ForgeMarkdownChecked",
                Event::TaskListMarker(false) => "ForgeMarkdownUnchecked",
                Event::Start(Tag::Link { dest_url, .. }) => {
                    if labels {
                        labelled_link = Some((range.clone(), None));
                    }
                    add_link(&range, dest_url.into_string(), MarkdownLinkKind::Inline);
                    "ForgeMarkdownLink"
                }
                _ => continue,
            };
            let first = start
                .partition_point(|offset| *offset <= range.start)
                .saturating_sub(1);
            let last = start
                .partition_point(|offset| *offset <= range.end.saturating_sub(1))
                .saturating_sub(1);
            for source_row in first..=last {
                let first_column = range
                    .start
                    .saturating_sub(start[source_row])
                    .min(row[source_row].len());
                let last_column = range
                    .end
                    .saturating_sub(start[source_row])
                    .min(row[source_row].len());
                if first_column < last_column {
                    let range = row_range(source_row, first_column, last_column);
                    if let Some(background) = heading_background {
                        metadata.decoration.push(Decoration {
                            range: range.clone(),
                            capture: background.into(),
                            priority: 90,
                        });
                    }
                    metadata.decoration.push(Decoration {
                        range,
                        capture: capture.into(),
                        priority: 100,
                    });
                }
            }
        }
        let text = if omission.is_empty() {
            BufferText::from_rows(&row)?
        } else {
            project_link_labels(source, &start, &omission, &mut metadata)?
        };
        let source_map = (0..row.len())
            .map(|row| MarkdownSourceRange {
                source: row..row + 1,
                output: row..row + 1,
            })
            .collect();
        let block = BufferBlock { id, text, metadata };
        block.validate()?;
        Ok(RenderedMarkdown {
            block,
            link,
            source: source_map,
            code: Vec::new(),
            math: Vec::new(),
            linked_fence,
            linked_diff: Vec::new(),
            suggestion_fence: Vec::new(),
            suggestion: None,
            source_tail: None,
            source_tail_allowed: false,
        })
    }

    /// Produces read-only presentation. Editable bodies retain their original source rows.
    pub fn render<'profile>(
        id: BlockId,
        source: &str,
        profile: impl Into<LayoutWidth<'profile>>,
    ) -> Result<RenderedMarkdown, ContractError> {
        Self::render_layout(id, source, profile.into(), false, None, 0)
    }

    /// Lay out tables in physical rows and let the transcript window soft-wrap prose.
    pub fn render_transcript<'profile>(
        id: BlockId,
        source: &str,
        profile: impl Into<LayoutWidth<'profile>>,
    ) -> Result<RenderedMarkdown, ContractError> {
        let profile = profile.into();
        if Self::transcript_identity(source) {
            id.validate()?;
            profile.validate()?;
            let text = BufferText::from_rows(source.split('\n'))?;
            let source = (0..text.row_count())
                .map(|row| MarkdownSourceRange {
                    source: row..row + 1,
                    output: row..row + 1,
                })
                .collect();
            return Ok(RenderedMarkdown {
                block: BufferBlock {
                    id,
                    text,
                    metadata: BlockMetadata::default(),
                },
                link: Vec::new(),
                source,
                code: Vec::new(),
                math: Vec::new(),
                linked_fence: Vec::new(),
                linked_diff: Vec::new(),
                suggestion_fence: Vec::new(),
                suggestion: None,
                source_tail: None,
                source_tail_allowed: true,
            });
        }
        Self::render_layout(id, source, profile, true, None, 0)
    }

    /// Project transcript rows with previously converted formulae.
    pub fn render_transcript_with_math<'profile>(
        id: BlockId,
        source: &str,
        profile: impl Into<LayoutWidth<'profile>>,
        output: &HashMap<String, String>,
    ) -> Result<RenderedMarkdown, ContractError> {
        if output.is_empty() || Self::transcript_identity(source) {
            return Self::render_transcript(id, source, profile);
        }
        Self::render_layout(id, source, profile.into(), true, Some(output), 0)
    }

    /// Render with the converted output of any expressions available to the host.
    pub fn render_with_math<'profile>(
        id: BlockId,
        source: &str,
        profile: impl Into<LayoutWidth<'profile>>,
        output: &HashMap<String, String>,
    ) -> Result<RenderedMarkdown, ContractError> {
        Self::render_layout(id, source, profile.into(), false, Some(output), 0)
    }

    fn render_layout(
        id: BlockId,
        source: &str,
        profile: LayoutWidth<'_>,
        soft_wrap: bool,
        output: Option<&HashMap<String, String>>,
        origin: usize,
    ) -> Result<RenderedMarkdown, ContractError> {
        id.validate()?;
        profile.validate()?;
        if source.contains('\0') {
            return Err(ContractError("Markdown source contains NUL"));
        }
        let mut source_start = vec![0usize];
        source_start.extend(
            source
                .bytes()
                .enumerate()
                .filter_map(|(offset, byte)| (byte == b'\n').then_some(offset + 1)),
        );
        let mut state = RenderState {
            profile,
            table: None,
            row: vec![String::new()],
            metadata: BlockMetadata::default(),
            capture: Vec::new(),
            link: Vec::new(),
            active_link: Vec::new(),
            list: Vec::new(),
            quote_depth: 0,
            code: false,
            code_block: Vec::new(),
            source_row: 0..1,
            source_output: vec![None; source_start.len()],
            pending_source: None,
        };
        let source_line: Vec<&str> = source.split('\n').collect();
        let mut scanned_source = 0;
        let mut paragraph_continues_item = false;
        let mut heading_start = 0;
        let mut linked_fence = Vec::new();
        let mut fence = None;
        let mut suggestion_fence = Vec::new();
        let mut linked_diff = Vec::new();
        let mut diff_open = None;
        // Info string, first code row, indent, and body of the open `suggestion` fence.
        let mut suggestion_open: Option<(String, usize, usize, String)> = None;
        let mut math = Vec::new();
        let (normalized, removed) = normalize_math(source);
        let authored = |offset| offset + removed.partition_point(|&boundary| boundary <= offset);
        let parser = Parser::new_ext(&normalized, parser_options());
        let source_tail_allowed = soft_wrap
            && !source.contains("[^")
            && parser.reference_definitions().iter().next().is_none();
        let mut previous_sealable = false;
        let mut source_tail = None;
        let mut depth = 0usize;
        for (event, source_range) in parser.into_offset_iter() {
            let source_range = authored(source_range.start)..authored(source_range.end);
            let starts_item = matches!(&event, Event::Start(Tag::Item));
            let display_math = matches!(&event, Event::DisplayMath(_));
            let first_source = source_start
                .partition_point(|start| *start <= source_range.start)
                .saturating_sub(1);
            let last_source = source_start
                .partition_point(|start| *start <= source_range.end.saturating_sub(1))
                .saturating_sub(1);
            if first_source > scanned_source {
                state.flush_source();
                for (row, source_line) in source_line
                    .iter()
                    .enumerate()
                    .take(first_source)
                    .skip(scanned_source)
                {
                    let blank = source_line.trim().is_empty()
                        || (state.quote_depth > 0
                            && source_line
                                .chars()
                                .all(|character| character == '>' || character.is_whitespace()));
                    if blank
                        && state.table.is_none()
                        && state.source_output[row].is_none()
                        && (state.row.len() > 1 || !state.row[0].is_empty())
                    {
                        state.break_row(false)?;
                        state.source_row = row..row + 1;
                        state.mark_source();
                        state.break_row(true)?;
                    }
                }
                scanned_source = first_source;
            }
            state.source_row = first_source..last_source.max(first_source) + 1;
            match &event {
                Event::Start(tag) => {
                    if depth == 0 && source_tail_allowed {
                        if previous_sealable
                            && source_range.start == source_start[first_source]
                            && source[..source_range.start].ends_with("\n\n")
                        {
                            state.break_row(false)?;
                            source_tail = Some(MarkdownSourceTail {
                                byte: origin + source_range.start,
                                row: state.row.len() - 1,
                            });
                        }
                        previous_sealable = matches!(tag, Tag::Paragraph | Tag::Heading { .. });
                    }
                    depth += 1;
                }
                Event::End(_) => depth -= 1,
                Event::Rule if depth == 0 => previous_sealable = false,
                _ => {}
            }
            match event {
                Event::Start(tag) => {
                    state.source_row = first_source..first_source + 1;
                    match tag {
                        Tag::Paragraph => {
                            if !paragraph_continues_item {
                                state.break_row(false)?;
                            }
                        }
                        Tag::Heading { level, .. } => {
                            state.break_row(false)?;
                            heading_start = state.row.len() - 1;
                            state.capture.push(heading_highlights(level).0);
                        }
                        Tag::Emphasis => state.capture.push("@markup.italic.markdown_inline"),
                        Tag::Strong => state.capture.push("@markup.strong.markdown_inline"),
                        Tag::Strikethrough => {
                            state.capture.push("@markup.strikethrough.markdown_inline")
                        }
                        Tag::CodeBlock(kind) => {
                            state.break_row(false)?;
                            let language = match kind {
                                CodeBlockKind::Fenced(info) => {
                                    let language = info.split_whitespace().next();
                                    let destination = source_link(&info);
                                    if let Some((destination, _, _)) = &destination {
                                        let target = link_target(
                                            &id,
                                            origin + source_range.start,
                                            destination,
                                        );
                                        state.link.push(MarkdownLink {
                                            target: target.clone(),
                                            destination: (*destination).to_owned(),
                                            kind: MarkdownLinkKind::CodeFence,
                                        });
                                        state.active_link.push(target);
                                    }
                                    if let Some(language) = language {
                                        let (header, icon_capture, icon_range) = match &destination
                                        {
                                            Some((label, _, _)) => (
                                                *label,
                                                "ForgeMarkdownCodeLinkIcon",
                                                0..label.len(),
                                            ),
                                            None => {
                                                let start = info
                                                    .find(language)
                                                    .expect("language is in the info string");
                                                (
                                                    info.as_ref(),
                                                    "ForgeMarkdownCodeIcon",
                                                    start..start + language.len(),
                                                )
                                            }
                                        };
                                        state.capture.push("ForgeMarkdownCodeInfo");
                                        state.append_span(
                                            header,
                                            Some(SourceExtent::of(
                                                source,
                                                source_range.clone(),
                                                header,
                                            )),
                                        )?;
                                        state.capture.pop();
                                        let row = state.row.len() - 1;
                                        diff_open = LinkedDiffFence::parse(&info, row);
                                        state.decorate_row(row, "ForgeMarkdownCodeBorder", 90);
                                        let start = state.row[row].len() - header.len();
                                        state.metadata.decoration.push(Decoration {
                                            range: row_range(
                                                row,
                                                start + icon_range.start,
                                                start + icon_range.end,
                                            ),
                                            capture: format!("{icon_capture}:{language}"),
                                            priority: 110,
                                        });
                                        state.break_row(false)?;
                                    }
                                    if destination.is_none()
                                        && language == Some(crate::suggestion::SUGGESTION_LANGUAGE)
                                    {
                                        suggestion_open = Some((
                                            info.to_string(),
                                            state.row.len() - 1,
                                            source_range.start - source_start[first_source],
                                            String::new(),
                                        ));
                                    }
                                    if let Some((_, path, rows)) = destination {
                                        fence = Some(LinkedCodeFence {
                                            path: path.to_owned(),
                                            source: rows,
                                            first_row: state.row.len() - 1,
                                            indent: source_range.start - source_start[first_source],
                                            text: String::new(),
                                        });
                                    }
                                    language.unwrap_or_default().to_owned()
                                }
                                CodeBlockKind::Indented => String::new(),
                            };
                            state.code = true;
                            state.code_block.push(MarkdownCode {
                                language,
                                row: Vec::new(),
                            });
                            state.capture.push("ForgeMarkdownCode");
                        }
                        Tag::List(start) => {
                            state.break_row(false)?;
                            state.list.push(start);
                        }
                        Tag::Item => {
                            state.break_row(false)?;
                            let prefix = match state.list.last_mut() {
                                Some(Some(number)) => {
                                    let prefix = format!("{number}. ");
                                    *number = number.saturating_add(1);
                                    prefix
                                }
                                _ => "• ".to_owned(),
                            };
                            state.capture.push("ForgeMarkdownBullet");
                            state.append(
                                &format!(
                                    "{}{prefix}",
                                    "  ".repeat(state.list.len().saturating_sub(1))
                                ),
                                false,
                                None,
                            )?;
                            state.capture.pop();
                        }
                        Tag::BlockQuote(_) => {
                            state.break_row(false)?;
                            state.quote_depth += 1;
                        }
                        Tag::Link { dest_url, .. } | Tag::Image { dest_url, .. } => {
                            let target = link_target(&id, origin + source_range.start, &dest_url);
                            state.link.push(MarkdownLink {
                                target: target.clone(),
                                destination: dest_url.into_string(),
                                kind: MarkdownLinkKind::Inline,
                            });
                            state.active_link.push(target);
                            state.capture.push("ForgeMarkdownLink");
                        }
                        Tag::Table(alignment) => {
                            state.table = Some(table::Table {
                                alignment,
                                rows: Vec::new(),
                                cell: None,
                            });
                        }
                        Tag::TableHead | Tag::TableRow => {
                            if let Some(table) = &mut state.table {
                                table.rows.push(table::TableRow {
                                    source: state.source_row.clone(),
                                    cells: Vec::new(),
                                });
                            }
                        }
                        Tag::TableCell => {
                            if let Some(table) = &mut state.table {
                                table.cell = Some(table::Cell::new(source_range.start));
                            }
                        }
                        _ => {}
                    }
                }
                Event::End(tag) => match tag {
                    TagEnd::Heading(level) => {
                        state.capture.pop();
                        let (_, background) = heading_highlights(level);
                        for row in heading_start..state.row.len() {
                            state.decorate_row(row, background, 90);
                        }
                        state.break_row(false)?;
                    }
                    TagEnd::CodeBlock => {
                        // Pulldown emits an end event for an unclosed fence as well.
                        let opening = source[source_range.clone()].trim_start();
                        let closes_fence = |body: &str| {
                            opening.chars().next().is_some_and(|marker| {
                                let opening_width =
                                    opening.chars().take_while(|&c| c == marker).count();
                                let closing_width = source_line[last_source]
                                    .trim_end()
                                    .chars()
                                    .rev()
                                    .take_while(|&c| c == marker)
                                    .count();
                                matches!(marker, '`' | '~')
                                    && first_source < last_source
                                    && closing_width >= opening_width
                                    && body.lines().count() == last_source - first_source - 1
                            })
                        };
                        if let Some(address) = diff_open.take()
                            && closes_fence("")
                        {
                            linked_diff.push(address);
                        }
                        if let Some(fence) = fence.take() {
                            state.active_link.pop();
                            if closes_fence(&fence.text) {
                                linked_fence.push(fence);
                            }
                        }
                        if let Some((info, first_row, indent, text)) = suggestion_open.take()
                            && closes_fence(&text)
                        {
                            let rows = first_row..first_row + text.lines().count();
                            suggestion_fence.push(SuggestionFence {
                                info,
                                rows,
                                indent,
                                text,
                            });
                        }
                        state.capture.pop();
                        state.code = false;
                        state.break_row(false)?;
                    }
                    TagEnd::Emphasis | TagEnd::Strong | TagEnd::Strikethrough => {
                        state.capture.pop();
                    }
                    TagEnd::Link | TagEnd::Image => {
                        state.capture.pop();
                        state.active_link.pop();
                    }
                    TagEnd::TableCell => {
                        if let Some(table) = &mut state.table
                            && let (Some(row), Some(cell)) =
                                (table.rows.last_mut(), table.cell.take())
                        {
                            row.cells.push(cell);
                        }
                    }
                    TagEnd::Table => {
                        if let Some(table) = state.table.take() {
                            table.emit(&mut state)?;
                        }
                    }
                    TagEnd::Paragraph | TagEnd::Item => state.break_row(false)?,
                    TagEnd::BlockQuote(_) => {
                        state.break_row(false)?;
                        state.quote_depth -= 1;
                    }
                    TagEnd::List(_) => {
                        state.list.pop();
                        state.break_row(false)?;
                    }
                    _ => {}
                },
                Event::Html(text) | Event::InlineHtml(text)
                    if text.trim_start().starts_with("<!--") =>
                {
                    state.capture.push("ForgeMarkdownHtmlComment");
                    let extent = SourceExtent::of(source, source_range, &text);
                    state.append(&text, !soft_wrap, Some(extent))?;
                    state.capture.pop();
                }
                Event::Text(text) | Event::Html(text) | Event::InlineHtml(text) => {
                    if let Some(fence) = &mut fence {
                        fence.text.push_str(&text);
                    }
                    if let Some((_, _, _, body)) = &mut suggestion_open {
                        body.push_str(&text);
                    }
                    let extent = SourceExtent::of(source, source_range, &text);
                    state.append(&text, !state.code && !soft_wrap, Some(extent))?
                }
                Event::Code(text) => {
                    state.capture.push("ForgeMarkdownCodeInline");
                    let extent = SourceExtent::of(source, source_range, &text);
                    state.append(&text, !soft_wrap, Some(extent))?;
                    state.capture.pop();
                }
                Event::InlineMath(text) | Event::DisplayMath(text) => {
                    let formula = MarkdownFormula {
                        expression: text.into_string(),
                        source: source_range,
                        display: display_math,
                    };
                    state.formula(&formula, output, soft_wrap)?;
                    math.push(formula);
                }
                Event::SoftBreak if soft_wrap && state.table.is_none() => state.break_row(true)?,
                Event::SoftBreak => {
                    let extent = SourceExtent {
                        bytes: source_range,
                        identity: false,
                    };
                    state.append(" ", true, Some(extent))?;
                }
                Event::HardBreak => state.break_row(true)?,
                Event::Rule => {
                    state.break_row(false)?;
                    state.capture.push("ForgeMarkdownDash");
                    state.append(
                        &"─".repeat(
                            profile
                                .columns()
                                .saturating_sub(state.quote_depth * 2)
                                .max(1),
                        ),
                        false,
                        None,
                    )?;
                    state.capture.pop();
                    state.break_row(false)?;
                }
                Event::TaskListMarker(checked) => {
                    let extent = SourceExtent {
                        bytes: source_range,
                        identity: false,
                    };
                    state.capture.push(if checked {
                        "ForgeMarkdownChecked"
                    } else {
                        "ForgeMarkdownUnchecked"
                    });
                    state.append(if checked { "[✓] " } else { "[ ] " }, false, Some(extent))?;
                    state.capture.pop();
                }
                Event::FootnoteReference(label) => {
                    let text = format!("[{label}]");
                    let extent = SourceExtent::of(source, source_range, &text);
                    state.append(&text, !soft_wrap, Some(extent))?;
                }
            }
            paragraph_continues_item = starts_item;
        }
        if state.row.len() > 1 && state.row.last().is_some_and(String::is_empty) {
            state.row.pop();
        }
        if soft_wrap {
            let trailing_rows = source
                .bytes()
                .rev()
                .take_while(|&byte| byte == b'\n')
                .count();
            state
                .row
                .extend(std::iter::repeat_with(String::new).take(trailing_rows));
        }
        for code in &mut state.code_block {
            code.row.retain(|row| row.position.row < state.row.len());
        }
        state.flush_source();
        let source_map = state.finish_source_map();
        for segment in &mut state.metadata.markdown_segment {
            segment.source.start += origin;
            segment.source.end += origin;
            segment.cell = segment.cell.map(|cell| origin + cell);
        }
        for formula in &mut math {
            formula.source.start += origin;
            formula.source.end += origin;
        }
        let block = BufferBlock {
            id,
            text: BufferText::from_rows(state.row)?,
            metadata: state.metadata,
        };
        block.validate()?;
        Ok(RenderedMarkdown {
            block,
            link: state.link,
            source: source_map,
            code: state.code_block,
            math,
            linked_fence,
            linked_diff,
            suggestion_fence,
            suggestion: None,
            source_tail,
            source_tail_allowed,
        })
    }
}

impl MarkdownSourceTail {
    /// Reproject a top-level rendered suffix when dependencies cannot cross its sealed prefix.
    pub fn reparse_projected(
        self,
        id: BlockId,
        source: &str,
        profile: LayoutWidth<'_>,
    ) -> Result<Option<(MarkdownSuffixReplacement, Self)>, ContractError> {
        let Some(text) = source.get(self.byte..) else {
            return Ok(None);
        };
        let suffix = MarkdownRenderer::render_layout(id, text, profile, true, None, self.byte)?;
        if !suffix.source_tail_allowed || !suffix.code.is_empty() || !suffix.math.is_empty() {
            return Ok(None);
        }
        let next = suffix.source_tail.map_or(self, |local| Self {
            byte: local.byte,
            row: self.row + local.row,
        });
        Ok(Some((
            MarkdownSuffixReplacement {
                start_row: self.row,
                suffix,
            },
            next,
        )))
    }
}

fn source_link(info: &str) -> Option<(&str, &str, Range<usize>)> {
    let language = info.split_ascii_whitespace().next()?;
    if language == "diff" || language.starts_with("diff:") {
        return None;
    }
    source_fence_destination(info)
}

/// Get a workspace file destination with an inclusive, one-based source range.
fn source_fence_destination(info: &str) -> Option<(&str, &str, Range<usize>)> {
    let mut field = info.split_ascii_whitespace();
    let _language = field.next()?;
    let destination = field.next()?;
    let (path, lines) = destination.rsplit_once("#L")?;
    if field.next().is_some()
        || path.is_empty()
        || path.starts_with(['/', '\\'])
        || path.contains([':', '#'])
        || path.contains(char::is_control)
    {
        return None;
    }
    let (first, last) = lines.split_once("-L")?;
    let parse_line = |line: &str| {
        if !line.bytes().all(|byte| byte.is_ascii_digit()) {
            return None;
        }
        line.parse::<std::num::NonZeroUsize>().ok()
    };
    let first = parse_line(first)?.get();
    let last = parse_line(last)?.get();
    (first <= last).then_some((destination, path, first - 1..last))
}

/// Read every closed linked source fence in authored Markdown, with its decoded
/// range and verbatim body lines, for suggestion target parsing.
pub fn linked_source_fences(source: &str) -> Vec<LinkedSourceFence> {
    let mut fences = Vec::new();
    let mut open: Option<(String, String, Range<usize>, String)> = None;
    for (event, _) in Parser::new_ext(source, parser_options()).into_offset_iter() {
        match event {
            Event::Start(Tag::CodeBlock(CodeBlockKind::Fenced(info))) => {
                open = source_link(&info).map(|(_, path, rows)| {
                    let language = info.split_ascii_whitespace().next().unwrap_or_default();
                    (language.to_owned(), path.to_owned(), rows, String::new())
                });
            }
            Event::Text(text) => {
                if let Some((_, _, _, body)) = &mut open {
                    body.push_str(&text);
                }
            }
            Event::End(TagEnd::CodeBlock) => {
                if let Some((language, path, rows, body)) = open.take() {
                    fences.push(LinkedSourceFence {
                        language,
                        path,
                        first_line: rows.start as u64 + 1,
                        last_line: rows.end as u64,
                        lines: body.lines().map(str::to_owned).collect(),
                    });
                }
            }
            _ => {}
        }
    }
    fences
}

/// One closed `language path#Lfirst-Llast` fence read from authored Markdown.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct LinkedSourceFence {
    /// First word of the info string.
    pub language: String,
    /// Percent-encoded workspace-relative path.
    pub path: String,
    /// One-based first line from the header.
    pub first_line: u64,
    /// One-based, inclusive last line from the header.
    pub last_line: u64,
    /// Verbatim fence body lines.
    pub lines: Vec<String>,
}

/// Bind activation to the original destination even when a refresh reuses the link's position.
fn link_target(block: &BlockId, start: usize, destination: &str) -> TargetId {
    let mut hash = DefaultHasher::new();
    (block, start, destination).hash(&mut hash);
    TargetId(format!("markdown-link:{:016x}", hash.finish()))
}

fn project_link_labels(
    source: &str,
    row_start: &[usize],
    omission: &[Range<usize>],
    metadata: &mut BlockMetadata,
) -> Result<BufferText, ContractError> {
    let mut removed = Vec::new();
    let mut removed_bytes = 0;
    for range in omission {
        let mut offset = range.start;
        for part in source[range.clone()].split_inclusive('\n') {
            let length = part.trim_end_matches('\n').len();
            if length > 0 {
                removed.push((offset..offset + length, removed_bytes));
                removed_bytes += length;
            }
            offset += part.len();
        }
    }
    let translate = |offset: usize| {
        let index = removed.partition_point(|(range, _)| range.end <= offset);
        let before = index
            .checked_sub(1)
            .map_or(0, |index| removed[index].1 + removed[index].0.len());
        let within = removed.get(index).map_or(0, |(range, _)| {
            offset.saturating_sub(range.start).min(range.len())
        });
        offset - before - within
    };
    let position = |position: &mut TextPosition| {
        let start = row_start[position.row];
        position.column = translate(start + position.column) - translate(start);
    };
    for target in &mut metadata.target {
        position(&mut target.range.start);
        position(&mut target.range.end);
    }
    for decoration in &mut metadata.decoration {
        position(&mut decoration.range.start);
        position(&mut decoration.range.end);
    }
    metadata
        .decoration
        .retain(|decoration| decoration.range.start != decoration.range.end);
    let mut projected = String::with_capacity(source.len() - removed_bytes);
    let mut offset = 0;
    for (range, _) in &removed {
        projected.push_str(&source[offset..range.start]);
        offset = range.end;
    }
    projected.push_str(&source[offset..]);
    BufferText::from_rows(projected.split('\n'))
}

impl RenderState<'_> {
    fn decorate_row(&mut self, row: usize, capture: &str, priority: u16) {
        let start = self.quote_depth * "│ ".len();
        let end = self.row[row].len();
        if start < end {
            self.metadata.decoration.push(Decoration {
                range: row_range(row, start, end),
                capture: capture.into(),
                priority,
            });
        }
    }

    fn break_row(&mut self, force: bool) -> Result<(), ContractError> {
        if force || !self.row.last().unwrap().is_empty() {
            self.row.push(String::new());
        }
        Ok(())
    }

    fn formula(
        &mut self,
        formula: &MarkdownFormula,
        converted: Option<&HashMap<String, String>>,
        soft_wrap: bool,
    ) -> Result<(), ContractError> {
        let converted = converted.and_then(|output| output.get(&formula.expression));
        let text = converted.map_or(formula.expression.as_str(), String::as_str);
        let display = formula.display && self.table.is_none();
        if display {
            self.break_row(false)?;
        }
        self.capture.push("ForgeMarkdownMath");
        let extent = SourceExtent {
            bytes: formula.source.clone(),
            identity: false,
        };
        self.append(text, !soft_wrap && converted.is_none(), Some(extent))?;
        self.capture.pop();
        if display {
            self.break_row(false)?;
        }
        Ok(())
    }

    fn append(
        &mut self,
        text: &str,
        wrap: bool,
        extent: Option<SourceExtent>,
    ) -> Result<(), ContractError> {
        if let Some(cell) = self.table.as_mut().and_then(|table| table.cell.as_mut()) {
            if !text.is_empty() {
                cell.append(text, extent, &self.capture, self.active_link.last());
            }
            return Ok(());
        }
        let source_row = self.source_row.clone();
        let physical_source = text.contains('\n') && source_row.len() > 1;
        let mut offset = 0;
        for (index, physical) in text.split('\n').enumerate() {
            if physical_source {
                let source = (source_row.start + index).min(source_row.end - 1);
                self.source_row = source..source + 1;
            }
            if index > 0 {
                self.break_row(true)?;
            }
            if self.code && offset == text.len() && text.ends_with('\n') {
                break;
            }
            if physical.is_empty() && index < source_row.len() {
                self.mark_source();
            }
            if wrap {
                for part in physical.split_inclusive(char::is_whitespace) {
                    let current = self.row.last().unwrap();
                    if !current.is_empty()
                        && self.profile.cells(current, 0)?
                            + self.profile.cells(part, self.profile.cells(current, 0)?)?
                            > self.profile.columns()
                    {
                        self.break_row(false)?;
                    }
                    let prefix_cells = self.quote_depth * 2;
                    if self.profile.cells(part, prefix_cells)?
                        > self.profile.columns().saturating_sub(prefix_cells).max(1)
                    {
                        for cluster in part.graphemes(true) {
                            let current = self.row.last().unwrap();
                            if !current.is_empty()
                                && self.profile.cells(&format!("{current}{cluster}"), 0)?
                                    > self.profile.columns()
                            {
                                self.break_row(false)?;
                            }
                            let end = offset + cluster.len();
                            self.append_span(
                                cluster,
                                extent.as_ref().map(|source| source.slice(offset..end)),
                            )?;
                            offset = end;
                        }
                    } else {
                        let end = offset + part.len();
                        self.append_span(
                            part,
                            extent.as_ref().map(|source| source.slice(offset..end)),
                        )?;
                        offset = end;
                    }
                }
            } else {
                let end = offset + physical.len();
                self.append_span(
                    physical,
                    extent.as_ref().map(|source| source.slice(offset..end)),
                )?;
                offset = end;
            }
            offset += 1;
        }
        self.source_row = source_row;
        Ok(())
    }

    fn mark_source(&mut self) {
        let output_row = self.row.len() - 1;
        if let Some(pending) = self
            .pending_source
            .as_mut()
            .filter(|pending| pending.source == self.source_row)
        {
            pending.output.end = output_row + 1;
            return;
        }
        self.flush_source();
        self.pending_source = Some(MarkdownSourceRange {
            source: self.source_row.clone(),
            output: output_row..output_row + 1,
        });
    }

    fn flush_source(&mut self) {
        let Some(pending) = self.pending_source.take() else {
            return;
        };
        for source in self.source_output[pending.source].iter_mut() {
            match source {
                Some(range) => {
                    range.start = range.start.min(pending.output.start);
                    range.end = range.end.max(pending.output.end);
                }
                None => *source = Some(pending.output.clone()),
            }
        }
    }

    fn finish_source_map(&self) -> Vec<MarkdownSourceRange> {
        let output_count = self.row.len();
        let last = self
            .source_output
            .iter()
            .rev()
            .flatten()
            .next()
            .cloned()
            .unwrap_or(0..1);
        let mut nearest = last;
        let mut mapping = Vec::with_capacity(self.source_output.len());
        for (row, output) in self.source_output.iter().enumerate().rev() {
            if let Some(output) = output {
                nearest = output.clone();
            }
            let start = nearest.start.min(output_count - 1);
            mapping.push(MarkdownSourceRange {
                source: row..row + 1,
                output: start..nearest.end.min(output_count).max(start + 1),
            });
        }
        mapping.reverse();
        mapping
    }

    fn append_span(
        &mut self,
        text: &str,
        source: Option<SourceExtent>,
    ) -> Result<(), ContractError> {
        if self.code {
            let row = self.row.len() - 1;
            let column = if self.row[row].is_empty() {
                self.quote_depth * "│ ".len()
            } else {
                self.row[row].len()
            };
            let code = self.code_block.last_mut().expect("active code block");
            if let Some(previous) = code
                .row
                .last_mut()
                .filter(|previous| previous.position.row == row)
            {
                previous.text.push_str(text);
            } else {
                code.row.push(MarkdownCodeRow {
                    position: TextPosition { row, column },
                    text: text.to_owned(),
                });
            }
        }
        if text.is_empty() {
            return Ok(());
        }
        self.mark_source();
        let row = self.row.len() - 1;
        let output = self.row.last_mut().unwrap();
        if output.is_empty() {
            const QUOTE_HIGHLIGHTS: [&str; 6] = [
                "ForgeMarkdownQuote1",
                "ForgeMarkdownQuote2",
                "ForgeMarkdownQuote3",
                "ForgeMarkdownQuote4",
                "ForgeMarkdownQuote5",
                "ForgeMarkdownQuote6",
            ];
            for depth in 0..self.quote_depth {
                let start = output.len();
                output.push_str("│ ");
                self.metadata.decoration.push(Decoration {
                    range: row_range(row, start, output.len()),
                    capture: QUOTE_HIGHLIGHTS[depth.min(QUOTE_HIGHLIGHTS.len() - 1)].into(),
                    priority: 110,
                });
            }
        }
        let start = output.len();
        output.push_str(text);
        let range = row_range(row, start, output.len());
        record_span(
            &mut self.metadata,
            range,
            source,
            None,
            &self.capture,
            self.active_link.last(),
        );
        Ok(())
    }
}
