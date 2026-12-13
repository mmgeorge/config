use std::borrow::Cow;
use std::collections::{BTreeSet, HashMap, hash_map::DefaultHasher};
use std::hash::{Hash, Hasher};
use std::ops::Range;

use pulldown_cmark::{
    BrokenLink, CodeBlockKind, Event, HeadingLevel, Options, Parser, Tag, TagEnd,
};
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
    /// Closed fences whose info string starts with `suggestion`, in source order.
    pub suggestion_fence: Vec<crate::suggestion::SuggestionFence>,
    /// Preview installed by `suggestion::project` for a valid reply suggestion.
    pub suggestion: Option<crate::suggestion::RenderedSuggestion>,
    /// Source offset of a top-level unindented fence reaching the end of the parse.
    pub tail_fence_start: Option<usize>,
    /// Dependencies available for a later reference definition in a flat paragraph stream.
    pub reference_tail: Option<MarkdownReferenceTail>,
    /// Closed source boundary before a table header awaiting its delimiter.
    pub table_tail: Option<MarkdownTableTail>,
    /// Final top-level paragraph after a blank line in a document with no reference definitions.
    pub paragraph_tail: Option<MarkdownParagraphTail>,
    /// Last top-level block separated from a sealed paragraph or heading by a blank line.
    pub source_tail: Option<MarkdownSourceTail>,
    /// Final source paragraph whose ordinary same-row prose can follow settled inline syntax.
    pub inline_prose_tail: Option<MarkdownInlineProseTail>,
    source_tail_allowed: bool,
    reference_definitions: Option<HashMap<String, ReferenceDefinition>>,
    reference_candidates: Option<ReferenceCandidates>,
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

/// Unresolved uses and first definitions in a stable top-level paragraph stream.
pub struct MarkdownReferenceTail {
    first_use: HashMap<String, ReferenceBoundary>,
    use_by_start: BTreeSet<(usize, String)>,
    last_paragraph_start: usize,
    definition: HashMap<String, ReferenceDefinition>,
    definition_span: Vec<(usize, usize)>,
    largest_expansion: usize,
    opening_count: usize,
    source_size: usize,
}

struct ReferenceCandidates {
    first_use: HashMap<String, ReferenceBoundary>,
    last_paragraph_start: usize,
}

/// Changes to a reference certificate after an accepted source suffix replacement.
pub struct MarkdownReferenceUpdate {
    boundary: ReferenceBoundary,
    candidate: ReferenceCandidates,
    definition: ReferenceDefinition,
    largest_expansion: usize,
    opening_count: usize,
    source_size: usize,
}

#[derive(Clone, Copy)]
struct ReferenceBoundary {
    byte: usize,
    row: usize,
}

#[derive(PartialEq, Eq)]
struct ReferenceDefinition {
    label: String,
    destination: String,
    title: Option<String>,
    start: usize,
    end: usize,
}

/// Reprojected suffix beginning at the earliest paragraph affected by a new definition.
pub struct MarkdownSuffixReplacement {
    /// First source row replaced by the projection.
    pub start_row: usize,
    /// Replacement rows with local positions and original link identities.
    pub suffix: RenderedMarkdown,
    /// Continuation of the retained reference certificate after applying this suffix.
    pub reference_update: Option<MarkdownReferenceUpdate>,
}

/// A top-level table header whose next physical line may decide its interpretation.
#[derive(Clone, Copy)]
pub struct MarkdownTableTail(ReferenceBoundary);

/// Source coordinates of a paragraph separated from earlier Markdown by a blank line.
pub struct MarkdownParagraphTail {
    /// Byte offset of the first source row.
    pub byte: usize,
    /// Zero-based number of the first source row.
    pub row: usize,
}

/// Source seam after a sealed block in a document without global link or footnote definitions.
#[derive(Clone, Copy)]
pub struct MarkdownSourceTail(ReferenceBoundary);

/// Proof that delimiter-free text can extend a final inline prose row.
#[derive(Clone, Copy)]
pub struct MarkdownInlineProseTail(());

impl MarkdownInlineProseTail {
    fn record(paragraph: &str) -> Option<Self> {
        if paragraph.contains('\n')
            || paragraph.contains("]:")
            || paragraph.contains("![")
            || paragraph.contains("[[")
            || !paragraph.contains(['[', '&'])
        {
            return None;
        }
        let (_, suffix) = paragraph.rsplit_once([')', ']', '&', ';'])?;
        let prose = suffix.trim_start_matches([' ', '\t']);
        let certificate = Self(());
        (prose.len() < suffix.len() && !prose.is_empty() && certificate.accepts(prose))
            .then_some(certificate)
    }

    /// Accept prose characters that cannot close a bracket, entity, or Markdown block.
    pub fn accepts(self, text: &str) -> bool {
        text.chars().all(|character| {
            character.is_alphanumeric()
                || matches!(character, ' ' | '\t' | '.' | ',' | '?' | '!' | '—')
        })
    }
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
        HeadingLevel::H1 => ("RenderMarkdownH1", "RenderMarkdownH1Bg"),
        HeadingLevel::H2 => ("RenderMarkdownH2", "RenderMarkdownH2Bg"),
        HeadingLevel::H3 => ("RenderMarkdownH3", "RenderMarkdownH3Bg"),
        HeadingLevel::H4 => ("RenderMarkdownH4", "RenderMarkdownH4Bg"),
        HeadingLevel::H5 => ("RenderMarkdownH5", "RenderMarkdownH5Bg"),
        HeadingLevel::H6 => ("RenderMarkdownH6", "RenderMarkdownH6Bg"),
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
                    "RenderMarkdownCode" => 90,
                    "RenderMarkdownLink" => 120,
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
        Self::project_source(id, source, profile.into(), false, 0, None)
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
        Self::project_source(id, source, profile.into(), true, 0, None)
    }

    fn project_source<'source>(
        id: BlockId,
        source: &'source str,
        profile: LayoutWidth<'_>,
        labels: bool,
        origin: usize,
        prefix_definition: Option<&'source HashMap<String, ReferenceDefinition>>,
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
            let target = link_target(&id, origin + range.start, &destination);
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
        let mut tail_fence_start = None;
        let mut depth = 0usize;
        let mut candidate = Vec::new();
        let mut supported_alias = true;
        let has_footnote = labels && source.contains("[^");
        let record = labels
            && source.contains('[')
            && !has_footnote
            && !source.contains("![")
            && !source.contains("[[");
        let parser = Parser::new_with_broken_link_callback(
            source,
            Options::all(),
            Some(|broken: BrokenLink<'source>| {
                if let Some(prefix) = prefix_definition {
                    let label = broken.reference.as_ref();
                    if !label.is_ascii() {
                        supported_alias = false;
                    } else if let Some(definition) = prefix.get(&label.to_ascii_lowercase())
                        && definition.end <= origin
                    {
                        return Some((
                            definition.destination.as_str().into(),
                            definition.title.as_deref().unwrap_or_default().into(),
                        ));
                    }
                }
                if record {
                    candidate.push((broken.reference.into_string(), broken.span.start));
                }
                None
            }),
        );
        let no_definition = parser.reference_definitions().iter().next().is_none();
        let definitions = if record || prefix_definition.is_some() {
            parser
                .reference_definitions()
                .iter()
                .map(|(label, definition)| {
                    label.is_ascii().then(|| {
                        let key = label.to_ascii_lowercase();
                        let value = ReferenceDefinition::new(
                            &key,
                            &definition.dest,
                            definition.title.as_deref(),
                            origin + definition.span.start..origin + definition.span.end,
                        );
                        (key, value)
                    })
                })
                .collect::<Option<HashMap<_, _>>>()
        } else {
            None
        };
        let mut flat_paragraph = record && definitions.is_some();
        let mut paragraphs = Vec::new();
        let mut table_tail = None;
        let mut paragraph_tail = None;
        let source_tail_allowed =
            labels && no_definition && !has_footnote && prefix_definition.is_none();
        let mut source_tail = None;
        let mut inline_prose_tail = None;
        let mut previous_sealable = false;
        for (event, range) in parser.into_offset_iter() {
            match &event {
                Event::Start(tag) => {
                    if depth == 0 && source_tail_allowed {
                        let position = position_at(range.start);
                        if previous_sealable
                            && position.column == 0
                            && source[..range.start].ends_with("\n\n")
                        {
                            source_tail = Some(MarkdownSourceTail(ReferenceBoundary {
                                byte: range.start,
                                row: position.row,
                            }));
                        }
                        previous_sealable = matches!(tag, Tag::Paragraph | Tag::Heading { .. });
                        if matches!(tag, Tag::Paragraph)
                            && range.end == source.len()
                            && position.column == 0
                        {
                            inline_prose_tail =
                                MarkdownInlineProseTail::record(&source[range.clone()]);
                        }
                    }
                    if depth == 0
                        && no_definition
                        && labels
                        && !has_footnote
                        && matches!(tag, Tag::Paragraph)
                        && range.end == source.len()
                        && source[..range.start].ends_with("\n\n")
                    {
                        let position = position_at(range.start);
                        if position.column == 0 {
                            paragraph_tail = Some(MarkdownParagraphTail {
                                byte: range.start,
                                row: position.row,
                            });
                        }
                    }
                    if depth == 0
                        && no_definition
                        && labels
                        && !has_footnote
                        && range.end == source.len()
                        && matches!(tag, Tag::Paragraph | Tag::Table(_))
                        && position_at(range.start).column == 0
                        && (range.start == 0 || source[..range.start].ends_with("\n\n"))
                        && MarkdownTableTail::supports(&source[range.start..])
                    {
                        table_tail = Some(MarkdownTableTail(ReferenceBoundary {
                            byte: range.start,
                            row: position_at(range.start).row,
                        }));
                    }
                    if depth == 0 && flat_paragraph {
                        let position = position_at(range.start);
                        if matches!(tag, Tag::Paragraph)
                            && position.column == 0
                            && (range.start == 0 || source[..range.start].ends_with("\n\n"))
                        {
                            paragraphs.push((range.clone(), position.row));
                        } else {
                            flat_paragraph = false;
                        }
                    }
                    if depth == 0
                        && matches!(tag, Tag::CodeBlock(CodeBlockKind::Fenced(_)))
                        && range.end == source.len()
                        && position_at(range.start).column == 0
                    {
                        tail_fence_start = Some(range.start);
                    }
                    depth += 1;
                }
                Event::End(_) => depth -= 1,
                Event::Rule if depth == 0 => previous_sealable = false,
                _ => {}
            }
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
                        && let Some((destination, path, source)) = source_fence_destination(&info)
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
                    "RenderMarkdownCode"
                }
                Event::Code(_) => "RenderMarkdownCodeInline",
                Event::InlineMath(_) | Event::DisplayMath(_) => "RenderMarkdownMath",
                Event::Html(text) | Event::InlineHtml(text)
                    if text.trim_start().starts_with("<!--") =>
                {
                    "RenderMarkdownHtmlComment"
                }
                Event::Rule => "RenderMarkdownDash",
                Event::TaskListMarker(true) => "RenderMarkdownChecked",
                Event::TaskListMarker(false) => "RenderMarkdownUnchecked",
                Event::Start(Tag::Link { dest_url, .. }) => {
                    if labels {
                        labelled_link = Some((range.clone(), None));
                    }
                    add_link(&range, dest_url.into_string(), MarkdownLinkKind::Inline);
                    "RenderMarkdownLink"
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
        let candidates = if flat_paragraph {
            ReferenceCandidates::record(candidate, &paragraphs)
        } else {
            None
        };
        let (reference_tail, reference_definitions, reference_candidates) =
            if prefix_definition.is_some() {
                (
                    None,
                    if supported_alias { definitions } else { None },
                    candidates,
                )
            } else {
                (
                    candidates
                        .zip(definitions)
                        .and_then(|(candidates, definitions)| {
                            MarkdownReferenceTail::record(candidates, definitions, source)
                        }),
                    None,
                    None,
                )
            };
        Ok(RenderedMarkdown {
            block,
            link,
            source: source_map,
            code: Vec::new(),
            math: Vec::new(),
            linked_fence,
            suggestion_fence: Vec::new(),
            suggestion: None,
            tail_fence_start,
            reference_tail,
            table_tail,
            paragraph_tail,
            source_tail,
            inline_prose_tail,
            source_tail_allowed,
            reference_definitions,
            reference_candidates,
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
                suggestion_fence: Vec::new(),
                suggestion: None,
                tail_fence_start: None,
                reference_tail: None,
                table_tail: None,
                paragraph_tail: None,
                source_tail: None,
                inline_prose_tail: None,
                source_tail_allowed: true,
                reference_definitions: None,
                reference_candidates: None,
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
                            source_tail = Some(MarkdownSourceTail(ReferenceBoundary {
                                byte: origin + source_range.start,
                                row: state.row.len() - 1,
                            }));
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
                                    let destination = source_fence_destination(&info);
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
                                        state.capture.push("RenderMarkdownCodeInfo");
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
                                        state.decorate_row(row, "RenderMarkdownCodeBorder", 90);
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
                            state.capture.push("RenderMarkdownCode");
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
                            state.capture.push("RenderMarkdownBullet");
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
                            state.capture.push("RenderMarkdownLink");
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
                    state.capture.push("RenderMarkdownHtmlComment");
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
                    state.capture.push("RenderMarkdownCodeInline");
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
                    state.capture.push("RenderMarkdownDash");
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
                        "RenderMarkdownChecked"
                    } else {
                        "RenderMarkdownUnchecked"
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
            suggestion_fence,
            suggestion: None,
            tail_fence_start: None,
            reference_tail: None,
            table_tail: None,
            paragraph_tail: None,
            source_tail,
            inline_prose_tail: None,
            source_tail_allowed,
            reference_definitions: None,
            reference_candidates: None,
        })
    }
}

impl MarkdownReferenceTail {
    /// Advance source coordinates after a certified append with no reference delimiters.
    pub fn append_plain_prose(&mut self, bytes: usize) {
        self.source_size += bytes;
    }

    fn record(
        candidates: ReferenceCandidates,
        definition: HashMap<String, ReferenceDefinition>,
        source: &str,
    ) -> Option<Self> {
        if candidates.first_use.is_empty() {
            return None;
        }
        let opening_count = source.bytes().filter(|&byte| byte == b'[').count();
        let largest_expansion = definition
            .values()
            .try_fold(0, |largest, item| Some(largest.max(item.expansion()?)))?;
        if !Self::fits_expansion(opening_count, largest_expansion, source.len()) {
            return None;
        }
        let mut definition_span = definition
            .values()
            .map(|item| (item.start, item.end))
            .collect::<Vec<_>>();
        definition_span.sort_unstable();
        let use_by_start = candidates
            .first_use
            .iter()
            .map(|(label, boundary)| (boundary.byte, label.clone()))
            .collect();
        Some(Self {
            first_use: candidates.first_use,
            use_by_start,
            last_paragraph_start: candidates.last_paragraph_start,
            definition,
            definition_span,
            largest_expansion,
            opening_count,
            source_size: source.len(),
        })
    }

    /// Reproject a flat source suffix when a new definition resolves an earlier candidate.
    ///
    /// The caller supplies the latest append of the same source with identity row mapping.
    /// Other syntax or reference environments require full projection.
    pub fn resolve_definition(
        &self,
        id: BlockId,
        source: &str,
        profile: &WidthProfile,
    ) -> Result<Option<MarkdownSuffixReplacement>, ContractError> {
        let Some(active) = source.get(self.last_paragraph_start..) else {
            return Ok(None);
        };
        let definition_start = if let Some(blank) = active.rfind("\n\n") {
            self.last_paragraph_start + blank + 2
        } else {
            self.last_paragraph_start
        };
        let mut definition_parser = Parser::new_ext(&source[definition_start..], Options::all());
        let definition = {
            let mut definitions = definition_parser.reference_definitions().iter();
            let Some((label, definition)) = definitions.next() else {
                return Ok(None);
            };
            if !label.is_ascii() || definition.span.start != 0 || definitions.next().is_some() {
                return Ok(None);
            }
            ReferenceDefinition::new(
                label,
                &definition.dest,
                definition.title.as_deref(),
                definition_start..definition_start + definition.span.end,
            )
        };
        if definition_parser.next().is_some() {
            return Ok(None);
        }
        let Some(first) = self.first_use.get(&definition.label) else {
            return Ok(None);
        };
        let Some(suffix) = source.get(first.byte..) else {
            return Ok(None);
        };
        if suffix.contains("[^") || suffix.contains("![") || suffix.contains("[[") {
            return Ok(None);
        }
        let Some(new_source) = source.get(self.source_size..) else {
            return Ok(None);
        };
        let Some(expansion) = definition.expansion() else {
            return Ok(None);
        };
        let largest = self.largest_expansion.max(expansion);
        let openings = |text: &str| text.bytes().filter(|&byte| byte == b'[').count();
        if !Self::fits_expansion(
            self.opening_count + openings(new_source),
            largest,
            source.len(),
        ) || !Self::fits_expansion(openings(suffix), largest, suffix.len())
        {
            return Ok(None);
        }
        let split = self
            .definition_span
            .partition_point(|(start, _)| *start < first.byte);
        if split > 0 && self.definition_span[split - 1].1 > first.byte {
            return Ok(None);
        }
        let mut rendered = MarkdownRenderer::project_source(
            id,
            suffix,
            profile.into(),
            true,
            first.byte,
            Some(&self.definition),
        )?;
        let Some(definitions) = &rendered.reference_definitions else {
            return Ok(None);
        };
        if definitions.get(&definition.label) != Some(&definition) {
            return Ok(None);
        }
        let mut expected = self.definition_span.len() - split + 1;
        for (label, local) in definitions {
            if label == &definition.label {
                continue;
            }
            let Some(before) = self.definition.get(label) else {
                return Ok(None);
            };
            if before.end <= first.byte {
                // A local alias cannot override the earlier document definition.
                if !before.same_value(local) {
                    return Ok(None);
                }
                expected += 1;
            } else if before != local {
                return Ok(None);
            }
        }
        if definitions.len() != expected {
            return Ok(None);
        }
        let reference_update =
            rendered
                .reference_candidates
                .take()
                .map(|candidate| MarkdownReferenceUpdate {
                    boundary: *first,
                    candidate,
                    definition,
                    largest_expansion: largest,
                    opening_count: self.opening_count + openings(new_source),
                    source_size: source.len(),
                });
        Ok(Some(MarkdownSuffixReplacement {
            start_row: first.row,
            suffix: rendered,
            reference_update,
        }))
    }

    /// Apply the dependency changes after the matching source suffix is accepted.
    pub fn install(&mut self, update: MarkdownReferenceUpdate) {
        let removed = self
            .use_by_start
            .split_off(&(update.boundary.byte, String::new()));
        for (_, label) in removed {
            self.first_use.remove(&label);
        }
        for (label, local) in update.candidate.first_use {
            let start = ReferenceBoundary {
                byte: update.boundary.byte + local.byte,
                row: update.boundary.row + local.row,
            };
            if let std::collections::hash_map::Entry::Vacant(entry) =
                self.first_use.entry(label.clone())
            {
                self.use_by_start.insert((start.byte, label));
                entry.insert(start);
            }
        }
        let definition = update.definition;
        let position = self
            .definition_span
            .partition_point(|(start, _)| *start < definition.start);
        self.definition_span
            .insert(position, (definition.start, definition.end));
        self.definition.insert(definition.label.clone(), definition);
        self.last_paragraph_start = update.boundary.byte + update.candidate.last_paragraph_start;
        self.largest_expansion = update.largest_expansion;
        self.opening_count = update.opening_count;
        self.source_size = update.source_size;
    }

    fn fits_expansion(opening_count: usize, largest: usize, bytes: usize) -> bool {
        // Each potential lookup consumes an open bracket. Keep fuel available even for
        // a zero-cost lookup after all charged references have resolved.
        opening_count
            .checked_mul(largest)
            .is_some_and(|cost| cost < bytes)
    }
}

impl ReferenceCandidates {
    fn record(
        candidate: Vec<(String, usize)>,
        paragraphs: &[(Range<usize>, usize)],
    ) -> Option<Self> {
        let mut first_use = HashMap::<String, ReferenceBoundary>::new();
        for (label, start) in candidate {
            if !label.is_ascii() {
                return None;
            }
            let paragraph = paragraphs.partition_point(|(range, _)| range.end <= start);
            let (range, row) = paragraphs.get(paragraph)?;
            if !range.contains(&start) {
                return None;
            }
            let boundary = ReferenceBoundary {
                byte: range.start,
                row: *row,
            };
            first_use
                .entry(label.to_ascii_lowercase())
                .and_modify(|first| {
                    if boundary.byte < first.byte {
                        *first = boundary;
                    }
                })
                .or_insert(boundary);
        }
        Some(Self {
            first_use,
            last_paragraph_start: paragraphs.last()?.0.start,
        })
    }
}

impl MarkdownTableTail {
    /// Reparse the header and its delimiter without rerunning earlier paragraphs.
    pub fn resolve_delimiter(
        self,
        id: BlockId,
        source: &str,
        profile: &WidthProfile,
    ) -> Result<Option<MarkdownSuffixReplacement>, ContractError> {
        let boundary = self.0;
        let Some(suffix) = source.get(boundary.byte..) else {
            return Ok(None);
        };
        if !Self::supports(suffix) || !suffix.contains('\n') {
            return Ok(None);
        }
        let suffix = MarkdownRenderer::project_source(
            id,
            suffix,
            profile.into(),
            true,
            boundary.byte,
            None,
        )?;
        if suffix.table_tail.is_none() {
            return Ok(None);
        }
        Ok(Some(MarkdownSuffixReplacement {
            start_row: boundary.row,
            suffix,
            reference_update: None,
        }))
    }

    fn supports(source: &str) -> bool {
        let (header, delimiter) = source.split_once('\n').unwrap_or((source, ""));
        header.starts_with('|')
            && delimiter
                .bytes()
                .all(|byte| matches!(byte, b'-' | b':' | b'|' | b' ' | b'\t'))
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
        let boundary = self.0;
        let Some(text) = source.get(boundary.byte..) else {
            return Ok(None);
        };
        let suffix = MarkdownRenderer::render_layout(id, text, profile, true, None, boundary.byte)?;
        if !suffix.source_tail_allowed || !suffix.code.is_empty() || !suffix.math.is_empty() {
            return Ok(None);
        }
        let next = suffix.source_tail.map_or(self, |local| {
            Self(ReferenceBoundary {
                byte: local.0.byte,
                row: boundary.row + local.0.row,
            })
        });
        Ok(Some((
            MarkdownSuffixReplacement {
                start_row: boundary.row,
                suffix,
                reference_update: None,
            },
            next,
        )))
    }

    /// Reparse the current source tail and advance the seam past newly sealed blocks.
    pub fn reparse(
        self,
        id: BlockId,
        source: &str,
        profile: &WidthProfile,
    ) -> Result<Option<(MarkdownSuffixReplacement, Self)>, ContractError> {
        let boundary = self.0;
        let Some(source) = source.get(boundary.byte..) else {
            return Ok(None);
        };
        let suffix = MarkdownRenderer::project_source(
            id,
            source,
            profile.into(),
            true,
            boundary.byte,
            None,
        )?;
        if !suffix.source_tail_allowed
            || suffix
                .link
                .iter()
                .any(|link| link.kind != MarkdownLinkKind::Inline)
        {
            return Ok(None);
        }
        let next = suffix.source_tail.map_or(self, |local| {
            Self(ReferenceBoundary {
                byte: boundary.byte + local.0.byte,
                row: boundary.row + local.0.row,
            })
        });
        Ok(Some((
            MarkdownSuffixReplacement {
                start_row: boundary.row,
                suffix,
                reference_update: None,
            },
            next,
        )))
    }

    /// Borrow just the source that participates in this partial projection.
    pub fn source(self, source: &str) -> Option<&str> {
        source.get(self.0.byte..)
    }
}

impl ReferenceDefinition {
    fn new(label: &str, destination: &str, title: Option<&str>, span: Range<usize>) -> Self {
        Self {
            label: label.to_ascii_lowercase(),
            destination: destination.to_owned(),
            title: title.map(str::to_owned),
            start: span.start,
            end: span.end,
        }
    }

    fn expansion(&self) -> Option<usize> {
        self.destination
            .len()
            .checked_add(self.title.as_ref().map_or(0, String::len))
    }

    fn same_value(&self, other: &Self) -> bool {
        self.destination == other.destination && self.title == other.title
    }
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
                open = source_fence_destination(&info).map(|(_, path, rows)| {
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
        self.capture.push("RenderMarkdownMath");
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
                "RenderMarkdownQuote1",
                "RenderMarkdownQuote2",
                "RenderMarkdownQuote3",
                "RenderMarkdownQuote4",
                "RenderMarkdownQuote5",
                "RenderMarkdownQuote6",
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn markdown_headings_use_their_theme_groups_on_each_rendered_row() -> Result<(), ContractError>
    {
        let profile = WidthProfile::default();
        let source = "# One\n\n## Two\n\n### Three\n\n#### Four\n\n##### Five\n\n###### Six\n\nSetext\n------";
        let rendered =
            MarkdownRenderer::render_transcript(BlockId("headings".into()), source, &profile)?;
        for (row, level, heading) in [
            (0, 1, "One"),
            (2, 2, "Two"),
            (4, 3, "Three"),
            (6, 4, "Four"),
            (8, 5, "Five"),
            (10, 6, "Six"),
            (12, 2, "Setext"),
        ] {
            assert_eq!(rendered.block.text.row(row), Some(heading));
            for (suffix, priority) in [("", 110), ("Bg", 90)] {
                assert!(rendered.block.metadata.decoration.iter().any(|span| {
                    span.capture == format!("RenderMarkdownH{level}{suffix}")
                        && span.range == row_range(row, 0, heading.len())
                        && span.priority == priority
                }));
            }
        }
        Ok(())
    }

    #[test]
    fn wrapped_table_maps_each_visible_cell_and_wrap_join() -> Result<(), ContractError> {
        let source = "| Left | Right | Empty |\n| --- | ---: | --- |\n| e\u{301}moji 🦀 wraps with words | [first](https://example.com) and the last words | |";
        let id = BlockId("table".into());
        for columns in [27, 80] {
            let width = WidthProfile {
                columns,
                ..WidthProfile::default()
            };
            let rendered = MarkdownRenderer::render_transcript(id.clone(), source, &width)?;
            let block = rendered.block;
            assert!(block.text.row(0).unwrap().starts_with('┌'));
            assert!(
                block
                    .text
                    .row(block.text.row_count() - 1)
                    .unwrap()
                    .starts_with('└')
            );
            for row in block.text.rows() {
                assert!(width.cells(row, 0)? <= columns, "{row:?}");
            }
            let cell = block
                .metadata
                .markdown_segment
                .iter()
                .find(|item| source[item.source.clone()].contains("first"))
                .expect("missing linked table segment")
                .cell;
            let parts: Vec<_> = block
                .metadata
                .markdown_segment
                .iter()
                .filter(|segment| segment.cell == cell)
                .map(|segment| {
                    let range = &segment.display;
                    let row = block.text.row(range.start.row).unwrap();
                    let visible = &row[range.start.column..range.end.column];
                    assert_eq!(&source[segment.source.clone()], visible);
                    format!("{}{visible}", segment.join)
                })
                .collect();
            assert_eq!(parts.concat(), "first and the last words");
            assert_eq!(rendered.link[0].destination, "https://example.com");
            assert!(
                block
                    .metadata
                    .target
                    .iter()
                    .any(|target| target.id == rendered.link[0].target)
            );
        }
        Ok(())
    }

    #[test]
    fn formatted_projection_preserves_nested_styles_and_literal_stars() -> Result<(), ContractError>
    {
        let source = r"[**the diff**](https://example.com) \* 3 * 5 and `x*y`";
        let rendered =
            MarkdownRenderer::render(BlockId("inline".into()), source, &WidthProfile::default())?;
        let block = rendered.block;
        assert_eq!(block.text.row(0), Some("the diff * 3 * 5 and x*y"));
        for capture in ["@markup.strong.markdown_inline", "RenderMarkdownLink"] {
            assert!(
                block.metadata.decoration.iter().any(|span| {
                    span.capture == capture && span.range == row_range(0, 0, "the diff".len())
                }),
                "{capture}"
            );
        }
        assert_eq!(
            block.metadata.target[0].range,
            row_range(0, 0, "the diff".len())
        );
        let thought = MarkdownRenderer::styled_sentence(
            BlockId("thought".into()),
            "Checking **the diff** now. Later.",
            &WidthProfile::default(),
        )?
        .expect("missing styled thought");
        assert_eq!(thought.block.text.row(0), Some("Checking the diff now."));
        assert!(thought.block.metadata.decoration.iter().any(|span| {
            span.capture == "@markup.strong.markdown_inline" && span.range == row_range(0, 9, 17)
        }));
        Ok(())
    }

    #[test]
    fn formatted_fences_and_math_retain_source_anchors() -> Result<(), ContractError> {
        let source = concat!(
            "Inline \\(x + 1\\).\n\n",
            "\\[\na + b\n\\]\n\n",
            "```rust src/main.rs#L7-L8\nlet x = 7;\nlet y = 8;\n```\n\n",
            "```lua\nreturn 1\n```",
        );
        let rendered =
            MarkdownRenderer::render(BlockId("fences".into()), source, &WidthProfile::default())?;
        assert_eq!(
            rendered
                .code
                .iter()
                .map(|code| code.language.as_str())
                .collect::<Vec<_>>(),
            ["rust", "lua"]
        );
        for (code, header) in rendered.code.iter().zip(["src/main.rs#L7-L8", "lua"]) {
            assert_eq!(
                rendered.block.text.row(code.row[0].position.row - 1),
                Some(header)
            );
        }
        assert_eq!(rendered.linked_fence[0].source, 6..8);
        assert_eq!(
            rendered.code[0].row[0].position.row,
            rendered.linked_fence[0].first_row
        );
        assert_eq!(&source[rendered.math[0].source.clone()], r"\(x + 1\)");
        assert_eq!(&source[rendered.math[1].source.clone()], "\\[\na + b\n\\]");
        assert!(rendered.math[1].display);
        let formula = &rendered.math[1];
        let output =
            HashMap::from([(formula.expression.clone(), "converted\nformula\nart".into())]);
        let converted = MarkdownRenderer::render_with_math(
            BlockId("fences".into()),
            source,
            &WidthProfile::default(),
            &output,
        )?;
        let first_code = &converted.code[0].row[0];
        assert_eq!(
            converted.block.text.row(first_code.position.row),
            Some("let x = 7;")
        );
        assert_eq!(first_code.position.row, converted.linked_fence[0].first_row);
        assert!(converted.block.text.rows().any(|row| row == "converted"));
        assert!(
            converted
                .block
                .metadata
                .markdown_segment
                .iter()
                .any(|segment| {
                    segment.source == formula.source
                        && converted.block.text.row(segment.display.start.row) == Some("formula")
                })
        );
        Ok(())
    }

    #[test]
    fn sentence_preview_preserves_punctuation_and_stops_before_later_thoughts() {
        for (summary, first) in [
            (
                "Checking version 2.4. Running tests next.",
                "Checking version 2.4.",
            ),
            (
                "Is the fixture ready? Checking logs.",
                "Is the fixture ready?",
            ),
            (
                "**Wrapping up tests and docs** **Configuring test fixtures**",
                "Wrapping up tests and docs",
            ),
            (
                "Wrapping up tests and docs\n\nConfiguring test fixtures",
                "Wrapping up tests and docs",
            ),
            (
                "Wrapping up tests and docs\nConfiguring test fixtures",
                "Wrapping up tests and docs",
            ),
            (
                "**Inspecting   the\n declaration**",
                "Inspecting the declaration",
            ),
            (
                "Checking the\nremaining fixtures. Then rebuilding.",
                "Checking the remaining fixtures.",
            ),
        ] {
            assert_eq!(
                MarkdownRenderer::sentence_preview(summary).as_deref(),
                Some(first),
                "{summary:?}"
            );
        }
        assert_eq!(MarkdownRenderer::sentence_preview(" \n\t "), None);
    }

    #[test]
    fn records_closed_suggestion_fences() {
        let source = "Intro\n\n```suggestion 2-3\nB\nC\n```\n\n```lua\nplain\n```\n";
        let rendered =
            MarkdownRenderer::render(BlockId("reply".into()), source, &WidthProfile::default())
                .unwrap();
        assert_eq!(rendered.suggestion_fence.len(), 1);
        let fence = &rendered.suggestion_fence[0];
        assert_eq!(fence.info, "suggestion 2-3");
        assert_eq!(fence.text, "B\nC\n");
        assert_eq!(fence.rows.len(), 2);

        let unclosed = "```suggestion 1-1\nx\n";
        let rendered =
            MarkdownRenderer::render(BlockId("reply".into()), unclosed, &WidthProfile::default())
                .unwrap();
        assert!(rendered.suggestion_fence.is_empty());
    }

    #[test]
    fn reads_linked_source_fences() {
        let source = "see\n\n```lua a%20b.lua#L3-L4\none\ntwo\n```\n\n```text\nplain\n```\n";
        let fences = linked_source_fences(source);
        assert_eq!(
            fences,
            [LinkedSourceFence {
                language: "lua".into(),
                path: "a%20b.lua".into(),
                first_line: 3,
                last_line: 4,
                lines: vec!["one".into(), "two".into()],
            }]
        );
    }

    fn labelled(source: &str) -> RenderedMarkdown {
        MarkdownRenderer::link_labels(BlockId("response".into()), source, &WidthProfile::default())
            .unwrap()
    }

    /// A concealed destination still counts toward the window's `linebreak` measurement, so a
    /// web link in source form wrapped its row early. The row holds the label instead, and the
    /// destination stays reachable through the link's target.
    #[test]
    fn web_link_rows_hold_their_label_and_keep_the_destination() {
        let rendered =
            labelled("Supported (see [Vitest writing tests](https://vitest.dev/guide/)).");
        assert_eq!(
            rendered.block.text.row(0),
            Some("Supported (see Vitest writing tests).")
        );
        assert_eq!(rendered.link.len(), 1);
        assert_eq!(rendered.link[0].destination, "https://vitest.dev/guide/");
        let target = &rendered.block.metadata.target[0];
        assert_eq!(target.id, rendered.link[0].target);
        assert_eq!(
            (target.range.start.column, target.range.end.column),
            (15, 35)
        );
    }

    /// Keep a link target across unrelated edits but retire it when its destination changes.
    #[test]
    fn link_target_tracks_the_destination_across_refreshes() {
        let original = labelled("See [the guide](https://example.com/first).");
        let extended = labelled("See [the guide](https://example.com/first). More.");
        let redirected = labelled("See [the guide](https://example.com/second).");
        assert_eq!(original.link[0].target, extended.link[0].target);
        assert_eq!(
            original.block.metadata.target[0].range,
            redirected.block.metadata.target[0].range
        );
        assert_ne!(original.link[0].target, redirected.link[0].target);
    }

    #[test]
    fn file_links_and_unlabelled_links_keep_their_projection() {
        let rendered = labelled("Read [the guide](docs/guide.md) and [](https://example.com).");
        assert_eq!(
            rendered.block.text.row(0),
            Some("Read the guide and [](https://example.com).")
        );
        assert_eq!(rendered.link.len(), 2);
    }

    /// Use the same destination on each code row, including blank lines in the excerpt.
    #[test]
    fn linked_fence_targets_every_code_row() {
        let rendered =
            labelled("```rust src/example%20file.rs#L42-L44\nfn foo() {\n\n}\n```\n\nAfter.");
        let [link] = rendered.link.as_slice() else {
            panic!("expected one code fence link");
        };
        assert_eq!(link.kind, MarkdownLinkKind::CodeFence);
        assert_eq!(link.destination, "src/example%20file.rs#L42-L44");
        assert_eq!(
            rendered.linked_fence,
            [LinkedCodeFence {
                path: "src/example%20file.rs".into(),
                source: 41..44,
                first_row: 1,
                indent: 0,
                text: "fn foo() {\n\n}\n".into(),
            }]
        );
        for row in 1..=3 {
            assert_eq!(
                rendered.block.target_at(TextPosition { row, column: 0 }),
                Some(&link.target)
            );
        }
        assert_eq!(
            rendered.block.target_at(TextPosition { row: 6, column: 0 }),
            None
        );
    }

    /// Leave ordinary info strings and malformed file locations as plain code fences.
    #[test]
    fn plain_and_invalid_fences_have_no_link_target() {
        for info in [
            "rust",
            "rust linenos",
            "rust src/lib.rs",
            "rust src/lib.rs#L4",
            "rust src/lib.rs#L4-L",
            "rust src/lib.rs#L0-L4",
            "rust src/lib.rs#L4-L3",
            "rust src/lib.rs#L+4-L5",
            "rust src/lib.rs#L4-L+5",
            "rust https://example.com/lib.rs#L4-L5",
            "rust src/lib.rs#L4-L5 linenos",
        ] {
            let rendered = labelled(&format!("```{info}\nfn foo() {{}}\n```"));
            assert!(rendered.link.is_empty(), "{info}");
            assert!(rendered.block.metadata.target.is_empty(), "{info}");
        }
    }

    #[test]
    fn single_source_line_uses_equal_fence_endpoints() {
        let rendered = labelled("```rust src/lib.rs#L4-L4\nfn foo() {}\n```");
        assert_eq!(rendered.link.len(), 1);
        assert_eq!(rendered.link[0].destination, "src/lib.rs#L4-L4");
    }

    /// Defer source context until the closing fence arrives in the transcript.
    #[test]
    fn open_linked_fences_have_no_context_candidate() {
        for source in [
            "```rust src/lib.rs#L4-L4\nfn foo() {}",
            "```rust src/lib.rs#L4-L4\nfn foo() {}\n",
        ] {
            let rendered = labelled(source);
            assert!(rendered.linked_fence.is_empty(), "{source:?}");
        }
    }

    #[test]
    fn plain_source_projection_keeps_web_links_in_source_form() {
        let source = "See [docs](https://example.com).";
        let rendered =
            MarkdownRenderer::source(BlockId("source".into()), source, &WidthProfile::default())
                .unwrap();
        assert_eq!(rendered.block.text.row(0), Some(source));
    }
}
