use std::collections::{BTreeSet, HashMap, hash_map::DefaultHasher};
use std::hash::{Hash, Hasher};
use std::ops::Range;

use pulldown_cmark::{BrokenLink, CodeBlockKind, Event, Options, Parser, Tag, TagEnd};
use unicode_segmentation::UnicodeSegmentation;

use crate::ContractError;
use crate::block::{BlockMetadata, BufferBlock, Decoration, TargetRange, TextPosition, TextRange};
use crate::identity::{BlockId, TargetId};
use crate::text::BufferText;
use crate::width::{LayoutWidth, WidthProfile};

/// Connect an activation target in rendered Markdown to its destination.
pub struct MarkdownLink {
    pub target: TargetId,
    pub destination: String,
    pub kind: MarkdownLinkKind,
}

/// Identify the Markdown construct that owns a link's activation range.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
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
    /// Completed source-linked fences whose authored code remains in the projected text.
    pub linked_fence: Vec<LinkedCodeFence>,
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
        if paragraph.contains('\n') || paragraph.contains("]:")
            || paragraph.contains("![") || paragraph.contains("[[")
            || !paragraph.contains(['[', '&'])
        {
            return None;
        }
        let (_, suffix) = paragraph.rsplit_once([')', ']', '&', ';'])?;
        let prose = suffix.trim_start_matches([' ', '\t']);
        let certificate = Self(());
        (prose.len() < suffix.len() && !prose.is_empty() && certificate.accepts(prose)).then_some(certificate)
    }

    /// Accept prose characters that cannot close a bracket, entity, or Markdown block.
    pub fn accepts(self, text: &str) -> bool {
        text.chars().all(|character| {
            character.is_alphanumeric() || matches!(character, ' ' | '\t' | '.' | ',' | '?' | '!' | '—')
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
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct MarkdownCode {
    pub language: String,
    pub row: Vec<MarkdownCodeRow>,
}

/// One physical code row, independent of native window wrapping.
#[derive(Clone, Debug, PartialEq, Eq)]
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
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct MarkdownSourceRange {
    pub source: Range<usize>,
    pub output: Range<usize>,
}

pub struct MarkdownRenderer;

struct RenderState<'profile> {
    profile: LayoutWidth<'profile>,
    row: Vec<String>,
    metadata: BlockMetadata,
    capture: Vec<&'static str>,
    link: Vec<MarkdownLink>,
    active_link: Option<TargetId>,
    list: Vec<Option<u64>>,
    quote_depth: usize,
    code: bool,
    code_block: Vec<MarkdownCode>,
    source_row: Range<usize>,
    source_output: Vec<Option<Range<usize>>>,
    pending_source: Option<MarkdownSourceRange>,
}

impl MarkdownRenderer {
    /// Extract the first sentence or standalone heading for a single-line status preview.
    pub fn sentence_preview(source: &str) -> Option<String> {
        let mut prose = String::new();
        let mut first_break = None;
        let mut leading_strong = false;
        let mut closed_heading = false;
        for event in Parser::new(source) {
            match event {
                Event::Start(Tag::Strong) if closed_heading => break,
                Event::Start(Tag::Strong) if prose.trim().is_empty() => leading_strong = true,
                Event::End(TagEnd::Strong) if leading_strong => {
                    leading_strong = false;
                    closed_heading = true;
                }
                Event::Text(text) | Event::Code(text) => {
                    if closed_heading && !text.trim().is_empty() {
                        closed_heading = false;
                    }
                    prose.push_str(&text);
                }
                Event::SoftBreak if closed_heading => break,
                Event::SoftBreak => {
                    if !prose.trim().is_empty() {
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
        let parser = Parser::new_with_broken_link_callback(source, Options::all(), Some(
            |broken: BrokenLink<'source>| {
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
            },
        ));
        let no_definition = parser.reference_definitions().iter().next().is_none();
        let definitions = if record || prefix_definition.is_some() {
            parser.reference_definitions().iter().map(|(label, definition)| {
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
            }).collect::<Option<HashMap<_, _>>>()
        } else {
            None
        };
        let mut flat_paragraph = record && definitions.is_some();
        let mut paragraphs = Vec::new();
        let mut table_tail = None;
        let mut paragraph_tail = None;
        let source_tail_allowed = labels && no_definition && !has_footnote && prefix_definition.is_none();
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
                        if matches!(tag, Tag::Paragraph) && range.end == source.len()
                            && position.column == 0
                        {
                            inline_prose_tail = MarkdownInlineProseTail::record(&source[range.clone()]);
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
                        if matches!(tag, Tag::Paragraph) && position.column == 0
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
                Event::Start(Tag::Heading { .. }) => "@markup.heading",
                Event::Start(Tag::Emphasis) => "@markup.italic",
                Event::Start(Tag::Strong) => "@markup.strong",
                Event::Start(Tag::Strikethrough) => "@markup.strikethrough",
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
                    "@markup.raw.block"
                }
                Event::Code(_) | Event::InlineMath(_) | Event::DisplayMath(_) => "@markup.raw",
                Event::Start(Tag::Link { dest_url, .. }) => {
                    if labels {
                        labelled_link = Some((range.clone(), None));
                    }
                    add_link(&range, dest_url.into_string(), MarkdownLinkKind::Inline);
                    "@markup.link.label"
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
                    metadata.decoration.push(Decoration {
                        range: TextRange {
                            start: TextPosition {
                                row: source_row,
                                column: first_column,
                            },
                            end: TextPosition {
                                row: source_row,
                                column: last_column,
                            },
                        },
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
        let (reference_tail, reference_definitions, reference_candidates) = if prefix_definition.is_some() {
            (None, if supported_alias { definitions } else { None }, candidates)
        } else {
            (
                candidates.zip(definitions).and_then(|(candidates, definitions)| {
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
            linked_fence,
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
        id.validate()?;
        let profile = profile.into();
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
            row: vec![String::new()],
            metadata: BlockMetadata::default(),
            capture: Vec::new(),
            link: Vec::new(),
            active_link: None,
            list: Vec::new(),
            quote_depth: 0,
            code: false,
            code_block: Vec::new(),
            source_row: 0..1,
            source_output: vec![None; source_start.len()],
            pending_source: None,
        };
        let options = Options::ENABLE_TABLES
            | Options::ENABLE_STRIKETHROUGH
            | Options::ENABLE_TASKLISTS
            | Options::ENABLE_FOOTNOTES
            | Options::ENABLE_MATH;
        let source_line: Vec<&str> = source.split('\n').collect();
        let mut scanned_source = 0;
        let mut paragraph_continues_item = false;
        for (event, source_range) in Parser::new_ext(source, options).into_offset_iter() {
            let starts_item = matches!(&event, Event::Start(Tag::Item));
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
            match event {
                Event::Start(tag) => {
                    state.source_row = first_source..first_source + 1;
                    match tag {
                        Tag::Paragraph => {
                            if !paragraph_continues_item {
                                state.break_row(false)?;
                            }
                        }
                        Tag::Heading { .. } => {
                            state.break_row(false)?;
                            state.capture.push("@markup.heading");
                        }
                        Tag::Emphasis => state.capture.push("@markup.italic"),
                        Tag::Strong => state.capture.push("@markup.strong"),
                        Tag::Strikethrough => state.capture.push("@markup.strikethrough"),
                        Tag::CodeBlock(kind) => {
                            state.break_row(false)?;
                            state.code = true;
                            let language = match kind {
                                CodeBlockKind::Fenced(info) => {
                                    info.split_whitespace().next().unwrap_or("").to_owned()
                                }
                                CodeBlockKind::Indented => String::new(),
                            };
                            state.code_block.push(MarkdownCode {
                                language,
                                row: Vec::new(),
                            });
                            state.capture.push("@markup.raw.block");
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
                            state.append(
                                &format!(
                                    "{}{prefix}",
                                    "  ".repeat(state.list.len().saturating_sub(1))
                                ),
                                false,
                            )?;
                        }
                        Tag::BlockQuote(_) => {
                            state.break_row(false)?;
                            state.quote_depth += 1;
                        }
                        Tag::Link { dest_url, .. } | Tag::Image { dest_url, .. } => {
                            let target = link_target(&id, source_range.start, &dest_url);
                            state.link.push(MarkdownLink {
                                target: target.clone(),
                                destination: dest_url.into_string(),
                                kind: MarkdownLinkKind::Inline,
                            });
                            state.active_link = Some(target);
                            state.capture.push("@markup.link.label");
                        }
                        Tag::Table(_) | Tag::TableHead | Tag::TableRow => state.break_row(false)?,
                        Tag::TableCell if !state.row.last().unwrap().is_empty() => {
                            state.append(" │ ", false)?;
                        }
                        _ => {}
                    }
                }
                Event::End(tag) => match tag {
                    TagEnd::Heading(_) | TagEnd::CodeBlock => {
                        state.capture.pop();
                        state.code = false;
                        state.break_row(false)?;
                    }
                    TagEnd::Emphasis | TagEnd::Strong | TagEnd::Strikethrough => {
                        state.capture.pop();
                    }
                    TagEnd::Link | TagEnd::Image => {
                        state.capture.pop();
                        state.active_link = None;
                    }
                    TagEnd::Paragraph | TagEnd::Item | TagEnd::TableRow | TagEnd::TableHead => {
                        state.break_row(false)?
                    }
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
                Event::Text(text) | Event::Html(text) | Event::InlineHtml(text) => {
                    state.append(&text, !state.code)?
                }
                Event::Code(text) | Event::InlineMath(text) | Event::DisplayMath(text) => {
                    state.capture.push("@markup.raw");
                    state.append(&text, !state.code)?;
                    state.capture.pop();
                }
                Event::SoftBreak => state.append(" ", true)?,
                Event::HardBreak => state.break_row(true)?,
                Event::Rule => {
                    state.break_row(false)?;
                    state.append(&"─".repeat(profile.columns()), false)?;
                    state.break_row(false)?;
                }
                Event::TaskListMarker(checked) => {
                    state.append(if checked { "[✓] " } else { "[ ] " }, false)?
                }
                Event::FootnoteReference(label) => state.append(&format!("[{label}]"), true)?,
            }
            paragraph_continues_item = starts_item;
        }
        if state.row.len() > 1 && state.row.last().is_some_and(String::is_empty) {
            state.row.pop();
        }
        for code in &mut state.code_block {
            code.row.retain(|row| row.position.row < state.row.len());
        }
        state.flush_source();
        let source_map = state.finish_source_map();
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
            linked_fence: Vec::new(),
            tail_fence_start: None,
            reference_tail: None,
            table_tail: None,
            paragraph_tail: None,
            source_tail: None,
            inline_prose_tail: None,
            source_tail_allowed: false,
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
        let largest_expansion = definition.values().try_fold(0, |largest, item| {
            Some(largest.max(item.expansion()?))
        })?;
        if !Self::fits_expansion(opening_count, largest_expansion, source.len()) {
            return None;
        }
        let mut definition_span = definition.values()
            .map(|item| (item.start, item.end))
            .collect::<Vec<_>>();
        definition_span.sort_unstable();
        let use_by_start = candidates.first_use.iter()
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
        let Some(active) = source.get(self.last_paragraph_start..) else { return Ok(None) };
        let definition_start = if let Some(blank) = active.rfind("\n\n") {
            self.last_paragraph_start + blank + 2
        } else {
            self.last_paragraph_start
        };
        let mut definition_parser = Parser::new_ext(&source[definition_start..], Options::all());
        let definition = {
            let mut definitions = definition_parser.reference_definitions().iter();
            let Some((label, definition)) = definitions.next() else { return Ok(None) };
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
        let Some(first) = self.first_use.get(&definition.label) else { return Ok(None) };
        let Some(suffix) = source.get(first.byte..) else { return Ok(None) };
        if suffix.contains("[^") || suffix.contains("![") || suffix.contains("[[") {
            return Ok(None);
        }
        let Some(new_source) = source.get(self.source_size..) else { return Ok(None) };
        let Some(expansion) = definition.expansion() else { return Ok(None) };
        let largest = self.largest_expansion.max(expansion);
        let openings = |text: &str| text.bytes().filter(|&byte| byte == b'[').count();
        if !Self::fits_expansion(self.opening_count + openings(new_source), largest, source.len())
            || !Self::fits_expansion(openings(suffix), largest, suffix.len())
        {
            return Ok(None);
        }
        let split = self.definition_span.partition_point(|(start, _)| *start < first.byte);
        if split > 0 && self.definition_span[split - 1].1 > first.byte {
            return Ok(None);
        }
        let mut rendered = MarkdownRenderer::project_source(
            id, suffix, profile.into(), true, first.byte, Some(&self.definition),
        )?;
        let Some(definitions) = &rendered.reference_definitions else { return Ok(None) };
        if definitions.get(&definition.label) != Some(&definition) {
            return Ok(None);
        }
        let mut expected = self.definition_span.len() - split + 1;
        for (label, local) in definitions {
            if label == &definition.label {
                continue;
            }
            let Some(before) = self.definition.get(label) else { return Ok(None) };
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
        let reference_update = rendered.reference_candidates.take().map(|candidate| {
            MarkdownReferenceUpdate {
                boundary: *first,
                candidate,
                definition,
                largest_expansion: largest,
                opening_count: self.opening_count + openings(new_source),
                source_size: source.len(),
            }
        });
        Ok(Some(MarkdownSuffixReplacement {
            start_row: first.row,
            suffix: rendered,
            reference_update,
        }))
    }

    /// Apply the dependency changes after the matching source suffix is accepted.
    pub fn install(&mut self, update: MarkdownReferenceUpdate) {
        let removed = self.use_by_start.split_off(&(update.boundary.byte, String::new()));
        for (_, label) in removed {
            self.first_use.remove(&label);
        }
        for (label, local) in update.candidate.first_use {
            let start = ReferenceBoundary {
                byte: update.boundary.byte + local.byte,
                row: update.boundary.row + local.row,
            };
            if let std::collections::hash_map::Entry::Vacant(entry) = self.first_use.entry(label.clone()) {
                self.use_by_start.insert((start.byte, label));
                entry.insert(start);
            }
        }
        let definition = update.definition;
        let position = self.definition_span.partition_point(|(start, _)| *start < definition.start);
        self.definition_span.insert(position, (definition.start, definition.end));
        self.definition.insert(definition.label.clone(), definition);
        self.last_paragraph_start = update.boundary.byte + update.candidate.last_paragraph_start;
        self.largest_expansion = update.largest_expansion;
        self.opening_count = update.opening_count;
        self.source_size = update.source_size;
    }

    fn fits_expansion(opening_count: usize, largest: usize, bytes: usize) -> bool {
        // Each potential lookup consumes an open bracket. Keep fuel available even for
        // a zero-cost lookup after all charged references have resolved.
        opening_count.checked_mul(largest).is_some_and(|cost| cost < bytes)
    }
}

impl ReferenceCandidates {
    fn record(candidate: Vec<(String, usize)>, paragraphs: &[(Range<usize>, usize)]) -> Option<Self> {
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
            let boundary = ReferenceBoundary { byte: range.start, row: *row };
            first_use.entry(label.to_ascii_lowercase())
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
        let Some(suffix) = source.get(boundary.byte..) else { return Ok(None) };
        if !Self::supports(suffix) || !suffix.contains('\n') {
            return Ok(None);
        }
        let suffix = MarkdownRenderer::project_source(id, suffix, profile.into(), true, boundary.byte, None)?;
        if suffix.table_tail.is_none() {
            return Ok(None);
        }
        Ok(Some(MarkdownSuffixReplacement { start_row: boundary.row, suffix, reference_update: None }))
    }

    fn supports(source: &str) -> bool {
        let (header, delimiter) = source.split_once('\n').unwrap_or((source, ""));
        header.starts_with('|')
            && delimiter.bytes().all(|byte| matches!(byte, b'-' | b':' | b'|' | b' ' | b'\t'))
    }
}

impl MarkdownSourceTail {
    /// Reparse the current source tail and advance the seam past newly sealed blocks.
    pub fn reparse(
        self,
        id: BlockId,
        source: &str,
        profile: &WidthProfile,
    ) -> Result<Option<(MarkdownSuffixReplacement, Self)>, ContractError> {
        let boundary = self.0;
        let Some(source) = source.get(boundary.byte..) else { return Ok(None) };
        let suffix = MarkdownRenderer::project_source(id, source, profile.into(), true, boundary.byte, None)?;
        if !suffix.source_tail_allowed || suffix.link.iter().any(|link| link.kind != MarkdownLinkKind::Inline) {
            return Ok(None);
        }
        let next = suffix.source_tail.map_or(self, |local| Self(ReferenceBoundary {
            byte: boundary.byte + local.0.byte,
            row: boundary.row + local.0.row,
        }));
        Ok(Some((MarkdownSuffixReplacement { start_row: boundary.row, suffix, reference_update: None }, next)))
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
        self.destination.len().checked_add(self.title.as_ref().map_or(0, String::len))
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
    fn break_row(&mut self, force: bool) -> Result<(), ContractError> {
        if force || !self.row.last().unwrap().is_empty() {
            self.row.push(String::new());
        }
        Ok(())
    }

    fn append(&mut self, text: &str, wrap: bool) -> Result<(), ContractError> {
        let source_row = self.source_row.clone();
        let physical_source = text.contains('\n') && source_row.len() > 1;
        for (index, physical) in text.split('\n').enumerate() {
            if physical_source {
                let source = (source_row.start + index).min(source_row.end - 1);
                self.source_row = source..source + 1;
            }
            if index > 0 {
                self.break_row(true)?;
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
                            self.append_span(cluster)?;
                        }
                    } else {
                        self.append_span(part)?;
                    }
                }
            } else {
                self.append_span(physical)?;
            }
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

    fn append_span(&mut self, text: &str) -> Result<(), ContractError> {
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
        let prefix = if self.row.last().unwrap().is_empty() {
            "│ ".repeat(self.quote_depth)
        } else {
            String::new()
        };
        let row = self.row.len() - 1;
        let output = self.row.last_mut().unwrap();
        if !prefix.is_empty() {
            output.push_str(&prefix);
            self.metadata.decoration.push(Decoration {
                range: TextRange {
                    start: TextPosition { row, column: 0 },
                    end: TextPosition {
                        row,
                        column: prefix.len(),
                    },
                },
                capture: "@markup.quote".into(),
                priority: 110,
            });
        }
        let start = output.len();
        output.push_str(text);
        let range = TextRange {
            start: TextPosition { row, column: start },
            end: TextPosition {
                row,
                column: output.len(),
            },
        };
        if let Some(capture) = self.capture.last() {
            if let Some(previous) = self.metadata.decoration.last_mut().filter(|previous| {
                previous.capture == *capture && previous.range.end == range.start
            }) {
                previous.range.end = range.end;
            } else {
                self.metadata.decoration.push(Decoration {
                    range: range.clone(),
                    capture: (*capture).to_owned(),
                    priority: 110,
                });
            }
        }
        if let Some(target) = &self.active_link {
            if let Some(previous) = self
                .metadata
                .target
                .last_mut()
                .filter(|previous| previous.id == *target && previous.range.end == range.start)
            {
                previous.range.end = range.end;
            } else {
                self.metadata.target.push(TargetRange {
                    id: target.clone(),
                    range,
                });
            }
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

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
