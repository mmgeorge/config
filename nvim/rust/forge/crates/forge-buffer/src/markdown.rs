use std::collections::hash_map::DefaultHasher;
use std::hash::{Hash, Hasher};
use std::ops::Range;

use pulldown_cmark::{CodeBlockKind, Event, Options, Parser, Tag, TagEnd};
use unicode_segmentation::UnicodeSegmentation;

use crate::ContractError;
use crate::block::{BlockMetadata, BufferBlock, Decoration, TargetRange, TextPosition, TextRange};
use crate::identity::{BlockId, TargetId};
use crate::text::BufferText;
use crate::width::WidthProfile;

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
    profile: &'profile WidthProfile,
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
        Self::project_source(id, source, profile, false)
    }

    /// Presents labelled links, file and web alike, as their labels, retaining destinations as
    /// link targets and physical rows. A view measures soft wrapping with `linebreak` on the
    /// buffer text, concealed or not, so a destination left in the row would wrap it early.
    /// Linked fences retain their source text and bind the block to its file location.
    pub fn link_labels(
        id: BlockId,
        source: &str,
        profile: &WidthProfile,
    ) -> Result<RenderedMarkdown, ContractError> {
        Self::project_source(id, source, profile, true)
    }

    fn project_source(
        id: BlockId,
        source: &str,
        profile: &WidthProfile,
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
        for (event, range) in Parser::new_ext(source, Options::all()).into_offset_iter() {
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
        let source = (0..row.len())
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
            source,
            code: Vec::new(),
            linked_fence,
        })
    }

    /// Produces read-only presentation. Editable bodies retain their original source rows.
    pub fn render(
        id: BlockId,
        source: &str,
        profile: &WidthProfile,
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
                    state.append(&"─".repeat(profile.columns), false)?;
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
        })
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
                            > self.profile.columns
                    {
                        self.break_row(false)?;
                    }
                    let prefix_cells = self.quote_depth * 2;
                    if self.profile.cells(part, prefix_cells)?
                        > self.profile.columns.saturating_sub(prefix_cells).max(1)
                    {
                        for cluster in part.graphemes(true) {
                            let current = self.row.last().unwrap();
                            if !current.is_empty()
                                && self.profile.cells(&format!("{current}{cluster}"), 0)?
                                    > self.profile.columns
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
