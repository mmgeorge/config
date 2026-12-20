//! Layout for parsed Markdown table cells. Every border and continuation is a buffer row.

use pulldown_cmark::Alignment;
use unicode_segmentation::UnicodeSegmentation;

use super::{RenderState, SourceExtent, record_span, row_range};
use forge_buffer::ContractError;
use forge_buffer::block::{BlockMetadata, MarkdownSegment, TextRange};
use forge_buffer::identity::TargetId;
use forge_buffer::width::LayoutWidth;
use std::ops::Range;

pub(super) struct Table {
    pub(super) alignment: Vec<Alignment>,
    pub(super) rows: Vec<TableRow>,
    pub(super) cell: Option<Cell>,
}

pub(super) struct TableRow {
    pub(super) source: Range<usize>,
    pub(super) cells: Vec<Cell>,
}

pub(super) struct Cell {
    pub(super) id: usize,
    text: String,
    metadata: BlockMetadata,
}

struct Line<'a> {
    bytes: Range<usize>,
    join: &'a str,
}

struct Frame {
    top: [&'static str; 3],
    divider: [&'static str; 3],
    bottom: [&'static str; 3],
    vertical: &'static str,
    horizontal: &'static str,
}

impl Frame {
    fn new(profile: LayoutWidth<'_>) -> Self {
        if ["│", "─", "┌", "┬", "┐", "├", "┼", "┤", "└", "┴", "┘"]
            .into_iter()
            .all(|glyph| profile.cells(glyph, 0) == Ok(1))
        {
            return Self {
                top: ["┌", "┬", "┐"],
                divider: ["├", "┼", "┤"],
                bottom: ["└", "┴", "┘"],
                vertical: "│",
                horizontal: "─",
            };
        }
        Self {
            top: ["+"; 3],
            divider: ["+"; 3],
            bottom: ["+"; 3],
            vertical: "|",
            horizontal: "-",
        }
    }
}

impl Cell {
    pub(super) fn new(id: usize) -> Self {
        Self {
            id,
            text: String::new(),
            metadata: BlockMetadata::default(),
        }
    }

    pub(super) fn append(
        &mut self,
        text: &str,
        source: Option<SourceExtent>,
        captures: &[&'static str],
        target: Option<&TargetId>,
    ) {
        let column = self.text.len();
        // Cells contain inline content. Expand literal tabs so alignment padding does not
        // interact with Neovim's tab stops.
        let displayed = text.replace(['\t', '\r', '\n'], " ");
        self.text.push_str(&displayed);
        record_span(
            &mut self.metadata,
            row_range(0, column, self.text.len()),
            source,
            Some(self.id),
            captures,
            target,
        );
    }
}

impl Table {
    pub(super) fn emit(self, state: &mut RenderState<'_>) -> Result<(), ContractError> {
        if self.rows.is_empty() || self.alignment.is_empty() {
            return Ok(());
        }
        let widths = self.widths(state.profile, state.quote_depth)?;
        let frame = Frame::new(state.profile);
        let original_source = state.source_row.clone();
        state.break_row(false)?;
        state.source_row = self.rows[0].source.clone();
        rule(
            state,
            &widths,
            frame.horizontal,
            frame.top,
            "RenderMarkdownTableHead",
        )?;
        for (index, row) in self.rows.iter().enumerate() {
            state.source_row = row.source.clone();
            if index == 1 {
                rule(
                    state,
                    &widths,
                    frame.horizontal,
                    frame.divider,
                    "RenderMarkdownTableHead",
                )?;
            }
            let lines = row
                .cells
                .iter()
                .zip(&widths)
                .map(|(cell, &width)| wrap(&cell.text, width, state.profile))
                .collect::<Result<Vec<_>, _>>()?;
            let height = lines.iter().map(Vec::len).max().unwrap_or(1);
            for continuation in 0..height {
                state.append_span(frame.vertical, None)?;
                for (column, &width) in widths.iter().enumerate() {
                    state.append_span(" ", None)?;
                    if let Some(line) = lines.get(column).and_then(|cell| cell.get(continuation)) {
                        let cell = &row.cells[column];
                        cell.emit(state, line, width, self.alignment[column])?;
                    } else {
                        state.append_span(&" ".repeat(width), None)?;
                    }
                    state.append_span(" ", None)?;
                    state.append_span(frame.vertical, None)?;
                }
                let capture = if index == 0 {
                    "RenderMarkdownTableHead"
                } else {
                    "RenderMarkdownTableRow"
                };
                state.decorate_row(state.row.len() - 1, capture, 109);
                state.break_row(true)?;
            }
        }
        rule(
            state,
            &widths,
            frame.horizontal,
            frame.bottom,
            "RenderMarkdownTableRow",
        )?;
        state.source_row = original_source;
        Ok(())
    }

    fn widths(&self, profile: LayoutWidth<'_>, quotes: usize) -> Result<Vec<usize>, ContractError> {
        let mut minimum = vec![1; self.alignment.len()];
        let mut widths = minimum.clone();
        for row in &self.rows {
            for (index, cell) in row.cells.iter().take(widths.len()).enumerate() {
                widths[index] = widths[index].max(profile.cells(&cell.text, 0)?);
                for grapheme in cell.text.graphemes(true) {
                    minimum[index] = minimum[index].max(profile.cells(grapheme, 0)?);
                }
            }
        }
        let border = profile.cells("│", 0)?;
        let available = profile
            .columns()
            .saturating_sub(1 + 3 * widths.len() + quotes * (border + 1));
        let smallest = minimum.iter().sum::<usize>();
        if available <= smallest {
            return Ok(minimum);
        }
        if widths.iter().sum::<usize>() <= available {
            return Ok(widths);
        }
        // Reduce the widest columns together. A narrow column keeps its natural width.
        let at_limit = |limit| {
            widths
                .iter()
                .zip(&minimum)
                .map(move |(&width, &min)| width.min(limit).max(min))
        };
        let mut low = 1;
        let mut high = *widths.iter().max().expect("nonempty table");
        while low + 1 < high {
            let middle = low + (high - low) / 2;
            if at_limit(middle).sum::<usize>() <= available {
                low = middle;
            } else {
                high = middle;
            }
        }
        let mut result: Vec<_> = at_limit(low).collect();
        let mut spare = available - result.iter().sum::<usize>();
        for (width, natural) in result.iter_mut().zip(widths) {
            if spare > 0 && *width == low && natural > low {
                *width += 1;
                spare -= 1;
            }
        }
        Ok(result)
    }
}

impl Cell {
    fn emit(
        &self,
        state: &mut RenderState<'_>,
        line: &Line<'_>,
        width: usize,
        alignment: Alignment,
    ) -> Result<(), ContractError> {
        let text = &self.text[line.bytes.clone()];
        let unused = width.saturating_sub(state.profile.cells(text, 0)?);
        let padding = match alignment {
            Alignment::Right => unused,
            Alignment::Center => unused / 2,
            Alignment::Left | Alignment::None => 0,
        };
        state.append_span(&" ".repeat(padding), None)?;
        let row = state.row.len() - 1;
        let column = state.row[row].len();
        state.append_span(text, None)?;
        let rebase = |range: &TextRange| {
            let start = range.start.column.max(line.bytes.start);
            let end = range.end.column.min(line.bytes.end);
            (start < end).then(|| {
                row_range(
                    row,
                    column + start - line.bytes.start,
                    column + end - line.bytes.start,
                )
            })
        };
        state
            .metadata
            .decoration
            .extend(self.metadata.decoration.iter().filter_map(|span| {
                Some(forge_buffer::block::Decoration {
                    range: rebase(&span.range)?,
                    ..span.clone()
                })
            }));
        state
            .metadata
            .target
            .extend(self.metadata.target.iter().filter_map(|target| {
                Some(forge_buffer::block::TargetRange {
                    range: rebase(&target.range)?,
                    ..target.clone()
                })
            }));
        let mut preceding = line.join;
        for segment in &self.metadata.markdown_segment {
            let Some(display) = rebase(&segment.display) else {
                continue;
            };
            let source = if segment.source.len()
                == segment.display.end.column - segment.display.start.column
            {
                let start = segment.display.start.column;
                segment.source.start + line.bytes.start.max(start) - start
                    ..segment.source.start + line.bytes.end.min(segment.display.end.column) - start
            } else {
                segment.source.clone()
            };
            let join = std::mem::take(&mut preceding).to_owned();
            state.metadata.markdown_segment.push(MarkdownSegment {
                display,
                source,
                cell: Some(self.id),
                join,
            });
        }
        state.append_span(&" ".repeat(unused - padding), None)
    }
}

fn rule(
    state: &mut RenderState<'_>,
    widths: &[usize],
    horizontal: &str,
    [left, join, right]: [&str; 3],
    capture: &str,
) -> Result<(), ContractError> {
    let mut text = left.to_owned();
    for (index, &width) in widths.iter().enumerate() {
        if index > 0 {
            text.push_str(join);
        }
        text.push_str(&horizontal.repeat(width + 2));
    }
    text.push_str(right);
    state.append_span(&text, None)?;
    state.decorate_row(state.row.len() - 1, capture, 109);
    state.break_row(true)
}

fn wrap<'text>(
    text: &'text str,
    width: usize,
    profile: LayoutWidth<'_>,
) -> Result<Vec<Line<'text>>, ContractError> {
    let mut lines = Vec::new();
    let mut start = 0;
    let mut end = 0;
    let mut cells = 0;
    let mut break_at = None;
    let mut join = "";
    while end < text.len() {
        let grapheme = text[end..]
            .graphemes(true)
            .next()
            .expect("nonempty cell suffix");
        let size = profile.cells(grapheme, cells)?;
        let whitespace = grapheme.chars().all(char::is_whitespace);
        if whitespace && end > start {
            if break_at.is_none_or(|(_, next)| next != end) {
                break_at = Some((end, end + grapheme.len()));
            } else if let Some((_, next)) = &mut break_at {
                *next += grapheme.len();
            }
        }
        if end > start && cells + size > width {
            let (visible, next) = break_at.unwrap_or((end, end));
            let next = if visible == next {
                next
            } else {
                text[next..]
                    .char_indices()
                    .find(|(_, c)| !c.is_whitespace())
                    .map_or(text.len(), |(index, _)| next + index)
            };
            lines.push(Line {
                bytes: start..visible,
                join,
            });
            join = &text[visible..next];
            start = next;
            end = next;
            cells = 0;
            break_at = None;
            continue;
        }
        cells += size;
        end += grapheme.len();
    }
    if start < text.len() || lines.is_empty() {
        lines.push(Line {
            bytes: start..text.len(),
            join,
        });
    }
    Ok(lines)
}
