//! Reviewable source suggestions carried by an ordinary conversation thread.
//!
//! A request carries one linked source fence, such as
//! ```` ```lua lua/cache.lua#L120-L145 ````, with the verbatim captured lines. A
//! completed reply may answer with one ```` ```suggestion START-END ```` fence
//! whose one-based, inclusive endpoints address lines inside that captured range.
//! This module reads both from thread text and validates the pair. Nothing here
//! touches a file; the editor applies the edit after the user confirms it.

use std::ops::Range;

use serde::{Deserialize, Serialize};

use crate::markdown::{MarkdownCode, MarkdownCodeRow, RenderedMarkdown, linked_source_fences};
use forge_buffer::ContractError;
use forge_buffer::block::{Decoration, TargetRange, TextPosition, TextRange};
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::text::BufferText;

/// Fence language, `suggestion`, that introduces a proposed replacement in a
/// reply.
pub const SUGGESTION_LANGUAGE: &str = "suggestion";

/// Captured source lines from the request's linked fence that a reply may revise.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct SuggestionTarget {
    /// Workspace-relative path decoded from the linked fence header.
    pub path: String,
    /// Fence language, reused to highlight the preview rows.
    pub language: String,
    /// One-based source line of the first captured line.
    pub first_line: u64,
    /// Verbatim captured lines without line terminators.
    pub lines: Vec<String>,
}

impl SuggestionTarget {
    /// Read the target from the single linked fence in the request. When the
    /// request carries no linked fence, a discussion supplies its opening
    /// request, whose single linked fence then identifies the target. Any other
    /// shape yields `None`, so a suggestion fence in the reply stays plain code.
    pub fn resolve(request: &str, opening: Option<&str>) -> Option<SuggestionTarget> {
        let mut fences = linked_source_fences(request);
        if fences.is_empty()
            && let Some(opening) = opening
        {
            fences = linked_source_fences(opening);
        }
        if fences.len() != 1 {
            return None;
        }
        let fence = fences.swap_remove(0);
        if fence.lines.len() as u64 != fence.last_line - fence.first_line + 1 {
            return None;
        }
        Some(SuggestionTarget {
            path: percent_decode(&fence.path)?,
            language: fence.language,
            first_line: fence.first_line,
            lines: fence.lines,
        })
    }

    /// One-based, inclusive source line of the last captured line.
    pub fn last_line(&self) -> u64 {
        self.first_line + self.lines.len() as u64 - 1
    }
}

/// A closed suggestion fence in a reply, with its header and literal body.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SuggestionFence {
    /// Complete info string, for example `suggestion 127-127`.
    pub info: String,
    /// Rendered rows that hold the fence's authored code.
    pub rows: Range<usize>,
    /// Byte column of the opening fence before transcript layout padding.
    pub indent: usize,
    /// Literal fenced code with Markdown container prefixes removed.
    pub text: String,
}

/// Replacement that one completed reply proposes for part of a target.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub struct SuggestionEdit {
    /// Workspace-relative path of the captured source.
    pub path: String,
    /// One-based source line of the first captured line.
    pub first_line: u64,
    /// Every captured line, which the editor verifies before replacing anything.
    pub original: Vec<String>,
    /// One-based first replaced line.
    pub start_line: u64,
    /// One-based, inclusive last replaced line.
    pub end_line: u64,
    /// Replacement lines; empty proposes deleting the span.
    pub replacement: Vec<String>,
}

/// How a reply relates to its request's target.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum SuggestionOutcome {
    /// The reply has no suggestion fence and renders unchanged.
    Absent,
    /// The reply proposes exactly one valid replacement.
    Proposed(SuggestionEdit),
    /// The reply has a suggestion fence that Forge refuses to interpret.
    Rejected {
        /// Plain-language reason shown under the reply.
        reason: String,
    },
}

/// Validate the reply's suggestion fences against the target without guessing.
pub fn interpret(fences: &[SuggestionFence], target: &SuggestionTarget) -> SuggestionOutcome {
    let Some(fence) = fences.first() else {
        return SuggestionOutcome::Absent;
    };
    if fences.len() > 1 {
        return SuggestionOutcome::Rejected {
            reason: "the reply proposes more than one suggestion".into(),
        };
    }
    let Some((start, end)) = parse_range(&fence.info) else {
        return SuggestionOutcome::Rejected {
            reason: "the suggestion header needs START-END line numbers".into(),
        };
    };
    if start > end {
        return SuggestionOutcome::Rejected {
            reason: "the suggestion range is reversed".into(),
        };
    }
    if start < target.first_line || end > target.last_line() {
        return SuggestionOutcome::Rejected {
            reason: "the suggestion range is outside the selected lines".into(),
        };
    }
    SuggestionOutcome::Proposed(SuggestionEdit {
        path: target.path.clone(),
        first_line: target.first_line,
        original: target.lines.clone(),
        start_line: start,
        end_line: end,
        replacement: split_lines(&fence.text),
    })
}

/// Preview rows and the edit that activating them applies.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct RenderedSuggestion {
    /// Activation target covering every preview row.
    pub target: TargetId,
    /// Rendered rows the preview occupies after projection.
    pub rows: Range<usize>,
    /// Verified replacement the editor applies after confirmation.
    pub edit: SuggestionEdit,
}

/// Replace a valid suggestion fence's rows with removed and added preview rows,
/// or append a short explanation under a rejected fence. Call this on a
/// completed reply only, before excerpt insertion and layout.
pub fn project(
    rendered: &mut RenderedMarkdown,
    target: &SuggestionTarget,
    project_edit: impl FnOnce(
        &SuggestionEdit,
        &TargetId,
    ) -> Result<Vec<forge_buffer::block::BufferBlock>, ContractError>,
) -> Result<(), ContractError> {
    let edit = match interpret(&rendered.suggestion_fence, target) {
        SuggestionOutcome::Absent => return Ok(()),
        SuggestionOutcome::Rejected { reason } => {
            let after = rendered
                .suggestion_fence
                .iter()
                .map(|fence| fence.rows.end)
                .max();
            let at = after.unwrap_or(rendered.block.text.row_count());
            let note = format!("Forge cannot apply this suggestion: {reason}.");
            replace_rows(rendered, at..at, vec![note])?;
            rendered.block.metadata.decoration.push(Decoration {
                range: TextRange {
                    start: TextPosition { row: at, column: 0 },
                    end: TextPosition {
                        row: at + 1,
                        column: 0,
                    },
                },
                capture: "ForgeMuted".into(),
                priority: 80,
            });
            return Ok(());
        }
        SuggestionOutcome::Proposed(edit) => edit,
    };
    let fence = rendered.suggestion_fence[0].clone();
    let prefix = fence
        .text
        .lines()
        .next()
        .and_then(|line| {
            rendered
                .block
                .text
                .row(fence.rows.start)
                .and_then(|row| row.strip_suffix(line))
        })
        .unwrap_or("")
        .to_owned();
    let id = target_id(&rendered.block.id);
    let mut region = forge_buffer::region::EmbeddedRegion::default();
    for block in project_edit(&edit, &id)? {
        region.append(block, fence.rows.start, &prefix);
    }
    let (rows, metadata) = region.into_parts();
    let count = rows.len();
    let code_rows = metadata
        .gutter
        .iter()
        .map(|gutter| MarkdownCodeRow {
            position: gutter.position,
            text: rows[gutter.position.row - fence.rows.start][prefix.len()..].to_owned(),
        })
        .collect();
    rendered.code.retain(|code| {
        !code
            .row
            .iter()
            .any(|row| fence.rows.contains(&row.position.row))
    });
    replace_rows(rendered, fence.rows.clone(), rows)?;
    rendered.block.metadata.gutter.extend(metadata.gutter);
    rendered
        .block
        .metadata
        .decoration
        .extend(metadata.decoration);
    rendered
        .block
        .metadata
        .visible_decoration
        .extend(metadata.visible_decoration);
    let preview = fence.rows.start..fence.rows.start + count;
    rendered.code.push(MarkdownCode {
        language: target.language.clone(),
        row: code_rows,
    });
    rendered.block.metadata.target.insert(
        0,
        TargetRange {
            id: id.clone(),
            range: TextRange {
                start: TextPosition {
                    row: preview.start,
                    column: 0,
                },
                end: TextPosition {
                    row: preview.end,
                    column: 0,
                },
            },
        },
    );
    rendered.suggestion = Some(RenderedSuggestion {
        target: id,
        rows: preview,
        edit,
    });
    Ok(())
}

/// Splice preview text and translate the following Markdown coordinates.
pub fn replace_rows(
    rendered: &mut RenderedMarkdown,
    removed: Range<usize>,
    added: Vec<String>,
) -> Result<(), ContractError> {
    let count = added.len();
    let map = |row: usize| {
        if row < removed.start {
            row
        } else if row < removed.end {
            removed.start
        } else {
            row - removed.len() + count
        }
    };
    let mut text: Vec<String> = rendered.block.text.rows().map(str::to_owned).collect();
    let end = removed.end.min(text.len());
    let start = removed.start.min(end);
    text.splice(start..end, added);
    let rows = BufferText::from_rows(text)?;
    remap_rows(rendered, rows, |row| removed.contains(&row), map);
    Ok(())
}

/// Keep the authored coordinates of surviving rows when projecting a compacted fence.
pub fn remap_rows(
    rendered: &mut RenderedMarkdown,
    rows: BufferText,
    removed: impl Fn(usize) -> bool,
    map: impl Fn(usize) -> usize,
) {
    let metadata = &mut rendered.block.metadata;
    let translate = |range: &mut TextRange| {
        range.start.row = map(range.start.row);
        range.end.row = map(range.end.row);
    };
    // Fence-local byte columns no longer name the text in the projected region.
    metadata
        .markdown_segment
        .retain(|item| !removed(item.display.start.row));
    metadata
        .decoration
        .retain(|item| !removed(item.range.start.row));
    metadata
        .visible_decoration
        .retain(|item| !removed(item.range.start.row));
    metadata
        .gutter
        .retain(|item| !removed(item.position.row));
    metadata
        .target
        .retain(|item| !removed(item.range.start.row));
    metadata
        .target
        .iter_mut()
        .for_each(|target| translate(&mut target.range));
    metadata
        .decoration
        .iter_mut()
        .for_each(|span| translate(&mut span.range));
    metadata
        .markdown_segment
        .iter_mut()
        .for_each(|segment| translate(&mut segment.display));
    metadata
        .visible_decoration
        .iter_mut()
        .for_each(|span| translate(&mut span.range));
    for gutter in &mut metadata.gutter {
        gutter.position.row = map(gutter.position.row);
    }
    for item in &mut rendered.source {
        item.output = map(item.output.start)..map(item.output.end);
    }
    for code in &mut rendered.code {
        code.row.retain(|row| !removed(row.position.row));
        for row in &mut code.row {
            row.position.row = map(row.position.row);
        }
    }
    for fence in &mut rendered.linked_fence {
        fence.first_row = map(fence.first_row);
    }
    for fence in &mut rendered.linked_diff {
        fence.row = map(fence.row);
    }
    metadata.preview_rows.retain(|row| !removed(*row));
    for row in &mut metadata.preview_rows {
        *row = map(*row);
    }
    for fence in &mut rendered.suggestion_fence {
        fence.rows = map(fence.rows.start)..map(fence.rows.end);
    }
    rendered.block.text = rows;
}

/// Identify the suggestion target owned by a rendered Markdown block.
pub fn target_id(block: &BlockId) -> TargetId {
    TargetId(format!("{}:suggestion", block.0))
}

/// Read `START-END` from a `suggestion` info string.
fn parse_range(info: &str) -> Option<(u64, u64)> {
    let mut fields = info.split_ascii_whitespace();
    if fields.next()? != SUGGESTION_LANGUAGE {
        return None;
    }
    let range = fields.next()?;
    if fields.next().is_some() {
        return None;
    }
    let (start, end) = range.split_once('-')?;
    let parse = |digits: &str| {
        if digits.is_empty() || !digits.bytes().all(|byte| byte.is_ascii_digit()) {
            return None;
        }
        digits.parse::<u64>().ok().filter(|line| *line > 0)
    };
    Some((parse(start)?, parse(end)?))
}

/// Split fence body text into lines, dropping the body's final newline.
fn split_lines(text: &str) -> Vec<String> {
    // An empty body is a deletion; a body of one blank line keeps one blank row.
    if text.is_empty() {
        return Vec::new();
    }
    text.strip_suffix('\n')
        .unwrap_or(text)
        .split('\n')
        .map(str::to_owned)
        .collect()
}

/// Decode `%XX` escapes in a fence path. Returns `None` for malformed escapes
/// or non-UTF-8 results.
pub(crate) fn percent_decode(path: &str) -> Option<String> {
    let bytes = path.as_bytes();
    let mut decoded = Vec::with_capacity(bytes.len());
    let mut index = 0;
    while index < bytes.len() {
        if bytes[index] == b'%' {
            let hex = bytes.get(index + 1..index + 3)?;
            let text = std::str::from_utf8(hex).ok()?;
            decoded.push(u8::from_str_radix(text, 16).ok()?);
            index += 3;
        } else {
            decoded.push(bytes[index]);
            index += 1;
        }
    }
    String::from_utf8(decoded).ok()
}
