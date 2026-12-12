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

use crate::ContractError;
use crate::block::{Decoration, TargetRange, TextPosition, TextRange};
use crate::identity::TargetId;
use crate::markdown::{MarkdownCode, MarkdownCodeRow, RenderedMarkdown, linked_source_fences};
use crate::text::BufferText;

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
) -> Result<(), ContractError> {
    let edit = match interpret(&rendered.suggestion_fence, target) {
        SuggestionOutcome::Absent => return Ok(()),
        SuggestionOutcome::Rejected { reason } => {
            let after = rendered.suggestion_fence.iter().map(|fence| fence.rows.end).max();
            let at = after.unwrap_or(rendered.block.text.row_count());
            let note = format!("Forge cannot apply this suggestion: {reason}.");
            replace_rows(rendered, at..at, vec![(note, "Comment")]);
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
    let skip = (edit.start_line - edit.first_line) as usize;
    let take = (edit.end_line - edit.start_line + 1) as usize;
    let mut rows: Vec<(String, &'static str)> = edit.original[skip..skip + take]
        .iter()
        .map(|line| (format!("{prefix}{line}"), "ForgeDeleteBg"))
        .collect();
    rows.extend(
        edit.replacement
            .iter()
            .map(|line| (format!("{prefix}{line}"), "ForgeAddBg")),
    );
    let code_rows: Vec<MarkdownCodeRow> = rows
        .iter()
        .enumerate()
        .map(|(offset, (text, _))| MarkdownCodeRow {
            position: TextPosition {
                row: fence.rows.start + offset,
                column: prefix.len(),
            },
            text: text[prefix.len()..].to_owned(),
        })
        .collect();
    let count = rows.len();
    rendered
        .code
        .retain(|code| !code.row.iter().any(|row| fence.rows.contains(&row.position.row)));
    replace_rows(rendered, fence.rows.clone(), rows);
    let preview = fence.rows.start..fence.rows.start + count;
    rendered.code.push(MarkdownCode {
        language: target.language.clone(),
        row: code_rows,
    });
    let id = TargetId(format!("{}:suggestion", rendered.block.id.0));
    rendered.block.metadata.target.insert(
        0,
        TargetRange {
            id: id.clone(),
            range: TextRange {
                start: TextPosition { row: preview.start, column: 0 },
                end: TextPosition { row: preview.end, column: 0 },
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

/// Replace `removed` rows with `added` rows, giving each new row a full-line
/// background, and shift every later row-addressed field.
fn replace_rows(
    rendered: &mut RenderedMarkdown,
    removed: std::ops::Range<usize>,
    added: Vec<(String, &'static str)>,
) {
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
    let mut background = Vec::with_capacity(count);
    for (offset, (_, capture)) in added.iter().enumerate() {
        let row = removed.start + offset;
        background.push(Decoration {
            range: TextRange {
                start: TextPosition { row, column: 0 },
                end: TextPosition { row: row + 1, column: 0 },
            },
            capture: (*capture).into(),
            priority: 80,
        });
    }
    let end = removed.end.min(text.len());
    let start = removed.start.min(end);
    text.splice(start..end, added.into_iter().map(|(row, _)| row));
    let metadata = &mut rendered.block.metadata;
    let translate = |range: &mut TextRange| {
        range.start.row = map(range.start.row);
        range.end.row = map(range.end.row);
    };
    metadata.target.iter_mut().for_each(|target| translate(&mut target.range));
    metadata.decoration.iter_mut().for_each(|span| translate(&mut span.range));
    metadata
        .markdown_segment
        .iter_mut()
        .for_each(|segment| translate(&mut segment.display));
    metadata
        .visible_decoration
        .iter_mut()
        .for_each(|span| translate(&mut span.range));
    metadata.decoration.extend(background);
    for item in &mut rendered.source {
        item.output = map(item.output.start)..map(item.output.end);
    }
    for code in &mut rendered.code {
        for row in &mut code.row {
            row.position.row = map(row.position.row);
        }
    }
    for fence in &mut rendered.linked_fence {
        fence.first_row = map(fence.first_row);
    }
    if let Ok(rows) = BufferText::from_rows(text) {
        rendered.block.text = rows;
    }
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
fn percent_decode(path: &str) -> Option<String> {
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

#[cfg(test)]
mod tests {
    use super::*;

    fn fence(info: &str, text: &str) -> SuggestionFence {
        SuggestionFence {
            info: info.to_owned(),
            rows: 0..1,
            indent: 0,
            text: text.to_owned(),
        }
    }

    fn target() -> SuggestionTarget {
        SuggestionTarget {
            path: "a.lua".to_owned(),
            language: "lua".to_owned(),
            first_line: 3,
            lines: vec!["one".into(), "two".into(), "three".into()],
        }
    }

    #[test]
    fn resolves_target_from_single_linked_fence() {
        let request = "Explain\n\n```lua a%20b.lua#L3-L5\none\ntwo\nthree\n```\n";
        let target = SuggestionTarget::resolve(request, None).expect("one linked fence");
        assert_eq!(target.path, "a b.lua");
        assert_eq!(target.language, "lua");
        assert_eq!(target.first_line, 3);
        assert_eq!(target.lines, ["one", "two", "three"]);
    }

    #[test]
    fn falls_back_to_opening_request_fence() {
        let opening = "```lua a.lua#L3-L5\none\ntwo\nthree\n```";
        let target = SuggestionTarget::resolve("follow up", Some(opening));
        assert_eq!(target, SuggestionTarget::resolve(opening, None));
        assert!(target.is_some());
    }

    #[test]
    fn refuses_ambiguous_or_inconsistent_targets() {
        let two = "```lua a.lua#L1-L1\nx\n```\n```lua b.lua#L1-L1\ny\n```";
        assert!(SuggestionTarget::resolve(two, None).is_none());
        assert!(SuggestionTarget::resolve("no fence", None).is_none());
        let mismatched = "```lua a.lua#L3-L5\none\ntwo\n```";
        assert!(SuggestionTarget::resolve(mismatched, None).is_none());
    }

    #[test]
    fn interprets_one_valid_fence() {
        let outcome = interpret(&[fence("suggestion 4-4", "TWO\n")], &target());
        let SuggestionOutcome::Proposed(edit) = outcome else {
            panic!("expected a proposal");
        };
        assert_eq!((edit.start_line, edit.end_line), (4, 4));
        assert_eq!(edit.replacement, ["TWO"]);
        assert_eq!(edit.original.len(), 3);

        let SuggestionOutcome::Proposed(delete) =
            interpret(&[fence("suggestion 4-4", "")], &target())
        else {
            panic!("expected a proposal");
        };
        assert!(delete.replacement.is_empty());
    }

    fn render(source: &str) -> RenderedMarkdown {
        crate::markdown::MarkdownRenderer::render(
            crate::identity::BlockId("reply".into()),
            source,
            &crate::width::WidthProfile::default(),
        )
        .unwrap()
    }

    #[test]
    fn projects_preview_rows_and_target() {
        let mut rendered = render("Fix it.\n\n```suggestion 4-4\nTWO\n```\n\nAfter.\n");
        let fence_rows = rendered.suggestion_fence[0].rows.clone();
        let after_row = rendered.block.text.row_count() - 1;
        project(&mut rendered, &target()).unwrap();
        let preview = rendered.suggestion.clone().expect("rendered suggestion");
        assert_eq!(preview.rows, fence_rows.start..fence_rows.start + 2);
        let rows: Vec<_> = rendered.block.text.rows().collect();
        assert!(rows[preview.rows.start].ends_with("two"));
        assert!(rows[preview.rows.start + 1].ends_with("TWO"));
        assert_eq!(rendered.block.text.row_count() - 1, after_row + 1);
        let captures: Vec<_> = rendered
            .block
            .metadata
            .decoration
            .iter()
            .filter(|span| span.range.start.row >= preview.rows.start && span.range.start.row < preview.rows.end)
            .map(|span| span.capture.as_str())
            .collect();
        assert!(captures.contains(&"ForgeDeleteBg") && captures.contains(&"ForgeAddBg"));
        assert!(rendered.code.iter().any(|code| code.language == "lua"));
        let target_range = rendered
            .block
            .metadata
            .target
            .iter()
            .find(|target| target.id == preview.target)
            .expect("activation target");
        assert_eq!(
            (target_range.range.start.row, target_range.range.end.row),
            (preview.rows.start, preview.rows.end)
        );
    }

    #[test]
    fn rejected_fence_keeps_code_and_adds_reason() {
        let source = "```suggestion 3-3\na\n```\n\n```suggestion 4-4\nb\n```\n";
        let mut rendered = render(source);
        let before = rendered.block.text.row_count();
        project(&mut rendered, &target()).unwrap();
        assert!(rendered.suggestion.is_none());
        assert_eq!(rendered.block.text.row_count(), before + 1);
        assert!(rendered
            .block
            .text
            .rows()
            .any(|row| row.contains("Forge cannot apply this suggestion")));
    }

    #[test]
    fn rejects_invalid_fences() {
        let target = target();
        assert_eq!(interpret(&[], &target), SuggestionOutcome::Absent);
        for fences in [
            vec![fence("suggestion 3-3", "a\n"), fence("suggestion 4-4", "b\n")],
            vec![fence("suggestion", "a\n")],
            vec![fence("suggestion 5-4", "a\n")],
            vec![fence("suggestion 2-3", "a\n")],
        ] {
            assert!(matches!(
                interpret(&fences, &target),
                SuggestionOutcome::Rejected { .. }
            ));
        }
    }
}
