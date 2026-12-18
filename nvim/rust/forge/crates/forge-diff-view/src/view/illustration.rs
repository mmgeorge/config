//! Display literal patch rows with the same captures and replacement matching as DiffView.

use std::ops::Range;

use forge_buffer::ContractError;
use forge_buffer::block::{BlockMetadata, Decoration, Gutter, TextPosition, TextRange};
use forge_diff::{IntralineResult, engine::DiffEngine};
use forge_markdown::markdown::{MarkdownCode, MarkdownCodeRow, RenderedMarkdown};
use forge_syntax::syntax::SyntaxLanguage;

use crate::presentation::{RowChange, summary_columns};

/// Style populated diff bodies without changing Markdown fences or source mappings.
/// Leave empty fences for the repository link resolver.
pub fn project(rendered: &mut RenderedMarkdown) {
    let mut syntax = Vec::new();
    for code in &rendered.code {
        let is_diff = code.language == "diff"
            || code.language.strip_prefix("diff:").is_some_and(|name| !name.is_empty());
        if is_diff && !code.row.is_empty() {
            decorate_rows(&mut rendered.block.metadata, &mut syntax, code);
        }
    }
    rendered.code.extend(syntax);
}

/// Decorate an already placed patch body without changing its heading or introducing actions.
/// Use `diff:language` to submit unsigned source fragments to the Markdown syntax worker.
pub fn decorate(rendered: &mut RenderedMarkdown, code: &MarkdownCode) -> Result<(), ContractError> {
    for row in &code.row {
        let placed = rendered
            .block
            .text
            .row(row.position.row)
            .and_then(|text| text.get(row.position.column..));
        if !placed.is_some_and(|text| text.starts_with(&row.text)) {
            return Err(ContractError(
                "diff row does not match its displayed source",
            ));
        }
    }
    decorate_rows(&mut rendered.block.metadata, &mut rendered.code, code);
    Ok(())
}

/// Accumulate one adjacent replacement run, then emphasize matching lines on each side.
fn decorate_rows(
    metadata: &mut BlockMetadata,
    syntax: &mut Vec<MarkdownCode>,
    code: &MarkdownCode,
) {
    number_hunks(metadata, code);
    let language = SyntaxLanguage::from_name(
        code.language
            .strip_prefix("diff:")
            .unwrap_or(&code.language),
    );
    let mut removed = Vec::new();
    let mut added = Vec::new();
    let mut before = Vec::new();
    let mut after = Vec::new();
    let mut in_hunk = false;
    for row in &code.row {
        // A space in column zero inside a unified hunk marks unchanged source.
        let text = if in_hunk {
            row.text.as_str()
        } else {
            row.text.trim_start()
        };
        let heading = text.starts_with("@@ ")
            || (!in_hunk && (text.starts_with("--- ") || text.starts_with("+++ ")));
        if heading || !text.starts_with(['-', '+']) {
            emphasize(metadata, &removed, &added);
            removed.clear();
            added.clear();
            if heading {
                in_hunk = text.starts_with("@@ ");
                mark(
                    &mut metadata.decoration,
                    row.position,
                    0..row.text.len(),
                    "ForgeHunkBoundary",
                    100,
                );
            } else if language.is_some() && text != "\\ No newline at end of file" {
                let mut context = row.clone();
                if in_hunk && context.text.starts_with(' ') {
                    context.position.column += 1;
                    context.text.remove(0);
                }
                before.push(context.clone());
                after.push(context);
            }
            continue;
        }
        let change = if text.starts_with('-') {
            RowChange::Removed
        } else {
            RowChange::Added
        };
        let sign = row.text.len() - text.len();
        let (_, background, foreground, _) = change.style();
        mark(
            &mut metadata.decoration,
            row.position,
            0..row.text.len(),
            background,
            91,
        );
        mark(
            &mut metadata.visible_decoration,
            row.position,
            sign..sign + 1,
            foreground,
            110,
        );
        let position = TextPosition {
            row: row.position.row,
            column: row.position.column + sign + 1,
        };
        let source = &text[1..];
        let (run, side) = if change == RowChange::Removed {
            (&mut removed, &mut before)
        } else {
            (&mut added, &mut after)
        };
        run.push((position, source));
        if language.is_some() {
            side.push(MarkdownCodeRow {
                position,
                text: source.to_owned(),
            });
        }
    }
    emphasize(metadata, &removed, &added);
    if let Some(language) = language {
        for row in [before, after] {
            if !row.is_empty() {
                syntax.push(MarkdownCode {
                    language: language.name().into(),
                    row,
                });
            }
        }
    }
}

/// A verified hunk supplies coordinates. Informal snippets have no line numbers.
fn number_hunks(metadata: &mut BlockMetadata, code: &MarkdownCode) {
    let mut headers = code
        .row
        .iter()
        .enumerate()
        .filter_map(|(index, row)| row.text.starts_with("@@ ").then_some(index))
        .peekable();
    while let Some(start) = headers.next() {
        let end = headers.peek().copied().unwrap_or(code.row.len());
        let text = code.row[start..end]
            .iter()
            .map(|row| row.text.as_str())
            .collect::<Vec<_>>()
            .join("\n");
        let Ok(hunk) = forge_diff::patch::PatchHunk::parse_at_header(&text) else {
            continue;
        };
        let width = hunk.old_lines.end.max(hunk.new_lines.end).to_string().len();
        let mut index = start + 1;
        for line in hunk.row {
            let numbers =
                [line.old_line(), line.new_line()].map(|line| line.map(|value| value + 1));
            metadata.gutter.push(Gutter {
                position: code.row[index].position,
                placement: Default::default(),
                chunk: summary_columns(line.kind().into(), numbers, width),
                priority: 100,
            });
            index += 1 + usize::from(line.no_newline);
        }
    }
}

/// Offset each side's UTF-8 ranges by the actual sign position in the rendered document.
fn emphasize(
    metadata: &mut BlockMetadata,
    removed: &[(TextPosition, &str)],
    added: &[(TextPosition, &str)],
) {
    if removed.is_empty() || added.is_empty() {
        return;
    }
    let left: Vec<_> = removed.iter().map(|(_, text)| *text).collect();
    let right: Vec<_> = added.iter().map(|(_, text)| *text).collect();
    let comparison = DiffEngine::fragment_emphasis(&left, &right);
    if let IntralineResult::Emphasis { old, new } = comparison {
        for (rows, ranges, change) in [
            (removed, old, RowChange::Removed),
            (added, new, RowChange::Added),
        ] {
            for ((position, _), spans) in rows.iter().zip(ranges) {
                for span in spans {
                    mark(
                        &mut metadata.visible_decoration,
                        *position,
                        span,
                        change.style().3,
                        200,
                    );
                }
            }
        }
    }
}

/// Place a code-relative byte range after the Markdown container prefix.
fn mark(
    output: &mut Vec<Decoration>,
    position: TextPosition,
    span: Range<usize>,
    capture: &str,
    priority: u16,
) {
    let point = |offset| TextPosition {
        row: position.row,
        column: position.column + offset,
    };
    output.push(Decoration {
        range: TextRange {
            start: point(span.start),
            end: point(span.end),
        },
        capture: capture.into(),
        priority,
    });
}
