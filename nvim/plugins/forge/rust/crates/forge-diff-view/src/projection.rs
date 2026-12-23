use forge_buffer::ContractError;
use forge_buffer::block::{
    BlockAnchor, BlockMetadata, BufferBlock, Decoration, DiffGap, FoldRange, GapDirection,
    GapExpansion, Gutter, TextChunk, TextPosition, TextRange,
};
use forge_buffer::identity::{BlockId, FoldId};
use forge_buffer::text::BufferText;
use std::sync::Arc;

use forge_diff::{DisplayHunk, DisplayRow};
use forge_syntax::syntax::{
    HighlightedSource, ParseRequest, SourceAnalysis, SyntaxCapture, SyntaxFamily, SyntaxLanguage,
};

/// Counts consumed from the two ends of one original interval.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct GapExtent {
    pub down: usize,
    pub up: usize,
}

impl GapExtent {
    /// Apply one press against the current published control.
    pub fn expand(&mut self, gap: &DiffGap, request: &GapExpansion) -> Result<(), ContractError> {
        if gap.id != request.id || gap.remaining == 0 || gap.remaining != request.remaining {
            return Err(ContractError("diff gap is no longer current"));
        }
        let count = match request.direction {
            GapDirection::Down if gap.down => &mut self.down,
            GapDirection::Up if gap.up => &mut self.up,
            GapDirection::Down | GapDirection::Up => {
                return Err(ContractError("invalid diff gap direction"));
            }
        };
        *count = count
            .checked_add(gap.remaining.min(10))
            .ok_or(ContractError("diff gap extent overflow"))?;
        Ok(())
    }
}

/// Width of the paired number columns, including their separator.
pub fn number_width(group: &DisplayHunk) -> usize {
    let (old, new) = number_widths(group);
    old + 2 + new
}

/// Center the arrows and line count within the number columns.
pub(crate) fn gap_padding(width: usize, digits: usize, arrows: usize) -> (usize, usize) {
    let cells = digits + 2 * arrows;
    let left = width.saturating_sub(cells) / 2;
    (left, (width + 4).saturating_sub(cells + left))
}

/// Render one empty physical line. The arrow-count unit can borrow the
/// separator and sign cells after the number columns in a narrow gutter.
pub fn gap_block(id: BlockId, gap: DiffGap, width: usize) -> Result<BufferBlock, ContractError> {
    if gap.row != 0 {
        return Err(ContractError("invalid diff gap control"));
    }
    let mut metadata = BlockMetadata::default();
    append_gap_row(&mut metadata, gap, width, 0)?;
    Ok(BufferBlock {
        id,
        text: BufferText::from_rows([""])?,
        metadata,
    })
}

/// Add the navigation controls and full-width background for a hidden source interval.
pub fn append_gap_row(
    metadata: &mut BlockMetadata,
    gap: DiffGap,
    width: usize,
    column: usize,
) -> Result<(), ContractError> {
    if gap.remaining == 0 || !(gap.up || gap.down) {
        return Err(ContractError("invalid source gap control"));
    }
    let count = gap.remaining.to_string();
    let arrows = usize::from(gap.up) + usize::from(gap.down);
    let (left, right) = gap_padding(width, count.len(), arrows);
    let mut chunk = Vec::new();
    let mut push = |text: String, capture: &str| {
        if !text.is_empty() {
            chunk.push(TextChunk {
                text,
                capture: capture.into(),
            });
        }
    };
    push(" ".repeat(left), "ForgeDiffGap");
    if gap.up {
        push("↑ ".into(), "ForgeDiffGapArrow");
    } else {
        push("↓ ".into(), "ForgeDiffGapArrow");
    }
    push(count, "ForgeDiffGapCount");
    if gap.up && gap.down {
        push(" ↓".into(), "ForgeDiffGapArrow");
    }
    push(" ".repeat(right), "ForgeDiffGap");
    let row = gap.row;
    metadata.gaps.push(gap);
    metadata.gutter.push(Gutter {
        placement: Default::default(),
        position: TextPosition { row, column },
        chunk,
        priority: 100,
    });
    metadata.decoration.push(gap_background(row));
    Ok(())
}

/// Format a numeric gutter column and the spacing before the next column.
pub fn line_number(
    line: Option<usize>,
    width: usize,
    number: &str,
    background: &str,
) -> [TextChunk; 2] {
    let text = line.map_or_else(String::new, |line| line.to_string());
    [
        TextChunk {
            text: format!("{text:>width$}"),
            capture: if line.is_some() { number } else { background }.into(),
        },
        TextChunk {
            text: "  ".into(),
            capture: background.into(),
        },
    ]
}

/// Fill one unnumbered diff control row to the window edge.
pub(crate) fn gap_background(row: usize) -> Decoration {
    Decoration {
        range: TextRange {
            start: TextPosition { row, column: 0 },
            end: TextPosition { row: row + 1, column: 0 },
        },
        capture: "ForgeDiffGap".into(),
        priority: 90,
    }
}

/// Parse one source version and defer highlighting to the displayed 128-row windows.
pub async fn optional_syntax(
    engine: &Arc<SourceAnalysis>,
    request: ParseRequest,
) -> (Option<HighlightedSource>, Option<String>) {
    match engine.parse(request).await {
        Ok(root) => (Some(HighlightedSource::scoped(root)), None),
        Err(error) => (
            None,
            Some(format!("Syntax highlighting unavailable: {error:?}")),
        ),
    }
}

/// Parse both sides for a diff, reusing the baseline tree via incremental reparse when possible,
/// and defer highlighting to the displayed 128-row windows.
pub async fn optional_syntax_pair(
    engine: &Arc<SourceAnalysis>,
    old: ParseRequest,
    new: ParseRequest,
) -> (
    Option<HighlightedSource>,
    Option<HighlightedSource>,
    Option<String>,
) {
    let old_bytes = old.source.bytes();
    let new_bytes = new.source.bytes();
    let old_empty = old_bytes.is_empty();
    let new_empty = new_bytes.is_empty();
    let large_rewrite = !old_empty
        && !new_empty
        && old_bytes.len() + new_bytes.len() > 64 * 1024
        && {
            let before = old.source.text();
            let after = new.source.text();
            let prefix = forge_syntax::source::common_prefix_bytes(before, after);
            let suffix = forge_syntax::source::common_suffix_bytes(&before[prefix..], &after[prefix..]);
            prefix + suffix < before.len().min(after.len()) / 2
        };
    if old_empty || new_empty || old.language != new.language || large_rewrite {
        let ((old_syntax, old_diag), (new_syntax, new_diag)) = tokio::join!(
            optional_syntax(engine, old),
            optional_syntax(engine, new),
        );
        let diagnostic = old_diag.into_iter().chain(new_diag).collect::<Vec<_>>();
        return (
            old_syntax,
            new_syntax,
            (!diagnostic.is_empty()).then(|| diagnostic.join("\n")),
        );
    }
    let old_result = engine.parse(old).await;
    match old_result {
        Ok(old_root) => {
            let new_result = engine.update(Arc::clone(&old_root), new).await;
            let (new_syntax, new_diag) = match new_result {
                Ok(new_root) => (Some(HighlightedSource::scoped(new_root)), None),
                Err(error) => (
                    None,
                    Some(format!("Syntax highlighting unavailable: {error:?}")),
                ),
            };
            (Some(HighlightedSource::scoped(old_root)), new_syntax, new_diag)
        }
        Err(old_error) => {
            let (new_syntax, new_diag) = optional_syntax(engine, new).await;
            let mut diagnostic = vec![format!("Syntax highlighting unavailable: {old_error:?}")];
            if let Some(diag) = new_diag {
                diagnostic.push(diag);
            }
            (None, new_syntax, Some(diagnostic.join("\n")))
        }
    }
}

/// Build a file or hunk heading with an independent display margin and unchanged text coordinates.
pub fn header(
    id: BlockId,
    chunk: Vec<TextChunk>,
    indent: usize,
) -> Result<BufferBlock, ContractError> {
    id.validate()?;
    if indent > 4096 {
        return Err(ContractError("diff indentation exceeds 4096 cells"));
    }
    let mut text = String::new();
    let mut metadata = BlockMetadata::default();
    for chunk in chunk {
        let column = text.len();
        text.push_str(&chunk.text);
        metadata.decoration.push(Decoration {
            range: TextRange {
                start: TextPosition { row: 0, column },
                end: TextPosition {
                    row: 0,
                    column: text.len(),
                },
            },
            capture: chunk.capture,
            priority: 100,
        });
    }
    if indent > 0 {
        metadata.gutter.push(Gutter {
            placement: Default::default(),
            position: TextPosition { row: 0, column: 0 },
            chunk: vec![TextChunk {
                text: " ".repeat(indent),
                capture: "ForgeText".into(),
            }],
            priority: 100,
        });
    }
    Ok(BufferBlock {
        id,
        text: BufferText::from_rows([text])?,
        metadata,
    })
}

/// Attach a file or hunk fold whose collapsed row is its header.
///
/// The endpoint is exclusive. Callers retain default expansion and child-collapse policy.
pub fn fold_header(
    header: &mut BufferBlock,
    id: FoldId,
    end: BlockAnchor,
    closed: bool,
    collapse_children: bool,
) {
    header.metadata.fold = vec![FoldRange {
        collapsed_suffix: None,
        id,
        heading_start: None,
        start: TextPosition { row: 0, column: 0 },
        end,
        closed,
        collapse_children,
        expand_children: false,
        heading_marker: false,
    }];
}

/// Append a Markdown source row's syntax highlights and its rendered-mode marks.
///
/// Plan review uses this for authored Markdown that should read as rendered
/// text while keeping its source coordinates.
pub fn append_source_syntax_row(
    metadata: &mut BlockMetadata,
    syntax: &HighlightedSource,
    source_row: usize,
    row: usize,
    text: &str,
) -> Result<(), ContractError> {
    append_syntax_row(metadata, syntax, source_row, row, text)?;
    append_markdown_render_row(metadata, syntax, source_row, row, text)
}

/// Preserve authored Markdown rows and attach rendered-mode decorations at source coordinates.
pub fn markdown_source_block(
    id: BlockId,
    source: &str,
    syntax: &HighlightedSource,
) -> Result<BufferBlock, ContractError> {
    let text = BufferText::from_rows(source.split('\n'))?;
    let mut metadata = BlockMetadata::default();
    for row in 0..text.row_count() {
        append_markdown_render_row(&mut metadata, syntax, row, row, text.row(row).expect("styled source row"))?;
    }
    let block = BufferBlock { id, text, metadata };
    block.validate()?;
    Ok(block)
}

/// Append the marks that make one Markdown source row read as rendered text.
///
/// The marks are `source_highlight` backgrounds for headings, fenced code, and
/// inline code, `conceal` ranges for heading markers, fence lines, and
/// tree-sitter conceal captures such as emphasis delimiters and link
/// destinations, and `source_overlay` text for bullets, heading padding, and
/// fence language labels. Every mark keeps source byte columns, so a viewer can
/// drop the marks on any row it wants to show as raw source.
fn append_markdown_render_row(
    metadata: &mut BlockMetadata,
    syntax: &HighlightedSource,
    source_row: usize,
    row: usize,
    text: &str,
) -> Result<(), ContractError> {
    let capture_list: Vec<_> = syntax
        .captures_intersecting_rows(source_row, source_row.saturating_add(1))
        .collect();
    let fenced_code = capture_list.iter().any(|capture| {
        capture.family == SyntaxFamily::Highlight
            && capture.language == SyntaxLanguage::Markdown
            && capture.name.as_ref() == "markup.raw.block"
    });
    let opening_fence = fence_info(text).filter(|_| {
        capture_list.iter().any(|capture| {
            capture.family == SyntaxFamily::Highlight
                && capture.language == SyntaxLanguage::Markdown
                && capture.name.as_ref() == "markup.raw.block"
                && capture.range.start.row == source_row
                && capture.range.end.row > source_row
        })
    });
    if fenced_code {
        metadata.source_highlight.push(Decoration {
            range: TextRange {
                start: TextPosition { row, column: 0 },
                end: TextPosition {
                    row: row + 1,
                    column: 0,
                },
            },
            capture: "ForgeMarkdownCode".to_owned(),
            priority: 4096,
        });
    }
    if let Some(info) = opening_fence {
        metadata.conceal.push(forge_buffer::block::Conceal {
            range: TextRange {
                start: TextPosition { row, column: 0 },
                end: TextPosition {
                    row,
                    column: text.len(),
                },
            },
            replacement: String::new(),
            line: false,
            priority: 4097,
        });
        metadata
            .source_overlay
            .push(forge_buffer::block::SourceOverlay {
                range: TextRange {
                    start: TextPosition { row, column: 0 },
                    end: TextPosition {
                        row,
                        column: text.len(),
                    },
                },
                text: if info.is_empty() { "" } else { info }.to_owned(),
                capture: info
                    .split_whitespace()
                    .next()
                    .filter(|language| !language.is_empty())
                    .map(|language| format!("ForgeMarkdownCodeInfo:{language}"))
                    .unwrap_or_else(|| "ForgeMarkdownCodeInfo".to_owned()),
                priority: 4097,
            });
    }
    for capture in capture_list {
        if capture.family != SyntaxFamily::Highlight {
            continue;
        }
        let Some(range) = syntax_row_range(capture, source_row, row, text, 0) else {
            continue;
        };
        if capture.language == SyntaxLanguage::MarkdownInline
            && capture.name.as_ref() == "markup.raw"
        {
            metadata.source_highlight.push(Decoration {
                range: range.clone(),
                capture: "ForgeMarkdownCodeInline".to_owned(),
                priority: 4096,
            });
        }
        if capture.family == SyntaxFamily::Highlight
            && capture.language == forge_syntax::syntax::SyntaxLanguage::Markdown
            && capture.name.as_ref() == "markup.list"
            && capture.range.start.row == source_row
        {
            let column = capture.range.start.column;
            if matches!(text.as_bytes().get(column), Some(b'-' | b'+' | b'*')) {
                metadata
                    .source_overlay
                    .push(forge_buffer::block::SourceOverlay {
                        range: TextRange {
                            start: TextPosition { row, column },
                            end: TextPosition {
                                row,
                                column: column + 1,
                            },
                        },
                        text: "●".to_owned(),
                        capture: "ForgeMarkdownBullet".to_owned(),
                        priority: 120,
                    });
            }
        }
        if capture.family == SyntaxFamily::Highlight
            && capture.language == forge_syntax::syntax::SyntaxLanguage::Markdown
            && capture.name.starts_with("markup.heading")
            && capture.range.start.row == source_row
        {
            let marker = text.bytes().take_while(|byte| *byte == b'#').count();
            if (1..=6).contains(&marker) && text.as_bytes().get(marker) == Some(&b' ') {
                let background = format!("ForgeMarkdownH{marker}Bg");
                metadata.source_highlight.push(Decoration {
                    range: range.clone(),
                    capture: background.clone(),
                    priority: 4096,
                });
                let end = TextPosition {
                    row,
                    column: text.len(),
                };
                metadata
                    .source_overlay
                    .push(forge_buffer::block::SourceOverlay {
                        range: TextRange { start: end, end },
                        text: " ".to_owned(),
                        capture: background,
                        priority: 4096,
                    });
                metadata.conceal.push(forge_buffer::block::Conceal {
                    range: TextRange {
                        start: TextPosition { row, column: 0 },
                        end: TextPosition {
                            row,
                            column: marker,
                        },
                    },
                    replacement: String::new(),
                    line: false,
                    priority: capture.priority.max(100),
                });
            }
        }
        if opening_fence.is_some() && capture.conceal_line {
            continue;
        }
        if capture.family != SyntaxFamily::Highlight
            || (capture.conceal.is_none() && !capture.conceal_line)
        {
            continue;
        }
        metadata.conceal.push(forge_buffer::block::Conceal {
            range,
            replacement: capture.conceal.as_deref().unwrap_or("").to_owned(),
            line: capture.conceal_line,
            priority: capture.priority.max(100),
        });
    }
    Ok(())
}

fn fence_info(text: &str) -> Option<&str> {
    let content = text
        .strip_prefix("   ")
        .or_else(|| text.strip_prefix("  "))
        .or_else(|| text.strip_prefix(' '))
        .unwrap_or(text);
    let marker = *content.as_bytes().first()?;
    if !matches!(marker, b'`' | b'~') {
        return None;
    }
    let length = content.bytes().take_while(|byte| *byte == marker).count();
    (length >= 3).then(|| content[length..].trim())
}

pub(crate) fn syntax_row_range(
    capture: &SyntaxCapture,
    source_row: usize,
    row: usize,
    text: &str,
    source_column: usize,
) -> Option<TextRange> {
    let start = if capture.range.start.row == source_row {
        capture
            .range
            .start
            .column
            .saturating_sub(source_column)
            .min(text.len())
    } else {
        0
    };
    let end = if capture.range.end.row == source_row {
        capture
            .range
            .end
            .column
            .saturating_sub(source_column)
            .min(text.len())
    } else {
        text.len()
    };
    (start < end && text.is_char_boundary(start) && text.is_char_boundary(end)).then_some(
        TextRange {
            start: TextPosition { row, column: start },
            end: TextPosition { row, column: end },
        },
    )
}

/// Applies shared change gutters and full-row backgrounds to source or semantic rows.
pub(crate) fn append_change_row(
    metadata: &mut BlockMetadata,
    row: usize,
    change: crate::presentation::RowChange,
    mut columns: Vec<TextChunk>,
    indent: usize,
) -> Result<(), ContractError> {
    if indent > 4096 {
        return Err(ContractError("diff indentation exceeds 4096 cells"));
    }
    let (sign, background, number, _) = change.style();
    if indent > 0 {
        columns.insert(
            0,
            TextChunk {
                text: " ".repeat(indent),
                capture: "ForgeText".into(),
            },
        );
    }
    columns.extend([
        TextChunk {
            text: sign.into(),
            capture: number.into(),
        },
        TextChunk {
            text: " ".into(),
            capture: background.into(),
        },
    ]);
    metadata.gutter.push(Gutter {
        placement: Default::default(),
        position: TextPosition { row, column: 0 },
        chunk: columns,
        priority: 100,
    });
    if change != crate::presentation::RowChange::Context {
        metadata.decoration.push(Decoration {
            range: TextRange {
                start: TextPosition { row, column: 0 },
                end: TextPosition {
                    row: row + 1,
                    column: 0,
                },
            },
            capture: background.into(),
            priority: 90,
        });
    }
    Ok(())
}

/// Syntax trees for both sides of a projected diff row.
pub struct RowSyntax<'syntax> {
    pub hide_delimiter_changes: bool,
    pub old: Option<&'syntax HighlightedSource>,
    pub new: Option<&'syntax HighlightedSource>,
}

/// Keep the filter category on the neutral line number even when no visible
/// token remains. Operators and literals still warrant normal row emphasis.
fn inline_number(
    display: &DisplayRow,
    change: crate::presentation::RowChange,
) -> Option<&'static str> {
    use crate::presentation::RowChange;
    if display.comparison.whole_line_change {
        return None;
    }
    use forge_syntax::syntax::delimiters_only as delimiters;
    match change {
        RowChange::Added if delimiters(&display.text) => Some("ForgeInlineAddLineNr"),
        RowChange::Removed if delimiters(&display.text) => Some("ForgeInlineDeleteLineNr"),
        RowChange::Modified => {
            let removed = display.comparison.inline.as_ref()?;
            let mut changed = display
                .comparison
                .spans
                .iter()
                .filter_map(|range| display.text.get(range.clone()))
                .chain(removed.iter().map(|part| part.text.as_str()));
            let has_tokens = changed.clone().any(|part| !part.trim().is_empty());
            // Preserve explicit indentation changes in the line-based view.
            let inline_only = if has_tokens {
                changed.all(delimiters)
            } else {
                display.text.trim().is_empty()
            };
            inline_only.then_some("ForgeInlineModifyLineNr")
        }
        _ => None,
    }
}

/// Projects source coordinates, change styling, syntax, and intraline emphasis.
pub fn append_display_row(
    metadata: &mut BlockMetadata,
    row: usize,
    display: &DisplayRow,
    group: &DisplayHunk,
    syntax: RowSyntax<'_>,
    change: Option<crate::presentation::RowChange>,
    indent: usize,
) -> Result<(), ContractError> {
    use crate::presentation::RowChange;
    let raw = RowChange::from(display.kind());
    let (category, emphasis) = match (change, &display.comparison.structural) {
        (Some(explicit), _) => (explicit, explicit.style().3),
        (None, Some(unit)) => {
            use forge_diff::StructuralChange as Change;
            let style = match unit.change {
                Change::Removed => RowChange::Removed,
                Change::Added => RowChange::Added,
                Change::Substitution | Change::Insertion | Change::Deletion => {
                    RowChange::Modified
                }
                Change::Preserved => RowChange::Context,
            };
            (style, RowChange::Added.style().3)
        }
        (None, None) if display.comparison.counterpart.is_some() => {
            (RowChange::Modified, raw.style().3)
        }
        (None, None) => (raw, raw.style().3),
    };
    // Keep the same line-number capture for filtering when the only visible
    // evidence of an insertion or deletion would otherwise disappear.
    let quiet =
        syntax.hide_delimiter_changes
            && change.is_none()
            && !display.comparison.whole_line_change
            && {
                use forge_syntax::syntax::delimiters_only;
                match category {
                    RowChange::Added | RowChange::Removed => delimiters_only(&display.text),
                    _ => display.comparison.inline.as_ref().is_some_and(|removed| {
                        (!removed.is_empty() || !display.comparison.spans.is_empty())
                            && removed.iter().all(|part| delimiters_only(&part.text))
                            && display.comparison.spans.iter().all(|span| {
                                display.text.get(span.clone()).is_some_and(delimiters_only)
                            })
                    }),
                }
            };
    let muted = if quiet && category == RowChange::Context {
        Some(if display.comparison.spans.is_empty() {
            "ForgeInlineDeleteLineNr"
        } else {
            "ForgeInlineAddLineNr"
        })
    } else if change.is_none() {
        inline_number(display, category)
    } else {
        None
    };
    let change = if muted.is_some() {
        RowChange::Context
    } else {
        category
    };
    let (_, background, number, _) = change.style();
    let number = muted.unwrap_or(number);
    let old = display.old_coordinate().map(|coordinate| coordinate.line + 1);
    let new = display.new_coordinate().map(|coordinate| coordinate.line + 1);
    let (old_width, new_width) = number_widths(group);
    append_change_row(
        metadata,
        row,
        change,
        line_number(old, old_width, number, background)
            .into_iter()
            .chain(line_number(new, new_width, number, background))
            .collect(),
        indent,
    )?;
    if display.is_gap() {
        metadata.visible_decoration.push(Decoration {
            range: TextRange {
                start: TextPosition { row, column: 0 },
                end: TextPosition {
                    row,
                    column: display.text.len(),
                },
            },
            capture: "ForgeHunkBoundary".into(),
            priority: 100,
        });
    }
    let coordinate = display.new_coordinate().or_else(|| display.old_coordinate());
    let syntax = coordinate.and_then(|coordinate| match coordinate.side {
        forge_syntax::source::SourceSide::Old => syntax.old,
        forge_syntax::source::SourceSide::New => syntax.new,
    });
    if let (Some(syntax), Some(coordinate)) = (syntax, coordinate) {
        append_syntax_row(metadata, syntax, coordinate.line, row, &display.text)?;
    }
    if quiet {
        return Ok(());
    }
    let standalone = muted.is_some() && category != RowChange::Modified;
    let emphasis = if standalone {
        match category {
            RowChange::Removed => "ForgeInlineRemovedText",
            _ => "ForgeInlineAddBg",
        }
    } else {
        emphasis
    };
    let whole = 0..display.text.len();
    let spans = if standalone && !whole.is_empty() {
        std::slice::from_ref(&whole)
    } else {
        display.comparison.spans.as_slice()
    };
    append_inline(metadata, row, &display.text, display.comparison.inline.as_deref().unwrap_or_default(),
        spans, emphasis, muted.is_some())
}

pub(crate) fn append_inline(
    metadata: &mut BlockMetadata,
    row: usize,
    text: &str,
    removals: &[forge_diff::InlineRemoval],
    spans: &[std::ops::Range<usize>],
    emphasis: &str,
    muted: bool,
) -> Result<(), ContractError> {
    for removed in removals {
        if muted && removed.text.trim().is_empty() {
            continue;
        }
        metadata.gutter.push(Gutter {
            placement: Default::default(),
            position: TextPosition {
                row,
                column: removed.column,
            },
            chunk: vec![TextChunk {
                text: removed.text.as_str().to_owned(),
                capture: "ForgeInlineRemovedText".into(),
            }],
            priority: 101,
        });
    }
    for range in spans {
        if range.start >= range.end
            || range.end > text.len()
            || !text.is_char_boundary(range.start)
            || !text.is_char_boundary(range.end)
        {
            return Err(ContractError(
                "diff emphasis is outside source byte boundaries",
            ));
        }
        let mut highlight = |start, end| {
            metadata.visible_decoration.push(Decoration {
                range: TextRange {
                    start: TextPosition { row, column: start },
                    end: TextPosition { row, column: end },
                },
                capture: emphasis.into(),
                priority: 200,
            })
        };
        if muted {
            // Bound extra marks on pathological lines using the existing span budget.
            let text = &text[range.clone()];
            let limit = forge_diff::LineComparison::SPAN_LIMIT;
            if text.split_whitespace().nth(limit).is_some() {
                highlight(
                    range.end - text.trim_start().len(),
                    range.start + text.trim_end().len(),
                );
                continue;
            }
            let mut start = range.start;
            for part in text.split_inclusive(char::is_whitespace) {
                let end = start + part.trim_end().len();
                if start < end {
                    highlight(start, end);
                }
                start += part.len();
            }
        } else {
            highlight(range.start, range.end);
        }
    }
    Ok(())
}

fn number_widths(group: &DisplayHunk) -> (usize, usize) {
    (
        group.old_lines.end.to_string().len().max(3),
        group.new_lines.end.to_string().len().max(3),
    )
}

pub fn append_syntax_row(
    metadata: &mut BlockMetadata,
    syntax: &HighlightedSource,
    source_row: usize,
    row: usize,
    text: &str,
) -> Result<(), ContractError> {
    append_syntax_fragment(
        metadata,
        syntax,
        forge_syntax::syntax::SyntaxPoint {
            row: source_row,
            column: 0,
        },
        row,
        text,
    )
}

/// Project source highlights onto a fragment using the original syntax byte coordinates.
pub fn append_syntax_fragment(
    metadata: &mut BlockMetadata,
    syntax: &HighlightedSource,
    source: forge_syntax::syntax::SyntaxPoint,
    row: usize,
    text: &str,
) -> Result<(), ContractError> {
    let mut captures: Vec<_> = syntax
        .captures_intersecting_rows(source.row, source.row.saturating_add(1))
        .filter(|capture| capture.family == SyntaxFamily::Highlight)
        .collect();
    captures.sort_unstable_by_key(|capture| capture.order());
    for capture in captures {
        let Some(range) = syntax_row_range(capture, source.row, row, text, source.column) else {
            continue;
        };
        metadata.visible_decoration.push(Decoration {
            range,
            capture: format!("@{}.{}", capture.name, capture.language.name()),
            priority: capture.priority,
        });
    }
    Ok(())
}
