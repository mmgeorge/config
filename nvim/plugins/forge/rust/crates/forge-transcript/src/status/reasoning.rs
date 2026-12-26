use forge_buffer::block::{BufferBlock, Decoration, TextPosition, TextRange};
use forge_buffer::identity::BlockId;
use forge_buffer::text::BufferText;
use forge_buffer::width::{LayoutWidth, WidthProfile};
use forge_markdown::markdown::MarkdownRenderer;

use crate::error::Result;

/// One styled sentence from the latest readable reasoning summary.
pub(super) struct ReasoningPreview {
    block: BufferBlock,
}

impl ReasoningPreview {
    /// Render the summary's first readable sentence when available.
    pub(super) fn new(id: BlockId, summary: &str, width: &WidthProfile) -> Result<Option<Self>> {
        let preview =
            MarkdownRenderer::styled_sentence(id, reasoning_preview_source(summary), width)?;
        Ok(preview.map(|preview| Self {
            block: preview.block,
        }))
    }

    /// Read the single physical preview row.
    pub(super) fn text(&self) -> &str {
        self.block.text.row(0).expect("styled sentence has one row")
    }

    /// Fit the preview into the remaining row cells and attach its styling at the insertion point.
    pub(super) fn append_inline(
        mut self,
        block: &mut BufferBlock,
        start: TextPosition,
        max_cells: usize,
        width: &WidthProfile,
    ) -> Result<String> {
        let source = self.text();
        let layout = LayoutWidth::from(width).inset(width.columns.saturating_sub(max_cells));
        let preview = layout.clip_plain(source, "…")?;
        let retained_bytes = if preview != source && preview.ends_with('…') {
            preview.len() - '…'.len_utf8()
        } else {
            preview.len()
        };
        self.clip_decorations(retained_bytes);
        self.place(
            block,
            start,
            start.column + preview.len(),
            "ForgeHarnessAgentThought",
        );
        Ok(preview)
    }

    fn clip_decorations(&mut self, retained_bytes: usize) {
        self.block.metadata.decoration.retain_mut(|decoration| {
            let range = &mut decoration.range;
            if range.start.row != 0 {
                return true;
            }
            if range.end.row > 0 {
                range.end = TextPosition {
                    row: 0,
                    column: retained_bytes,
                };
            } else {
                range.end.column = range.end.column.min(retained_bytes);
            }
            range.start.column < retained_bytes
        });
    }

    fn place(self, block: &mut BufferBlock, start: TextPosition, end_column: usize, capture: &str) {
        let range = TextRange {
            start,
            end: TextPosition {
                row: start.row,
                column: end_column,
            },
        };
        block.metadata.thought.push(range.clone());
        block.metadata.decoration.push(Decoration {
            range,
            capture: capture.into(),
            priority: 105,
        });
        for mut decoration in self.block.metadata.decoration {
            for position in [&mut decoration.range.start, &mut decoration.range.end] {
                position.row += start.row;
                position.column += start.column;
            }
            block.metadata.decoration.push(decoration);
        }
    }
}

/// Append root reasoning to the inline status label or add a separate commentary row.
pub(super) fn append_reasoning_preview(
    block: &mut BufferBlock,
    summary: &str,
    width: &WidthProfile,
    inline: bool,
) -> Result<()> {
    let id = BlockId(format!("{}:thought", block.id.0));
    let Some(preview) = ReasoningPreview::new(id, summary, width)? else {
        return Ok(());
    };
    if inline {
        return append_to_status_label(block, preview, width);
    }
    let start = TextPosition {
        row: block.text.row_count(),
        column: 0,
    };
    let end = preview.text().len();
    let mut rows = block.text.wire_rows();
    rows.push(preview.text());
    block.text = BufferText::from_rows(rows)?;
    preview.place(block, start, end, "ForgeHarnessCommentary");
    Ok(())
}

fn append_to_status_label(
    block: &mut BufferBlock,
    preview: ReasoningPreview,
    width: &WidthProfile,
) -> Result<()> {
    let mut label = block
        .text
        .row(0)
        .expect("status has a primary row")
        .to_owned();
    label.push_str(" · ");
    let remaining = width.columns.saturating_sub(width.cells(&label, 0)?);
    if remaining == 0 {
        return Ok(());
    }
    let start = TextPosition {
        row: 0,
        column: label.len(),
    };
    label.push_str(&preview.append_inline(block, start, remaining, width)?);
    let mut rows = block.text.wire_rows();
    rows[0] = &label;
    block.text = BufferText::from_rows(rows)?;
    Ok(())
}

fn reasoning_preview_source(summary: &str) -> &str {
    // Markdown treats an unfinished bold heading as literal text until its closing marker arrives.
    if let Some(heading) = summary.trim_start().strip_prefix("**") {
        let text = heading.strip_suffix('*').unwrap_or(heading);
        if !text.contains(['*', '\r', '\n']) {
            return text;
        }
    }
    summary
}
