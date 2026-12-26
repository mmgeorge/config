use crate::error::{Context, Result, ensure};
use forge_buffer::block::{BufferBlock, GutterPlacement, TextPosition, TextRange};
use forge_buffer::text::BufferText;

/// Materializes Markdown padding once so native wrapping shares the parser's content origin.
pub(crate) fn materialize(block: &mut BufferBlock) -> Result<()> {
    if !block.metadata.markdown {
        return Ok(());
    }
    let Some(layout) = block.metadata.layout.as_mut() else {
        return Ok(());
    };
    let padding = layout.indent - 2;
    if padding == layout.source_indent {
        return Ok(());
    }
    ensure!(
        layout.source_indent == 0,
        "content layout was materialized before resolution completed"
    );
    layout.source_indent = padding;
    pad_rows(block, |_| padding)
}

/// Indent retained rows and shift every source range by the same byte count.
pub(crate) fn nest_saved(blocks: &mut [BufferBlock], indent: usize) -> Result<()> {
    for block in blocks.iter_mut().filter(|block| block.text.row_count() > 0) {
        let layout = block
            .metadata
            .layout
            .get_or_insert(forge_buffer::block::ContentLayout {
                indent: 2,
                marker: None,
                source_indent: 0,
            });
        layout.indent += indent;
        if block.metadata.markdown {
            layout.source_indent += indent;
            pad_rows(block, |_| indent)?;
        }
    }
    Ok(())
}

/// Reserve transcript nesting and diff gutters as whitespace so soft wraps align with source.
pub(crate) fn materialize_diff(block: &mut BufferBlock) -> Result<()> {
    // Gap blocks have only virtual controls. Keep their nesting virtual too so
    // the physical line stays empty and arrows never count as source bytes.
    if !block.metadata.gaps.is_empty() && block.metadata.gaps.len() == block.text.row_count() {
        return Ok(());
    }
    let layout = block
        .metadata
        .layout
        .as_mut()
        .context("diff layout is missing")?;
    let indent = layout.indent - 2;
    let mut padding = vec![indent; block.text.row_count()];
    for gutter in &mut block.metadata.gutter {
        if gutter.placement != GutterPlacement::Inline || gutter.position.column != 0 {
            continue;
        }
        let width = &mut padding[gutter.position.row];
        gutter.position.column = *width;
        gutter.placement = GutterPlacement::Overlay;
        // Diff gutters contain ASCII line numbers, signs, and padding.
        *width += gutter
            .chunk
            .iter()
            .map(|chunk| chunk.text.len())
            .sum::<usize>();
    }
    layout.source_indent = indent;
    if padding.iter().all(|width| *width == 0) {
        return Ok(());
    }
    pad_rows(block, |row| padding[row])
}

fn pad_rows(block: &mut BufferBlock, padding: impl Fn(usize) -> usize) -> Result<()> {
    let count = block.text.row_count();
    block.text = BufferText::from_rows(
        block
            .text
            .rows()
            .enumerate()
            .map(|(row, line)| format!("{}{line}", " ".repeat(padding(row)))),
    )?;
    let position = |position: &mut TextPosition| {
        if position.row < count {
            position.column += padding(position.row);
        }
    };
    let range = |range: &mut TextRange| {
        position(&mut range.start);
        if range.end.column != 0 || range.start.row == range.end.row {
            position(&mut range.end);
        }
    };
    for target in &mut block.metadata.target {
        if target.range.start.column != 0
            || target.range.end.column != 0
            || target.range.start.row == target.range.end.row
        {
            range(&mut target.range);
        }
    }
    for decoration in block
        .metadata
        .decoration
        .iter_mut()
        .chain(&mut block.metadata.visible_decoration)
        .chain(&mut block.metadata.source_highlight)
    {
        range(&mut decoration.range);
    }
    for conceal in &mut block.metadata.conceal {
        range(&mut conceal.range);
    }
    // A preview ending inside a line must keep the same source bytes after nesting.
    for fold in &mut block.metadata.fold {
        if fold.start.column > 0 {
            position(&mut fold.start);
        }
    }
    for segment in &mut block.metadata.markdown_segment {
        range(&mut segment.display);
    }
    for thought in &mut block.metadata.thought {
        range(thought);
    }
    for overlay in &mut block.metadata.source_overlay {
        range(&mut overlay.range);
    }
    for gutter in &mut block.metadata.gutter {
        if gutter.placement != GutterPlacement::Overlay {
            position(&mut gutter.position);
        }
    }
    block.validate()?;
    Ok(())
}
