//! Place a sequence of styled child blocks inside a Markdown block.
use crate::block::{BlockMetadata, BufferBlock, TextPosition};

/// Collect the source rows and decorations for an embedded document region.
#[derive(Default)]
pub struct EmbeddedRegion {
    text: Vec<String>,
    metadata: BlockMetadata,
}

impl EmbeddedRegion {
    /// Append a formatted block at its final document position.
    pub fn append(&mut self, block: BufferBlock, first: usize, prefix: &str) {
        let start = first + self.text.len();
        let translate = |position: &mut TextPosition| {
            position.row += start;
            if position.column > 0 {
                position.column += prefix.len();
            }
        };
        let shift = |mut span: crate::block::Decoration| {
            let inline = span.range.start.row == span.range.end.row;
            let starts_line = span.range.start.column == 0;
            translate(&mut span.range.start);
            if inline && starts_line {
                span.range.start.column = prefix.len();
            }
            translate(&mut span.range.end);
            span
        };
        self.metadata
            .decoration
            .extend(block.metadata.decoration.into_iter().map(shift));
        self.metadata
            .visible_decoration
            .extend(block.metadata.visible_decoration.into_iter().map(shift));
        self.metadata
            .gutter
            .extend(block.metadata.gutter.into_iter().map(|mut gutter| {
                gutter.position.row += start;
                gutter.position.column += prefix.len();
                gutter
            }));
        self.metadata
            .gaps
            .extend(block.metadata.gaps.into_iter().map(|mut gap| {
                gap.row += start;
                gap
            }));
        self.text
            .extend(block.text.rows().map(|line| format!("{prefix}{line}")));
    }

    /// Get the rendered rows and their absolute metadata for one publication.
    pub fn into_parts(self) -> (Vec<String>, BlockMetadata) {
        (self.text, self.metadata)
    }
}

/// Hide closed child bodies while keeping every surviving Markdown coordinate
/// and the owning message's action range in the same row space.
pub fn apply_child_folds(
    block: &mut BufferBlock,
    expanded: impl Fn(&str) -> Option<bool>,
) -> Result<(), crate::ContractError> {
    let metadata = &mut block.metadata;
    let count = block.text.row_count();
    let mut hidden = Vec::new();
    for fold in &mut metadata.fold {
        if !fold.heading_marker || fold.end.block != block.id {
            continue;
        }
        if let Some(open) = expanded(&fold.id.0) {
            fold.closed = !open;
        }
        if fold.closed {
            if hidden.is_empty() {
                hidden.resize(count + 1, false);
            }
            hidden
                .get_mut(fold.start.row + 1..fold.end.position.row)
                .ok_or(crate::ContractError("invalid embedded fold"))?
                .fill(true);
        }
    }
    if hidden.is_empty() {
        return Ok(());
    }
    let mut index = Vec::with_capacity(count + 1);
    let mut rows = Vec::new();
    for (row, text) in block.text.rows().enumerate() {
        index.push(rows.len());
        if !hidden[row] {
            rows.push(text);
        }
    }
    index.push(rows.len());
    block.text = crate::text::BufferText::from_rows(rows)?;
    let position = |point: &mut TextPosition| {
        let visible = !hidden[point.row];
        if !visible {
            point.column = 0;
        }
        point.row = index[point.row];
        visible
    };
    let range = |span: &mut crate::block::TextRange| {
        position(&mut span.start);
        position(&mut span.end);
        span.start < span.end
    };
    metadata.fold.retain_mut(|fold| {
        if fold.end.block == block.id {
            position(&mut fold.end.position);
        }
        if let Some(heading) = &mut fold.heading_start
            && heading.block == block.id
        {
            position(&mut heading.position);
        }
        position(&mut fold.start)
    });
    metadata
        .gutter
        .retain_mut(|item| position(&mut item.position));
    metadata.gaps.retain_mut(|gap| {
        let visible = !hidden[gap.row];
        gap.row = index[gap.row];
        visible
    });
    metadata.target.retain_mut(|item| range(&mut item.range));
    metadata
        .markdown_segment
        .retain_mut(|item| range(&mut item.display));
    metadata.thought.retain_mut(range);
    metadata
        .decoration
        .retain_mut(|item| range(&mut item.range));
    metadata
        .visible_decoration
        .retain_mut(|item| range(&mut item.range));
    metadata
        .source_highlight
        .retain_mut(|item| range(&mut item.range));
    metadata
        .source_overlay
        .retain_mut(|item| range(&mut item.range));
    metadata.conceal.retain_mut(|item| range(&mut item.range));
    Ok(())
}
