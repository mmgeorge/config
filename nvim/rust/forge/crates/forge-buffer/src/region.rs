//! Place a sequence of styled child blocks inside a Markdown block.
use crate::block::{BlockMetadata, BufferBlock, TextPosition};
use crate::{
    ContractError,
    document::BufferDocument,
    identity::{BlockId, FoldId},
    sequence::SequenceEdit,
    width::WidthProfile,
};
use std::ops::Range;

#[derive(Clone)]
pub struct RegionLayout {
    pub width: WidthProfile,
    pub indent_cells: usize,
    pub parent: Option<FoldId>,
}

#[derive(Clone)]
pub enum Boundary {
    DocumentStart,
    Before(BlockId),
    After(BlockId),
    DocumentEnd,
}

#[derive(Clone)]
pub struct BlockSpan {
    pub start: Boundary,
    pub end: Boundary,
}

#[derive(Clone)]
pub struct DocumentRegion {
    pub span: BlockSpan,
    pub layout: RegionLayout,
}

#[derive(Clone)]
pub struct RegionEdit {
    pub replace: BlockSpan,
    pub insert: Vec<BufferBlock>,
}

impl Boundary {
    fn gap(&self, document: &BufferDocument) -> Result<usize, ContractError> {
        match self {
            Self::DocumentStart => Ok(0),
            Self::DocumentEnd => Ok(document.block_count()),
            Self::Before(id) | Self::After(id) => document.block_index(id)
                .map(|index| index + usize::from(matches!(self, Self::After(_))))
                .ok_or(ContractError("region boundary retired")),
        }
    }
}

impl BlockSpan {
    fn resolve(&self, document: &BufferDocument) -> Result<Range<usize>, ContractError> {
        let range = self.start.gap(document)?..self.end.gap(document)?;
        if range.start > range.end {
            return Err(ContractError("reversed region span"));
        }
        Ok(range)
    }

    /// Resolve against one immutable base. The owner can include ancestor edits in the same commit.
    pub fn edits(
        &self,
        document: &BufferDocument,
        changes: Vec<RegionEdit>,
    ) -> Result<Vec<SequenceEdit>, ContractError> {
        let region = self.resolve(document)?;
        let mut edits = Vec::new();
        for change in changes {
            let range = change.replace.resolve(document)?;
            if range.start < region.start || range.end > region.end {
                return Err(ContractError("edit escapes its region"));
            }
            edits.push(SequenceEdit { range, block: change.insert });
        }
        edits.sort_by_key(|edit| (edit.range.start, edit.range.end));
        let mut result: Vec<SequenceEdit> = Vec::new();
        for edit in edits {
            if let Some(previous) = result.last_mut() {
                if previous.range.end > edit.range.start {
                    return Err(ContractError("overlapping region edits"));
                }
                if previous.range.is_empty() && previous.range.start == edit.range.start {
                    previous.range.end = edit.range.end;
                    previous.block.extend(edit.block);
                    continue;
                }
            }
            result.push(edit);
        }
        Ok(result)
    }
}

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
        self.metadata.decoration.extend(block.metadata.decoration.into_iter().map(shift));
        self.metadata.visible_decoration.extend(block.metadata.visible_decoration.into_iter().map(shift));
        self.metadata.gutter.extend(block.metadata.gutter.into_iter().map(|mut gutter| {
            gutter.position.row += start;
            gutter.position.column += prefix.len();
            gutter
        }));
        self.text.extend(block.text.rows().map(|line| format!("{prefix}{line}")));
    }

    /// Get the projected rows and their absolute metadata for one publication.
    pub fn into_parts(self) -> (Vec<String>, BlockMetadata) {
        (self.text, self.metadata)
    }
}

/// Hide closed child bodies while keeping every surviving Markdown coordinate
/// and the owning message's action range in the same row space.
pub fn project_children(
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
            hidden.get_mut(fold.start.row + 1..fold.end.position.row)
                .ok_or(crate::ContractError("invalid embedded fold"))?.fill(true);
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
        if let Some(heading) = &mut fold.heading_start && heading.block == block.id {
            position(&mut heading.position);
        }
        position(&mut fold.start)
    });
    metadata.gutter.retain_mut(|item| position(&mut item.position));
    metadata.target.retain_mut(|item| range(&mut item.range));
    metadata.markdown_segment.retain_mut(|item| range(&mut item.display));
    metadata.thought.retain_mut(range);
    metadata.decoration.retain_mut(|item| range(&mut item.range));
    metadata.visible_decoration.retain_mut(|item| range(&mut item.range));
    metadata.source_highlight.retain_mut(|item| range(&mut item.range));
    metadata.source_overlay.retain_mut(|item| range(&mut item.range));
    metadata.conceal.retain_mut(|item| range(&mut item.range));
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::{Boundary::*, *};
    use crate::{identity::DocumentId, text::BufferText};

    fn block(name: &str) -> BufferBlock {
        BufferBlock {
            id: BlockId(name.into()),
            text: BufferText::from_rows([name]).unwrap(),
            metadata: BlockMetadata::default(),
        }
    }

    #[test]
    fn region_edits_resolve_one_base_and_preserve_insertion_order() {
        let document = BufferDocument::new(
            DocumentId("review".into()),
            vec![block("heading"), block("body"), block("tail")],
        ).unwrap();
        let region = BlockSpan {
            start: After(BlockId("heading".into())),
            end: Before(BlockId("tail".into())),
        };
        let insert = |name| RegionEdit {
            replace: BlockSpan { start: region.start.clone(), end: region.start.clone() },
            insert: vec![block(name)],
        };
        let replace = RegionEdit { replace: region.clone(), insert: vec![block("new")] };
        let edits = region.edits(&document, vec![replace.clone(), insert("a"), insert("b")]).unwrap();
        assert_eq!(edits.len(), 1);
        assert_eq!(edits[0].range, 1..2);
        assert_eq!(edits[0].block.iter().map(|item| item.id.0.as_str()).collect::<Vec<_>>(), ["a", "b", "new"]);
        assert!(region.edits(&document, vec![replace.clone(), replace]).is_err());
        for start in [DocumentStart, DocumentEnd, Before(BlockId("retired".into()))] {
            let change = RegionEdit {
                replace: BlockSpan { start, end: region.end.clone() },
                insert: vec![],
            };
            assert!(region.edits(&document, vec![change]).is_err());
        }
    }
}
