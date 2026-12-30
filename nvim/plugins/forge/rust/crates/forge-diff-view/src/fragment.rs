//! Apply shared diff decorations to changes embedded in an existing document.

use {
  crate::{
    blocks::{RowSyntax, append_display_row},
    presentation::{RowChange, summary_columns},
  },
  forge_buffer::{
    ContractError,
    block::{BlockMetadata, Decoration, Gutter, TextPosition, TextRange},
  },
  forge_diff::{DisplayHunk, DisplayRow},
};

/// Style a changed row inside a fenced fragment with a literal change sign.
pub fn decorate_change(
  metadata: &mut BlockMetadata,
  display: &DisplayRow,
  group: &DisplayHunk,
  line: TextRange,
  sign: TextPosition,
  change: RowChange,
) -> Result<(), ContractError> {
  let gutters = metadata.gutter.len();
  let spans = metadata.visible_decoration.len();
  let backgrounds = metadata.decoration.len();
  append_display_row(
    metadata,
    sign.row,
    display,
    group,
    RowSyntax { old: None, new: None, hide_delimiter_changes: false },
    None,
    0,
  )?;

  // The sign is already in the text. Only the caller knows whether the
  // fragment carried source line numbers.
  metadata.gutter.remove(gutters);
  for background in &mut metadata.decoration[backgrounds..] {
    background.range = line.clone();
    background.priority = 91;
  }
  let source_column = sign.column + 1;
  for gutter in &mut metadata.gutter[gutters..] {
    gutter.position.column += source_column;
  }
  for span in &mut metadata.visible_decoration[spans..] {
    span.range.start.column += source_column;
    span.range.end.column += source_column;
  }
  metadata.visible_decoration.push(Decoration {
    range: TextRange {
      start: sign,
      end: TextPosition { column: source_column, ..sign },
    },
    capture: change.style().2.into(),
    priority: 110,
  });
  Ok(())
}

/// Format verified source line numbers for the sides present in a fragment row.
pub fn line_numbers(
  position: TextPosition,
  change: RowChange,
  lines: [Option<usize>; 2],
) -> Gutter {
  Gutter {
    position,
    placement: Default::default(),
    chunk: summary_columns(change, lines, 3),
    priority: 100,
  }
}
