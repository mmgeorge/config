use forge_buffer::block::{BufferBlock, Decoration, TextPosition, TextRange};

/// Locate an unwrapped byte offset in rows wrapped without continuation indent.
pub(super) fn wrapped_position(rows: &[impl AsRef<str>], byte_offset: usize) -> (usize, usize) {
    let mut consumed = 0;
    for (row_index, row) in rows.iter().enumerate() {
        let row = row.as_ref();
        if byte_offset <= consumed + row.len() {
            let column = byte_offset - consumed;
            if row.is_char_boundary(column) {
                return (row_index, column);
            }
        }
        consumed += row.len();
    }
    let last = rows.len().saturating_sub(1);
    (last, rows.get(last).map_or(0, |row| row.as_ref().len()))
}

/// Mark a running status glyph for the editor's animated overlay.
pub(super) fn status_spinner(row: usize, column: usize, marker: &str) -> Decoration {
    Decoration {
        range: TextRange {
            start: TextPosition { row, column },
            end: TextPosition {
                row,
                column: column + marker.len(),
            },
        },
        capture: "ForgeTimelineStatusSpinner".into(),
        priority: 110,
    }
}

/// Mark a section of secondary status rows.
pub(super) fn decorate_status_hint(block: &mut BufferBlock, start: usize) {
    block.metadata.decoration.push(Decoration {
        range: TextRange {
            start: TextPosition {
                row: start,
                column: 0,
            },
            end: TextPosition {
                row: block.text.row_count(),
                column: 0,
            },
        },
        capture: "ForgeStatusHint".into(),
        priority: 100,
    });
}
