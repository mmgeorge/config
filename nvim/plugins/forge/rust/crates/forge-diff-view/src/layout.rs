//! Resolve a display row back to file-local, zero-context edits.
use crate::source_diff::SourceDiffView;
use forge_diff::{DisplayRow, RawHunkId};
use forge_syntax::source::{SourceCoordinate, SourceSide};
use std::ops::Range;

/// A split row contributes one side. A combined row can have two distinct owners.
#[derive(Clone)]
pub struct EditTarget {
    pub hunk: RawHunkId,
    pub displaced: Option<RawHunkId>,
    pub coordinate: SourceCoordinate,
    pub replacement: Option<(Range<usize>, Range<usize>)>,
}

impl SourceDiffView {
    /// Use the row returned by the cursor. Decorations and virtual text cannot add authority.
    pub fn source_edits(&self, row: &DisplayRow) -> Option<EditTarget> {
        let hunk = row.raw_id?;
        let coordinate = row.new_coordinate().or(row.old_coordinate())?;
        let replacement = if let Some(unit) = &row.comparison.structural {
            Some((unit.old.clone(), unit.new.clone()))
        } else {
            row.comparison
                .inline
                .as_ref()
                .and(row.comparison.counterpart)
                .map(|old| (old..old + 1, coordinate.line..coordinate.line + 1))
        };
        let displaced = replacement.as_ref().and_then(|(original, _)| {
            if original.is_empty() || coordinate.side != SourceSide::New {
                return None;
            }
            let edits = self.analysis().hunks();
            let index = edits.partition_point(|edit| edit.old_lines.end <= original.start);
            let old = edits.get(index)?;
            (old.id != hunk
                && old.old_lines.start <= original.start
                && original.end <= old.old_lines.end)
                .then_some(old.id)
        });
        Some(EditTarget {
            hunk,
            displaced,
            coordinate,
            replacement,
        })
    }
}
