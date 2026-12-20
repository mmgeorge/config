//! Preserve source coordinates through saved and inline diff presentation.

use forge_buffer::block::{BufferBlock, SourceLine};
use forge_diff::{DisplayRow, DisplaySource, RawDiff, patch::PatchFile};
use forge_syntax::source::SourceSide;

/// Original file paths for the two sides of a comparison.
#[derive(Clone)]
pub struct FileNavigation {
    old: Option<String>,
    new: Option<String>,
}

impl FileNavigation {
    /// Bind rows to the supplied paths, omitting targets for an empty path.
    pub fn from_paths(old: String, new: String) -> Self {
        Self {
            old: Some(old),
            new: Some(new),
        }
    }

    /// Capture both sides' paths from a parsed patch.
    pub fn from_patch(file: &PatchFile<'_>) -> Self {
        Self {
            old: file.old_path.clone(),
            new: file.new_path.clone(),
        }
    }

    /// Bind rows to their original coordinates before materializing any gutters.
    pub fn attach(&self, block: &mut BufferBlock, rows: &[DisplayRow]) {
        for (index, row) in rows.iter().enumerate() {
            if let Some(position) = row.new_coordinate().or_else(|| row.old_coordinate()) {
                self.bind(block, index, position.side, position.line, &row.text);
            }
        }
    }

    /// Resolve revealed context against the captured new side.
    pub(crate) fn attach_source(&self, block: &mut BufferBlock, row: &DisplayRow, diff: &RawDiff) {
        if let DisplaySource::Context(position) = row.source {
            let line = match position.side {
                SourceSide::New => position.line,
                SourceSide::Old => diff.opposite_line(position.line, SourceSide::Old),
            };
            self.bind(block, 0, SourceSide::New, line, &row.text);
        } else {
            self.attach(block, std::slice::from_ref(row));
        }
    }

    /// Bind a row of a raw patch after its unified diff sign.
    pub(crate) fn bind(
        &self,
        block: &mut BufferBlock,
        row: usize,
        side: SourceSide,
        line: usize,
        text: &str,
    ) {
        let path = match side {
            SourceSide::Old => &self.old,
            SourceSide::New => &self.new,
        };
        let Some(path) = path.as_ref().filter(|path| !path.is_empty()) else {
            return;
        };
        block.metadata.source_lines.push(SourceLine {
            row,
            path: path.clone(),
            line: line + 1,
            bytes: text.len(),
        });
    }
}
