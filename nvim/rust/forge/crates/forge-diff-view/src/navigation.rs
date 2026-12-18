//! Preserve source coordinates through saved and inline diff presentation.

use forge_buffer::block::{BufferBlock, SourceLine, SourceNeighbor};
use forge_diff::{
    DisplayRow, DisplaySource,
    patch::{PatchFile, PatchRow},
    RawDiff,
};
use forge_syntax::source::SourceSide;
use std::{collections::HashMap, sync::OnceLock};

/// Keep original paths and the extra evidence needed by ambiguous patch rows.
#[derive(Clone)]
pub struct FileNavigation {
    old: Option<String>,
    new: Option<String>,
    context: HashMap<(SourceSide, usize), Vec<SourceNeighbor>>,
    revealed_offsets: OnceLock<Vec<usize>>,
}

impl FileNavigation {
    pub(crate) fn from_paths(old: String, new: String) -> Self {
        Self {
            old: Some(old),
            new: Some(new),
            context: HashMap::new(),
            revealed_offsets: OnceLock::new(),
        }
    }

    /// Determine ambiguity independently for each side of each hunk.
    pub fn from_patch(file: &PatchFile<'_>) -> Self {
        let mut context = HashMap::new();
        for hunk in &file.hunk {
            for side in [SourceSide::Old, SourceSide::New] {
                let rows = hunk.row.iter().filter_map(|row| {
                    let line = match side {
                        SourceSide::Old => row.old_line(),
                        SourceSide::New => row.new_line(),
                    }?;
                    Some((line, logical_text(row)))
                }).collect::<Vec<_>>();
                let mut counts = HashMap::new();
                for (_, text) in &rows {
                    *counts.entry(*text).or_insert(0usize) += 1;
                }
                let distinctive = |text: &str| has_word(text) && counts.get(text) == Some(&1);
                for (index, &(line, text)) in rows.iter().enumerate() {
                    if distinctive(text) {
                        continue;
                    }
                    let neighbors = [index.checked_sub(1), Some(index + 1)]
                        .into_iter()
                        .flatten()
                        .filter_map(|index| rows.get(index))
                        .filter(|(_, text)| distinctive(text))
                        .map(|&(line, text)| SourceNeighbor { line: line + 1, text: text.into() })
                        .collect();
                    context.insert((side, line), neighbors);
                }
            }
        }
        Self { old: file.old_path.clone(), new: file.new_path.clone(), context, revealed_offsets: OnceLock::new() }
    }

    /// Bind rows to their original coordinates before materializing any gutters.
    pub fn attach(&self, block: &mut BufferBlock, rows: &[DisplayRow]) {
        for (index, row) in rows.iter().enumerate() {
            if let Some(position) = row.new_coordinate().or_else(|| row.old_coordinate()) {
                self.bind(block, index, position.side, position.line, &row.text);
            }
        }
    }

    /// Resolve split and revealed context against the captured new side.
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
        let Some(target) = block.metadata.source_lines.first_mut() else {
            return;
        };
        // Revealed context may fall outside the original patch. Build the index
        // only when an ambiguous line actually needs captured evidence.
        if target.context.as_ref().is_none_or(|neighbors| !neighbors.is_empty())
            || row.kind() != forge_diff::RowKind::Context
            || self.context.contains_key(&(SourceSide::New, target.line - 1))
        {
            return;
        }
        let source = diff.source().new_side().text();
        let offsets = self.revealed_offsets.get_or_init(|| {
            std::iter::once(0).chain(memchr::memchr_iter(b'\n', source.as_bytes()).map(|offset| offset + 1)).collect()
        });
        target.context = Some([target.line.checked_sub(2), Some(target.line)]
            .into_iter().flatten().filter_map(|index| {
                let text = source[*offsets.get(index)?..].lines().next()?;
                has_word(text).then(|| SourceNeighbor { line: index + 1, text: text.into() })
            }).collect());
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
        let context = self.context.get(&(side, line)).cloned()
            .or_else(|| (!has_word(text)).then(Vec::new));
        block.metadata.source_lines.push(SourceLine {
            row,
            path: path.clone(),
            line: line + 1,
            bytes: text.len(),
            context,
        });
    }
}

/// Exclude a CRLF terminator while preserving whitespace in the source.
fn logical_text<'a>(row: &PatchRow<'a>) -> &'a str {
    row.text.strip_suffix('\r').unwrap_or(row.text)
}

/// Blank lines and punctuation alone need corroborating context.
fn has_word(text: &str) -> bool {
    text.chars().any(char::is_alphanumeric)
}
