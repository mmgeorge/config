//! Translate saved source selections through edits to the same file.

use crate::source::DocumentPair;
use std::ops::Range;

use forge_syntax::source::{Representation, SourceVersion};

use crate::raw::{RawDiff, RawHunk};

/// A shared comparison from an immutable snapshot to the current file.
pub struct LineMapping {
    comparison: Option<RawDiff>,
}

impl LineMapping {
    /// Compare the two versions once for all selections saved against this snapshot.
    pub fn new(original: &str, current: &str) -> Self {
        let comparison = normalized_source(original)
            .zip(normalized_source(current))
            .map(|(old, new)| DocumentPair::Both(old, new).exact());
        Self { comparison }
    }

    /// Translate a one-based inclusive selection. A deleted selection follows
    /// the next surviving line, or the previous line at the end of the file.
    /// Invalid ranges, binary input and empty files have no destination.
    ///
    /// ```
    /// use forge_diff::line_mapping::LineMapping;
    ///
    /// let original = "a\nb\nc\nd\n";
    /// let map = LineMapping::new(original, "a\nabove\nb\nbelow\nd\n");
    /// assert_eq!(map.translate([2, 2]), Some([3, 3]));
    /// assert_eq!(map.translate([4, 4]), Some([5, 5]));
    /// ```
    pub fn translate(&self, [first, last]: [u64; 2]) -> Option<[u64; 2]> {
        let diff = self.comparison.as_ref()?;
        let selected = usize::try_from(first.checked_sub(1)?).ok()?..usize::try_from(last).ok()?;
        if selected.is_empty() || selected.end > diff.source().old().newline().line_count {
            return None;
        }
        let mapped = map_lines(diff, selected);
        let start = mapped
            .start
            .min(diff.source().new_side().newline().line_count - 1);
        Some([
            u64::try_from(start + 1).ok()?,
            u64::try_from(mapped.end.max(start + 1)).ok()?,
        ])
    }
}

fn normalized_source(text: &str) -> Option<SourceVersion> {
    if text.is_empty() {
        return None;
    }
    // A checkout can change every line ending. Compare the displayed lines
    // so this cannot collapse independent anchors into a whole-file replacement.
    let mut normalized = text.replace("\r\n", "\n");
    if !normalized.ends_with('\n') {
        normalized.push('\n');
    }
    SourceVersion::new(normalized.into_bytes(), Representation::DisplayOnly).ok()
}

fn map_lines(diff: &RawDiff, selected: Range<usize>) -> Range<usize> {
    let hunks = diff.hunks();
    let first = hunks.partition_point(|h| h.old_lines.end <= selected.start);
    if let Some(hunk) = hunks.get(first)
        && hunk.old_lines.start <= selected.start
        && selected.end <= hunk.old_lines.end
    {
        return unique_move(diff, hunk, selected).unwrap_or_else(|| hunk.new_lines.clone());
    }
    let last = hunks.partition_point(|h| h.old_lines.end < selected.end);
    destination(hunks, first, selected.start).start..destination(hunks, last, selected.end - 1).end
}

fn destination(hunks: &[RawHunk], index: usize, line: usize) -> Range<usize> {
    let (preceding, following) = hunks.split_at(index);
    if let Some(hunk) = following.first()
        && hunk.old_lines.contains(&line)
    {
        return hunk.new_lines.clone();
    }
    let row = preceding.last().map_or(line, |hunk| {
        hunk.new_lines.end + (line - hunk.old_lines.end)
    });
    row..row + 1
}

fn unique_move(diff: &RawDiff, hunk: &RawHunk, selected: Range<usize>) -> Option<Range<usize>> {
    let old = diff.source().old().text();
    let mut pattern = String::from("\n");
    pattern.extend(
        old[hunk.old_bytes.clone()]
            .split_inclusive('\n')
            .skip(selected.start - hunk.old_lines.start)
            .take(selected.len()),
    );
    if pattern.trim().is_empty() || unique_start(old, &pattern)? != selected.start {
        return None;
    }
    let start = unique_start(diff.source().new_side().text(), &pattern)?;
    Some(start..start + selected.len())
}

fn unique_start(text: &str, pattern: &str) -> Option<usize> {
    // The leading newline enforces a line boundary except at byte zero.
    // Compare both search directions to catch overlapping repeated selections.
    let first = text.find(pattern);
    if text.starts_with(&pattern[1..]) {
        return first.is_none().then_some(0);
    }
    let offset = first?;
    if text.rfind(pattern)? != offset {
        return None;
    }
    Some(memchr::memchr_iter(b'\n', &text.as_bytes()[..=offset]).count())
}

#[cfg(test)]
mod tests {
    use super::*;

    // A replacement and an empty deletion at its start can both yield the
    // same public line. Only the former should extend a larger selection.
    #[test]
    fn replacements_include_new_text_but_exclude_neighboring_insertions() {
        let original = "a\nb\nc\nd\ne\n";
        let mapping = LineMapping::new(
            original,
            "a\r\nabove\r\nb\r\nbelow\r\nc\r\nfirst\r\nsecond\r\ne",
        );
        let diff = mapping.comparison.as_ref().unwrap();
        assert_eq!(map_lines(diff, 1..2), 2..3);
        assert_eq!(map_lines(diff, 3..4), 5..7);
        assert_eq!(mapping.translate([2, 2]), Some([3, 3]));
        assert_eq!(mapping.translate([2, 4]), Some([3, 7]));
        let reverted = LineMapping::new(original, original);
        assert_eq!(reverted.translate([2, 4]), Some([2, 4]));
    }

    // Public coordinates clamp an empty range to a neighboring line, hiding
    // whether the matcher consumed a survivor or preserved the deletion boundary.
    #[test]
    fn deleted_edges_stop_before_the_next_survivor() {
        let mapping = LineMapping::new("a\nb\nc\nd\ne\nf\n", "new\na\nc\ne\n");
        let diff = mapping.comparison.as_ref().unwrap();
        assert_eq!(map_lines(diff, 1..2), 2..2);
        assert_eq!(map_lines(diff, 1..4), 2..3);
        assert_eq!(map_lines(diff, 5..6), 4..4);
        assert_eq!(mapping.translate([2, 2]), Some([3, 3]));
        assert_eq!(mapping.translate([2, 4]), Some([3, 3]));
        assert_eq!(mapping.translate([6, 6]), Some([4, 4]));
    }

    // A moved selection can land on the fallback line. Verify that the
    // underlying match is unique even when the displayed position is identical.
    #[test]
    fn moved_selection_requires_unique_complete_lines_in_both_sources() {
        let mapping = LineMapping::new("x\ny\na\nb\nc\nd\n", "a\nb\nc\nd\nx\ny\n");
        let diff = mapping.comparison.as_ref().unwrap();
        assert_eq!(map_lines(diff, 0..2), 4..6);
        assert_eq!(mapping.translate([1, 2]), Some([5, 6]));
        assert_eq!(unique_start("a\na\na\n", "\na\na\n"), None);
        assert_eq!(unique_start("ba\na\n", "\na\n"), Some(1));
        let repeated = LineMapping::new("x\na\nb\nc\nx\n", "a\nb\nc\nx\n");
        assert_eq!(map_lines(repeated.comparison.as_ref().unwrap(), 0..1), 0..0);
        assert_eq!(repeated.translate([1, 1]), Some([1, 1]));
    }
}
