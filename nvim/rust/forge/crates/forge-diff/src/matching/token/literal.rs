//! Narrow an atomic string substitution when a single grapheme changed.
use std::ops::Range;
use unicode_segmentation::UnicodeSegmentation;

pub(crate) fn single_edit(old: &str, new: &str) -> Option<(Range<usize>, Range<usize>)> {
    if old.is_empty() || new.is_empty() || old == new {
        return None;
    }
    // Keep identifiers and numbers readable. Only refine quoted tokens and
    // Unicode words, where a scalar boundary may bisect a combining sequence.
    let quoted = old.starts_with(['"', '\'', '`', '[']) && old.as_bytes()[0] == new.as_bytes()[0];
    if !quoted && old.is_ascii() && new.is_ascii() {
        return None;
    }
    let mut left = old.graphemes(true);
    let mut right = new.graphemes(true);
    let mut start = 0;
    loop {
        match (left.next(), right.next()) {
            (Some(a), Some(b)) if a == b => start += a.len(),
            (a, b) => {
                let end = start + a.map_or(0, str::len);
                let revised = start + b.map_or(0, str::len);
                if old[end..] == new[revised..] {
                    return Some((start..end, start..revised));
                }
                if old[start..] == new[revised..] {
                    return Some((start..start, start..revised));
                }
                if old[end..] == new[start..] {
                    return Some((start..end, start..start));
                }
                return None;
            }
        }
    }
}
