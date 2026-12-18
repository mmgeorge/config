//! Structural reflow of keyed collection entries.
use super::{Change, IntralinePolicy, LineComparison, StructuralRow, compare_fragments};

/// A compact list of unique string-keyed pairs expanded to one pair per row.
/// Require the same container and account for every original key before folding.
pub(super) fn expanded_entries(source: &forge_syntax::source::SourceVersion, original: &str, new: &[&str], hunk: &crate::RawHunk) -> Option<Vec<LineComparison>> {
    use std::collections::{HashMap, HashSet};
    let [first, entries @ .., last] = new else { return None };
    let prefix = first.trim_end();
    let suffix = last.trim_start();
    if !prefix.ends_with('[') || !suffix.starts_with(']') || entries.is_empty() {
        return None;
    }
    fn key(entry: &str) -> Option<&str> {
        let (name, value) = entry.strip_prefix("[\"")?.split_once("\",")?;
        (!name.contains(['"', '\\']) && !value.strip_suffix(']')?.contains(['[', ']'])).then_some(name)
    }
    let body = original.strip_prefix(prefix)?.strip_suffix(suffix)?;
    let mut originals = HashMap::new();
    let end_column = prefix.len() + body.trim_end().len();
    let mut rest = body.trim();
    while !rest.is_empty() {
        let end = rest.find(']')? + 1;
        let entry = &rest[..end];
        if originals.insert(key(entry)?, (end_column - rest.len(), entry)).is_some() {
            return None;
        }
        rest = rest[end..].trim_start();
        if !rest.is_empty() {
            rest = rest.strip_prefix(',')?.trim_start();
        }
    }
    let mut seen = HashSet::new();
    let mut remaining = IntralinePolicy::default().output_spans;
    let mut rows = vec![LineComparison::default(); new.len() + 1];
    rows[0].inline = Some(Vec::new());
    rows[1].counterpart = Some(hunk.old_lines.start);
    for (i, line) in new.iter().enumerate() {
        let mut change = Change::Preserved;
        let row = &mut rows[i + 1];
        if i > 0 && i + 1 < new.len() {
            let entry = line.trim().trim_end_matches(',');
            let name = key(entry)?;
            if !seen.insert(name) { return None; }
            if let Some((column, old)) = originals.remove(name) {
                *row = compare_fragments(source, (old, column), (entry, line.len() - line.trim_start().len()),
                    hunk.old_lines.start, hunk.new_lines.start + i, &mut remaining)?;
                row.counterpart = None;
                change = row.structural.take()?.change;
            } else {
                row.whole_line_change = true;
                change = Change::Added;
            }
        }
        row.inline.get_or_insert_with(Vec::new);
        row.structural = Some(StructuralRow {
            old: hunk.old_lines.clone(), new: hunk.new_lines.clone(), change,
        });
    }
    originals.is_empty().then_some(rows)
}
