//! Intermediate edits need not have a unique structural interpretation.
use super::{Comparison, PAIR, compare, engine, frame, one_row, rows};
use forge_diff::test_support::{assert_inverse, fixture};
use std::collections::BTreeSet;

#[derive(Clone, Copy, Debug)]
enum Edit {
    Remove,
    Duplicate,
    Truncate,
    CutExpression,
    OpenString,
    RemoveHeader,
}

macro_rules! mutations {
    ($($name:ident => $path:literal),+ $(,)?) => {$(
        mod $name {
            use super::*;

            #[tokio::test]
            async fn missing_punctuation() { exercise($path, Edit::Remove).await; }
            #[tokio::test]
            async fn repeated_punctuation() { exercise($path, Edit::Duplicate).await; }
            #[tokio::test]
            async fn unfinished_input() { exercise($path, Edit::Truncate).await; }
            #[tokio::test]
            async fn incomplete_expressions() { exercise($path, Edit::CutExpression).await; }
            #[tokio::test]
            async fn unfinished_strings() { exercise($path, Edit::OpenString).await; }
            #[tokio::test]
            async fn missing_headers() { exercise($path, Edit::RemoveHeader).await; }
        }
    )+};
}

mutations! {
    iterator => "rust/iterator_move",
    macro_rules => "rust/macro_separator",
    borrow => "rust/borrowed_title",
    shorthand => "rust/shorthand_binding",
    formatting => "rust/message_locale",
    builder => "rust/builder_state",
    generic => "typescript/generic_page",
    predicate => "typescript/predicate_alias",
    alias => "typescript/public_alias",
    unicode => "typescript/unicode_reflow",
    capture => "typescript/shadowed_rename",
    extraction => "typescript/split_handoff",
}

async fn exercise(path: &str, edit: Edit) {
    let input = fixture(path);
    let services = engine(Default::default());
    let source = &input.after;
    let mut seen = BTreeSet::new();
    for (at, character) in source.char_indices() {
        if !character.is_ascii_punctuation() {
            continue;
        }
        let end = at + character.len_utf8();
        let mut changed = source.clone();
        match edit {
            Edit::Remove => changed.replace_range(at..end, ""),
            Edit::Duplicate => changed.insert(at, character),
            Edit::Truncate => changed.truncate(at),
            Edit::CutExpression if "([=,:".contains(character) => {
                let tail = &source[end..];
                let stop = tail.find(['\n', ')', ']', ';', ',']).unwrap_or(tail.len());
                changed.replace_range(end..end + stop, "");
            }
            Edit::OpenString if "(=,:".contains(character) => changed.insert(end, '"'),
            Edit::RemoveHeader if character == '{' => {
                let start = source[..at].rfind('\n').map_or(0, |i| i + 1);
                changed.replace_range(start..end, "");
            }
            _ => continue,
        }
        if changed == *source || !seen.insert(changed.clone()) {
            continue;
        }
        eprintln!("{path} {edit:?} at byte {at}");
        let comparison = compare(&services, source, &changed, input.language).await;
        assert_inverse(&comparison.diff, source, &changed);
        assert_visible_edits(&comparison, source, &changed);
        let mut combined = comparison.combined();
        let rendered = frame(&mut combined, one_row());
        assert!(!rows(&rendered, 0).is_empty());
    }
    assert!(!seen.is_empty(), "{path} never exercised {edit:?}");
}

// Read the uncombined view so both snapshots must survive even on fallback.
pub(super) fn assert_visible_edits(comparison: &Comparison, before: &str, after: &str) {
    let displayed = rows(&frame(&mut comparison.view(), Default::default()), 0);
    let old: Vec<_> = before.lines().collect();
    let new: Vec<_> = after.lines().collect();
    for hunk in comparison.diff.document(PAIR).unwrap().hunks() {
        for line in hunk.old_lines.clone() {
            assert!(
                displayed
                    .iter()
                    .any(|row| row.old == Some(line + 1) && row.text == old[line]),
                "lost old line {} {:?}",
                line + 1,
                old[line]
            );
        }
        for line in hunk.new_lines.clone() {
            assert!(
                displayed
                    .iter()
                    .any(|row| row.new == Some(line + 1) && row.text == new[line]),
                "lost new line {} {:?}",
                line + 1,
                new[line]
            );
        }
    }
}
