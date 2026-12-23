//! Check the authored line map and exact virtual text against both snapshots.
//! Every unlisted row must survive in order, including unchanged duplicate keys.
use super::{PAIR, Row, compare, engine, expanded_frame, frame, one_row, rows};
use forge_diff::comparison::Diff;
use forge_diff::test_support::{ComparisonFixture, assert_inverse, fixture};
use std::collections::BTreeSet;

/// Lines are one-based. Inline anchors are zero-based UTF-8 byte offsets
/// in the revised row, including strikes rendered as virtual text.
#[derive(Clone, Copy, Debug)]
pub(super) enum Line {
    Keep(usize, usize),
    Insert(usize),
    Delete(usize),
    LoseDuplicate(usize),
    Change(usize, usize, &'static [Edit]),
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub(super) enum Edit {
    Strike(usize, &'static str),
    Highlight(usize, &'static str),
}

pub(super) async fn review(path: &str, rules: &[Line]) {
    let services = engine(Default::default());
    let input = fixture(path);
    let comparison = compare(&services, &input.before, &input.after, input.language).await;
    assert_inverse(&comparison.diff, &input.before, &input.after);
    if rules
        .iter()
        .any(|line| matches!(line, Line::LoseDuplicate(_)))
    {
        check_ambiguous_loss(path, &comparison.diff);
    }
    for limits in [one_row(), Default::default()] {
        let view = comparison.combined();
        let mut full = view
            .reconfigure(forge_diff_view::view::DiffViewOptions {
                compact_context: false,
                ..view.options()
            })
            .unwrap();
        let combined = expanded_frame(&mut full, limits);
        let actual = rows(&combined, 0);
        if let Err(reason) = verify(&input, rules, &actual, &comparison.diff) {
            let display = actual
                .iter()
                .filter(|row| row.kind != '=' || row.old != row.new)
                .map(Row::markup)
                .collect::<Vec<_>>()
                .join(" / ");
            panic!("{path}: {reason} | {display}");
        }
        for row in actual.iter().filter(|row| row.kind == '~') {
            let old = row.old.unwrap();
            let new = row.new.unwrap();
            full.toggle_replacement(new - 1).unwrap();
            let split = rows(&frame(&mut full, limits), 0);
            let original = input.before.lines().nth(old - 1).unwrap();
            assert!(
                split
                    .iter()
                    .any(|r| r.old == Some(old) && r.new.is_none() && r.text == original),
                "{path} old {old}"
            );
            assert!(
                split
                    .iter()
                    .any(|r| r.new == Some(new) && r.old.is_none() && r.text == row.text),
                "{path} new {new}"
            );
            full.toggle_replacement(new - 1).unwrap();
            assert_eq!(
                frame(&mut full, limits),
                combined,
                "{path} after recombination"
            );
        }
    }
}

/// A patch must choose a physical deletion, but there is no unique origin
/// for an identical survivor. Prevent a move claim on either copy.
fn check_ambiguous_loss(path: &str, diff: &Diff) {
    let [edit] = diff.document(PAIR).unwrap().hunks() else {
        panic!("{path}: expected a single duplicate deletion");
    };
    assert!(
        edit.new_bytes.is_empty() && edit.old_lines.len() == 1,
        "{path}"
    );
    assert!(
        diff.relationships().is_empty(),
        "{path}: {:?}",
        diff.relationships()
    );
    for item in diff.matches() {
        for location in &diff.locations()[item.before.clone()] {
            assert!(
                !edit.old_bytes.contains(&location.bytes.start),
                "{path}: {location:?}"
            );
        }
    }
}

/// A duplicate deletion may select either indistinguishable adjacent copy. The
/// surviving copies still have to occur once each and in source order.
fn verify(
    input: &ComparisonFixture,
    rules: &[Line],
    actual: &[Row],
    diff: &Diff,
) -> Result<(), String> {
    let before: Vec<_> = input.before.lines().collect();
    let after: Vec<_> = input.after.lines().collect();
    let mut old: BTreeSet<_> = (1..=before.len()).collect();
    let mut new: BTreeSet<_> = (1..=after.len()).collect();
    let mut expected = Vec::new();
    for &rule in rules {
        let (left, right, kind) = match rule {
            Line::Insert(line) => (None, Some(line), '+'),
            Line::Delete(line) => (Some(line), None, '-'),
            Line::LoseDuplicate(first) => {
                let same = |line: &usize| before[*line - 1] == before[first - 1];
                let start = (1..first).rev().take_while(same).last().unwrap_or(first);
                let end = (first..=before.len()).take_while(same).last().unwrap();
                if start == end {
                    return Err(format!("no duplicate at {first}"));
                }
                let deleted = actual.iter().find(|row| {
                    row.new.is_none() && row.old.is_some_and(|line| (start..=end).contains(&line))
                });
                (
                    Some(deleted.and_then(|row| row.old).unwrap_or(first)),
                    None,
                    '-',
                )
            }
            Line::Change(a, b, _) => (Some(a), Some(b), '~'),
            Line::Keep(a, b) => (Some(a), Some(b), '='),
        };
        let edits = match rule {
            Line::Change(_, _, edits) => edits,
            _ => &[],
        };
        if left.is_some_and(|n| !old.remove(&n)) || right.is_some_and(|n| !new.remove(&n)) {
            return Err(format!("invalid or repeated coordinate {rule:?}"));
        }
        expected.push((left, right, kind, edits));
    }
    if old.len() != new.len() {
        return Err("incomplete line map".into());
    }
    expected.extend(
        old.into_iter()
            .zip(new)
            .map(|(a, b)| (Some(a), Some(b), '=', &[][..])),
    );
    let revised_lines = actual.iter().filter_map(|row| row.new).collect::<Vec<_>>();
    if revised_lines.windows(2).any(|pair| pair[0] >= pair[1]) {
        return Err(format!("repeated or unordered rows {revised_lines:?}"));
    }
    // A standalone deletion belongs between its surviving neighbors. A
    // simultaneous reorder can invert those neighbors, so check this only
    // when the expected surviving lines form a monotone sequence.
    let mut retained: Vec<_> = expected
        .iter()
        .filter_map(|(a, b, _, _)| a.zip(*b))
        .collect();
    retained.sort_unstable();
    if retained.windows(2).all(|pair| pair[0].1 < pair[1].1)
        && !actual.iter().filter_map(|row| row.old).is_sorted()
    {
        return Err("deletion crossed a surviving row".into());
    }
    let mut visible = 0;
    for (a, b, kind, edits) in expected {
        let original = a.map(|n| before[n - 1]);
        let revised = b.map(|n| after[n - 1]);
        if kind == '=' && original != revised {
            return Err(format!("unequal control {a:?} {b:?}"));
        }
        let Some(row) = actual.iter().find(|row| row.old == a && row.new == b) else {
            // Context can omit unchanged rows. Prove that both coordinates
            // belong to the very same untouched run between raw edits.
            if let ('=', Some(left), Some(right)) = (kind, a, b) {
                let mut ends = (0, 0);
                for hunk in diff.document(PAIR).unwrap().hunks() {
                    if hunk.old_lines.end >= left || hunk.new_lines.end >= right {
                        break;
                    }
                    ends = (hunk.old_lines.end, hunk.new_lines.end);
                }
                if left - ends.0 == right - ends.1
                    && diff.document(PAIR).unwrap().hunks().iter().all(|h| {
                        !h.old_lines.contains(&(left - 1)) && !h.new_lines.contains(&(right - 1))
                    })
                {
                    continue;
                }
            }
            return Err(format!("missing {a:?} {b:?} {kind}"));
        };
        visible += 1;
        if row.kind != kind || row.text != revised.or(original).unwrap() {
            return Err(format!("expected {kind} at {a:?} {b:?}"));
        }
        if kind == '~' {
            let strikes = edits
                .iter()
                .filter_map(|edit| match *edit {
                    Edit::Strike(at, text) => Some((at, text.to_owned())),
                    _ => None,
                })
                .collect::<Vec<_>>();
            let highlights = edits
                .iter()
                .filter_map(|edit| match *edit {
                    Edit::Highlight(at, text) => Some((at, text.to_owned())),
                    _ => None,
                })
                .collect::<Vec<_>>();
            if row.removed != strikes || row.added != highlights {
                return Err(format!("expected {edits:?} at {a:?} {b:?}"));
            }
            let mut restored = row.text.clone();
            let mut parts = row
                .added
                .iter()
                .map(|(at, text)| (*at, text.len(), ""))
                .chain(row.removed.iter().map(|(at, text)| (*at, 0, text.as_str())))
                .collect::<Vec<_>>();
            parts.sort_by_key(|&(at, len, _)| (at, len));
            for (at, len, text) in parts.into_iter().rev() {
                restored.replace_range(at..at + len, text);
            }
            if Some(restored.as_str()) != original {
                return Err(format!("incomplete strike {edits:?}"));
            }
        } else if !row.removed.is_empty() || (kind == '=' && !row.added.is_empty()) {
            return Err(format!("unexpected inline style at {a:?} {b:?}"));
        }
    }
    if actual.len() != visible {
        return Err("unexpected source rows".into());
    }
    Ok(())
}
