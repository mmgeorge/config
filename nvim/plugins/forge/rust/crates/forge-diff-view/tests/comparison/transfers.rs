//! Check that retained code remains visible in compact diffs across edits and page boundaries.

use super::{Row, compare, engine, expanded_frame, one_row, rows};
use forge_diff::test_support::fixture;

/// Collect the complete compact diff with both ordinary and single-row pages.
async fn compact_rows(case: &str) -> Vec<Row> {
    let input = fixture(case);
    let comparison = compare(
        &engine(Default::default()),
        &input.before,
        &input.after,
        input.language,
    )
    .await;
    let actual = rows(&expanded_frame(&mut comparison.combined(), one_row()), 0);
    let ordinary = rows(
        &expanded_frame(&mut comparison.combined(), Default::default()),
        0,
    );
    assert_eq!(actual, ordinary, "{case} changed across page sizes");
    let revised: Vec<_> = input.after.lines().collect();
    for row in &actual {
        if let Some(line) = row.new {
            assert_eq!(row.text, revised[line - 1], "{case} line {line}");
        }
    }
    actual
}

/// Require both source lines on one row and reject a second copy of either side.
fn paired(rows: &[Row], old: usize, new: usize) -> &Row {
    let mut found = rows
        .iter()
        .filter(|row| row.old == Some(old) || row.new == Some(new));
    let row = found
        .next()
        .unwrap_or_else(|| panic!("missing {old} → {new}"));
    assert_eq!((row.old, row.new), (Some(old), Some(new)), "{row:?}");
    assert!(found.next().is_none(), "duplicate {old} → {new}");
    row
}

#[tokio::test]
async fn ambiguous_helpers() {
    let rows = compact_rows("rust/ambiguous_helpers").await;
    let result = paired(&rows, 3, 2);
    assert_eq!(result.removed, [(4, "rounded".into())]);
    assert_eq!(result.added, [(4, "cents".into())]);
    let assignment = rows.iter().find(|row| row.old == Some(2)).unwrap();
    assert_eq!(assignment.new, None);
    for line in [6, 10] {
        let calculation = rows.iter().find(|row| row.new == Some(line)).unwrap();
        assert_eq!((calculation.old, calculation.kind), (None, '+'));
    }
}

#[tokio::test]
async fn iterator_move() {
    let rows = compact_rows("rust/iterator_move").await;
    for (old, new) in [(11, 21), (13, 23), (14, 24), (16, 26), (18, 11), (23, 16)] {
        let retained = paired(&rows, old, new);
        assert!(
            retained.removed.is_empty() && retained.added.is_empty(),
            "{retained:?}"
        );
    }
    let signature = paired(&rows, 12, 22);
    assert_eq!(signature.removed, [(7, "visible".into())]);
    assert_eq!(
        signature.added,
        [(7, "upcoming".into()), (31, ", limit: usize".into())]
    );
    let limit = paired(&rows, 15, 25);
    assert_eq!(limit.removed, [(18, "4".into())]);
    assert_eq!(limit.added, [(18, "limit".into())]);
    for line in [30, 34] {
        let caller = paired(&rows, line, line);
        assert_eq!(caller.removed, [(10, "visible".into())]);
        assert_eq!(caller.added, [(10, "upcoming".into()), (22, ", 4".into())]);
    }
}

#[tokio::test]
async fn pipeline_wrap() {
    let rows = compact_rows("nushell/pipeline_wrap").await;
    paired(&rows, 1, 1);
    paired(&rows, 3, 6);
    let pipeline: Vec<_> = rows
        .iter()
        .filter(|row| row.old == Some(2) || row.new.is_some_and(|line| (2..=5).contains(&line)))
        .collect();
    let lines: Vec<_> = pipeline.iter().map(|row| row.new).collect();
    assert_eq!(lines, [Some(2), Some(3), Some(4), Some(5)]);
    assert!(pipeline.iter().any(|row| row.old == Some(2)));
    for row in pipeline {
        assert!(!matches!(row.kind, '+' | '-'), "{row:?}");
        for (_, fragment) in row.removed.iter().chain(&row.added) {
            assert!(fragment.trim().is_empty(), "{row:?}");
        }
    }
}

#[tokio::test]
async fn badge() {
    let rows = compact_rows("tsx/badge").await;
    let header = rows.iter().find(|row| row.new == Some(4)).unwrap();
    assert_eq!(header.old, Some(4));
    assert!(header.added.iter().any(|(_, text)| text.contains("Badge")));
    assert!(
        header
            .added
            .iter()
            .all(|(start, text)| *start >= 27 && start + text.len() <= 52)
    );
    for row in &rows {
        for (_, text) in &row.removed {
            assert!(
                text.chars().all(|c| matches!(c, '{' | '}' | ' ')),
                "{row:?}"
            );
        }
    }
    let branch = "online ? <b>Live</b> : <i>Offline</i>";
    let mut occurrences = rows.iter().filter(|row| row.text.contains(branch));
    let body = occurrences.next().unwrap();
    assert_eq!(body.new, Some(8));
    assert!(occurrences.next().is_none(), "duplicate conditional");
    assert_ne!(body.kind, '+', "{body:?}");
    assert!(
        body.added
            .iter()
            .all(|(start, text)| start + text.len() <= 9),
        "{body:?}"
    );
}
