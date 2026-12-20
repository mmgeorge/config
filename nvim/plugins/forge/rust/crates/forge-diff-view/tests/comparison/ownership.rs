//! Check source ownership independently of Git's choice of unchanged lines.
use super::{PAIR, compare, engine, expanded_frame, one_row, rows};
use forge_diff::test_support::fixture;

#[tokio::test]
async fn ledger_day_keeps_its_closer_when_warehouse_activity_is_inserted() {
    let input = fixture("typescript/paged_moves");
    let comparison = compare(
        &engine(Default::default()), &input.before, &input.after, input.language,
    ).await;
    for limits in [one_row(), Default::default()] {
        let displayed = rows(&expanded_frame(&mut comparison.combined(), limits), 0);
        let boundaries: Vec<_> = displayed.iter()
            .filter(|row| row.old == Some(43) || matches!(row.new, Some(50 | 57)))
            .map(|row| (row.old, row.new, row.text.as_str()))
            .collect();
        assert_eq!(boundaries, [(Some(43), Some(50), "}"), (None, Some(57), "}")]);
        let closer = displayed.iter().find(|row| row.new == Some(50)).unwrap();
        assert_eq!(closer.kind, '=');
        assert!(closer.removed.is_empty() && closer.added.is_empty());
    }
}

#[tokio::test]
async fn extracted_quote_expressions_survive_in_their_new_bindings() {
    let input = fixture("typescript/loop_alignment");
    let comparison = compare(
        &engine(Default::default()), &input.before, &input.after, input.language,
    ).await;
    let displayed = rows(&expanded_frame(&mut comparison.combined(), one_row()), 0);
    for (old, bytes, binding, use_site) in [
        (54, 38..67, 56, 59),
        (60, 39..87, 71, 72),
        (64, 38..67, 76, 77),
    ] {
        let expression = &input.before.lines().nth(old - 1).unwrap()[bytes];
        let declaration = displayed.iter().find(|row| row.new == Some(binding)).unwrap();
        let start = declaration.text.find(expression).unwrap();
        assert!(!declaration.added.is_empty(), "missing new binding on {binding}");
        assert!(declaration.added.iter().all(|(at, text)| {
            *at + text.len() <= start || *at >= start + expression.len()
        }), "retained expression highlighted as new on {binding}: {declaration:?}");
        let usage = displayed.iter().find(|row| row.new == Some(use_site)).unwrap();
        assert!(usage.removed.iter().all(|(_, text)| !text.contains(expression)),
            "retained expression struck on {use_site}: {usage:?}");
    }
}

#[tokio::test]
async fn expanded_map_values_follow_their_keys_back_to_distinct_original_columns() {
    let input = fixture("typescript/entry_reorder");
    let comparison = compare(
        &engine(Default::default()), &input.before, &input.after, input.language,
    ).await;
    let handle = comparison.diff.handle(PAIR).unwrap();
    let structural = handle.structural_rows(0, false).unwrap();
    let displayed = rows(&expanded_frame(&mut comparison.combined(), one_row()), 0);
    // Both entries came from line 2. Their reversed byte offsets distinguish the swap.
    for (line, old_column, before, after) in [(3, 42, "9", "8"), (4, 28, "4", "5")] {
        let [removed] = structural[line - 1].inline.as_deref().unwrap() else {
            panic!("expected one former value on line {line}")
        };
        assert_eq!((removed.old_line, removed.old_column), (Some(1), old_column));
        let row = displayed.iter().find(|row| row.new == Some(line)).unwrap();
        assert_eq!(row.text, input.after.lines().nth(line - 1).unwrap());
        assert_eq!(row.removed, [(14, before.to_owned())]);
        assert_eq!(row.added, [(14, after.to_owned())]);
    }
}
