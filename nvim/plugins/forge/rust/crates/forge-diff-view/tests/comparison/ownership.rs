//! Check source ownership independently of Git's choice of unchanged lines.
use super::{PAIR, compare, engine, expanded_frame, one_row, rows};
use forge_diff::test_support::fixture;

#[tokio::test]
async fn expanded_map_values_follow_their_keys_back_to_distinct_original_columns() {
    let input = fixture("typescript/entry_reorder");
    let comparison = compare(
        &engine(Default::default()),
        &input.before,
        &input.after,
        input.language,
    )
    .await;
    let handle = comparison.diff.handle(PAIR).unwrap();
    let structural = handle.structural_rows(0, false).unwrap();
    let displayed = rows(&expanded_frame(&mut comparison.combined(), one_row()), 0);
    // Both entries came from line 2. Their reversed byte offsets distinguish the swap.
    for (line, old_column, before, after) in [(3, 42, "9", "8"), (4, 28, "4", "5")] {
        let [removed] = structural[line - 1].inline.as_deref().unwrap() else {
            panic!("expected one former value on line {line}")
        };
        assert_eq!(
            (removed.old_line, removed.old_column),
            (Some(1), old_column)
        );
        let row = displayed.iter().find(|row| row.new == Some(line)).unwrap();
        assert_eq!(row.text, input.after.lines().nth(line - 1).unwrap());
        assert_eq!(row.removed, [(14, before.to_owned())]);
        assert_eq!(row.added, [(14, after.to_owned())]);
    }
}
