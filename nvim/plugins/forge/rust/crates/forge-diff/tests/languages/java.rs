use forge_diff::source::PairId;
use forge_diff::test_support::{fixture, standalone};

#[tokio::test]
async fn override_move() {
    let input = fixture("java/override_move");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let file = diff.document(PairId(0)).unwrap();
    let [first, second] = file.hunks() else { panic!("expected a single block swap") };
    let (removed, added) = if first.old_bytes.is_empty() {
        (second, first)
    } else {
        (first, second)
    };
    assert!(removed.new_bytes.is_empty() && added.old_bytes.is_empty());
    assert_eq!(
        input.before[removed.old_bytes.clone()].trim(),
        input.after[added.new_bytes.clone()].trim()
    );

    // Either block can anchor the swap. Neither boundary may bisect the documented method.
    for (side, method) in [(&removed.old_lines, 4..9), (&added.new_lines, 1..6)] {
        assert!(side.end <= method.start || method.end <= side.start
            || (side.start <= method.start && method.end <= side.end));
    }
}
