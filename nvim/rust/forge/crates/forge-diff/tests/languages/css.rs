use forge_diff::test_support::{fixture, standalone};
use forge_diff::source::PairId;

#[tokio::test]
async fn fallback_order() {
    let input = fixture("css/fallback_order");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let [first, second] = diff.document(PairId(0)).unwrap().hunks() else { panic!("one reorder") };
    let (removed, added) = if first.old_lines.is_empty() { (second, first) } else { (first, second) };
    assert!(removed.new_lines.is_empty() && added.old_lines.is_empty());
    let color = &input.before[removed.old_bytes.clone()];
    assert_eq!(color, &input.after[added.new_bytes.clone()]);
    assert!(matches!(color, "  color: firebrick;\n" | "  color: oklch(52% 0.2 30);\n"));
    assert!(matches!((removed.old_lines.start, added.new_lines.start), (1, 2) | (2, 1)));
}
