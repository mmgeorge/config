use forge_diff::source::PairId;
use forge_diff::test_support::{fixture, standalone};

#[tokio::test]
async fn output_order() {
    let input = fixture("wgsl/output_order");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let file = diff.document(PairId(0)).unwrap();
    let [insert, delete] = file.hunks() else { panic!("expected one reordered field") };
    assert!(insert.old_bytes.is_empty());
    assert!(delete.new_bytes.is_empty());
    assert_eq!(insert.new_lines, 1..2);
    assert_eq!(delete.old_lines, 3..4);
    let field = "    @location(2) confidence: f32,\n";
    assert_eq!(&input.after[insert.new_bytes.clone()], field);
    assert_eq!(&input.before[delete.old_bytes.clone()], field);
}
