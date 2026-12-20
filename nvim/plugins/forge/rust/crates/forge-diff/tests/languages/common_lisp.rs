use forge_diff::test_support::{fixture, standalone};
use forge_diff::source::PairId;

#[tokio::test]
async fn specializers() {
    let input = fixture("common_lisp/specializers");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let [first, second] = diff.document(PairId(0)).unwrap().hunks() else { panic!("one swap") };
    let (removed, added) = if first.old_lines.is_empty() { (second, first) } else { (first, second) };
    assert!(removed.new_lines.is_empty() && added.old_lines.is_empty());
    let method = input.before[removed.old_bytes.clone()].trim();
    assert_eq!(method, input.after[added.new_bytes.clone()].trim());
    assert!(matches!(method,
        "(defmethod fee ((member (eql :student)))\n  2)" |
        "(defmethod fee ((member (eql :guest)))\n  5)"
    ));
    assert_ne!(removed.old_lines.start, added.new_lines.start);
}
