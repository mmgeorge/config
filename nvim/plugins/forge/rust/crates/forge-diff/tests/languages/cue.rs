use forge_diff::test_support::{fixture, renames, standalone};
use forge_diff::source::PairId;

#[tokio::test]
async fn shadow_rate() {
    let input = fixture("cue/shadow_rate");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let [outer, nested] = diff.document(PairId(0)).unwrap().hunks() else { panic!("delay changes scope") };
    assert_eq!(outer.old_lines, 1..2);
    assert!(outer.new_lines.is_empty());
    assert_eq!(nested.new_lines, 3..4);
    assert!(nested.old_lines.is_empty());
    assert_eq!(&input.before[outer.old_bytes.clone()], "delay: rate * 2\n");
    assert_eq!(&input.after[nested.new_bytes.clone()], "    delay: rate * 2\n");
    assert!(renames(&diff).is_empty());
}
