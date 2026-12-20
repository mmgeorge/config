use forge_diff::test_support::{fixture, standalone};
use forge_diff::source::PairId;
use forge_diff::comparison::Relationship;

#[tokio::test]
async fn pipeline_wrap() {
    let input = fixture("nushell/pipeline_wrap");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let [wrap] = diff.document(PairId(0)).unwrap().hunks() else { panic!("one pipeline reflow") };
    assert_eq!(wrap.old_lines, 1..2);
    assert_eq!(wrap.new_lines, 1..5);
    let old = &input.before[wrap.old_bytes.clone()];
    let new = &input.after[wrap.new_bytes.clone()];
    assert_eq!(old, "    $rows | group-by code | transpose code samples | each {|group| $group.samples | length }\n");
    assert!(old.split_whitespace().eq(new.split_whitespace()));
    assert!(!diff.relationships().iter().any(|link| matches!(link, Relationship::Move(..))));
}
