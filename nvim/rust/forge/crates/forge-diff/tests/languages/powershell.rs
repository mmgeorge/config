use forge_diff::test_support::{fixture, standalone};
use forge_diff::source::PairId;
use forge_diff::comparison::{Relationship, Span};

#[tokio::test]
async fn shifted_filter() {
    let input = fixture("powershell/shifted_filter");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let [insert] = diff.document(PairId(0)).unwrap().hunks() else { panic!("one new filter") };
    assert_eq!(insert.old_lines, 0..0);
    assert_eq!(insert.new_lines, 0..4);
    let [Span::Added(new), Span::Retained(old, shifted)] = diff.spans() else {
        panic!("the existing filters should shift together")
    };
    assert_eq!(new.bytes.end, input.after.find("filter Select-Offline").unwrap());
    assert_eq!(old.bytes, 0..input.before.len());
    assert_eq!(&input.after[shifted.bytes.clone()], input.before.as_str());
    assert!(!diff.relationships().iter().any(|link| matches!(link, Relationship::Move(..))));
}
