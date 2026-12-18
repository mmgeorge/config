use forge_diff::test_support::{fixture, standalone};
use forge_diff::source::PairId;
use forge_diff::comparison::Relationship;

#[tokio::test]
async fn duplicate_rows() {
    let input = fixture("html/duplicate_rows");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let [removed] = diff.document(PairId(0)).unwrap().hunks() else { panic!("one duplicate removed") };
    assert!(removed.new_bytes.is_empty());
    assert_eq!(removed.old_lines.len(), 1);
    assert!(matches!(removed.old_lines.start, 10 | 11));
    assert_eq!(&input.before[removed.old_bytes.clone()], "    <tr><td>Bay</td><td>Offline</td></tr>\n");
    assert!(!diff.relationships().iter().any(|link| matches!(link, Relationship::Move(..))));
    assert!(!diff.matches().iter().any(|pair| {
        let original = &diff.locations()[pair.before.start];
        removed.old_bytes.contains(&original.bytes.start)
    }));
}
