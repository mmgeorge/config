use forge_diff::test_support::{counterparts, fixture, standalone};
use forge_syntax::source::SourceSide;
use forge_diff::source::{DocumentId, PairId};
use forge_diff::comparison::{Location, Relationship};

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
    let original = Location { side: SourceSide::Old, document: DocumentId(0), bytes: removed.old_bytes.clone() };
    assert!(counterparts(&diff, &original).is_empty());
}
