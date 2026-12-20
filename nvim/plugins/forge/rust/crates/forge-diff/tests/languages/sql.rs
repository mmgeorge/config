use forge_diff::test_support::{fixture, standalone};
use forge_diff::source::PairId;
use forge_diff::comparison::Span;

#[tokio::test]
async fn partition_key() {
    let input = fixture("sql/partition_key");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let [window] = diff.document(PairId(0)).unwrap().hunks() else { panic!("one window edit") };
    assert_eq!(window.old_lines, 5..6);
    assert_eq!(window.new_lines, 5..6);
    let [Span::Retained(_, prefix), Span::Added(key), Span::Retained(_, order)] = diff.spans() else {
        panic!("the new partition key should be the only change")
    };
    assert!(input.after[prefix.bytes.clone()].trim_end().ends_with("PARTITION BY"));
    assert_eq!(input.after[key.bytes.clone()].trim(), "station,");
    assert!(input.after[order.bytes.clone()].trim_start().starts_with("day ORDER BY minute"));
}
