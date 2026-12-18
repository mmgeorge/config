use forge_diff::comparison::Span;
use forge_diff::test_support::{fixture, standalone};

#[tokio::test]
async fn stock_guard() {
    let input = fixture("dart/stock_guard");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let [Span::Retained(_, left), Span::Added(equal), Span::Retained(_, right)] = diff.spans() else {
        panic!("only the inclusive boundary should be inserted")
    };
    assert!(input.after[left.bytes.clone()].ends_with("when have >"));
    assert_eq!(&input.after[equal.bytes.clone()], "=");
    assert!(input.after[right.bytes.clone()].starts_with(" need => true,\n  _ => false,"));
}
