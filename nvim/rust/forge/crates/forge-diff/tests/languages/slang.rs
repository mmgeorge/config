use forge_diff::comparison::Span;
use forge_diff::test_support::{fixture, standalone};

#[tokio::test]
async fn associated_type() {
    let input = fixture("slang/associated_type");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let edits: Vec<_> = diff.spans().iter().filter_map(|span| match span {
        Span::Removed(old, _) => Some(&input.before[old.bytes.clone()]),
        Span::Added(new) => Some(&input.after[new.bytes.clone()]),
        _ => None,
    }).collect();
    // Associated type, return type, concrete alias and qualified generic use.
    assert_eq!(edits, ["Output", "Result", "Output", "Result", "Output", "Result", "Output", "Result"]);
}
