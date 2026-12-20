use forge_diff::comparison::Span;
use forge_diff::test_support::{fixture, standalone};

#[tokio::test]
async fn register_space() {
    let input = fixture("hlsl/register_space");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let [Span::Retained(_, prefix), Span::Removed(old, _), Span::Added(new), Span::Retained(_, _)] =
        diff.spans()
    else { panic!("the texture slot must stay fixed") };
    assert!(input.after[prefix.bytes.clone()].ends_with("register(t3, "));
    assert_eq!(&input.before[old.bytes.clone()], "space1");
    assert_eq!(&input.after[new.bytes.clone()], "space2");
}
