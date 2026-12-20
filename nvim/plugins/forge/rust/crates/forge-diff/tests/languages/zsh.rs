use forge_diff::test_support::{fixture, standalone};
use forge_diff::comparison::Span;

#[tokio::test]
async fn empty_columns() {
    let input = fixture("zsh/empty_columns");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let [Span::Retained(_, prefix), Span::Added(flag), Span::Retained(_, suffix)] = diff.spans() else {
        panic!("only the empty-field flag should change")
    };
    assert!(input.after[prefix.bytes.clone()].ends_with("${("));
    assert_eq!(&input.after[flag.bytes.clone()], "@");
    let rest = &input.after[suffix.bytes.clone()];
    assert!(rest.starts_with("s:,:)1}"));
    assert!(rest.contains("\"$fields[4]\""));
}
