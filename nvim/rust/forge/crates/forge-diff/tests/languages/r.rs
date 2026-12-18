use forge_diff::test_support::{fixture, standalone};
use forge_diff::comparison::Span;

#[tokio::test]
async fn quadratic_term() {
    let input = fixture("r/quadratic_term");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let [Span::Retained(_, linear), Span::Added(term), Span::Retained(_, data)] = diff.spans() else {
        panic!("expected an additional term without rewriting the linear fit")
    };
    assert!(input.after[linear.bytes.clone()].ends_with("height ~ minutes"));
    assert_eq!(&input.after[term.bytes.clone()], " + I(minutes^2)");
    assert!(input.after[data.bytes.clone()].starts_with(", data = readings)"));
}
