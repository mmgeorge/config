use forge_diff::comparison::Span;
use forge_diff::test_support::{fixture, standalone};

#[tokio::test]
async fn mask_binding() {
    let input = fixture("glsl/mask_binding");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let [Span::Retained(_, prefix), Span::Removed(old, _), Span::Added(new), Span::Retained(_, suffix)] =
        diff.spans()
    else { panic!("only the mask binding should change") };
    assert!(input.after[prefix.bytes.clone()].ends_with("mapColor;\nlayout(binding = "));
    assert_eq!(&input.before[old.bytes.clone()], "1");
    assert_eq!(&input.after[new.bytes.clone()], "3");
    assert!(input.after[suffix.bytes.clone()].starts_with(") uniform sampler2D mask;"));
}
