use forge_diff::comparison::Span;
use forge_diff::source::PairId;
use forge_diff::test_support::{fixture, standalone};

#[tokio::test]
async fn argument_label() {
    let input = fixture("swift/argument_label");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let file = diff.document(PairId(0)).unwrap();
    let [function] = file.hunks() else { panic!("the call must remain unchanged") };
    assert_eq!(function.old_lines, 0..2);
    assert_eq!(function.new_lines, 0..2);
    let names: Vec<_> = diff.spans().iter().filter_map(|span| match span {
        Span::Added(new) => Some(&input.after[new.bytes.clone()]),
        _ => None,
    }).collect();
    assert_eq!(names, ["target", "target", "target"]);
}
