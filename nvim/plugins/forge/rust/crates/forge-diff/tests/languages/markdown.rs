use forge_diff::test_support::{fixture, standalone};
use forge_diff::source::PairId;
use forge_diff::comparison::Span;

#[tokio::test]
async fn fenced_heading() {
    let input = fixture("markdown/fenced_heading");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let [heading] = diff.document(PairId(0)).unwrap().hunks() else { panic!("one fenced heading") };
    assert_eq!(heading.old_lines, 3..4);
    assert_eq!(heading.new_lines, 3..4);
    assert_eq!(&input.before[heading.old_bytes.clone()], "## Report\n");
    assert_eq!(&input.after[heading.new_bytes.clone()], "## Forecast\n");
    let Some(Span::Retained(old, new)) = diff.spans().first() else {
        panic!("the document heading and opening fence should remain unchanged")
    };
    assert_eq!(old.bytes, 0..input.before.rfind("Report").unwrap());
    assert_eq!(new.bytes, 0..input.after.find("Forecast").unwrap());
}
