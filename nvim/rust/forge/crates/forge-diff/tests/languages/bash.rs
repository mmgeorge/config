use forge_diff::test_support::{fixture, standalone};
use forge_diff::source::PairId;
use forge_diff::comparison::Span;

#[tokio::test]
async fn nameref() {
    let input = fixture("bash/nameref");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let [edit] = diff.document(PairId(0)).unwrap().hunks() else { panic!("one local rename") };
    assert_eq!(edit.old_lines, 3..5);
    assert_eq!(edit.new_lines, 3..5);
    assert_eq!(&input.before[edit.old_bytes.clone()], "  local -n output=$1\n  output+=(\"$2\")\n");
    assert_eq!(&input.after[edit.new_bytes.clone()], "  local -n roster=$1\n  roster+=(\"$2\")\n");

    let caller = input.after.find("declare -a stations").unwrap();
    assert!(diff.spans().iter().any(|span| matches!(span, Span::Retained(_, new)
        if new.bytes.contains(&caller) && new.bytes.end == input.after.len())));
}
