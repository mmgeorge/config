use forge_diff::test_support::{Rename, fixture, renames, standalone};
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

    assert!(diff.relationships().is_empty(), "{:?}", diff.relationships());
    let renames = renames(&diff);
    let [Rename { from: old, to: new, uses }] = renames.as_slice() else {
        panic!("expected one rename of the append_station nameref")
    };
    let [(old_use, new_use)] = uses.as_slice() else {
        panic!("expected exactly one use of the append_station nameref")
    };
    let declaration = input.before.find("local -n output").unwrap() + "local -n ".len();
    let reference = input.before.find("output+=").unwrap();
    let renamed = input.after.find("local -n roster").unwrap() + "local -n ".len();
    let updated = input.after.find("roster+=").unwrap();
    assert_eq!(old.bytes, declaration..declaration + "output".len());
    assert_eq!(new.bytes, renamed..renamed + "roster".len());
    assert_eq!(old_use.bytes, reference..reference + "output".len());
    assert_eq!(new_use.bytes, updated..updated + "roster".len());
}
