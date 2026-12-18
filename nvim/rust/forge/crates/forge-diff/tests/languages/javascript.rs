use forge_diff::{
    comparison::{Relationship, Span},
    source::PairId,
    test_support::{fixture, standalone},
};

#[tokio::test]
async fn shadowed_callback() {
    let input = fixture("javascript/shadowed_callback");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let edits = diff.document(PairId(0)).unwrap().hunks();
    let [parameter, capture] = edits else { panic!("the shadowing callback must stay unchanged") };
    assert_eq!(parameter.old_lines, 0..1);
    assert_eq!(capture.old_lines, 2..3);
    let removed: Vec<_> = diff.spans().iter().filter_map(|span| match span {
        Span::Removed(old, _) => Some(old.bytes.start),
        _ => None,
    }).collect();
    assert_eq!(removed, [input.before.find("prefix").unwrap(), input.before.rfind("prefix").unwrap()]);
    let added: Vec<_> = diff.spans().iter().filter_map(|span| match span {
        Span::Added(new) => Some(&input.after[new.bytes.clone()]),
        _ => None,
    }).collect();
    assert_eq!(added, ["depot", "depot"]);
}

#[tokio::test]
async fn captured_scope() {
    let input = fixture("javascript/captured_scope");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let [remove, insert] = diff.document(PairId(0)).unwrap().hunks() else {
        panic!("the old capture and its new scope must remain separately addressable");
    };
    let callback = "const charge = parcel => parcel.weight * rate\n";
    assert_eq!(&input.before[remove.old_bytes.clone()], callback);
    assert!(remove.new_bytes.is_empty());
    assert_eq!(&input.after[insert.new_bytes.clone()], format!("  {callback}"));
    assert!(insert.old_bytes.is_empty());
    assert_eq!(insert.new_lines, 3..4);
    assert!(!diff.relationships().iter().any(|link| matches!(link, Relationship::Rename(..))));
}
