use forge_diff::{
    comparison::Span,
    source::PairId,
    test_support::{Rename, fixture, renames, standalone},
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
    let declaration = input.before.find("prefix, codes").unwrap();
    let reference = input.before.find("prefix + code").unwrap();
    assert_eq!(removed, [declaration, reference]);
    let added: Vec<_> = diff.spans().iter().filter_map(|span| match span {
        Span::Added(new) => Some(&input.after[new.bytes.clone()]),
        _ => None,
    }).collect();
    assert_eq!(added, ["depot", "depot"]);

    assert!(diff.relationships().is_empty(), "{:?}", diff.relationships());
    let renames = renames(&diff);
    let [Rename { from: old, to: new, uses }] = renames.as_slice() else {
        panic!("expected one rename of the outer route parameter")
    };
    let [(old_use, new_use)] = uses.as_slice() else {
        panic!("expected exactly one use of the outer route parameter")
    };
    let renamed = input.after.find("depot, codes").unwrap();
    let updated = input.after.find("depot + code").unwrap();
    assert_eq!(old.bytes, declaration..declaration + "prefix".len());
    assert_eq!(new.bytes, renamed..renamed + "depot".len());
    assert_eq!(old_use.bytes, reference..reference + "prefix".len());
    assert_eq!(new_use.bytes, updated..updated + "depot".len());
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
    assert!(renames(&diff).is_empty());
}

/// A declaration below the return still binds the callback above it.
#[tokio::test]
async fn hoisted_formatter() {
    assert_local_rename(
        "javascript/hoisted_formatter",
        ("format(value) {\n    return value.toFixed", "fixed(value)"),
        ("format)", "fixed)"),
        ("format", "fixed"),
    ).await;
}

/// A body-local binding cannot supply an omitted argument to its own function.
#[tokio::test]
async fn default_capture() {
    assert_local_rename(
        "javascript/default_capture",
        ("scale = 2", "zoom = 2"),
        ("scale })", "zoom })"),
        ("scale", "zoom"),
    ).await;
}

/// Only the value of a shorthand property follows a renamed binding.
#[tokio::test]
async fn shorthand_contract() {
    assert_local_rename(
        "javascript/shorthand_contract",
        ("count = shelves", "total = shelves"),
        ("count,", "total,"),
        ("count", "total"),
    ).await;
}

async fn assert_local_rename(
    path: &str,
    declaration: (&str, &str),
    reference: (&str, &str),
    names: (&str, &str),
) {
    let input = fixture(path);
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    assert!(diff.relationships().is_empty(), "{:?}", diff.relationships());
    let renames = renames(&diff);
    let [Rename { from: old, to: new, uses }] = renames.as_slice() else {
        panic!("{path}: expected a single local rename, got {:?}", renames);
    };
    let [(from, to)] = uses.as_slice() else {
        panic!("{path}: expected just the reference in scope, got {uses:?}");
    };
    let range = |text: &str, anchor: &str, name: &str| {
        let start = text.find(anchor).unwrap();
        assert!(anchor.starts_with(name));
        start..start + name.len()
    };
    assert_eq!(old.bytes, range(&input.before, declaration.0, names.0));
    assert_eq!(new.bytes, range(&input.after, declaration.1, names.1));
    assert_eq!(from.bytes, range(&input.before, reference.0, names.0));
    assert_eq!(to.bytes, range(&input.after, reference.1, names.1));
}

/// Both bindings coexist, so switching the callback argument cannot rename either.
#[tokio::test]
async fn listener_capture() {
    let input = fixture("javascript/listener_capture");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let [listener] = diff.document(PairId(0)).unwrap().hunks() else {
        panic!("only the sample callback should change");
    };
    assert_eq!(listener.old_lines, 4..5);
    assert_eq!(listener.new_lines, 4..5);
    assert!(renames(&diff).is_empty());
}
