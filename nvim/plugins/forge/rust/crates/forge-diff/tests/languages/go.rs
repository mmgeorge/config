use forge_diff::comparison::Span;
use forge_diff::test_support::{Rename, fixture, renames, standalone};

#[tokio::test]
async fn receiver_rename() {
    let input = fixture("go/receiver_rename");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let removed: Vec<_> = diff.spans().iter().filter_map(|span| match span {
        Span::Removed(old, _) => Some(old.bytes.clone()),
        _ => None,
    }).collect();
    let method = input.before.find("Desk) Open").unwrap() + "Desk) ".len();
    let call = input.before.find("d.Open").unwrap() + "d.".len();
    assert_eq!(removed, [method..method + "Open".len(), call..call + "Open".len()]);
    let added: Vec<_> = diff.spans().iter().filter_map(|span| match span {
        Span::Added(new) => Some(&input.after[new.bytes.clone()]),
        _ => None,
    }).collect();
    assert_eq!(added, ["Staffed", "Staffed"]);

    assert!(diff.relationships().is_empty(), "{:?}", diff.relationships());
    let renames = renames(&diff);
    let [Rename { from: old, to: new, uses }] = renames.as_slice() else {
        panic!("expected one rename of the Desk method")
    };
    let [(old_use, new_use)] = uses.as_slice() else {
        panic!("expected exactly one use of the Desk method")
    };
    let renamed = input.after.find("Desk) Staffed").unwrap() + "Desk) ".len();
    let updated = input.after.find("d.Staffed").unwrap() + "d.".len();
    assert_eq!(old.bytes, removed[0]);
    assert_eq!(new.bytes, renamed..renamed + "Staffed".len());
    assert_eq!(old_use.bytes, removed[1]);
    assert_eq!(new_use.bytes, updated..updated + "Staffed".len());
}

/// Follow the shelf receiver on both sides of the loop that shadows it with a bin.
#[tokio::test]
async fn receiver_conflict() {
    let input = fixture("go/receiver_conflict");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    assert!(diff.relationships().is_empty(), "{:?}", diff.relationships());
    let renames = renames(&diff);
    let [Rename { from: old, to: new, uses }] = renames.as_slice() else {
        panic!("expected one rename on Shelf: {:?}", renames)
    };
    let original: Vec<_> = input.before.match_indices("Free").map(|(i, s)| i..i + s.len()).collect();
    let revised: Vec<_> = input.after.match_indices("Available").map(|(i, s)| i..i + s.len()).collect();
    assert_eq!(old.bytes, original[0]);
    assert_eq!(new.bytes, revised[0]);
    assert_eq!(uses.len(), 2);
    // The Bin method and loop receiver occupy occurrences 1 and 3.
    for (source, target) in [(2, 1), (4, 2)] {
        assert!(uses.iter().any(|(a, b)| a.bytes == original[source] && b.bytes == revised[target]),
            "missing shelf call at {:?}: {uses:?}", original[source]);
    }
}
