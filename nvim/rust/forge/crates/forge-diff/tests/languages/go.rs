use forge_diff::comparison::{Relationship, Span};
use forge_diff::test_support::{fixture, standalone};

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

    let [Relationship::Rename(old, new, uses)] = diff.relationships() else {
        panic!("expected one rename of the Desk method")
    };
    let [(old_use, new_use)] = uses.as_ref() else {
        panic!("expected exactly one use of the Desk method")
    };
    let renamed = input.after.find("Desk) Staffed").unwrap() + "Desk) ".len();
    let updated = input.after.find("d.Staffed").unwrap() + "d.".len();
    assert_eq!(old.bytes, removed[0]);
    assert_eq!(new.bytes, renamed..renamed + "Staffed".len());
    assert_eq!(old_use.bytes, removed[1]);
    assert_eq!(new_use.bytes, updated..updated + "Staffed".len());
}
