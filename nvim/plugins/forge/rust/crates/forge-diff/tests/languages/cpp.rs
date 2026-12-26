use forge_diff::edit::{EditDirection, EditSelection};
use forge_diff::source::PairId;
use forge_diff::test_support::{Rename, fixture, renames, standalone};

#[tokio::test]
async fn span_overload() {
    let input = fixture("cpp/span_overload");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let file = diff.document(PairId(0)).unwrap();
    let [overload, caller] = file.hunks() else {
        panic!("the scalar overload and calls must remain unchanged")
    };
    assert_eq!(overload.old_lines, 7..8);
    assert_eq!(caller.old_lines, 14..15);
    let selected = EditSelection::capture(file, &[caller.id], EditDirection::Forward).unwrap();
    assert_eq!(
        selected.apply().unwrap().after().text(),
        input.before.replace("meter.add(batch)", "meter.ingest(batch)")
    );

    assert!(diff.relationships().is_empty(), "{:?}", diff.relationships());
    let renames = renames(&diff);
    let [Rename { from: old, to: new, uses }] = renames.as_slice() else {
        panic!("expected one rename of the span overload")
    };
    let [(old_use, new_use)] = uses.as_slice() else {
        panic!("expected exactly one use of the span overload")
    };
    let declaration = input.before.find("add(std::span").unwrap();
    let reference = input.before.find("add(batch)").unwrap();
    let renamed = input.after.find("ingest(std::span").unwrap();
    let updated = input.after.find("ingest(batch)").unwrap();
    assert_eq!(old.bytes, declaration..declaration + "add".len());
    assert_eq!(new.bytes, renamed..renamed + "ingest".len());
    assert_eq!(old_use.bytes, reference..reference + "add".len());
    assert_eq!(new_use.bytes, updated..updated + "ingest".len());
}
