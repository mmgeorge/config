use forge_diff::edit::{EditDirection, EditSelection};
use forge_diff::source::PairId;
use forge_diff::test_support::{fixture, standalone};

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
}
