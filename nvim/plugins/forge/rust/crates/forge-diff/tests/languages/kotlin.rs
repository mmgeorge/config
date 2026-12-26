use forge_diff::edit::{EditDirection, EditSelection};
use forge_diff::source::PairId;
use forge_diff::test_support::{Rename, fixture, renames, standalone};

#[tokio::test]
async fn lambda_shadow() {
    let input = fixture("kotlin/lambda_shadow");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let file = diff.document(PairId(0)).unwrap();
    let [parameter, use_site] = file.hunks() else {
        panic!("the explicit lambda parameter must separate the edits")
    };
    assert_eq!(parameter.old_lines, 0..1);
    assert_eq!(use_site.new_lines, 2..3);
    let selected = EditSelection::capture(file, &[parameter.id], EditDirection::Forward).unwrap();
    assert_eq!(
        selected.apply().unwrap().after().text(),
        input.before.replacen("rate", "baseRate", 1)
    );

    assert!(diff.relationships().is_empty(), "{:?}", diff.relationships());
    let renames = renames(&diff);
    let [Rename { from: old, to: new, uses }] = renames.as_slice() else {
        panic!("expected one rename of the outer quote parameter")
    };
    let [(old_use, new_use)] = uses.as_slice() else {
        panic!("expected exactly one use of the outer quote parameter")
    };
    let declaration = input.before.find("rate: Int").unwrap();
    let reference = input.before.find("rate + charges").unwrap();
    let renamed = input.after.find("baseRate: Int").unwrap();
    let updated = input.after.find("baseRate + charges").unwrap();
    assert_eq!(old.bytes, declaration..declaration + "rate".len());
    assert_eq!(new.bytes, renamed..renamed + "baseRate".len());
    assert_eq!(old_use.bytes, reference..reference + "rate".len());
    assert_eq!(new_use.bytes, updated..updated + "baseRate".len());
}
