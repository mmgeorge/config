use forge_diff::edit::{EditDirection, EditSelection};
use forge_diff::source::PairId;
use forge_diff::test_support::{fixture, standalone};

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
}
