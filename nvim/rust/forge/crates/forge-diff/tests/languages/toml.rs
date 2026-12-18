use forge_diff::test_support::{fixture, standalone};
use forge_diff::source::PairId;

#[tokio::test]
async fn calibration() {
    let input = fixture("toml/calibration");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let [first, second] = diff.document(PairId(0)).unwrap().hunks() else { panic!("one table reorder") };
    let (removed, added) = if first.old_lines.is_empty() { (second, first) } else { (first, second) };
    assert!(removed.new_lines.is_empty() && added.old_lines.is_empty());
    let block = input.before[removed.old_bytes.clone()].trim();
    assert_eq!(block, input.after[added.new_bytes.clone()].trim());
    match block {
        "[[stations.checks]]\ndate = 2026-05-10\noffset = +0.02" => {
            assert!(input.before[..removed.old_bytes.start].trim_end().ends_with("\"BAY\""));
            assert!(input.after[..added.new_bytes.start].trim_end().ends_with("\"HBR\""));
        }
        "[[stations]]\ncode = \"HBR\"" => {
            assert!(input.before[..removed.old_bytes.start].trim_end().ends_with("+0.02"));
            assert!(input.after[added.new_bytes.end..].starts_with("[[stations.checks]]"));
        }
        _ => panic!("split a station from its fields: {block:?}"),
    }
}
