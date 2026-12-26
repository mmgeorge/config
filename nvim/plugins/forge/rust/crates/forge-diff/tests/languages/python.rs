use forge_diff::source::PairId;
use forge_diff::test_support::{assert_unlinked, fixture, standalone};

#[tokio::test]
async fn loop_else() {
    let input = fixture("python/loop_else");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let raw = diff.document(PairId(0)).unwrap();
    let [branch] = raw.hunks() else { panic!("expected an isolated indentation edit") };
    assert_eq!(branch.old_lines, 4..6);
    assert_eq!(branch.new_lines, 4..6);
    assert_eq!(&input.before[branch.old_bytes.clone()], "        else:\n            return 0\n");
    assert_eq!(&input.after[branch.new_bytes.clone()], "    else:\n        return 0\n");
    assert_unlinked(&diff);
}

