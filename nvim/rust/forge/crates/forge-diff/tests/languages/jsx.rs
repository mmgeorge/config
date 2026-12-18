use forge_diff::{comparison::Relationship, source::PairId, test_support::{fixture, standalone}};

#[tokio::test]
async fn keyed_cards() {
    let input = fixture("jsx/keyed_cards");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let [insert, remove] = diff.document(PairId(0)).unwrap().hunks() else {
        panic!("east and west must remain together");
    };
    let card = "      <li key=\"vault\">Textiles</li>\n";
    assert_eq!(&input.after[insert.new_bytes.clone()], card);
    assert_eq!(&input.before[remove.old_bytes.clone()], card);
    assert!(insert.old_bytes.is_empty() && remove.new_bytes.is_empty());
    assert_eq!(insert.new_lines, 3..4);
    assert_eq!(remove.old_lines, 5..6);
    for link in diff.relationships() {
        if let Relationship::Move(old, new) = link {
            assert!(remove.old_bytes.contains(&old.bytes.start));
            assert!(insert.new_bytes.contains(&new.bytes.start));
        }
    }
}
