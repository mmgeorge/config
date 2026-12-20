use forge_diff::comparison::Span;
use forge_diff::source::PairId;
use forge_diff::test_support::{fixture, standalone};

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
    assert!(diff.relationships().is_empty());
}

#[tokio::test]
async fn combining_title() {
    let input = fixture("python/combining_title");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let [Span::Retained(_, _), Span::Removed(old, Some(point)), Span::Added(new), Span::Retained(_, _)] =
        diff.spans() else { panic!("expected one accent change: {:?}", diff.spans()) };
    let offset = input.before.find('é').unwrap();
    assert_eq!(old.bytes.end, offset + 'é'.len_utf8());
    assert_eq!(new.bytes.end, offset + "e\u{301}".len());
    assert_eq!(point.bytes, new.bytes.start..new.bytes.start);
    assert!(matches!((&input.before[old.bytes.clone()], &input.after[new.bytes.clone()]),
        ("Café", "Cafe\u{301}") | ("é", "e\u{301}")));
}
