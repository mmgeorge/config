use forge_diff::comparison::{Relationship, Span};
use forge_diff::test_support::{fixture, standalone};

#[tokio::test]
async fn shadowed_upvalue() {
    let input = fixture("lua/shadowed_upvalue");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let mut removed = Vec::new();
    let mut added = Vec::new();
    for span in diff.spans() {
        match span {
            Span::Removed(old, _) => removed.push(old.bytes.clone()),
            Span::Added(new) => added.push(new.bytes.clone()),
            _ => {}
        }
    }
    // The parameter, captured parameter use and public key also spell "gain".
    let offsets: Vec<_> = input.before.match_indices("gain").map(|(i, _)| i..i + 4).collect();
    assert_eq!(offsets.len(), 6);
    assert_eq!(removed, [&offsets[0], &offsets[4], &offsets[5]].map(Clone::clone));
    let presets: Vec<_> = input.after.match_indices("preset").map(|(i, _)| i..i + 6).collect();
    assert_eq!(presets.len(), 3);
    assert_eq!(added, presets);

    let [Relationship::Rename(old, new, uses)] = diff.relationships() else {
        panic!("expected one rename of the module local")
    };
    assert_eq!(old.bytes, offsets[0]);
    assert_eq!(new.bytes, presets[0]);
    assert_eq!(uses.len(), 2);
    for (before, after) in [(4, 1), (5, 2)] {
        assert!(uses.iter().any(|(left, right)| {
            left.bytes == offsets[before] && right.bytes == presets[after]
        }), "missing reference at {:?}", offsets[before]);
    }
}

#[tokio::test]
async fn live_ticker() {
    let input = fixture("lua/live_ticker");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let offset = input.before.find('ó').unwrap();
    let [Span::Retained(_, _), Span::Removed(old, Some(point)), Span::Added(new), Span::Retained(_, _)] =
        diff.spans() else { panic!("expected a single replacement: {:?}", diff.spans()) };
    assert_eq!(old.bytes.end, offset + 'ó'.len_utf8());
    assert_eq!(new.bytes.end, offset + 'ô'.len_utf8());
    assert_eq!(point.bytes, new.bytes.start..new.bytes.start);
    assert!(matches!((&input.before[old.bytes.clone()], &input.after[new.bytes.clone()]),
        ("Vovó", "Vovô") | ("ó", "ô")));
}
