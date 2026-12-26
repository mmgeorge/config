use forge_diff::{comparison::Relationship, source::PairId, test_support::{Rename, fixture, renames, standalone}};

#[tokio::test]
async fn badge() {
    let input = fixture("tsx/badge");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let edits = diff.document(PairId(0)).unwrap().hunks();
    let branch = "online ? <b>Live</b> : <i>Offline</i>";
    let original = input.before.find(branch).unwrap();
    let destination = input.after.find(branch).unwrap();
    let call = input.after.find("<Badge online={online} />").unwrap();
    let header = edits.iter().find(|edit| edit.old_bytes.contains(&original)).unwrap();
    assert_eq!(header.old_lines, 3..4);
    assert!(header.new_bytes.contains(&call));
    let child = edits.iter().find(|edit| edit.new_bytes.contains(&destination)).unwrap();
    assert!(child.old_bytes.is_empty());
    assert!(input.after[child.new_bytes.clone()].contains("function Badge({ online }: { online: boolean })"));
    for link in diff.relationships() {
        if let Relationship::Extraction(body, helper, invocation) = link {
            assert!(body.bytes.contains(&original));
            assert!(helper.bytes.contains(&destination));
            assert!(invocation.bytes.contains(&call));
        }
    }
}

/// Follow the calculation into the typed child even though both props change names.
#[tokio::test]
async fn extract_price() {
    let input = fixture("tsx/extract_price");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let transfers = diff.relationships().iter().filter_map(|link| match link {
        Relationship::Extraction(body, helper, call) => Some((body, helper, call)),
        _ => None,
    }).collect::<Vec<_>>();
    let [(body, helper, call)] = transfers.as_slice() else {
        panic!("expected exactly one component extraction, got {transfers:?}");
    };
    let original = &input.before[body.bytes.clone()];
    assert!(original.contains("rebate > 0 && <strong>Due: {subtotal - rebate}</strong>"));
    assert!(!original.contains("Subtotal:"));
    let extracted = &input.after[helper.bytes.clone()];
    assert!(extracted.contains("discount > 0 && <strong>Due: {amount - discount}</strong>"));
    assert!(!extracted.contains("Subtotal:"));
    assert!(input.after[call.bytes.clone()].contains("<Price amount={subtotal} discount={rebate} />"));
}

/// Preserve the value namespace even when a JSX tag spells the generic name.
#[tokio::test]
async fn type_and_tag() {
    assert_binding("tsx/type_and_tag", ("Item", "Entry"), (5, 24), &[(6, 9), (7, 16)]).await;
}

/// Include the captured group in the inner click handler, excluding the callback type.
#[tokio::test]
async fn nested_click() {
    assert_binding("tsx/nested_click", ("group", "section"), (7, 27), &[(8, 14), (9, 7), (10, 46)]).await;
}

async fn assert_binding(
    path: &str,
    names: (&str, &str),
    declaration: (usize, usize),
    references: &[(usize, usize)],
) {
    let input = fixture(path);
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    assert!(diff.relationships().is_empty(), "{:?}", diff.relationships());
    let renames = renames(&diff);
    let [Rename { from: old, to: new, uses }] = renames.as_slice() else {
        panic!("{path}: expected one rename, got {:?}", renames);
    };
    let range = |text: &str, name: &str, (line, column): (usize, usize)| {
        let start = text.split_inclusive('\n').take(line - 1).map(str::len).sum::<usize>() + column;
        let bytes = start..start + name.len();
        assert_eq!(&text[bytes.clone()], name);
        bytes
    };
    assert_eq!(old.bytes, range(&input.before, names.0, declaration));
    assert_eq!(new.bytes, range(&input.after, names.1, declaration));
    assert_eq!(uses.len(), references.len());
    for &position in references {
        let left = range(&input.before, names.0, position);
        let right = range(&input.after, names.1, position);
        assert!(uses.iter().any(|(a, b)| a.bytes == left && b.bytes == right), "{path}: {position:?}");
    }
}
