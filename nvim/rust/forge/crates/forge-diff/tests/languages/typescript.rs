use forge_diff::{
    comparison::{Diff, DiffOptions, Input, MatchKind, Relationship, Span},
    engine::DiffEngine,
    source::{Document, DocumentPair, PairId},
    test_support::fixture,
};
use forge_syntax::{syntax::SyntaxLanguage, workers::WorkBudget};

fn compare(before: &str, after: &str) -> Diff {
    let source = |text: &str| Document::from_text(text, Some(SyntaxLanguage::Typescript)).unwrap();
    let (left, right) = (source(before), source(after));
    let pair = DocumentPair::Both(&left, &right);
    DiffEngine::analyze_inline(
        Input::Documents(pair, DiffOptions::default()),
        &WorkBudget::new(before.len() + after.len(), None),
    ).unwrap()
}

#[tokio::test]
async fn partial_parse() {
    let input = fixture("typescript/partial_parse");
    let (before, after) = (input.before.as_str(), input.after.as_str());
    let diff = compare(before, after);
    assert!(diff.matches().iter().any(|item| {
        let a = &before[diff.locations()[item.before.start].bytes.clone()];
        let b = &after[diff.locations()[item.after.start].bytes.clone()];
        item.kind == MatchKind::Structure && a.starts_with("function amount") && b.starts_with("function amount")
    }));
    assert!(diff.matches().iter().any(|item| {
        let a = &before[diff.locations()[item.before.start].bytes.clone()];
        let b = &after[diff.locations()[item.after.start].bytes.clone()];
        a.contains("base = x + 1") && b.contains("base = x + 2") && !a.contains("emit")
    }));
    assert!(!diff.matches().iter().any(|item| {
        let a = &before[diff.locations()[item.before.start].bytes.clone()];
        a.trim() == "emit(x)"
    }));
}

#[tokio::test]
async fn shadowed_rename() {
    let input = fixture("typescript/shadowed_rename");
    let (before, after) = (input.before.as_str(), input.after.as_str());
    let diff = compare(before, after);
    let links: Vec<_> = diff.relationships().iter().filter_map(|link| match link {
        Relationship::Rename(a, b, uses) => Some((a, b, uses)),
        _ => None,
    }).collect();
    assert_eq!(links.len(), 1);
    let (left, right, uses) = links[0];
    assert_eq!(&before[left.bytes.clone()], "fee");
    assert_eq!(&after[right.bytes.clone()], "cost");
    assert_eq!(uses.len(), 1);
    assert_eq!(uses[0].0.bytes.start, before.find("fee(3)").unwrap());
    assert_eq!(uses[0].1.bytes.start, after.find("cost(3)").unwrap());
}

#[tokio::test]
async fn duplicate_keys() {
    let input = fixture("typescript/duplicate_keys");
    let (before, after) = (input.before.as_str(), input.after.as_str());
    let diff = compare(before, after);
    let records: Vec<_> = diff.relationships().iter().filter_map(|link| match link {
        Relationship::Move(a, b) => Some((&before[a.bytes.clone()], &after[b.bytes.clone()])),
        _ => None,
    }).collect();
    assert_eq!(records.len(), 2);
    for (a, b) in records {
        assert_eq!(a.split(',').next(), b.split(',').next());
        assert_eq!(a.contains("price"), b.contains("price"));
    }
    let duplicate = compare(&before.replace("\"B\"", "\"A\""), &after.replace("\"B\"", "\"A\""));
    assert!(!duplicate.relationships().iter().any(|link| matches!(link, Relationship::Move(..))));
}

#[tokio::test]
async fn statement_move() {
    let input = fixture("typescript/statement_move");
    let (before, after) = (input.before.as_str(), input.after.as_str());
    let diff = compare(before, after);
    let moved: Vec<_> = diff.relationships().iter().filter_map(|link| match link {
        Relationship::Move(a, b) => Some((a, b)),
        _ => None,
    }).collect();
    assert_eq!(moved.len(), 1);
    let (a, b) = moved[0];
    assert_eq!(before[a.bytes.clone()], after[b.bytes.clone()]);
    let edits = diff.document(PairId(0)).unwrap().hunks();
    let old = edits.iter().find(|edit| edit.old_bytes.contains(&a.bytes.start)).unwrap();
    let new = edits.iter().find(|edit| edit.new_bytes.contains(&b.bytes.start)).unwrap();
    assert_ne!(old.id, new.id);
}

#[tokio::test]
async fn entry_reorder() {
    let input = fixture("typescript/entry_reorder");
    let (before, after) = (input.before.as_str(), input.after.as_str());
    let diff = compare(before, after);
    let handle = diff.handle(PairId(0)).unwrap();
    let rows = handle.structural_rows(0, false).unwrap();
    assert_eq!(rows[1].counterpart, Some(1));
    for (index, old, new) in [(2, "9", "8"), (3, "4", "5")] {
        let row = &rows[index];
        let removed = row.inline.as_ref().unwrap();
        assert_eq!(removed.len(), 1);
        assert_eq!(removed[0].text, old);
        assert_eq!(removed[0].old_line, Some(1));
        assert_eq!(row.spans.len(), 1);
        assert_eq!(&after.lines().nth(index).unwrap()[row.spans[0].clone()], new);
    }
}

#[tokio::test]
async fn token_edits() {
    let input = fixture("typescript/token_edits");
    let (before, after) = (input.before.as_str(), input.after.as_str());
    let diff = compare(before, after);
    let removed: Vec<_> = diff.spans().iter().filter_map(|span| match span {
        Span::Removed(a, Some(point)) => {
            assert!(point.bytes.is_empty() && after.is_char_boundary(point.bytes.start));
            Some(&before[a.bytes.clone()])
        }
        _ => None,
    }).collect();
    assert_eq!(removed, ["old", "975"]);
    let added: Vec<_> = diff.spans().iter().filter_map(|span| match span {
        Span::Added(a) => Some(&after[a.bytes.clone()]),
        _ => None,
    }).collect();
    assert_eq!(added, ["new", "1050, tax"]);
}

#[tokio::test]
async fn unicode_reflow() {
    let input = fixture("typescript/unicode_reflow");
    let (before, after) = (input.before.as_str(), input.after.as_str());
    let diff = compare(before, after);
    assert_eq!(diff.document(PairId(0)).unwrap().source().new_side().text(), after);
    assert!(diff.spans().iter().any(|span| matches!(span, Span::Added(b) if after[b.bytes.clone()].contains('水'))));
    assert!(diff.spans().iter().any(|span| matches!(span, Span::Removed(a, Some(point))
        if before[a.bytes.clone()].contains('茶') && point.bytes.is_empty() && after.is_char_boundary(point.bytes.start))));
    for span in diff.spans() {
        if let Span::Retained(a, b) = span {
            assert_eq!(before[a.bytes.clone()], after[b.bytes.clone()]);
        }
    }
}
