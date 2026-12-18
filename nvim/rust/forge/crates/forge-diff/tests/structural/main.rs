use forge_diff::comparison::{MatchKind, Relationship};
use forge_diff::{comparison::{Diff, DiffOptions, Input}, engine::DiffEngine, source::{Document, DocumentPair, PairId}};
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
async fn declaration_scope_survives_partial_failure() {
    let before = include_str!("../fixtures/typescript/declaration_scope_survives_partial_failure/before.ts");
    let after = include_str!("../fixtures/typescript/declaration_scope_survives_partial_failure/after.ts");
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
async fn renamed_callable_preserves_shadowed_references() {
    let before = include_str!("../fixtures/typescript/renamed_callable_preserves_shadowed_references/before.ts");
    let after = include_str!("../fixtures/typescript/renamed_callable_preserves_shadowed_references/after.ts");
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
async fn reordered_records_require_unique_keys() {
    let before = include_str!("../fixtures/typescript/reordered_records_require_unique_keys/before.ts");
    let after = include_str!("../fixtures/typescript/reordered_records_require_unique_keys/after.ts");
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
async fn statement_move_across_raw_ranges() {
    let before = include_str!("../fixtures/typescript/statement_move_across_raw_ranges/before.ts");
    let after = include_str!("../fixtures/typescript/statement_move_across_raw_ranges/after.ts");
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
async fn reordered_entries_retain_their_own_values() {
    let before = include_str!("../fixtures/typescript/reordered_entries_retain_their_own_values/before.ts");
    let after = include_str!("../fixtures/typescript/reordered_entries_retain_their_own_values/after.ts");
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
