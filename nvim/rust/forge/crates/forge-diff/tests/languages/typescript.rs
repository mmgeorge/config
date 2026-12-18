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
async fn public_alias() {
    let input = fixture("typescript/public_alias");
    let diff = compare(&input.before, &input.after);
    let removed: Vec<_> = diff.spans().iter().filter_map(|span| match span {
        Span::Removed(old, _) => Some(old.bytes.clone()),
        _ => None,
    }).collect();
    let parameter = input.before.find("code: string").unwrap();
    assert_eq!(removed, [parameter..parameter + "code".len()]);
    let added: Vec<_> = diff.spans().iter().filter_map(|span| match span {
        Span::Added(new) => Some(&input.after[new.bytes.clone()]),
        _ => None,
    }).collect();
    assert_eq!(added, ["tracking", ": tracking"]);

    // A shorthand names both the property and the value. Only the value follows the parameter.
    let mut renames = diff.relationships().iter().filter_map(|link| match link {
        Relationship::Rename(old, new, uses) => Some((old, new, uses)),
        _ => None,
    });
    let (old, new, uses) = renames.next().expect("rename the local parameter");
    assert!(renames.next().is_none());
    let renamed = input.after.find("tracking: string").unwrap();
    assert_eq!(old.bytes, parameter..parameter + "code".len());
    assert_eq!(new.bytes, renamed..renamed + "tracking".len());
    let [(shorthand, value)] = uses.as_ref() else { panic!("expected one value use: {uses:?}") };
    let reference = input.before.find("code, copies").unwrap();
    let target = input.after.find("code: tracking").unwrap() + "code: ".len();
    assert_eq!(shorthand.bytes, reference..reference + "code".len());
    assert_eq!(value.bytes, target..target + "tracking".len());
}

#[tokio::test]
async fn split_handoff() {
    let input = fixture("typescript/split_handoff");
    let diff = compare(&input.before, &input.after);
    let edits = diff.document(PairId(0)).unwrap().hunks();
    let label = input.after.find("function printLabel").unwrap();
    let fee = input.after.find("function calculateFee").unwrap();
    // Each binding retains its own edit, including the two removed intermediates.
    let calls = &edits[..4];
    let ranges: Vec<_> = calls.iter()
        .map(|edit| (edit.old_lines.clone(), edit.new_lines.clone()))
        .collect();
    assert_eq!(ranges, [(3..4, 3..3), (4..5, 3..4), (5..6, 4..4), (6..7, 4..5)]);
    assert_eq!(&input.after[calls[0].new_bytes.start..calls[3].new_bytes.end],
        "  const label = printLabel(parcel, depot)\n  const fee = calculateFee(parcel, rate)\n");
    let extractions = diff.relationships().iter()
        .filter(|link| matches!(link, Relationship::Extraction(..)))
        .count();
    assert_eq!(extractions, 2, "extract one helper per call");
    for (statement, owner, invocation) in [
        ("const route =", label..fee, "printLabel(parcel, depot)"),
        ("const label = route", label..fee, "printLabel(parcel, depot)"),
        ("const grams =", fee..input.after.len(), "calculateFee(parcel, rate)"),
        ("const fee = grams", fee..input.after.len(), "calculateFee(parcel, rate)"),
    ] {
        let source = input.before.find(statement).unwrap();
        let destination = input.after.find(statement).unwrap();
        assert!(owner.contains(&destination));
        assert!(edits.iter().any(|edit| edit.old_bytes.is_empty() && edit.new_bytes.contains(&destination)));
        let mut claims = 0;
        for link in diff.relationships() {
            match link {
                Relationship::Extraction(old, helper, call) if old.bytes.contains(&source) => {
                    assert!(helper.bytes.contains(&destination));
                    assert!(owner.start <= helper.bytes.start && helper.bytes.end <= owner.end);
                    let argument = input.after.find(invocation).unwrap();
                    assert!(call.bytes.contains(&argument));
                    assert!(input.after[call.bytes.clone()].contains(invocation));
                    claims += 1;
                }
                Relationship::Move(old, new) if old.bytes.contains(&source) => {
                    panic!("duplicate move claim for {statement} at {new:?}");
                }
                _ => {}
            }
        }
        assert_eq!(claims, 1, "expected a unique extraction for {statement}");
    }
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
async fn renamed_uses_follow_their_calls_after_reordering() {
    let before = "function send(tone: number) {\n  record(tone)\n  ring(tone)\n}\n";
    let after = "function send(note: number) {\n  ring(note)\n  record(note)\n}\n";
    let diff = compare(before, after);
    let references = diff.relationships().iter().find_map(|link| match link {
        Relationship::Rename(left, right, uses)
            if &before[left.bytes.clone()] == "tone" && &after[right.bytes.clone()] == "note" => Some(uses),
        _ => None,
    }).unwrap_or_else(|| panic!("missing parameter rename: {:?}", diff.relationships()));
    assert_eq!(references.len(), 2, "{:?}", diff.relationships());
    for caller in ["record(", "ring("] {
        let origin = before.find(caller).unwrap() + caller.len();
        let destination = after.find(caller).unwrap() + caller.len();
        assert!(references.iter().any(|(a, b)| a.bytes.start == origin && b.bytes.start == destination),
            "{caller} {origin} -> {destination}: {references:?}");
    }
}

#[tokio::test]
async fn repeated_keys_do_not_establish_a_unique_reorder() {
    let before = "function palette() {\n  return { ink: 7, hue: 2, ink: 7 }\n}\n";
    let after = "function palette() {\n  return {\n    ink: 8,\n    ink: 9,\n    hue: 2,\n  }\n}\n";
    let diff = compare(before, after);
    for link in diff.relationships() {
        if let Relationship::Move(left, right) = link {
            assert!(!before[left.bytes.clone()].contains("ink")
                && !after[right.bytes.clone()].contains("ink"), "{link:?}");
        }
    }
}

#[tokio::test]
async fn unicode_reflow() {
    let input = fixture("typescript/unicode_reflow");
    let (before, after) = (input.before.as_str(), input.after.as_str());
    let diff = compare(before, after);
    assert_eq!(diff.document(PairId(0)).unwrap().source().new_side().text(), after);
    for (old, new) in [("茶", "水"), ("3", "4")] {
        let start = before.find(old).unwrap();
        let target = after.find(new).unwrap();
        let removed = diff.spans().iter().filter(|span| matches!(span,
            Span::Removed(a, Some(point)) if a.bytes == (start..start + old.len())
                && point.bytes == (target..target)
        )).count();
        assert_eq!(removed, 1, "strike only {old} at {new}");
        assert!(diff.spans().iter().any(|span| matches!(span,
            Span::Added(b) if b.bytes == (target..target + new.len())
        )), "highlight only {new}");
    }
    for span in diff.spans() {
        if let Span::Retained(a, b) = span {
            assert_eq!(before[a.bytes.clone()], after[b.bytes.clone()]);
        }
    }
}
