use forge_diff::cache::CacheLimits;
use forge_diff::comparison::{DiffOptions, MatchingMode, Span};
use forge_diff::edit::{EditDirection, EditSelection};
use forge_diff::source::{Document, PairId};
use forge_diff::test_support::{assert_unlinked, compare_documents, fixture, standalone};

#[tokio::test]
async fn final_newline() {
    let input = fixture("json/final_newline");
    assert_eq!(input.before.strip_suffix('\n'), Some(input.after.as_str()));
    assert!(!input.after.ends_with(['\r', '\n']));
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let [edit] = diff.document(PairId(0)).unwrap().hunks() else { panic!("expected one EOF edit") };
    assert_eq!(edit.old_bytes.end, input.before.len());
    assert_eq!(edit.new_bytes.end, input.after.len());
    assert_eq!(edit.old_lines.len(), 1);
    assert_eq!(edit.new_lines, edit.old_lines);
    assert_unlinked(&diff);

    let [Span::Retained(old, new), Span::Removed(newline, Some(anchor))] = diff.spans() else {
        panic!("expected only the final LF to be removed")
    };
    let end = input.after.len();
    assert_eq!(old.bytes, 0..end);
    assert_eq!(new.bytes, 0..end);
    assert_eq!(newline.bytes, end..end + 1);
    assert_eq!(anchor.bytes, end..end);
}

#[tokio::test]
async fn adjacent_fields() {
    let input = fixture("json/adjacent_fields");
    let (engine, _) = standalone(CacheLimits::default(), 2);
    let document = |text: &str| Document::from_text(text, input.language).unwrap();
    for mode in [MatchingMode::Lines, MatchingMode::Automatic] {
        let result = compare_documents(
            &engine,
            document(&input.before),
            document(&input.after),
            DiffOptions { mode, ..Default::default() },
        ).await.unwrap();
        let diff = result.handle(PairId(0)).unwrap();
        if mode == MatchingMode::Lines {
            assert_eq!(diff.hunks().len(), 1);
            continue;
        }
        let [warning, critical] = diff.hunks() else { panic!("expected two independent edits") };
        assert_eq!(warning.old_lines, 2..3);
        assert_eq!(warning.new_lines, 2..3);
        assert_eq!(critical.old_lines, 3..4);
        assert_eq!(critical.new_lines, 3..4);
        for (edit, old, new) in [(warning, "18", "19"), (critical, "24", "27")] {
            let selected = EditSelection::capture(&diff, &[edit.id], EditDirection::Forward).unwrap();
            assert_eq!(selected.apply().unwrap().after().text(), input.before.replacen(old, new, 1));
        }
    }
}

