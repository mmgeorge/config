use forge_diff::cache::CacheLimits;
use forge_diff::comparison::{DiffOptions, MatchingMode};
use forge_diff::edit::{EditDirection, EditSelection};
use forge_diff::source::{Document, PairId};
use forge_diff::test_support::{fixture, standalone};

#[tokio::test]
async fn adjacent_fields() {
    let input = fixture("json/adjacent_fields");
    let (engine, _) = standalone(CacheLimits::default(), 2);
    let document = |text: &str| Document::from_text(text, input.language).unwrap();
    for mode in [MatchingMode::Lines, MatchingMode::Automatic] {
        let result = engine.compare_documents(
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
        assert_eq!(critical.new_lines, 3..4);
        let selected = EditSelection::capture(&diff, &[warning.id], EditDirection::Forward).unwrap();
        assert_eq!(selected.apply().unwrap().after().text(), input.before.replacen("18", "19", 1));
    }
}

