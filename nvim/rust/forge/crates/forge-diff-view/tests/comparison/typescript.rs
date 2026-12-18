use super::cases::{Edit::*, Line::*, review};
use super::{Measurements, PAIR, compare, engine, fixture, frame, one_row, rows, verify_case};
use forge_diff::{ChunkLimits, DiffVisibility, comparison::Span};
use forge_diff_view::{source_filter::SourceFilters, view::DiffViewOptions};
use forge_syntax::syntax::SyntaxLanguage;
use std::sync::Arc;

/// Does the cursor appear as a new field while both uses of the renamed parameter survive?
#[tokio::test]
async fn generic_page() {
    let input = forge_diff::test_support::fixture("typescript/generic_page");
    let services = engine(Default::default());
    let comparison = compare(&services, &input.before, &input.after, input.language).await;
    let view = comparison.combined();
    let mut semantic = view.reconfigure(DiffViewOptions {
        presentation: forge_diff_view::view::DiffPresentation::Semantic,
        ..view.options()
    }).unwrap();
    let actual = rows(&frame(&mut semantic, one_row()), 0);
    let member = |line| actual.iter().find(|row| row.new == Some(line)).unwrap();
    for (old, new, column) in [(1, 1, 17), (2, 2, 18), (4, 5, 10)] {
        let row = member(new);
        assert_eq!((row.old, row.kind), (Some(old), '~'), "{actual:?}");
        assert_eq!(row.removed, [(column, "T".to_owned())]);
        assert_eq!(row.added, [(column, "Entry".to_owned())]);
    }
    assert_eq!((member(3).old, member(3).kind), (Some(3), '='));
    assert_eq!((member(4).old, member(4).kind), (None, '+'));
    assert_eq!(member(4).text, "  cursor?: string");
}

#[tokio::test]
async fn presentation_controls_do_not_change_analysis() {
    let case_data = fixture("reducer_extraction");
    let services = engine(Default::default());
    let comparison = compare(
        &services, &case_data.input.before, &case_data.input.after, Some(SyntaxLanguage::Typescript),
    ).await;
    let baseline = comparison.combined().options();
    let mut controls = [
        DiffViewOptions { compact_context: false, ..baseline },
        DiffViewOptions { visibility: DiffVisibility::Public, ..baseline },
        DiffViewOptions { disable_extractions: true, ..baseline },
        DiffViewOptions { hide_rename_references: true, ..baseline },
        DiffViewOptions {
            filters: Some(SourceFilters {
                imports: true, deletes: true, ..Default::default()
            }),
            ..baseline
        },
    ];
    let expected = rows(&frame(&mut comparison.combined(), Default::default()), 0);
    assert!(!expected.is_empty());
    for limits in [one_row(), ChunkLimits::default()] {
        let mut view = comparison.combined();
        for options in controls {
            view = view.into_reconfigured(options).unwrap();
            frame(&mut view, limits);
            let original = comparison.diff.document(PAIR).unwrap();
            assert!(std::ptr::eq(&**view.analysis(), original));
        }
        view = view.into_reconfigured(baseline).unwrap();
        assert_eq!(rows(&frame(&mut view, limits), 0), expected);
        controls.reverse();
    }
}

#[tokio::test]
async fn view_changes_do_not_restart_matching() {
    let measurements = Arc::new(Measurements::default());
    let services = engine(measurements.clone());
    let case_data = fixture("distant_push");
    let comparison = compare(
        &services, &case_data.input.before, &case_data.input.after, Some(SyntaxLanguage::Typescript),
    ).await;
    let matching_work = || {
        measurements.0.lock().unwrap().iter().filter(|m| {
            ["structural.", "line.", "token.", "syntax.", "comparison.exact"]
                .iter().any(|phase| m.phase.starts_with(*phase))
        }).map(|m| (m.operation, m.phase, m.invocations)).collect::<Vec<_>>()
    };
    let initial = matching_work();
    assert!(initial.iter().any(|(_, phase, _)| phase.starts_with("structural.")));
    let mut view = comparison.combined();
    let combined = frame(&mut view, one_row());
    view.toggle_replacement(6).unwrap();
    assert_ne!(frame(&mut view, one_row()), combined);
    view.toggle_replacement(6).unwrap();
    assert_eq!(frame(&mut view, Default::default()), combined);
    let mut expanded = view.reconfigure(DiffViewOptions {
        compact_context: false, ..view.options()
    }).unwrap();
    frame(&mut expanded, Default::default());
    assert_eq!(matching_work(), initial);
}

#[tokio::test]
async fn hoisted_weight() {
    verify_case("hoisted_weight").await;
}

#[tokio::test]
async fn distant_push() {
    verify_case("distant_push").await;
}

#[tokio::test]
async fn duplicate_departures() {
    verify_case("duplicate_departures").await;
}

#[tokio::test]
async fn swapped_charges() {
    verify_case("swapped_charges").await;
}

#[tokio::test]
async fn field_owners() {
    verify_case("field_owners").await;
}

#[tokio::test]
async fn paged_moves() {
    verify_case("paged_moves").await;
}

#[tokio::test]
async fn reducer_extraction() {
    verify_case("reducer_extraction").await;
}

#[tokio::test]
async fn loop_alignment() {
    verify_case("loop_alignment").await;
}

#[tokio::test]
async fn unrelated_campaigns() {
    verify_case("unrelated_campaigns").await;
}

#[tokio::test]
async fn competing_bindings() {
    verify_case("competing_bindings").await;
}

#[tokio::test]
async fn wrapped_fee() {
    verify_case("wrapped_fee").await;
}

#[tokio::test]
async fn unicode_zones() {
    verify_case("unicode_zones").await;
}

#[tokio::test]
async fn unchanged_method() {
    verify_case("unchanged_method").await;
}

#[tokio::test]
async fn tax_rate() {
    let diff = verify_case("tax_rate").await;
    let source = diff.document(PAIR).unwrap().source();
    let spans = diff.spans();
    assert!(spans.iter().any(|span| matches!(span, Span::Removed(loc, Some(anchor))
        if &source.old().text()[loc.bytes.clone()] == "70" && anchor.bytes.is_empty())));
    assert!(spans.iter().any(|span| matches!(span, Span::Added(loc)
        if &source.new_side().text()[loc.bytes.clone()] == "90")));
}

/// Are only the return and converted value now in meters?
#[tokio::test]
async fn branded_units() {
    review("typescript/branded_units", &[
        Change(4, 4, &[Strike(48, "Feet"), Highlight(48, "Meters")]),
        Keep(5, 5),
        Change(6, 6, &[Highlight(9, "("), Highlight(16, " * 0.3048) as Meters")]),
    ]).await;
}

/// Which copy of the notes contract permits absence?
#[tokio::test]
async fn optional_notes() {
    review("typescript/optional_notes", &[Keep(3, 3), Change(8, 8, &[Highlight(7, "?")])]).await;
}

/// Does a caller supplied timeout still override the preset?
#[tokio::test]
async fn retry_override() {
    review("typescript/retry_override", &[Keep(8, 8), Keep(10, 9), Keep(9, 10)]).await;
}

/// Which stop reason gains an explicit message?
#[tokio::test]
async fn union_branch() {
    review("typescript/union_branch", &[Insert(7), Insert(8), Keep(7, 9)]).await;
}

/// Is the broad implementation preserved after dropping a public overload?
#[tokio::test]
async fn overload_retired() {
    review("typescript/overload_retired", &[Delete(2), Keep(3, 2)]).await;
}

/// Is only the text branch narrowed to nonempty strings?
#[tokio::test]
async fn trim_guard() {
    review("typescript/trim_guard", &[
        Keep(4, 4),
        Change(5, 5, &[Highlight(34, " && value.trim().length > 0")]),
    ]).await;
}

/// Which of the generic predicates changes its local binding?
#[tokio::test]
async fn predicate_alias() {
    review("typescript/predicate_alias", &[
        Change(2, 2, &[Strike(22, "row"), Highlight(22, "item"), Strike(29, "row"), Highlight(29, "item"), Strike(42, "row"), Highlight(42, "item")]),
        Keep(6, 6),
    ]).await;
}

/// Can a missing closer leave the edit below it local?
#[tokio::test]
async fn incomplete_call() {
    review("typescript/incomplete_call", &[
        Change(2, 2, &[Highlight(34, ")")]),
        Keep(3, 3),
        Change(4, 4, &[Strike(42, "1"), Highlight(42, "0")]),
    ]).await;
}

/// Are duplicate queued signals interchangeable?
#[tokio::test]
async fn duplicate_flush() {
    review("typescript/duplicate_flush", &[LoseDuplicate(5), Keep(7, 6)]).await;
}
