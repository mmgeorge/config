use super::{Measurements, PAIR, compare, engine, fixture, frame, one_row, rows, verify_case};
use forge_diff::{ChunkLimits, DiffVisibility, comparison::Span};
use forge_diff_view::{source_filter::SourceFilters, view::DiffViewOptions};
use forge_syntax::syntax::SyntaxLanguage;
use std::sync::Arc;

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
        DiffViewOptions { hide_rename_references: false, ..baseline },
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
