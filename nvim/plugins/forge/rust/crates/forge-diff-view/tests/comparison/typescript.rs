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
    let mut semantic = view
        .reconfigure(DiffViewOptions {
            presentation: forge_diff_view::view::DiffPresentation::Semantic,
            ..view.options()
        })
        .unwrap();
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
        &services,
        &case_data.input.before,
        &case_data.input.after,
        Some(SyntaxLanguage::Typescript),
    )
    .await;
    let baseline = comparison.combined().options();
    let mut controls = [
        DiffViewOptions {
            compact_context: false,
            ..baseline
        },
        DiffViewOptions {
            visibility: DiffVisibility::Public,
            ..baseline
        },
        DiffViewOptions {
            disable_extractions: true,
            ..baseline
        },
        DiffViewOptions {
            hide_rename_references: true,
            ..baseline
        },
        DiffViewOptions {
            filters: Some(SourceFilters {
                imports: true,
                deletes: true,
                ..Default::default()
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
        &services,
        &case_data.input.before,
        &case_data.input.after,
        Some(SyntaxLanguage::Typescript),
    )
    .await;
    let matching_work = || {
        measurements
            .0
            .lock()
            .unwrap()
            .iter()
            .filter(|m| {
                [
                    "structural.",
                    "line.",
                    "token.",
                    "syntax.",
                    "comparison.exact",
                ]
                .iter()
                .any(|phase| m.phase.starts_with(*phase))
            })
            .map(|m| (m.operation, m.phase, m.invocations))
            .collect::<Vec<_>>()
    };
    let initial = matching_work();
    assert!(
        initial
            .iter()
            .any(|(_, phase, _)| phase.starts_with("structural."))
    );
    let mut view = comparison.combined();
    let combined = frame(&mut view, one_row());
    view.toggle_replacement(6).unwrap();
    assert_ne!(frame(&mut view, one_row()), combined);
    view.toggle_replacement(6).unwrap();
    assert_eq!(frame(&mut view, Default::default()), combined);
    let mut expanded = view
        .reconfigure(DiffViewOptions {
            compact_context: false,
            ..view.options()
        })
        .unwrap();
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
    assert!(
        spans
            .iter()
            .any(|span| matches!(span, Span::Removed(loc, Some(anchor))
        if &source.old().text()[loc.bytes.clone()] == "70" && anchor.bytes.is_empty()))
    );
    assert!(spans.iter().any(|span| matches!(span, Span::Added(loc)
        if &source.new_side().text()[loc.bytes.clone()] == "90")));
}

/// Are only the return and converted value now in meters?
#[tokio::test]
async fn branded_units() {
    review(
        "typescript/branded_units",
        &[
            Change(4, 4, &[Strike(48, "Feet"), Highlight(48, "Meters")]),
            Keep(5, 5),
            Change(
                6,
                6,
                &[Highlight(9, "("), Highlight(16, " * 0.3048) as Meters")],
            ),
        ],
    )
    .await;
}

/// Which copy of the notes contract permits absence?
#[tokio::test]
async fn optional_notes() {
    review(
        "typescript/optional_notes",
        &[Keep(3, 3), Change(8, 8, &[Highlight(7, "?")])],
    )
    .await;
}

/// Does a caller supplied timeout still override the preset?
#[tokio::test]
async fn retry_override() {
    review(
        "typescript/retry_override",
        &[Keep(8, 8), Keep(10, 9), Keep(9, 10)],
    )
    .await;
}

/// Which stop reason gains an explicit message?
#[tokio::test]
async fn union_branch() {
    review(
        "typescript/union_branch",
        &[Insert(7), Insert(8), Keep(7, 9)],
    )
    .await;
}

/// Is the broad implementation preserved after dropping a public overload?
#[tokio::test]
async fn overload_retired() {
    review("typescript/overload_retired", &[Delete(2), Keep(3, 2)]).await;
}

/// Is only the text branch narrowed to nonempty strings?
#[tokio::test]
async fn trim_guard() {
    review(
        "typescript/trim_guard",
        &[
            Keep(4, 4),
            Change(5, 5, &[Highlight(34, " && value.trim().length > 0")]),
        ],
    )
    .await;
}

/// Which of the generic predicates changes its local binding?
#[tokio::test]
async fn predicate_alias() {
    review(
        "typescript/predicate_alias",
        &[
            Change(
                2,
                2,
                &[
                    Strike(22, "row"),
                    Highlight(22, "item"),
                    Strike(29, "row"),
                    Highlight(29, "item"),
                    Strike(42, "row"),
                    Highlight(42, "item"),
                ],
            ),
            Keep(6, 6),
        ],
    )
    .await;
}

/// Can a missing closer leave the edit below it local?
#[tokio::test]
async fn incomplete_call() {
    review(
        "typescript/incomplete_call",
        &[
            Change(2, 2, &[Highlight(34, ")")]),
            Keep(3, 3),
            Change(4, 4, &[Strike(42, "1"), Highlight(42, "0")]),
        ],
    )
    .await;
}

/// Are duplicate queued signals interchangeable?
#[tokio::test]
async fn duplicate_flush() {
    review(
        "typescript/duplicate_flush",
        &[LoseDuplicate(5), Keep(7, 6)],
    )
    .await;
}

/// Keep both phase methods under their original names when their formulas trade places.
#[tokio::test]
async fn phase_bodies() {
    review(
        "typescript/phase_bodies",
        &[
            Change(4, 4, &[Strike(20, "0.4"), Highlight(20, "0.6")]),
            Change(9, 9, &[Strike(20, "0.6"), Highlight(20, "0.4")]),
            Keep(14, 14),
        ],
    )
    .await;
}

/// Swap filter labels and callers while retaining the two different cutoffs.
#[tokio::test]
async fn filter_names() {
    review(
        "typescript/filter_names",
        &[
            Change(2, 2, &[Strike(9, "high"), Highlight(9, "low")]),
            Change(7, 7, &[Strike(9, "low"), Highlight(9, "high")]),
            Change(12, 12, &[Strike(26, "highPass"), Highlight(26, "lowPass")]),
            Change(13, 13, &[Strike(28, "lowPass"), Highlight(28, "highPass")]),
        ],
    )
    .await;
}

/// Preserve the original monitor and show the new channel as an independent addition.
#[tokio::test]
async fn monitor_copy() {
    review(
        "typescript/monitor_copy",
        &[
            Keep(3, 3),
            Insert(5),
            Insert(6),
            Insert(7),
            Insert(8),
            Keep(5, 9),
        ],
    )
    .await;
}

/// Move a nested preset and change only the speaker gain, leaving the adjacent mute flags attached.
#[tokio::test]
async fn preset_owner() {
    review(
        "typescript/preset_owner",
        &[
            Keep(6, 2),
            Keep(7, 3),
            Keep(8, 4),
            Keep(9, 5),
            Keep(2, 6),
            Change(3, 7, &[Strike(10, "0.5"), Highlight(10, "0.7")]),
            Keep(4, 8),
            Keep(5, 9),
        ],
    )
    .await;
}

/// Keep the numeric thresholds stationary while their caveat changes owner.
#[tokio::test]
async fn meter_doc() {
    review(
        "typescript/meter_doc",
        &[Keep(2, 1), Keep(3, 2), Keep(1, 3), Keep(4, 4)],
    )
    .await;
}

/// Preserve the limiter when the last two stages move before the gain stage.
#[tokio::test]
async fn rack_rotation() {
    review(
        "typescript/rack_rotation",
        &[Keep(3, 2), Keep(4, 3), Keep(2, 4)],
    )
    .await;
}

/// Interleave two channel groups while keeping gain and delay settings on the correct side.
#[tokio::test]
async fn stereo_order() {
    review(
        "typescript/stereo_order",
        &[
            Keep(2, 2),
            Keep(5, 3),
            Keep(3, 4),
            Keep(6, 5),
            Keep(4, 6),
            Keep(7, 7),
        ],
    )
    .await;
}

/// Keep the moved master control out of the neighboring channel replacement.
#[tokio::test]
async fn moved_control() {
    review(
        "typescript/moved_control",
        &[
            Change(3, 2, &[Strike(9, "cue"), Highlight(9, "aux")]),
            Keep(4, 3),
            Keep(2, 4),
        ],
    )
    .await;
}

/// Expand only the preview conversion and keep the master call intact.
#[tokio::test]
async fn partial_inline() {
    review(
        "typescript/partial_inline",
        &[
            Keep(3, 3),
            Change(
                6,
                6,
                &[
                    Strike(16, "ticks"),
                    Highlight(16, "Math.round"),
                    Highlight(31, " * 960"),
                ],
            ),
            Keep(7, 7),
        ],
    )
    .await;
}

/// Show the enclosing method change independently of the nested predicate.
#[tokio::test]
async fn filter_callback() {
    review(
        "typescript/filter_callback",
        &[
            Change(
                3,
                3,
                &[
                    Strike(16, "some"),
                    Highlight(16, "every"),
                    Strike(49, "0.8"),
                    Highlight(49, "0.6"),
                ],
            ),
            Keep(6, 6),
        ],
    )
    .await;
}

/// Preserve the template hole and raw escape when the fixed gap changes.
#[tokio::test]
async fn raw_padding() {
    review(
        "typescript/raw_padding",
        &[Keep(2, 2), Change(3, 3, &[Highlight(37, " ")])],
    )
    .await;
}

/// Expose the extra literal padding without changing the narrow caption.
#[tokio::test]
async fn label_padding() {
    review(
        "typescript/label_padding",
        &[
            Keep(1, 1),
            Change(2, 2, &[Highlight(15, "   ")]),
            Keep(3, 3),
        ],
    )
    .await;
}

/// Rename the inferred element in the true branch while keeping the outer fallback type.
#[tokio::test]
async fn inferred_head() {
    review(
        "typescript/inferred_head",
        &[
            Keep(1, 1),
            Change(3, 3, &[Strike(33, "Item"), Highlight(33, "Head")]),
            Change(4, 4, &[Strike(4, "Item"), Highlight(4, "Head")]),
            Keep(5, 5),
        ],
    )
    .await;
}

/// Keep the channel union outside the mapped key's scope.
#[tokio::test]
async fn mapped_channel() {
    review(
        "typescript/mapped_channel",
        &[
            Keep(1, 1),
            Change(
                4,
                4,
                &[
                    Strike(3, "Channel"),
                    Highlight(3, "Key"),
                    Strike(32, "Channel"),
                    Highlight(32, "Key"),
                ],
            ),
            Keep(7, 7),
        ],
    )
    .await;
}

/// Narrow only the text overload while leaving the implementation signature intact.
#[tokio::test]
async fn cue_overloads() {
    review(
        "typescript/cue_overloads",
        &[
            Keep(1, 1),
            Change(2, 2, &[Strike(39, " | null")]),
            Keep(4, 4),
            Keep(8, 8),
        ],
    )
    .await;
}

/// Keep public title and label keys intact across a destructured alias rename.
#[tokio::test]
async fn destructured_caption() {
    review(
        "typescript/destructured_caption",
        &[
            Change(4, 4, &[Strike(27, "caption"), Highlight(27, "heading")]),
            Change(
                5,
                5,
                &[
                    Strike(31, "caption"),
                    Highlight(31, "heading"),
                    Strike(41, "caption"),
                    Highlight(41, "heading"),
                ],
            ),
            Keep(8, 8),
        ],
    )
    .await;
}

/// Change a constructor property and its receiver use while keeping the method parameter local.
#[tokio::test]
async fn parameter_property() {
    review(
        "typescript/parameter_property",
        &[
            Change(3, 3, &[Strike(22, "input"), Highlight(22, "channel")]),
            Keep(6, 6),
            Change(7, 7, &[Strike(16, "input"), Highlight(16, "channel")]),
        ],
    )
    .await;
}
