//! Exercise complete documents through the same engine and source projection as Status.

mod fixture;

use std::sync::{Arc, Mutex};

use forge_buffer::{
    block::{BufferBlock, GapDirection, GapExpansion},
    document::BufferDocument,
    identity::{BlockId, DocumentId},
};
use forge_diff::{
    ChunkLimits, DiffVisibility, LineAnchor,
    cache::AnalysisStore,
    comparison::{Diff, Input, Relationship, Span},
    engine::DiffEngine,
    saved_source::{SavedDiffSource, SavedFileSource},
    source::{Document, PairId},
};
use forge_diff_view::{
    saved_projection::{SavedDiffProjection, SavedPatchPresentation},
    source_filter::SourceFilters,
    source_projection::SourceDiffProjection,
    view::{
        DiffViewOptions,
        projection::{ComparisonProjection, PageCursor},
    },
};
use forge_syntax::{
    profile::{Measurement, ProfileSink},
    source::SourceVersion,
    syntax::{HighlightedSource, ParseRequest, SourceAnalysis, SyntaxLanguage},
    workers::{AnalysisPool, PoolLimits, WorkBudget, WorkPriority},
};

use fixture::{Row, fixture};

const OLD: &str = include_str!("../../../forge-diff/tests/fixtures/text/changed_value/before.txt");
const NEW: &str = include_str!("../../../forge-diff/tests/fixtures/text/changed_value/after.txt");
const PAIR: PairId = PairId(0);

#[derive(Default)]
struct Measurements(Mutex<Vec<Measurement>>);

impl ProfileSink for Measurements {
    fn enabled(&self) -> bool {
        true
    }

    fn record(&self, measurement: Measurement) {
        self.0.lock().unwrap().push(measurement);
    }
}

struct Comparison {
    diff: Diff,
    before: Option<HighlightedSource>,
    after: Option<HighlightedSource>,
}

impl Comparison {
    fn view(&self) -> SourceDiffProjection {
        SourceDiffProjection::new(
            self.diff.handle(PAIR).unwrap(),
            self.before.clone(),
            self.after.clone(),
            Default::default(),
        )
    }

    fn combined(&self) -> SourceDiffProjection {
        self.view()
            .with_inline_replacements()
            .into_reconfigured(DiffViewOptions {
                compact_context: true,
                tree_sitter_diff: self.before.is_some(),
                ..Default::default()
            })
            .unwrap()
    }
}

struct Services {
    engine: Arc<DiffEngine>,
    syntax: Arc<SourceAnalysis>,
}

fn engine(profile: Arc<Measurements>) -> Services {
    let pool = Arc::new(AnalysisPool::new(PoolLimits { workers: 1, jobs: 2 }).with_profiler(profile));
    let syntax = SourceAnalysis::new(pool.clone());
    let engine = DiffEngine::new(
        Arc::new(AnalysisStore::new(Default::default())),
        syntax.clone(),
        pool,
        2,
    );
    Services { engine, syntax }
}

async fn compare(
    services: &Services,
    old: &str,
    new: &str,
    language: Option<SyntaxLanguage>,
) -> Comparison {
    let diff = services.engine.compare_documents(
        Document::from_text(old, language).unwrap(),
        Document::from_text(new, language).unwrap(),
        Default::default(),
    ).await.unwrap();
    let source = diff.document(PAIR).unwrap().source();
    let syntax = &services.syntax;
    let parse = |source: &SourceVersion| syntax.analyze(ParseRequest {
        source: source.clone(),
        language: language.unwrap(),
        priority: WorkPriority::Foreground,
        deadline: None,
    });
    let (before, after) = if language.is_some() {
        (Some(parse(source.old()).await.unwrap()), Some(parse(source.new_side()).await.unwrap()))
    } else {
        (None, None)
    };
    Comparison { diff, before, after }
}

fn frame(view: &mut SourceDiffProjection, limits: ChunkLimits) -> Vec<BufferBlock> {
    while view.more() {
        view.demand(limits).unwrap();
    }
    let blocks = view.render("source", |_, _| Ok(())).unwrap();
    BufferDocument::new(DocumentId("source-contract".into()), blocks.clone()).unwrap();
    blocks
}

fn one_row() -> ChunkLimits {
    ChunkLimits { rows: 1, ..Default::default() }
}

/// Reveal unchanged runs inside moved declarations before comparing the complete guide.
fn expanded_frame(view: &mut SourceDiffProjection, limits: ChunkLimits) -> Vec<BufferBlock> {
    let mut blocks = frame(view, limits);
    loop {
        let gaps = blocks.iter().flat_map(|block| &block.metadata.gaps);
        let mut hidden = 0;
        for gap in gaps {
            hidden += gap.remaining;
            view.expand_gap(&GapExpansion {
                id: gap.id.clone(),
                remaining: gap.remaining,
                direction: if gap.down { GapDirection::Down } else { GapDirection::Up },
            }).unwrap();
        }
        if hidden == 0 {
            return blocks;
        }
        blocks = frame(view, limits);
        let remaining: usize = blocks.iter().flat_map(|block| &block.metadata.gaps)
            .map(|gap| gap.remaining).sum();
        assert!(remaining < hidden, "expanding context did not reveal any source lines");
    }
}

/// Read visible coordinates and virtual text independently of the matching tables.
fn rows(blocks: &[BufferBlock], offset: usize) -> Vec<Row> {
    let mut result = Vec::new();
    for block in blocks {
        for gutter in &block.metadata.gutter {
            let columns = &gutter.chunk;
            if columns.len() != 6 {
                continue;
            }
            let line = |index: usize| columns[index].text.trim().parse::<usize>().ok().map(|n| n - offset);
            let (old, new) = (line(0), line(2));
            if old.is_none() && new.is_none() {
                continue;
            }
            let row = gutter.position.row;
            let text = block.text.row(row).unwrap();
            let kind = match columns[4].text.as_str() {
                " " => match columns[0].capture.as_str() {
                    "ForgeInlineModifyLineNr" => '~',
                    "ForgeInlineDeleteLineNr" => '-',
                    _ if columns[2].capture == "ForgeInlineAddLineNr" => '+',
                    _ if columns[2].capture == "ForgeInlineModifyLineNr" => '~',
                    _ => '=',
                },
                "+" => '+',
                "-" => '-',
                "~" => '~',
                other => panic!("unexpected marker {other}"),
            };
            let removed = block.metadata.gutter.iter()
                .filter(|g| g.position.row == row && g.chunk[0].capture == "ForgeInlineRemovedText")
                .map(|g| (g.position.column, g.chunk[0].text.clone()))
                .collect();
            let added = block.metadata.visible_decoration.iter()
                .filter(|d| d.range.start.row == row && matches!(d.capture.as_str(),
                    "ForgeInlineAddBg" | "ForgeModifyRange" | "ForgeInlineDeleteBg"))
                .map(|d| {
                    let start = d.range.start.column;
                    (start, text[start..d.range.end.column].to_owned())
                })
                .collect();
            result.push(Row { old, new, kind, text: text.into(), removed, added });
        }
    }
    result
}

fn assert_inverse(diff: &Diff, before: &str, after: &str) {
    let file = diff.document(PAIR).unwrap();
    let mut restored = after.to_owned();
    let mut applied = before.to_owned();
    for edit in file.hunks().iter().rev() {
        restored.replace_range(edit.new_bytes.clone(), &before[edit.old_bytes.clone()]);
        applied.replace_range(edit.old_bytes.clone(), &after[edit.new_bytes.clone()]);
    }
    assert_eq!(restored, before);
    assert_eq!(applied, after);
}

/// Compare order separately so one extra row does not obscure every later span mismatch.
fn row_mismatches(actual: &[Row], expected: &[Row]) -> Vec<String> {
    let mut errors = Vec::new();
    if actual.len() != expected.len() {
        errors.push(format!("expected {} rows, got {}", expected.len(), actual.len()));
    }
    // Every expected row claims exactly one new line or a standalone deletion.
    let key = |row: &Row| (row.new, row.old.filter(|_| row.new.is_none()));
    let mut by_line = std::collections::BTreeMap::new();
    for (index, row) in actual.iter().enumerate() {
        if let Some((_, previous)) = by_line.insert(key(row), (index, row)) {
            errors.push(format!("duplicate {previous:?} and {row:?}"));
        }
    }
    for (index, row) in expected.iter().enumerate() {
        let Some((position, found)) = by_line.remove(&key(row)) else {
            errors.push(format!("missing {row:?}"));
            continue;
        };
        let coordinates = (row.old, row.new);
        if position != index {
            errors.push(format!("{coordinates:?} expected position {}, got {}", index + 1, position + 1));
        }
        if (row.old, row.new, row.kind, &row.text) != (found.old, found.new, found.kind, &found.text) {
            errors.push(format!("expected {row:?}\n     got {found:?}"));
        } else if matches!(row.kind, '~' | '=') {
            if found.removed != row.removed {
                errors.push(format!("{coordinates:?} removed expected {:?}, got {:?}", row.removed, found.removed));
            }
            if found.added != row.added {
                errors.push(format!("{coordinates:?} added expected {:?}, got {:?}", row.added, found.added));
            }
        }
    }
    for (_, row) in by_line.into_values() {
        errors.push(format!("unexpected {row:?}"));
    }
    errors
}

async fn verify_case(case: &str) -> Diff {
    let case_data = fixture(case);
    let language = case_data.input.language;
    let engine = engine(Default::default());
    let comparison = compare(&engine, &case_data.input.before, &case_data.input.after, language).await;
    assert_inverse(&comparison.diff, &case_data.input.before, &case_data.input.after);
    let mut pages = Vec::new();
    for limits in [ChunkLimits::default(), one_row()] {
        let mut view = comparison.combined();
        let combined = expanded_frame(&mut view, limits);
        let visible: Vec<_> = rows(&combined, 0).into_iter().filter(|row| {
            row.old.is_some_and(|n| case_data.old_lines.contains(&n))
                || row.new.is_some_and(|n| case_data.new_lines.contains(&n))
                || row.kind != '='
        }).collect();
        let errors = row_mismatches(&visible, &case_data.rows);
        pages.push((limits, view, combined, errors));
    }
    if pages.iter().any(|(_, _, _, errors)| !errors.is_empty()) {
        let report = if pages[0].3 == pages[1].3 {
            format!("both page sizes\n{}", pages[0].3.join("\n"))
        } else {
            pages.iter().map(|(limits, _, _, errors)| {
                format!("page size {}\n{}", limits.rows, errors.join("\n"))
            }).collect::<Vec<_>>().join("\n")
        };
        let ranges: Vec<_> = comparison.diff.document(PAIR).unwrap().hunks().iter()
            .map(|h| (h.old_lines.clone(), h.new_lines.clone())).collect();
        panic!("{case} zero-based edits {ranges:?}\n{report}");
    }
    for (limits, mut view, combined, _) in pages {
        if let Some(row) = case_data.rows.iter().find(|r| r.kind == '~' && r.old.is_some()) {
            let old = row.old.unwrap();
            let new = row.new.unwrap();
            view.toggle_replacement(new - 1).unwrap();
            let split = rows(&frame(&mut view, limits), 0);
            let original = case_data.input.before.lines().nth(old - 1).unwrap();
            assert!(split.iter().any(|r| r.old == Some(old) && r.new.is_none() && r.text == original));
            assert!(split.iter().any(|r| r.new == Some(new) && r.old.is_none() && r.text == row.text));
            view.toggle_replacement(new - 1).unwrap();
            assert_eq!(frame(&mut view, limits), combined, "{case} after recombination");
        }
    }
    forge_diff::test_support::assert_comparison(&case_data.input, &comparison.diff);
    comparison.diff
}

#[tokio::test]
async fn fixtures_cover_every_changed_line() {
    fixture::verify_index();
}

#[tokio::test]
async fn single_value_replacement() {
    let comparison = compare(&engine(Default::default()), OLD, NEW, None).await;
    let mut view = comparison.combined();
    let combined = frame(&mut view, Default::default());
    let actual = rows(&combined, 0);
    assert_eq!(actual.len(), 3);
    assert_eq!(actual[1], Row {
        old: Some(2),
        new: Some(2),
        kind: '~',
        text: "color = green".into(),
        removed: vec![(8, "blue".into())],
        added: vec![(8, "green".into())],
    });
    let anchor = combined.iter().find(|b| b.text.row(0) == Some("color = green"))
        .unwrap().metadata.source_anchor.as_ref().unwrap();
    assert_eq!((&anchor.before, &anchor.after), (&Some(1..2), &Some(1..2)));
    view.toggle_replacement(1).unwrap();
    let split = rows(&frame(&mut view, one_row()), 0);
    assert_eq!(split.iter().map(|r| (r.old, r.new, r.text.as_str())).collect::<Vec<_>>(), [
        (Some(1), Some(1), "before"),
        (Some(2), None, "color = blue"),
        (None, Some(2), "color = green"),
        (Some(3), Some(3), "after"),
    ]);
    view.toggle_replacement(1).unwrap();
    assert_eq!(frame(&mut view, one_row()), combined);
    assert_inverse(&comparison.diff, OLD, NEW);
}

#[tokio::test]
async fn equivalent_inputs_share_projection() {
    let services = engine(Default::default());
    let comparison = compare(&services, OLD, NEW, None).await;
    let source = comparison.diff.document(PAIR).unwrap().source();
    // Captured suggestions always include three lines of context on each side.
    let options = DiffViewOptions { compact_context: true, ..Default::default() };
    let mut view = comparison.view().into_reconfigured(options).unwrap();
    let ordinary = rows(&frame(&mut view, one_row()), 0);
    assert!(ordinary.iter().any(|row| row.text == "color = green"));

    let anchored = DiffEngine::analyze_inline(
        Input::Anchored(source.as_ref(), &[LineAnchor { old: 1, new: 1 }]),
        &WorkBudget::new(OLD.len() + NEW.len(), None),
    ).unwrap();
    let mut review = SourceDiffProjection::new(
        anchored.handle(PAIR).unwrap(), None, None, Default::default(),
    ).into_reconfigured(options).unwrap();
    assert_eq!(rows(&frame(&mut review, Default::default()), 0), ordinary);

    let mut suggestion = ComparisonProjection::new(
        BlockId("captured".into()), source.clone(), 40,
    ).unwrap();
    let mut blocks = Vec::new();
    while suggestion.more() {
        blocks.extend(suggestion.prepare(one_row()).unwrap().unwrap());
    }
    assert_eq!(rows(&blocks, 40), ordinary);

    let patch = concat!(
        "diff --git a/color.txt b/color.txt\n",
        "--- a/color.txt\n+++ b/color.txt\n",
        "@@ -1,3 +1,3 @@\n before\n-color = blue\n+color = green\n after\n",
    );
    let mut saved = SavedDiffProjection::new(
        SavedDiffSource {
            text: Arc::new(patch.into()),
            file: vec![SavedFileSource {
                old_path: Some("color.txt".into()),
                new_path: Some("color.txt".into()),
                source: Ok(source.clone()),
            }],
            diagnostic: None,
        },
        SavedPatchPresentation::Hunks,
    ).unwrap().into_reconfigured(options, Default::default()).unwrap();
    let key = saved.key_for_path("color.txt").unwrap().to_owned();
    let analysis = saved.analyze_file(
        &key, &services.engine, &services.syntax, WorkPriority::Foreground,
    ).await.unwrap().unwrap();
    saved.install(&key, analysis.projection, analysis.diagnostic).unwrap();
    saved.demand(&key, Default::default()).unwrap();
    assert_eq!(rows(&saved.render("saved").unwrap().block, 0), ordinary);
}

#[tokio::test]
async fn presentation_controls_do_not_change_analysis() {
    let case_data = fixture("follow_reflowed_reducer_and_extracted_handoffs");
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
    let case_data = fixture("pair_shortened_guard_and_distant_push");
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
async fn append_markdown_tables_as_literal_text() {
    verify_case("append_markdown_tables_as_literal_text").await;
}

#[tokio::test]
async fn follow_hoisted_weight_and_moved_tiebreaker() {
    verify_case("follow_hoisted_weight_and_moved_tiebreaker").await;
}

#[tokio::test]
async fn pair_shortened_guard_and_distant_push() {
    verify_case("pair_shortened_guard_and_distant_push").await;
}

#[tokio::test]
async fn match_scoped_skus_and_reject_duplicate_departures() {
    verify_case("match_scoped_skus_and_reject_duplicate_departures").await;
}

#[tokio::test]
async fn follow_swapped_charges_through_competing_declarations() {
    verify_case("follow_swapped_charges_through_competing_declarations").await;
}

#[tokio::test]
async fn add_fields_in_their_owning_types() {
    verify_case("add_fields_in_their_owning_types").await;
}

#[tokio::test]
async fn track_moved_ledger_and_extracted_loops_across_pages() {
    verify_case("track_moved_ledger_and_extracted_loops_across_pages").await;
}

#[tokio::test]
async fn follow_reflowed_reducer_and_extracted_handoffs() {
    verify_case("follow_reflowed_reducer_and_extracted_handoffs").await;
}

#[tokio::test]
async fn align_taxable_weights_and_assignment_loop() {
    verify_case("align_taxable_weights_and_assignment_loop").await;
}

#[tokio::test]
async fn keep_distinct_campaigns_unpaired() {
    verify_case("keep_distinct_campaigns_unpaired").await;
}

#[tokio::test]
async fn find_fingerprint_after_competing_bindings() {
    verify_case("find_fingerprint_after_competing_bindings").await;
}

#[tokio::test]
async fn match_reordered_policies_and_wrapped_fee() {
    verify_case("match_reordered_policies_and_wrapped_fee").await;
}

#[tokio::test]
async fn match_unicode_lanes_within_each_zone() {
    verify_case("match_unicode_lanes_within_each_zone").await;
}

#[tokio::test]
async fn hide_unchanged_disposal_method_after_move() {
    verify_case("hide_unchanged_disposal_method_after_move").await;
}

#[tokio::test]
async fn change_tax_rate_inside_function() {
    let diff = verify_case("change_tax_rate_inside_function").await;
    let source = diff.document(PAIR).unwrap().source();
    let spans = diff.spans();
    assert!(spans.iter().any(|span| matches!(span, Span::Removed(loc, Some(anchor))
        if &source.old().text()[loc.bytes.clone()] == "70" && anchor.bytes.is_empty())));
    assert!(spans.iter().any(|span| matches!(span, Span::Added(loc)
        if &source.new_side().text()[loc.bytes.clone()] == "90")));
}

#[tokio::test]
async fn rename_function_and_keep_caller() {
    let diff = verify_case("rename_function_and_keep_caller").await;
    let source = diff.document(PAIR).unwrap().source();
    let before = source.old().text();
    let after = source.new_side().text();
    assert!(diff.relationships().iter().any(|link| {
        matches!(link, Relationship::Rename(old, new, refs)
            if &before[old.bytes.clone()] == "foo"
                && &after[new.bytes.clone()] == "baz"
                && refs.len() == 1
                && before[refs[0].0.bytes.start..].starts_with("foo(count)")
                && after[refs[0].1.bytes.start..].starts_with("baz(count)"))
    }));
}
