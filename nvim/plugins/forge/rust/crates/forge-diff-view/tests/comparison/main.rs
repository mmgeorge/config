//! Exercise complete documents through the same engine and source projection as Status.

mod bash;
mod c;
mod cases;
mod common_lisp;
mod continuity;
mod cpp;
mod csharp;
mod css;
mod cue;
mod dart;
mod fixture;
mod glsl;
mod go;
mod hlsl;
mod html;
mod inline;
mod java;
mod javascript;
mod json;
mod jsx;
mod kotlin;
mod lua;
mod markdown;
mod movement;
mod mutations;
mod nushell;
mod ownership;
mod powershell;
mod python;
mod r;
mod recovery;
mod resilience;
mod rust;
mod scope;
mod slang;
mod sql;
mod swift;
mod text;
mod toml;
mod transfers;
mod tsx;
mod typescript;
mod vue;
mod wgsl;
mod yaml;
mod zsh;

use std::sync::{Arc, Mutex};

use forge_buffer::{
    block::{BufferBlock, GapDirection, GapExpansion},
    document::BufferDocument,
    identity::DocumentId,
};
use forge_diff::{
    ChunkLimits,
    cache::AnalysisStore,
    comparison::Diff,
    engine::DiffEngine,
    source::{Document, PairId},
    test_support::assert_inverse,
};
use forge_diff_view::{source_projection::SourceDiffProjection, view::DiffViewOptions};
use forge_syntax::{
    profile::{Measurement, ProfileSink},
    source::SourceVersion,
    syntax::{HighlightedSource, ParseRequest, SourceAnalysis, SyntaxLanguage},
    workers::{AnalysisPool, PoolLimits, WorkPriority},
};

use fixture::{Row, fixture};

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
    let pool = Arc::new(
        AnalysisPool::new(PoolLimits {
            workers: 1,
            jobs: 2,
        })
        .with_profiler(profile),
    );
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
    let diff = services
        .engine
        .compare_documents(
            Document::from_text(old, language).unwrap(),
            Document::from_text(new, language).unwrap(),
            Default::default(),
        )
        .await
        .unwrap();
    let source = diff.document(PAIR).unwrap().source();
    let syntax = &services.syntax;
    let parse = |source: &SourceVersion| {
        syntax.analyze(ParseRequest {
            source: source.clone(),
            language: language.unwrap(),
            priority: WorkPriority::Foreground,
            deadline: None,
        })
    };
    let (before, after) = if language.is_some() {
        (
            Some(parse(source.old()).await.unwrap()),
            Some(parse(source.new_side()).await.unwrap()),
        )
    } else {
        (None, None)
    };
    Comparison {
        diff,
        before,
        after,
    }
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
    ChunkLimits {
        rows: 1,
        ..Default::default()
    }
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
                direction: if gap.down {
                    GapDirection::Down
                } else {
                    GapDirection::Up
                },
            })
            .unwrap();
        }
        if hidden == 0 {
            return blocks;
        }
        blocks = frame(view, limits);
        let remaining: usize = blocks
            .iter()
            .flat_map(|block| &block.metadata.gaps)
            .map(|gap| gap.remaining)
            .sum();
        assert!(
            remaining < hidden,
            "expanding context did not reveal any source lines"
        );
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
            let line = |index: usize| {
                columns[index]
                    .text
                    .trim()
                    .parse::<usize>()
                    .ok()
                    .map(|n| n - offset)
            };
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
            let removed = block
                .metadata
                .gutter
                .iter()
                .filter(|g| g.position.row == row && g.chunk[0].capture == "ForgeInlineRemovedText")
                .map(|g| (g.position.column, g.chunk[0].text.clone()))
                .collect();
            let added = block
                .metadata
                .visible_decoration
                .iter()
                .filter(|d| {
                    d.range.start.row == row
                        && matches!(
                            d.capture.as_str(),
                            "ForgeInlineAddBg" | "ForgeModifyRange" | "ForgeInlineDeleteBg"
                        )
                })
                .map(|d| {
                    let start = d.range.start.column;
                    (start, text[start..d.range.end.column].to_owned())
                })
                .collect();
            result.push(Row {
                old,
                new,
                kind,
                text: text.into(),
                removed,
                added,
            });
        }
    }
    result
}

/// Compare order separately so one extra row does not obscure every later span mismatch.
fn row_mismatches(actual: &[Row], expected: &[Row]) -> Vec<String> {
    let mut errors = Vec::new();
    if actual.len() != expected.len() {
        errors.push(format!(
            "expected {} rows, got {}",
            expected.len(),
            actual.len()
        ));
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
            errors.push(format!(
                "{coordinates:?} expected position {}, got {}",
                index + 1,
                position + 1
            ));
        }
        if (row.old, row.new, row.kind, &row.text)
            != (found.old, found.new, found.kind, &found.text)
        {
            errors.push(format!("expected {row:?}\n     got {found:?}"));
        } else if matches!(row.kind, '~' | '=') {
            if found.removed != row.removed {
                errors.push(format!(
                    "{coordinates:?} removed expected {:?}, got {:?}",
                    row.removed, found.removed
                ));
            }
            if found.added != row.added {
                errors.push(format!(
                    "{coordinates:?} added expected {:?}, got {:?}",
                    row.added, found.added
                ));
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
    let comparison = compare(
        &engine,
        &case_data.input.before,
        &case_data.input.after,
        language,
    )
    .await;
    assert_inverse(
        &comparison.diff,
        &case_data.input.before,
        &case_data.input.after,
    );
    let mut pages = Vec::new();
    for limits in [ChunkLimits::default(), one_row()] {
        let mut view = comparison.combined();
        let combined = expanded_frame(&mut view, limits);
        let visible: Vec<_> = rows(&combined, 0)
            .into_iter()
            .filter(|row| {
                row.old.is_some_and(|n| case_data.old_lines.contains(&n))
                    || row.new.is_some_and(|n| case_data.new_lines.contains(&n))
                    || row.kind != '='
            })
            .collect();
        let errors = row_mismatches(&visible, &case_data.rows);
        pages.push((limits, view, combined, errors));
    }
    if pages.iter().any(|(_, _, _, errors)| !errors.is_empty()) {
        let report = if pages[0].3 == pages[1].3 {
            format!("both page sizes\n{}", pages[0].3.join("\n"))
        } else {
            pages
                .iter()
                .map(|(limits, _, _, errors)| {
                    format!("page size {}\n{}", limits.rows, errors.join("\n"))
                })
                .collect::<Vec<_>>()
                .join("\n")
        };
        let ranges: Vec<_> = comparison
            .diff
            .document(PAIR)
            .unwrap()
            .hunks()
            .iter()
            .map(|h| (h.old_lines.clone(), h.new_lines.clone()))
            .collect();
        panic!("{case} zero-based edits {ranges:?}\n{report}");
    }
    for (limits, mut view, combined, _) in pages {
        if let Some(row) = case_data
            .rows
            .iter()
            .find(|r| r.kind == '~' && r.old.is_some())
        {
            let old = row.old.unwrap();
            let new = row.new.unwrap();
            view.toggle_replacement(new - 1).unwrap();
            let split = rows(&frame(&mut view, limits), 0);
            let original = case_data.input.before.lines().nth(old - 1).unwrap();
            assert!(
                split
                    .iter()
                    .any(|r| r.old == Some(old) && r.new.is_none() && r.text == original)
            );
            assert!(
                split
                    .iter()
                    .any(|r| r.new == Some(new) && r.old.is_none() && r.text == row.text)
            );
            view.toggle_replacement(new - 1).unwrap();
            assert_eq!(
                frame(&mut view, limits),
                combined,
                "{case} after recombination"
            );
        }
    }
    forge_diff::test_support::assert_comparison(
        &case_data.input,
        &comparison.diff,
        &case_data.expected,
    );
    comparison.diff
}

#[tokio::test]
async fn fixtures_cover_every_changed_line() {
    fixture::verify_index();
}
