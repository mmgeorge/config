use crate::cache::{AnalysisBytes, AnalysisStore, AnalysisHandle, CacheLimits};
use crate::raw::RawDiff;
use crate::comparison::{Diff, DiffOptions, Location, MatchingMode, Relationship, Span, pipeline, state::ComparisonContext};
use crate::source::{Document, DocumentId, PairId};
use forge_syntax::source::SourceSide;
use forge_syntax::syntax::SyntaxLanguage;
use forge_syntax::workers::WorkBudget;
use std::path::{Path, Component};

/// Construct isolated, shared services for integration cases.
pub fn standalone(
    limits: CacheLimits,
    jobs: usize,
) -> (std::sync::Arc<crate::engine::DiffEngine>, std::sync::Arc<forge_syntax::syntax::SourceAnalysis>) {
    use forge_syntax::workers::{AnalysisPool, PoolLimits};
    use std::sync::Arc;
    let pool = Arc::new(AnalysisPool::new(PoolLimits { jobs, workers: jobs.min(4) }));
    let syntax = forge_syntax::syntax::SourceAnalysis::new(pool.clone());
    let cache = Arc::new(crate::cache::AnalysisStore::new(limits));
    (crate::engine::DiffEngine::new(cache, syntax.clone(), pool, jobs), syntax)
}

/// Publishes a precomputed test fixture with its measured retained capacities.
pub fn retain(diff: RawDiff) -> AnalysisHandle {
    let cache = AnalysisStore::new(CacheLimits::default());
    let reservation = cache.live(AnalysisBytes {
        source: diff.retained_source_bytes(),
        result: diff.retained_result_bytes(),
    }, 1).unwrap();
    let raw = AnalysisHandle::owned(diff, Some(reservation));
    let budget = WorkBudget::new(raw.retained_source_bytes(), None);
    let context = ComparisonContext {
        syntax: [None, None],
        budget: &budget,
        options: DiffOptions { mode: MatchingMode::Lines, ..Default::default() },
        pair: raw.source().as_ref().map(|_| DocumentId(0)),
    };
    let mut diff = pipeline::analyze(&context, raw).unwrap();
    diff.attach(None, false).unwrap();
    diff.handle(PairId(0)).unwrap()
}

#[derive(Debug)]
pub struct ComparisonFixture {
    pub before: String,
    pub after: String,
    pub expected: String,
    pub rows: String,
    pub language: Option<SyntaxLanguage>,
}

/// Read paired sources from a case directory, including their original terminators.
pub fn fixture(relative: &str) -> ComparisonFixture {
    assert!(Path::new(relative).components().all(|part| matches!(part, Component::Normal(_))));
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures").join(relative);
    let mut inputs = std::fs::read_dir(&root).unwrap().map(|entry| entry.unwrap().path())
        .filter(|path| path.file_stem().is_some_and(|stem| stem == "before"));
    let path = inputs.next().unwrap();
    assert!(inputs.next().is_none(), "ambiguous before file for {relative}");
    let after = root.join("after").with_extension(path.extension().unwrap());
    ComparisonFixture {
        before: std::fs::read_to_string(&path).unwrap(),
        after: std::fs::read_to_string(after).unwrap(),
        language: SyntaxLanguage::for_path(path.to_str().unwrap()),
        expected: std::fs::read_to_string(root.join("expected.diff")).unwrap(),
        rows: std::fs::read_to_string(root.join("expected.rows")).unwrap(),
    }
}

pub async fn compare_fixture(input: &ComparisonFixture) -> Diff {
    let (engine, _) = standalone(CacheLimits::default(), 2);
    let document = |text: &str| Document::from_text(text, input.language).unwrap();
    engine.compare_documents(document(&input.before), document(&input.after), DiffOptions::default()).await.unwrap()
}

pub fn assert_comparison(input: &ComparisonFixture, actual: &Diff) {
    let raw = actual.document(PairId(0)).unwrap();
    assert_eq!(raw.source().old().text(), input.before);
    assert_eq!(raw.source().new_side().text(), input.after);
    let (mut old, mut new) = (0, 0);
    for edit in raw.hunks() {
        assert_eq!(input.before[old..edit.old_bytes.start], input.after[new..edit.new_bytes.start]);
        old = edit.old_bytes.end;
        new = edit.new_bytes.end;
    }
    assert_eq!(input.before[old..], input.after[new..]);
    for (index, item) in actual.matches().iter().enumerate() {
        assert!((index + 1..=actual.matches().len()).contains(&item.subtree_end));
        for location in &actual.locations()[item.before.clone()] {
            assert_eq!(location.side, SourceSide::Old);
            assert!(input.before.get(location.bytes.clone()).is_some());
            assert!(actual.counterparts(location).next().is_some());
        }
        for location in &actual.locations()[item.after.clone()] {
            assert_eq!(location.side, SourceSide::New);
            assert!(input.after.get(location.bytes.clone()).is_some());
            assert!(actual.counterparts(location).next().is_some());
        }
    }
    let starts = |source: &str| std::iter::once(0).chain(source.match_indices('\n').map(|(i, _)| i+1)).collect::<Vec<_>>();
    let left = starts(&input.before);
    let right = starts(&input.after);
    let range = |field: &str, side| {
        if field == "-" { return None; }
        let (line, bytes) = field.split_once(':').unwrap();
        let (start, end) = bytes.split_once("..").unwrap();
        let (source, offsets) = if side == SourceSide::Old { (&input.before, &left) } else { (&input.after, &right) };
        let offset = offsets[line.parse::<usize>().unwrap()-1];
        let bytes = offset + start.parse::<usize>().unwrap()..offset + end.parse::<usize>().unwrap();
        assert!(source.get(bytes.clone()).is_some(), "invalid fixture coordinate {field}");
        Some(Location { side, document: DocumentId(0), bytes })
    };
    for line in input.expected.lines() {
        let mut record = line.split_whitespace();
        let action = record.next().unwrap();
        let a = range(record.next().unwrap(), SourceSide::Old);
        let b = range(record.next().unwrap(), SourceSide::New);
        assert!(record.next().is_none());
        match (action, a, b) {
            ("line" | "hide", Some(a), Some(b)) => {
                if action == "hide" {
                    assert_eq!(input.before[a.bytes.clone()], input.after[b.bytes.clone()]);
                }
                if !a.bytes.is_empty() && !b.bytes.is_empty() {
                    assert!(actual.counterparts(&a).any(|other| intersects(other, &b)), "{line}");
                }
            }
            ("insert", None, Some(b)) => assert!(actual.spans().iter().any(|span|
                matches!(span, Span::Added(x) if intersects(x, &b))), "{line}"),
            ("remove", Some(a), Some(_)) => assert!(actual.spans().iter().any(|span|
                matches!(span, Span::Removed(x, _) if intersects(x, &a))), "{line}"),
            ("extract", Some(a), Some(_)) => assert!(actual.relationships().iter().any(|link|
                matches!(link, Relationship::Extraction(x, _, _) if intersects(x, &a))), "{line}"),
            ("line", Some(a), None) => assert!(raw.hunks().iter().any(|edit| edit.old_bytes.contains(&a.bytes.start)), "{line}"),
            ("line", None, Some(b)) => assert!(raw.hunks().iter().any(|edit| edit.new_bytes.contains(&b.bytes.start)), "{line}"),
            _ => panic!("invalid comparison record {line}"),
        }
    }
}

fn intersects(a: &Location, b: &Location) -> bool {
    a.document == b.document && a.side == b.side &&
        (a.bytes == b.bytes || (a.bytes.start < b.bytes.end && b.bytes.start < a.bytes.end))
}
