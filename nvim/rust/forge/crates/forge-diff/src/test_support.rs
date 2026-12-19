use crate::cache::{AnalysisBytes, AnalysisStore, AnalysisHandle, CacheLimits};
use crate::raw::RawDiff;
use crate::edit::{EditDirection, EditSelection};
use crate::comparison::{Diff, DiffOptions, Location, MatchingMode, Relationship, Span, pipeline, state::ComparisonContext};
use crate::source::{Document, DocumentId, PairId};
use forge_syntax::source::SourceSide;
use forge_syntax::syntax::SyntaxLanguage;
use forge_syntax::workers::WorkBudget;
use std::fs;
use std::path::{Component, Path, PathBuf};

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
        engine: None,
        container: None,
        syntax: [None, None],
        budget: &budget,
        options: DiffOptions { mode: MatchingMode::Lines, ..Default::default() },
        pair: raw.source().as_ref().map(|_| DocumentId(0)),
    };
    let mut diff = pipeline::analyze(&context, raw).unwrap();
    diff.attach(None, false).unwrap();
    diff.handle(PairId(0)).unwrap()
}

/// A source pair independent of any reviewed presentation expectations.
#[derive(Debug)]
pub struct ComparisonFixture {
    pub before: String,
    pub after: String,
    pub language: Option<SyntaxLanguage>,
}

/// Resolve a path under the single-file fixtures from any test consumer.
pub fn fixture_path(relative: &str) -> PathBuf {
    assert!(Path::new(relative).components().all(|part| matches!(part, Component::Normal(_))));
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/single_file").join(relative)
}

/// Native project snapshots grouped by language and behavior.
pub fn multi_file_root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/multi_file")
}

/// Discover language folders for the test runner and profiling examples.
pub fn fixture_languages() -> Vec<String> {
    directories("").into_iter().filter(|name| !directories(name).is_empty()).collect()
}

fn directories(language: &str) -> Vec<String> {
    let mut cases = Vec::new();
    for entry in fs::read_dir(fixture_path(language)).unwrap() {
        let entry = entry.unwrap();
        // Git leaves empty directories behind after a fixture rename. A nonempty
        // directory still has to supply both snapshots, even if one file is missing.
        if entry.file_type().unwrap().is_dir() && fs::read_dir(entry.path()).unwrap().next().is_some() {
            cases.push(entry.file_name().into_string().unwrap());
        }
    }
    cases.sort_unstable();
    cases
}

/// Discover cases in a stable order, reading each pair only when visited.
pub fn fixtures(language: &str) -> impl Iterator<Item = (String, ComparisonFixture)> + '_ {
    let cases = directories(language);
    assert!(!cases.is_empty(), "no fixture directories for {language}");
    cases.into_iter().map(move |name| {
        let input = fixture(&format!("{language}/{name}"));
        (name, input)
    })
}

/// Read exactly one case.before and case.after with matching extensions and original terminators.
pub fn fixture(relative: &str) -> ComparisonFixture {
    let root = fixture_path(relative);
    let mut before = None;
    let mut after = None;
    for entry in fs::read_dir(&root).unwrap() {
        let path = entry.unwrap().path();
        let slot = match path.file_stem().and_then(|stem| stem.to_str()) {
            Some("case.before") => &mut before,
            Some("case.after") => &mut after,
            _ => continue,
        };
        assert!(slot.is_none(), "duplicate fixture side in {relative}: {path:?}");
        *slot = Some(path);
    }
    let before = before.unwrap_or_else(|| panic!("missing case.before in {relative}"));
    let after = after.unwrap_or_else(|| panic!("missing case.after in {relative}"));
    assert_eq!(before.extension(), after.extension(), "mismatched extensions in {relative}");
    ComparisonFixture {
        language: SyntaxLanguage::for_path(before.to_str().unwrap()),
        before: fs::read_to_string(&before).unwrap_or_else(|error| panic!("{before:?}: {error}")),
        after: fs::read_to_string(&after).unwrap_or_else(|error| panic!("{after:?}: {error}")),
    }
}

impl ComparisonFixture {
    /// Compare both sources through the same service as the other cases in this suite.
    pub async fn compare(&self, engine: &std::sync::Arc<crate::engine::DiffEngine>) -> Diff {
        let document = |text: &str| Document::from_text(text, self.language).unwrap();
        engine.compare_documents(document(&self.before), document(&self.after), DiffOptions::default()).await.unwrap()
    }
}

/// Apply raw edits in both directions without translating byte offsets to lines.
pub fn assert_inverse(diff: &Diff, before: &str, after: &str) {
    assert_source_ranges(diff, before, after);
    let file = diff.document(PairId(0)).unwrap();
    assert_eq!(file.source().old().bytes(), before.as_bytes());
    assert_eq!(file.source().new_side().bytes(), after.as_bytes());
    if before == after {
        assert!(file.hunks().is_empty());
        return;
    }
    let all: Vec<_> = file.hunks().iter().map(|hunk| hunk.id).collect();
    assert!(!all.is_empty());
    for (direction, expected) in [(EditDirection::Forward, after), (EditDirection::Reverse, before)] {
        let selection = EditSelection::capture(file, &all, direction).unwrap();
        assert_eq!(selection.apply().unwrap().after().bytes(), expected.as_bytes());
    }
}

// Raw edits can round-trip even when a bad token or relationship range would
// crash a consumer. Check both source partitions independently of display order.
fn assert_source_ranges(diff: &Diff, before: &str, after: &str) {
    use SourceSide::{New, Old};
    let check = |location: &Location, side| {
        assert_eq!(location.side, side);
        let source = if side == Old { before } else { after };
        assert!(source.get(location.bytes.clone()).is_some(), "{location:?}");
    };
    for (index, item) in diff.matches().iter().enumerate() {
        assert!((index + 1..=diff.matches().len()).contains(&item.subtree_end));
        for (range, side) in [(&item.before, Old), (&item.after, New)] {
            for location in &diff.locations()[range.clone()] {
                check(location, side);
            }
        }
    }
    for link in diff.relationships() {
        match link {
            Relationship::Move(from, to) => {
                check(from, Old);
                check(to, New);
            }
            Relationship::Rename(from, to, uses) => {
                check(from, Old);
                check(to, New);
                for (old, new) in uses.iter() {
                    check(old, Old);
                    check(new, New);
                }
            }
            Relationship::Extraction(source, helper, call) => {
                check(source, Old);
                check(helper, New);
                check(call, New);
            }
        }
    }
    let mut left = Vec::new();
    let mut right = Vec::new();
    for span in diff.spans() {
        match span {
            Span::Retained(old, new) => {
                check(old, Old);
                check(new, New);
                assert_eq!(before[old.bytes.clone()], after[new.bytes.clone()]);
                left.push(old.bytes.clone());
                right.push(new.bytes.clone());
            }
            Span::Removed(old, anchor) => {
                check(old, Old);
                if let Some(point) = anchor {
                    check(point, New);
                    assert!(point.bytes.is_empty());
                }
                left.push(old.bytes.clone());
            }
            Span::Added(new) => {
                check(new, New);
                right.push(new.bytes.clone());
            }
        }
    }
    for (mut ranges, length) in [(left, before.len()), (right, after.len())] {
        ranges.sort_unstable_by_key(|range| (range.start, range.end));
        let mut end = 0;
        for range in ranges {
            assert_eq!(range.start, end, "missing or double-counted bytes at {range:?}");
            end = range.end;
        }
        assert_eq!(end, length);
    }
}

/// Verify the reviewed comparison records independently of rendered rows.
pub fn assert_comparison(input: &ComparisonFixture, actual: &Diff, expected: &str) {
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
    for item in actual.matches() {
        for location in &actual.locations()[item.before.clone()] {
            assert!(actual.counterparts(location).next().is_some());
        }
        for location in &actual.locations()[item.after.clone()] {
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
    for line in expected.lines() {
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
