use crate::cache::{AnalysisHandle, AnalysisStore, CacheLimits};
use crate::comparison::{
    ComparisonError, Diff, DiffOptions, Location, MatchingMode, Relationship, Span, pipeline,
    state::ComparisonContext,
};
use crate::edit::{EditDirection, EditSelection};
use crate::engine::DiffEngine;
use crate::intraline::LineComparison;
use crate::raw::RawDiff;
use crate::source::{Document, DocumentId, DocumentPair, PairId, Snapshot};
use forge_syntax::source::{SourceSide, SourceVersion};
use forge_syntax::syntax::{ParsedSource, RenameReferences, SyntaxLanguage};
use forge_syntax::workers::{WorkBudget, WorkPriority};
use std::collections::BTreeMap;
use std::fs;
use std::ops::Range;
use std::path::{Component, Path, PathBuf};

/// Construct isolated, shared services for integration cases.
pub fn standalone(
    limits: CacheLimits,
    jobs: usize,
) -> (
    std::sync::Arc<crate::engine::DiffEngine>,
    std::sync::Arc<forge_syntax::syntax::SourceAnalysis>,
) {
    use forge_syntax::workers::{AnalysisPool, PoolLimits};
    use std::sync::Arc;
    let pool = Arc::new(AnalysisPool::new(PoolLimits {
        jobs,
        workers: jobs.min(4),
    }));
    let syntax = forge_syntax::syntax::SourceAnalysis::new(pool.clone());
    let cache = Arc::new(crate::cache::AnalysisStore::new(limits));
    (
        crate::engine::DiffEngine::new(cache, syntax.clone(), pool),
        syntax,
    )
}

/// Compare one captured pair through the engine's ordinary snapshot request.
pub async fn compare_documents(
    engine: &std::sync::Arc<DiffEngine>,
    before: Document,
    after: Document,
    options: DiffOptions,
) -> Result<Diff, ComparisonError> {
    let id = DocumentId(0);
    engine
        .prepare(
            Snapshot::new(vec![(id, before)])?,
            Snapshot::new(vec![(id, after)])?,
            vec![(PairId(0), DocumentPair::Both(id, id))],
            options,
        )?
        .analyze(&[PairId(0)], WorkPriority::Visible)
        .await
}

/// Get the file pairs covered by a result.
pub fn scope(diff: &Diff) -> &BTreeMap<PairId, DocumentPair> {
    &diff.membership
}

/// Find what the rendered rows, retained text and displaced links pair with a source range.
pub fn counterparts(diff: &Diff, source: &Location) -> Vec<Location> {
    let mut partners = Vec::new();
    for span in diff.spans() {
        if let Span::Retained(old, new) = span {
            partners.extend(retained_partner(old, new, source));
        }
    }
    for (old, new) in row_pairs(diff, source.document) {
        partners.extend(linked(&old, &new, source).cloned());
    }
    for relationship in diff.relationships() {
        match relationship {
            Relationship::Move(old, new) | Relationship::Rename(old, new) => {
                partners.extend(linked(old, new, source).cloned());
            }
            Relationship::Extraction(old, helper, call) => {
                partners.extend(linked(old, helper, source).cloned());
                partners.extend(linked(old, call, source).cloned());
            }
        }
    }
    partners
}

/// Translate the shared part of a source range across identical text.
fn retained_partner(old: &Location, new: &Location, source: &Location) -> Option<Location> {
    let (from, to) = match source.side {
        SourceSide::Old => (old, new),
        SourceSide::New => (new, old),
    };
    if !overlaps(from, source) {
        return None;
    }
    let translate = |byte: usize| {
        to.bytes.start + byte.clamp(from.bytes.start, from.bytes.end) - from.bytes.start
    };
    Some(Location {
        bytes: translate(source.bytes.start)..translate(source.bytes.end),
        ..to.clone()
    })
}

/// Read the source line pairs that the published rows show for one document.
fn row_pairs(diff: &Diff, document: DocumentId) -> Vec<(Location, Location)> {
    let mut pairs = Vec::new();
    for (id, handle) in diff.files.iter() {
        let DocumentPair::Both(before, after) = diff.membership[id] else {
            continue;
        };
        if before != document && after != document {
            continue;
        }
        let starts = [handle.source().old(), handle.source().new_side()]
            .map(|source| line_starts(source.text()));
        let locate = |side: SourceSide, lines: &Range<usize>| {
            let (starts, document) = match side {
                SourceSide::Old => (&starts[0], before),
                SourceSide::New => (&starts[1], after),
            };
            Location {
                side,
                document,
                bytes: starts[lines.start]..starts[lines.end],
            }
        };
        pairs.extend(
            line_pairs(handle)
                .iter()
                .map(|(old, new)| (locate(SourceSide::Old, old), locate(SourceSide::New, new))),
        );
    }
    pairs
}

/// List the paired lines of every hunk, moved comment and extraction, whatever their order.
pub fn line_pairs(handle: &AnalysisHandle) -> Vec<(Range<usize>, Range<usize>)> {
    let mut pairs = Vec::new();
    for (index, hunk) in handle.hunks().iter().enumerate() {
        for hide_renames in [false, true] {
            let Some(rows) = handle.structural_rows(index, hide_renames) else {
                continue;
            };
            for (line, row) in hunk.new_lines.clone().zip(&rows[hunk.old_lines.len()..]) {
                collect_pairs(&mut pairs, line, row);
            }
        }
        if handle.structural_rows(index, false).is_none()
            && let Some(replacement) = handle.replacement(index)
        {
            for pair in &replacement.pairs {
                let old = hunk.old_lines.start + pair.old;
                let new = hunk.new_lines.start + pair.new;
                pairs.push((old..old + 1, new..new + 1));
            }
        }
        for line in hunk.new_lines.clone() {
            if let Some(row) = handle.moved_comment(line) {
                collect_pairs(&mut pairs, line, row);
            }
        }
    }
    for extraction in handle.extractions() {
        collect_pairs(&mut pairs, extraction.call, &extraction.replacement);
        for (&line, row) in &extraction.moved {
            collect_pairs(&mut pairs, line, row);
        }
    }
    pairs
}

fn collect_pairs(pairs: &mut Vec<(Range<usize>, Range<usize>)>, line: usize, row: &LineComparison) {
    let removed = row.inline.iter().flatten().filter_map(|part| part.old_line);
    for old in row.counterpart.into_iter().chain(removed) {
        pairs.push((old..old + 1, line..line + 1));
    }
    if let Some(unit) = &row.structural
        && !unit.old.is_empty()
        && !unit.new.is_empty()
    {
        pairs.push((unit.old.clone(), unit.new.clone()));
    }
}

/// Start of every line, followed by the end of the text.
fn line_starts(text: &str) -> Vec<usize> {
    let mut starts = vec![0];
    starts.extend(text.match_indices('\n').map(|(index, _)| index + 1));
    starts.push(text.len());
    starts
}

fn linked<'a>(a: &'a Location, b: &'a Location, source: &Location) -> Option<&'a Location> {
    if overlaps(a, source) {
        return Some(b);
    }
    overlaps(b, source).then_some(a)
}

fn overlaps(a: &Location, b: &Location) -> bool {
    a.side == b.side
        && a.document == b.document
        && (a.bytes == b.bytes
            || (a.bytes.start < b.bytes.end && b.bytes.start < a.bytes.end)
            || (b.bytes.is_empty() && a.bytes.contains(&b.bytes.start)))
}

/// One resolved binding rename and the changed uses that follow it.
#[derive(Debug)]
pub struct Rename {
    pub from: Location,
    pub to: Location,
    pub uses: Vec<(Location, Location)>,
}

/// Resolve the renames that decide which rows a handle can hide, for a single-file result.
pub fn renames(diff: &Diff) -> Vec<Rename> {
    let handle = diff.handle(PairId(0)).unwrap();
    let [Some(old), Some(new)] = handle.decisions().unwrap().languages else {
        return Vec::new();
    };
    let budget = WorkBudget::new(None);
    let parse = |source: &SourceVersion, language| {
        ParsedSource::standalone(source.clone(), language, &budget).unwrap()
    };
    let before = parse(handle.source().old(), old);
    let after = parse(handle.source().new_side(), new);
    let owners: Vec<_> = handle
        .hunks()
        .iter()
        .filter(|hunk| !hunk.old_bytes.is_empty())
        .map(|hunk| hunk.old_bytes.clone())
        .collect();
    if owners.is_empty() {
        return Vec::new();
    }
    let references = RenameReferences::between(&before, &after, &owners, &budget).unwrap();
    let old_uses = rename_uses(&handle, &references, SourceSide::Old);
    let new_uses = rename_uses(&handle, &references, SourceSide::New);
    references
        .declarations()
        .filter_map(|(from, to)| {
            let left: Vec<_> = old_uses.iter().filter(|u| u.0 == from.start).collect();
            let right: Vec<_> = new_uses.iter().filter(|u| u.0 == from.start).collect();
            if left.is_empty() || left.len() != right.len() {
                return None;
            }
            Some(Rename {
                from: canonical(SourceSide::Old, from.clone()),
                to: canonical(SourceSide::New, to.clone()),
                uses: pair_uses(&left, &right),
            })
        })
        .collect()
}

/// Declaration, line text with renamed names replaced, position on that line, and range.
type RenameUse = (usize, String, usize, Location);

fn rename_uses(
    handle: &AnalysisHandle,
    references: &RenameReferences,
    side: SourceSide,
) -> Vec<RenameUse> {
    let text = handle.source().side(side).unwrap().text();
    let starts = line_starts(text);
    let mut uses = Vec::new();
    for hunk in handle.hunks() {
        let lines = match side {
            SourceSide::Old => hunk.old_lines.clone(),
            SourceSide::New => hunk.new_lines.clone(),
        };
        for line in lines {
            let start = starts[line];
            let row = references.line(side, line);
            let mut shape = text[start..starts[line + 1]].to_owned();
            for usage in row.iter().rev() {
                shape.replace_range(usage.columns.clone(), &format!("_{}", usage.declaration));
            }
            for (ordinal, usage) in row.iter().enumerate() {
                let bytes = start + usage.columns.start..start + usage.columns.end;
                uses.push((
                    usage.declaration,
                    shape.clone(),
                    ordinal,
                    canonical(side, bytes),
                ));
            }
        }
    }
    uses
}

/// Pair repeated uses only through unique corresponding lines, because calls can be reordered.
fn pair_uses(left: &[&RenameUse], right: &[&RenameUse]) -> Vec<(Location, Location)> {
    if let ([old], [new]) = (left, right) {
        return vec![(old.3.clone(), new.3.clone())];
    }
    left.iter()
        .filter_map(|old| {
            let mut partners = right
                .iter()
                .filter(|new| (&new.1, new.2) == (&old.1, old.2));
            let partner = partners.next()?;
            partners
                .next()
                .is_none()
                .then(|| (old.3.clone(), partner.3.clone()))
        })
        .collect()
}

fn canonical(side: SourceSide, bytes: Range<usize>) -> Location {
    Location {
        side,
        document: DocumentId(0),
        bytes,
    }
}

/// Require that no move, extraction or rename explains a single-file change.
pub fn assert_unlinked(diff: &Diff) {
    assert!(
        diff.relationships().is_empty(),
        "{:?}",
        diff.relationships()
    );
    let renames = renames(diff);
    assert!(renames.is_empty(), "{renames:?}");
}

/// Publishes a precomputed test fixture with its measured retained capacities.
pub fn retain(diff: RawDiff) -> AnalysisHandle {
    let cache = AnalysisStore::new(CacheLimits::default());
    let reservation = cache.charge_raw(&diff);
    let raw = AnalysisHandle::owned(diff, Some(reservation));
    let budget = WorkBudget::new(None);
    let context = ComparisonContext {
        engine: None,
        container: None,
        syntax: [None, None],
        budget: &budget,
        options: DiffOptions {
            mode: MatchingMode::Lines,
            ..Default::default()
        },
        pair: raw.source().as_ref().map(|_| DocumentId(0)),
    };
    let mut diff = pipeline::analyze(&context, raw).unwrap();
    diff.attach(None, false);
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
    assert!(
        Path::new(relative)
            .components()
            .all(|part| matches!(part, Component::Normal(_)))
    );
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/fixtures/single_file")
        .join(relative)
}

/// Native project snapshots grouped by language and behavior.
pub fn multi_file_root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/multi_file")
}

/// Discover language folders for the test runner and profiling examples.
pub fn fixture_languages() -> Vec<String> {
    directories("")
        .into_iter()
        .filter(|name| !directories(name).is_empty())
        .collect()
}

fn directories(language: &str) -> Vec<String> {
    let mut cases = Vec::new();
    for entry in fs::read_dir(fixture_path(language)).unwrap() {
        let entry = entry.unwrap();
        // Git leaves empty directories behind after a fixture rename. A nonempty
        // directory still has to supply both snapshots, even if one file is missing.
        if entry.file_type().unwrap().is_dir()
            && fs::read_dir(entry.path()).unwrap().next().is_some()
        {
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
        assert!(
            slot.is_none(),
            "duplicate fixture side in {relative}: {path:?}"
        );
        *slot = Some(path);
    }
    let before = before.unwrap_or_else(|| panic!("missing case.before in {relative}"));
    let after = after.unwrap_or_else(|| panic!("missing case.after in {relative}"));
    assert_eq!(
        before.extension(),
        after.extension(),
        "mismatched extensions in {relative}"
    );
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
        compare_documents(
            engine,
            document(&self.before),
            document(&self.after),
            DiffOptions::default(),
        )
        .await
        .unwrap()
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
    for (direction, expected) in [
        (EditDirection::Forward, after),
        (EditDirection::Reverse, before),
    ] {
        let selection = EditSelection::capture(file, &all, direction).unwrap();
        assert_eq!(
            selection.apply().unwrap().after().bytes(),
            expected.as_bytes()
        );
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
    for link in diff.relationships() {
        match link {
            Relationship::Move(from, to) | Relationship::Rename(from, to) => {
                check(from, Old);
                check(to, New);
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
            assert_eq!(
                range.start, end,
                "missing or double-counted bytes at {range:?}"
            );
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
        assert_eq!(
            input.before[old..edit.old_bytes.start],
            input.after[new..edit.new_bytes.start]
        );
        old = edit.old_bytes.end;
        new = edit.new_bytes.end;
    }
    assert_eq!(input.before[old..], input.after[new..]);
    let left = line_starts(&input.before);
    let right = line_starts(&input.after);
    let range = |field: &str, side| {
        if field == "-" {
            return None;
        }
        let (line, bytes) = field.split_once(':').unwrap();
        let (start, end) = bytes.split_once("..").unwrap();
        let (source, offsets) = if side == SourceSide::Old {
            (&input.before, &left)
        } else {
            (&input.after, &right)
        };
        let offset = offsets[line.parse::<usize>().unwrap() - 1];
        let bytes =
            offset + start.parse::<usize>().unwrap()..offset + end.parse::<usize>().unwrap();
        assert!(
            source.get(bytes.clone()).is_some(),
            "invalid fixture coordinate {field}"
        );
        Some(Location {
            side,
            document: DocumentId(0),
            bytes,
        })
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
                    assert!(
                        counterparts(actual, &a)
                            .iter()
                            .any(|other| intersects(other, &b)),
                        "{line}"
                    );
                }
            }
            ("insert", None, Some(b)) => assert!(
                actual
                    .spans()
                    .iter()
                    .any(|span| matches!(span, Span::Added(x) if intersects(x, &b))),
                "{line}"
            ),
            ("remove", Some(a), Some(_)) => assert!(
                actual
                    .spans()
                    .iter()
                    .any(|span| matches!(span, Span::Removed(x, _) if intersects(x, &a))),
                "{line}"
            ),
            ("extract", Some(a), Some(_)) => {
                assert!(actual.relationships().iter().any(|link|
                matches!(link, Relationship::Extraction(x, _, _) if intersects(x, &a))), "{line}")
            }
            ("line", Some(a), None) => assert!(
                raw.hunks()
                    .iter()
                    .any(|edit| edit.old_bytes.contains(&a.bytes.start)),
                "{line}"
            ),
            ("line", None, Some(b)) => assert!(
                raw.hunks()
                    .iter()
                    .any(|edit| edit.new_bytes.contains(&b.bytes.start)),
                "{line}"
            ),
            _ => panic!("invalid comparison record {line}"),
        }
    }
}

fn intersects(a: &Location, b: &Location) -> bool {
    a.document == b.document
        && a.side == b.side
        && (a.bytes == b.bytes || (a.bytes.start < b.bytes.end && b.bytes.start < a.bytes.end))
}
