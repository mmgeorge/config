//! Exact change ranges retain source identity independently of display context and truncation.

use std::fmt;
use std::ops::Range;

use imara_diff::{Algorithm, Diff, InternedInput};
use sha2::{Digest, Sha256};

use crate::declaration_change::DeclarationPartition;
use forge_syntax::source::{Representation, SourceError, SourcePair};
use forge_syntax::workers::{WorkBudget, WorkStop};

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct RawHunkId([u8; 32]);

/// Uses zero-based half-open line and byte ranges in the exact source pair.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct RawHunk {
    pub id: RawHunkId,
    /// Digest of the removed and added bytes, excluding file identities and offsets.
    pub change_fingerprint: [u8; 32],
    pub old_lines: Range<usize>,
    pub new_lines: Range<usize>,
    pub old_bytes: Range<usize>,
    pub new_bytes: Range<usize>,
}

/// A pair of source line boundaries that the line matcher must not cross.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct LineAnchor {
    /// Zero-based boundary in the original source, including its end boundary.
    pub old: usize,
    /// Zero-based boundary in the revised source, including its end boundary.
    pub new: usize,
}

#[derive(Clone, Debug)]
pub struct RawDiff {
    source: SourcePair,
    hunk: Vec<RawHunk>,
}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct LineCounts {
    pub added: u64,
    pub deleted: u64,
}

/// Contains all removed and added lines, including missing-final-newline markers, without headers.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct PatchBody {
    pub bytes: Vec<u8>,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum PatchError {
    NonCanonicalSource,
    UnknownHunk,
}

impl fmt::Display for PatchError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(match self {
            Self::NonCanonicalSource => "patch bodies require Git-canonical source bytes",
            Self::UnknownHunk => "raw hunk does not belong to this source pair",
        })
    }
}

impl std::error::Error for PatchError {}

impl RawDiff {
    pub fn line_counts(&self) -> LineCounts {
        LineCounts {
            added: self
                .hunk
                .iter()
                .map(|hunk| hunk.new_lines.len() as u64)
                .sum(),
            deleted: self
                .hunk
                .iter()
                .map(|hunk| hunk.old_lines.len() as u64)
                .sum(),
        }
    }
    pub fn source(&self) -> &SourcePair {
        &self.source
    }

    pub fn hunks(&self) -> &[RawHunk] {
        &self.hunk
    }

    pub fn retained_result_bytes(&self) -> usize {
        std::mem::size_of::<Self>() + self.hunk.capacity() * std::mem::size_of::<RawHunk>()
    }

    pub fn retained_source_bytes(&self) -> usize {
        self.source.old.retained_bytes()
            + if self.source.old.shares_bytes(&self.source.new) {
                0
            } else {
                self.source.new.retained_bytes()
            }
    }
}

/// Computes one pinned histogram result. Empty-side changes bypass tokenization and comparison.
pub fn compute_hunks(source: SourcePair) -> RawDiff {
    if source.old.identity() == source.new.identity() {
        return RawDiff {
            source,
            hunk: Vec::new(),
        };
    }
    if let Some(result) = synthetic_hunk(source.clone()) {
        return result;
    }
    let old_offset = line_offsets(source.old.bytes());
    let new_offset = line_offsets(source.new.bytes());
    let comparison = compare_lines(&source);
    let hunk = comparison
        .hunks()
        .map(|change| {
            let old_lines = change.before.start as usize..change.before.end as usize;
            let new_lines = change.after.start as usize..change.after.end as usize;
            make_hunk(
                &source,
                old_offset[old_lines.start]..old_offset[old_lines.end],
                new_offset[new_lines.start]..new_offset[new_lines.end],
                old_lines,
                new_lines,
            )
        })
        .collect();
    RawDiff { source, hunk }
}

/// Run the pinned histogram matcher between ordered semantic boundaries.
/// Anchors partition matching only. All hunk bytes and coordinates remain in the original sources.
pub fn compute_anchored_hunks(
    source: SourcePair,
    anchors: &[LineAnchor],
) -> Result<RawDiff, SourceError> {
    compare_ranges(source, anchors, || Ok(()))
}

/// Diff declaration ranges, checking the worker budget between ranges.
pub fn compute_partitioned_hunks(
    source: SourcePair,
    partition: &DeclarationPartition,
    budget: &WorkBudget,
) -> Result<RawDiff, PartitionError> {
    compare_ranges(source, &partition.anchors, || {
        budget.check().map_err(PartitionError::Stopped)
    })
}

/// Separate source metadata rejection from worker cancellation.
#[derive(Debug)]
pub enum PartitionError {
    /// A line boundary is inconsistent with the source pair.
    Source(SourceError),
    /// The native worker stopped before finishing every range.
    Stopped(WorkStop),
}

impl From<SourceError> for PartitionError {
    fn from(error: SourceError) -> Self {
        Self::Source(error)
    }
}

fn compare_ranges<Error: From<SourceError>>(
    source: SourcePair,
    anchors: &[LineAnchor],
    mut check: impl FnMut() -> Result<(), Error>,
) -> Result<RawDiff, Error> {
    let old_offset = line_offsets(source.old.bytes());
    let new_offset = line_offsets(source.new.bytes());
    let end = LineAnchor {
        old: old_offset.len() - 1,
        new: new_offset.len() - 1,
    };
    let mut previous = LineAnchor { old: 0, new: 0 };
    let mut hunk = Vec::new();
    for boundary in anchors.iter().copied().chain(std::iter::once(end)) {
        check()?;
        if boundary.old < previous.old
            || boundary.new < previous.new
            || boundary.old > end.old
            || boundary.new > end.new
        {
            return Err(SourceError::InconsistentMetadata.into());
        }
        let before = &source.old.bytes()[old_offset[previous.old]..old_offset[boundary.old]];
        let after = &source.new.bytes()[new_offset[previous.new]..new_offset[boundary.new]];
        if before == after {
            previous = boundary;
            continue;
        }
        let input = InternedInput::new(before, after);
        let mut comparison = Diff::compute(Algorithm::Histogram, &input);
        comparison.postprocess_lines(&input);
        for change in comparison.hunks() {
            let old_lines = previous.old + change.before.start as usize
                ..previous.old + change.before.end as usize;
            let new_lines = previous.new + change.after.start as usize
                ..previous.new + change.after.end as usize;
            hunk.push(make_hunk(
                &source,
                old_offset[old_lines.start]..old_offset[old_lines.end],
                new_offset[new_lines.start]..new_offset[new_lines.end],
                old_lines,
                new_lines,
            ));
        }
        previous = boundary;
    }
    Ok(RawDiff { source, hunk })
}

/// Counts exact changes without constructing display hunks or their byte ranges and hashes.
pub fn compute_counts(source: &SourcePair) -> LineCounts {
    if source.old.bytes() == source.new.bytes() {
        return LineCounts::default();
    }
    if source.old.bytes().is_empty() || source.new.bytes().is_empty() {
        return LineCounts {
            added: source.new.newline().line_count as u64,
            deleted: source.old.newline().line_count as u64,
        };
    }
    let comparison = compare_lines(source);
    LineCounts {
        added: comparison.hunks().map(|hunk| hunk.after.len() as u64).sum(),
        deleted: comparison
            .hunks()
            .map(|hunk| hunk.before.len() as u64)
            .sum(),
    }
}

fn compare_lines(source: &SourcePair) -> Diff {
    let input = InternedInput::new(source.old.bytes(), source.new.bytes());
    let mut comparison = Diff::compute(Algorithm::Histogram, &input);
    comparison.postprocess_lines(&input);
    comparison
}

/// Returns an exact added/deleted result only when at least one source side is empty.
pub fn synthetic_hunk(source: SourcePair) -> Option<RawDiff> {
    if !source.old.bytes().is_empty() && !source.new.bytes().is_empty() {
        return None;
    }
    let hunk = if source.old.bytes().is_empty() && source.new.bytes().is_empty() {
        Vec::new()
    } else {
        vec![make_hunk(
            &source,
            0..source.old.bytes().len(),
            0..source.new.bytes().len(),
            0..source.old.newline().line_count,
            0..source.new.newline().line_count,
        )]
    };
    Some(RawDiff { source, hunk })
}

/// Extracts complete canonical changes. The Git owner must still verify mutation preconditions.
pub fn patch_body(diff: &RawDiff, identity: RawHunkId) -> Result<PatchBody, PatchError> {
    if diff.source.old.identity().representation != Representation::GitCanonical
        || diff.source.new.identity().representation != Representation::GitCanonical
    {
        return Err(PatchError::NonCanonicalSource);
    }
    let hunk = diff
        .hunk
        .iter()
        .find(|hunk| hunk.id == identity)
        .ok_or(PatchError::UnknownHunk)?;
    let mut bytes = Vec::new();
    append_patch_lines(
        &mut bytes,
        b'-',
        &diff.source.old.bytes()[hunk.old_bytes.clone()],
    );
    append_patch_lines(
        &mut bytes,
        b'+',
        &diff.source.new.bytes()[hunk.new_bytes.clone()],
    );
    Ok(PatchBody { bytes })
}

fn make_hunk(
    source: &SourcePair,
    old_bytes: Range<usize>,
    new_bytes: Range<usize>,
    old_lines: Range<usize>,
    new_lines: Range<usize>,
) -> RawHunk {
    let mut digest = Sha256::new();
    digest.update(b"forge-raw-hunk-v1");
    for identity in [source.old.identity(), source.new.identity()] {
        digest.update(identity.content_hash);
        digest.update([match identity.representation {
            Representation::Raw => 0,
            Representation::GitCanonical => 1,
            Representation::DisplayOnly => 2,
        }]);
    }
    for position in [
        old_bytes.start,
        old_bytes.end,
        new_bytes.start,
        new_bytes.end,
    ] {
        digest.update((position as u64).to_le_bytes());
    }
    let mut change = Sha256::new();
    for bytes in [
        &source.old.bytes()[old_bytes.clone()],
        &source.new.bytes()[new_bytes.clone()],
    ] {
        change.update((bytes.len() as u64).to_le_bytes());
        change.update(bytes);
    }
    RawHunk {
        id: RawHunkId(digest.finalize().into()),
        change_fingerprint: change.finalize().into(),
        old_lines,
        new_lines,
        old_bytes,
        new_bytes,
    }
}

fn line_offsets(content: &[u8]) -> Vec<usize> {
    let mut offset = vec![0];
    for (position, byte) in content.iter().enumerate() {
        if *byte == b'\n' {
            offset.push(position + 1);
        }
    }
    if offset.last().copied() != Some(content.len()) {
        offset.push(content.len());
    }
    offset
}

fn append_patch_lines(output: &mut Vec<u8>, prefix: u8, content: &[u8]) {
    if content.is_empty() {
        return;
    }
    for line in content.split_inclusive(|byte| *byte == b'\n') {
        output.push(prefix);
        output.extend_from_slice(line);
        if line.last() != Some(&b'\n') {
            output.extend_from_slice(b"\n\\ No newline at end of file\n");
        }
    }
}

#[cfg(test)]
mod partition_tests {
    use super::*;
    use crate::cache::CacheLimits;
    use crate::declaration_change::DeclarationPartition;
    use crate::edit::{EditDirection, EditError, EditSelection};
    use crate::engine::{DiffEngine, DiffMatcher, DiffRequest};
    use crate::semantic_view::SourceComparison;
    use crate::visibility::DiffVisibility;
    use forge_syntax::source::{Representation, SourceVersion};
    use forge_syntax::syntax::{HighlightedSource, ParseRequest, SourceAnalysis, SyntaxLanguage};
    use forge_syntax::workers::WorkPriority;

    const BEFORE: &str =
        "fn a() {\n    setup();\n    x1();\n    x2();\n    x3();\n    x4();\n    finish();\n}\n";
    const AFTER: &str = "fn a() {\n    setup();\n    helper();\n    finish();\n}\n\nfn helper() {\n    x1();\n    x2();\n    x3();\n    x4();\n}\n";
    const LUA_BEFORE: &str = "function a() end\n\ndo\n  prepare()\nend\n\nfunction b() end\n";
    const LUA_AFTER: &str =
        "function a() end\n\nlocal function helper()\n  prepare()\nend\n\nfunction b() end\n";

    fn sources(old: &str, new: &str) -> SourcePair {
        let version = |source: &str| {
            SourceVersion::new(source.as_bytes().to_owned(), Representation::Raw).unwrap()
        };
        SourcePair {
            old: version(old),
            new: version(new),
        }
    }

    async fn syntax(
        engine: &std::sync::Arc<SourceAnalysis>,
        source: &SourcePair,
        language: SyntaxLanguage,
    ) -> (HighlightedSource, HighlightedSource) {
        let request = |source| ParseRequest {
            source,
            language,
            priority: WorkPriority::Visible,
            deadline: None,
        };
        let (old, new) = tokio::join!(
            engine.analyze(request(source.old.clone())),
            engine.analyze(request(source.new.clone()))
        );
        (old.unwrap(), new.unwrap())
    }

    #[tokio::test]
    async fn partition_bounds_every_hunk_and_reproduces_the_new_source() {
        let engine = DiffEngine::new(CacheLimits::default(), 4);
        let syntax_engine = SourceAnalysis::new(engine.analysis_pool());
        let budget = WorkBudget::new(0, None);
        for (old, new, language) in [
            (BEFORE, AFTER, SyntaxLanguage::Rust),
            (LUA_BEFORE, LUA_AFTER, SyntaxLanguage::Lua),
        ] {
            let source = sources(old, new);
            let (before, after) = syntax(&syntax_engine, &source, language).await;
            let partition = DeclarationPartition::between(&before, &after, &budget)
                .unwrap()
                .unwrap();
            let raw = compute_partitioned_hunks(source, &partition, &budget).unwrap();
            for hunk in raw.hunks() {
                for anchor in &partition.anchors {
                    assert!(
                        !(hunk.old_lines.start < anchor.old && anchor.old < hunk.old_lines.end)
                    );
                    assert!(
                        !(hunk.new_lines.start < anchor.new && anchor.new < hunk.new_lines.end)
                    );
                }
            }
            let all = raw.hunks().iter().map(|hunk| hunk.id).collect::<Vec<_>>();
            let edit = EditSelection::capture(&raw, &all, EditDirection::Forward).unwrap();
            assert_eq!(edit.apply().unwrap().after().text(), new);
        }
    }

    #[tokio::test]
    async fn extract_function_keeps_moved_lines_out_of_context() {
        let engine = DiffEngine::new(CacheLimits::default(), 4);
        let syntax_engine = SourceAnalysis::new(engine.analysis_pool());
        let source = sources(BEFORE, AFTER);
        let (old, new) = syntax(&syntax_engine, &source, SyntaxLanguage::Rust).await;
        let raw = engine
            .compare_with_syntax(
                source.clone(),
                Some(old.clone()),
                Some(new.clone()),
                WorkPriority::Visible,
            )
            .await
            .unwrap();
        assert_eq!(
            raw.hunks()
                .iter()
                .map(|hunk| (hunk.old_lines.clone(), hunk.new_lines.clone()))
                .collect::<Vec<_>>(),
            [(2..6, 2..3), (8..8, 5..12)]
        );
        let lines = engine
            .compare(DiffRequest {
                source,
                priority: WorkPriority::Visible,
                matcher: DiffMatcher::Lines,
            })
            .await
            .unwrap();
        assert_ne!(raw.line_counts(), lines.line_counts());
    }

    #[tokio::test]
    async fn scoped_extraction_can_apply_only_the_new_helper() {
        let engine = DiffEngine::new(CacheLimits::default(), 4);
        let syntax_engine = SourceAnalysis::new(engine.analysis_pool());
        let after = AFTER.replace("\n\nfn helper", "\nfn helper");
        let source = sources(BEFORE, &after);
        let (old, new) = syntax(&syntax_engine, &source, SyntaxLanguage::Rust).await;
        let raw = engine
            .compare_with_syntax(
                source,
                Some(old.clone()),
                Some(new.clone()),
                WorkPriority::Visible,
            )
            .await
            .unwrap();
        let comparison = SourceComparison::analyze(&raw, Some(&old), Some(&new)).unwrap();
        let selected = [raw.hunks()[1].id];
        let edit = EditSelection::capture_scoped(
            &raw,
            &selected,
            EditDirection::Forward,
            &comparison,
            Some(&["/function_item:helper"]),
            DiffVisibility::All,
        )
        .unwrap();
        let helper = &after[after.find("fn helper").unwrap()..];
        assert_eq!(
            edit.apply().unwrap().after().text(),
            format!("{BEFORE}{helper}")
        );
    }

    #[tokio::test]
    async fn an_unpaired_lua_function_cannot_claim_a_block_opener() {
        let engine = DiffEngine::new(CacheLimits::default(), 4);
        let syntax_engine = SourceAnalysis::new(engine.analysis_pool());
        let source = sources(LUA_BEFORE, LUA_AFTER);
        let (old, new) = syntax(&syntax_engine, &source, SyntaxLanguage::Lua).await;
        let raw = engine
            .compare_with_syntax(
                source,
                Some(old.clone()),
                Some(new.clone()),
                WorkPriority::Visible,
            )
            .await
            .unwrap();
        assert_eq!(raw.hunks().len(), 1);
        let hunk = &raw.hunks()[0];
        assert_eq!(
            (hunk.old_lines.clone(), hunk.new_lines.clone()),
            (2..3, 2..3)
        );
        let comparison = SourceComparison::analyze(&raw, Some(&old), Some(&new)).unwrap();
        let error = EditSelection::capture_scoped(
            &raw,
            &[hunk.id],
            EditDirection::Forward,
            &comparison,
            Some(&["/function_declaration:helper"]),
            DiffVisibility::All,
        );
        assert!(matches!(error, Err(EditError::AmbiguousScope)));
        let edit = EditSelection::capture(&raw, &[hunk.id], EditDirection::Forward).unwrap();
        assert_eq!(edit.apply().unwrap().after().text(), LUA_AFTER);
    }

    #[tokio::test]
    async fn nested_pairs_produce_ordered_anchors() {
        let before = "impl Owner {\n    fn a() {\n        before();\n    }\n    fn b() {}\n}\n";
        let after = "impl Owner {\n    fn a() {\n        after();\n    }\n    fn b() {}\n}\n";
        let engine = DiffEngine::new(Default::default(), 4);
        let syntax_engine = SourceAnalysis::new(engine.analysis_pool());
        let source = sources(before, after);
        let (old, new) = syntax(&syntax_engine, &source, SyntaxLanguage::Rust).await;
        let partition = DeclarationPartition::between(&old, &new, &WorkBudget::new(0, None))
            .unwrap()
            .unwrap();
        assert_eq!(
            partition.anchors,
            [0, 1, 4, 5, 6].map(|line| LineAnchor {
                old: line,
                new: line
            })
        );
    }

    #[tokio::test]
    async fn repeated_and_reordered_siblings_are_only_paired_in_order() {
        let old = "fn same() {}\nfn a() {}\nfn b() {}\nfn same() {}\n";
        let new = "fn same() {}\nfn b() {}\nfn a() {}\nfn same() {}\n";
        let engine = DiffEngine::new(Default::default(), 4);
        let syntax_engine = SourceAnalysis::new(engine.analysis_pool());
        let source = sources(old, new);
        let (old, new) = syntax(&syntax_engine, &source, SyntaxLanguage::Rust).await;
        let partition = DeclarationPartition::between(&old, &new, &WorkBudget::new(0, None))
            .unwrap()
            .unwrap();
        assert_eq!(partition.anchors.len(), 2);
        let left = partition.anchors[0];
        assert!(matches!((left.old, left.new), (1, 2) | (2, 1)));
    }

    #[tokio::test]
    async fn invalid_syntax_is_never_paired() {
        let before = "fn bad() { let = ; }\nfn stable() {}\n";
        let after = "fn bad() { let value = 1; }\nfn stable() {}\n";
        let engine = DiffEngine::new(Default::default(), 4);
        let syntax_engine = SourceAnalysis::new(engine.analysis_pool());
        let source = sources(before, after);
        let (old, new) = syntax(&syntax_engine, &source, SyntaxLanguage::Rust).await;
        let partition = DeclarationPartition::between(&old, &new, &WorkBudget::new(0, None))
            .unwrap()
            .unwrap();
        assert_eq!(
            partition.anchors,
            [1, 2].map(|line| LineAnchor {
                old: line,
                new: line
            })
        );
    }

    #[tokio::test]
    async fn siblings_on_one_line_do_not_overlap() {
        let before = "fn a() {} fn b() {}\nfn stable() {}\n";
        let after = "fn a() {}\nfn b() {}\nfn stable() {}\n";
        let engine = DiffEngine::new(Default::default(), 4);
        let syntax_engine = SourceAnalysis::new(engine.analysis_pool());
        let source = sources(before, after);
        let (old, new) = syntax(&syntax_engine, &source, SyntaxLanguage::Rust).await;
        let partition = DeclarationPartition::between(&old, &new, &WorkBudget::new(0, None))
            .unwrap()
            .unwrap();
        assert_eq!(
            partition.anchors,
            [
                LineAnchor { old: 0, new: 0 },
                LineAnchor { old: 1, new: 1 },
                LineAnchor { old: 1, new: 2 },
                LineAnchor { old: 2, new: 3 },
            ]
        );
    }

    #[tokio::test]
    async fn bindings_inside_callables_are_not_anchors() {
        let old = "function run() {\n  const value = read();\n}\n";
        let new = "function run() {\n  const value = get();\n}\n";
        let engine = DiffEngine::new(Default::default(), 4);
        let syntax_engine = SourceAnalysis::new(engine.analysis_pool());
        let source = sources(old, new);
        let (old, new) = syntax(&syntax_engine, &source, SyntaxLanguage::Typescript).await;
        let partition = DeclarationPartition::between(&old, &new, &WorkBudget::new(0, None))
            .unwrap()
            .unwrap();
        assert_eq!(
            partition.anchors,
            [0, 3].map(|line| LineAnchor {
                old: line,
                new: line
            })
        );
    }

    #[test]
    fn decreasing_anchor_is_rejected() {
        let raw = compute_anchored_hunks(
            sources(BEFORE, AFTER),
            &[LineAnchor { old: 2, new: 2 }, LineAnchor { old: 1, new: 3 }],
        );
        assert!(matches!(raw, Err(SourceError::InconsistentMetadata)));
    }
}
