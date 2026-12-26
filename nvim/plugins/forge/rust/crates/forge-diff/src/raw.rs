//! Exact change ranges retain source identity independently of display context and truncation.

use crate::source::DocumentPair;
use std::fmt;
use std::ops::Range;

use imara_diff::{Algorithm, Diff, InternedInput};
use sha2::{Digest, Sha256};

use crate::declaration_change::DeclarationPartition;
use forge_syntax::source::{Representation, SourceError};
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
    source: DocumentPair<forge_syntax::source::SourceVersion>,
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
    /// Serialize selected edits in original source order, rejecting unrelated ids.
    pub fn patch(&self, selected: &[RawHunkId]) -> Result<PatchBody, PatchError> {
        let mut ids: std::collections::HashSet<_> = selected.iter().copied().collect();
        if ids.len() != selected.len() {
            return Err(PatchError::UnknownHunk);
        }
        let mut bytes = Vec::new();
        for hunk in self.hunks() {
            if ids.remove(&hunk.id) {
                append_body(self, hunk, &mut bytes)?;
            }
        }
        if !ids.is_empty() {
            return Err(PatchError::UnknownHunk);
        }
        Ok(PatchBody { bytes })
    }

    /// Locate a source boundary on the other side, using the start of an edit for interior lines.
    pub fn opposite_line(&self, line: usize, side: forge_syntax::source::SourceSide) -> usize {
        let ranges = |hunk: &RawHunk| match side {
            forge_syntax::source::SourceSide::Old => {
                (hunk.old_lines.clone(), hunk.new_lines.clone())
            }
            forge_syntax::source::SourceSide::New => {
                (hunk.new_lines.clone(), hunk.old_lines.clone())
            }
        };
        let hunks = self.hunks();
        let next = hunks.partition_point(|hunk| ranges(hunk).0.end <= line);
        if let Some((source, other)) = hunks.get(next).map(ranges)
            && source.contains(&line)
        {
            return other.start;
        }
        next.checked_sub(1).map_or(line, |index| {
            let (source, other) = ranges(&hunks[index]);
            other.end + (line - source.end)
        })
    }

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
    pub fn source(&self) -> &DocumentPair<forge_syntax::source::SourceVersion> {
        &self.source
    }

    pub fn hunks(&self) -> &[RawHunk] {
        &self.hunk
    }

    pub fn retained_result_bytes(&self) -> usize {
        std::mem::size_of::<Self>() + self.hunk.capacity() * std::mem::size_of::<RawHunk>()
    }

    pub fn retained_source_bytes(&self) -> usize {
        self.source.old().retained_bytes()
            + if self.source.old().shares_bytes(self.source.new_side()) {
                0
            } else {
                self.source.new_side().retained_bytes()
            }
    }
}

/// Computes one pinned histogram result. Empty-side changes bypass tokenization and comparison.
pub(crate) fn compute_hunks(source: DocumentPair<forge_syntax::source::SourceVersion>) -> RawDiff {
    if source.old().identity() == source.new_side().identity() {
        return RawDiff {
            source,
            hunk: Vec::new(),
        };
    }
    if let Some(result) = synthetic_hunk(source.clone()) {
        return result;
    }
    let old_offset = line_offsets(source.old().bytes());
    let new_offset = line_offsets(source.new_side().bytes());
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
pub(crate) fn compute_anchored_hunks(
    source: DocumentPair<forge_syntax::source::SourceVersion>,
    anchors: &[LineAnchor],
) -> Result<RawDiff, SourceError> {
    compare_ranges(source, anchors, &[], || Ok(()))
}

/// Diff declaration ranges, checking the worker budget between ranges.
pub(crate) fn compute_partitioned_hunks(
    source: DocumentPair<forge_syntax::source::SourceVersion>,
    partition: &DeclarationPartition,
    budget: &WorkBudget,
) -> Result<RawDiff, PartitionError> {
    compare_ranges(
        source,
        &partition.anchors,
        &partition.extraction_calls,
        || budget.check().map_err(PartitionError::Stopped),
    )
}

/// Separate source metadata rejection from worker cancellation.
#[derive(Debug)]
pub(crate) enum PartitionError {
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
    source: DocumentPair<forge_syntax::source::SourceVersion>,
    anchors: &[LineAnchor],
    extraction_calls: &[usize],
    mut check: impl FnMut() -> Result<(), Error>,
) -> Result<RawDiff, Error> {
    let old_offset = line_offsets(source.old().bytes());
    let new_offset = line_offsets(source.new_side().bytes());
    let end = LineAnchor {
        old: old_offset.len() - 1,
        new: new_offset.len() - 1,
    };
    let mut previous = LineAnchor { old: 0, new: 0 };
    let mut stable_left = false;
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
        let before = &source.old().bytes()[old_offset[previous.old]..old_offset[boundary.old]];
        let after = &source.new_side().bytes()[new_offset[previous.new]..new_offset[boundary.new]];
        if before == after {
            if !before.is_empty() {
                stable_left = true;
            }
            previous = boundary;
            continue;
        }
        // Keep separators with a stable preceding sibling. When the left
        // sibling changed, let the normal suffix alignment keep the right one.
        let keep_separator = stable_left
            && matches!(before, b"\n" | b"\r\n")
            && after.starts_with(before)
            && after.ends_with(before);
        stable_left = false;
        if keep_separator {
            let old = boundary.old;
            let new = previous.new + 1;
            hunk.push(make_hunk(
                &source,
                old_offset[old]..old_offset[old],
                new_offset[new]..new_offset[boundary.new],
                old..old,
                new..boundary.new,
            ));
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
    if !extraction_calls.is_empty() {
        align_separators(
            &source,
            &old_offset,
            &new_offset,
            &mut hunk,
            extraction_calls,
        );
    }
    Ok(RawDiff { source, hunk })
}

/// Keep the trailing separator when a documented multiline operation becomes
/// a single statement bracketed by blank lines. The statement and the deleted
/// operation remain independent exact edits, so neither owns the separator.
fn align_separators(
    source: &DocumentPair<forge_syntax::source::SourceVersion>,
    old: &[usize],
    new: &[usize],
    edits: &mut [RawHunk],
    extraction_calls: &[usize],
) {
    let mut i = 0;
    while i + 2 < edits.len() {
        let [prefix, statement, trailing] = &edits[i..i + 3] else {
            unreachable!()
        };
        let a = prefix.old_lines.start;
        let b = statement.new_lines.start;
        let end = statement.old_lines.end;
        if a > 0
            && b > 0
            && extraction_calls.binary_search(&b).is_ok()
            && prefix.new_lines.is_empty()
            && !prefix.old_lines.is_empty()
            && prefix.new_lines.start == b
            && prefix.old_lines.end == statement.old_lines.start
            && statement.old_lines.len() > 1
            && statement.new_lines.len() == 1
            && trailing.old_lines == (end..end)
            && trailing.new_lines == (b + 1..b + 2)
            && (i == 0 || edits[i - 1].old_lines.end < a && edits[i - 1].new_lines.end < b)
            && matches!(&source.old().bytes()[old[a - 1]..old[a]], b"\n" | b"\r\n")
            && source.old().bytes()[old[a - 1]..old[a]]
                == source.new_side().bytes()[trailing.new_bytes.clone()]
        {
            let exact = |left: Range<usize>, right: Range<usize>| {
                make_hunk(
                    source,
                    old[left.start]..old[left.end],
                    new[right.start]..new[right.end],
                    left,
                    right,
                )
            };
            edits[i] = exact(a - 1..a - 1, b - 1..b);
            edits[i + 1] = exact(a - 1..a - 1, b..b + 1);
            edits[i + 2] = exact(a..end, b + 2..b + 2);
            i += 3;
        } else {
            i += 1;
        }
    }
}

/// Counts exact changes without constructing display hunks or their byte ranges and hashes.
pub fn compute_counts(source: &DocumentPair<forge_syntax::source::SourceVersion>) -> LineCounts {
    if source.old().bytes() == source.new_side().bytes() {
        return LineCounts::default();
    }
    if source.old().bytes().is_empty() || source.new_side().bytes().is_empty() {
        return LineCounts {
            added: source.new_side().newline().line_count as u64,
            deleted: source.old().newline().line_count as u64,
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

fn compare_lines(source: &DocumentPair<forge_syntax::source::SourceVersion>) -> Diff {
    let input = InternedInput::new(source.old().bytes(), source.new_side().bytes());
    let mut comparison = Diff::compute(Algorithm::Histogram, &input);
    comparison.postprocess_lines(&input);
    comparison
}

/// Returns an exact added/deleted result only when at least one source side is empty.
pub(crate) fn synthetic_hunk(
    source: DocumentPair<forge_syntax::source::SourceVersion>,
) -> Option<RawDiff> {
    if !source.old().bytes().is_empty() && !source.new_side().bytes().is_empty() {
        return None;
    }
    let hunk = if source.old().bytes().is_empty() && source.new_side().bytes().is_empty() {
        Vec::new()
    } else {
        vec![make_hunk(
            &source,
            0..source.old().bytes().len(),
            0..source.new_side().bytes().len(),
            0..source.old().newline().line_count,
            0..source.new_side().newline().line_count,
        )]
    };
    Some(RawDiff { source, hunk })
}

/// Extracts complete canonical changes. The Git owner must still verify mutation preconditions.
fn append_body(diff: &RawDiff, hunk: &RawHunk, bytes: &mut Vec<u8>) -> Result<(), PatchError> {
    if diff.source.old().identity().representation != Representation::GitCanonical
        || diff.source.new_side().identity().representation != Representation::GitCanonical
    {
        return Err(PatchError::NonCanonicalSource);
    }
    append_patch_lines(
        bytes,
        b'-',
        &diff.source.old().bytes()[hunk.old_bytes.clone()],
    );
    append_patch_lines(
        bytes,
        b'+',
        &diff.source.new_side().bytes()[hunk.new_bytes.clone()],
    );
    Ok(())
}

fn make_hunk(
    source: &DocumentPair<forge_syntax::source::SourceVersion>,
    old_bytes: Range<usize>,
    new_bytes: Range<usize>,
    old_lines: Range<usize>,
    new_lines: Range<usize>,
) -> RawHunk {
    let mut digest = Sha256::new();
    digest.update(b"forge-raw-hunk-v1");
    for identity in [source.old().identity(), source.new_side().identity()] {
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
        &source.old().bytes()[old_bytes.clone()],
        &source.new_side().bytes()[new_bytes.clone()],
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
