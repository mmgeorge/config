//! Captured byte replacements survive unrelated local edits without selecting a new diff hunk.

use crate::source::DocumentPair;
use std::{
    collections::{HashMap, HashSet},
    fmt,
    ops::Range,
    sync::Arc,
};

use crate::raw::{RawDiff, RawHunk, RawHunkId, compute_hunks};
use crate::semantic_view::{DeclarationInventory, SourceComparison};
use crate::visibility::DiffVisibility;
use forge_syntax::source::{SourceError, SourceSide, SourceVersion};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum EditDirection {
    Forward,
    Reverse,
}

/// Selected zero-based source lines on each side of a raw hunk.
#[derive(Clone, Default)]
pub struct HunkLineSelection {
    paired: std::collections::BTreeMap<usize, (usize, Range<usize>)>,
    old: HashSet<usize>,
    new: HashSet<usize>,
}

impl HunkLineSelection {
    /// Keep the replacement at its original position among unselected neighbors.
    pub fn include_pair(&mut self, old: usize, new: usize) {
        self.include_replacement(old..old + 1, new..new + 1);
    }

    /// A reflowed statement is one replacement even when its sides have different heights.
    pub fn include_replacement(&mut self, old: Range<usize>, new: Range<usize>) {
        self.old.extend(old.clone());
        self.new.extend(new.clone());
        self.paired.insert(old.start, (old.end, new));
    }

    /// Include a changed line from the indicated side of the comparison.
    pub fn include(&mut self, side: SourceSide, line: usize) {
        match side {
            SourceSide::Old => &mut self.old,
            SourceSide::New => &mut self.new,
        }
        .insert(line);
    }
}

#[derive(Clone, Debug)]
struct ByteReplacement {
    range: Range<usize>,
    source: SourceVersion,
    replacement: Range<usize>,
}

struct ScopedRun<'source> {
    owner: Option<&'source str>,
    occurrence: usize,
    bytes: Range<usize>,
    admitted: bool,
}

/// Pins the exact selected bytes independently of display groups and subsequent raw hunk IDs.
#[derive(Clone, Debug)]
pub struct EditSelection {
    before: SourceVersion,
    replacement: Vec<ByteReplacement>,
}

#[derive(Clone, Debug)]
pub struct AppliedEdit {
    selection: EditSelection,
    after: SourceVersion,
}

#[derive(Clone, Debug)]
pub enum EditError {
    UnknownHunk,
    /// A selected line falls outside its raw hunk.
    UnknownLine,
    DifferentSource,
    AmbiguousScope,
    Overlap,
    SizeOverflow,
    Allocation(Arc<std::collections::TryReserveError>),
    Source(SourceError),
}

impl fmt::Display for EditError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::UnknownHunk => formatter.write_str("selected edit belongs to another comparison"),
            Self::UnknownLine => formatter.write_str("selected line is outside its raw hunk"),
            Self::DifferentSource => formatter.write_str("selected edit source changed externally"),
            Self::AmbiguousScope => {
                formatter.write_str("partial edit has no unique source ownership anchor")
            }
            Self::Overlap => formatter.write_str("selected edit overlaps a newer local change"),
            Self::SizeOverflow => {
                formatter.write_str("selected edit size exceeds addressable memory")
            }
            Self::Allocation(error) => write!(formatter, "allocate selected edit: {error}"),
            Self::Source(error) => error.fmt(formatter),
        }
    }
}

impl PartialEq for EditError {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::UnknownHunk, Self::UnknownHunk)
            | (Self::UnknownLine, Self::UnknownLine)
            | (Self::DifferentSource, Self::DifferentSource)
            | (Self::AmbiguousScope, Self::AmbiguousScope)
            | (Self::Overlap, Self::Overlap)
            | (Self::SizeOverflow, Self::SizeOverflow) => true,
            (Self::Allocation(left), Self::Allocation(right)) => {
                left.to_string() == right.to_string()
            }
            (Self::Source(left), Self::Source(right)) => left.to_string() == right.to_string(),
            _ => false,
        }
    }
}

impl Eq for EditError {}

impl std::error::Error for EditError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Allocation(source) => Some(source.as_ref()),
            Self::Source(source) => Some(source),
            _ => None,
        }
    }
}

impl EditSelection {
    /// Captures a deduplicated subset of one comparison, rejecting foreign hunk identities.
    pub fn capture(
        analysis: &RawDiff,
        selected: &[RawHunkId],
        direction: EditDirection,
    ) -> Result<Self, EditError> {
        let selected: HashSet<_> = selected.iter().copied().collect();
        let pair = analysis.source();
        let (before, source) = match direction {
            EditDirection::Forward => (pair.old(), pair.new_side()),
            EditDirection::Reverse => (pair.new_side(), pair.old()),
        };
        let replacement: Vec<_> = analysis
            .hunks()
            .iter()
            .filter(|hunk| selected.contains(&hunk.id))
            .map(|hunk| {
                let (range, replacement) = match direction {
                    EditDirection::Forward => (hunk.old_bytes.clone(), hunk.new_bytes.clone()),
                    EditDirection::Reverse => (hunk.new_bytes.clone(), hunk.old_bytes.clone()),
                };
                ByteReplacement {
                    range,
                    source: source.clone(),
                    replacement,
                }
            })
            .collect();
        if replacement.len() != selected.len() {
            return Err(EditError::UnknownHunk);
        }
        Ok(Self {
            before: before.clone(),
            replacement,
        })
    }

    /// Capture only the selected additions and removals within each raw hunk.
    /// A partial replacement keeps the retained old lines before the retained new lines.
    pub fn capture_lines(
        analysis: &RawDiff,
        selected: &HashMap<RawHunkId, HunkLineSelection>,
        direction: EditDirection,
    ) -> Result<Self, EditError> {
        let pair = analysis.source();
        let before = match direction {
            EditDirection::Forward => pair.old(),
            EditDirection::Reverse => pair.new_side(),
        };
        let mut edit = Self {
            before: before.clone(),
            replacement: Vec::new(),
        };
        let mut found = 0;
        for hunk in analysis.hunks() {
            let Some(lines) = selected.get(&hunk.id) else {
                continue;
            };
            found += 1;
            if lines.old.iter().any(|line| !hunk.old_lines.contains(line))
                || lines.new.iter().any(|line| !hunk.new_lines.contains(line))
            {
                return Err(EditError::UnknownLine);
            }
            edit.replacement
                .extend(line_replacements(pair, hunk, lines, direction)?);
        }
        if found != selected.len() {
            return Err(EditError::UnknownHunk);
        }
        Ok(edit)
    }

    /// Capture raw edits within selected declarations or visibility, including descendants.
    /// Hidden source bytes remain pinned to the baseline in both edit directions. Foreign
    /// comparisons and ambiguous ownership fail before a selection can be published.
    pub fn capture_scoped(
        analysis: &RawDiff,
        selected: &[RawHunkId],
        direction: EditDirection,
        comparison: &SourceComparison,
        declaration: Option<&[&str]>,
        visibility: DiffVisibility,
    ) -> Result<Self, EditError> {
        if comparison.source.old().identity() != analysis.source().old().identity()
            || comparison.source.new_side().identity() != analysis.source().new_side().identity()
        {
            return Err(EditError::DifferentSource);
        }
        if !comparison.classified {
            if declaration.is_some() {
                return Err(EditError::AmbiguousScope);
            }
            return Self::capture(analysis, selected, direction);
        }
        if declaration.is_none() && visibility == DiffVisibility::All {
            return Self::capture(analysis, selected, direction);
        }
        let old_owner = scoped_owner(&comparison.before, declaration)?;
        let new_owner = scoped_owner(&comparison.after, declaration)?;
        if declaration.is_some()
            && !old_owner.iter().any(|selected| *selected)
            && !new_owner.iter().any(|selected| *selected)
        {
            return Err(EditError::AmbiguousScope);
        }
        let selected = selected.iter().copied().collect::<HashSet<_>>();
        let mut found = 0;
        let mut replacement = Vec::new();
        let before = match direction {
            EditDirection::Forward => analysis.source().old(),
            EditDirection::Reverse => analysis.source().new_side(),
        };
        for hunk in analysis
            .hunks()
            .iter()
            .filter(|hunk| selected.contains(&hunk.id))
        {
            found += 1;
            let old = scoped_runs(
                analysis,
                hunk,
                true,
                &comparison.before,
                &old_owner,
                declaration.is_none(),
                visibility,
            );
            let new = scoped_runs(
                analysis,
                hunk,
                false,
                &comparison.after,
                &new_owner,
                declaration.is_none(),
                visibility,
            );
            let (before_run, after_run, source, range, incoming) = match direction {
                EditDirection::Forward => (
                    old,
                    new,
                    analysis.source().new_side(),
                    hunk.old_bytes.clone(),
                    hunk.new_bytes.clone(),
                ),
                EditDirection::Reverse => (
                    new,
                    old,
                    analysis.source().old(),
                    hunk.new_bytes.clone(),
                    hunk.old_bytes.clone(),
                ),
            };
            if before_run.iter().chain(&after_run).all(|run| run.admitted) {
                replacement.push(ByteReplacement {
                    range,
                    source: source.clone(),
                    replacement: incoming,
                });
            } else if before_run.iter().chain(&after_run).any(|run| run.admitted) {
                let content = scoped_replacement(before, source, &before_run, &after_run)?;
                if before.bytes()[range.clone()] != content {
                    let source = SourceVersion::new(content, before.identity().representation)
                        .map_err(EditError::Source)?;
                    let baseline = SourceVersion::new(
                        before.bytes()[range.clone()].to_vec(),
                        before.identity().representation,
                    )
                    .map_err(EditError::Source)?;
                    let scoped = compute_hunks(DocumentPair::Both(
                        baseline,
                        source,
                    ));
                    replacement.extend(scoped.hunks().iter().map(|hunk| ByteReplacement {
                        range: range.start + hunk.old_bytes.start..range.start + hunk.old_bytes.end,
                        source: scoped.source().new_side().clone(),
                        replacement: hunk.new_bytes.clone(),
                    }));
                }
            }
        }
        if found != selected.len() {
            return Err(EditError::UnknownHunk);
        }
        Ok(Self {
            before: before.clone(),
            replacement,
        })
    }

    pub fn before(&self) -> &SourceVersion {
        &self.before
    }

    /// Combine disjoint captures against the same baseline, rejecting overlapping replacements.
    pub fn combine(mut self, other: Self) -> Result<Self, EditError> {
        if self.before.identity() != other.before.identity() {
            return Err(EditError::DifferentSource);
        }
        self.replacement.extend(other.replacement);
        self.replacement
            .sort_by_key(|replacement| replacement.range.start);
        self.replacement.dedup_by(|right, left| {
            left.range == right.range
                && left.source.bytes()[left.replacement.clone()]
                    == right.source.bytes()[right.replacement.clone()]
        });
        if self.replacement.windows(2).any(|pair| {
            pair[0].range.end > pair[1].range.start || pair[0].range.start == pair[1].range.start
        }) {
            return Err(EditError::Overlap);
        }
        Ok(self)
    }

    /// Rejects replacements outside a captured boundary or against another baseline.
    pub fn validate_subset(&self, boundary: &Self) -> Result<(), EditError> {
        if self.before.identity() != boundary.before.identity() {
            return Err(EditError::DifferentSource);
        }
        for replacement in &self.replacement {
            let index = boundary
                .replacement
                .partition_point(|allowed| allowed.range.end < replacement.range.start);
            if !boundary.replacement.get(index).is_some_and(|allowed| {
                allowed.range.start <= replacement.range.start
                    && replacement.range.end <= allowed.range.end
            }) {
                return Err(EditError::AmbiguousScope);
            }
        }
        Ok(())
    }

    pub fn is_empty(&self) -> bool {
        self.replacement.is_empty()
    }

    /// Check whether two edits over the same source touch a shared range or insertion point.
    pub fn overlaps(&self, other: &Self) -> Result<bool, EditError> {
        if self.before.identity() != other.before.identity() {
            return Err(EditError::DifferentSource);
        }
        let mut left = self.replacement.iter().peekable();
        let mut right = other.replacement.iter().peekable();
        while let (Some(a), Some(b)) = (left.peek(), right.peek()) {
            if a.range.start == b.range.start {
                return Ok(true);
            }
            if a.range.end <= b.range.start {
                left.next();
            } else if b.range.end <= a.range.start {
                right.next();
            } else {
                return Ok(true);
            }
        }
        Ok(false)
    }

    pub fn retained_bytes(&self) -> usize {
        let mut source = HashSet::from([self.before.identity()]);
        self.before.bytes().len()
            + self
                .replacement
                .iter()
                .map(|replacement| {
                    std::mem::size_of::<ByteReplacement>()
                        + if source.insert(replacement.source.identity()) {
                            replacement.source.bytes().len()
                        } else {
                            0
                        }
                })
                .sum::<usize>()
    }

    /// Compares exact replacements after both selections reach the same source version.
    pub fn same_edit(&self, other: &Self) -> bool {
        self.before.identity() == other.before.identity()
            && self.replacement.len() == other.replacement.len()
            && self
                .replacement
                .iter()
                .zip(&other.replacement)
                .all(|(left, right)| {
                    left.range == right.range
                        && left.source.bytes()[left.replacement.clone()]
                            == right.source.bytes()[right.replacement.clone()]
                })
    }

    /// Applies only the captured replacements, preserving every unselected byte and line ending.
    pub fn apply(&self) -> Result<AppliedEdit, EditError> {
        if self.is_empty() {
            return Ok(AppliedEdit {
                selection: self.clone(),
                after: self.before.clone(),
            });
        }
        let size =
            self.replacement
                .iter()
                .try_fold(self.before.bytes().len(), |size, replacement| {
                    size.checked_sub(replacement.range.len())
                        .and_then(|size| size.checked_add(replacement.replacement.len()))
                        .ok_or(EditError::SizeOverflow)
                })?;
        let mut content = Vec::new();
        content
            .try_reserve_exact(size)
            .map_err(|error| EditError::Allocation(Arc::new(error)))?;
        let mut position = 0;
        for replacement in &self.replacement {
            content.extend_from_slice(&self.before.bytes()[position..replacement.range.start]);
            content.extend_from_slice(&replacement.source.bytes()[replacement.replacement.clone()]);
            position = replacement.range.end;
        }
        content.extend_from_slice(&self.before.bytes()[position..]);
        let after = SourceVersion::new(content, self.before.identity().representation)
            .map_err(EditError::Source)?;
        Ok(AppliedEdit {
            selection: self.clone(),
            after,
        })
    }

    /// Maps a selection through a known local edit. Identical replacements become no-ops.
    /// Overlapping replacements fail instead of guessing an alignment in repeated source text.
    pub fn rebase_over(&self, applied: &AppliedEdit) -> Result<Self, EditError> {
        if self.before.identity() != applied.selection.before.identity() {
            return Err(EditError::DifferentSource);
        }
        let mut replacement = Vec::new();
        let mut previous = applied.selection.replacement.iter().peekable();
        let mut offset: isize = 0;
        'selected: for selected in &self.replacement {
            // Sorted ranges let later selections reuse the completed prefix's byte shift.
            while let Some(&next) = previous.peek() {
                if selected.range == next.range {
                    if selected.source.bytes()[selected.replacement.clone()]
                        == next.source.bytes()[next.replacement.clone()]
                    {
                        continue 'selected;
                    }
                    return Err(EditError::Overlap);
                }
                if next.range.end <= selected.range.start {
                    offset += next.replacement.len() as isize - next.range.len() as isize;
                    previous.next();
                } else if selected.range.end > next.range.start {
                    return Err(EditError::Overlap);
                } else {
                    break;
                }
            }
            let start = selected
                .range
                .start
                .checked_add_signed(offset)
                .ok_or(EditError::Overlap)?;
            let end = selected
                .range
                .end
                .checked_add_signed(offset)
                .ok_or(EditError::Overlap)?;
            replacement.push(ByteReplacement {
                range: start..end,
                source: selected.source.clone(),
                replacement: selected.replacement.clone(),
            });
        }
        Ok(Self {
            before: applied.after.clone(),
            replacement,
        })
    }
}

fn line_replacements(
    pair: &DocumentPair<forge_syntax::source::SourceVersion>,
    hunk: &RawHunk,
    selected: &HunkLineSelection,
    direction: EditDirection,
) -> Result<Vec<ByteReplacement>, EditError> {
    if selected.paired.is_empty() {
        return selected_run(pair, hunk, selected, direction);
    }
    // Split at selected pairs so an insertion cannot slide past a surviving line.
    let mut rest = hunk.clone();
    let mut edits = Vec::new();
    for (&old, &(end, ref incoming)) in &selected.paired {
        let new = incoming.start;
        if !rest.old_lines.contains(&old)
            || !rest.new_lines.contains(&new)
            || end <= old
            || incoming.is_empty()
            || end > rest.old_lines.end
            || incoming.end > rest.new_lines.end
        {
            return Err(EditError::UnknownLine);
        }
        for (old_end, new_end) in [(old, new), (end, incoming.end)] {
            let mut run = rest.clone();
            run.old_lines.end = old_end;
            run.new_lines.end = new_end;
            for (source, lines, bytes) in [
                (pair.old(), &run.old_lines, &mut run.old_bytes),
                (pair.new_side(), &run.new_lines, &mut run.new_bytes),
            ] {
                bytes.end = bytes.start
                    + source.bytes()[bytes.clone()]
                        .split_inclusive(|byte| *byte == b'\n')
                        .take(lines.len())
                        .map(<[u8]>::len)
                        .sum::<usize>();
            }
            edits.extend(selected_run(pair, &run, selected, direction)?);
            rest.old_lines.start = old_end;
            rest.new_lines.start = new_end;
            rest.old_bytes.start = run.old_bytes.end;
            rest.new_bytes.start = run.new_bytes.end;
        }
    }
    edits.extend(selected_run(pair, &rest, selected, direction)?);
    Ok(edits)
}

fn selected_run(
    pair: &DocumentPair<forge_syntax::source::SourceVersion>,
    hunk: &RawHunk,
    selected: &HunkLineSelection,
    direction: EditDirection,
) -> Result<Vec<ByteReplacement>, EditError> {
    let (before, baseline, outgoing, source, incoming, inserts) = match direction {
        EditDirection::Forward => (
            pair.old(),
            (&hunk.old_bytes, hunk.old_lines.start),
            &selected.old,
            pair.new_side(),
            (&hunk.new_bytes, hunk.new_lines.start),
            &selected.new,
        ),
        EditDirection::Reverse => (
            pair.new_side(),
            (&hunk.new_bytes, hunk.new_lines.start),
            &selected.new,
            pair.old(),
            (&hunk.old_bytes, hunk.old_lines.start),
            &selected.old,
        ),
    };
    // Preserve exact deletion offsets even when adjoining source lines have identical bytes.
    let mut replacement: Vec<ByteReplacement> = Vec::new();
    let mut offset = baseline.0.start;
    for (line, bytes) in before.bytes()[baseline.0.clone()]
        .split_inclusive(|byte| *byte == b'\n')
        .enumerate()
    {
        let end = offset + bytes.len();
        if outgoing.contains(&(baseline.1 + line)) {
            if let Some(previous) = replacement
                .last_mut()
                .filter(|edit| edit.range.end == offset)
            {
                previous.range.end = end;
            } else {
                replacement.push(ByteReplacement {
                    range: offset..end,
                    source: before.clone(),
                    replacement: 0..0,
                });
            }
        }
        offset = end;
    }
    let incoming_lines = match direction {
        EditDirection::Forward => &hunk.new_lines,
        EditDirection::Reverse => &hunk.old_lines,
    };
    if !incoming_lines.clone().any(|line| inserts.contains(&line)) {
        return Ok(replacement);
    }

    // Keep surviving old lines before new lines. Absorb the deletion at the insertion
    // boundary so the journal can move the exact replacement through later edits.
    let (index, anchor, touches) = match direction {
        EditDirection::Forward => (
            replacement.len().saturating_sub(1),
            baseline.0.end,
            replacement
                .last()
                .is_some_and(|edit| edit.range.end == baseline.0.end),
        ),
        EditDirection::Reverse => (
            0,
            baseline.0.start,
            replacement
                .first()
                .is_some_and(|edit| edit.range.start == baseline.0.start),
        ),
    };
    let range = if touches {
        replacement.remove(index).range
    } else {
        anchor..anchor
    };
    let newline = if before.newline().newline_count == 0 {
        source.newline()
    } else {
        before.newline()
    };
    let separator = if newline.crlf_count > 0 && newline.crlf_count == newline.newline_count {
        b"\r\n".as_slice()
    } else {
        b"\n".as_slice()
    };
    let mut content = Vec::new();
    if range.start > 0 && before.bytes()[range.start - 1] != b'\n' {
        content.extend_from_slice(separator);
    }
    for (line, bytes) in source.bytes()[incoming.0.clone()]
        .split_inclusive(|byte| *byte == b'\n')
        .enumerate()
    {
        if inserts.contains(&(incoming.1 + line)) {
            content.extend_from_slice(bytes);
        }
    }
    if range.end < before.bytes().len() && !content.ends_with(b"\n") {
        content.extend_from_slice(separator);
    }
    if before.bytes()[range.clone()] != content {
        let source = SourceVersion::new(content, before.identity().representation)
            .map_err(EditError::Source)?;
        let size = source.bytes().len();
        let index = match direction {
            EditDirection::Forward => replacement.len(),
            EditDirection::Reverse => 0,
        };
        replacement.insert(
            index,
            ByteReplacement {
                range,
                source,
                replacement: 0..size,
            },
        );
    }
    Ok(replacement)
}

fn scoped_owner(
    inventory: &DeclarationInventory,
    identity: Option<&[&str]>,
) -> Result<Vec<bool>, EditError> {
    let Some(identity) = identity else {
        return Ok(vec![true; inventory.declaration.len()]);
    };
    let mut selected = vec![false; inventory.declaration.len()];
    let mut found = HashSet::new();
    for (index, declaration) in inventory.declaration.iter().enumerate() {
        if identity.contains(&inventory.identity[index].as_str()) {
            if !found.insert(inventory.identity[index].as_str()) {
                return Err(EditError::AmbiguousScope);
            }
            selected[index] = true;
        } else {
            selected[index] = declaration.parent.is_some_and(|parent| selected[parent]);
        }
    }
    Ok(selected)
}

fn scoped_runs<'source>(
    analysis: &RawDiff,
    hunk: &RawHunk,
    old_side: bool,
    inventory: &'source DeclarationInventory,
    selected: &[bool],
    unclassified: bool,
    visibility: DiffVisibility,
) -> Vec<ScopedRun<'source>> {
    let (source, bytes, first) = if old_side {
        (
            analysis.source().old(),
            &hunk.old_bytes,
            hunk.old_lines.start,
        )
    } else {
        (
            analysis.source().new_side(),
            &hunk.new_bytes,
            hunk.new_lines.start,
        )
    };
    let mut runs = Vec::<ScopedRun<'source>>::new();
    let mut offset = bytes.start;
    for (line, text) in source.text()[bytes.clone()]
        .split_inclusive('\n')
        .enumerate()
    {
        let row = first + line;
        let owner = inventory.row_owner.get(row).copied().flatten();
        let admitted = owner.map_or(unclassified, |owner| selected[owner])
            && (visibility == DiffVisibility::All
                || inventory.public_rows.get(row).copied().unwrap_or(true));
        let identity = owner
            .map(|owner| inventory.identity[owner].as_str())
            .or(admitted.then_some(""));
        let end = offset + text.len();
        if let Some(previous) = runs
            .last_mut()
            .filter(|previous| previous.owner == identity && previous.admitted == admitted)
        {
            previous.bytes.end = end;
        } else {
            runs.push(ScopedRun {
                owner: identity,
                occurrence: 0,
                bytes: offset..end,
                admitted,
            });
        }
        offset = end;
    }
    let mut occurrence = HashMap::new();
    for run in &mut runs {
        let count = occurrence.entry(run.owner).or_insert(0);
        run.occurrence = *count;
        *count += 1;
    }
    runs
}

fn scoped_index<'source>(
    runs: &[ScopedRun<'source>],
) -> Result<HashMap<(&'source str, usize), usize>, EditError> {
    runs.iter()
        .enumerate()
        .map(|(position, run)| {
            Ok((
                (run.owner.ok_or(EditError::AmbiguousScope)?, run.occurrence),
                position,
            ))
        })
        .collect()
}

fn scoped_replacement(
    before: &SourceVersion,
    after: &SourceVersion,
    previous: &[ScopedRun<'_>],
    incoming: &[ScopedRun<'_>],
) -> Result<Vec<u8>, EditError> {
    let old = scoped_index(previous)?;
    let new = scoped_index(incoming)?;
    for run in previous
        .iter()
        .chain(incoming)
        .filter(|run| run.admitted && run.occurrence > 0)
    {
        let key = (run.owner.expect("indexed source owner"), run.occurrence);
        if !old.contains_key(&key) || !new.contains_key(&key) {
            return Err(EditError::AmbiguousScope);
        }
    }
    let mut retained = vec![Vec::new(); incoming.len() + 1];
    for (position, run) in previous.iter().enumerate().filter(|(_, run)| !run.admitted) {
        let owner = (run.owner.expect("indexed source owner"), run.occurrence);
        if let Some(index) = new.get(&owner) {
            if incoming[*index].admitted {
                return Err(EditError::AmbiguousScope);
            }
            continue;
        }
        let next = previous[position + 1..]
            .iter()
            .find_map(|run| new.get(&(run.owner?, run.occurrence)).copied());
        let preceding = previous[..position]
            .iter()
            .rev()
            .find_map(|run| new.get(&(run.owner?, run.occurrence)).copied());
        let anchor = match (preceding, next) {
            (Some(previous), Some(next)) if previous >= next => {
                return Err(EditError::AmbiguousScope);
            }
            (_, Some(next)) => next,
            (Some(previous), None) => previous + 1,
            (None, None) if incoming.iter().any(|run| run.admitted) => {
                return Err(EditError::AmbiguousScope);
            }
            (None, None) => 0,
        };
        retained[anchor].push(run.bytes.clone());
    }
    let mut piece = Vec::new();
    for (position, retained) in retained.iter().enumerate() {
        for bytes in retained {
            piece.push((before, bytes.clone()));
        }
        let Some(run) = incoming.get(position) else {
            break;
        };
        if run.admitted {
            if old
                .get(&(run.owner.expect("indexed source owner"), run.occurrence))
                .is_some_and(|index| !previous[*index].admitted)
            {
                return Err(EditError::AmbiguousScope);
            }
            piece.push((after, run.bytes.clone()));
        } else if let Some(index) =
            old.get(&(run.owner.expect("indexed source owner"), run.occurrence))
        {
            if previous[*index].admitted {
                return Err(EditError::AmbiguousScope);
            }
            piece.push((before, previous[*index].bytes.clone()));
        }
    }
    let length = piece.iter().try_fold(0usize, |length, (_, bytes)| {
        length
            .checked_add(bytes.len())
            .ok_or(EditError::SizeOverflow)
    })?;
    let mut content = Vec::new();
    content
        .try_reserve_exact(length)
        .map_err(|error| EditError::Allocation(Arc::new(error)))?;
    for (source, bytes) in piece {
        content.extend_from_slice(&source.bytes()[bytes]);
    }
    Ok(content)
}

impl AppliedEdit {
    pub fn after(&self) -> &SourceVersion {
        &self.after
    }

    pub fn retained_bytes(&self) -> usize {
        self.selection.retained_bytes() + self.after.bytes().len()
    }

    /// Reverses this local transition using its original bytes, without recomputing a diff.
    pub fn inverse(&self) -> EditSelection {
        let mut offset: isize = 0;
        let replacement = self
            .selection
            .replacement
            .iter()
            .map(|replacement| {
                let start = replacement
                    .range
                    .start
                    .checked_add_signed(offset)
                    .expect("validated edit offset");
                offset += replacement.replacement.len() as isize - replacement.range.len() as isize;
                ByteReplacement {
                    range: start..start + replacement.replacement.len(),
                    source: self.selection.before.clone(),
                    replacement: replacement.range.clone(),
                }
            })
            .collect();
        EditSelection {
            before: self.after.clone(),
            replacement,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_syntax::source::Representation;

    #[test]
    fn rebase_accumulates_byte_shifts_across_duplicates_and_touching_ranges() {
        let version = |text: &str| {
            SourceVersion::new(text.as_bytes().to_vec(), Representation::GitCanonical).unwrap()
        };
        let before = version("abcdefg");
        let edit = |range, text: &str| ByteReplacement {
            range,
            source: version(text),
            replacement: 0..text.len(),
        };
        let applied = EditSelection {
            before: before.clone(),
            replacement: vec![edit(1..1, "++"), edit(3..4, "D"), edit(5..6, "")],
        }
        .apply()
        .unwrap();
        let selected = EditSelection {
            before: before.clone(),
            replacement: vec![
                edit(1..1, "++"),
                edit(2..3, "CC"),
                edit(3..4, "D"),
                edit(4..5, "EE"),
                edit(6..6, "!"),
            ],
        };
        let rebased = selected.rebase_over(&applied).unwrap();
        assert_eq!(rebased.apply().unwrap().after().text(), "a++bCCDEE!g");
        let conflicting = EditSelection {
            before,
            replacement: vec![edit(1..1, "-")],
        };
        assert!(matches!(
            conflicting.rebase_over(&applied),
            Err(EditError::Overlap)
        ));
    }
}
