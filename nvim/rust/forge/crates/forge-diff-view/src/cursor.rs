//! Project the comparison's immutable decisions into bounded pages.
use std::{collections::{BTreeMap, BTreeSet}, ops::Range, sync::Arc};
use forge_diff::{
    cache::AnalysisHandle, group_hunks, visible_groups, IntralineResult,
    ChunkLimits, DisplayChunk, DisplayHunk, DisplayRow, DisplaySource, DisplayState,
    FallbackReason, LineComparison, RawDiff, RawHunkId, RowCoordinates, RowKind,
};
use forge_syntax::source::{SourceSide, SourceVersion};
use forge_syntax::syntax::{HighlightedSource, HunkContext, SyntaxRange};


/// A verified unchanged run between two compact rows. Both coordinates count
/// the same lines, so only one source slice is needed to read either end.
#[derive(Clone, Debug)]
pub struct DisplayGap {
    old: Range<usize>,
    new: Range<usize>,
    bytes: Range<usize>,
    source: SourceVersion,
    upper: usize,
    lower: usize,
    up: bool,
    down: bool,
}

impl DisplayGap {
    pub fn old_lines(&self) -> Range<usize> {
        self.old.clone()
    }

    pub fn new_lines(&self) -> Range<usize> {
        self.new.clone()
    }

    pub fn up(&self) -> bool {
        self.up
    }

    pub fn down(&self) -> bool {
        self.down
    }

    /// Rows after the upper edit, nearest first.
    pub fn from_upper(&self) -> impl Iterator<Item = DisplayRow> + '_ {
        self.source.text()[self.bytes.clone()]
            .lines()
            .enumerate()
            .map(|(index, text)| self.row(index, self.upper, text))
    }

    /// Rows before the lower edit, nearest first. Reverse the batch for display.
    pub fn from_lower(&self) -> impl Iterator<Item = DisplayRow> + '_ {
        self.source.text()[self.bytes.clone()]
            .lines()
            .rev()
            .zip((0..self.old.len()).rev())
            .map(|(text, index)| self.row(index, self.lower, text))
    }

    fn row(&self, index: usize, group_index: usize, text: &str) -> DisplayRow {
        DisplayRow {
            group_index,
            text: self.source.view(text).expect("gap row belongs to its snapshot"),
            source: DisplaySource::Diff(RowCoordinates::Context {
                old_line: self.old.start + index,
                new_line: self.new.start + index,
            }),
            raw_id: None,
            comparison: LineComparison::default(),
        }
    }

}

/// Owns one immutable analysis and fixed context setting for the entire delivery lifecycle.
#[derive(Clone)]
pub struct DisplayCursor {
    diff: AnalysisHandle,
    group: Arc<Vec<DisplayHunk>>,
    group_index: usize,
    raw_index: usize,
    old: SourcePosition,
    new: SourcePosition,
    initialized: bool,
    terminal: Option<DisplayState>,
    emphasis: Option<(RawHunkId, bool)>,
    inline_replacements: bool,
    blank_run: Option<(RowKind, Range<usize>, bool)>,
    syntax_pair: Option<[HighlightedSource; 2]>,
    delimiter_syntax: [Option<HighlightedSource>; 2],
    hide_renames: bool,
    structural_rows: Option<(RawHunkId, bool)>,
    context: usize,
    structural: Arc<Vec<StructuralContext>>,
    selected_context: Option<Arc<BTreeSet<(usize, usize)>>>,
    planner: Option<ContextPlanner>,
    before_index: usize,
    after_index: usize,
    previous_group: Option<usize>,
    previous_old: Option<SourcePosition>,
    previous_new: Option<SourcePosition>,
    gap_emitted: bool,
}

#[derive(Clone, Default)]
struct StructuralContext {
    label: Option<String>,
    before: Vec<Candidate>,
    after: Vec<Candidate>,
}

#[derive(Clone, Default)]
struct ContextPlan {
    label: Option<String>,
    leading_scope: [Option<SyntaxRange>; 2],
    trailing_scope: [Option<SyntaxRange>; 2],
    selected: BTreeSet<(usize, usize)>,
}

type AdmitPredicate = Arc<dyn Fn(SourceSide, usize) -> bool + Send + Sync>;

#[derive(Clone)]
struct ContextPlanner {
    pending: Arc<Vec<DisplayHunk>>,
    pending_index: usize,
    peeked: Option<(DisplayHunk, ContextPlan)>,
    syntax: [Option<HighlightedSource>; 2],
    compact: bool,
    admit: Option<AdmitPredicate>,
    seen_openers: BTreeSet<(usize, usize)>,
    old_offsets: Option<Arc<Vec<usize>>>,
    new_offsets: Option<Arc<Vec<usize>>>,
}

impl ContextPlanner {
    fn plan_one(&self, diff: &RawDiff, group: &DisplayHunk, radius: usize) -> ContextPlan {
        let accepts = |side, row| self.admit.as_ref().is_none_or(|accept| accept(side, row));
        if self.compact {
            let mut plan = ContextPlan::default();
            for hunk in &diff.hunks()[group.raw_range.clone()] {
                for (side, lines) in [
                    (SourceSide::Old, &hunk.old_lines),
                    (SourceSide::New, &hunk.new_lines),
                ] {
                    // Only the edges of a contiguous changed run can reach unchanged context.
                    for row in lines.clone().take(radius).chain(lines.clone().rev().take(radius)) {
                        if accepts(side, row) {
                            for neighbor in row.saturating_sub(radius)..=row.saturating_add(radius) {
                                if let Some(pair) = unchanged_coordinates(diff, side, neighbor)
                                    && group.old_lines.contains(&pair.0)
                                    && group.new_lines.contains(&pair.1)
                                {
                                    plan.selected.insert(pair);
                                }
                            }
                        }
                    }
                }
            }
            plan
        } else {
            ContextPlan::collect(diff, group, &|side, row| {
                let source = self.syntax[usize::from(side == SourceSide::New)].as_ref();
                let Some(source) = source.filter(|_| accepts(side, row)) else {
                    return (None, 0..0);
                };
                (
                    source.hunk_context(row),
                    source.forward_context(row).unwrap_or_default(),
                )
            })
        }
    }

    fn next_raw_group(&self) -> Option<&DisplayHunk> {
        self.peeked
            .as_ref()
            .map(|(group, _)| group)
            .or_else(|| self.pending.get(self.pending_index))
    }
}

impl ContextPlan {
    fn collect(
        diff: &RawDiff,
        group: &DisplayHunk,
        context_at: &impl Fn(SourceSide, usize) -> (Option<HunkContext>, Range<usize>),
    ) -> Self {
        let mut plan = Self::default();
        if diff.source().old().bytes().is_empty() || diff.source().new_side().bytes().is_empty() {
            return plan;
        }
        let mut label_scope: Option<(SourceSide, SyntaxRange)> = None;
        let mut record_row = |index: usize, side: SourceSide, row: usize| -> Option<usize> {
            let (enclosing, forward) = context_at(side, row);
            plan.selected
                .extend(forward.filter_map(|line| unchanged_coordinates(diff, side, line)));
            let context = enclosing?;
            plan.leading_scope[index].get_or_insert(context.scope);
            plan.trailing_scope[index] = Some(context.scope);
            if label_scope.is_none() || side == SourceSide::New {
                label_scope = Some((side, context.scope));
            }
            for row in context.before.into_iter().chain(context.after) {
                if let Some(coordinates) = unchanged_coordinates(diff, side, row) {
                    plan.selected.insert(coordinates);
                }
            }
            Some(context.scope.end.row)
        };
        for (index, side) in [(0, SourceSide::Old), (1, SourceSide::New)] {
            for hunk in &diff.hunks()[group.raw_range.clone()] {
                let lines = if side == SourceSide::Old {
                    &hunk.old_lines
                } else {
                    &hunk.new_lines
                };
                if lines.len() <= 32 {
                    for row in lines.clone() {
                        record_row(index, side, row);
                    }
                } else {
                    let head_end = lines.start + 4;
                    let tail_start = lines.end - 4;
                    let mut row = lines.start;
                    while row < lines.end {
                        let scope_end = record_row(index, side, row);
                        if row + 1 < head_end || row >= tail_start {
                            row += 1;
                        } else if let Some(end_row) = scope_end
                            && end_row > row
                            && end_row < tail_start
                        {
                            row = end_row + 1;
                        } else {
                            row = tail_start;
                        }
                    }
                }
            }
        }
        if let Some((side, scope)) = label_scope {
            let source = match side {
                SourceSide::Old => diff.source().old().text(),
                SourceSide::New => diff.source().new_side().text(),
            };
            let start = source[..scope.start_byte]
                .rfind('\n')
                .map_or(0, |position| position + 1);
            let end = source[start..]
                .find('\n')
                .map_or(source.len(), |position| start + position);
            plan.label = Some(source[start..end].trim().to_owned());
        }
        plan
    }

    fn related(&self, next: &Self) -> bool {
        for side in [1, 0] {
            if let (Some(previous), Some(next)) =
                (self.trailing_scope[side], next.leading_scope[side])
            {
                return (previous.start_byte <= next.start_byte
                    && previous.end_byte >= next.end_byte)
                    || (next.start_byte <= previous.start_byte
                        && next.end_byte >= previous.end_byte);
            }
        }
        false
    }

    fn extend(&mut self, next: Self) {
        if next.label.is_some() {
            self.label = next.label;
        }
        for side in 0..2 {
            if next.trailing_scope[side].is_some() {
                self.trailing_scope[side] = next.trailing_scope[side];
            }
        }
        self.selected.extend(next.selected);
    }
}

#[derive(Clone, Copy, Default)]
struct SourcePosition {
    line: usize,
    byte: usize,
}

#[derive(Clone)]
struct Candidate {
    coordinates: RowCoordinates,
    raw_id: Option<RawHunkId>,
    bytes: Range<usize>,
    advance_old: usize,
    advance_new: usize,
    structural_before: Option<bool>,
}

impl DisplayCursor {
    /// Returns the source declaration introducing a group's innermost changed scope.
    pub fn context_label(&self, index: usize) -> Option<&str> {
        self.structural.get(index)?.label.as_deref()
    }

    /// Merges related scopes across at most twice the context radius between padded windows.
    /// Raw identities remain intact. Shared boundaries appear once, outside changed rows.
    pub fn with_syntax_context(
        self,
        old: Option<&HighlightedSource>,
        new: Option<&HighlightedSource>,
    ) -> Self {
        self.plan_context([old, new], false, None)
    }

    /// Groups nearby changes and emits shared scope boundaries once per file.
    /// Context coordinates and byte ranges must address this cursor's source pair.
    pub fn with_context(
        self,
        context_at: impl Fn(SourceSide, usize) -> Option<HunkContext>,
    ) -> Self {
        self.with_context_plan(|diff, group| {
            ContextPlan::collect(diff, group, &|side, row| (context_at(side, row), 0..0))
        })
    }

    /// Include unchanged rows inside the padded hunk ranges for a captured excerpt.
    pub fn with_line_context(self) -> Self {
        self.plan_context([None, None], true, None)
    }

    /// Plan layout context from admitted edits only. Both sides retain original coordinates.
    pub fn plan_context(
        mut self,
        syntax: [Option<&HighlightedSource>; 2],
        compact: bool,
        admit: Option<AdmitPredicate>,
    ) -> Self {
        let syntax_owned = syntax.map(|s| s.cloned());
        self.delimiter_syntax = syntax_owned.clone();
        let pending = std::mem::take(&mut self.group);
        self.structural = Arc::new(Vec::new());
        self.selected_context = admit.is_some().then(|| Arc::new(BTreeSet::new()));
        self.planner = Some(ContextPlanner {
            pending,
            pending_index: 0,
            peeked: None,
            syntax: syntax_owned,
            compact,
            admit,
            seen_openers: BTreeSet::new(),
            old_offsets: None,
            new_offsets: None,
        });
        self
    }

    fn prepare_next_group(&mut self) -> bool {
        let Some(mut planner) = self.planner.take() else {
            return false;
        };
        let (mut group, mut plan) = if let Some(peeked) = planner.peeked.take() {
            peeked
        } else if let Some(next) = planner.pending.get(planner.pending_index).cloned() {
            planner.pending_index += 1;
            let plan = planner.plan_one(&self.diff, &next, self.context);
            (next, plan)
        } else {
            self.planner = Some(planner);
            return false;
        };
        while let Some(next) = planner.pending.get(planner.pending_index).cloned() {
            if group.raw_range.end == next.raw_range.start
                && next.old_lines.start.saturating_sub(group.old_lines.end)
                    <= self.context.saturating_mul(2)
                && next.new_lines.start.saturating_sub(group.new_lines.end)
                    <= self.context.saturating_mul(2)
            {
                let next_plan = planner.plan_one(&self.diff, &next, self.context);
                if plan.related(&next_plan) {
                    planner.pending_index += 1;
                    group.old_lines.end = group.old_lines.end.max(next.old_lines.end);
                    group.new_lines.end = group.new_lines.end.max(next.new_lines.end);
                    group.raw_range.end = next.raw_range.end;
                    group.counts.0 += next.counts.0;
                    group.counts.1 += next.counts.1;
                    group.raw_ids.extend(next.raw_ids);
                    plan.extend(next_plan);
                } else {
                    planner.pending_index += 1;
                    planner.peeked = Some((next, next_plan));
                    break;
                }
            } else {
                break;
            }
        }
        if let Some(selected) = &mut self.selected_context {
            Arc::make_mut(selected).extend(&plan.selected);
        }
        let hunks = self.diff.hunks();
        let first = &hunks[group.raw_range.start];
        let last = &hunks[group.raw_range.end - 1];
        let visible_old = first.old_lines.start..last.old_lines.end;
        let visible_new = first.new_lines.start..last.new_lines.end;
        let in_any_group_visible = |old: usize, new: usize| -> bool {
            if visible_old.contains(&old) && visible_new.contains(&new) {
                return true;
            }
            let idx = self.group.partition_point(|g| {
                hunks[g.raw_range.end - 1].old_lines.end <= old
            });
            if let Some(g) = self.group.get(idx) {
                let gf = &hunks[g.raw_range.start];
                let gl = &hunks[g.raw_range.end - 1];
                if (gf.old_lines.start..gl.old_lines.end).contains(&old)
                    && (gf.new_lines.start..gl.new_lines.end).contains(&new)
                {
                    return true;
                }
            }
            if let Some((pg, _)) = &planner.peeked {
                let pf = &hunks[pg.raw_range.start];
                let pl = &hunks[pg.raw_range.end - 1];
                if (pf.old_lines.start..pl.old_lines.end).contains(&old)
                    && (pf.new_lines.start..pl.new_lines.end).contains(&new)
                {
                    return true;
                }
            }
            let rest = &planner.pending[planner.pending_index..];
            let pidx = rest.partition_point(|g| {
                hunks[g.raw_range.end - 1].old_lines.end <= old
            });
            if let Some(g) = rest.get(pidx) {
                let gf = &hunks[g.raw_range.start];
                let gl = &hunks[g.raw_range.end - 1];
                if (gf.old_lines.start..gl.old_lines.end).contains(&old)
                    && (gf.new_lines.start..gl.new_lines.end).contains(&new)
                {
                    return true;
                }
            }
            false
        };
        let next_raw_start = planner
            .next_raw_group()
            .map(|g| {
                let nf = &hunks[g.raw_range.start];
                (nf.old_lines.start, nf.new_lines.start)
            });
        let mut context = StructuralContext {
            label: plan.label,
            ..Default::default()
        };
        if !plan.selected.is_empty() {
            for (old, new) in plan.selected {
                if in_any_group_visible(old, new) {
                    continue;
                }
                let before = old < visible_old.start && new < visible_new.start;
                let after = old >= visible_old.end && new >= visible_new.end;
                if before {
                    if !planner.seen_openers.insert((old, new)) {
                        continue;
                    }
                } else if after {
                    if planner.admit.is_none()
                        && let Some((next_old, next_new)) = next_raw_start
                        && next_old < old
                        && next_new < new
                    {
                        continue;
                    }
                } else {
                    continue;
                }
                let old_offsets = planner.old_offsets.get_or_insert_with(|| {
                    Arc::new(source_offsets(self.diff.source().old().bytes()))
                });
                let new_offsets = planner.new_offsets.get_or_insert_with(|| {
                    Arc::new(source_offsets(self.diff.source().new_side().bytes()))
                });
                let Some(&old_byte) = old_offsets.get(old) else {
                    continue;
                };
                let Some(&new_byte) = new_offsets.get(new) else {
                    continue;
                };
                let (bytes, advance_old) = line_range(self.diff.source().old().bytes(), old_byte);
                let (_, advance_new) = line_range(self.diff.source().new_side().bytes(), new_byte);
                let candidate = Candidate {
                    coordinates: RowCoordinates::Context {
                        old_line: old,
                        new_line: new,
                    },
                    raw_id: None,
                    bytes,
                    advance_old,
                    advance_new,
                    structural_before: Some(before),
                };
                if before {
                    context.before.push(candidate);
                } else {
                    context.after.push(candidate);
                }
            }
        }
        Arc::make_mut(&mut self.group).push(group);
        Arc::make_mut(&mut self.structural).push(context);
        self.planner = Some(planner);
        true
    }

    /// Check whether an unchanged row belongs to the planned context of a surviving edit.
    pub fn admits_context(&self, row: &DisplayRow) -> bool {
        self.selected_context.as_ref().is_none_or(|selected| {
            row.old_coordinate().zip(row.new_coordinate())
                .is_some_and(|(old, new)| selected.contains(&(old.line, new.line)))
        })
    }

    fn with_context_plan(
        mut self,
        mut plan_for: impl FnMut(&RawDiff, &DisplayHunk) -> ContextPlan,
    ) -> Self {
        let old_offset = source_offsets(self.diff.source().old().bytes());
        let new_offset = source_offsets(self.diff.source().new_side().bytes());
        let mut grouped: Vec<(DisplayHunk, ContextPlan)> = Vec::new();
        for next in Arc::unwrap_or_clone(std::mem::take(&mut self.group)) {
            let context = plan_for(&self.diff, &next);
            if let Some((previous, previous_context)) = grouped.last_mut()
                && previous.raw_range.end == next.raw_range.start
                && next.old_lines.start.saturating_sub(previous.old_lines.end)
                    <= self.context.saturating_mul(2)
                && next.new_lines.start.saturating_sub(previous.new_lines.end)
                    <= self.context.saturating_mul(2)
                && previous_context.related(&context)
            {
                previous.old_lines.end = previous.old_lines.end.max(next.old_lines.end);
                previous.new_lines.end = previous.new_lines.end.max(next.new_lines.end);
                previous.raw_range.end = next.raw_range.end;
                previous.counts.0 += next.counts.0;
                previous.counts.1 += next.counts.1;
                previous.raw_ids.extend(next.raw_ids);
                previous_context.extend(context);
            } else {
                grouped.push((next, context));
            }
        }
        let (group, mut plan): (Vec<_>, Vec<_>) = grouped.into_iter().unzip();
        self.group = Arc::new(group);
        let visible: Vec<_> = self
            .group
            .iter()
            .map(|group| {
                let first = &self.diff.hunks()[group.raw_range.start];
                let last = &self.diff.hunks()[group.raw_range.end - 1];
                (
                    first.old_lines.start..last.old_lines.end,
                    first.new_lines.start..last.new_lines.end,
                )
            })
            .collect();
        let mut owner = BTreeMap::new();
        // Shared opening rows belong to the first group and closing rows to the last.
        for (index, context) in plan.iter_mut().enumerate() {
            context.selected.retain(|&(old, new)| {
                let candidate = visible.partition_point(|(range, _)| range.end <= old);
                !visible
                    .get(candidate)
                    .is_some_and(|(old_range, new_range)| {
                        old_range.contains(&old) && new_range.contains(&new)
                    })
            });
            for &(old, new) in &context.selected {
                if old < visible[index].0.start && new < visible[index].1.start {
                    owner.entry((old, new)).or_insert(index);
                } else if old >= visible[index].0.end && new >= visible[index].1.end {
                    owner.insert((old, new), index);
                }
            }
        }
        let structural = plan
            .into_iter()
            .enumerate()
            .map(|(index, plan)| {
                let mut context = StructuralContext {
                    label: plan.label,
                    ..Default::default()
                };
                for (old, new) in plan.selected {
                    if owner.get(&(old, new)) != Some(&index) {
                        continue;
                    }
                    let before = old < visible[index].0.start && new < visible[index].1.start;
                    let Some(&old_byte) = old_offset.get(old) else {
                        continue;
                    };
                    let Some(&new_byte) = new_offset.get(new) else {
                        continue;
                    };
                    let (bytes, advance_old) = line_range(self.diff.source().old().bytes(), old_byte);
                    let (_, advance_new) = line_range(self.diff.source().new_side().bytes(), new_byte);
                    let candidate = Candidate {
                        coordinates: RowCoordinates::Context {
                            old_line: old,
                            new_line: new,
                        },
                        raw_id: None,
                        bytes,
                        advance_old,
                        advance_new,
                        structural_before: Some(before),
                    };
                    if before {
                        context.before.push(candidate);
                    } else {
                        context.after.push(candidate);
                    }
                }
                context
            })
            .collect();
        self.structural = Arc::new(structural);
        self
    }

    pub fn group(&self, index: usize) -> Option<&DisplayHunk> {
        self.group.get(index)
    }

    /// Recover both sides of one-sided edits from their raw boundaries.
    /// A hidden raw edit interrupts the run, even when its net line count is zero.
    pub fn gap_between(&self, upper: &DisplayRow, lower: &DisplayRow) -> Option<DisplayGap> {
        let first = self.group(upper.group_index)?;
        let second = self.group(lower.group_index)?;
        let hunks = self.diff.hunks();
        let last_edit = &hunks[first.raw_range.end - 1];
        let next_edit = &hunks[second.raw_range.start];
        let (old_start, new_start, start) = self.boundary(upper, true)?;
        let (old_end, new_end, end) = self.boundary(lower, false)?;
        let old = old_start..old_end;
        let new = new_start..new_end;
        if old.is_empty() || old.len() != new.len() || start >= end {
            return None;
        }
        let down = old.start >= last_edit.old_lines.end && new.start >= last_edit.new_lines.end;
        let up = old.end <= next_edit.old_lines.start && new.end <= next_edit.new_lines.start;
        if upper.group_index != lower.group_index {
            if !(up && down && first.raw_range.end == second.raw_range.start) {
                return None;
            }
        }
        let boundary = hunks.partition_point(|h| h.old_lines.end <= old.start && h.new_lines.end <= new.start);
        if boundary > 0
            && (hunks[boundary - 1].old_lines.end > old.start
                || hunks[boundary - 1].new_lines.end > new.start)
            || hunks.get(boundary).is_some_and(|hunk| {
                hunk.old_lines.start < old.end || hunk.new_lines.start < new.end
            })
        {
            return None;
        }
        Some(DisplayGap {
            old,
            new,
            bytes: start..end,
            source: self.diff.source().old().clone(),
            upper: upper.group_index,
            lower: lower.group_index,
            up,
            down: down || !up,
        })
    }

    fn boundary(&self, row: &DisplayRow, after: bool) -> Option<(usize, usize, usize)> {
        let group = self.group(row.group_index)?;
        if let Some(identity) = row.raw_id {
            let index = match row.source {
                DisplaySource::Diff(RowCoordinates::Removed { old_line }) =>
                    self.diff.hunks().partition_point(|h| h.old_lines.end <= old_line),
                DisplaySource::Diff(RowCoordinates::Added { new_line }) =>
                    self.diff.hunks().partition_point(|h| h.new_lines.end <= new_line),
                _ => return None,
            };
            if !group.raw_range.contains(&index) { return None; }
            let hunk = &self.diff.hunks()[index];
            if hunk.id != identity {
                return None;
            }
            return if after {
                Some((hunk.old_lines.end, hunk.new_lines.end, hunk.old_bytes.end))
            } else {
                Some((
                    hunk.old_lines.start,
                    hunk.new_lines.start,
                    hunk.old_bytes.start,
                ))
            };
        }
        let old = row.old_coordinate()?.line;
        let new = row.new_coordinate()?.line;
        let context = self.structural.get(row.group_index)?;
        let step = usize::from(after);
        for candidates in [&context.before, &context.after] {
            let at = candidates.partition_point(|c| c.coordinates.old_line() < Some(old));
            if let Some(anchor) = candidates.get(at).filter(|c| c.coordinates ==
                (RowCoordinates::Context { old_line: old, new_line: new })) {
                return Some((old + step, new + step, if after { anchor.advance_old } else { anchor.bytes.start }));
            }
        }
        // Ordinary context between grouped raw edits starts at the preceding
        // edit's end. It has no separate structural-context candidate.
        let hunks = &self.diff.hunks()[group.raw_range.clone()];
        let next = hunks.partition_point(|h| h.old_lines.end <= old && h.new_lines.end <= new);
        let previous = hunks.get(next.checked_sub(1)?)?;
        let limit = hunks.get(next)?;
        if old >= limit.old_lines.start || new >= limit.new_lines.start { return None; }
        let mut byte = previous.old_bytes.end;
        for _ in previous.old_lines.end..old + step {
            byte = line_range(self.diff.source().old().bytes(), byte).1;
        }
        Some((old + step, new + step, byte))
    }

    /// Groups nearby edits while omitting ordinary context outside each group.
    /// Structural context and unchanged rows between grouped edits remain visible.
    pub fn new(diff: AnalysisHandle, context: usize) -> Self {
        let mut group = group_hunks(&diff, context);
        // A display-only payload is reviewed as one file. Keep the raw edit identities
        // and bounded row delivery without advertising separately selectable hunks.
        if diff.source().display_only() && group.len() > 1 {
            let last = group.last().expect("multiple groups");
            let (old_end, new_end, raw_end) =
                (last.old_lines.end, last.new_lines.end, last.raw_range.end);
            let counts = group
                .iter()
                .fold((0, 0), |(a, r), h| (a + h.counts.0, r + h.counts.1));
            group.truncate(1);
            let first = &mut group[0];
            first.counts = counts;
            first.old_lines.end = old_end;
            first.new_lines.end = new_end;
            first.raw_range.end = raw_end;
            first.raw_ids = diff.hunks().iter().map(|hunk| hunk.id).collect();
        }
        Self {
            diff,
            group: Arc::new(group),
            group_index: 0,
            raw_index: 0,
            old: SourcePosition::default(),
            new: SourcePosition::default(),
            initialized: false,
            terminal: None,
            emphasis: None,
            inline_replacements: false,
            blank_run: None,
            syntax_pair: None,
            delimiter_syntax: [None, None],
            hide_renames: false,
            structural_rows: None,
            context,
            structural: Default::default(),
            selected_context: None,
            planner: None,
            before_index: 0,
            after_index: 0,
            previous_group: None,
            previous_old: None,
            previous_new: None,
            gap_emitted: false,
        }
    }

    /// Omit complete method moves before grouping context. Retain the original
    /// raw indices so a neighboring hunk can never stage the hidden move.
    pub fn without_method_moves(
        mut self,
        before: &HighlightedSource,
        after: &HighlightedSource,
    ) -> Self {
        let hunks = self.diff.hunks();
        if !hunks.iter().any(|hunk| hunk.old_lines.is_empty())
            || !hunks.iter().any(|hunk| hunk.new_lines.is_empty())
            || self.diff.source().display_only()
            || before.language() != after.language()
            || before.source_identity() != self.diff.source().old().identity()
            || after.source_identity() != self.diff.source().new_side().identity()
        {
            return self;
        }
        let Ok(methods) = before.unchanged_methods(after) else {
            return self;
        };
        let mut hidden = BTreeSet::new();
        for method in methods {
            let old = hunks.partition_point(|h| h.old_lines.end <= method.old.start);
            let new = hunks.partition_point(|h| h.new_lines.end <= method.new.start);
            let (Some(deletion), Some(addition)) = (hunks.get(old), hunks.get(new)) else {
                continue;
            };
            if deletion.new_lines.is_empty()
                && addition.old_lines.is_empty()
                && covers_method(before, &deletion.old_lines, &method.old)
                && covers_method(after, &addition.new_lines, &method.new)
            {
                hidden.extend([old, new]);
            }
        }
        if !hidden.is_empty() {
            self.group = Arc::new(visible_groups(&self.diff, self.context, &hidden));
        }
        self
    }

    /// Selects the nearest changed group without projecting preceding groups.
    /// Row delivery remains bounded by `ChunkLimits`, including large added files.
    pub fn at_source_line(
        diff: AnalysisHandle,
        context: usize,
        side: SourceSide,
        line: usize,
    ) -> Self {
        let mut cursor = Self::new(diff, context);
        let selected = cursor
            .group
            .iter()
            .min_by_key(|group| {
                let range = match side {
                    SourceSide::Old => &group.old_lines,
                    SourceSide::New => &group.new_lines,
                };
                if line < range.start {
                    range.start - line
                } else {
                    line.saturating_sub(range.end.saturating_sub(1))
                }
            })
            .cloned();
        cursor.group = Arc::new(selected.into_iter().collect());
        cursor
    }

    /// Select only display groups intersecting either exact source extent.
    /// Consumers still filter individual rows when a group spans adjacent declarations.
    pub fn within_source_ranges(
        diff: AnalysisHandle,
        context: usize,
        old: Option<Range<usize>>,
        new: Option<Range<usize>>,
    ) -> Self {
        let mut cursor = Self::new(diff, context);
        Arc::make_mut(&mut cursor.group).retain(|group| {
            old.as_ref().is_some_and(|range| {
                range.start < group.old_lines.end && group.old_lines.start < range.end
            }) || new.as_ref().is_some_and(|range| {
                range.start < group.new_lines.end && group.new_lines.start < range.end
            })
        });
        cursor
    }

    /// Keep the new source once when both sides of each raw change are visible.
    pub fn enable_inline_replacements(&mut self) {
        self.inline_replacements = true;
    }

    /// Use existing parse trees for inline comparisons without re-parsing a page.
    pub fn enable_structural_matching(
        &mut self,
        before: &HighlightedSource,
        after: &HighlightedSource,
    ) {
        self.syntax_pair = Some([before.clone(), after.clone()]);
        self.delimiter_syntax = [Some(before.clone()), Some(after.clone())];
    }

    /// Suppress matching reference edits using the current file's parse trees.
    pub fn hide_rename_references(&mut self) {
        self.hide_renames = true;
    }

    /// Emit bounded batches while allowing one complete source line beyond the byte target.
    /// Preserve the cursor for a zero budget without splitting source text.
    pub fn next_rows(&mut self, limits: ChunkLimits) -> DisplayChunk {
        let phase = self.diff.profile().measure(if self.initialized {
            "view.page"
        } else {
            "view.first_page"
        });
        let chunk = self.project_rows(limits);
        phase.finish(forge_syntax::profile::Outcome::Completed, chunk.rows.len(), chunk.text_bytes);
        chunk
    }

    fn project_rows(&mut self, limits: ChunkLimits) -> DisplayChunk {
        let decoration_limit = limits.decorations.min(ChunkLimits::MAX.decorations);
        let row_limit = limits.rows.min(ChunkLimits::MAX.rows).min(decoration_limit);
        let byte_limit = limits.text_bytes.min(ChunkLimits::MAX.text_bytes);
        let mut chunk = DisplayChunk {
            rows: Vec::new(),
            text_bytes: 0,
            decorations: 0,
            state: self.terminal.clone().unwrap_or(DisplayState::More),
        };
        if self.terminal.is_some() || row_limit == 0 || byte_limit == 0 {
            return chunk;
        }
        while chunk.rows.len() < row_limit {
            let Some(candidate) = self.next_candidate() else {
                self.terminal = Some(DisplayState::Complete);
                chunk.state = DisplayState::Complete;
                return chunk;
            };
            if let Some((gap, continuation)) = self.gap_row(&candidate) {
                let charge = gap.text.len() + 1;
                if !chunk.rows.is_empty() && charge > byte_limit.saturating_sub(chunk.text_bytes) {
                    break;
                }
                if chunk.decorations >= decoration_limit {
                    break;
                }
                if let Some((old, new)) = continuation {
                    self.previous_old = Some(old);
                    self.previous_new = Some(new);
                }
                self.gap_emitted = true;
                chunk.text_bytes += charge;
                chunk.decorations += 1;
                chunk.rows.push(gap);
                continue;
            }
            let source = if candidate.coordinates.kind() == RowKind::Added {
                self.diff.source().new_side().text()
            } else {
                self.diff.source().old().text()
            };
            let text = &source[candidate.bytes.clone()];
            let charge = text.len() + 1;
            if !chunk.rows.is_empty() && charge > byte_limit.saturating_sub(chunk.text_bytes) {
                break;
            }
            let blank = candidate.raw_id.is_some() && text.trim().is_empty();
            let mut comparison = self.row_comparison(&candidate, decoration_limit);
            if let RowCoordinates::Added { new_line } = candidate.coordinates
                && let Some(old_line) = comparison.counterpart
                // A displaced row can change lexical scope. Keep its explicit
                // indentation edits when its origin is outside this replacement.
                && self.diff.hunks()[self.raw_index].old_lines.contains(&old_line)
                && let Some(removals) = comparison.inline.as_mut()
                && let Some([before, after]) = &self.syntax_pair
                && let Some(old_text) = before.source_row(old_line)
                && let Some(new_text) = after.source_row(new_line)
                && let Some(old_code) = before.unindented_code(old_line)
                && let Some(new_code) = after.unindented_code(new_line)
            {
                let old_indent = old_text.len() - old_code.len();
                let new_indent = new_text.len() - new_code.len();
                if old_text[..old_indent] != new_text[..new_indent] {
                    removals.retain(|part| {
                        part.old_line.is_some_and(|line| line != old_line)
                            || part.column > new_indent
                            || part.old_column + part.text.len() > old_indent
                    });
                    comparison.spans.retain_mut(|span| {
                        span.start = span.start.max(new_indent);
                        span.start < span.end
                    });
                    if old_code == new_code && removals.is_empty() && comparison.spans.is_empty() {
                        comparison.structural = Some(forge_diff::StructuralRow {
                            old: old_line..old_line + 1,
                            new: new_line..new_line + 1,
                            change: forge_diff::StructuralChange::Preserved,
                        });
                    }
                }
            }
            if candidate.raw_id.is_some() && self.closer_follows_opener(&candidate) {
                comparison.whole_line_change = true;
            }
            if blank && comparison.counterpart.is_none() {
                comparison.whole_line_change = self.enclosed_blank(&candidate);
            }
            let hidden =
                candidate.coordinates.kind() == RowKind::Removed && comparison.inline.is_some();
            if !hidden {
                let virtual_count = comparison.inline.as_ref().map_or(0, Vec::len);
                if comparison.spans.len() + 1 + virtual_count > decoration_limit
                    && comparison.inline.is_none()
                {
                    comparison.spans.clear();
                    comparison.fallback = Some(FallbackReason::DecorationLimit);
                }
                let decoration_charge = comparison.spans.len() + 1 + virtual_count;
                if !chunk.rows.is_empty()
                    && decoration_charge > decoration_limit.saturating_sub(chunk.decorations)
                {
                    break;
                }
                let source = if candidate.coordinates.kind() == RowKind::Added {
                    self.diff.source().new_side()
                } else {
                    self.diff.source().old()
                };
                chunk.rows.push(DisplayRow {
                    group_index: self.group_index,
                    text: source.slice(candidate.bytes.clone()),
                    source: DisplaySource::Diff(candidate.coordinates),
                    raw_id: candidate.raw_id,
                    comparison,
                });
                chunk.text_bytes += charge;
                chunk.decorations += decoration_charge;
            }
            if self.previous_group != Some(self.group_index) {
                self.previous_old = None;
                self.previous_new = None;
            }
            self.previous_group = Some(self.group_index);
            if let Some(old) = candidate.coordinates.old_line() {
                self.previous_old = Some(SourcePosition {
                    line: old,
                    byte: candidate.advance_old,
                });
            }
            if let Some(new) = candidate.coordinates.new_line() {
                self.previous_new = Some(SourcePosition {
                    line: new,
                    byte: candidate.advance_new,
                });
            }
            self.gap_emitted = false;
            if let Some(before) = candidate.structural_before {
                if before {
                    self.before_index += 1;
                } else {
                    self.after_index += 1;
                }
                continue;
            }
            if candidate.coordinates.old_line().is_some() {
                self.old.line += 1;
                self.old.byte = candidate.advance_old;
            }
            if candidate.coordinates.new_line().is_some() {
                self.new.line += 1;
                self.new.byte = candidate.advance_new;
            }
        }
        chunk
    }

    fn gap_row(
        &self,
        next: &Candidate,
    ) -> Option<(DisplayRow, Option<(SourcePosition, SourcePosition)>)> {
        if self.gap_emitted || self.previous_group != Some(self.group_index) {
            return None;
        }
        let distance = |previous: Option<SourcePosition>, next: Option<usize>| {
            previous
                .zip(next)
                .map(|(previous, next)| next.saturating_sub(previous.line + 1))
        };
        let old_gap = distance(self.previous_old, next.coordinates.old_line());
        let new_gap = distance(self.previous_new, next.coordinates.new_line());
        if old_gap.is_none_or(|gap| gap == 0) && new_gap.is_none_or(|gap| gap == 0) {
            return None;
        }
        let (text, source, continuation) =
            match (old_gap, new_gap, self.previous_old, self.previous_new) {
                (Some(1), Some(1), Some(old), Some(new)) => {
                    let (range, old_byte) = line_range(self.diff.source().old().bytes(), old.byte);
                    let new_byte = line_range(self.diff.source().new_side().bytes(), new.byte).1;
                    let old = SourcePosition {
                        line: old.line + 1,
                        byte: old_byte,
                    };
                    let new = SourcePosition {
                        line: new.line + 1,
                        byte: new_byte,
                    };
                    (
                        self.diff.source().old().slice(range),
                        DisplaySource::Diff(RowCoordinates::Context {
                            old_line: old.line,
                            new_line: new.line,
                        }),
                        Some((old, new)),
                    )
                }
                _ => {
                    let source = if next.coordinates.kind() == RowKind::Added {
                        self.diff.source().new_side().text()
                    } else {
                        self.diff.source().old().text()
                    };
                    let text = &source[next.bytes.clone()];
                    let indent = &text[..text.len() - text.trim_start().len()];
                    (format!("{indent}...").into(), DisplaySource::Gap, None)
                }
            };
        Some((
            DisplayRow {
                group_index: self.group_index,
                text,
                source,
                raw_id: None,
                comparison: LineComparison::default(),
            },
            continuation,
        ))
    }

    // Inspect each blank run once, even when it spans delivery pages. Both
    // neighbours must be whole changes on the same side of the same edit.
    fn enclosed_blank(&mut self, candidate: &Candidate) -> bool {
        let kind = candidate.coordinates.kind();
        let hunk = &self.diff.hunks()[self.raw_index];
        let (source, bytes, lines, line, syntax) = match candidate.coordinates {
            RowCoordinates::Removed { old_line } => (
                self.diff.source().old(),
                &hunk.old_bytes,
                &hunk.old_lines,
                old_line,
                0,
            ),
            RowCoordinates::Added { new_line } => (
                self.diff.source().new_side(),
                &hunk.new_bytes,
                &hunk.new_lines,
                new_line,
                1,
            ),
            RowCoordinates::Context { .. } => return false,
        };
        if let Some((side, range, filled)) = &self.blank_run
            && *side == kind
            && range.contains(&line)
        {
            return *filled;
        }
        let before = source.text()[bytes.start..candidate.bytes.start]
            .lines()
            .next_back();
        let mut following = source.text()[candidate.bytes.start..bytes.end]
            .lines()
            .enumerate();
        let next = following.find(|(_, text)| !text.trim().is_empty());
        let end = next.map_or(lines.end, |(offset, _)| line + offset);
        let full = |index: usize, text: &str| {
            let offset = index - lines.start;
            if let Some((id, true)) = &self.structural_rows
                && let Some(rows) = self.diff.structural_rows(self.raw_index, self.hide_renames)
                && *id == hunk.id
            {
                let row = &rows[offset + if syntax == 1 { hunk.old_lines.len() } else { 0 }];
                if row.inline.is_some() && row.structural.is_none() {
                    return false;
                }
                if let Some(unit) = &row.structural {
                    return matches!(
                        unit.change,
                        forge_diff::StructuralChange::Added | forge_diff::StructuralChange::Removed
                    ) && (row.whole_line_change
                        || !forge_syntax::syntax::delimiters_only(text));
                }
            } else if let Some((id, _)) = &self.emphasis
                && let Some(result) = self.diff.replacement(self.raw_index)
                && *id == hunk.id
                && result.pairs.iter().any(|pair| {
                    if syntax == 0 {
                        pair.old == offset
                    } else {
                        pair.new == offset
                    }
                })
            {
                return false;
            }
            !forge_syntax::syntax::delimiters_only(text)
                || self.syntax_pair.as_ref().is_some_and(|pair|
                    whole_delimiter_owner(&pair[syntax], index, hunk, syntax))
        };
        let filled = before.is_some_and(|text| full(line - 1, text))
            && next.is_some_and(|(_, text)| full(end, text));
        self.blank_run = Some((kind, line..end, filled));
        filled
    }

    fn closer_follows_opener(&self, candidate: &Candidate) -> bool {
        let (side, line) = match candidate.coordinates {
            RowCoordinates::Removed { old_line } => (0, old_line),
            RowCoordinates::Added { new_line } => (1, new_line),
            RowCoordinates::Context { .. } => return false,
        };
        let Some(syntax) = self.delimiter_syntax[side].as_ref() else { return false };
        let Some(open) = syntax.matching_opener_line(line) else {
            return false;
        };
        let punctuation = syntax.source_row(open).is_some_and(forge_syntax::syntax::delimiters_only);
        let hunks = self.diff.hunks();
        let index = hunks.partition_point(|h| if side == 0 { h.old_lines.end } else { h.new_lines.end } <= open);
        let Some(hunk) = hunks.get(index) else { return false };
        let lines = if side == 0 { &hunk.old_lines } else { &hunk.new_lines };
        if !lines.contains(&open) { return false; }
        let offset = open - lines.start;
        if self.syntax_pair.is_some()
            && let Some(rows) = self.diff.structural_rows(index, self.hide_renames)
        {
            return whole_opener(&rows[offset + side * hunk.old_lines.len()], punctuation);
        }
        if punctuation {
            return whole_delimiter_owner(syntax, open, hunk, side);
        }
        let Some(result) = self.diff.replacement(index) else { return true };
        !result.pairs.iter().any(|pair| if side == 0 { pair.old == offset } else { pair.new == offset })
    }

    fn row_comparison(&mut self, candidate: &Candidate, decoration_limit: usize) -> LineComparison {
        let Some(identity) = candidate.raw_id else {
            return LineComparison::default();
        };
        let hunk = &self.diff.hunks()[self.raw_index];
        if self.syntax_pair.is_some()
            && let Some(rows) = self.diff.structural_rows(self.raw_index, self.hide_renames)
        {
            if self.structural_rows.map(|(id, _)| id) != Some(identity) {
                let fits = self.diff.structural_cost(self.raw_index) < decoration_limit && rows.iter().all(|row| {
                    row.spans.len() + row.inline.as_ref().map_or(0, Vec::len) < decoration_limit
                });
                self.structural_rows = Some((identity, fits));
            }
            if self.structural_rows == Some((identity, true)) {
                let index = match candidate.coordinates {
                    RowCoordinates::Removed { old_line } => old_line - hunk.old_lines.start,
                    RowCoordinates::Added { new_line } => {
                        hunk.old_lines.len() + new_line - hunk.new_lines.start
                    }
                    RowCoordinates::Context { .. } => return LineComparison::default(),
                };
                return rows[index].clone();
            }
        }
        if self
            .emphasis
            .as_ref()
            .is_some_and(|(cached, _)| *cached != identity)
        {
            self.emphasis = None;
        }
        let Some(result) = self.diff.replacement(self.raw_index) else {
            return LineComparison::default();
        };
        let (_, inline) = self.emphasis.get_or_insert_with(|| {
            // Decide once before crossing a page boundary. Never suppress an old
            // row if the combined row cannot carry all of its removed tokens.
            let inline = self.inline_replacements
                && match &result.emphasis {
                    IntralineResult::Emphasis { new, .. } => new
                        .iter()
                        .zip(&result.removal)
                        .all(|(spans, removed)| spans.len() + removed.len() < decoration_limit),
                    IntralineResult::LineStyle(_) => false,
                };
            (identity, inline)
        });
        let (removed, offset) = match candidate.coordinates {
            RowCoordinates::Removed { old_line } => (true, old_line - hunk.old_lines.start),
            RowCoordinates::Added { new_line } => (false, new_line - hunk.new_lines.start),
            RowCoordinates::Context { .. } => return LineComparison::default(),
        };
        let counterpart = result.pairs.iter().find_map(|pair| {
            if removed {
                (pair.old == offset).then_some(hunk.new_lines.start + pair.new)
            } else {
                (pair.new == offset).then_some(hunk.old_lines.start + pair.old)
            }
        });
        let (spans, fallback) = match &result.emphasis {
            IntralineResult::LineStyle(reason) => (Vec::new(), Some(*reason)),
            IntralineResult::Emphasis { old, new } => {
                let side = if removed { old } else { new };
                (side[offset].clone(), None)
            }
        };
        let inline = (*inline && counterpart.is_some()).then(|| {
            if removed {
                Vec::new()
            } else {
                result.removal[offset].clone()
            }
        });
        let whole_line_change = self.syntax_pair.as_ref().is_some_and(|syntax| {
            let (side, line) = if removed { (0, hunk.old_lines.start + offset) }
                else { (1, hunk.new_lines.start + offset) };
            whole_delimiter_owner(&syntax[side], line, hunk, side)
        });
        LineComparison {
            whole_line_change,
            structural: None,
            counterpart,
            spans,
            fallback,
            inline,
        }
    }

    fn next_candidate(&mut self) -> Option<Candidate> {
        loop {
            if self.group_index >= self.group.len() && !self.prepare_next_group() {
                return None;
            }
            let group = self.group.get(self.group_index)?;
            if !self.initialized {
                let first = &self.diff.hunks()[group.raw_range.start];
                let old_start = first.old_lines.start;
                let new_start = first.new_lines.start;
                self.old.skip_to(self.diff.source().old().bytes(), old_start);
                self.new.skip_to(self.diff.source().new_side().bytes(), new_start);
                self.raw_index = group.raw_range.start;
                self.initialized = true;
            }
            if let Some(candidate) = self
                .structural
                .get(self.group_index)
                .and_then(|context| context.before.get(self.before_index))
            {
                return Some(candidate.clone());
            }
            let (kind, raw_id) = if self.raw_index < group.raw_range.end {
                let hunk = &self.diff.hunks()[self.raw_index];
                if self.old.line < hunk.old_lines.start {
                    (RowKind::Context, None)
                } else if self.emphasis.as_ref().is_some_and(|(id, combined)| {
                    // Publish each paired new line before any later old-side deletion.
                    *combined && *id == hunk.id && self.diff.replacement(self.raw_index).is_some_and(|replacement| replacement.pairs.iter().any(|pair| {
                        hunk.old_lines.start + pair.old < self.old.line
                            && self.new.line <= hunk.new_lines.start + pair.new
                    }))
                }) {
                    (RowKind::Added, Some(hunk.id))
                } else if self.old.line < hunk.old_lines.end {
                    (RowKind::Removed, Some(hunk.id))
                } else if self.new.line < hunk.new_lines.end {
                    (RowKind::Added, Some(hunk.id))
                } else {
                    self.raw_index += 1;
                    continue;
                }
            } else {
                if let Some(candidate) = self
                    .structural
                    .get(self.group_index)
                    .and_then(|context| context.after.get(self.after_index))
                {
                    return Some(candidate.clone());
                }
                self.group_index += 1;
                self.initialized = false;
                self.before_index = 0;
                self.after_index = 0;
                continue;
            };
            let coordinates = match kind {
                RowKind::Added => RowCoordinates::Added {
                    new_line: self.new.line,
                },
                RowKind::Removed => RowCoordinates::Removed {
                    old_line: self.old.line,
                },
                RowKind::Context => RowCoordinates::Context {
                    old_line: self.old.line,
                    new_line: self.new.line,
                },
            };
            let (old_bytes, advance_old) = if coordinates.old_line().is_some() {
                line_range(self.diff.source().old().bytes(), self.old.byte)
            } else {
                (0..0, self.old.byte)
            };
            let (new_bytes, advance_new) = if coordinates.new_line().is_some() {
                line_range(self.diff.source().new_side().bytes(), self.new.byte)
            } else {
                (0..0, self.new.byte)
            };
            return Some(Candidate {
                coordinates,
                raw_id,
                bytes: if kind == RowKind::Added {
                    new_bytes
                } else {
                    old_bytes
                },
                advance_old,
                advance_new,
                structural_before: None,
            });
        }
    }
}

fn source_offsets(source: &[u8]) -> Vec<usize> {
    std::iter::once(0)
        .chain(memchr::memchr_iter(b'\n', source).map(|position| position + 1))
        .collect()
}

fn unchanged_coordinates(diff: &RawDiff, side: SourceSide, line: usize) -> Option<(usize, usize)> {
    let bounds = |h: &forge_diff::RawHunk| match side {
        SourceSide::Old => (h.old_lines.clone(), h.new_lines.end),
        SourceSide::New => (h.new_lines.clone(), h.old_lines.end),
    };
    let hunks = diff.hunks();
    let index = hunks.partition_point(|h| bounds(h).0.end <= line);
    if hunks.get(index).is_some_and(|h| bounds(h).0.contains(&line)) {
        return None;
    }
    let other = index.checked_sub(1).map_or(Some(line), |previous| {
        let (range, end) = bounds(&hunks[previous]);
        end.checked_add(line - range.end)
    })?;
    Some(match side {
        SourceSide::Old => (line, other),
        SourceSide::New => (other, line),
    })
}

impl SourcePosition {
    fn skip_to(&mut self, content: &[u8], target: usize) {
        while self.line < target {
            self.byte = line_range(content, self.byte).1;
            self.line += 1;
        }
    }
}

fn whole_delimiter_owner(
    syntax: &HighlightedSource,
    line: usize,
    hunk: &forge_diff::RawHunk,
    side: usize,
) -> bool {
    let (own, opposite) = if side == 0 {
        (&hunk.old_lines, &hunk.new_lines)
    } else {
        (&hunk.new_lines, &hunk.old_lines)
    };
    opposite.is_empty() && syntax.delimiter_owner(line).is_some_and(|owner| {
        own.contains(&owner.start.0) && own.contains(&owner.end.0)
    })
}

fn whole_opener(row: &LineComparison, punctuation: bool) -> bool {
    if punctuation {
        return row.whole_line_change;
    }
    row.structural.as_ref().map_or(
        row.inline.is_none() && row.counterpart.is_none(),
        |unit| matches!(unit.change, forge_diff::StructuralChange::Added | forge_diff::StructuralChange::Removed),
    )
}

fn covers_method(source: &HighlightedSource, lines: &Range<usize>, method: &Range<usize>) -> bool {
    lines.start <= method.start
        && lines.end >= method.end
        && (lines.start..method.start)
            .chain(method.end..lines.end)
            .all(|line| source.source_row(line).is_some_and(|text| text.trim().is_empty()))
}

fn line_range(content: &[u8], start: usize) -> (Range<usize>, usize) {
    let end = content[start..]
        .iter()
        .position(|byte| *byte == b'\n')
        .map_or(content.len(), |offset| start + offset + 1);
    let mut text_end = end;
    if text_end > start && content[text_end - 1] == b'\n' {
        text_end -= 1;
        if text_end > start && content[text_end - 1] == b'\r' {
            text_end -= 1;
        }
    }
    (start..text_end, end)
}
