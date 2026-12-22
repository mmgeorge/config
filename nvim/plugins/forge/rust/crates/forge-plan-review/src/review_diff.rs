use forge_diff_view::cursor::{DisplayCursor};
use crate::error::Result;
use forge_diff::DisplayHunk;
use forge_diff::{ChunkLimits, DisplayRow, DisplayState, RowKind};
use forge_syntax::source::{SourceCoordinate, SourceSide};
use forge_syntax::syntax::{DeclarationFilter, HunkContext, SyntaxPoint, SyntaxRange};

use super::calls::CallPresentation;
use super::render::FileVisibility;

#[derive(Clone)]
pub(super) struct ReviewSides {
    pub before: Option<std::sync::Arc<CallPresentation>>,
    pub after: Option<std::sync::Arc<CallPresentation>>,
}

impl ReviewSides {
    pub fn new(design: &super::DeclarationDesign, path: &str, destination: &str) -> Result<Self> {
        let parsed = design.parsed()?;
        let before = design
            .baseline
            .get(path)
            .map(|file| {
                super::calls::present(
                    path,
                    &file.text,
                    design
                        .baseline_calls
                        .get(path)
                        .map(Vec::as_slice)
                        .unwrap_or_default(),
                )
            })
            .transpose()?;
        let after = parsed
            .proposed
            .get(destination)
            .map(|text| {
                super::calls::present(
                    destination,
                    text,
                    parsed
                        .proposed_calls
                        .get(destination)
                        .map(Vec::as_slice)
                        .unwrap_or_default(),
                )
            })
            .transpose()?;
        Ok(Self { before, after })
    }
}

/// Declaration comparison with source coordinates retained for review navigation.
pub(super) struct FileDiff {
    pub changes: forge_diff_view::presentation::file_review::RawChangeIndex,
    /// Captured source path, absent for a new file.
    pub old_path: Option<String>,
    /// Proposed source path, absent for a removed file.
    pub new_path: Option<String>,
    /// Shared diff groups including structural context.
    pub hunk: Vec<ReviewHunk>,
    pub gaps: std::collections::HashMap<(usize, usize), ReviewGap>,
}

impl FileDiff {
    /// Reveal a walkthrough signature omitted from the saved diff without shifting saved rows.
    pub(super) fn reveal_walkthrough(
        &mut self,
        side: SourceSide,
        source: &CallPresentation,
        rows: &[usize],
    ) {
        if !rows.is_empty() {
            self.include_context(side, source, None, rows, true, 3);
        }
    }

    /// Context and hunk boundaries do not make an otherwise hidden change reviewable.
    pub fn visibility(&self, sides: &ReviewSides) -> Result<FileVisibility> {
        let mut modes = [false; 8];
        for (path, source, kind) in [
            (
                self.old_path.as_deref(),
                sides.before.as_deref(),
                RowKind::Removed,
            ),
            (
                self.new_path.as_deref(),
                sides.after.as_deref(),
                RowKind::Added,
            ),
        ] {
            let (Some(path), Some(source)) = (path, source) else {
                continue;
            };
            let mut changed = self
                .hunk
                .iter()
                .flat_map(|hunk| &hunk.row)
                .filter(|row| row.kind() == kind && !row.text.trim().is_empty())
                .filter_map(|row| row.new_coordinate().or_else(|| row.old_coordinate()))
                .peekable();
            if changed.peek().is_none() {
                continue;
            }
            for filter in DeclarationFilter::modes() {
                let visible = &mut modes[filter.index()];
                if !*visible {
                    let rows = &super::calls::visibility(path, source, filter)?.rows;
                    *visible = changed
                        .clone()
                        .any(|coordinate| rows.get(coordinate.line) == Some(&true));
                }
            }
        }
        Ok(FileVisibility::Modes(modes))
    }

    /// Read the captured comparison with saved or interactive context.
    pub fn new(
        path: &str,
        destination: &str,
        comparison: &super::review_input::FileComparison,
        filter: Option<DeclarationFilter>,
        walkthrough: &[(SourceSide, usize)],
        revealed: &[(SourceSide, u32)],
    ) -> Result<Self> {
        let before = comparison.sides.before.as_deref();
        let after = comparison.sides.after.as_deref();
        let handle = comparison.handle.clone();
        let mut result = Self {
            changes: forge_diff_view::presentation::file_review::RawChangeIndex::new(&handle),
            old_path: before.map(|_| path.into()),
            new_path: after.map(|_| destination.into()),
            hunk: Vec::new(),
            gaps: Default::default(),
        };
        let old_context = before
            .map(|source| DeclarationContext::new(path, source, filter))
            .transpose()?;
        let new_context = after
            .map(|source| DeclarationContext::new(destination, source, filter))
            .transpose()?;
        let context = |side| match side {
            SourceSide::Old => old_context.as_ref(),
            SourceSide::New => new_context.as_ref(),
        };
        let cursor = if filter.is_some() {
            DisplayCursor::grouped_review(
                handle, 3,
                |side, row| context(side)?.inspection_at(row),
                |side, row| context(side).is_some_and(|c| c.visible(row)),
            )
        } else {
            DisplayCursor::new(handle, 3).with_context(|side, row| context(side)?.at(row))
        };
        result.read_groups(cursor, new_context.as_ref());
        for (side, source, context) in [
            (SourceSide::Old, before, old_context.as_ref()),
            (SourceSide::New, after, new_context.as_ref()),
        ] {
            let Some(source) = source else {
                continue;
            };
            let walkthrough_rows = walkthrough
                .iter()
                .filter_map(|&(selected, row)| (side == selected).then_some(row));
            let revealed_rows = revealed
                .iter()
                .filter_map(|&(selected, row)| (side == selected).then_some(row as usize));
            for (requested, contextual) in [
                (walkthrough_rows.collect::<Vec<_>>(), false),
                (revealed_rows.collect(), true),
            ] {
                if requested.is_empty() {
                    continue;
                }
                result.include_context(side, source, context, &requested, contextual, 3);
            }
        }
        Ok(result)
    }

    /// Keep only the exact commented rows when their ordinary context is folded away.
    pub(super) fn pin(&mut self, sides: &ReviewSides, positions: &[(SourceSide, u32)]) {
        for (side, source) in [(SourceSide::New, &sides.after), (SourceSide::Old, &sides.before)] {
            let Some(source) = source else { continue };
            let rows = positions.iter().filter_map(|&(s, line)| (s == side).then_some(line as usize))
                .collect::<Vec<_>>();
            if !rows.is_empty() {
                self.include_context(side, source, None, &rows, true, 0);
            }
        }
    }

    fn read_groups(&mut self, mut cursor: DisplayCursor, new_context: Option<&DeclarationContext<'_>>) {
        while let Some(group) = cursor.group(self.hunk.len()) {
            self.hunk.push(ReviewHunk {
                group: group.clone(),
                row: Vec::new(),
                contextual: false,
            });
        }
        loop {
            let chunk = cursor.next_rows(ChunkLimits::default());
            for row in chunk.rows {
                self.hunk[row.group_index].row.push(row);
            }
            if chunk.state == DisplayState::Complete {
                break;
            }
        }
        for (index, hunk) in self.hunk.iter().enumerate() {
            for (position, rows) in hunk.row.windows(3).enumerate() {
                if rows[1].is_gap()
                    && let Some(interval) = cursor.gap_between(&rows[0], &rows[2])
                {
                    self
                        .gaps
                        .insert((index, position + 1), ReviewGap::Pair(interval));
                }
            }
            if let Some(next) = self.hunk.get(index + 1)
                && let (Some(upper), Some(lower)) = (hunk.row.last(), next.row.first())
                && let Some(interval) = cursor.gap_between(upper, lower)
                && let Some(context) = new_context
                && context.contains(interval.new_lines())
            {
                self
                    .gaps
                    .insert((index, hunk.row.len()), ReviewGap::Pair(interval));
            }
        }
    }

    /// Add saved walkthrough context and transient reference excerpts without moving change hunks.
    fn include_context(
        &mut self,
        side: SourceSide,
        source: &CallPresentation,
        context: Option<&DeclarationContext<'_>>,
        requested: &[usize],
        contextual: bool,
        radius: usize,
    ) {
        let lines = source.declaration.text.lines().collect::<Vec<_>>();
        let mut selected = std::collections::BTreeSet::new();
        let displayed = self
            .hunk
            .iter()
            .flat_map(|hunk| &hunk.row)
            .filter_map(|row| {
                let coordinate = if side == SourceSide::Old {
                    (row.kind() == RowKind::Removed || row.new_coordinate().is_none())
                        .then_some(row.old_coordinate())
                        .flatten()
                } else {
                    row.new_coordinate()
                };
                coordinate.map(|coordinate| coordinate.line)
            })
            .collect::<std::collections::HashSet<_>>();
        for &row in requested {
            if row >= lines.len() || (!contextual && displayed.contains(&row)) {
                continue;
            }
            selected.extend(row.saturating_sub(radius)..(row + radius + 1).min(lines.len()));
            if let Some(context) = context.and_then(|context| context.at(row)) {
                selected.extend(context.before);
                selected.extend(context.after);
            }
        }
        selected.retain(|line| !displayed.contains(line));
        let (Some(&first), Some(&last)) = (selected.first(), selected.last()) else {
            return;
        };
        let mut rows = Vec::new();
        let mut previous = None;
        for line in selected {
            if let Some(start) = previous
                .map(|previous| previous + 1)
                .filter(|&start| start < line)
            {
                let range = start..line;
                if let Some(context) = context
                    && context.contains(range.clone())
                    && !range.clone().any(|line| displayed.contains(&line))
                {
                    self.gaps.insert(
                        (self.hunk.len(), rows.len()),
                        ReviewGap::Excerpt {
                            side,
                            range,
                            down: requested.iter().any(|&row| row < start),
                            up: requested.iter().any(|&row| row >= line),
                        },
                    );
                }
                rows.push(DisplayRow {
                    group_index: self.hunk.len(),
                    text: "...".into(),
                    source: forge_diff::DisplaySource::Gap,
                    raw_id: None,
                    comparison: Default::default(),
                });
            }
            let coordinate = SourceCoordinate {
                side,
                line,
                byte_column: 0,
            };
            rows.push(DisplayRow {
                group_index: self.hunk.len(),
                text: lines[line].into(),
                source: forge_diff::DisplaySource::Context(coordinate),
                raw_id: None,
                comparison: Default::default(),
            });
            previous = Some(line);
        }
        let range = first..last + 1;
        let (old_lines, new_lines) = if side == SourceSide::Old {
            (range, 0..0)
        } else {
            (0..0, range)
        };
        self.hunk.push(ReviewHunk {
            group: DisplayHunk::context(old_lines, new_lines),
            row: rows,
            contextual,
        });
    }
}

pub(super) enum ReviewGap {
    Pair(forge_diff_view::cursor::DisplayGap),
    Excerpt {
        side: SourceSide,
        range: std::ops::Range<usize>,
        up: bool,
        down: bool,
    },
}

/// Extra rows have stable source addresses and consume no saved plan line.
#[derive(Default)]
pub(super) struct ExpandedRows {
    pub extra: std::collections::HashMap<(usize, usize), String>,
    pub control: std::collections::HashMap<(usize, usize), forge_buffer::block::DiffGap>,
}

impl FileDiff {
    pub fn expand_context(
        &mut self,
        sides: &ReviewSides,
        files: &super::review_files::ReviewFiles,
        filter: DeclarationFilter,
    ) -> Result<ExpandedRows> {
        use forge_diff::DisplaySource;
        let mut expanded = ExpandedRows::default();
        let mut before = Vec::new();
        let mut after = Vec::new();
        let mut controls = std::collections::HashMap::new();
        let visible = |side, lines: std::ops::Range<usize>| -> Result<bool> {
            let (Some(path), Some(source)) = (match side {
                SourceSide::New => (self.new_path.as_deref(), sides.after.as_deref()),
                SourceSide::Old => (self.old_path.as_deref(), sides.before.as_deref()),
            }) else {
                return Ok(false);
            };
            let visibility = super::calls::visibility(path, source, filter)?;
            Ok(visibility
                .rows
                .get(lines)
                .is_some_and(|rows| rows.iter().all(|&row| row)))
        };
        for (&(group, position), gap) in &self.gaps {
            let (range, up, down, side) = match gap {
                ReviewGap::Pair(pair) => {
                    if !visible(SourceSide::Old, pair.old_lines())?
                        || !visible(SourceSide::New, pair.new_lines())?
                    {
                        continue;
                    }
                    (pair.new_lines(), pair.up(), pair.down(), SourceSide::New)
                }
                ReviewGap::Excerpt {
                    side,
                    range,
                    up,
                    down,
                } => {
                    if !visible(*side, range.clone())? {
                        continue;
                    }
                    (range.clone(), *up, *down, *side)
                }
            };
            if !up && !down {
                continue;
            }
            let path = self
                .new_path
                .as_ref()
                .or(self.old_path.as_ref())
                .expect("file path");
            let id = format!(
                "{}:{}:{group}:{side:?}:{}:{}",
                super::digest(path.as_bytes()),
                filter.index(),
                range.start,
                range.end
            );
            let extent = files.gaps.get(&id).copied().unwrap_or_default();
            let single = range.len() == 1 && up && down;
            let top = extent.down + usize::from(single);
            let bottom = extent.up;
            let remaining = range.len().saturating_sub(top + bottom);
            let bridge = position == self.hunk[group].row.len();
            let lower = if bridge {
                (group + 1, 0)
            } else {
                (group, position + 1)
            };
            let mut add = |row: DisplayRow, upper: bool| {
                let line = row
                    .new_coordinate()
                    .or_else(|| row.old_coordinate())
                    .expect("source context")
                    .line;
                let entry = (
                    if upper { (group, position) } else { lower },
                    format!("context:{id}:{line}"),
                    row,
                );
                if upper {
                    before.push(entry);
                } else {
                    after.push(entry);
                }
            };
            match gap {
                ReviewGap::Pair(pair) => {
                    for row in pair.from_upper().take(top) {
                        add(row, true);
                    }
                    for row in pair.from_lower().take(bottom) {
                        add(row, false);
                    }
                }
                ReviewGap::Excerpt { .. } if top + bottom > 0 => {
                    let source = match side {
                        SourceSide::New => &sides.after,
                        SourceSide::Old => &sides.before,
                    };
                    let lines = source
                        .as_ref()
                        .expect("visible side")
                        .declaration
                        .text
                        .lines()
                        .collect::<Vec<_>>();
                    for line in (range.start..range.start + top)
                        .chain((range.end - bottom..range.end).rev())
                    {
                        add(
                            DisplayRow {
                                group_index: group,
                                text: lines[line].into(),
                                source: DisplaySource::Context(SourceCoordinate {
                                    side,
                                    line,
                                    byte_column: 0,
                                }),
                                raw_id: None,
                                comparison: Default::default(),
                            },
                            line < range.start + top,
                        );
                    }
                }
                _ => {}
            }
            if !bridge || remaining > 0 {
                controls.insert(
                    (group, position),
                    forge_buffer::block::DiffGap {
                        row: 0,
                        id,
                        remaining,
                        up,
                        down,
                    },
                );
            }
        }
        let mut inserted = std::collections::HashMap::<_, Vec<_>>::new();
        for (key, suffix, row) in after.into_iter().rev().chain(before) {
            inserted.entry(key).or_default().push((suffix, row));
        }
        for (group, hunk) in self.hunk.iter_mut().enumerate() {
            let original = std::mem::take(&mut hunk.row);
            let mut rows = original.into_iter();
            for position in 0..=rows.len() {
                let key = (group, position);
                if let Some(context) = inserted.remove(&key) {
                    for (suffix, row) in context {
                        expanded.extra.insert((group, hunk.row.len()), suffix);
                        hunk.row.push(row);
                    }
                }
                let index = (group, hunk.row.len());
                if let Some(control) = controls.remove(&key) {
                    if rows.len() == 0 {
                        expanded.extra.insert(index, format!("gap:{}", control.id));
                        hunk.row.push(DisplayRow {
                            group_index: group,
                            text: Default::default(),
                            source: DisplaySource::Gap,
                            raw_id: None,
                            comparison: Default::default(),
                        });
                    }
                    expanded.control.insert(index, control);
                }
                if let Some(row) = rows.next() {
                    hunk.row.push(row);
                }
            }
        }
        Ok(expanded)
    }
}

/// Source rows and coordinates for one declaration display group.
pub(super) struct ReviewHunk {
    pub contextual: bool,
    pub group: DisplayHunk,
    /// Display rows with shared intraline emphasis and absolute source coordinates.
    pub row: Vec<DisplayRow>,
}

struct DeclarationContext<'a> {
    visible: Option<&'a [bool]>,
    signatures: Vec<(usize, usize, usize)>,
    scope: Vec<(usize, usize, usize)>,
    offset: Vec<usize>,
}

impl<'a> DeclarationContext<'a> {
    fn new(path: &str, source: &'a CallPresentation, filter: Option<DeclarationFilter>) -> Result<Self> {
        let mut scope = Vec::new();
        for fold in source.folds(path)? {
            if let (Some(&start), Some(&end), Some(&heading)) = (
                source.declaration_row.get(&fold.start),
                source.declaration_row.get(&fold.end),
                source.declaration_row.get(&fold.heading),
            ) {
                scope.push((start, end, heading));
            }
        }
        for (&start, body) in &source.body {
            scope.push((start, body.end, body.heading));
        }
        scope.sort_by_key(|&(start, end, _)| end - start);
        let mut offset = vec![0];
        offset.extend(
            source
                .declaration
                .text
                .match_indices('\n')
                .map(|(index, _)| index + 1),
        );
        if *offset.last().unwrap() != source.declaration.text.len() {
            offset.push(source.declaration.text.len());
        }
        let mut signatures = Vec::new();
        let visible = if let Some(filter) = filter {
            for callable in source.callables(path)? {
                let heading = source.declaration_row[&(callable.heading_line as usize - 1)];
                let signature = source.declaration_row[&(callable.end_line as usize - 1)];
                let end = source.body.get(&signature).map_or(signature, |body| body.end);
                signatures.push((heading, signature, end));
            }
            Some(super::calls::visibility(path, source, filter)?.rows.as_slice())
        } else {
            None
        };
        Ok(Self { scope, offset, visible, signatures })
    }

    fn visible(&self, row: usize) -> bool {
        self.visible.is_none_or(|visible| visible[row])
    }

    fn inspection_at(&self, row: usize) -> Option<HunkContext> {
        let Some(&(heading, signature, end)) = self.signatures.iter()
            .find(|&&(start, _, end)| start <= row && row <= end)
        else {
            return self.at(row);
        };
        let mut context = self.at(signature).unwrap_or_else(|| HunkContext {
            label: String::new(),
            scope: self.range(heading, end),
            ancestor: Vec::new(),
            before: Vec::new(),
            after: Vec::new(),
        });
        context.before.extend(heading..row);
        context.after.extend(row + 1..=end);
        Some(context)
    }

    fn contains(&self, range: std::ops::Range<usize>) -> bool {
        self.scope
            .iter()
            .any(|&(_, end, heading)| heading < range.start && range.end <= end)
    }

    fn range(&self, start: usize, end: usize) -> SyntaxRange {
        SyntaxRange {
            start_byte: self.offset[start],
            end_byte: self.offset[end + 1],
            start: SyntaxPoint {
                row: start,
                column: 0,
            },
            end: SyntaxPoint {
                row: end + 1,
                column: 0,
            },
        }
    }

    fn at(&self, row: usize) -> Option<HunkContext> {
        let selected = self
            .scope
            .iter()
            .copied()
            .filter(|&(start, end, _)| start <= row && row <= end)
            .take(3)
            .collect::<Vec<_>>();
        let &(start, end, _) = selected.first()?;
        let range = |start, end| self.range(start, end);
        Some(HunkContext {
            label: String::new(),
            scope: range(start, end),
            ancestor: selected
                .iter()
                .skip(1)
                .map(|&(start, end, _)| range(start, end))
                .collect(),
            before: selected
                .iter()
                .flat_map(|&(start, _, heading)| heading..=start)
                .filter(|&line| line < row)
                .collect(),
            after: selected
                .iter()
                .map(|&(_, end, _)| end)
                .filter(|&line| line > row)
                .collect(),
        })
    }
}
