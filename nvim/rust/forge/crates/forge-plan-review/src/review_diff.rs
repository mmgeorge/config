use crate::error::Result;
use forge_diff::cache::{AnalysisBytes, AnalysisCache, AnalysisKey, CacheLimits};
use forge_diff::display::DisplayHunk;
use forge_diff::display::{ChunkLimits, DisplayCursor, DisplayRow, DisplayState, RowKind};
use forge_syntax::source::{
    Representation, SourceCoordinate, SourcePair, SourceSide, SourceVersion,
};
use forge_syntax::syntax::{DeclarationFilter, HunkContext, SyntaxPoint, SyntaxRange};

use super::calls::CallPresentation;
use super::render::FileVisibility;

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
    /// Matched callable ownership used by review-only modification styling.
    pub alignment: forge_diff::declaration_change::DeclarationAlignment,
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
            self.include_context(side, source, None, rows, true);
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

    /// Compares declarations with regular diff context and bounded reference excerpts.
    pub fn new(
        path: &str,
        destination: &str,
        before: Option<&CallPresentation>,
        after: Option<&CallPresentation>,
        walkthrough: &[(SourceSide, usize)],
        revealed: &[(SourceSide, u32)],
    ) -> Result<Self> {
        let old = before
            .map(|source| source.declaration.text.as_str())
            .unwrap_or_default();
        let new = after
            .map(|source| source.declaration.text.as_str())
            .unwrap_or_default();
        let source = SourcePair {
            old: SourceVersion::new(old.as_bytes().to_vec(), Representation::DisplayOnly)?,
            new: SourceVersion::new(new.as_bytes().to_vec(), Representation::DisplayOnly)?,
        };
        let alignment = super::review_alignment::compare(path, destination, before, after)?;
        let diff = if alignment.anchors.is_empty() {
            forge_diff::raw::compute_hunks(source)
        } else {
            forge_diff::raw::compute_anchored_hunks(source, &alignment.anchors)?
        };
        let mut result = Self {
            changes: forge_diff_view::presentation::file_review::RawChangeIndex::new(&diff),
            old_path: before.map(|_| path.into()),
            new_path: after.map(|_| destination.into()),
            hunk: Vec::new(),
            gaps: Default::default(),
            alignment,
        };
        let old_context = before
            .map(|source| DeclarationContext::new(path, source))
            .transpose()?;
        let new_context = after
            .map(|source| DeclarationContext::new(destination, source))
            .transpose()?;
        let bytes = AnalysisBytes {
            source: diff.retained_source_bytes(),
            result: diff.retained_result_bytes(),
        };
        let mut cache = AnalysisCache::new(CacheLimits {
            entries: 1,
            source_bytes: bytes.source,
            result_bytes: bytes.result,
        });
        let key = AnalysisKey {
            matcher: forge_diff::cache::MatcherKey::Lines,
            old: diff.source().old.identity(),
            new: diff.source().new.identity(),
        };
        let reservation = cache
            .reserve(bytes)
            .map_err(crate::error::PlanReviewError::from)?;
        let handle = cache
            .insert(key, reservation, diff)
            .map_err(crate::error::PlanReviewError::from)?;
        let mut cursor = DisplayCursor::new(handle, 3).with_context(|side, row| match side {
            SourceSide::Old => old_context.as_ref()?.at(row),
            SourceSide::New => new_context.as_ref()?.at(row),
        });
        while let Some(group) = cursor.group(result.hunk.len()) {
            result.hunk.push(ReviewHunk {
                group: group.clone(),
                row: Vec::new(),
                contextual: false,
            });
        }
        loop {
            let chunk = cursor.next_rows(ChunkLimits::default());
            for row in chunk.rows {
                result.hunk[row.group_index].row.push(row);
            }
            if chunk.state == DisplayState::Complete {
                break;
            }
        }
        for (index, hunk) in result.hunk.iter().enumerate() {
            for (position, rows) in hunk.row.windows(3).enumerate() {
                if rows[1].is_gap()
                    && let Some(interval) = cursor.gap_between(&rows[0], &rows[2])
                {
                    result
                        .gaps
                        .insert((index, position + 1), ReviewGap::Pair(interval));
                }
            }
            if let Some(next) = result.hunk.get(index + 1)
                && let (Some(upper), Some(lower)) = (hunk.row.last(), next.row.first())
                && let Some(interval) = cursor.gap_between(upper, lower)
                && let Some(context) = &new_context
                && context.contains(interval.new_lines())
            {
                result
                    .gaps
                    .insert((index, hunk.row.len()), ReviewGap::Pair(interval));
            }
        }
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
                result.include_context(side, source, context, &requested, contextual);
            }
        }
        Ok(result)
    }

    /// Add saved walkthrough context and transient reference excerpts without moving change hunks.
    fn include_context(
        &mut self,
        side: SourceSide,
        source: &CallPresentation,
        context: Option<&DeclarationContext>,
        requested: &[usize],
        contextual: bool,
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
            selected.extend(row.saturating_sub(3)..(row + 4).min(lines.len()));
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
                    source: forge_diff::display::DisplaySource::Gap,
                    raw_id: None,
                    emphasis: Vec::new(),
                    emphasis_fallback: None,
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
                source: forge_diff::display::DisplaySource::Context(coordinate),
                raw_id: None,
                emphasis: Vec::new(),
                emphasis_fallback: None,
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
    Pair(forge_diff::display::DisplayGap),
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
        use forge_diff::display::DisplaySource;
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
                                emphasis: Vec::new(),
                                emphasis_fallback: None,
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
                            text: String::new(),
                            source: DisplaySource::Gap,
                            raw_id: None,
                            emphasis: Vec::new(),
                            emphasis_fallback: None,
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

struct DeclarationContext {
    scope: Vec<(usize, usize, usize)>,
    offset: Vec<usize>,
}

impl DeclarationContext {
    fn new(path: &str, source: &CallPresentation) -> Result<Self> {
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
        Ok(Self { scope, offset })
    }

    fn contains(&self, range: std::ops::Range<usize>) -> bool {
        self.scope
            .iter()
            .any(|&(_, end, heading)| heading < range.start && range.end <= end)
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
        let range = |start, end| SyntaxRange {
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
        };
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
