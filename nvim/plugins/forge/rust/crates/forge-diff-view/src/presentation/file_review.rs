//! Source-relative progress shared by pull-request and plan review.

use forge_buffer::{
    block::{BlockAnchor, BufferBlock, TextPosition},
    change::{ChangeLine, ChangeRange, ChangeScope, ChangeTarget},
    identity::BlockId,
};
use forge_diff::DisplayRow;
use forge_diff::{RawDiff, RawHunkId};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet, HashMap};

/// Index exact zero-context ranges before adding context or projecting declarations.
#[derive(Default)]
pub struct RawChangeIndex {
    ranges: HashMap<RawHunkId, ChangeRange>,
    total: usize,
}

impl RawChangeIndex {
    /// Capture both sides of the immutable comparison.
    pub fn new(diff: &RawDiff) -> Self {
        Self {
            total: diff
                .hunks()
                .iter()
                .map(|h| h.old_lines.len() + h.new_lines.len())
                .sum(),
            ranges: diff
                .hunks()
                .iter()
                .map(|h| {
                    (
                        h.id,
                        ChangeRange {
                            before: h.old_lines.clone(),
                            after: h.new_lines.clone(),
                        },
                    )
                })
                .collect(),
        }
    }

    /// Get the file scope including changes not currently displayed.
    pub fn file(&self) -> ChangeTarget {
        ChangeTarget::File {
            total: Some(self.total),
        }
    }

    /// Expand a display heading to the raw changes behind it.
    pub fn group(&self, ids: &[RawHunkId]) -> ChangeTarget {
        ChangeTarget::Group {
            ranges: ids.iter().map(|id| self.ranges[id].clone()).collect(),
        }
    }

    /// Intersect a declaration's source extent with the exact changed ranges.
    pub fn within(&self, anchor: &forge_buffer::block::SourceAnchor) -> Vec<ChangeRange> {
        let clip = |a: &std::ops::Range<usize>, b: &Option<std::ops::Range<usize>>| {
            b.as_ref()
                .map_or(0..0, |b| a.start.max(b.start)..a.end.min(b.end))
        };
        let mut ranges = self
            .ranges
            .values()
            .map(|r| ChangeRange {
                before: clip(&r.before, &anchor.before),
                after: clip(&r.after, &anchor.after),
            })
            .filter(|r| !r.before.is_empty() || !r.after.is_empty())
            .collect::<Vec<_>>();
        ranges.sort_by_key(|r| (r.before.start, r.after.start));
        ranges
    }

    /// Get the raw change and exact side coordinate of a changed row.
    pub fn row(&self, row: &DisplayRow) -> ChangeTarget {
        let Some(id) = row.raw_id else {
            return ChangeTarget::Context;
        };
        use forge_diff::{DisplaySource, RowCoordinates};
        let line = match row.source {
            DisplaySource::Diff(RowCoordinates::Added { new_line }) => ChangeLine::After(new_line),
            DisplaySource::Diff(RowCoordinates::Removed { old_line }) => {
                ChangeLine::Before(old_line)
            }
            _ => return ChangeTarget::Context,
        };
        ChangeTarget::Line {
            range: self.ranges[&id].clone(),
            line,
        }
    }
}

/// Store whole-file defaults and the changed lines that differ for a single comparison.
#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
pub struct ReviewProgress {
    whole: BTreeSet<String>,
    exceptions: BTreeMap<String, BTreeSet<ChangeLine>>,
}

impl ReviewProgress {
    /// Resolve captured block identities against the published revision before changing progress.
    pub fn apply_blocks(
        &mut self,
        document: &forge_buffer::document::BufferDocument,
        blocks: &[BlockId],
        visual: bool,
        viewed: bool,
        boundary: &str,
    ) -> Result<(), forge_buffer::ContractError> {
        use forge_buffer::ContractError;
        if blocks.is_empty() {
            return Err(ContractError("review selection expired"));
        }
        let mut selected = Vec::new();
        let boundary = document.block_index(&BlockId(boundary.to_owned()));
        for id in blocks {
            let block = document
                .block(id)
                .ok_or(ContractError("review selection expired"))?;
            let Some(scope) = &block.metadata.change_scope else {
                continue;
            };
            let index = document
                .block_index(id)
                .ok_or(ContractError("review selection expired"))?;
            if boundary.is_some_and(|boundary| (index > boundary) == viewed) {
                continue;
            }
            if matches!(scope.target, ChangeTarget::Context) && !visual {
                if let Some(scope) = document
                    .blocks(document.revision(), 0..index)?
                    .filter_map(|block| block.metadata.change_scope.as_ref())
                    .filter(|other| {
                        other.file == scope.file
                            && matches!(
                                other.target,
                                ChangeTarget::File { .. } | ChangeTarget::Group { .. }
                            )
                    })
                    .last()
                    && matches!(scope.target, ChangeTarget::Group { .. })
                {
                    selected.push(scope);
                }
            } else {
                selected.push(scope);
            }
        }
        let touched: BTreeSet<_> = selected.iter().map(|scope| scope.file.as_str()).collect();
        for scope in selected {
            self.apply(scope, visual, viewed);
        }
        for block in document {
            if let Some(ChangeScope {
                file,
                target: ChangeTarget::File { total: Some(total) },
            }) = &block.metadata.change_scope
                && touched.contains(file.as_str())
            {
                self.normalize(file, *total);
            }
        }
        Ok(())
    }

    /// Translate partial selections, dropping retired lines and keeping the file default.
    pub fn remap_lines(&mut self, file: &str, map: impl Fn(ChangeLine) -> Option<ChangeLine>) {
        if let Some(lines) = self.exceptions.get_mut(file) {
            *lines = lines.iter().copied().filter_map(map).collect();
            if lines.is_empty() {
                self.exceptions.remove(file);
            }
        }
    }

    /// Create whole-file membership without materializing file bodies.
    pub fn from_files(whole: BTreeSet<String>) -> Self {
        Self {
            whole,
            exceptions: Default::default(),
        }
    }
    /// Get completely viewed file names.
    pub fn complete(&self) -> impl Iterator<Item = &String> {
        self.whole.iter().filter(|file| !self.partial(file))
    }

    /// Get files needing a heading on both sides.
    pub fn partial_files(&self) -> impl Iterator<Item = &String> {
        self.exceptions.keys()
    }

    /// Check whether the file contains both viewed and unviewed changes.
    pub fn partial(&self, file: &str) -> bool {
        self.exceptions.contains_key(file)
    }

    /// Check which sections should contain the file.
    pub fn includes(&self, file: &str, viewed: bool) -> bool {
        self.partial(file) || self.whole.contains(file) == viewed
    }

    /// Apply a validated heading, raw hunk, or Visual changed-line selection.
    pub fn apply(&mut self, scope: &ChangeScope, visual: bool, viewed: bool) {
        match &scope.target {
            ChangeTarget::File { .. } => {
                self.exceptions.remove(&scope.file);
                set_viewed(&mut self.whole, &scope.file, viewed);
            }
            ChangeTarget::Line { line, .. } if visual => {
                self.set_lines(&scope.file, [*line], viewed)
            }
            ChangeTarget::Line { range, .. } => self.set_lines(&scope.file, range.lines(), viewed),
            ChangeTarget::Group { ranges } if !visual => self.set_lines(
                &scope.file,
                ranges.iter().flat_map(ChangeRange::lines),
                viewed,
            ),
            ChangeTarget::Group { .. } | ChangeTarget::Context => {}
        }
    }

    fn set_lines(&mut self, file: &str, lines: impl IntoIterator<Item = ChangeLine>, viewed: bool) {
        let exceptions = self.exceptions.entry(file.to_owned()).or_default();
        if self.whole.contains(file) == viewed {
            for line in lines {
                exceptions.remove(&line);
            }
        } else {
            exceptions.extend(lines);
        }
        if exceptions.is_empty() {
            self.exceptions.remove(file);
        }
    }

    /// Collapse a complete selection back to a whole-file default.
    pub fn normalize(&mut self, file: &str, total: usize) {
        if self
            .exceptions
            .get(file)
            .is_some_and(|set| set.len() == total)
        {
            self.exceptions.remove(file);
            let viewed = !self.whole.contains(file);
            set_viewed(&mut self.whole, file, viewed);
        }
    }

    /// Project one canonical file subtree into section-specific occurrences.
    /// Changed and comment rows keep their identity. Only shared headings receive a second identity.
    pub fn split(&self, file: &str, blocks: Vec<BufferBlock>) -> [Vec<BufferBlock>; 2] {
        let default = self.whole.contains(file);
        let Some(exceptions) = self.exceptions.get(file) else {
            return if default {
                [vec![], blocks]
            } else {
                [blocks, vec![]]
            };
        };
        let side = |line: ChangeLine| default ^ exceptions.contains(&line);
        let mut membership = vec![[false; 2]; blocks.len()];
        let mut current = default;
        for (index, block) in blocks.iter().enumerate() {
            match block.metadata.change_scope.as_ref().map(|s| &s.target) {
                Some(ChangeTarget::File { .. }) => {
                    membership[index] = [true; 2];
                    continue;
                }
                Some(ChangeTarget::Group { ranges }) => {
                    let mut lines = ranges.iter().flat_map(ChangeRange::lines);
                    if let Some(first) = lines.next() {
                        current = side(first);
                        membership[index][usize::from(current)] = true;
                        for line in lines {
                            membership[index][usize::from(side(line))] = true;
                        }
                        continue;
                    }
                }
                Some(ChangeTarget::Line { line, .. }) => current = side(*line),
                Some(ChangeTarget::Context) | None => {}
            }
            membership[index][usize::from(current)] = true;
        }
        // A shared interval needs both edits in the same review section.
        // Structural rows and comments between the edits cannot own it.
        let mut lower = None;
        for (index, block) in blocks.iter().enumerate().rev() {
            if matches!(
                block
                    .metadata
                    .change_scope
                    .as_ref()
                    .map(|scope| &scope.target),
                Some(ChangeTarget::Line { .. })
            ) {
                lower = Some(membership[index]);
            } else if block.metadata.gaps.iter().any(|gap| gap.up && gap.down)
                && lower.is_some_and(|next| membership[index] != next)
            {
                membership[index] = [false; 2];
            }
        }
        let index: HashMap<_, _> = blocks
            .iter()
            .enumerate()
            .map(|(i, b)| (b.id.clone(), i))
            .collect();
        std::array::from_fn(|side| {
            let id = |i: usize| {
                if side == 1 && membership[i][0] {
                    BlockId(format!("{}:review-viewed", blocks[i].id.0))
                } else {
                    blocks[i].id.clone()
                }
            };
            let mut last = None;
            let previous: Vec<_> = membership
                .iter()
                .enumerate()
                .map(|(i, m)| {
                    if m[side] {
                        last = Some(i);
                    }
                    last
                })
                .collect();
            blocks
                .iter()
                .enumerate()
                .filter(|(i, _)| membership[*i][side])
                .map(|(i, b)| {
                    let mut b = b.clone();
                    b.id = id(i);
                    let map_fold = |fold: &mut forge_buffer::identity::FoldId| {
                        if side == 1 && membership[i][0] {
                            fold.0.push_str(":review-viewed");
                        }
                    };
                    b.metadata.fold.retain_mut(|fold| {
                        let Some(&end) = index.get(&fold.end.block) else {
                            return false;
                        };
                        let Some(end) = (end + usize::from(fold.end.position.row > 0))
                            .checked_sub(1)
                            .and_then(|n| previous[n])
                        else {
                            return false;
                        };
                        if end <= i {
                            return false;
                        }
                        fold.end = BlockAnchor {
                            block: id(end),
                            position: TextPosition {
                                row: blocks[end].text.row_count(),
                                column: 0,
                            },
                        };
                        if let Some(anchor) = &mut fold.heading_start {
                            if let Some(&n) =
                                index.get(&anchor.block).filter(|&&n| membership[n][side])
                            {
                                anchor.block = id(n);
                            } else {
                                fold.heading_start = None;
                            }
                        }
                        map_fold(&mut fold.id);
                        true
                    });
                    if let Some(owner) = &mut b.metadata.content_node
                        && let Some(&n) = index.get(&BlockId(owner.0.clone()))
                    {
                        if membership[n][side] {
                            owner.0 = id(n).0;
                        } else {
                            b.metadata.content_node = None;
                        }
                    }
                    for section in &mut b.metadata.section {
                        map_fold(&mut section.id);
                    }
                    b.metadata.collapse.retain_mut(|collapse| {
                        let Some(&n) = index.get(&collapse.opening.block) else {
                            return false;
                        };
                        if !membership[n][side] {
                            return false;
                        }
                        collapse.opening.block = id(n);
                        if side == 1 && membership[n][0] {
                            collapse.id.0.push_str(":review-viewed");
                        }
                        true
                    });
                    b
                })
                .collect()
        })
    }
}

/// The two change review sections, in presentation order.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FileReviewSection {
    Unviewed,
    Viewed,
}

impl FileReviewSection {
    /// Get the section name used in headings and pull-request block identities.
    pub fn name(self) -> &'static str {
        match self {
            Self::Unviewed => "Unviewed",
            Self::Viewed => "Viewed",
        }
    }

    /// Format a section heading with the number of files currently shown.
    pub fn heading(self, file_count: usize) -> String {
        format!("{} Changes ({file_count}):", self.name())
    }
}

/// Move one file into its requested section. Report whether membership changed.
fn set_viewed(files: &mut BTreeSet<String>, file: &str, viewed: bool) -> bool {
    if viewed {
        files.insert(file.to_owned())
    } else {
        files.remove(file)
    }
}
