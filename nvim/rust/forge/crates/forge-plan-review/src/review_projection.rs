use super::review_annotation::ReviewAnnotation;
use super::review_source::PlanReviewSource;
use super::{PlanNavigationAnchor, PlanReviewTarget};
use anyhow::{Context, Result, ensure};
use forge_buffer::block::{
    BlockAnchor, BlockMetadata, BufferBlock, Decoration, EditableRegion, FoldRange,
    MarkdownSegment, TargetRange, TextPosition, TextRange,
};
use forge_buffer::identity::{BlockId, EditSequence, FoldId, RegionId, RegionRevision, TargetId};
use forge_buffer::text::BufferText;
use forge_buffer::width::WidthProfile;
use forge_diff_view::code::{MarkdownCodeSource, markdown_code_apply};
use forge_markdown::markdown::MarkdownRenderer;
use forge_syntax::syntax::HighlightedSource;
use std::collections::HashMap;
use std::time::Instant;

const UNVIEWED_GROUP: &str = "plan:section:changes:unviewed";
const VIEWED_GROUP: &str = "plan:section:changes:viewed";
const REVIEW_SEPARATOR: &str = "plan:section:changes:unviewed:separator";

/// Resolve a Changes heading, hunk, or declaration row to its whole file.
pub(super) fn change_file(id: &BlockId) -> Option<&str> {
    id.0.starts_with("plan:design:file:").then(|| {
        id.0.split_once(":hunk:")
            .map_or(id.0.as_str(), |(file, _)| file)
    })
}

/// Group whole file subtrees after source anchors and visibility have been resolved. Sorting
/// by the canonical file heading restores proposal order when moving a file back to Unviewed.
pub(super) fn group_changes(
    blocks: &mut Vec<BufferBlock>,
    targets: &HashMap<TargetId, PlanNavigationAnchor>,
    viewed: &forge_diff_view::presentation::file_review::ReviewProgress,
) -> Result<()> {
    let Some(changes) = blocks
        .iter()
        .position(|block| block.id.0 == "plan:section:changes")
    else {
        return Ok(());
    };
    let end = blocks
        .iter()
        .position(|block| block.id.0 == "plan:section:changes:separator")
        .context("plan Changes separator is missing")?;
    let Some(first) = (changes + 1..end)
        .find(|&i| change_file(&blocks[i].id).is_some() || blocks[i].id.0 == UNVIEWED_GROUP)
    else {
        return Ok(());
    };
    let trailing = blocks.split_off(end);
    let mut files: Vec<Vec<BufferBlock>> = Vec::new();
    for block in blocks.drain(first..) {
        if matches!(
            block.id.0.as_str(),
            UNVIEWED_GROUP | REVIEW_SEPARATOR | VIEWED_GROUP
        ) {
            continue;
        }
        if change_file(&block.id) == Some(block.id.0.as_str()) {
            files.push(Vec::new());
        }
        files
            .last_mut()
            .context("plan change row precedes its file heading")?
            .push(block);
    }
    files.sort_by_key(|file| {
        file[0]
            .metadata
            .target
            .iter()
            .find_map(|range| targets.get(&range.id))
            .map(|anchor| anchor.line)
    });
    use forge_diff_view::presentation::file_review::FileReviewSection;
    use forge_diff_view::view::grouping::{Partition, ReviewGrouping, review_body};
    let grouping = ReviewGrouping(|mut file: Vec<BufferBlock>| {
        let identity = file[0].id.0.clone();
        for block in &mut file {
            block
                .metadata
                .change_scope
                .get_or_insert_with(|| forge_buffer::change::ChangeScope {
                    file: identity.clone(),
                    target: forge_buffer::change::ChangeTarget::Context,
                });
        }
        review_body(viewed, &identity, file)
    });
    for (section, files) in grouping.sections(files) {
        let id = match section {
            FileReviewSection::Unviewed => UNVIEWED_GROUP,
            FileReviewSection::Viewed => {
                blocks.push(BufferBlock {
                    id: BlockId(REVIEW_SEPARATOR.into()),
                    text: BufferText::from_rows([""])?,
                    metadata: BlockMetadata::default(),
                });
                VIEWED_GROUP
            }
        };
        let start = blocks.len();
        blocks.push(forge_diff_view::presentation::title_block(
            id.into(),
            &section.heading(files.len()),
        )?);
        blocks.extend(files.into_iter().flatten());
        super::design_review::fold(blocks, start, id, Default::default())?;
    }
    super::design_review::fold(blocks, changes, "plan:section:changes", Default::default())?;
    blocks.extend(trailing);
    Ok(())
}

/// Reuses all non-test blocks after a test-only canonical revision.
pub(super) fn update_tests(
    source: &PlanReviewSource,
    previous: &super::RenderedPlan,
    mut block: Vec<BufferBlock>,
    mut target: HashMap<TargetId, PlanNavigationAnchor>,
) -> Result<(Vec<BufferBlock>, HashMap<TargetId, PlanNavigationAnchor>)> {
    let (old_start, old_end) = super::design_review::test_source_range(previous)?;
    let (new_start, new_end) = super::design_review::test_source_range(&source.rendered)?;
    ensure!(
        old_start == new_start,
        "test edit changed preceding source rows"
    );
    let start = block
        .iter()
        .position(|block| block.id.0 == "plan:section:tests")
        .context("test section is not projected")?;
    let end = block
        .iter()
        .position(|block| block.id.0 == "plan:section:tests:separator")
        .context("test section separator is not projected")?;
    ensure!(start < end, "test projection range is invalid");
    let shift = new_end as i64 - old_end as i64;
    for anchor in target.values_mut() {
        if anchor.line as usize > old_end {
            anchor.line = (anchor.line as i64 + shift) as u32;
        }
    }
    let design = source
        .document
        .design
        .as_ref()
        .context("test edit has no design")?;
    let mut skipped = HashMap::new();
    let (mut replacement, navigation) = super::design_review::test_inventory(
        design,
        true,
        source.files.as_ref(),
        &mut skipped,
        None,
    )?;
    let mut deferred_rows = 0;
    for (index, row) in replacement.iter_mut().enumerate() {
        deferred_rows += skipped.get(&row.id).copied().unwrap_or(0);
        if let Some(anchor) = navigation
            .iter()
            .find(|anchor| anchor.line as usize == index + 1)
        {
            let id = TargetId(format!("plan:declaration:{}", row.id.0));
            row.metadata.target.push(TargetRange {
                id: id.clone(),
                range: TextRange {
                    start: TextPosition { row: 0, column: 0 },
                    end: TextPosition {
                        row: row.text.row_count(),
                        column: 0,
                    },
                },
            });
            let mut anchor = anchor.clone();
            anchor.line = (i64::from(anchor.line) + new_start as i64 + deferred_rows).try_into()?;
            target.insert(id, anchor);
        }
    }
    block.splice(start..end, replacement);
    let mut block = forge_buffer::collapse::project(block, &source.collapse)?;
    group_changes(&mut block, &target, &source.viewed_files)?;
    let visible: std::collections::HashSet<_> = block
        .iter()
        .flat_map(|block| &block.metadata.target)
        .map(|range| &range.id)
        .collect();
    target.retain(|id, _| visible.contains(id));
    Ok((block, target))
}

pub fn project(
    source: &PlanReviewSource,
    width: &WidthProfile,
    annotation: &[ReviewAnnotation],
    revision: &HashMap<String, (RegionRevision, EditSequence)>,
    focused: Option<&str>,
) -> Result<(Vec<BufferBlock>, HashMap<TargetId, PlanNavigationAnchor>)> {
    if source.document.design.is_some() {
        let started = Instant::now();
        let result = source
            .analysis
            .clone()
            .run(|| {
                super::design_review::project(
                    &source.document,
                    width,
                    crate::design_review::ReviewAnnotationView {
                        annotation,
                        revision,
                        focused,
                    },
                    &source.syntax,
                    source.trace.as_ref(),
                    source.files.as_ref(),
                    super::design_review::ReviewSelection {
                        filter: source.filter,
                        revealed: &source.revealed,
                        body: None,
                    },
                )
            })
            .and_then(|(mut block, mut target)| {
                if let Some(review) = &source.execution_review {
                    let (heading, body) = review.split_once('\n').unwrap_or((review, ""));
                    let mut heading = render_report_markdown(
                        BlockId("plan:execution:heading".into()),
                        heading,
                        width,
                        &mut target,
                    )?;
                    let report = render_report_markdown(
                        BlockId("plan:execution:report".into()),
                        body,
                        width,
                        &mut target,
                    )?;
                    heading.metadata.fold.push(FoldRange {
                        collapsed_suffix: Some(" …".into()),
                        heading_start: None,
                        collapse_children: false,
                        expand_children: false,
                        heading_marker: false,
                        id: FoldId("plan:execution:report".into()),
                        start: TextPosition { row: 0, column: 0 },
                        end: BlockAnchor {
                            block: report.id.clone(),
                            position: TextPosition {
                                row: report.text.row_count(),
                                column: 0,
                            },
                        },
                        closed: true,
                    });
                    block.push(heading);
                    block.push(report);
                }
                let mut block = forge_buffer::collapse::project(block, &source.collapse)?;
                group_changes(&mut block, &target, &source.viewed_files)?;
                let visible: std::collections::HashSet<_> = block
                    .iter()
                    .flat_map(|block| &block.metadata.target)
                    .map(|target| &target.id)
                    .collect();
                target.retain(|id, _| visible.contains(id));
                Ok((block, target))
            });
        if let Some(trace) = &source.trace {
            trace.record(
                "plan.review.projection",
                started.elapsed(),
                result.as_ref().map_or(0, |(block, _)| block.len()),
            );
        }
        return result;
    }
    let rendered = MarkdownRenderer::source(
        BlockId("plan:markdown".into()),
        source
            .rendered
            .markdown
            .strip_suffix('\n')
            .unwrap_or(&source.rendered.markdown),
        width,
    )?;
    let rows = rendered.block.text.row_count();
    let mut source_output = HashMap::new();
    for mapping in &rendered.source {
        for source_row in mapping.source.clone() {
            source_output.insert(source_row + 1, mapping.output.clone());
        }
    }
    let mut row_anchor = HashMap::new();
    let mut target = HashMap::new();
    for anchor in &source.rendered.navigation.anchor {
        let output = source_output
            .get(&(anchor.line as usize))
            .context("plan source mapping is missing")?;
        for row in output.clone() {
            row_anchor.entry(row).or_insert(anchor);
        }
    }
    let mut insertion: HashMap<usize, Vec<&ReviewAnnotation>> = HashMap::new();
    for annotation in annotation {
        let output = source_output
            .get(&(annotation.source.end_line as usize))
            .context("annotation source mapping is missing")?;
        insertion
            .entry(output.end.saturating_sub(1))
            .or_default()
            .push(annotation);
    }
    let mut block = Vec::new();
    let mut row_block = Vec::new();
    let mut row_decoration: HashMap<usize, Vec<Decoration>> = HashMap::new();
    for decoration in &rendered.block.metadata.decoration {
        for row in decoration.range.start.row..=decoration.range.end.row.min(rows.saturating_sub(1))
        {
            let length = rendered
                .block
                .text
                .row(row)
                .context("decoration source row is missing")?
                .len();
            if let Some(range) = row_range(&decoration.range, row, length) {
                row_decoration.entry(row).or_default().push(Decoration {
                    range,
                    capture: decoration.capture.clone(),
                    priority: decoration.priority,
                });
            }
        }
    }
    for row in 0..rows {
        row_block.push(block.len());
        let mut text = rendered
            .block
            .text
            .row(row)
            .context("rendered plan row is missing")?;
        let mut metadata = BlockMetadata {
            decoration: row_decoration.remove(&row).unwrap_or_default(),
            markdown: row_anchor
                .get(&row)
                .is_some_and(|anchor| anchor.json_path == "/overview"),
            ..Default::default()
        };
        if let Some(syntax) = &source.syntax.legacy {
            metadata.decoration.clear();
            forge_diff_view::projection::append_source_syntax_row(
                &mut metadata,
                syntax,
                row,
                0,
                text,
            )?;
        }
        if let Some(anchor) = row_anchor.get(&row).filter(|_| !text.is_empty()) {
            append_semantic_style(&mut metadata, &anchor.target, text);
            if let Some(overlay) = metadata.source_overlay.iter_mut().find(|overlay| {
                overlay.capture == "ForgeRightAlignedOwner"
                    && overlay.range.end.column == text.trim_end().len()
            }) {
                text = text[..overlay.range.start.column].trim_end();
                overlay.range.start.column = text.len();
                overlay.range.end.column = text.len();
                for decoration in [
                    &mut metadata.decoration,
                    &mut metadata.visible_decoration,
                    &mut metadata.source_highlight,
                ] {
                    decoration.retain_mut(|decoration| {
                        decoration.range.end.column = decoration.range.end.column.min(text.len());
                        decoration.range.start.column < decoration.range.end.column
                    });
                }
            }
            let id = TargetId(format!("plan:source:{}:{row}", anchor.line));
            metadata.target.push(TargetRange {
                id: id.clone(),
                range: TextRange {
                    start: TextPosition { row: 0, column: 0 },
                    end: TextPosition {
                        row: 0,
                        column: text.len(),
                    },
                },
            });
            target.insert(id, (*anchor).clone());
        }
        block.push(BufferBlock {
            id: BlockId(format!("plan:row:{row}")),
            text: BufferText::from_rows([text])?,
            metadata,
        });
        for annotation in insertion.remove(&row).unwrap_or_default() {
            block.push(annotation_block(
                annotation,
                width,
                focused == Some(annotation.id.as_str()),
                revision
                    .get(&annotation.id)
                    .copied()
                    .unwrap_or((RegionRevision(0), EditSequence(0))),
                &mut target,
            )?);
        }
    }
    let headings: Vec<_> = source
        .rendered
        .markdown
        .lines()
        .enumerate()
        .filter_map(|(row, text)| {
            let depth = text.bytes().take_while(|byte| *byte == b'#').count();
            (depth > 0 && depth <= 6 && text.as_bytes().get(depth) == Some(&b' '))
                .then(|| {
                    source_output
                        .get(&(row + 1))
                        .map(|output| (row, depth, output.start))
                })
                .flatten()
        })
        .collect();
    let mut following = Vec::new();
    for (source_row, depth, start) in headings.iter().rev() {
        while following
            .last()
            .is_some_and(|(next_depth, _)| next_depth > depth)
        {
            following.pop();
        }
        let end = following.last().map(|(_, start)| *start).unwrap_or(rows);
        following.push((*depth, *start));
        if end <= start + 1 {
            continue;
        }
        let start_block = row_block[*start];
        let end_block = if end == rows {
            block.len()
        } else {
            row_block[end]
        };
        let endpoint = &block[end_block - 1];
        let end = BlockAnchor {
            block: endpoint.id.clone(),
            position: TextPosition {
                row: endpoint.text.row_count(),
                column: 0,
            },
        };
        block[start_block].metadata.fold.push(FoldRange {
            collapsed_suffix: None,
            heading_start: None,
            collapse_children: false,
            expand_children: false,
            heading_marker: false,
            id: FoldId(format!("plan:heading:{source_row}")),
            start: TextPosition { row: 0, column: 0 },
            end,
            closed: false,
        });
    }
    for range in task_ranges(
        &source.rendered.navigation.anchor,
        source.rendered.markdown.lines().count() + 1,
    ) {
        let anchor = range.anchor;
        let source_start = anchor.line as usize;
        let source_end = range.end;
        let start = source_output[&source_start].start;
        let end = source_output
            .get(&source_end)
            .map(|range| range.start)
            .unwrap_or(rows);
        if end <= start + 1 {
            continue;
        }
        let end_block = row_block.get(end).copied().unwrap_or(block.len());
        let endpoint = &block[end_block - 1];
        let endpoint = BlockAnchor {
            block: endpoint.id.clone(),
            position: TextPosition {
                row: endpoint.text.row_count(),
                column: 0,
            },
        };
        let heading_end = source
            .rendered
            .navigation
            .anchor
            .iter()
            .filter(|next| next.json_path == anchor.json_path)
            .map(|next| source_output[&(next.line as usize)].end)
            .max()
            .unwrap_or(start + 1);
        let (fold_id, closed) = match &anchor.target {
            PlanReviewTarget::Stage { id, .. } => (format!("plan:stage:{id}"), false),
            PlanReviewTarget::Task { .. } => (
                format!(
                    "plan:task:{}",
                    source
                        .document
                        .task_at(&anchor.json_path)
                        .context("task navigation does not belong to the reviewed plan")?
                        .id
                ),
                true,
            ),
            _ => (format!("plan:change:{}", anchor.json_path), false),
        };
        let heading_start = Some(BlockAnchor {
            block: block[row_block[start]].id.clone(),
            position: TextPosition { row: 0, column: 0 },
        });
        block[row_block[heading_end - 1]]
            .metadata
            .fold
            .push(FoldRange {
                collapsed_suffix: None,
                heading_start,
                collapse_children: false,
                expand_children: false,
                heading_marker: false,
                id: FoldId(fold_id),
                start: TextPosition { row: 0, column: 0 },
                end: endpoint,
                closed,
            });
    }
    for (path, source_start, source_end) in file_tree_ranges(
        &source.rendered.navigation.anchor,
        source.rendered.markdown.lines().count() + 1,
    ) {
        let start = source_output[&source_start].start;
        let end = source_output
            .get(&source_end)
            .map(|range| range.start)
            .unwrap_or(rows);
        if end <= start + 1 {
            continue;
        }
        let end_block = row_block.get(end).copied().unwrap_or(block.len());
        let endpoint_block = &block[end_block - 1];
        let endpoint = BlockAnchor {
            block: endpoint_block.id.clone(),
            position: TextPosition { row: 0, column: 0 },
        };
        block[row_block[start]].metadata.fold.push(FoldRange {
            collapsed_suffix: None,
            heading_start: None,
            id: FoldId(format!("plan:file-tree:{}", super::digest(path.as_bytes()))),
            collapse_children: false,
            expand_children: false,
            heading_marker: false,
            start: TextPosition { row: 0, column: 0 },
            end: endpoint,
            closed: true,
        });
    }
    if source.is_historical() {
        for block in &mut block {
            block.metadata.editable_region.clear();
        }
    }
    let mut narrative = narrative_rows(&block, width, &source.syntax.narrative)?;
    let mut heights = HashMap::new();
    for row in &mut block {
        if let Some(rendered) = narrative.remove(&row.id) {
            rendered.apply(row, &mut target);
            heights.insert(row.id.clone(), row.text.row_count());
        }
    }
    for fold in block.iter_mut().flat_map(|row| &mut row.metadata.fold) {
        if fold.end.position.row > 0
            && let Some(height) = heights.get(&fold.end.block)
        {
            fold.end.position.row = *height;
        }
    }
    Ok((block, target))
}

/// Preserve the authored row identity while replacing a narrative row's contents.
pub(super) struct NarrativeRow {
    text: BufferText,
    decoration: Vec<Decoration>,
    segment: Vec<MarkdownSegment>,
    source_start: usize,
    link: Vec<(TargetRange, String)>,
}

impl NarrativeRow {
    /// Rebase authored navigation and style spans onto the row's visible content.
    pub(super) fn apply(
        self,
        row: &mut BufferBlock,
        target: &mut HashMap<TargetId, PlanNavigationAnchor>,
    ) {
        let remap = |range: &TextRange| {
            if range.end.row > 0 {
                return Some(TextRange {
                    start: TextPosition { row: 0, column: 0 },
                    end: TextPosition {
                        row: self.text.row_count(),
                        column: 0,
                    },
                });
            }
            let start = self.source_start + range.start.column;
            let end = self.source_start + range.end.column;
            let mut pieces = self.segment.iter().filter_map(|segment| {
                let first = start.max(segment.source.start);
                let last = end.min(segment.source.end);
                if first >= last {
                    return None;
                }
                let mut range = segment.display.clone();
                if segment.source.len() == range.end.column - range.start.column {
                    range.end.column = range.start.column + last - segment.source.start;
                    range.start.column += first - segment.source.start;
                }
                Some(range)
            });
            let mut visible = pieces.next()?;
            for piece in pieces {
                visible.end = piece.end;
            }
            Some(visible)
        };
        row.metadata.target.retain_mut(|target| {
            remap(&target.range).is_some_and(|range| {
                target.range = range;
                true
            })
        });
        row.metadata.decoration.retain_mut(|decoration| {
            remap(&decoration.range).is_some_and(|range| {
                decoration.range = range;
                true
            })
        });
        row.metadata.decoration.extend(self.decoration);
        row.metadata.markdown_segment = self.segment;
        row.metadata.markdown = false;
        row.text = self.text;
        let owner = row
            .metadata
            .target
            .last()
            .and_then(|entry| target.get(&entry.id));
        let line = owner.map_or(0, |anchor| anchor.line);
        let path = owner.map_or_else(String::new, |anchor| anchor.json_path.clone());
        register_markdown_targets(row, self.link, line, &path, target);
    }
}

/// Render contiguous authored narrative, keeping stable row IDs for comments and folds.
pub(super) fn narrative_rows(
    source: &[BufferBlock],
    width: &WidthProfile,
    syntax: &HashMap<MarkdownCodeSource, Option<HighlightedSource>>,
) -> Result<HashMap<BlockId, NarrativeRow>> {
    let mut result = HashMap::new();
    for run in source
        .split(|row| !row.metadata.markdown)
        .filter(|run| !run.is_empty())
    {
        let mut text = String::new();
        let mut start = Vec::with_capacity(run.len());
        for (index, row) in run.iter().enumerate() {
            if index != 0 {
                text.push('\n');
            }
            start.push(text.len());
            text.push_str(row.text.row(0).context("plan narrative row is missing")?);
        }
        // The diagram view reads the authored Mermaid fences from these rows.
        let mut rendered = if run[0].id.0.starts_with("plan:metadata:flows:") {
            MarkdownRenderer::source(run[0].id.clone(), &text, width)?
        } else {
            MarkdownRenderer::render_transcript(run[0].id.clone(), &text, width)?
        };
        for code in &rendered.code {
            if let Some(source) = MarkdownCodeSource::capture(code)
                && let Some(Some(syntax)) = syntax.get(&source)
            {
                markdown_code_apply(&mut rendered.block.metadata, code, syntax)?;
            }
        }
        let display = rendered.block.text.wire_rows();
        let mut row_decoration = vec![Vec::new(); display.len()];
        for item in rendered
            .block
            .metadata
            .decoration
            .iter()
            .chain(&rendered.block.metadata.visible_decoration)
        {
            let first = item.range.start.row;
            let last = (item.range.end.row + 1).min(display.len());
            for position in first..last {
                if let Some(range) = row_range(&item.range, position, display[position].len()) {
                    row_decoration[position].push(Decoration {
                        range,
                        capture: item.capture.clone(),
                        priority: item.priority,
                    });
                }
            }
        }
        let link: HashMap<_, _> = rendered
            .link
            .into_iter()
            .map(|link| (link.target, link.destination))
            .collect();
        let mut row_link = vec![Vec::new(); display.len()];
        for item in &rendered.block.metadata.target {
            let Some(destination) = link.get(&item.id) else {
                continue;
            };
            let first = item.range.start.row;
            let last = (item.range.end.row + 1).min(display.len());
            for position in first..last {
                if let Some(range) = row_range(&item.range, position, display[position].len()) {
                    row_link[position].push((
                        TargetRange {
                            id: item.id.clone(),
                            range,
                        },
                        destination.clone(),
                    ));
                }
            }
        }
        let mut display_end = 0;
        for (index, row) in run.iter().enumerate() {
            let output = &rendered.source[index].output;
            let first = display_end;
            let boundary = rendered
                .source
                .get(index + 1)
                .map_or(display.len(), |next| {
                    if output.start == next.output.start {
                        output.end
                    } else {
                        next.output.start
                    }
                });
            display_end = boundary.clamp(first, display.len());
            if index + 1 == run.len() {
                display_end = display.len();
            }
            let mut decoration = Vec::new();
            let mut link = Vec::new();
            for (offset, position) in (first..display_end).enumerate() {
                for mut item in std::mem::take(&mut row_decoration[position]) {
                    item.range.start.row = offset;
                    item.range.end.row = offset;
                    if row.id.0.starts_with("plan:metadata:decisions:")
                        && item.capture == "@markup.strong.markdown_inline"
                    {
                        item.capture = "ForgeStatusHeader".into();
                    }
                    decoration.push(item);
                }
                for (mut item, destination) in std::mem::take(&mut row_link[position]) {
                    item.id.0 = format!("{}:{}", item.id.0, row.id.0);
                    item.range.start.row = offset;
                    item.range.end.row = offset;
                    link.push((item, destination));
                }
            }
            let segments = &rendered.block.metadata.markdown_segment;
            let first_segment = segments.partition_point(|item| item.display.start.row < first);
            let end_segment = segments.partition_point(|item| item.display.start.row < display_end);
            let segment = segments[first_segment..end_segment]
                .iter()
                .cloned()
                .map(|mut item| {
                    item.display.start.row -= first;
                    item.display.end.row -= first;
                    item
                })
                .collect();
            let text = if first == display_end {
                BufferText::from_rows([""])?
            } else {
                BufferText::from_rows(&display[first..display_end])?
            };
            result.insert(
                row.id.clone(),
                NarrativeRow {
                    text,
                    decoration,
                    segment,
                    source_start: start[index],
                    link,
                },
            );
        }
    }
    Ok(result)
}

fn register_markdown_targets(
    row: &mut BufferBlock,
    link: Vec<(TargetRange, String)>,
    line: u32,
    path: &str,
    target: &mut HashMap<TargetId, PlanNavigationAnchor>,
) {
    let range = link.into_iter().map(|(range, destination)| {
        target.insert(
            range.id.clone(),
            PlanNavigationAnchor {
                line,
                columns: None,
                label: destination.clone(),
                target: PlanReviewTarget::MarkdownLink { destination },
                json_path: path.to_owned(),
                path: None,
            },
        );
        range
    });
    row.metadata.target.splice(..0, range);
}

fn render_report_markdown(
    id: BlockId,
    source: &str,
    width: &WidthProfile,
    target: &mut HashMap<TargetId, PlanNavigationAnchor>,
) -> Result<BufferBlock> {
    let rendered = MarkdownRenderer::render_transcript(id, source, width)?;
    let mut block = rendered.block;
    let link = take_markdown_links(&mut block, rendered.link);
    register_markdown_targets(&mut block, link, 0, "", target);
    Ok(block)
}

fn take_markdown_links(
    block: &mut BufferBlock,
    link: Vec<forge_markdown::markdown::MarkdownLink>,
) -> Vec<(TargetRange, String)> {
    let destination: HashMap<_, _> = link
        .into_iter()
        .map(|link| (link.target, link.destination))
        .collect();
    std::mem::take(&mut block.metadata.target)
        .into_iter()
        .filter_map(|range| destination.get(&range.id).cloned().map(|url| (range, url)))
        .collect()
}

pub(super) fn append_semantic_style(
    metadata: &mut BlockMetadata,
    target: &PlanReviewTarget,
    text: &str,
) {
    match target {
        PlanReviewTarget::Behavior { offset, .. } => {
            append_range(
                metadata,
                text.len() - text.trim_start().len(),
                text.len(),
                if *offset == 0 { "Normal" } else { "@comment" },
            );
        }
        PlanReviewTarget::Call { name, .. } => {
            let Some(start) = text.find(name.as_str()) else {
                return;
            };
            append_semantic_span(metadata, target, text, start..start + name.len());
        }
        _ => append_semantic_span(metadata, target, text, 0..text.len()),
    }
}

/// Color one target on a rendered row. A reference entry occupies `span`, coloring qualifying
/// segments as types or modules and its final segment by the reference kind; other targets
/// style the whole row and ignore `span`.
pub(super) fn append_semantic_span(
    metadata: &mut BlockMetadata,
    target: &PlanReviewTarget,
    text: &str,
    span: std::ops::Range<usize>,
) {
    match target {
        PlanReviewTarget::Call { kind, .. } => {
            let Some(name) = text.get(span.clone()) else {
                return;
            };
            let start = span.start;
            let member = name.rfind([':', '.', '#']).map_or(0, |column| column + 1);
            let mut cursor = 0;
            while cursor < member {
                let Some(relative) = name[cursor..member]
                    .find(|character: char| character.is_alphabetic() || character == '_')
                else {
                    break;
                };
                let opening = cursor + relative;
                let closing = name[opening..member]
                    .find(|character: char| !character.is_alphanumeric() && character != '_')
                    .map_or(member, |length| opening + length);
                let identifier = &name[opening..closing];
                let capture = if identifier.chars().next().is_some_and(char::is_uppercase) {
                    "@type"
                } else if name[closing..].starts_with("::") {
                    "@module"
                } else {
                    "@variable"
                };
                append_range(metadata, start + opening, start + closing, capture);
                cursor = closing;
            }
            append_range(
                metadata,
                start + member,
                start + name.len(),
                match kind {
                    super::CallKind::Property => "@variable.member",
                    super::CallKind::Value => "@variable",
                    super::CallKind::Construct
                        if member > 0
                            && name[member..]
                                .chars()
                                .next()
                                .is_some_and(char::is_lowercase) =>
                    {
                        "@function.method.call"
                    }
                    super::CallKind::Construct => "ForgeWalkthroughType",
                    super::CallKind::Call | super::CallKind::Callback if member > 0 => {
                        "@function.method.call"
                    }
                    super::CallKind::Call | super::CallKind::Callback => "@function.call",
                },
            );
        }
        PlanReviewTarget::Task { title } => {
            append_term(metadata, text, title, "ForgeWalkthroughItemTitle", 0)
        }
        PlanReviewTarget::File { path }
        | PlanReviewTarget::DependencyManifest { manifest: path } => {
            append_term(metadata, text, "file", "ForgeFileKeyword", 0);
            append_term(metadata, text, path, "ForgeWalkthroughItemTitle", 0);
        }
        PlanReviewTarget::Dependency { name } => {
            append_action(metadata, text);
            append_term(metadata, text, name, "ForgeDependencyName", 0);
            if let Some(start) = text
                .find('(')
                .zip(text.rfind(')'))
                .filter(|(start, end)| start < end)
            {
                append_range(metadata, start.0, start.1 + 1, "ForgePlanMetadata");
            }
        }
        PlanReviewTarget::Entity { name } => {
            append_action(metadata, text);
            append_declaration_keyword(metadata, text);
            append_term(
                metadata,
                text,
                name,
                if text.contains("fn ") {
                    "@function"
                } else {
                    "@type"
                },
                0,
            );
        }
        PlanReviewTarget::EntityMember { member, .. } => {
            append_term(
                metadata,
                text,
                member,
                if text.contains('(') {
                    "@function.method"
                } else {
                    "@variable.member"
                },
                0,
            );
            append_signature_style(metadata, text, member);
        }
        PlanReviewTarget::EnumVariant { variant, .. } => {
            append_term(metadata, text, variant, "@variable", 0)
        }
        PlanReviewTarget::EnumVariantField { field, .. } => {
            append_term(metadata, text, field, "@variable.member", 0);
            append_signature_style(metadata, text, field);
        }
        PlanReviewTarget::FlowStep {
            target_name,
            target_is_type,
            ..
        } => {
            append_term(
                metadata,
                text,
                target_name,
                if *target_is_type {
                    "@type"
                } else {
                    "@function"
                },
                0,
            );
        }
        PlanReviewTarget::FlowEdge {
            callable_name,
            callable_kind,
            target_name,
            target_is_type,
            ..
        } => {
            if let Some(callable_name) = callable_name {
                let capture = if callable_kind
                    .is_some_and(|kind| format!("{kind:?}").eq_ignore_ascii_case("method"))
                {
                    "@function.method.call"
                } else {
                    "@function.call"
                };
                append_term(metadata, text, callable_name, capture, 0);
            }
            if *target_is_type {
                append_last_term(metadata, text, target_name, "@type");
            }
        }
        PlanReviewTarget::FlowEdgeResult { type_name } => {
            append_last_term(metadata, text, type_name, "@type")
        }
        PlanReviewTarget::FlowBranch { .. } => {
            append_term(metadata, text, "when", "@keyword.conditional", 0)
        }
        PlanReviewTarget::Test { category } => {
            append_action(metadata, text);
            append_term(metadata, text, &format!("{category:?}Test"), "@type", 0);
        }
        PlanReviewTarget::Subtask { .. } => append_action(metadata, text),
        PlanReviewTarget::FileTreeFile { path } => {
            append_file_tree_prefix(metadata, text);
            append_file_tree_action(metadata, text);
            let name = path.rsplit(['/', '\\']).next().unwrap_or(path);
            append_term(metadata, text, name, "ForgeWalkthroughItemTitle", 0);
        }
        PlanReviewTarget::FileTreeEntity { name, .. } => {
            append_file_tree_prefix(metadata, text);
            append_file_tree_action(metadata, text);
            append_declaration_keyword(metadata, text);
            append_term(metadata, text, name, "@type", 0)
        }
        PlanReviewTarget::FileTreeTest { name, category, .. } => {
            append_file_tree_prefix(metadata, text);
            append_file_tree_action(metadata, text);
            append_term(metadata, text, &format!("{category:?}Test"), "@type", 0);
            append_term(metadata, text, name, "@function", 0);
        }
        _ => {}
    }
    if matches!(
        target,
        PlanReviewTarget::Entity { .. }
            | PlanReviewTarget::FlowStep { .. }
            | PlanReviewTarget::FlowEdge { .. }
    ) {
        append_owner_alignment(metadata, text);
    }
}

fn append_signature_style(metadata: &mut BlockMetadata, text: &str, member: &str) {
    let mut cursor = 0;
    while cursor < text.len() {
        let Some(relative) =
            text[cursor..].find(|character: char| character.is_alphabetic() || character == '_')
        else {
            break;
        };
        let start = cursor + relative;
        let end = text[start..]
            .find(|character: char| !character.is_alphanumeric() && character != '_')
            .map_or(text.len(), |length| start + length);
        cursor = end;
        let identifier = &text[start..end];
        if identifier == member || text[..start].ends_with('\'') {
            continue;
        }
        let suffix = text[end..].trim_start();
        let capture = if matches!(
            identifier,
            "mut" | "dyn" | "impl" | "const" | "fn" | "unsafe" | "extern"
        ) {
            "@keyword.modifier"
        } else if suffix.starts_with(':') && !suffix.starts_with("::") {
            "@variable.parameter"
        } else {
            "@type"
        };
        append_range(metadata, start, end, capture);
    }
}

fn append_file_tree_prefix(metadata: &mut BlockMetadata, text: &str) {
    let content = text.trim_start_matches([' ', '├', '└', '─', '│']);
    append_range(
        metadata,
        0,
        text.len().saturating_sub(content.len()),
        "ForgePlanMetadata",
    );
}

fn append_file_tree_action(metadata: &mut BlockMetadata, text: &str) {
    for (term, capture) in [
        ("(new)", "ForgeWalkthroughActionAdd"),
        ("(remove)", "ForgeWalkthroughActionRemove"),
    ] {
        if text.contains(term) {
            append_term(metadata, text, term, capture, 0);
            return;
        }
    }
}

fn append_action(metadata: &mut BlockMetadata, text: &str) {
    for (term, capture) in [
        ("Add", "ForgeWalkthroughActionAdd"),
        ("Modify", "ForgeWalkthroughActionModify"),
        ("Remove", "ForgeWalkthroughActionRemove"),
        ("Rename", "ForgeWalkthroughActionRename"),
    ] {
        if text.split_whitespace().any(|word| word == term) {
            append_term(metadata, text, term, capture, 0);
            break;
        }
    }
}

fn append_declaration_keyword(metadata: &mut BlockMetadata, text: &str) {
    for term in [
        "abstract class",
        "interface",
        "resource",
        "struct",
        "class",
        "trait",
        "config",
        "cache",
        "adapter",
        "enum",
        "fn",
    ] {
        if text.contains(term) {
            append_term(metadata, text, term, "@keyword", 0);
            break;
        }
    }
    append_term(metadata, text, "extends", "@keyword", 0);
}

fn append_owner_alignment(metadata: &mut BlockMetadata, text: &str) {
    let Some(path_start) = text.rfind('[') else {
        return;
    };
    let path_end = text.trim_end().len();
    if !text[..path_end].ends_with(']')
        || (!text[..path_start].trim().is_empty() && !text[..path_start].ends_with("  "))
    {
        return;
    }
    metadata
        .source_overlay
        .push(forge_buffer::block::SourceOverlay {
            range: TextRange {
                start: TextPosition {
                    row: 0,
                    column: path_start,
                },
                end: TextPosition {
                    row: 0,
                    column: path_end,
                },
            },
            text: text[path_start..path_end].into(),
            capture: "ForgeRightAlignedOwner".into(),
            priority: 200,
        });
}

fn append_last_term(metadata: &mut BlockMetadata, text: &str, term: &str, capture: &str) {
    if let Some(column) = text.rfind(term) {
        append_range(metadata, column, column + term.len(), capture);
    }
}

fn append_term(metadata: &mut BlockMetadata, text: &str, term: &str, capture: &str, offset: usize) {
    if term.is_empty() || offset > text.len() {
        return;
    }
    if let Some(relative) = text[offset..].find(term) {
        let column = offset + relative;
        append_range(metadata, column, column + term.len(), capture);
    }
}

fn append_range(metadata: &mut BlockMetadata, start: usize, end: usize, capture: &str) {
    if start >= end {
        return;
    }
    metadata.visible_decoration.push(Decoration {
        range: TextRange {
            start: TextPosition {
                row: 0,
                column: start,
            },
            end: TextPosition {
                row: 0,
                column: end,
            },
        },
        capture: capture.into(),
        priority: 200,
    });
}

fn file_tree_ranges(anchor: &[PlanNavigationAnchor], end: usize) -> Vec<(&str, usize, usize)> {
    let mut active = None;
    let mut ranges = Vec::new();
    for anchor in anchor {
        match &anchor.target {
            PlanReviewTarget::FileTreeFile { path } => {
                if let Some((path, start)) = active.replace((path.as_str(), anchor.line as usize)) {
                    ranges.push((path, start, anchor.line as usize));
                }
            }
            PlanReviewTarget::FileTreeEntity { .. } | PlanReviewTarget::FileTreeTest { .. } => {}
            _ => {
                if let Some((path, start)) = active.take() {
                    ranges.push((path, start, anchor.line as usize));
                }
            }
        }
    }
    if let Some((path, start)) = active {
        ranges.push((path, start, end));
    }
    ranges
}

struct TaskRange<'anchor> {
    anchor: &'anchor PlanNavigationAnchor,
    end: usize,
}

fn task_ranges(anchor: &[PlanNavigationAnchor], end: usize) -> Vec<TaskRange<'_>> {
    let mut active: Vec<(usize, &PlanNavigationAnchor, bool)> = Vec::new();
    let mut ranges = Vec::new();
    for anchor in anchor {
        let depth = match &anchor.target {
            PlanReviewTarget::Section { .. } => 0,
            PlanReviewTarget::Stage { .. } => 1,
            PlanReviewTarget::Task { .. } => 2,
            PlanReviewTarget::File { .. } if anchor.json_path.starts_with("/stages/") => 3,
            PlanReviewTarget::Subtask { .. } => 4,
            PlanReviewTarget::Test { .. } if anchor.json_path.starts_with("/stages/") => 4,
            _ => continue,
        };
        if active
            .last()
            .is_some_and(|(_, previous, _)| previous.json_path == anchor.json_path)
        {
            continue;
        }
        while let Some((current, previous, fold)) = active.pop() {
            if current < depth {
                active.push((current, previous, fold));
                break;
            }
            if fold {
                ranges.push(TaskRange {
                    anchor: previous,
                    end: anchor.line as usize,
                });
            }
        }
        if depth > 0 {
            let fold = matches!(
                anchor.target,
                PlanReviewTarget::Stage { .. }
                    | PlanReviewTarget::Task { .. }
                    | PlanReviewTarget::Subtask { .. }
            );
            active.push((depth, anchor, fold));
        }
    }
    for (_, anchor, fold) in active {
        if fold {
            ranges.push(TaskRange { anchor, end });
        }
    }
    ranges
}

pub(super) fn annotation_block(
    annotation: &ReviewAnnotation,
    width: &WidthProfile,
    focused: bool,
    version: (RegionRevision, EditSequence),
    target: &mut HashMap<TargetId, PlanNavigationAnchor>,
) -> Result<BufferBlock> {
    let label = if annotation.source.start_line == annotation.source.end_line {
        format!("line {}", annotation.source.start_line)
    } else {
        format!(
            "lines {}-{}",
            annotation.source.start_line, annotation.source.end_line
        )
    };
    let mut rows = Vec::new();
    let mut body_decoration = Vec::new();
    let mut body_segment = Vec::new();
    let mut body_link = Vec::new();
    if focused {
        let right = format!(" {label} ");
        let mut left = " Plan comment ".to_owned();
        while !left.is_empty() && width.cells(&format!("{left}{right}"), 0)? > width.columns {
            left.pop();
        }
        rows.push(format!(
            "{left}{}{right}",
            "-".repeat(
                width
                    .columns
                    .saturating_sub(width.cells(&format!("{left}{right}"), 0)?)
            )
        ));
        rows.extend(annotation.source.body.split('\n').map(str::to_owned));
    } else {
        let inner = width.columns.saturating_sub(7).clamp(4, 84);
        let mut profile = width.clone();
        profile.columns = inner.saturating_sub(2).max(1);
        let heading = profile
            .wrap_plain(&format!(" Plan comment • {label} "), 0)?
            .remove(0);
        rows.push(format!(
            "  ╭─{heading}{}╮",
            "─".repeat(inner.saturating_sub(width.cells(&heading, 0)? + 1))
        ));
        let rendered = MarkdownRenderer::render(
            BlockId(format!("plan:annotation:{}", annotation.id)),
            &annotation.source.body,
            &profile,
        )?;
        let mut body = rendered.block;
        body_link = take_markdown_links(&mut body, rendered.link);
        let rebase = |range: &mut TextRange| {
            if range.end.row == body.text.row_count() {
                range.end.row = body.text.row_count() - 1;
                range.end.column = body.text.row(range.end.row).unwrap_or_default().len();
            }
            for position in [&mut range.start, &mut range.end] {
                position.row += 1;
                position.column += "  │ ".len();
            }
        };
        for (link, _) in &mut body_link {
            rebase(&mut link.range);
        }
        body_segment = body.metadata.markdown_segment;
        for segment in &mut body_segment {
            rebase(&mut segment.display);
        }
        body_decoration = body.metadata.decoration;
        for decoration in &mut body_decoration {
            rebase(&mut decoration.range);
            decoration.priority = decoration.priority.saturating_add(30);
        }
        for line in body.text.wire_rows() {
            let fill = inner.saturating_sub(width.cells(line, 0)? + 2);
            rows.push(format!("  │ {line}{} │", " ".repeat(fill)));
        }
    }
    let end = TextPosition {
        row: rows.len() - 1,
        column: rows.last().context("annotation row is missing")?.len(),
    };
    rows.push(if focused {
        "-".repeat(width.columns)
    } else {
        format!(
            "  ╰{}╯",
            "─".repeat(width.columns.saturating_sub(7).clamp(4, 84))
        )
    });
    let mut decoration: Vec<Decoration> = rows
        .iter()
        .enumerate()
        .map(|(row, text)| Decoration {
            range: TextRange {
                start: TextPosition { row, column: 0 },
                end: TextPosition {
                    row,
                    column: text.len(),
                },
            },
            capture: if focused {
                if row == 0 || row + 1 == rows.len() {
                    "ForgeReviewCommentBoxHeader"
                } else {
                    "ForgeReviewCommentBox"
                }
            } else if row == 0 {
                "ForgeWalkthroughItemTitle"
            } else {
                "ForgeWalkthroughComment"
            }
            .into(),
            priority: 120,
        })
        .collect();
    if !focused {
        for (row, text) in rows.iter().enumerate() {
            let (start, end) = if row == 0 {
                ("  ╭─".len(), text.find('─').unwrap() + '─'.len_utf8())
            } else {
                ("  │ ".len(), text.len().saturating_sub(" │".len()))
            };
            if row + 1 == rows.len() {
                decoration[row].capture = "FloatBorder".into();
                continue;
            }
            let end = if row == 0 {
                text[start..]
                    .find('─')
                    .map(|offset| start + offset)
                    .unwrap_or(text.len() - '╮'.len_utf8())
            } else {
                end
            };
            decoration[row].capture = "FloatBorder".into();
            decoration.push(Decoration {
                range: TextRange {
                    start: TextPosition { row, column: start },
                    end: TextPosition { row, column: end },
                },
                capture: if row == 0 {
                    "ForgeWalkthroughItemTitle"
                } else {
                    "ForgeWalkthroughComment"
                }
                .into(),
                priority: 121,
            });
        }
    }
    decoration.extend(body_decoration);
    let mut block = BufferBlock {
        id: BlockId(format!("plan:annotation:{}", annotation.id)),
        text: BufferText::from_rows(rows)?,
        metadata: BlockMetadata {
            decoration,
            markdown_segment: body_segment,
            editable_region: if focused {
                vec![EditableRegion {
                    id: RegionId(annotation.id.clone()),
                    revision: version.0,
                    sequence: version.1,
                    range: TextRange {
                        start: TextPosition { row: 1, column: 0 },
                        end,
                    },
                }]
            } else {
                Vec::new()
            },
            ..Default::default()
        },
    };
    register_markdown_targets(
        &mut block,
        body_link,
        annotation.source.end_line,
        "",
        target,
    );
    Ok(block)
}

fn row_range(range: &TextRange, row: usize, length: usize) -> Option<TextRange> {
    if row < range.start.row
        || row > range.end.row
        || (row == range.end.row && range.end.column == 0)
    {
        return None;
    }
    let start = if row == range.start.row {
        range.start.column
    } else {
        0
    };
    let end = if row == range.end.row {
        range.end.column
    } else {
        length
    };
    (start < end).then_some(TextRange {
        start: TextPosition {
            row: 0,
            column: start,
        },
        end: TextPosition {
            row: 0,
            column: end,
        },
    })
}

#[cfg(test)]
mod tests {

    use super::*;
    use forge_buffer::document::BufferDocument;
    use forge_buffer::identity::DocumentId;
    use forge_plan::PlanAnnotationInput;

    struct Projection {
        markdown: String,
        overview: u32,
        block: Vec<BufferBlock>,
        target: HashMap<TargetId, PlanNavigationAnchor>,
    }

    fn annotated_review() -> Projection {
        let mut canonical = forge_plan::document::test_fixture(
            "plan",
            "A **bold** overview with [several words](src/lib.rs)",
        );
        canonical.stages[0].tasks[0].title = "Implement the canonical plan state and preserve every source anchor across repeated inspection and execution transitions without losing evidence".into();
        let source = crate::fixture::source(canonical).unwrap();
        let anchor = source
            .rendered
            .navigation
            .anchor
            .iter()
            .find(|anchor| anchor.json_path == "/overview")
            .unwrap();
        let annotation = ReviewAnnotation {
            attachments: Vec::new(),
            parent_id: None,
            anchor: None,
            id: "note".into(),
            source: PlanAnnotationInput {
                attachments: Vec::new(),
                thread_context: None,
                start_line: anchor.line,
                end_line: anchor.line,
                body: "literal **comment**\n".into(),
                diff: None,
            },
        };
        let width = WidthProfile {
            columns: 20,
            ..Default::default()
        };
        let (block, target) = project(
            &source,
            &width,
            &[annotation],
            &HashMap::from([("note".into(), (RegionRevision(7), EditSequence(9)))]),
            Some("note"),
        )
        .unwrap();
        Projection {
            markdown: source.rendered.markdown.clone(),
            overview: anchor.line,
            block,
            target,
        }
    }

    #[test]
    fn projected_rows_preserve_canonical_lines_and_right_align_owners() {
        let Projection {
            markdown, block, ..
        } = annotated_review();
        let projected_source: Vec<_> = block
            .iter()
            .filter(|block| block.id.0.starts_with("plan:row:"))
            .collect();
        let canonical_rows = markdown
            .strip_suffix('\n')
            .unwrap_or(&markdown)
            .split('\n')
            .collect::<Vec<_>>();
        assert_eq!(projected_source.len(), canonical_rows.len());
        let mut owner_count = 0;
        for (block, canonical) in projected_source.iter().zip(canonical_rows) {
            let text = block.text.row(0).unwrap();
            if let Some(owner) = block
                .metadata
                .source_overlay
                .iter()
                .find(|overlay| overlay.capture == "ForgeRightAlignedOwner")
            {
                owner_count += 1;
                assert_eq!(
                    text,
                    canonical.strip_suffix(&owner.text).unwrap().trim_end()
                );
                assert_eq!(owner.range.start.column, text.len());
                assert_eq!(owner.range.start, owner.range.end);
                assert!(!text.ends_with(' '));
            } else {
                assert_eq!(
                    text,
                    canonical
                        .replace("**bold**", "bold")
                        .replace("[several words](src/lib.rs)", "several words")
                );
            }
        }
        assert!(owner_count > 0);
    }

    #[test]
    fn stages_open_with_tasks_folded_below_their_headings() {
        let block = annotated_review().block;
        let (owner, task) = block
            .iter()
            .find_map(|block| {
                block
                    .metadata
                    .fold
                    .iter()
                    .find(|fold| fold.id.0.starts_with("plan:task:"))
                    .map(|fold| (block, fold))
            })
            .unwrap();
        assert!(task.closed);
        assert_eq!(task.start.row, 0);
        assert_ne!(task.heading_start.as_ref().unwrap().block, owner.id);
        let folds = || block.iter().flat_map(|block| &block.metadata.fold);
        let stage = folds()
            .find(|fold| fold.id.0.starts_with("plan:stage:"))
            .unwrap();
        assert!(!stage.closed);
        for task in folds().filter(|fold| fold.id.0.starts_with("plan:task:")) {
            let endpoint = block
                .iter()
                .find(|block| block.id == task.end.block)
                .unwrap();
            assert!(
                endpoint
                    .text
                    .row(task.end.position.row - 1)
                    .unwrap()
                    .trim()
                    .is_empty()
            );
        }
    }

    #[test]
    fn focused_annotation_preserves_literal_text_and_edit_identity() {
        let block = annotated_review().block;
        let document = BufferDocument::new(DocumentId("review".into()), block).unwrap();
        let annotation = document
            .block(&BlockId("plan:annotation:note".into()))
            .unwrap();
        assert_eq!(
            annotation.metadata.editable_region[0].sequence,
            EditSequence(9)
        );
        assert!(annotation.text.row(0).unwrap().contains("line "));
        assert_eq!(
            &annotation.text.wire_rows()[1..],
            &["literal **comment**", "", "--------------------"]
        );
        assert_eq!(
            annotation.metadata.editable_region[0].revision,
            RegionRevision(7)
        );
    }

    #[test]
    fn rendered_overview_links_resolve_to_the_canonical_source_line() {
        let Projection {
            overview: line,
            block,
            target,
            ..
        } = annotated_review();
        let document = BufferDocument::new(DocumentId("review".into()), block).unwrap();
        assert!(
            target
                .values()
                .any(|target| target.json_path == "/overview")
        );
        let overview = document
            .block(&BlockId(format!("plan:row:{}", line - 1)))
            .unwrap();
        let column = overview.text.row(0).unwrap().find("several words").unwrap();
        let link = overview.target_at(TextPosition { row: 0, column }).unwrap();
        assert_eq!(target[link].line, line);
        assert!(matches!(
            &target[link].target,
            PlanReviewTarget::MarkdownLink { destination } if destination == "src/lib.rs"
        ));
        assert!(
            document
                .snapshot()
                .block
                .iter()
                .any(|block| !block.metadata.decoration.is_empty())
        );
    }
}
