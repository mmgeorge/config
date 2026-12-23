use std::collections::{HashMap, HashSet};

use crate::error::{Context, Result};
use forge_buffer::block::{
    BlockAnchor, BlockMetadata, BufferBlock, Decoration, TargetRange, TextChunk, TextPosition,
    TextRange,
};
use forge_buffer::identity::{BlockId, EditSequence, FoldId, RegionRevision, TargetId};
use forge_buffer::text::BufferText;
use forge_buffer::width::{LayoutWidth, WidthProfile};
use forge_diff::{DisplayRow, DisplaySource, RowCoordinates, RowKind};

use forge_diff_view::file_header::FileChange;
use forge_diff_view::presentation::{FoldPolicy, RowChange};
use forge_syntax::source::SourceSide;
use forge_syntax::syntax::{
    AlgorithmDiffLineKind, DeclarationFilter, DeclarationOverview, DeclarationVisibility,
    classify_algorithm_diff_line,
};

use super::review_annotation::ReviewAnnotation;
use super::{
    PlanDocument, PlanNavigationAnchor, PlanNavigationIndex, PlanReviewTarget, RenderedPlan,
};
use forge_buffer::check_display::{FILE_LABEL, file_bullet, file_bullet_width, path_text};
use forge_checks::{
    CheckScope,
    explicit::{CaseAddress, Selector},
};

pub(super) struct ReviewAnnotationView<'view> {
    pub(super) annotation: &'view [ReviewAnnotation],
    pub(super) revision: &'view HashMap<String, (RegionRevision, EditSequence)>,
    pub(super) focused: Option<&'view str>,
}

struct DesignReviewRows {
    block: Vec<BufferBlock>,
    navigation: PlanNavigationIndex,
    hidden: HashSet<BlockId>,
    contextual: HashSet<BlockId>,
    skipped: HashMap<BlockId, i64>,
    saved_line: HashMap<BlockId, u32>,
    walkthrough: WalkthroughPlacement,
}

/// Frame placement is separate from canonical rows used by reviewer annotations.
#[derive(Default)]
struct WalkthroughPlacement {
    after: HashMap<BlockId, Vec<usize>>,
    documentation: HashMap<BlockId, Vec<BlockId>>,
}

/// Identify the projected block for a zero-based step.
pub(super) fn walkthrough_block(index: usize) -> BlockId {
    BlockId(format!("plan:walkthrough:{}", index + 1))
}

const FILE_FOLD: FoldPolicy = FoldPolicy {
    closed: true,
    collapse_children: false,
    expand_children: false,
};

const FLOW_FOLD: FoldPolicy = FoldPolicy {
    closed: true,
    collapse_children: false,
    expand_children: false,
};

fn file_heading(
    presenter: &forge_diff_view::presentation::DiffPresenter,
    id: BlockId,
    change: FileChange,
    label: &str,
    delta: Option<super::design::DeclarationDelta>,
    width: Option<&WidthProfile>,
) -> Result<BufferBlock> {
    let mut suffix = Vec::new();
    if let Some(delta) = delta {
        for (count, marker, capture) in [
            (delta.added, '+', "ForgeAddRange"),
            (delta.modified, '~', "ForgeModifyRange"),
            (delta.removed, '-', "ForgeDeleteRange"),
        ] {
            if count > 0 {
                suffix.push(TextChunk {
                    text: format!(" {marker}{count}"),
                    capture: capture.into(),
                });
            }
        }
    }
    let chunks = if let Some(width) = width {
        change.fitted_header(LayoutWidth::from(width), label, suffix)?
    } else {
        let mut chunks = change.header(label, forge_diff_view::file_header::FileSummary::None);
        chunks.extend(suffix);
        chunks
    };
    Ok(presenter.heading(id, chunks)?)
}

pub fn render(document: &PlanDocument) -> Result<RenderedPlan> {
    let DesignReviewRows {
        block, navigation, ..
    } = rows(
        document,
        None,
        &HashMap::new(),
        false,
        None,
        ReviewSelection {
            filter: DeclarationFilter::default(),
            revealed: &HashSet::new(),
            body: None,
        },
    )?;
    let markdown = block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .map(|row| format!("{row}\n"))
        .collect::<String>();
    let mut rendered = RenderedPlan {
        markdown,
        navigation,
    };
    append_walkthrough_targets(document, &mut rendered)?;
    Ok(rendered)
}

/// Add one canonical annotation line per comment without shifting saved declaration lines.
pub(super) fn append_walkthrough_targets(
    document: &PlanDocument,
    rendered: &mut RenderedPlan,
) -> Result<()> {
    let Some(design) = &document.design else {
        return Ok(());
    };
    if design.document.walkthrough.is_empty()
        || rendered
            .navigation
            .anchor
            .last()
            .is_some_and(|anchor| matches!(anchor.target, PlanReviewTarget::Walkthrough { .. }))
    {
        return Ok(());
    }
    if !rendered.markdown.ends_with('\n') {
        rendered.markdown.push('\n');
    }
    let first = rendered.markdown.lines().count() + 1;
    for (index, step) in design.document.walkthrough.iter().enumerate() {
        let label = format!(
            "Walkthrough comment on `{}` in `{}`",
            step.symbol, step.path
        )
        .replace(['\r', '\n'], " ");
        rendered.markdown.push_str(&label);
        rendered.markdown.push('\n');
        rendered.navigation.anchor.push(PlanNavigationAnchor {
            line: (first + index).try_into()?,
            columns: None,
            target: PlanReviewTarget::Walkthrough {
                index,
                path: step.path.clone(),
                symbol: step.symbol.clone(),
            },
            json_path: format!("/design/document/walkthrough/{index}"),
            path: Some(step.path.clone()),
            label,
        });
    }
    Ok(())
}

/// Locates the canonical rows owned by the test section, excluding its separator.
pub(super) fn test_source_range(rendered: &RenderedPlan) -> Result<(usize, usize)> {
    let mut lines = rendered
        .navigation
        .anchor
        .iter()
        .filter(|anchor| {
            matches!(
                anchor.target,
                PlanReviewTarget::TestCase { .. }
                    | PlanReviewTarget::Section {
                        section: super::PlanSection::Tests
                    }
            )
        })
        .map(|anchor| anchor.line as usize);
    let first = lines.next().context("saved plan has no test section")?;
    let (mut start, mut end) = (first, first);
    for line in lines {
        start = start.min(line);
        end = end.max(line);
    }
    // The inventory always owns a blank row after its heading, even without cases.
    Ok((start - 1, end.max(start + 1)))
}

/// The saved heading fixes the canonical source offset of a requested subtree.
#[derive(Clone, Copy)]
pub(super) struct FileBody<'a> {
    pub id: &'a str,
    pub path: &'a str,
    pub first_line: u32,
}

/// Visibility and file scope of a declaration review projection.
#[derive(Clone, Copy)]
pub(super) struct ReviewSelection<'a> {
    /// Filters for declarations and imports.
    pub filter: DeclarationFilter,
    /// Source positions explicitly revealed by the reviewer.
    pub revealed: &'a HashSet<(String, String, u32)>,
    /// Requested file subtree, or `None` for the full review.
    pub body: Option<FileBody<'a>>,
}

/// Project a declaration review and its navigation targets for the requested scope.
pub(super) fn project(
    document: &PlanDocument,
    width: &WidthProfile,
    annotations: ReviewAnnotationView<'_>,
    syntax: &super::review_source::ReviewSyntaxCache,
    files: Option<&super::review_files::ReviewFiles>,
    selection: ReviewSelection<'_>,
) -> Result<(Vec<BufferBlock>, HashMap<TargetId, PlanNavigationAnchor>)> {
    let ReviewSelection { filter, body, .. } = selection;
    let ReviewAnnotationView {
        annotation,
        revision,
        focused,
    } = annotations;
    let DesignReviewRows {
        block: source,
        navigation,
        mut hidden,
        contextual,
        skipped,
        saved_line,
        mut walkthrough,
    } = rows(
        document,
        Some(width),
        &syntax.declaration,
        true,
        files,
        selection,
    )?;
    let check_rows = if body.is_none() {
        review_checks(document.design.as_ref(), width)?
    } else {
        Vec::new()
    };
    let mut target = HashMap::new();
    let design = document
        .design
        .as_ref()
        .context("declaration review has no design")?;
    let mut narrative =
        super::review_projection::narrative_rows(&source, width, &syntax.narrative)?;
    let narrative_spans = if body.is_none() {
        super::review_symbols::spans(design)
    } else {
        HashMap::new()
    };
    let needs_symbols = !narrative_spans.is_empty()
        || navigation.anchor.iter().any(|anchor| {
            matches!(
                anchor.target,
                PlanReviewTarget::Call {
                    kind: super::CallKind::Value | super::CallKind::Construct,
                    ..
                }
            )
        });
    let uncached;
    let narrative_symbols = if !needs_symbols {
        uncached = super::review_symbols::NarrativeSymbols::default();
        &uncached
    } else if let Some(files) = files {
        files.symbols(design)?
    } else {
        uncached = super::review_symbols::NarrativeSymbols::new(design, std::path::Path::new(""))?;
        &uncached
    };
    let mut block = Vec::new();
    let mut source_end = HashMap::new();
    let mut omitted = 0;
    let mut deferred_rows = body.map_or(0, |file| i64::from(file.first_line.saturating_sub(1)));
    for (index, mut row) in source.into_iter().enumerate() {
        if let Some(index) = row
            .id
            .0
            .strip_prefix("plan:configured-checks:")
            .and_then(|index| index.parse::<usize>().ok())
        {
            row.text = check_rows[index].text.clone();
            row.metadata.decoration = check_rows[index].metadata.decoration.clone();
        }
        deferred_rows += skipped.get(&row.id).copied().unwrap_or(0);
        let context = contextual.contains(&row.id);
        if context {
            omitted += 1;
        }
        let line = index as u32 + 1;
        let address = saved_line.get(&row.id).copied().unwrap_or(if context { 0 } else {
            u32::try_from(i64::from(line - omitted) + deferred_rows)?
        });
        let first = navigation
            .anchor
            .partition_point(|anchor| anchor.line < line);
        let line_anchor = &navigation.anchor[first
            ..navigation
                .anchor
                .partition_point(|anchor| anchor.line <= line)];
        if let Some(anchor) = line_anchor.last() {
            // An anchor with columns marks one of several targets on its row.
            let entry_span = line_anchor
                .iter()
                .filter_map(|anchor| {
                    anchor
                        .columns
                        .map(|[start, end]| (anchor, start as usize, end as usize))
                })
                .collect::<Vec<_>>();
            if matches!(
                anchor.target,
                PlanReviewTarget::Call { .. } | PlanReviewTarget::Behavior { .. }
            ) && !row
                .metadata
                .visible_decoration
                .iter()
                .any(|decoration| decoration.capture.ends_with(".algorithm"))
            {
                let text = row.text.row(0).unwrap_or_default();
                if entry_span.is_empty() {
                    super::review_projection::append_semantic_style(
                        &mut row.metadata,
                        &anchor.target,
                        text,
                    );
                    restyle_narrative_reference(
                        &mut row.metadata,
                        &anchor.target,
                        narrative_symbols,
                    );
                } else {
                    for (entry, start, end) in &entry_span {
                        super::review_projection::append_semantic_span(
                            &mut row.metadata,
                            &entry.target,
                            text,
                            *start..*end,
                        );
                        restyle_narrative_reference(
                            &mut row.metadata,
                            &entry.target,
                            narrative_symbols,
                        );
                    }
                }
            }
            for (entry, start, end) in entry_span {
                let id = TargetId(format!("plan:declaration:{}:{start}", row.id.0));
                row.metadata.target.push(TargetRange {
                    id: id.clone(),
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
                });
                let mut entry = entry.clone();
                entry.line = address;
                target.insert(id, entry);
            }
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
            anchor.line = address;
            super::review_symbols::decorate(
                &mut row,
                &anchor,
                &narrative_spans,
                narrative_symbols,
                &mut target,
            );
            target.insert(id, anchor);
        }
        let row_id = row.id.clone();
        if let Some(rendered) = narrative.remove(&row_id) {
            rendered.apply(&mut row, &mut target);
        }
        let steps = walkthrough.after.remove(&row_id);
        let mut body_folds = Vec::new();
        if steps.is_some() {
            // Keep the comments visible when the pseudocode below the signature is folded.
            (body_folds, row.metadata.fold) = std::mem::take(&mut row.metadata.fold)
                .into_iter()
                .partition(|fold| fold.id.0.starts_with("plan:calls:"));
        }
        source_end.insert(
            row_id.clone(),
            BlockAnchor {
                block: row_id.clone(),
                position: TextPosition {
                    row: row.text.row_count(),
                    column: 0,
                },
            },
        );
        block.push(row);
        let mut steps = steps.into_iter().flatten().peekable();
        while let Some(index) = steps.next() {
            let mut note = walkthrough_anchor(index)?;
            if steps.peek().is_none() {
                note.metadata.fold = std::mem::take(&mut body_folds);
                source_end.insert(
                    row_id.clone(),
                    BlockAnchor {
                        block: note.id.clone(),
                        position: TextPosition {
                            row: note.text.row_count(),
                            column: 0,
                        },
                    },
                );
            }
            block.push(note);
        }
        for annotation in annotation.iter().filter(|annotation| {
            address != 0 && annotation.source.end_line == address
        }) {
            let comment = super::review_projection::annotation_block(
                annotation,
                width,
                focused == Some(annotation.id.as_str()),
                revision.get(&annotation.id).copied().unwrap_or_default(),
                &mut target,
            )?;
            source_end.insert(
                row_id.clone(),
                BlockAnchor {
                    block: comment.id.clone(),
                    position: TextPosition {
                        row: comment.text.row_count(),
                        column: 0,
                    },
                },
            );
            block.push(comment);
        }
    }
    for item in &mut block {
        for fold in &mut item.metadata.fold {
            if fold.end.position.row > 0
                && let Some(end) = source_end.get(&fold.end.block)
            {
                fold.end = end.clone();
            }
        }
    }
    block = attach_walkthrough_documentation(
        block,
        &source_end,
        walkthrough.documentation,
        &mut hidden,
    )?;
    if filter.public_only || !hidden.is_empty() {
        block = filtered_blocks(block, &hidden, body.is_none(), filter.public_only)?;
        let visible_target = block
            .iter()
            .flat_map(|block| &block.metadata.target)
            .map(|range| range.id.clone())
            .collect::<HashSet<_>>();
        target.retain(|id, _| visible_target.contains(id));
    }
    Ok((block, target))
}

/// Move detached context rows after assigning their canonical review positions.
fn attach_walkthrough_documentation(
    mut blocks: Vec<BufferBlock>,
    source_end: &HashMap<BlockId, BlockAnchor>,
    mut attachments: HashMap<BlockId, Vec<BlockId>>,
    hidden: &mut HashSet<BlockId>,
) -> Result<Vec<BufferBlock>> {
    if attachments.is_empty() {
        return Ok(blocks);
    }
    let positions: HashMap<_, _> = blocks
        .iter()
        .enumerate()
        .map(|(index, block)| (block.id.clone(), index))
        .collect();
    let mut moved = HashSet::new();
    for docs in attachments.values_mut() {
        let mut span = Vec::new();
        for doc in docs.drain(..) {
            let first = positions[&doc];
            let last = positions[&source_end[&doc].block];
            span.extend(blocks[first..=last].iter().map(|block| block.id.clone()));
        }
        moved.extend(span.iter().cloned());
        *docs = span;
    }

    // Trim the old folds before moving their endpoints to the destination hunk.
    let mut preceding = None;
    let mut replacement = HashMap::new();
    for block in &blocks {
        if moved.contains(&block.id) {
            replacement.insert(block.id.clone(), preceding.clone());
        } else {
            preceding = Some(BlockAnchor {
                block: block.id.clone(),
                position: TextPosition {
                    row: block.text.row_count(),
                    column: 0,
                },
            });
        }
    }
    for block in &mut blocks {
        let owner = positions[&block.id];
        block.metadata.fold.retain_mut(|fold| {
            let Some(end) = replacement.get(&fold.end.block) else {
                return true;
            };
            if let Some(end) = end
                && positions[&end.block] > owner
            {
                fold.end = end.clone();
                return true;
            }
            if fold.id.0 == block.id.0 && block.id.0.contains(":hunk:") {
                hidden.insert(block.id.clone());
            }
            false
        });
    }
    let (detached, remaining): (Vec<_>, Vec<_>) = blocks
        .into_iter()
        .partition(|block| moved.contains(&block.id));
    let mut detached: HashMap<_, _> = detached
        .into_iter()
        .map(|block| (block.id.clone(), block))
        .collect();
    let mut projected = Vec::with_capacity(remaining.len() + detached.len());
    for block in remaining {
        for doc in attachments.remove(&block.id).into_iter().flatten() {
            projected.push(
                detached
                    .remove(&doc)
                    .context("walkthrough documentation row is missing")?,
            );
        }
        projected.push(block);
    }
    crate::error::ensure!(
        detached.is_empty(),
        "walkthrough documentation destination is missing"
    );
    Ok(projected)
}

/// Give the editor a stable source anchor for one authored comment.
fn walkthrough_anchor(index: usize) -> Result<BufferBlock> {
    Ok(BufferBlock {
        id: walkthrough_block(index),
        text: BufferText::from_rows([""])?,
        metadata: BlockMetadata::default(),
    })
}

struct WalkthroughAnchor {
    index: usize,
    heading: usize,
    signature: std::ops::RangeInclusive<usize>,
}

#[derive(Default)]
struct WalkthroughPositions {
    steps: HashMap<usize, Vec<usize>>,
    documentation: std::collections::BTreeMap<usize, usize>,
}

/// Locate a file's symbol steps in its rendered declaration coordinates.
fn walkthrough_rows(
    path: &str,
    source: &super::calls::CallPresentation,
    steps: &[(usize, &super::DesignWalkthroughComment)],
) -> Result<(Vec<WalkthroughAnchor>, HashSet<usize>)> {
    if steps.is_empty() {
        return Ok(Default::default());
    }
    let inventory = DeclarationOverview::review_symbols(path, &source.plain)
        .context("walkthrough declarations are unavailable")?;
    let mut anchors = Vec::new();
    let mut visible = HashSet::new();
    for &(index, step) in steps {
        let name = &step.symbol;
        let symbol = forge_syntax::syntax::resolve_symbol(&inventory, name, |symbol| &symbol.name)
            .with_context(|| {
                format!("walkthrough declaration `{name}` is unavailable in {path}")
            })?;
        anchors.push(WalkthroughAnchor {
            index,
            heading: source.declaration_row[&(symbol.start - 1)],
            signature: source.declaration_row[&(symbol.signature - 1)]
                ..=source.declaration_row[&(symbol.end - 1)],
        });
        let mut declaration = (symbol.start - 1..symbol.end).collect::<HashSet<_>>();
        for child in &inventory {
            if symbol.start < child.start && child.end < symbol.end {
                for row in child.start - 1..child.end {
                    declaration.remove(&row);
                }
            }
        }
        visible.extend(
            source
                .plain_row
                .iter()
                .enumerate()
                .filter_map(|(row, plain)| declaration.contains(plain).then_some(row)),
        );
    }
    Ok((anchors, visible))
}

/// Anchor each card after the signature and keep detached documentation with the declaration.
fn walkthrough_positions(
    diff: &mut super::review_diff::FileDiff,
    side: SourceSide,
    source: &super::calls::CallPresentation,
    anchors: Vec<WalkthroughAnchor>,
) -> WalkthroughPositions {
    if anchors.is_empty() {
        return WalkthroughPositions::default();
    }
    let mut hunk_by_row = HashMap::new();
    for (index, hunk) in diff.hunk.iter().enumerate() {
        for row in &hunk.row {
            if let Some(coordinate) = row.new_coordinate().or_else(|| row.old_coordinate())
                && coordinate.side == side
            {
                hunk_by_row
                    .entry(coordinate.line)
                    .or_insert((index, row.kind()));
            }
        }
    }
    let mut positions = WalkthroughPositions::default();
    let mut missing = Vec::new();
    for anchor in anchors {
        let first = *anchor.signature.start();
        let last = *anchor.signature.end();
        let docs = anchor.heading..first;
        let signature_hunk = hunk_by_row.get(&first).map(|&(hunk, _)| hunk);
        let attached = docs.clone().all(|row| {
            hunk_by_row
                .get(&row)
                .is_some_and(|&(hunk, _)| Some(hunk) == signature_hunk)
        });
        let changed = docs.clone().any(|row| {
            hunk_by_row
                .get(&row)
                .is_some_and(|&(_, kind)| kind != RowKind::Context)
        });
        if attached || changed {
            if !hunk_by_row.contains_key(&anchor.heading) {
                missing.push(anchor.heading);
            }
        } else {
            for doc in docs {
                positions.documentation.entry(doc).or_insert(first);
                if !hunk_by_row.contains_key(&doc) {
                    missing.push(doc);
                }
            }
        }
        if signature_hunk.is_none() {
            missing.extend(anchor.signature);
        } else if !hunk_by_row.contains_key(&last) {
            missing.push(last);
        }
        positions.steps.entry(last).or_default().push(anchor.index);
    }
    diff.reveal_walkthrough(side, source, &missing);
    positions
}

fn rows(
    document: &PlanDocument,
    width: Option<&WidthProfile>,
    syntax: &HashMap<(String, String), super::review_source::ReviewSyntax>,
    inspection: bool,
    files: Option<&super::review_files::ReviewFiles>,
    selection: ReviewSelection<'_>,
) -> Result<DesignReviewRows> {
    let ReviewSelection {
        filter,
        revealed,
        body,
    } = selection;
    let design = document
        .design
        .as_ref()
        .context("declaration review has no design")?;
    let parsed = design.parsed()?;
    let report = super::implementation_report::report_exchange(&document.plan_id).is_some();
    let mut block = Vec::new();
    let mut display_row = HashMap::<(String, String, usize), usize>::new();
    let mut navigation = PlanNavigationIndex {
        plan_id: document.plan_id.clone(),
        plan_version: document.version,
        anchor: Vec::new(),
        file_visibility: Default::default(),
    };
    let mut skipped = HashMap::new();
    let mut saved_line = HashMap::new();
    let mut walkthrough = WalkthroughPlacement::default();
    let mut hidden = HashSet::new();
    let mut contextual_path = HashSet::new();
    let mut contextual_block = HashSet::new();
    let mut visibility = HashMap::<(String, String), DeclarationVisibility>::new();
    let mut presentation =
        HashMap::<(String, String), std::sync::Arc<super::calls::CallPresentation>>::new();
    let included: HashSet<_> = revealed.iter().map(|(path, _, _)| path.clone()).collect();
    if let Some(body) = body.filter(|body| body.id.starts_with("plan:tests:file:")) {
        let (block, anchors) =
            test_inventory(design, inspection, files, &mut skipped, Some(body.path))?;
        navigation.anchor = anchors;
        return Ok(DesignReviewRows {
            block,
            navigation,
            hidden,
            contextual: contextual_block,
            skipped,
            saved_line,
            walkthrough,
        });
    }
    let ordered_files =
        if let Some(body) = body {
            let heading = files.and_then(|files| files.for_path(body.path));
            vec![super::review_file_layout::ReviewFile {
                baseline: heading
                    .map_or(body.path, |heading| &heading.before)
                    .to_owned(),
                proposed: heading
                    .map_or(body.path, |heading| &heading.after)
                    .to_owned(),
            }]
        } else if let Some(inventory) = files {
            let mut ordered: Vec<_> = inventory
                .files
                .iter()
                .map(|file| super::review_file_layout::ReviewFile {
                    baseline: file.before.clone(),
                    proposed: file.after.clone(),
                })
                .collect();
            // A jump may introduce unchanged context. Its lines have no canonical source offset.
            let mut contextual: Vec<_> = included
                .iter()
                .filter(|path| inventory.for_path(path).is_none())
                .collect();
            contextual.sort();
            ordered.extend(contextual.into_iter().map(|path| {
                super::review_file_layout::ReviewFile {
                    baseline: path.clone(),
                    proposed: path.clone(),
                }
            }));
            ordered
        } else {
            super::review_file_layout::order(design, &included)?
        };
    let mut steps_by_path = HashMap::<_, Vec<_>>::new();
    for (index, step) in design.document.walkthrough.iter().enumerate() {
        steps_by_path
            .entry(step.path.as_str())
            .or_default()
            .push((index, step));
    }
    for file in ordered_files {
        let path = file.baseline;
        let destination = file.proposed;
        let steps = steps_by_path
            .get(destination.as_str())
            .map(Vec::as_slice)
            .unwrap_or_default();
        if let Some((inventory, heading)) =
            files.and_then(|inventory| Some((inventory, inventory.for_path(&destination)?)))
            && body.is_none()
            && (!inventory.loaded.contains(&heading.id)
                || (steps.is_empty() && !heading.visibility.visible(filter)))
            && !revealed
                .iter()
                .any(|(file, _, _)| file == &path || file == &destination)
        {
            let start = block.len();
            let change = if path != destination {
                FileChange::Renamed
            } else if !design.baseline.contains_key(&path) {
                FileChange::Added
            } else if !parsed.proposed.contains_key(&destination) {
                FileChange::Deleted
            } else {
                FileChange::Modified
            };
            let label = if path != destination {
                format!("{path} → {destination}")
            } else {
                destination.clone()
            };
            block.push(file_heading(
                &forge_diff_view::presentation::DiffPresenter::new(Default::default()),
                BlockId(heading.id.clone()),
                change,
                &label,
                heading.delta,
                width,
            )?);
            block.last_mut().unwrap().metadata.change_scope =
                Some(forge_buffer::change::ChangeScope {
                    file: heading.id.clone(),
                    target: forge_buffer::change::ChangeTarget::File { total: None },
                });
            navigation.anchor.push(PlanNavigationAnchor {
                columns: None,
                line: block.len() as u32,
                target: PlanReviewTarget::File {
                    path: destination.clone(),
                },
                json_path: format!("/design/proposed/{}", pointer(&destination)),
                path: Some(destination),
                label,
            });
            let deferred = BlockId(format!("{}:hunk:deferred", heading.id));
            if steps.is_empty() && !heading.visibility.visible(filter) {
                hidden.insert(BlockId(heading.id.clone()));
                hidden.insert(deferred.clone());
            }
            skipped.insert(deferred.clone(), i64::from(heading.rows) - 2);
            block.push(BufferBlock {
                id: deferred,
                text: BufferText::from_rows([""])?,
                metadata: Default::default(),
            });
            fold(&mut block, start, &heading.id, FILE_FOLD)?;
            continue;
        }
        let loaded = files.and_then(|files| files.for_path(&destination).map(|file| (files, file)));
        let authored;
        let comparison = if let Some((files, file)) = loaded {
            files.comparison(design, file)?
        } else {
            authored = super::review_input::FileComparison::authored(design, &path, &destination)?;
            &authored
        };
        let sides = comparison.sides.clone();
        let (walkthrough_side, walkthrough_source) = sides
            .after
            .as_deref()
            .map_or((SourceSide::Old, sides.before.as_deref()), |source| {
                (SourceSide::New, Some(source))
            });
        let (walkthrough_anchors, walkthrough_visible) = match walkthrough_source {
            Some(source) if !report => walkthrough_rows(&destination, source, steps)?,
            _ => Default::default(),
        };
        let mut walkthrough_context: Vec<_> = walkthrough_anchors
            .iter()
            .map(|anchor| (walkthrough_side, anchor.heading))
            .collect();
        walkthrough_context.sort_unstable_by_key(|&(_, row)| row);
        walkthrough_context.dedup();
        let explicitly_revealed = revealed
            .iter()
            .any(|(file, side, _)| file == &path && side == "baseline")
            || revealed
                .iter()
                .any(|(file, side, _)| file == &destination && side == "proposed");
        let reference_context = revealed
            .iter()
            .filter_map(|(file, side, line)| {
                if file == &path && side == "baseline" {
                    Some((forge_syntax::source::SourceSide::Old, *line))
                } else if file == &destination && side == "proposed" {
                    Some((forge_syntax::source::SourceSide::New, *line))
                } else {
                    None
                }
            })
            .filter_map(|(side, row)| comparison.position((side, row as usize)))
            .map(|(side, row)| (side, row as u32))
            .collect::<Vec<_>>();
        let mut diff = super::review_diff::FileDiff::new(
            &path,
            &destination,
            comparison,
            loaded.map(|_| filter),
            &walkthrough_context,
            &reference_context,
        )?;
        let mut locations = match walkthrough_source.filter(|_| inspection) {
            Some(source) => {
                walkthrough_positions(&mut diff, walkthrough_side, source, walkthrough_anchors)
            }
            None => WalkthroughPositions::default(),
        };
        if diff.hunk.is_empty()
            && sides.before.is_some()
            && sides.after.is_some()
            && path == destination
            && steps.is_empty()
        {
            continue;
        }
        let file_visibility = match files.and_then(|inventory| inventory.for_path(&destination)) {
            Some(heading) => heading.visibility,
            None => diff.visibility(&sides)?,
        };
        if !inspection {
            navigation
                .file_visibility
                .insert(destination.clone(), file_visibility);
        }
        let hide_file = inspection
            && steps.is_empty()
            && !explicitly_revealed
            && !file_visibility.visible(filter);
        let expanded = if inspection && let Some(files) = files {
            diff.expand_context(&sides, files, filter)?
        } else {
            Default::default()
        };
        if let Some((files, heading)) = loaded {
            diff.pin(&sides, &files.pinned_positions(heading, comparison));
        }
        let super::review_diff::ReviewSides { before, after } = sides;
        let signature_replacements = if inspection {
            super::review_alignment::signature_replacements(comparison, &diff)?
        } else {
            HashMap::new()
        };
        if before.as_ref().map(|source| &source.declaration.text)
            == after.as_ref().map(|source| &source.declaration.text)
            && path == destination
            && explicitly_revealed
        {
            contextual_path.insert(path.clone());
        }
        if let Some(before) = before {
            if inspection {
                visibility.insert(
                    (path.clone(), "baseline".into()),
                    super::calls::visibility(
                        &path,
                        &before,
                        if revealed
                            .iter()
                            .any(|(file, side, _)| file == &path && side == "baseline")
                        {
                            DeclarationFilter::ALL
                        } else {
                            filter
                        },
                    )?
                    .clone(),
                );
            }
            presentation.insert((path.clone(), "baseline".into()), before);
        }
        if let Some(after) = after {
            if inspection {
                visibility.insert(
                    (destination.clone(), "proposed".into()),
                    super::calls::visibility(
                        &destination,
                        &after,
                        if revealed
                            .iter()
                            .any(|(file, side, _)| file == &destination && side == "proposed")
                        {
                            DeclarationFilter::ALL
                        } else {
                            filter
                        },
                    )?
                    .clone(),
                );
            }
            presentation.insert((destination, "proposed".into()), after);
        }
        let file = &diff;
        let hunks = &file.hunk;
        let mut declaration_rows = Vec::new();
        let mut walkthrough_targets = Vec::new();
        let presenter = forge_diff_view::presentation::DiffPresenter::new(Default::default());
        let start = block.len();
        let path = file
            .new_path
            .as_ref()
            .or(file.old_path.as_ref())
            .context("diff file has no path")?;
        let status = if file.old_path.is_none() {
            FileChange::Added
        } else if file.new_path.is_none() {
            FileChange::Deleted
        } else if file.old_path != file.new_path {
            FileChange::Renamed
        } else {
            FileChange::Modified
        };
        let display = if matches!(status, FileChange::Renamed) {
            format!("{} → {path}", file.old_path.as_deref().unwrap())
        } else {
            path.clone()
        };
        let identity = file.old_path.as_deref().unwrap_or(path);
        let id = format!("plan:design:file:{}", super::digest(identity.as_bytes()));
        let delta = match files.and_then(|inventory| inventory.for_path(path)) {
            Some(heading) => heading.delta,
            None => parsed.review_delta(design, identity, path),
        };
        block.push(file_heading(
            &presenter,
            BlockId(id.clone()),
            status,
            &display,
            delta,
            width,
        )?);
        let scope = |target| {
            Some(forge_buffer::change::ChangeScope {
                file: id.clone(),
                target,
            })
        };
        block[start].metadata.change_scope = scope(diff.changes.file());
        // A file-level explanation also covers removed declarations and configuration changes.
        if inspection && report && !steps.is_empty() {
            walkthrough.after.insert(
                block[start].id.clone(),
                steps.iter().map(|(index, _)| *index).collect(),
            );
        }
        navigation.anchor.push(PlanNavigationAnchor {
            columns: None,
            line: block.len() as u32,
            target: PlanReviewTarget::File { path: path.clone() },
            json_path: format!("/design/proposed/{}", pointer(path)),
            path: Some(path.clone()),
            label: display,
        });
        for (hunk_index, hunk) in hunks.iter().enumerate() {
            let hunk_start = block.len();
            let hunk_id = format!("{id}:hunk:{hunk_index}");
            let counts = forge_diff_view::presentation::counts(&hunk.row);
            block.push(presenter.hunk(BlockId(hunk_id.clone()), counts)?);
            block[hunk_start].metadata.change_scope =
                scope(diff.changes.group(&hunk.group.raw_ids));
            let mut canonical = 0;
            for (position, row) in hunk.row.iter().enumerate() {
                let key = (hunk_index, position);
                let row_index = if let Some(suffix) = expanded.extra.get(&key) {
                    contextual_block.insert(BlockId(format!("{hunk_id}:row:{suffix}")));
                    suffix.clone()
                } else {
                    canonical += 1;
                    (canonical - 1).to_string()
                };
                let id = BlockId(format!("{hunk_id}:row:{row_index}"));
                if let Some(control) = expanded.control.get(&key) {
                    if control.remaining == 0 {
                        // Keep the original marker's saved line slot without publishing it.
                        hidden.insert(id.clone());
                    } else {
                        block.push(forge_diff_view::projection::gap_block(
                            id,
                            control.clone(),
                            forge_diff_view::projection::number_width(&hunk.group),
                        )?);
                        continue;
                    }
                }
                let Some(coordinate) = row.new_coordinate().or_else(|| row.old_coordinate()) else {
                    block.push(presenter.rows(
                        id,
                        std::slice::from_ref(row),
                        &hunk.group,
                        None,
                        None,
                    )?);
                    continue;
                };
                let (side, source_path) = match coordinate.side {
                    forge_syntax::source::SourceSide::Old => (
                        "baseline",
                        file.old_path
                            .as_ref()
                            .context("baseline source path is missing")?,
                    ),
                    forge_syntax::source::SourceSide::New => ("proposed", path),
                };
                let line = coordinate.line;
                let walkthrough_target = coordinate.side == walkthrough_side;
                let walkthrough_reveal = walkthrough_target && walkthrough_visible.contains(&line);
                if inspection
                    && walkthrough_target
                    && let Some(steps) = locations.steps.remove(&line)
                {
                    walkthrough
                        .after
                        .entry(id.clone())
                        .or_default()
                        .extend(steps);
                    walkthrough_targets.push(block.len());
                }
                let source = &presentation[&(source_path.clone(), side.into())];
                let syntax_row = source
                    .plain_row
                    .get(line)
                    .copied()
                    .filter(|original| source.declaration_row.get(original) == Some(&line));
                let origin = comparison.origin((coordinate.side, line));
                let (authored, authored_path, authored_side) = match origin.row.0 {
                    SourceSide::Old => (comparison.authored.before.as_deref(), file.old_path.as_ref(), "baseline"),
                    SourceSide::New => (comparison.authored.after.as_deref(), file.new_path.as_ref(), "proposed"),
                };
                let authored = authored.context("missing authored presentation")?;
                let authored_path = authored_path.context("missing authored path")?;
                let behavior = authored.behavior_row.get(&origin.row.1);
                if let Some((files, _)) = loaded
                    && (behavior.is_some() || !row.text.trim().is_empty())
                {
                    let address = source_address(authored, origin.row.0, authored_path, origin.row.1)
                        .and_then(|key| files.saved.get(&key).copied());
                    if let Some(address) = address && (syntax_row.is_some() || behavior.is_some()) {
                        saved_line.insert(id.clone(), address);
                    }
                    if syntax_row.is_some() && row.kind() == RowKind::Context
                        && let Some(old) = row.old_coordinate()
                        && let Some(old_path) = &file.old_path
                        && let Some(before) = &comparison.authored.before
                    {
                        let original = comparison.origin((SourceSide::Old, old.line));
                        if let Some(position) = before.declaration.source[original.row.1] {
                            let text = inspection_row(row, source, line);
                            let anchor = declaration_anchor(block.len() as u32 + 1, old_path, "baseline", position, &text.text);
                            if let Some(&saved) = files.saved.get(&anchor.json_path)
                                && Some(saved) != address
                            {
                                let prior = BlockId(format!("{}:baseline", id.0));
                                saved_line.insert(prior.clone(), saved);
                                let mut placeholder = presenter.row(prior, &text, &hunk.group, RowChange::Context)?;
                                conceal_line(&mut placeholder.metadata);
                                block.push(placeholder);
                                navigation.anchor.push(anchor);
                            }
                        }
                    }
                }
                if inspection && syntax_row.is_some() {
                    declaration_rows.push(block.len());
                }
                let change_line = source.behavior_row.get(&line)
                    .filter(|_| inspection)
                    .and_then(|behavior| behavior.change_line(&row.text))
                    .map(classify_algorithm_diff_line);
                let prefix_width = change_line.map_or(origin.prefix, |line| line.prefix_width);
                let mut display = if inspection {
                    inspection_row(row, source, line)
                } else {
                    std::borrow::Cow::Borrowed(row)
                };
                if let Some(behavior) = behavior.filter(|_| change_line.is_some() && prefix_width > 0) {
                    display.to_mut().comparison = Default::default();
                    let (prefix, rest) = display.text.split_at(behavior.column);
                    display.to_mut().text = [prefix, &rest[prefix_width..]].concat().into();
                }
                let baseline = signature_replacements.get(&(coordinate.side, line));
                let change = if let Some(old) = baseline.filter(|_| side == "proposed") {
                    let old_path = file
                        .old_path
                        .as_ref()
                        .context("signature pair lacks baseline path")?;
                    let old_source = &presentation[&(old_path.clone(), "baseline".into())];
                    let old_line = old
                        .old_coordinate()
                        .context("signature pair lacks baseline row")?
                        .line;
                    let old = inspection_row(old, old_source, old_line);
                    let change = if old.text == display.text {
                        RowChange::Context
                    } else {
                        RowChange::Modified
                    };
                    display = std::borrow::Cow::Owned(
                        paired_signature_row(&old, display)
                            .context("signature pair lacks coordinates")?,
                    );
                    Some(change)
                } else if inspection && behavior.is_some_and(|body| body.category == "Change")
                    && change_line.is_none()
                {
                    // Keep both sides of a replacement visible with the engine's token spans.
                    Some(RowChange::from(row.kind()))
                } else if let Some(change_line) = change_line {
                    Some(match (row.kind(), change_line.kind) {
                        (RowKind::Removed, _) | (_, AlgorithmDiffLineKind::Removed) => {
                            RowChange::Removed
                        }
                        (_, AlgorithmDiffLineKind::Added) => RowChange::Added,
                        (RowKind::Added, AlgorithmDiffLineKind::Invalid) => RowChange::Modified,
                        (
                            _,
                            AlgorithmDiffLineKind::Context
                            | AlgorithmDiffLineKind::Separator
                            | AlgorithmDiffLineKind::Comment
                            | AlgorithmDiffLineKind::Blank
                            | AlgorithmDiffLineKind::Invalid,
                        ) => RowChange::Context,
                    })
                } else {
                    None
                };
                if let Some(replacement) = visibility
                    .get(&(source_path.clone(), side.into()))
                    .filter(|_| !walkthrough_reveal)
                    .and_then(|visibility| visibility.replacement.get(&line))
                    .filter(|replacement| **replacement != display.text.as_str())
                {
                    apply_visibility_replacement(display.to_mut(), replacement);
                }
                let mut projected = if let Some(change) = change {
                    presenter.row(id, &display, &hunk.group, change)?
                } else {
                    presenter.rows(id, std::slice::from_ref(&display), &hunk.group, None, None)?
                };
                let metadata = &mut projected.metadata;
                // Preserve saved comment positions on rows omitted from the inspection view.
                let scaffold = inspection
                    && syntax_row.is_none()
                    && behavior.is_none_or(|behavior| behavior.offset == 0);
                if scaffold
                    || (row.kind() == RowKind::Removed
                        && baseline
                            .and_then(|row| row.new_coordinate())
                            .is_some_and(|proposed| {
                                visibility
                                    .get(&(path.clone(), "proposed".into()))
                                    .is_some_and(|visible| visible.rows[proposed.line])
                            }))
                {
                    conceal_line(metadata);
                }
                let row_text = display.text.as_str();
                metadata.change_scope = scope(diff.changes.row(row));
                metadata.source_anchor = Some(forge_buffer::block::SourceAnchor {
                    owner: if matches!(status, FileChange::Renamed) {
                        format!("{identity} -> {path}")
                    } else {
                        path.clone()
                    },
                    before: display
                        .old_coordinate()
                        .map(|source| source.line..source.line + 1),
                    after: display
                        .new_coordinate()
                        .map(|source| source.line..source.line + 1),
                });
                if let Some(source_row) = syntax_row
                    && let Some(handle) = syntax.get(&(source_path.clone(), side.into()))
                {
                    forge_diff_view::projection::append_syntax_row(
                        metadata,
                        &handle.declaration,
                        source_row,
                        0,
                        row_text,
                    )?;
                }
                if let Some(behavior) = behavior.filter(|behavior| behavior.offset > 0)
                    && let Some(handle) = syntax
                        .get(&(authored_path.clone(), authored_side.into()))
                        .and_then(|syntax| syntax.algorithm.as_ref())
                {
                    let algorithm_start = metadata.visible_decoration.len();
                    forge_diff_view::projection::append_syntax_fragment(
                        metadata,
                        handle,
                        forge_syntax::syntax::SyntaxPoint {
                            row: origin.row.1,
                            // Syntax uses a space-masked prefix in the authored byte positions.
                            column: prefix_width,
                        },
                        0,
                        row_text,
                    )?;
                    // Abstract operations and repository calls share identifier coloring.
                    let mut index = 0;
                    metadata.visible_decoration.retain(|decoration| {
                        index += 1;
                        index <= algorithm_start
                            || decoration.capture != "@function.call.algorithm"
                                && (behavior.category != "Change"
                                    || decoration.capture != "@error.algorithm")
                    });
                }
                if let Some(behavior) = behavior
                    && behavior.category == "Change"
                    && let Some(elision) = row_text.get(behavior.column..).map(str::trim_start)
                    && elision.starts_with("...")
                {
                    metadata.visible_decoration.push(Decoration {
                        range: TextRange {
                            start: TextPosition {
                                row: 0,
                                column: row_text.len() - elision.len(),
                            },
                            end: TextPosition {
                                row: 0,
                                column: row_text.len(),
                            },
                        },
                        capture: "ForgeMuted".into(),
                        priority: 100,
                    });
                }
                if inspection
                    && !walkthrough_reveal
                    && !visibility
                        .get(&(source_path.clone(), side.into()))
                        .and_then(|visibility| visibility.rows.get(line))
                        .copied()
                        .unwrap_or(false)
                {
                    hidden.insert(BlockId(format!("{hunk_id}:row:{row_index}")));
                }
                if row.kind() == RowKind::Context
                    && let Some(old_line) = row.old_coordinate().map(|coordinate| coordinate.line)
                {
                    display_row.insert(
                        (
                            file.old_path
                                .as_ref()
                                .context("context row has no baseline file")?
                                .clone(),
                            "baseline".into(),
                            old_line,
                        ),
                        block.len(),
                    );
                }
                display_row.insert((source_path.clone(), side.into(), line), block.len());
                block.push(projected);
                if (!inspection || syntax_row.is_some()) && row.kind() == RowKind::Context
                    && row
                        .old_coordinate()
                        .map(|coordinate| coordinate.line)
                        .is_some()
                {
                    let baseline_path = file
                        .old_path
                        .as_ref()
                        .context("context row has no baseline file")?;
                    if let Some(position) = presentation
                        .get(&(baseline_path.clone(), "baseline".into()))
                        .and_then(|file| {
                            row.old_coordinate()
                                .map(|coordinate| coordinate.line)
                                .and_then(|line| file.declaration.source.get(line))
                        })
                        .copied()
                        .flatten()
                    {
                        navigation.anchor.push(declaration_anchor(
                            block.len() as u32,
                            baseline_path,
                            "baseline",
                            position,
                            row_text,
                        ));
                    }
                }
                let position = presentation
                    .get(&(source_path.clone(), side.into()))
                    .and_then(|file| file.declaration.source.get(line))
                    .copied()
                    .flatten();
                if let Some(position) = position && (!inspection || syntax_row.is_some()) {
                    navigation.anchor.push(declaration_anchor(
                        block.len() as u32,
                        source_path,
                        side,
                        position,
                        row_text,
                    ));
                }
                if let Some(behavior) = behavior {
                    let side = authored_side;
                    let source_path = authored_path;
                    let (owner, offset, category) =
                        (&behavior.owner, behavior.offset, behavior.category);
                    navigation.anchor.push(PlanNavigationAnchor {
                        columns: None,
                        line: block.len() as u32,
                        target: PlanReviewTarget::Behavior {
                            path: source_path.clone(),
                            side: side.into(),
                            owner: owner.clone(),
                            offset,
                        },
                        json_path: format!(
                            "/design/{side}_calls/{}/{}/behavior/{offset}",
                            pointer(source_path),
                            pointer(owner)
                        ),
                        path: Some(source_path.clone()),
                        label: format!("{source_path}: {owner}: {category}"),
                    });
                }
            }
            fold(&mut block, hunk_start, &hunk_id, FoldPolicy::default())?;
            if file.hunk[hunk_index].contextual {
                contextual_block.extend(block[hunk_start..].iter().map(|row| row.id.clone()));
            }
        }
        if inspection {
            crate::error::ensure!(
                locations.steps.is_empty(),
                "walkthrough declaration rows are unavailable in {path}"
            );
            declaration_folds(
                &mut block,
                [file.old_path.as_ref(), file.new_path.as_ref()],
                &presentation,
                &display_row,
                &walkthrough_targets,
            )?;
            behavior_folds(
                &mut block,
                [file.old_path.as_ref(), file.new_path.as_ref()],
                &presentation,
                &display_row,
                &declaration_rows,
            )?;
            let side = match walkthrough_side {
                SourceSide::Old => "baseline",
                SourceSide::New => "proposed",
            };
            let block_for = |row| -> Result<BlockId> {
                let index = display_row
                    .get(&(path.clone(), side.into(), row))
                    .context("walkthrough documentation has no displayed declaration")?;
                Ok(block[*index].id.clone())
            };
            for (doc, signature) in locations.documentation {
                walkthrough
                    .documentation
                    .entry(block_for(signature)?)
                    .or_default()
                    .push(block_for(doc)?);
            }
        }
        fold(&mut block, start, &id, FILE_FOLD)?;
        if hide_file {
            hidden.extend(block[start..].iter().map(|row| row.id.clone()));
        }
        if let Some((_, heading)) = loaded && block.len() > start + 1 {
            contextual_block.extend(block[start + 1..].iter().map(|row| row.id.clone()));
            skipped.insert(block.last().unwrap().id.clone(), i64::from(heading.rows) - 1);
        }
        if contextual_path.contains(path) {
            contextual_block.extend(block[start..].iter().map(|row| row.id.clone()));
        }
    }
    if body.is_some() {
        navigation.anchor.sort_by_key(|anchor| anchor.line);
        return Ok(DesignReviewRows {
            block,
            navigation,
            hidden,
            contextual: contextual_block,
            skipped,
            saved_line,
            walkthrough,
        });
    }
    if block.is_empty() {
        block.push(forge_diff_view::projection::header(
            BlockId("plan:design:empty".into()),
            vec![TextChunk {
                text: if report {
                    "No plan deviations.".into()
                } else {
                    "No declaration changes. Implementation bodies are outside this design view."
                        .into()
                },
                capture: "ForgeMuted".into(),
            }],
            0,
        )?);
        navigation.anchor.push(PlanNavigationAnchor {
            columns: None,
            line: 1,
            target: PlanReviewTarget::Section {
                section: super::PlanSection::Files,
            },
            json_path: "/design".into(),
            path: None,
            label: "No declaration changes".into(),
        });
    }
    let mut overview = Vec::new();
    let mut section_anchor = Vec::new();
    for metadata in design.document.sections() {
        let name = metadata.path;
        let section = metadata.section;
        if matches!(
            section,
            super::PlanSection::Usage
                | super::PlanSection::Requirements
                | super::PlanSection::Decisions
                | super::PlanSection::Flows
        ) && metadata.text.trim().is_empty()
        {
            continue;
        }
        if section == super::PlanSection::Tests {
            let changes_title = if report { "Plan deviations" } else { "Changes" };
            let changes_start = overview.len();
            overview.push(section_header(
                BlockId("plan:section:changes".into()),
                changes_title,
            )?);
            overview.push(BufferBlock {
                id: BlockId("plan:section:changes:spacing".into()),
                text: BufferText::from_rows([""])?,
                metadata: BlockMetadata::default(),
            });
            let offset = overview.len() as u32;
            for anchor in &mut navigation.anchor {
                anchor.line += offset;
            }
            section_anchor.push(PlanNavigationAnchor {
                columns: None,
                line: changes_start as u32 + 1,
                target: PlanReviewTarget::Section {
                    section: super::PlanSection::Files,
                },
                json_path: "/design".into(),
                path: None,
                label: changes_title.into(),
            });
            overview.append(&mut block);
            fold(
                &mut overview,
                changes_start,
                "plan:section:changes",
                FoldPolicy::default(),
            )?;
            overview.push(BufferBlock {
                id: BlockId("plan:section:changes:separator".into()),
                text: BufferText::from_rows([""])?,
                metadata: BlockMetadata::default(),
            });
            if report {
                continue;
            }
            let offset = overview.len() as u32;
            let (mut tests, mut anchors) =
                test_inventory(design, inspection, files, &mut skipped, None)?;
            if inspection && !filter.show_tests {
                hidden.extend(tests.iter().map(|row| row.id.clone()));
                hidden.insert(BlockId("plan:section:tests:separator".into()));
            }
            for anchor in &mut anchors {
                anchor.line += offset;
            }
            overview.append(&mut tests);
            section_anchor.append(&mut anchors);
            overview.push(BufferBlock {
                id: BlockId("plan:section:tests:separator".into()),
                text: BufferText::from_rows([""])?,
                metadata: BlockMetadata::default(),
            });
            append_checks(&mut overview, &mut section_anchor, design)?;
            continue;
        }
        let start = overview.len();
        let fold_id = format!("plan:section:{name}");
        let authored_overview = section == super::PlanSection::Overview;
        if !authored_overview {
            overview.push(section_header(BlockId(fold_id.clone()), metadata.title)?);
            overview.push(BufferBlock {
                id: BlockId(format!("{fold_id}:spacing")),
                text: BufferText::from_rows([""])?,
                metadata: BlockMetadata::default(),
            });
        }
        let text = if !authored_overview && metadata.text.trim().is_empty() {
            "None specified."
        } else {
            metadata.text.as_str()
        };
        let mut flow_headings = (section == super::PlanSection::Flows)
            .then(|| super::design_flows::heading_rows(text))
            .into_iter()
            .flatten()
            .peekable();
        let mut flow_start: Option<usize> = None;
        let mut trailing_blanks = 0;
        for (index, line) in text.lines().enumerate() {
            if flow_headings.next_if_eq(&index).is_some() {
                if let Some(start) = flow_start {
                    // Keep the separator outside the fold so it is visible in either state.
                    let id = overview[start].id.clone();
                    let end = overview.len() - trailing_blanks;
                    fold(&mut overview[..end], start, &id.0, FLOW_FOLD)?;
                    if trailing_blanks == 0 {
                        overview.push(BufferBlock {
                            id: BlockId(format!("plan:metadata:{name}:separator:{index}")),
                            text: BufferText::from_rows([""])?,
                            metadata: BlockMetadata::default(),
                        });
                    }
                }
                flow_start = Some(overview.len());
            }
            overview.push(BufferBlock {
                id: BlockId(format!("plan:metadata:{name}:{index}")),
                text: BufferText::from_rows([line])?,
                metadata: BlockMetadata {
                    markdown: true,
                    ..BlockMetadata::default()
                },
            });
            trailing_blanks = if line.trim().is_empty() {
                trailing_blanks + 1
            } else {
                0
            };
        }
        if let Some(start) = flow_start {
            let id = overview[start].id.clone();
            fold(&mut overview, start, &id.0, FLOW_FOLD)?;
        }
        if !authored_overview {
            fold(&mut overview, start, &fold_id, FoldPolicy::default())?;
        }
        for line in start as u32 + 1..=overview.len() as u32 {
            section_anchor.push(PlanNavigationAnchor {
                columns: None,
                line,
                target: PlanReviewTarget::Section { section },
                json_path: format!("/design/document/{name}"),
                path: None,
                label: metadata.title.into(),
            });
        }
        overview.push(BufferBlock {
            id: BlockId(format!("plan:section:{name}:separator")),
            text: BufferText::from_rows([""])?,
            metadata: BlockMetadata::default(),
        });
    }
    navigation.anchor.extend(section_anchor);
    block = overview;
    navigation.anchor.sort_by_key(|anchor| anchor.line);
    Ok(DesignReviewRows {
        block,
        navigation,
        hidden,
        contextual: contextual_block,
        skipped,
        saved_line,
        walkthrough,
    })
}

fn conceal_line(metadata: &mut BlockMetadata) {
    metadata.conceal.push(forge_buffer::block::Conceal {
        range: TextRange {
            start: TextPosition { row: 0, column: 0 },
            end: TextPosition { row: 1, column: 0 },
        },
        replacement: String::new(),
        line: true,
        priority: 100,
    });
}

/// Restore the original signature while retaining engine emphasis for body rows.
fn inspection_row<'row>(
    row: &'row DisplayRow,
    source: &super::calls::CallPresentation,
    line: usize,
) -> std::borrow::Cow<'row, DisplayRow> {
    let body = source.body.get(&line);
    if body.is_none() {
        return std::borrow::Cow::Borrowed(row);
    }
    std::borrow::Cow::Owned(DisplayRow {
        group_index: row.group_index,
        text: body.map_or_else(|| row.text.clone(), |body| body.declaration.as_str().into()),
        source: row.source,
        raw_id: row.raw_id,
        comparison: Default::default(),
    })
}

fn apply_visibility_replacement(display: &mut DisplayRow, replacement: &str) {
    // Collapsed declarations keep the opening text and move the closing brace.
    // Only an identical source prefix keeps its original byte coordinates.
    let prefix = display.text.trim_end();
    let retained = if replacement.starts_with(prefix) {
        prefix.len()
    } else {
        0
    };
    display.comparison.spans.retain_mut(|span| {
        span.end = span.end.min(retained);
        span.start < span.end
    });
    if retained == 0 {
        display.comparison.inline = None;
    } else if let Some(inline) = &mut display.comparison.inline {
        inline.retain(|removed| removed.column <= retained);
    }
    display.text = replacement.into();
}

/// Paint the proposed signature with both gutters and its own changed byte ranges.
fn paired_signature_row(
    baseline: &DisplayRow,
    proposed: std::borrow::Cow<'_, DisplayRow>,
) -> Option<DisplayRow> {
    let old_line = baseline.old_coordinate()?.line;
    let new_line = proposed.new_coordinate()?.line;
    let (emphasis, emphasis_fallback) =
        match forge_diff::engine::DiffEngine::paired_emphasis(&baseline.text, &proposed.text) {
            Ok(spans) => (spans, None),
            Err(reason) => (Vec::new(), Some(reason)),
        };
    let group_index = proposed.group_index;
    let raw_id = proposed.raw_id;
    let text = match proposed {
        std::borrow::Cow::Borrowed(row) => row.text.clone(),
        std::borrow::Cow::Owned(row) => row.text,
    };
    Some(DisplayRow {
        group_index,
        text,
        source: DisplaySource::Diff(RowCoordinates::Context { old_line, new_line }),
        raw_id,
        comparison: forge_diff::LineComparison {
            whole_line_change: false,
            structural: None,
            inline: None,
            spans: emphasis,
            fallback: emphasis_fallback,
            counterpart: Some(old_line),
        },
    })
}

/// Append Harness's automated-check summary after the test inventory.
fn append_checks(
    overview: &mut Vec<BufferBlock>,
    section_anchor: &mut Vec<PlanNavigationAnchor>,
    design: &super::DeclarationDesign,
) -> Result<()> {
    let start = overview.len();
    overview.push(section_header(
        BlockId("plan:section:checks".into()),
        "Checks",
    )?);
    overview.push(BufferBlock {
        id: BlockId("plan:section:checks:spacing".into()),
        text: BufferText::from_rows([""])?,
        metadata: BlockMetadata::default(),
    });
    let lines = saved_checks(Some(design))?;
    let check_ids = design
        .check_preview
        .iter()
        .filter(|preview| preview.selected || preview.pending)
        .map(|preview| &preview.id)
        .collect::<Vec<_>>();
    for (index, row) in lines.into_iter().enumerate() {
        overview.push(row);
        if design.check_preview_current()?
            && let Some(id) = index.checked_sub(2).and_then(|index| check_ids.get(index))
        {
            section_anchor.push(PlanNavigationAnchor {
                columns: None,
                line: overview.len() as u32,
                target: PlanReviewTarget::Check { id: (*id).clone() },
                json_path: "/design/document/checks".into(),
                path: None,
                label: format!("Check: {id}"),
            });
        }
    }
    fold(
        overview,
        start,
        "plan:section:checks",
        FoldPolicy::default(),
    )?;
    overview.push(BufferBlock {
        id: BlockId("plan:section:checks:separator".into()),
        text: BufferText::from_rows([""])?,
        metadata: BlockMetadata::default(),
    });
    Ok(())
}

fn review_checks(
    design: Option<&super::DeclarationDesign>,
    width: &WidthProfile,
) -> Result<Vec<BufferBlock>> {
    let snapshot = design.and_then(|design| design.check_configuration.as_ref());
    let mut table = vec![CheckSummaryRow {
        stage: "Stage",
        name: "Name",
        selection: "Select".into(),
        files: &[],
    }];
    if let Some(design) = design
        && design.check_preview_current()?
    {
        let explicit = snapshot.is_some_and(|snapshot| snapshot.explicit.is_some());
        for (index, preview) in design.check_preview.iter().enumerate() {
            if !preview.selected && !preview.pending {
                continue;
            }
            let (selection, files) = if explicit {
                let invocation = design
                    .document
                    .check_invocations
                    .get(index)
                    .filter(|invocation| invocation.check == preview.id)
                    .context("planned check preview has no matching invocation")?;
                match &invocation.select {
                    Selector::All => ("All".into(), &[][..]),
                    Selector::File(files) => (FILE_LABEL.into(), files.values()),
                    Selector::Package { package } => (format!("Package · {package}"), &[][..]),
                    Selector::Filter(filters) => {
                        (format!("Filter · {}", filters.values().join(", ")), &[][..])
                    }
                    Selector::Case(CaseAddress::Ids { ids }) => {
                        (format!("Case · {}", ids.join(", ")), &[][..])
                    }
                    Selector::Case(CaseAddress::InFile { path, name }) => {
                        (format!("Case · {name}"), std::slice::from_ref(path))
                    }
                }
            } else {
                (scope_label(preview.scope).into(), &[][..])
            };
            let name = snapshot
                .filter(|_| !explicit)
                .and_then(|snapshot| {
                    snapshot
                        .config
                        .definitions
                        .iter()
                        .find(|check| check.id == preview.id)
                })
                .map_or(preview.id.as_str(), |check| check.name.as_str());
            table.push(CheckSummaryRow {
                stage: stage_label(preview.category),
                name,
                selection,
                files,
            });
        }
    } else if let Some(snapshot) =
        snapshot.filter(|snapshot| !snapshot.config.definitions.is_empty())
    {
        for index in snapshot.config.order()? {
            let check = &snapshot.config.definitions[index];
            table.push(CheckSummaryRow {
                stage: stage_label(check.category),
                name: &check.name,
                selection: scope_label(check.scope).into(),
                files: &[],
            });
        }
    } else {
        return saved_configured_checks(snapshot);
    }
    render_check_summary(&table, width)
}

fn stage_label(category: forge_checks::CheckCategory) -> &'static str {
    use forge_checks::CheckCategory::*;
    match category {
        Format => "Format",
        Lint => "Lint",
        TypeCheck => "Typecheck",
        Test => "Test",
        Build => "Build",
        Custom => "Custom",
    }
}

fn scope_label(scope: CheckScope) -> &'static str {
    match scope {
        CheckScope::All => "All",
        CheckScope::Paths => "Changed paths",
        CheckScope::Tests => "Affected tests",
    }
}

struct CheckSummaryRow<'a> {
    stage: &'static str,
    name: &'a str,
    selection: String,
    files: &'a [String],
}

impl CheckSummaryRow<'_> {
    fn cells(&self) -> impl Iterator<Item = (usize, &str)> {
        [self.stage, self.name, &self.selection]
            .into_iter()
            .enumerate()
    }
}

fn render_check_summary(
    table: &[CheckSummaryRow<'_>],
    width: &WidthProfile,
) -> Result<Vec<BufferBlock>> {
    let layout = LayoutWidth::from(width);
    let separator = " │ ";
    let separators = 2 * layout.cells(separator, 0)?;
    let mut widths = [0; 3];
    for row in table {
        for (column, text) in row.cells() {
            widths[column] = widths[column].max(layout.cells(&path_text(text), 0)?);
        }
        for path in row.files {
            widths[2] = widths[2].max(file_bullet_width(layout, path)?);
        }
    }
    let min_name = layout.cells("Name", 0)?;
    let min_select = layout.cells("Select", 0)?;
    let available = width
        .columns
        .saturating_sub(widths[0] + separators)
        .max(min_name + min_select);
    let name_budget = (available / 2)
        .max(available.saturating_sub(widths[2]))
        .clamp(min_name, available - min_select);
    widths[1] = widths[1].min(name_budget);
    widths[2] = widths[2].min(available - widths[1]);
    let profile = widths.map(|columns| WidthProfile {
        columns,
        ..width.clone()
    });

    let mut blocks = Vec::new();
    for (index, row) in table.iter().enumerate() {
        let mut cells = Vec::new();
        for (column, text) in row.cells() {
            let cell_layout = LayoutWidth::from(&profile[column]);
            let mut rows = cell_layout.wrap_plain(&path_text(text), 0)?;
            if column == 2 {
                for path in row.files {
                    rows.push(file_bullet(cell_layout, path)?);
                }
            }
            cells.push(rows);
        }
        let height = cells.iter().map(Vec::len).max().unwrap_or_default();
        let mut lines = Vec::new();
        let mut metadata = BlockMetadata::default();
        for line_index in 0..height {
            let mut line = String::new();
            for (column, rows) in cells.iter().enumerate() {
                if column != 0 {
                    line.push_str(separator);
                }
                let text = rows.get(line_index).map(String::as_str).unwrap_or_default();
                let emphasis = if index == 0 || column == 1 {
                    text
                } else if column == 2 && line_index >= rows.len() - row.files.len() {
                    text.rsplit('/')
                        .next()
                        .unwrap_or(text)
                        .trim_start_matches("  • ")
                } else {
                    ""
                };
                if !emphasis.trim().is_empty() {
                    let start = line.len() + text.len() - emphasis.len();
                    metadata.decoration.push(Decoration {
                        range: TextRange {
                            start: TextPosition {
                                row: line_index,
                                column: start,
                            },
                            end: TextPosition {
                                row: line_index,
                                column: start + emphasis.trim_end().len(),
                            },
                        },
                        capture: "ForgeStatusHeader".into(),
                        priority: 100,
                    });
                }
                line.push_str(text);
                line.push_str(&" ".repeat(widths[column].saturating_sub(layout.cells(text, 0)?)));
            }
            lines.push(line.trim_end().to_owned());
        }
        blocks.push(BufferBlock {
            id: BlockId(format!("plan:configured-checks:{}", blocks.len())),
            text: BufferText::from_rows(lines)?,
            metadata,
        });
        if index == 0 {
            blocks.push(BufferBlock {
                id: BlockId("plan:configured-checks:1".into()),
                text: BufferText::from_rows([widths.map(|width| "─".repeat(width)).join("─┼─")])?,
                metadata: BlockMetadata::default(),
            });
        }
    }
    Ok(blocks)
}

/// Keep saved plan text and line indexes reproducible across editor presentation changes.
fn saved_checks(design: Option<&super::DeclarationDesign>) -> Result<Vec<BufferBlock>> {
    if let Some(design) = design
        && design.check_preview_current()?
    {
        let mut table = vec![["Stage", "Command", "Scope", "Why", "Status"].map(str::to_owned)];
        for preview in design
            .check_preview
            .iter()
            .filter(|preview| preview.selected || preview.pending)
        {
            table.push([
                format!("{:?}", preview.category),
                preview.command.clone(),
                format!("{:?}", preview.scope),
                preview.reason.clone(),
                (if preview.pending {
                    "Pending validation"
                } else if preview.selected {
                    "Will run"
                } else {
                    "Not selected"
                })
                .into(),
            ]);
        }
        return render_saved_check_table(table);
    }
    saved_configured_checks(design.and_then(|design| design.check_configuration.as_ref()))
}

fn saved_configured_checks(
    snapshot: Option<&forge_checks::ConfigSnapshot>,
) -> Result<Vec<BufferBlock>> {
    use forge_checks::CheckTrigger;

    let message = match snapshot {
        None => Some("Unconfigured · enable /checks edit on and request configuration in chat."),
        Some(snapshot) if snapshot.config.definitions.is_empty() => {
            Some("No automated checks configured.")
        }
        _ => None,
    };
    if let Some(message) = message {
        return Ok(vec![BufferBlock {
            id: BlockId("plan:configured-checks:0".into()),
            text: BufferText::from_rows([message])?,
            metadata: BlockMetadata::default(),
        }]);
    }
    let snapshot = snapshot.context("configured checks have no snapshot")?;
    let mut commands = HashMap::new();
    for check in &snapshot.config.definitions {
        commands.insert(check.id.as_str(), check.runner.display());
    }
    let mut table = vec![["Stage", "Command", "Scope", "Triggers", "Requires"].map(str::to_owned)];
    for index in snapshot.config.order()? {
        let check = &snapshot.config.definitions[index];
        let trigger = if !check.auto {
            "Explicit runs only".into()
        } else {
            match &check.trigger {
                CheckTrigger::Paths { include, .. }
                | CheckTrigger::FilesChanged { include, .. } => include.join(", "),
                _ => check.trigger.description(),
            }
        };
        let requires = check
            .depends_on
            .iter()
            .map(|dependency| {
                commands
                    .get(dependency.as_str())
                    .map(String::as_str)
                    .context("check prerequisite has no command")
            })
            .collect::<Result<Vec<_>>>()?;
        table.push([
            format!(
                "{:?}{}",
                check.category,
                if check.enabled { "" } else { " (disabled)" }
            ),
            commands[check.id.as_str()].to_owned(),
            scope_label(check.scope).to_owned(),
            trigger,
            if requires.is_empty() {
                "—".into()
            } else {
                requires.join(", ")
            },
        ]);
    }
    render_saved_check_table(table)
}

fn render_saved_check_table(table: Vec<[String; 5]>) -> Result<Vec<BufferBlock>> {
    let profile = WidthProfile::default();
    let mut widths = [0; 5];
    for row in &table {
        for (column, cell) in row.iter().enumerate() {
            for line in cell.split('\n') {
                widths[column] = widths[column].max(profile.cells(line, 0)?);
            }
        }
    }
    let mut lines = Vec::new();
    for (index, row) in table.iter().enumerate() {
        let wrapped = row
            .iter()
            .enumerate()
            .map(|(column, cell)| {
                let mut cell_profile = profile.clone();
                cell_profile.columns = widths[column];
                cell_profile.wrap_plain(cell, 0)
            })
            .collect::<Result<Vec<_>, _>>()?;
        let height = wrapped.iter().map(Vec::len).max().unwrap_or(1);
        let mut rendered = Vec::new();
        for row_index in 0..height {
            let mut line = String::new();
            for (column, rows) in wrapped.iter().enumerate() {
                if column > 0 {
                    line.push_str(" │ ");
                }
                let cell = rows.get(row_index).map(String::as_str).unwrap_or_default();
                line.push_str(cell);
                line.push_str(&" ".repeat(widths[column].saturating_sub(profile.cells(cell, 0)?)));
            }
            rendered.push(line.trim_end().to_owned());
        }
        lines.push(BufferBlock {
            id: BlockId(format!("plan:configured-checks:{}", lines.len())),
            text: BufferText::from_rows(rendered)?,
            metadata: BlockMetadata::default(),
        });
        if index == 0 {
            lines.push(BufferBlock {
                id: BlockId(format!("plan:configured-checks:{}", lines.len())),
                text: BufferText::from_rows([widths
                    .iter()
                    .map(|width| "─".repeat(*width))
                    .collect::<Vec<_>>()
                    .join("─┼─")])?,
                metadata: BlockMetadata::default(),
            });
        }
    }
    Ok(lines)
}

fn section_header(id: BlockId, title: &str) -> Result<BufferBlock> {
    Ok(forge_diff_view::projection::header(
        id,
        vec![TextChunk {
            text: format!(" {title} "),
            capture: "ForgeMarkdownH1".into(),
        }],
        0,
    )?)
}

/// Classify a planned test file for its review heading.
///
/// A file with no baseline is new even when the plan describes its tests without proposing
/// its source, because nothing exists for the plan to modify.
fn test_file_change(
    has_baseline: bool,
    has_proposal: bool,
    cases: &[super::test_selection::PlanTestCase],
) -> FileChange {
    if !has_baseline {
        FileChange::Added
    } else if !has_proposal {
        FileChange::Deleted
    } else if cases
        .iter()
        .all(|case| case.change == super::PlanTestChange::Reused)
    {
        FileChange::Unchanged
    } else {
        FileChange::Modified
    }
}

pub(super) fn test_inventory(
    design: &super::DeclarationDesign,
    inspection: bool,
    files_loaded: Option<&super::review_files::ReviewFiles>,
    skipped: &mut HashMap<BlockId, i64>,
    only_file: Option<&str>,
) -> Result<(Vec<BufferBlock>, Vec<PlanNavigationAnchor>)> {
    let files = &design.document.tests;
    let parsed = design.parsed()?;
    let presenter = forge_diff_view::presentation::DiffPresenter::new(Default::default());
    let (mut block, mut anchors) = match only_file {
        Some(_) => (Vec::new(), Vec::new()),
        None => test_section_heading(design, inspection)?,
    };
    for (file_index, file) in files.iter().enumerate() {
        if only_file.is_some_and(|path| path != file.file) {
            continue;
        }
        let start = block.len();
        let id = format!("plan:tests:file:{}", super::digest(file.file.as_bytes()));
        let change = test_file_change(
            design.baseline.contains_key(&file.file),
            parsed.proposed.contains_key(&file.file),
            &file.cases,
        );
        let counts = file.cases.iter().fold((0, 0), |(added, removed), case| {
            (
                added + u64::from(case.change == super::PlanTestChange::New),
                removed + u64::from(case.change == super::PlanTestChange::Removed),
            )
        });
        block.push(presenter.file(BlockId(id.clone()), change, &file.file, Some(counts))?);
        anchors.push(PlanNavigationAnchor {
            columns: None,
            line: block.len() as u32,
            target: PlanReviewTarget::Section {
                section: super::PlanSection::Tests,
            },
            json_path: format!("/design/document/tests/{file_index}"),
            path: Some(file.file.clone()),
            label: file.file.clone(),
        });
        if file.cases.is_empty() {
            continue;
        }
        if only_file.is_none()
            && files_loaded.is_some_and(|inventory| !inventory.loaded.contains(&id))
        {
            let rows: usize = file
                .cases
                .iter()
                .map(|case| 1 + case.description.lines().count())
                .sum();
            let deferred = BlockId(format!("{id}:hunk:deferred"));
            skipped.insert(deferred.clone(), rows as i64 - 1);
            block.push(BufferBlock {
                id: deferred,
                text: BufferText::from_rows([""])?,
                metadata: Default::default(),
            });
            fold(&mut block, start, &id, FILE_FOLD)?;
            continue;
        }
        let original_path = design
            .moved
            .iter()
            .find(|(_, destination)| *destination == &file.file)
            .map_or(&file.file, |(original, _)| original);
        let declarations =
            |text: Option<&str>| -> Result<std::sync::Arc<forge_syntax::syntax::Callables>> {
                if forge_syntax::syntax::DeclarationOverview::language(&file.file).is_none() {
                    return Ok(Default::default());
                }
                text.map(|text| super::analysis::callables(&file.file, text))
                    .transpose()
                    .map(Option::unwrap_or_default)
                    .map_err(Into::into)
            };
        let before = declarations(
            design
                .baseline
                .get(original_path)
                .map(|file| file.text.as_str()),
        )?;
        let after = declarations(parsed.proposed.get(&file.file).map(String::as_str))?;
        let line_width = before
            .iter()
            .chain(after.iter())
            .map(|function| function.line)
            .max()
            .unwrap_or(0)
            .to_string()
            .len()
            .max(3);
        for (case_index, case) in file.cases.iter().enumerate() {
            let case_start = block.len();
            let case_id = format!("{id}:{}", super::digest(case.name.as_bytes()));
            let change = match case.change {
                super::PlanTestChange::New => forge_diff_view::presentation::RowChange::Added,
                super::PlanTestChange::Modified => {
                    forge_diff_view::presentation::RowChange::Modified
                }
                super::PlanTestChange::Removed => forge_diff_view::presentation::RowChange::Removed,
                super::PlanTestChange::Reused => forge_diff_view::presentation::RowChange::Context,
            };
            let name = if file.file.ends_with(".rs") {
                case.name.rsplit("::").next().unwrap()
            } else {
                &case.name
            };
            let lines = [
                (case.change != super::PlanTestChange::New)
                    .then(|| super::test_selection::declaration_line(before.ordered(), &case.name))
                    .flatten(),
                (case.change != super::PlanTestChange::Removed)
                    .then(|| super::test_selection::declaration_line(after.ordered(), &case.name))
                    .flatten(),
            ];
            let mut heading =
                presenter.summary(BlockId(case_id.clone()), name, change, lines, line_width)?;
            heading
                .metadata
                .visible_decoration
                .push(forge_buffer::block::Decoration {
                    range: forge_buffer::block::TextRange {
                        start: TextPosition { row: 0, column: 0 },
                        end: TextPosition {
                            row: 0,
                            column: name.len(),
                        },
                    },
                    capture: "@function".into(),
                    priority: 100,
                });
            block.push(heading);
            for (line_index, line) in case.description.lines().enumerate() {
                let mut description = presenter.summary(
                    BlockId(format!("{case_id}:description:{line_index}")),
                    &format!("  {line}"),
                    change,
                    [None, None],
                    line_width,
                )?;
                description
                    .metadata
                    .visible_decoration
                    .push(forge_buffer::block::Decoration {
                        range: forge_buffer::block::TextRange {
                            start: TextPosition { row: 0, column: 0 },
                            end: TextPosition {
                                row: 0,
                                column: description.text.row(0).unwrap().len(),
                            },
                        },
                        capture: "ForgeMuted".into(),
                        priority: 100,
                    });
                block.push(description);
            }
            for line in case_start + 1..=block.len() {
                anchors.push(PlanNavigationAnchor {
                    columns: None,
                    line: line as u32,
                    target: PlanReviewTarget::TestCase {
                        path: file.file.clone(),
                        name: case.name.clone(),
                    },
                    json_path: format!("/design/document/tests/{file_index}/cases/{case_index}"),
                    path: Some(file.file.clone()),
                    label: format!("{}: {}", file.file, case.name),
                });
            }
        }
        fold(&mut block, start, &id, FILE_FOLD)?;
    }
    if only_file.is_none() {
        fold(&mut block, 0, "plan:section:tests", FoldPolicy::default())?;
    }
    Ok((block, anchors))
}

/// Recolor a value or construction reference by the narrative symbol it names, so types and
/// factories keep the coloring their declarations use elsewhere in the review.
fn test_section_heading(
    design: &super::DeclarationDesign,
    inspection: bool,
) -> Result<(Vec<BufferBlock>, Vec<PlanNavigationAnchor>)> {
    let mut heading = vec![
        TextChunk {
            text: " Tests ".into(),
            capture: "ForgeMarkdownH1".into(),
        },
        TextChunk {
            text: "· ".into(),
            capture: "ForgeMuted".into(),
        },
    ];
    heading.extend(super::test_summary::summary(&design.document.tests));
    heading.push(TextChunk {
        text: " ".into(),
        capture: "ForgeText".into(),
    });
    let mut block = vec![forge_diff_view::projection::header(
        BlockId("plan:section:tests".into()),
        heading,
        0,
    )?];
    let mut anchors = vec![PlanNavigationAnchor {
        columns: None,
        line: 1,
        target: PlanReviewTarget::Section {
            section: super::PlanSection::Tests,
        },
        json_path: "/design/document/tests".into(),
        path: None,
        label: "Tests".into(),
    }];
    block.push(BufferBlock {
        id: BlockId("plan:section:tests:spacing".into()),
        text: BufferText::from_rows([""])?,
        metadata: BlockMetadata::default(),
    });
    if let Some(report) = &design.submission_warnings
        && !report.warnings().is_empty()
    {
        let warning_start = block.len();
        let matches = report.matches_plan(design)?;
        block.push(BufferBlock {
            id: BlockId("plan:tests:warnings:status".into()),
            // Decisions compare the canonical Markdown with its saved artifact.
            // The editor can label the observations without changing those bytes.
            text: BufferText::from_rows([match (inspection, matches) {
                (true, true) => "Warnings recorded at plan submission",
                (true, false) => "Warnings from a previous submission",
                (false, true) => "Submission warnings — captured observations; live inputs not revalidated",
                (false, false) => "Stale submission warnings — authored tests or reviewer choices changed; resubmit to replace them",
            }])?,
            metadata: BlockMetadata::default(),
        });
        for (index, warning) in report.warnings().iter().enumerate() {
            let location = if matches {
                format!("docs/tests.md:{}", warning.line)
            } else {
                "previous submission".into()
            };
            block.push(BufferBlock {
                id: BlockId(format!("plan:tests:warnings:{index}")),
                text: BufferText::from_rows([format!(
                    "{location}: warning: {}",
                    warning
                        .message
                        .lines()
                        .collect::<Vec<_>>()
                        .join(" ")
                        .replace('\0', "�")
                )])?,
                metadata: BlockMetadata::default(),
            });
        }
        for line in warning_start + 1..=block.len() {
            anchors.push(PlanNavigationAnchor {
                columns: None,
                line: u32::try_from(line)?,
                target: PlanReviewTarget::Section {
                    section: super::PlanSection::Tests,
                },
                json_path: "/design/submission_warnings".into(),
                path: None,
                label: "Submission warning".into(),
            });
        }
    }
    Ok((block, anchors))
}

fn restyle_narrative_reference(
    metadata: &mut forge_buffer::block::BlockMetadata,
    anchor: &PlanReviewTarget,
    narrative_symbols: &super::review_symbols::NarrativeSymbols,
) {
    if let PlanReviewTarget::Call {
        path,
        side,
        name,
        kind,
        ..
    } = anchor
        && matches!(kind, super::CallKind::Value | super::CallKind::Construct)
        && let Some(reference) = metadata.visible_decoration.last_mut()
    {
        match narrative_symbols.capture(path, side, name) {
            Some("@type") => reference.capture = "ForgeWalkthroughType".into(),
            Some("@function") if *kind == super::CallKind::Construct => {
                reference.capture = if name.contains([':', '.']) {
                    "@function.method.call"
                } else {
                    "@function.call"
                }
                .into();
            }
            _ => (),
        }
    }
}

fn declaration_folds(
    block: &mut [BufferBlock],
    paths: [Option<&String>; 2],
    presentation: &HashMap<(String, String), std::sync::Arc<super::calls::CallPresentation>>,
    display_row: &HashMap<(String, String, usize), usize>,
    walkthrough_targets: &[usize],
) -> Result<()> {
    let mut candidates = Vec::new();
    for (source_path, side) in [(paths[0], "baseline"), (paths[1], "proposed")] {
        let Some(source_path) = source_path else {
            continue;
        };
        let Some(source) = presentation.get(&(source_path.clone(), side.into())) else {
            continue;
        };
        for declaration in source.folds(source_path)? {
            let mapped = |line| {
                source.declaration_row.get(&line).and_then(|row| {
                    display_row
                        .get(&(source_path.clone(), side.into(), *row))
                        .copied()
                })
            };
            let (Some(opening), Some(closing)) =
                (mapped(declaration.start), mapped(declaration.end))
            else {
                continue;
            };
            if opening >= closing || !block[opening].text.wire_rows()[0].trim_end().ends_with('{') {
                continue;
            }
            candidates.push((
                opening,
                closing,
                mapped(declaration.heading)
                    .filter(|heading| *heading <= opening)
                    .unwrap_or(opening),
                declaration.collapsed_suffix.clone(),
                declaration.closed,
            ));
        }
    }
    candidates.sort_by_key(|(opening, closing, _, _, _)| (std::cmp::Reverse(*opening), *closing));
    let mut installed = Vec::new();
    for (opening, closing, heading, suffix, closed) in candidates {
        if installed.iter().any(|&(start, end)| {
            end == closing
                || (opening < start && start <= closing && closing < end)
                || (start < opening && opening <= end && end < closing)
        }) {
            continue;
        }
        let fold_id = FoldId(format!("{}:declaration", block[opening].id.0));
        forge_diff_view::presentation::DiffPresenter::declaration_fold(
            block,
            forge_diff_view::presentation::DeclarationFoldLayout {
                id: fold_id,
                heading,
                opening,
                closing,
                closed,
                summary: suffix,
            },
        )?;
        // Retain annotated declarations in the native fold model so jumps can open ancestors.
        if walkthrough_targets
            .iter()
            .any(|&target| opening <= target && target <= closing)
        {
            block[opening]
                .metadata
                .fold
                .last_mut()
                .unwrap()
                .collapsed_suffix = None;
        }
        installed.push((opening, closing));
    }
    Ok(())
}

/// Attach an open fold to the signature of each rendered behavior body.
fn behavior_folds(
    block: &mut [BufferBlock],
    paths: [Option<&String>; 2],
    presentation: &HashMap<(String, String), std::sync::Arc<super::calls::CallPresentation>>,
    display_row: &HashMap<(String, String, usize), usize>,
    declaration_rows: &[usize],
) -> Result<()> {
    let mut folds = std::collections::BTreeMap::<usize, (usize, usize, FoldId)>::new();
    for (path, side) in [(paths[1], "proposed"), (paths[0], "baseline")] {
        let Some(path) = path else { continue };
        let Some(source) = presentation.get(&(path.clone(), side.into())) else {
            continue;
        };
        let mapped = |line| display_row.get(&(path.clone(), side.into(), line)).copied();
        for (&signature, body) in &source.body {
            let (Some(opening), Some(behavior)) =
                (mapped(signature), source.behavior_row.get(&(signature + 1)))
            else {
                continue;
            };
            // A revision can interleave old pseudocode with lines of the proposed signature.
            let next = declaration_rows.partition_point(|row| *row <= opening);
            let boundary = declaration_rows.get(next).copied().unwrap_or(block.len());
            let Some(closing) = (signature + 2..body.end)
                .rev()
                .filter_map(mapped)
                .find(|row| opening < *row && *row < boundary)
            else {
                continue;
            };
            folds
                .entry(opening)
                .and_modify(|(_, last, _)| *last = (*last).max(closing))
                .or_insert_with(|| {
                    let id = FoldId(format!(
                        "plan:calls:{}:{side}:{}",
                        super::digest(path.as_bytes()),
                        super::digest(behavior.owner.as_bytes())
                    ));
                    (
                        mapped(body.heading)
                            .filter(|heading| *heading <= opening)
                            .unwrap_or(opening),
                        closing,
                        id,
                    )
                });
        }
    }
    for (opening, (heading, closing, id)) in folds {
        forge_diff_view::presentation::DiffPresenter::declaration_fold(
            block,
            forge_diff_view::presentation::DeclarationFoldLayout {
                id,
                heading,
                opening,
                closing,
                closed: false,
                summary: String::new(),
            },
        )?;
    }
    Ok(())
}

fn is_spacing_row(block: &BufferBlock) -> bool {
    let id = &block.id.0;
    // Flows keep their source rows and use the existing spacing between serialized diagrams.
    let authored = id.starts_with("plan:metadata:") && !id.starts_with("plan:metadata:flows:");
    !authored
        && block.metadata.gaps.is_empty()
        && block.metadata.source_anchor.is_none()
        && !id.starts_with("plan:walkthrough:")
        && block.text.rows().all(|row| row.trim().is_empty())
}

fn filtered_blocks(
    mut block: Vec<BufferBlock>,
    hidden: &HashSet<BlockId>,
    whole_document: bool,
    public_only: bool,
) -> Result<Vec<BufferBlock>> {
    let index: HashMap<_, _> = block
        .iter()
        .enumerate()
        .map(|(index, block)| (block.id.clone(), index))
        .collect();
    let mut retained: Vec<_> = block
        .iter()
        .map(|block| !hidden.contains(&block.id))
        .collect();
    let mut visible_count = vec![0usize];
    for (index, block) in block.iter().enumerate() {
        let declaration = retained[index]
            && !block
                .metadata
                .visible_decoration
                .iter()
                .any(|decoration| decoration.capture == "ForgeHunkBoundary")
            && (block.metadata.fold.is_empty()
                || block
                    .metadata
                    .fold
                    .iter()
                    .any(|fold| fold.collapsed_suffix.is_some()))
            && !block.id.0.starts_with("plan:annotation:")
            && block
                .text
                .wire_rows()
                .into_iter()
                .any(|row| !row.trim().is_empty());
        visible_count.push(visible_count.last().unwrap() + usize::from(declaration));
    }
    for (start, header) in block.iter().enumerate() {
        if header.id.0.starts_with("plan:section:")
            || super::review_projection::change_file(&header.id) == Some(header.id.0.as_str())
            || header
                .id
                .0
                .strip_prefix("plan:tests:file:")
                .is_some_and(|key| !key.contains(':'))
        {
            continue;
        }
        for fold in &header.metadata.fold {
            let end = *index
                .get(&fold.end.block)
                .context("filtered fold endpoint is missing")?;
            let boundary = end + usize::from(fold.end.position.row > 0);
            if !fold.id.0.starts_with("plan:calls:")
                && visible_count[boundary] == visible_count[start + 1]
            {
                retained[start] = false;
            }
        }
    }
    for (start, header) in block.iter().enumerate() {
        if header.id.0.contains(":hunk:") && !header.id.0.contains(":row:") {
            for fold in &header.metadata.fold {
                let end = index[&fold.end.block] + usize::from(fold.end.position.row > 0);
                if !retained[start] {
                    retained[start..end].fill(false);
                    continue;
                }
                let mut preceding = false;
                let mut pending = None;
                for position in start + 1..end {
                    if !retained[position] {
                        continue;
                    }
                    if !block[position].metadata.gaps.is_empty() {
                        if !preceding {
                            retained[position] = false;
                        } else if !block[position].metadata.gaps[0].down
                            || !block[position].metadata.gaps[0].up
                        {
                            pending = Some(position);
                        }
                    } else if block[position]
                        .metadata
                        .visible_decoration
                        .iter()
                        .any(|decoration| decoration.capture == "ForgeHunkBoundary")
                    {
                        if !preceding || pending.is_some() {
                            retained[position] = false;
                        } else {
                            pending = Some(position);
                        }
                    } else if block[position]
                        .text
                        .wire_rows()
                        .iter()
                        .any(|text| !text.trim().is_empty())
                    {
                        preceding = true;
                        pending = None;
                    }
                }
                if let Some(position) = pending {
                    retained[position] = false;
                }
            }
        }
    }
    let mut owner = None;
    for (position, item) in block.iter().enumerate() {
        if item.id.0.starts_with("plan:annotation:") {
            retained[position] &= owner.is_some_and(|owner: usize| retained[owner]);
        } else {
            owner = Some(position);
        }
    }
    let mut blank = false;
    for (position, item) in block.iter().enumerate() {
        if !retained[position] {
            continue;
        }
        let empty = is_spacing_row(item);
        // An empty declaration row cannot replace the unhighlighted section spacer.
        let section_separator =
            item.id.0.starts_with("plan:section:") && item.id.0.ends_with(":separator");
        if empty && blank && !section_separator && !item.id.0.ends_with(":hunk:deferred") {
            retained[position] = false;
        }
        blank = empty;
    }
    for (position, item) in block
        .iter()
        .enumerate()
        .rev()
        .take_while(|_| whole_document)
    {
        if !retained[position] {
            continue;
        }
        if is_spacing_row(item) && !item.id.0.ends_with(":hunk:deferred") {
            retained[position] = false;
        } else {
            break;
        }
    }
    let mut previous = Vec::with_capacity(block.len());
    let mut last = None;
    for (index, keep) in retained.iter().enumerate() {
        if *keep {
            last = Some(index);
        }
        previous.push(last);
    }
    let endpoint: Vec<_> = block
        .iter()
        .map(|block| BlockAnchor {
            block: block.id.clone(),
            position: TextPosition {
                row: block.text.row_count(),
                column: 0,
            },
        })
        .collect();
    for (start, header) in block.iter_mut().enumerate() {
        if !retained[start] {
            continue;
        }
        for fold in &mut header.metadata.fold {
            if fold
                .heading_start
                .as_ref()
                .is_some_and(|heading| !retained[index[&heading.block]])
            {
                fold.heading_start = None;
            }
            let end = index[&fold.end.block];
            let boundary = end + usize::from(fold.end.position.row > 0);
            let last = boundary
                .checked_sub(1)
                .and_then(|end| previous[end])
                .context("filtered fold has no retained endpoint")?;
            fold.end = endpoint[last].clone();
        }
    }
    let mut output: Vec<_> = block
        .into_iter()
        .zip(retained)
        .filter_map(|(block, keep)| keep.then_some(block))
        .collect();
    if !whole_document {
        return Ok(output);
    }
    let changes = output
        .iter()
        .position(|block| block.id.0 == "plan:section:changes")
        .context("changes section is missing")?;
    let mut changes_end = output
        .iter()
        .position(|block| block.id.0 == "plan:section:changes:separator")
        .context("changes section separator is missing")?;
    if output[changes + 1..changes_end].iter().all(|block| {
        block.id.0.starts_with("plan:annotation:")
            || block
                .text
                .wire_rows()
                .iter()
                .all(|row| row.trim().is_empty())
    }) {
        output.insert(
            changes + 1,
            forge_diff_view::projection::header(
                BlockId("plan:design:public:empty".into()),
                vec![TextChunk {
                    text: if public_only {
                        "No public declaration changes."
                    } else {
                        "No visible changes."
                    }
                    .into(),
                    capture: "ForgeMuted".into(),
                }],
                0,
            )?,
        );
        changes_end += 1;
    }
    let mut trailing = output.split_off(changes_end);
    output[changes].metadata.fold.clear();
    fold(
        &mut output,
        changes,
        "plan:section:changes",
        FoldPolicy::default(),
    )?;
    output.append(&mut trailing);
    Ok(output)
}

pub(super) fn source_address(
    source: &super::calls::CallPresentation,
    side: SourceSide,
    path: &str,
    line: usize,
) -> Option<String> {
    let side = if side == SourceSide::New { "proposed" } else { "baseline" };
    if let Some(body) = source.behavior_row.get(&line) {
        return Some(format!("/design/{side}_calls/{}/{}/behavior/{}",
            pointer(path), pointer(&body.owner), body.offset));
    }
    let position = source.declaration.source.get(line).copied().flatten()?;
    Some(declaration_anchor(0, path, side, position, "").json_path)
}

fn declaration_anchor(
    display_line: u32,
    path: &str,
    side: &str,
    position: forge_syntax::syntax::DeclarationPosition,
    text: &str,
) -> PlanNavigationAnchor {
    PlanNavigationAnchor {
        columns: None,
        line: display_line,
        target: PlanReviewTarget::Declaration {
            path: path.into(),
            side: side.into(),
            line: position.line,
            column: Some(position.column),
        },
        json_path: format!(
            "/design/{side}/{}/lines/{}/columns/{}",
            pointer(path),
            position.line - 1,
            position.column
        ),
        path: Some(path.into()),
        label: format!(
            "{path} {side}:{}:{}: {text}",
            position.line, position.column
        ),
    }
}

pub(super) fn fold(
    block: &mut [BufferBlock],
    start: usize,
    id: &str,
    policy: FoldPolicy,
) -> Result<()> {
    if block.len() <= start + 1 {
        return Ok(());
    }
    let last = block.last().context("diff fold has no rows")?;
    let end = BlockAnchor {
        block: last.id.clone(),
        position: TextPosition {
            row: last.text.row_count(),
            column: 0,
        },
    };
    forge_diff_view::presentation::DiffPresenter::fold(
        &mut block[start],
        FoldId(id.into()),
        end,
        policy,
    );
    Ok(())
}

fn pointer(path: &str) -> String {
    path.replace('~', "~0").replace('/', "~1")
}

#[cfg(test)]
mod tests {
    #[test]
    fn review_opens_with_collapsed_trait_implementation() -> crate::error::Result<()> {
        use crate::review_document::ReadOnlyPlanReview;
        use forge_buffer::identity::{DocumentId, ViewId};
        use forge_plan::DeclarationDesign;

        let proposed = "struct Trace;\n\nimpl Sink for Trace {\n    fn record(&self);\n}\n";
        let mut plan = forge_plan::references::fixtures::scoring_plan();
        plan.design = Some(DeclarationDesign::scratch(
            [("trace.rs".into(), proposed.into())].into(),
        )?);
        let review = ReadOnlyPlanReview::new(
            DocumentId("plan".into()),
            ViewId("review".into()),
            crate::fixture::source(plan)?,
            Default::default(),
            None,
        )?;
        assert!(review
            .snapshot()
            .block
            .iter()
            .any(|block| block.text.row(0) == Some("impl Sink for Trace {}")));
        Ok(())
    }

    #[test]
    fn spacing_cleanup_keeps_blank_walkthrough_anchors() -> crate::error::Result<()> {
        let row = |id: &str, text: &str| -> crate::error::Result<_> {
            Ok(super::BufferBlock {
                id: super::BlockId(id.into()),
                text: super::BufferText::from_rows([text])?,
                metadata: Default::default(),
            })
        };
        let blocks = vec![
            row("plan:section:changes", "Changes")?,
            row("declaration", "fn open();")?,
            row("spacer:1", "")?,
            row("spacer:2", "")?,
            super::walkthrough_anchor(0)?,
            row("spacer:3", "")?,
            super::walkthrough_anchor(1)?,
            row("spacer:4", "")?,
            row("plan:section:changes:separator", "")?,
            row("plan:section:tests", "Tests")?,
        ];
        let kept = super::filtered_blocks(blocks, &super::HashSet::new(), true, false)?;
        assert_eq!(
            kept.iter()
                .map(|block| block.id.0.as_str())
                .collect::<Vec<_>>(),
            [
                "plan:section:changes",
                "declaration",
                "spacer:1",
                "plan:walkthrough:1",
                "spacer:3",
                "plan:walkthrough:2",
                "spacer:4",
                "plan:section:changes:separator",
                "plan:section:tests",
            ]
        );
        Ok(())
    }

    use super::{FileChange, test_file_change};
    use forge_plan::PlanTestChange;
    use forge_plan::test_selection::PlanTestCase;

    #[test]
    fn walkthrough_reunites_a_signature_with_its_detached_doc_comment() -> crate::error::Result<()>
    {
        use forge_diff::{DisplayHunk, DisplayRow, DisplaySource};
        use forge_syntax::source::{SourceCoordinate, SourceSide};

        let path = "worker.rs";
        let source = super::super::calls::insert(
            path,
            "impl Worker {\n    /// Opens pending work.\n    fn open(\n        &self,\n        queue: Queue,\n    ) -> Result<()>;\n}\n",
            &[],
            true,
        )?;
        let step = forge_plan::DesignWalkthroughComment {
            path: path.into(),
            symbol: "Worker::open".into(),
            title: None,
            comment: "Acquire the lease first.".into(),
        };
        let anchors = || super::walkthrough_rows(path, &source, &[(0, &step)]);
        let (locations, _) = anchors()?;
        let heading = locations[0].heading;
        let signature = locations[0].signature.clone();
        assert!(heading < *signature.start());
        assert!(signature.start() < signature.end());
        let lines: Vec<_> = source.declaration.text.lines().collect();
        let excerpt =
            |range: std::ops::Range<usize>, group_index| super::super::review_diff::ReviewHunk {
                group: DisplayHunk::context(0..0, range.clone()),
                row: range
                    .map(|line| DisplayRow {
                        group_index,
                        text: lines[line].into(),
                        source: DisplaySource::Context(SourceCoordinate {
                            side: SourceSide::New,
                            line,
                            byte_column: 0,
                        }),
                        raw_id: None,
                        comparison: Default::default(),
                    })
                    .collect(),
                contextual: false,
            };
        let mut diff = super::super::review_diff::FileDiff {
            gaps: Default::default(),
            changes: Default::default(),
            old_path: None,
            new_path: Some(path.into()),
            hunk: vec![
                excerpt(*signature.start()..*signature.end() + 1, 0),
                excerpt(heading..heading + 1, 1),
            ],
        };
        let positions =
            super::walkthrough_positions(&mut diff, SourceSide::New, &source, locations);
        assert_eq!(positions.steps[signature.end()], [0]);
        assert_eq!(positions.documentation[&heading], *signature.start());
        assert_eq!(diff.hunk.len(), 2);

        diff.hunk.remove(0);
        let (locations, _) = anchors()?;
        let positions =
            super::walkthrough_positions(&mut diff, SourceSide::New, &source, locations);
        assert_eq!(positions.steps[signature.end()], [0]);
        assert_eq!(positions.documentation[&heading], *signature.start());
        let supplemental = &diff.hunk[1];
        assert!(supplemental.contextual);
        let visible: Vec<_> = supplemental
            .row
            .iter()
            .filter_map(DisplayRow::new_coordinate)
            .map(|coordinate| coordinate.line)
            .collect();
        assert!(signature.into_iter().all(|row| visible.contains(&row)));
        Ok(())
    }

    #[test]
    fn detached_documentation_moves_above_the_signature_and_hides_its_empty_hunk()
    -> crate::error::Result<()> {
        let block = |id: &str, text: &str| -> crate::error::Result<_> {
            Ok(super::BufferBlock {
                id: super::BlockId(id.into()),
                text: super::BufferText::from_rows([text])?,
                metadata: Default::default(),
            })
        };
        let mut blocks = vec![
            block("file:hunk:0", "@@")?,
            block("file:hunk:0:row:0", "fn open(")?,
            block("file:hunk:0:row:1", ") -> Result<()>;")?,
            super::walkthrough_anchor(0)?,
        ];
        super::fold(&mut blocks, 0, "file:hunk:0", Default::default())?;
        blocks.push(block("file:hunk:1", "@@")?);
        blocks.push(block("file:hunk:1:row:0", "/// Opens pending work.")?);
        super::fold(&mut blocks, 4, "file:hunk:1", Default::default())?;
        let docs = blocks[5].id.clone();
        let declaration = blocks[1].id.clone();
        let detached_hunk = blocks[4].id.clone();
        let end = super::BlockAnchor {
            block: docs.clone(),
            position: super::TextPosition { row: 1, column: 0 },
        };
        let mut hidden = super::HashSet::new();
        let projected = super::attach_walkthrough_documentation(
            blocks,
            &[(docs.clone(), end)].into(),
            [(declaration, vec![docs])].into(),
            &mut hidden,
        )?;
        assert!(hidden.contains(&detached_hunk));
        let projected = super::filtered_blocks(projected, &hidden, false, false)?;
        let document = forge_buffer::document::BufferDocument::new(
            forge_buffer::identity::DocumentId("plan:review".into()),
            projected,
        )?;
        assert_eq!(
            (&document)
                .into_iter()
                .filter_map(|block| block.text.row(0))
                .collect::<Vec<_>>(),
            [
                "@@",
                "/// Opens pending work.",
                "fn open(",
                ") -> Result<()>;",
                ""
            ],
        );

        Ok(())
    }

    #[test]
    fn file_headings_show_only_declaration_deltas_and_read_legacy_summaries()
    -> crate::error::Result<()> {
        use forge_plan::DeclarationDesign;
        use forge_plan::design::{DeclarationDelta, PlanFileSummary};
        let mut plan = forge_plan::references::fixtures::scoring_plan();
        let mut design = DeclarationDesign::scratch(
            [
                ("app.rs".into(), "pub fn app();\n".into()),
                ("legacy.rs".into(), "pub fn legacy();\n".into()),
                ("missing.rs".into(), "pub fn missing();\n".into()),
                ("imports.rs".into(), "use std::path::Path;\n".into()),
                (
                    "Cargo.toml".into(),
                    "[package]\nname = \"example\"\nversion = \"0.1.0\"\n".into(),
                ),
            ]
            .into(),
        )?;
        assert!(design.parsed()?.file_summary.is_empty());
        plan.design = Some(design.clone());
        let original = super::render(&plan)?.markdown;
        assert!(original.contains("app.rs\n@@ +1 -0\n"));
        let counts = &mut design.parsed_mut()?.file_summary;
        counts.insert(
            "app.rs".into(),
            PlanFileSummary::Delta(DeclarationDelta {
                added: 1,
                modified: 0,
                removed: 0,
            }),
        );
        counts.insert("Cargo.toml".into(), PlanFileSummary::Lines);
        counts.insert("legacy.rs".into(), PlanFileSummary::Lines);
        counts.insert(
            "imports.rs".into(),
            PlanFileSummary::Declarations(DeclarationDelta {
                added: 0,
                modified: 1,
                removed: 0,
            }),
        );
        plan.design = Some(design);
        let rendered = super::render(&plan)?.markdown;
        assert!(rendered.contains("app.rs +1\n@@ +1 -0\n"));
        assert!(rendered.contains("legacy.rs +1\n@@ +1 -0\n"));
        assert!(rendered.contains("missing.rs\n@@ +1 -0\n"));
        assert!(rendered.contains("imports.rs\n@@ +1 -0\n"));
        assert!(rendered.contains("Cargo.toml\n@@ +3 -0\n"));
        Ok(())
    }

    #[test]
    fn file_heading_omits_each_zero_count() -> crate::error::Result<()> {
        use forge_plan::design::DeclarationDelta;
        let presenter = forge_diff_view::presentation::DiffPresenter::new(Default::default());
        for ([added, modified, removed], expected) in [
            ([0, 1, 0], "Modified lib.rs ~1"),
            ([0, 0, 2], "Modified lib.rs -2"),
            ([3, 0, 2], "Modified lib.rs +3 -2"),
            ([0, 0, 0], "Modified lib.rs"),
        ] {
            let heading = super::file_heading(
                &presenter,
                super::BlockId("file".into()),
                FileChange::Modified,
                "lib.rs",
                Some(DeclarationDelta {
                    added,
                    modified,
                    removed,
                }),
                None,
            )?;
            assert_eq!(heading.text.row(0), Some(expected));
        }
        Ok(())
    }

    fn case(change: PlanTestChange) -> PlanTestCase {
        PlanTestCase {
            name: "refund_rejects_unknown_products".into(),
            target: None,
            change,
            description: "Rejects a product absent from the order.".into(),
        }
    }

    /// A test file that exists nowhere yet is new, whether or not the plan proposes its source.
    #[test]
    fn test_file_without_baseline_is_added() {
        assert!(matches!(
            test_file_change(false, false, &[case(PlanTestChange::New)]),
            FileChange::Added
        ));
        assert!(matches!(
            test_file_change(false, true, &[case(PlanTestChange::New)]),
            FileChange::Added
        ));
        assert!(matches!(
            test_file_change(true, true, &[case(PlanTestChange::New)]),
            FileChange::Modified
        ));
        assert!(matches!(
            test_file_change(true, true, &[case(PlanTestChange::Reused)]),
            FileChange::Unchanged
        ));
    }
}
