use std::collections::{HashMap, HashSet};

use forge_buffer::block::{BlockAnchor, BlockMetadata, BufferBlock, TextPosition};
use forge_buffer::identity::BlockId;
use forge_buffer::text::BufferText;
use forge_diff::RowKind;
use forge_syntax::source::SourceSide;
use forge_syntax::syntax::DeclarationOverview;

use crate::error::{Context, Result};
use crate::{PlanDocument, PlanNavigationAnchor, PlanReviewTarget, RenderedPlan};

/// Frame placement is separate from canonical rows used by reviewer annotations.
#[derive(Default)]
pub(super) struct WalkthroughPlacement {
    pub(super) after: HashMap<BlockId, Vec<usize>>,
    pub(super) documentation: HashMap<BlockId, Vec<BlockId>>,
}

/// Identify the display block for a zero-based step.
pub(crate) fn walkthrough_block(index: usize) -> BlockId {
    BlockId(format!("plan:walkthrough:{}", index + 1))
}

/// Add one canonical annotation line per comment without shifting saved declaration lines.
pub(crate) fn append_walkthrough_targets(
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

/// Move detached context rows after assigning their canonical review positions.
pub(super) fn attach_walkthrough_documentation(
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
        let heading = positions[&block.id];
        block.metadata.fold.retain_mut(|fold| {
            let Some(end) = replacement.get(&fold.end.block) else {
                return true;
            };
            if let Some(end) = end
                && positions[&end.block] > heading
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
    let mut rendered = Vec::with_capacity(remaining.len() + detached.len());
    for block in remaining {
        for doc in attachments.remove(&block.id).into_iter().flatten() {
            rendered.push(
                detached
                    .remove(&doc)
                    .context("walkthrough documentation row is missing")?,
            );
        }
        rendered.push(block);
    }
    crate::error::ensure!(
        detached.is_empty(),
        "walkthrough documentation destination is missing"
    );
    Ok(rendered)
}

/// Give the editor a stable source anchor for one authored comment.
pub(super) fn walkthrough_anchor(index: usize) -> Result<BufferBlock> {
    Ok(BufferBlock {
        id: walkthrough_block(index),
        text: BufferText::from_rows([""])?,
        metadata: BlockMetadata::default(),
    })
}

/// Authored card and signature positions in one file side.
pub(super) struct WalkthroughAnchor {
    index: usize,
    pub(super) heading: usize,
    signature: std::ops::RangeInclusive<usize>,
}

/// Card and documentation destinations by rendered row.
#[derive(Default)]
pub(super) struct WalkthroughPositions {
    pub(super) steps: HashMap<usize, Vec<usize>>,
    pub(super) documentation: std::collections::BTreeMap<usize, usize>,
}

/// Locate a file's symbol steps in its rendered declaration coordinates.
pub(super) fn walkthrough_rows(
    path: &str,
    source: &crate::calls::CallPresentation,
    steps: &[(usize, &crate::DesignWalkthroughComment)],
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
pub(super) fn walkthrough_positions(
    diff: &mut crate::review_diff::FileDiff,
    side: SourceSide,
    source: &crate::calls::CallPresentation,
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
