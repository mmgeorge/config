use std::collections::{HashMap, HashSet};

use crate::error::{Context, Result};
use forge_buffer::block::{
    BlockAnchor, BlockMetadata, BufferBlock, TargetRange, TextChunk, TextPosition,
    TextRange,
};
use forge_buffer::identity::{BlockId, FoldId, TargetId};
use forge_buffer::text::BufferText;
use forge_buffer::width::WidthProfile;
use forge_diff_view::presentation::FoldPolicy;
use forge_syntax::syntax::DeclarationFilter;

use super::{
    PlanDocument, PlanNavigationAnchor, PlanNavigationIndex, PlanReviewTarget, RenderedPlan,
};

mod checks;
mod file_rows;
mod test_rows;
mod visibility;
mod walkthrough;

use checks::{append_checks, review_checks};
use visibility::filtered_blocks;
use walkthrough::{
    WalkthroughPlacement, attach_walkthrough_documentation, walkthrough_anchor,
};

pub(super) use file_rows::source_address;
pub(super) use test_rows::{test_inventory, test_source_range};
pub(super) use walkthrough::{append_walkthrough_targets, walkthrough_block};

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

struct DesignReviewRows {
    block: Vec<BufferBlock>,
    navigation: PlanNavigationIndex,
    hidden: HashSet<BlockId>,
    contextual: HashSet<BlockId>,
    skipped: HashMap<BlockId, i64>,
    saved_line: HashMap<BlockId, u32>,
    walkthrough: WalkthroughPlacement,
}

pub fn render(document: &PlanDocument) -> Result<RenderedPlan> {
    let DesignReviewRows {
        block, navigation, ..
    } = rows(
        document,
        None,
        &Default::default(),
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

/// The saved heading fixes the canonical source offset of a requested subtree.
#[derive(Clone, Copy)]
pub(super) struct FileBody<'a> {
    pub id: &'a str,
    pub path: &'a str,
    pub first_line: u32,
}

/// Visibility and file scope of a declaration review view.
#[derive(Clone, Copy)]
pub(super) struct ReviewSelection<'a> {
    /// Filters for declarations and imports.
    pub filter: DeclarationFilter,
    /// Source positions explicitly revealed by the reviewer.
    pub revealed: &'a HashSet<(String, String, u32)>,
    /// Requested file subtree, or `None` for the full review.
    pub body: Option<FileBody<'a>>,
}

/// Render a declaration review and its navigation targets for the requested scope.
pub(super) fn render_blocks(
    document: &PlanDocument,
    width: &WidthProfile,
    syntax: &super::review_source::ReviewSyntaxCache,
    files: Option<&super::review_files::ReviewFiles>,
    selection: ReviewSelection<'_>,
) -> Result<(Vec<BufferBlock>, HashMap<TargetId, PlanNavigationAnchor>)> {
    let ReviewSelection { filter, body, .. } = selection;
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
        syntax,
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
        super::review_blocks::narrative_rows(&source, width, &syntax.narrative)?;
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
        let address = saved_line.get(&row.id).copied().unwrap_or(if context {
            0
        } else {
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
                    super::review_blocks::append_semantic_style(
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
                        super::review_blocks::append_semantic_span(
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

fn rows(
    document: &PlanDocument,
    width: Option<&WidthProfile>,
    syntax: &super::review_source::ReviewSyntaxCache,
    files: Option<&super::review_files::ReviewFiles>,
    selection: ReviewSelection<'_>,
) -> Result<DesignReviewRows> {
    let inspection = width.is_some();
    let ReviewSelection { filter, body, .. } = selection;
    let design = document
        .design
        .as_ref()
        .context("declaration review has no design")?;
    let report = super::implementation_report::report_exchange(&document.plan_id).is_some();
    let mut rows = DesignReviewRows {
        block: Vec::new(),
        navigation: PlanNavigationIndex {
            plan_id: document.plan_id.clone(),
            plan_version: document.version,
            anchor: Vec::new(),
            file_visibility: Default::default(),
        },
        hidden: HashSet::new(),
        contextual: HashSet::new(),
        skipped: HashMap::new(),
        saved_line: HashMap::new(),
        walkthrough: WalkthroughPlacement::default(),
    };
    if let Some(body) = body.filter(|body| body.id.starts_with("plan:tests:file:")) {
        (rows.block, rows.navigation.anchor) =
            test_inventory(design, inspection, files, &mut rows.skipped, Some(body.path))?;
        return Ok(rows);
    }
    file_rows::render(
        design, width, syntax, files, selection, report, &mut rows,
    )?;
    if body.is_some() {
        rows.navigation.anchor.sort_by_key(|anchor| anchor.line);
        return Ok(rows);
    }
    let DesignReviewRows {
        mut block,
        mut navigation,
        mut hidden,
        contextual: contextual_block,
        mut skipped,
        saved_line,
        walkthrough,
    } = rows;
    if block.is_empty() {
        block.push(forge_diff_view::blocks::header(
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

fn section_header(id: BlockId, title: &str) -> Result<BufferBlock> {
    Ok(forge_diff_view::blocks::header(
        id,
        vec![TextChunk {
            text: format!(" {title} "),
            capture: "ForgeMarkdownH1".into(),
        }],
        0,
    )?)
}

/// Recolor a value or construction reference by the narrative symbol it names, so types and
/// factories keep the coloring their declarations use elsewhere in the review.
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

#[cfg(test)]
mod tests;
