//! Share file result order, labels and lazy folds between resident and saved exchanges.
use crate::session::presentation::saved_diff::DiffSource;

use forge_buffer::{block::BufferBlock, identity::BlockId, node::NodeKind, width::WidthProfile};
use forge_diff::patch::PatchStats;
use forge_exchange::change::replay::{EditComparison, ReportedEdits};

use super::{ProjectedEntry, TranscriptAction, TranscriptRenderer};
use crate::error::{Context, Result};
use crate::session::presentation::changes::{self, ChangeTree};

/// Identify the top-level fold for reported plan operations.
pub(in crate::session::presentation) const PLAN_EDITS_SUFFIX: &str = ":results:plan-edits";

/// Full workspace facts are independent of the reported operations.
pub(crate) enum Checkpoint<'a> {
    Absent,
    Unavailable(&'a str),
    Captured {
        stats: PatchStats,
        action: TranscriptAction,
        /// A nonempty suffix identifies a previous capture, which cannot verify current edits.
        suffix: &'a str,
    },
}

/// A patch can be loaded from a saved object or supplied by the resident exchange.
pub(crate) struct Edits {
    pub(crate) stats: PatchStats,
    pub(crate) comparison: EditComparison,
    pub(crate) action: Option<TranscriptAction>,
}

impl Edits {
    pub(in crate::session::presentation) fn resident(edits: &ReportedEdits) -> Self {
        Self {
            stats: edits.stats,
            comparison: edits.comparison,
            action: (!edits.patch.is_empty()).then(|| TranscriptAction::Diff {
                source: DiffSource::Patch {
                    text: edits.patch.clone(),
                    checkpoint: None,
                },
                syntax: false,
            }),
        }
    }
}

/// Render a folded link to the reported plan patches for this exchange.
pub(crate) fn plan_edits(
    renderer: &TranscriptRenderer<'_>,
    exchange: &str,
    source: crate::history::IndexedFileChanges,
) -> Result<ChangeTree> {
    let id = BlockId(format!("{exchange}{PLAN_EDITS_SUFFIX}"));
    fold(
        renderer.literal(id, "▸ Edits · plan files", 2)?,
        TranscriptAction::Diff {
            source: DiffSource::Reported(source),
            syntax: false,
        },
    )
}

/// Build the same closed result nodes regardless of how the patch bytes are obtained.
pub(crate) fn rows(
    renderer: &TranscriptRenderer<'_>,
    exchange: &str,
    edits: Option<Edits>,
    checkpoint: Checkpoint<'_>,
) -> Result<Vec<ChangeTree>> {
    let mut rows = Vec::with_capacity(2);
    let comparison = edits.as_ref().map(|edits| edits.comparison);
    let incomplete = comparison == Some(EditComparison::Incomplete);
    let reported = edits
        .as_ref()
        .is_some_and(|edits| edits.stats.file_count != 0);
    if let Some(edits) = edits {
        let id = BlockId(format!("{exchange}:results:edits"));
        if reported && edits.action.is_some() {
            let suffix = if incomplete { " · incomplete" } else { "" };
            let heading =
                changes::summary_heading(renderer, id, "Edits ·", "file", suffix, edits.stats)?;
            rows.push(fold(
                heading,
                edits.action.context("reported diff has no source")?,
            )?);
        } else if incomplete {
            rows.push(plain(renderer, id, "Edits · incomplete")?);
        }
    }
    let id = BlockId(format!("{exchange}:results:changes"));
    match checkpoint {
        Checkpoint::Absent => {}
        Checkpoint::Unavailable(reason) => {
            rows.push(plain(
                renderer,
                id,
                &format!("Checkpoint unavailable: {reason}"),
            )?);
        }
        Checkpoint::Captured {
            stats,
            action,
            suffix,
        } => {
            let suffix = if incomplete && suffix.is_empty() {
                " · edits incomplete"
            } else {
                suffix
            };
            if stats.file_count > 0 {
                let heading = if suffix.is_empty()
                    && reported
                    && comparison == Some(EditComparison::Matches)
                {
                    let mut heading = renderer.literal(id, "▸ Checkpoint · matches edits", 2)?;
                    TranscriptRenderer::heading_marker(&mut heading, "ForgeText");
                    heading
                } else {
                    changes::summary_heading(renderer, id, "Checkpoint ·", "file", suffix, stats)?
                };
                rows.push(fold(heading, action)?);
            } else if reported || incomplete {
                rows.push(plain(
                    renderer,
                    id,
                    &format!("Checkpoint · 0 files +0 -0{suffix}"),
                )?);
            }
        }
    }
    Ok(rows)
}

/// Finalize a saved heading without fetching either source until the user opens it.
pub(crate) fn retained(
    mut row: ChangeTree,
    width: &WidthProfile,
    exchange: &str,
) -> Result<ProjectedEntry> {
    let mut heading = row.block.remove(0);
    heading.metadata.transcript_exchange = Some(exchange.to_owned());
    let mut result = ProjectedEntry::retained_block(heading, width, false)?;
    result.entry.block.extend(row.block);
    result.action = row.action;
    Ok(result)
}

fn plain(renderer: &TranscriptRenderer<'_>, id: BlockId, text: &str) -> Result<ChangeTree> {
    Ok(ChangeTree {
        block: vec![renderer.literal(id, text, 2)?],
        action: Default::default(),
    })
}

fn fold(heading: BufferBlock, action: TranscriptAction) -> Result<ChangeTree> {
    let mut tree = ChangeTree {
        block: Vec::with_capacity(2),
        action: Default::default(),
    };
    let boundary = BlockId(format!("{}:unloaded", heading.id.0));
    tree.push_action(heading, action)?;
    tree.block.push(BufferBlock {
        id: boundary,
        text: Default::default(),
        metadata: Default::default(),
    });
    ProjectedEntry::retained_fold(&mut tree.block, 0, NodeKind::Changes)?;
    TranscriptRenderer::fold_marker(&mut tree.block[0]);
    Ok(tree)
}
