//! Share file result order, labels and lazy folds between live and saved exchanges.
use std::sync::Arc;

use forge_buffer::{
    identity::BlockId,
    width::{LayoutWidth, WidthProfile},
};
use forge_diff::patch::PatchStats;
use forge_exchange::change::replay::{EditComparison, Edits};
use forge_exchange::{Exchange, ExchangeChangeResult};

use super::{EntryRenderer, RenderedEntry, TranscriptAction};
use crate::action::{DiffSource, SavedCheckpoint};
use crate::blocks;
use crate::error::{Context, Result};
pub use crate::rows::changes::authoring_edit_label;
use crate::rows::changes::{self, ChangeTree};

/// Identify the top-level fold for reported plan operations.
pub const PLAN_EDITS_SUFFIX: &str = ":results:plan-edits";

/// Workspace changes from checkpoint capture.
pub enum Checkpoint<'a> {
    Absent,
    Unavailable(&'a str),
    Captured {
        stats: PatchStats,
        action: TranscriptAction,
        /// A nonempty suffix identifies a previous capture, which cannot verify current edits.
        suffix: &'a str,
    },
}

/// A patch can be loaded from a saved object or supplied by the exchange.
pub struct EditHeading {
    pub(crate) stats: PatchStats,
    pub(crate) comparison: EditComparison,
    pub(crate) action: Option<TranscriptAction>,
}

impl EditHeading {
    /// Build a heading that opens the exchange’s current edit patch.
    pub(crate) fn live(edits: &Edits) -> Self {
        Self {
            stats: edits.stats,
            comparison: edits.comparison,
            action: (!edits.patch.is_empty()).then(|| TranscriptAction::Diff {
                source: DiffSource::Patch {
                    text: edits.patch.clone(),
                    checkpoint: None,
                },
            }),
        }
    }
}

/// Render a folded link to the reported plan patches for this exchange.
pub(crate) fn plan_edits(
    row_width: forge_buffer::width::LayoutWidth<'_>,
    exchange: &str,
    source: DiffSource,
) -> Result<ChangeTree> {
    let id = BlockId(format!("{exchange}{PLAN_EDITS_SUFFIX}"));
    ChangeTree::folded(
        blocks::literal(row_width, id, "▸ Edits · plan files", 2)?,
        TranscriptAction::Diff { source },
    )
}

/// Build the same closed result nodes regardless of how the patch bytes are obtained.
pub fn rows(
    row_width: forge_buffer::width::LayoutWidth<'_>,
    exchange: &str,
    edits: Option<EditHeading>,
    checkpoint: Checkpoint<'_>,
) -> Result<Vec<ChangeTree>> {
    let mut rows = Vec::with_capacity(2);
    let comparison = edits.as_ref().map(|edits| edits.comparison);
    let incomplete = comparison == Some(EditComparison::Incomplete);
    let has_edits = edits
        .as_ref()
        .is_some_and(|edits| edits.stats.file_count != 0);
    if let Some(edits) = edits {
        let id = BlockId(format!("{exchange}:results:edits"));
        if has_edits && edits.action.is_some() {
            let suffix = if incomplete { " · incomplete" } else { "" };
            let heading =
                changes::summary_heading(row_width, id, "Edits ·", "file", suffix, edits.stats)?;
            rows.push(ChangeTree::folded(
                heading,
                edits.action.context("reported diff has no source")?,
            )?);
        } else if incomplete {
            rows.push(plain(row_width, id, "Edits · incomplete")?);
        }
    }
    let id = BlockId(format!("{exchange}:results:changes"));
    match checkpoint {
        Checkpoint::Absent => {}
        Checkpoint::Unavailable(reason) => {
            rows.push(plain(
                row_width,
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
                    && has_edits
                    && comparison == Some(EditComparison::Matches)
                {
                    let mut heading =
                        blocks::literal(row_width, id, "▸ Checkpoint · matches edits", 2)?;
                    blocks::heading_marker(&mut heading, "ForgeText");
                    heading
                } else {
                    changes::summary_heading(row_width, id, "Checkpoint ·", "file", suffix, stats)?
                };
                rows.push(ChangeTree::folded(heading, action)?);
            } else if has_edits || incomplete {
                rows.push(plain(
                    row_width,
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
) -> Result<RenderedEntry> {
    let mut heading = row.block.remove(0);
    heading.metadata.transcript_exchange = Some(exchange.to_owned());
    let mut result = RenderedEntry::saved_block(heading, width, false)?;
    result.entry.block.extend(row.block);
    result.action = row.action;
    Ok(result)
}

fn plain(
    row_width: forge_buffer::width::LayoutWidth<'_>,
    id: BlockId,
    text: &str,
) -> Result<ChangeTree> {
    Ok(ChangeTree {
        block: vec![blocks::literal(row_width, id, text, 2)?],
        action: Default::default(),
    })
}

/// Render workspace and plan edit results for the live exchange section.
pub(super) fn workspace_changes(
    renderer: &mut EntryRenderer<'_>,
    exchange: &Exchange,
) -> Result<()> {
    let edits = exchange.metrics.edit_view();
    let previous;
    let checkpoint = match exchange.change_result() {
        ExchangeChangeResult::Delegated => return Ok(()),
        ExchangeChangeResult::NotStarted | ExchangeChangeResult::Pending { previous: None } => {
            Checkpoint::Absent
        }
        ExchangeChangeResult::Captured(comparison) => {
            workspace_comparison(renderer, comparison, "")
        }
        ExchangeChangeResult::Pending {
            previous: Some(comparison),
        } => workspace_comparison(renderer, comparison, " · previous capture · pending"),
        ExchangeChangeResult::Unavailable {
            previous: Some(comparison),
            reason,
        } => {
            previous = format!(" · previous capture · unavailable: {reason}");
            workspace_comparison(renderer, comparison, &previous)
        }
        ExchangeChangeResult::Unavailable { previous: None, .. }
            if exchange.checkpoint_before.is_none()
                && exchange.checkpoint_after.is_none()
                && exchange.finalization_error.as_deref().is_none() =>
        {
            Checkpoint::Absent
        }
        ExchangeChangeResult::Unavailable {
            previous: None,
            reason,
        } => Checkpoint::Unavailable(reason),
    };
    let id = exchange.id.as_str();
    let plan_changes = exchange
        .metrics
        .live_edits
        .as_ref()
        .and_then(|edits| edits.plan_changes());
    if let Some(changes) = plan_changes {
        let row_width = LayoutWidth::from(renderer.blocks.content_width());
        let row = plan_edits(row_width, id, DiffSource::LivePlanEdits(changes))?;
        renderer.push_change_tree(row);
    }
    for row in rows(
        LayoutWidth::from(renderer.blocks.content_width()),
        id,
        edits.as_deref().map(EditHeading::live),
        checkpoint,
    )? {
        renderer.push_change_tree(row);
    }
    Ok(())
}

/// Keep each committed host callback's diff stable before and after native transcript admission.
pub(super) fn host_file_change_records<'exchange>(
    renderer: &mut EntryRenderer<'_>,
    changes: impl IntoIterator<Item = &'exchange forge_exchange::HostFileChange>,
) -> Result<()> {
    for change in changes {
        let Some(diff) =
            forge_exchange::change::ProviderDiffBuilder::build_changes(&change.changes)
        else {
            continue;
        };
        let identity = change.heading_id()?;
        let width = LayoutWidth::from(renderer.blocks.content_width());
        let tree =
            changes::ChangeTree::from_patch(width, &identity, "Host file changes", "file", &diff)?;
        renderer.push_change_tree(tree);
    }
    Ok(())
}

fn workspace_comparison<'a>(
    renderer: &mut EntryRenderer<'_>,
    comparison: forge_exchange::CheckpointComparison<'_>,
    suffix: &'a str,
) -> Checkpoint<'a> {
    use forge_diff::patch::UnifiedPatch;
    let parsed = UnifiedPatch::parse(comparison.text())
        .map_err(|error| error.to_string())
        .and_then(|patch| patch.display().map_err(|error| error.to_string()));
    let stats = match parsed {
        Ok(patch) => patch.stats(),
        Err(error) => {
            renderer.workspace_error.get_or_insert(error);
            return Checkpoint::Unavailable("invalid captured patch");
        }
    };
    Checkpoint::Captured {
        stats,
        suffix,
        action: TranscriptAction::Diff {
            source: DiffSource::Patch {
                text: Arc::new(comparison.text().into()),
                checkpoint: Some(SavedCheckpoint {
                    session_id: comparison.session_id.into(),
                    before: comparison.before.into(),
                    after: comparison.after.into(),
                }),
            },
        },
    }
}
