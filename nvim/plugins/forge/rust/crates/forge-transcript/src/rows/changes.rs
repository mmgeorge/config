//! Render the headings of file changes. The shared diff view renders a body when one is opened.

use std::collections::HashMap;
use std::sync::Arc;

use forge_buffer::block::{BufferBlock, Decoration, TextPosition, TextRange};
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::node::NodeKind;
use forge_buffer::width::LayoutWidth;
use forge_diff::patch::{PatchStats, UnifiedPatch};

use crate::action::{DiffSource, TranscriptAction};
use crate::blocks;
use crate::error::Result;

use super::whole_target;

/// A change heading with its unloaded body, and the actions each target can request.
#[derive(Default)]
pub struct ChangeTree {
    /// The heading, then a placeholder for its body.
    pub(crate) block: Vec<BufferBlock>,
    /// Transcript action attached to each rendered target.
    pub(crate) action: HashMap<TargetId, TranscriptAction>,
}

impl ChangeTree {
    /// Render a folded heading that counts a patch's files and lines.
    ///
    /// An empty patch renders nothing. An unreadable one renders its error.
    pub(crate) fn from_patch(
        width: LayoutWidth<'_>,
        id: &str,
        label: &str,
        unit: &str,
        text: &str,
    ) -> Result<Self> {
        let action = TranscriptAction::Diff {
            source: DiffSource::Patch {
                text: Arc::new(text.to_owned()),
                checkpoint: None,
            },
        };
        let id = BlockId(id.into());
        let patch = match UnifiedPatch::parse(text) {
            Ok(patch) => patch.display()?,
            Err(error) => {
                let mut tree = Self::default();
                let message = format!("◇ {label}: preview unavailable ({error})");
                let mut block = blocks::literal(width, id, &message, 2)?;
                blocks::heading_marker(&mut block, "ForgeText");
                tree.push_action(block, action);
                return Ok(tree);
            }
        };
        if patch.file.is_empty() {
            return Ok(Self::default());
        }
        let heading = summary_heading(width, id, label, unit, "", patch.stats())?;
        Self::folded(heading, action)
    }

    /// Fold a heading over a body that loads when the user opens it.
    pub(crate) fn folded(heading: BufferBlock, action: TranscriptAction) -> Result<Self> {
        let mut tree = Self::default();
        let body = BlockId(format!("{}:unloaded", heading.id.0));
        tree.push_action(heading, action);
        tree.block.push(BufferBlock {
            id: body,
            text: Default::default(),
            metadata: Default::default(),
        });
        super::saved_fold(&mut tree.block, 0, NodeKind::Changes)?;
        blocks::fold_marker(&mut tree.block[0]);
        Ok(tree)
    }

    /// Install a heading with its transcript action.
    pub(crate) fn push_action(&mut self, mut block: BufferBlock, action: TranscriptAction) {
        let target = whole_target(&mut block);
        self.action.insert(target, action);
        self.block.push(block);
    }
}

/// Get the display path of a file in the owning session's editable plan workspace.
pub fn authoring_edit_label(path: &str, session_id: &str) -> Option<String> {
    let normalized = path.replace('\\', "/");
    let session = forge_exchange::change::authoring_suffix(&normalized)?
        .strip_prefix(session_id)?
        .strip_prefix('/')?;
    if let Some(report) = session.strip_prefix("executions/") {
        let (id, name) = report.split_once('/')?;
        return (!id.is_empty() && name == "implementation.md")
            .then(|| format!("<session>/{name}"));
    }
    let plan = match session.strip_prefix("amendments/") {
        Some(amendment) => amendment.split_once('/')?.1,
        None => session,
    };
    let (plan_id, relative) = plan.split_once('/')?;
    if plan_id.is_empty() || !(relative.starts_with("docs/") || relative.starts_with("files/")) {
        return None;
    }
    Some(format!("<session>/{relative}"))
}

/// Format a folded file-change summary with styled addition and deletion counts.
pub(crate) fn summary_heading(
    row_width: LayoutWidth<'_>,
    id: BlockId,
    label: &str,
    unit: &str,
    suffix: &str,
    stats: PatchStats,
) -> Result<BufferBlock> {
    let PatchStats {
        file_count,
        additions,
        deletions,
    } = stats;
    let plural = if file_count == 1 { "" } else { "s" };
    let summary =
        format!("▸ {label} {file_count} {unit}{plural} +{additions} -{deletions}{suffix}");
    let mut heading = blocks::literal(row_width, id, &summary, 2)?;
    blocks::heading_marker(&mut heading, "ForgeText");
    decorate_counts(&mut heading, additions, deletions);
    Ok(heading)
}

/// Get the row range for an action covering a whole block.
pub(crate) fn whole_block(block: &BufferBlock) -> TextRange {
    TextRange {
        start: TextPosition { row: 0, column: 0 },
        end: TextPosition {
            row: block.text.row_count(),
            column: 0,
        },
    }
}

fn decorate_counts(block: &mut BufferBlock, added: usize, removed: usize) {
    for (text, capture) in [
        (format!("+{added}"), "ForgeAddRange"),
        (format!("-{removed}"), "ForgeDeleteRange"),
    ] {
        for row in 0..block.text.row_count() {
            if let Some(column) = block.text.row(row).unwrap().rfind(&text) {
                block.metadata.decoration.push(Decoration {
                    range: TextRange {
                        start: TextPosition { row, column },
                        end: TextPosition {
                            row,
                            column: column + text.len(),
                        },
                    },
                    capture: capture.into(),
                    priority: 100,
                });
            }
        }
    }
}
