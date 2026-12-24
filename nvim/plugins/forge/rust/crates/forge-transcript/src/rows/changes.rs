//! Render patch blocks and bind their source navigation.

use std::collections::HashMap;
use std::sync::Arc;

use forge_buffer::block::{BufferBlock, Decoration, TargetRange, TextChunk, TextPosition, TextRange};
use forge_buffer::identity::{BlockId, FoldId, TargetId};
use forge_buffer::width::LayoutWidth;
use forge_diff::patch::{PatchStats, UnifiedPatch};
use forge_diff_view::file_header::FileChange;
use forge_exchange::DeclarationRevision;

use crate::action::{DiffSource, TranscriptAction};
use crate::error::Result;
use crate::blocks;

use super::{block_end, whole_target};

#[derive(Clone, Copy)]
enum PatchLayout<'a> {
    Files,
    Declaration {
        revision: &'a DeclarationRevision,
        document: bool,
    },
    Verification,
}

#[derive(Clone, Copy)]
enum FileLabel<'a> {
    /// Render the original path.
    Path,
    /// Display a fixed label for one file.
    Override {
        /// Original path.
        path: &'a str,
        /// Display label.
        label: &'a str,
    },
    /// Resolve paths for the current plan workspace.
    Lookup(&'a dyn Fn(&str) -> Option<String>),
}

/// Rendered patch blocks and the actions each target can request.
pub struct ChangeTree {
    /// Heading, file, hunk and source blocks in document order.
    pub block: Vec<BufferBlock>,
    /// Transcript action attached to each rendered target.
    pub action: HashMap<TargetId, TranscriptAction>,
}

impl ChangeTree {
    /// Render a patch with the source identity of the captured revision, when available.
    pub(crate) fn render(
        width: LayoutWidth<'_>,
        id: &str,
        label: &str,
        suffix: &str,
        text: &str,
        file_label: Option<(&str, &str)>,
        declaration: Option<(&DeclarationRevision, bool)>,
    ) -> Result<Self> {
        let layout = declaration.map_or(PatchLayout::Files, |(revision, document)| {
            PatchLayout::Declaration { revision, document }
        });
        let file_label = file_label.map_or(FileLabel::Path, |(path, label)| {
            FileLabel::Override { path, label }
        });
        Self::render_patch(width, id, label, suffix, text, file_label, layout)
    }

    /// Render a change with paths labeled for its owning plan workspace.
    pub(crate) fn render_edit(
        width: LayoutWidth<'_>,
        id: &str,
        text: &str,
        session_id: &str,
    ) -> Result<Self> {
        let label = |path: &str| authoring_edit_label(path, session_id);
        Self::render_patch(
            width, id, "Changed", "", text, FileLabel::Lookup(&label), PatchLayout::Files,
        )
    }

    /// Render a captured declaration comparison under the name shown in verification.
    pub(super) fn verification(
        row_width: forge_buffer::width::LayoutWidth<'_>,
        id: &str,
        name: &str,
        patch: &str,
    ) -> Result<Self> {
        let mut tree = Self::render_patch(
            row_width, id, name, "", patch, FileLabel::Path, PatchLayout::Verification,
        )?;
        if tree.block.len() < 2 {
            return Ok(tree);
        }
        tree.block.remove(0);
        let heading = &mut tree.block[0];
        let mut replacement =
            blocks::literal(row_width, heading.id.clone(), &format!("▸ {name}"), 2)?;
        replacement.metadata.fold = std::mem::take(&mut heading.metadata.fold);
        replacement.metadata.node = heading.metadata.node.take();
        blocks::fold_marker(&mut replacement);
        let action = tree.action.remove(&TargetId(id.to_owned())).expect("rendered patch action");
        tree.action.insert(whole_target(&mut replacement), action);
        tree.block[0] = replacement;
        Ok(tree)
    }

    /// Install a heading with its transcript action.
    pub(crate) fn push_action(&mut self, mut block: BufferBlock, action: TranscriptAction) {
        let target = whole_target(&mut block);
        self.action.insert(target, action);
        self.block.push(block);
    }

    fn render_patch(
        row_width: LayoutWidth<'_>,
        id: &str,
        label: &str,
        suffix: &str,
        text: &str,
        file_label: FileLabel<'_>,
        layout: PatchLayout<'_>,
    ) -> Result<Self> {
        let mut tree = Self {
            block: Vec::new(),
            action: HashMap::new(),
        };
        let patch = match UnifiedPatch::parse(text) {
            Ok(patch) => patch,
            Err(error) => {
                let mut block = blocks::literal(
                    row_width,
                    BlockId(id.into()),
                    &format!("◇ {label}: preview unavailable ({error}){suffix}"),
                    2,
                )?;
                blocks::heading_marker(&mut block, "ForgeText");
                tree.push_action(block, patch_action(text, false));
                return Ok(tree);
            }
        };
        let patch = patch.display()?;
        if patch.file.is_empty() {
            return Ok(tree);
        }
        let unit = match layout {
            PatchLayout::Declaration { document: true, .. } => "section",
            _ => "file",
        };
        let heading = summary_heading(
            row_width,
            BlockId(id.into()),
            label,
            unit,
            suffix,
            patch.stats(),
        )?;
        tree.push_action(heading, patch_action(text, true));
        let presenter = forge_diff_view::presentation::DiffPresenter::new(Default::default());
        let include_prior = matches!(layout, PatchLayout::Declaration { .. });
        let link_sources = !matches!(layout, PatchLayout::Verification);
        for file in &patch.file {
            let file_start = tree.block.len();
            let path = file
                .new_path
                .as_ref()
                .or(file.old_path.as_ref())
                .expect("validated patch path");
            let file_id = file_identity(id, path);
            let (added, removed) = file.line_counts();
            let status = if file.old_path.is_none() {
                FileChange::Added
            } else if file.new_path.is_none() {
                FileChange::Deleted
            } else if file.old_path != file.new_path {
                FileChange::Renamed
            } else {
                FileChange::Modified
            };
            let label_path = |path: &str| match file_label {
                FileLabel::Lookup(label) => label(path).unwrap_or_else(|| path.to_owned()),
                _ => path.to_owned(),
            };
            let display_path = match file_label {
                FileLabel::Override { path: source, label } if source.replace('\\', "/") == path.replace('\\', "/") => {
                    label.replace(['\n', '\r'], " ")
                }
                _ if matches!(status, FileChange::Renamed) => {
                    let old = label_path(file.old_path.as_deref().unwrap());
                    format!("{old} → {}", label_path(path))
                }
                _ => label_path(path),
            };
            let heading = presenter.fitted_file(
                row_width.inset(2),
                BlockId(file_id.clone()),
                status,
                &display_path,
                (!file.binary).then_some((added as u64, removed as u64)),
            )?;
            if link_sources && let Some(path) = &file.new_path {
                tree.push_action(heading, file_action(path, 1, false, layout));
            } else if include_prior {
                tree.push_action(heading, file_action(path, 1, true, layout));
            } else {
                tree.block.push(heading);
            }
            if file.hunk.is_empty() && file.line_ending_changes == 0 {
                let label = if file.binary {
                    forge_diff_view::file_header::binary_summary(None)
                } else {
                    "No textual diff".into()
                };
                tree.block.push(forge_diff_view::blocks::header(
                    BlockId(format!("{file_id}:empty")),
                    vec![TextChunk {
                        text: label,
                        capture: "ForgeMuted".into(),
                    }],
                    0,
                )?);
            }
            let navigation = (!include_prior)
                .then(|| forge_diff_view::navigation::FileNavigation::from_patch(file));
            for (hunk_index, hunk) in file.hunk.iter().enumerate() {
                let hunk_start = tree.block.len();
                let hunk_id = format!("{file_id}:hunk:{hunk_index}");
                let (group, rows) = forge_diff_view::presentation::patch_rows(hunk);
                tree.block
                    .push(presenter.hunk(BlockId(hunk_id.clone()), group.counts)?);
                for (batch_index, rows) in rows.chunks(128).enumerate() {
                    let mut block = presenter.rows(
                        BlockId(format!("{hunk_id}:rows:{batch_index}")),
                        rows,
                        &group,
                        None,
                        None,
                    )?;
                    if let Some(navigation) = &navigation {
                        navigation.attach(&mut block, rows);
                    }
                    if link_sources {
                        tree.link_rows(&mut block, rows, file, layout, include_prior);
                    }
                    tree.block.push(block);
                }
                tree.fold(hunk_start, &hunk_id, false);
            }
            tree.fold(file_start, &file_id, true);
        }
        tree.fold(0, id, false);
        Ok(tree)
    }

    fn link_rows(
        &mut self,
        block: &mut BufferBlock,
        rows: &[forge_diff::DisplayRow],
        file: &forge_diff::patch::PatchFile<'_>,
        layout: PatchLayout<'_>,
        include_prior: bool,
    ) {
        for (row_index, row) in rows.iter().enumerate() {
            let location = if let (Some(path), Some(line)) = (
                &file.new_path,
                row.new_coordinate().map(|coordinate| coordinate.line),
            ) {
                Some((path, line, false))
            } else if include_prior {
                file.old_path
                    .as_ref()
                    .zip(row.old_coordinate().map(|coordinate| coordinate.line))
                    .map(|(path, line)| (path, line, true))
            } else {
                None
            };
            if let Some((path, line, baseline)) = location {
                let target = TargetId(format!("{}:row:{row_index}", block.id.0));
                block.metadata.target.push(TargetRange {
                    id: target.clone(),
                    range: TextRange {
                        start: TextPosition {
                            row: row_index,
                            column: 0,
                        },
                        end: TextPosition {
                            row: row_index + 1,
                            column: 0,
                        },
                    },
                });
                self.action.insert(target, file_action(path, line + 1, baseline, layout));
            }
        }
    }

    fn fold(&mut self, start: usize, id: &str, expand_children: bool) {
        let end = block_end(self.block.last().expect("change heading exists"));
        forge_diff_view::presentation::DiffPresenter::fold(
            &mut self.block[start],
            FoldId(id.into()),
            end,
            forge_diff_view::presentation::FoldPolicy {
                closed: true,
                collapse_children: start == 0,
                expand_children,
            },
        );
        self.block[start].metadata.node = Some(forge_buffer::node::NodeState::new(
            FoldId(id.into()),
            if start == 0 {
                forge_buffer::node::NodeKind::Changes
            } else if expand_children {
                forge_buffer::node::NodeKind::File
            } else {
                forge_buffer::node::NodeKind::Hunk
            },
            forge_buffer::node::NodeDisplay::Heading,
        ));
        if start == 0 || expand_children {
            blocks::fold_marker(&mut self.block[start]);
        }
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

/// Get the stable file row ID inside a patch.
pub fn file_identity(root: &str, path: &str) -> String {
    format!("{root}:file:{}:{path}", path.len())
}

/// Format a folded file-change summary with styled addition and deletion counts.
pub fn summary_heading(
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
pub fn whole_block(block: &BufferBlock) -> TextRange {
    TextRange {
        start: TextPosition { row: 0, column: 0 },
        end: TextPosition {
            row: block.text.row_count(),
            column: 0,
        },
    }
}

fn patch_action(text: &str, syntax: bool) -> TranscriptAction {
    TranscriptAction::Diff {
        source: DiffSource::Patch {
            text: Arc::new(text.to_owned()),
            checkpoint: None,
        },
        syntax,
    }
}

fn file_action(
    path: &str,
    line: usize,
    previous: bool,
    layout: PatchLayout<'_>,
) -> TranscriptAction {
    match layout {
        PatchLayout::Declaration { revision, document } => {
            let captured_baseline = previous && revision.baseline_paths.contains(path);
            TranscriptAction::Declaration {
                plan_id: revision.plan_id.clone(),
                revision: if previous && revision.revision > 1 && !captured_baseline {
                    revision.revision - 1
                } else {
                    revision.revision
                },
                baseline: captured_baseline || (previous && revision.revision == 1),
                path: path.to_owned(),
                line,
                document,
            }
        }
        PatchLayout::Files | PatchLayout::Verification => TranscriptAction::File {
            path: path.to_owned(),
            line,
            column: None,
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
