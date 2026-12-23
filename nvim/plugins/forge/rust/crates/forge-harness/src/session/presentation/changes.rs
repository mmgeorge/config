use crate::session::presentation::saved_diff::DiffSource;
use std::collections::HashMap;
use std::sync::Arc;

use crate::error::Result;
use forge_buffer::block::{
    BlockAnchor, BufferBlock, Decoration, TargetRange, TextChunk, TextPosition, TextRange,
};
use forge_buffer::identity::{BlockId, FoldId, TargetId};
use forge_diff::patch::{PatchStats, UnifiedPatch};
use forge_diff_view::file_header::FileChange;

use super::projection::TranscriptAction;
use super::transcript::TranscriptRenderer;

/// Owns the folded presentation of one artifact or tool patch.
pub(crate) struct ChangeTree {
    pub block: Vec<BufferBlock>,
    pub action: HashMap<TargetId, TranscriptAction>,
}

/// Select the display label while retaining the original patch paths for actions.
#[derive(Clone, Copy)]
enum FileLabel<'a> {
    Override { path: &'a str, label: &'a str },
    SessionEdits(&'a str),
}

pub(super) fn file_identity(root: &str, path: &str) -> String {
    format!("{root}:file:{}:{path}", path.len())
}

fn file_action(
    path: &str,
    line: usize,
    previous: bool,
    declaration: Option<(&crate::session::DeclarationRevision, bool)>,
) -> TranscriptAction {
    match declaration {
        Some((declaration, document)) => TranscriptAction::Declaration {
            plan_id: declaration.plan_id.clone(),
            revision: if previous
                && declaration.revision > 1
                && !declaration.baseline_paths.contains(path)
            {
                declaration.revision - 1
            } else {
                declaration.revision
            },
            baseline: previous
                && (declaration.revision == 1 || declaration.baseline_paths.contains(path)),
            path: path.into(),
            line,
            document,
        },
        None => TranscriptAction::File {
            path: path.into(),
            line,
            column: None,
        },
    }
}

impl ChangeTree {
    /// Render one captured declaration change using the shared file and hunk projection.
    pub fn declaration(
        renderer: &TranscriptRenderer<'_>,
        id: &str,
        name: &str,
        patch: &str,
    ) -> Result<Self> {
        let mut tree = Self::render(renderer, id, name, "", patch, None, None)?;
        if tree.block.len() < 2 {
            return Ok(tree);
        }
        tree.block.remove(0);
        tree.action.clear();
        for block in &mut tree.block {
            block.metadata.target.clear();
        }
        let heading = &mut tree.block[0];
        let mut replacement = renderer.literal(heading.id.clone(), &format!("▸ {name}"), 2)?;
        replacement.metadata.fold = std::mem::take(&mut heading.metadata.fold);
        replacement.metadata.node = heading.metadata.node.take();
        TranscriptRenderer::fold_marker(&mut replacement);
        let target = TargetId(replacement.id.0.clone());
        replacement.metadata.target.push(TargetRange {
            id: target.clone(),
            range: whole_block(&replacement),
        });
        tree.action.insert(
            target,
            TranscriptAction::Diff {
                source: DiffSource::Patch {
                    text: Arc::new(patch.into()),
                    checkpoint: None,
                },
                syntax: true,
            },
        );
        tree.block[0] = replacement;
        Ok(tree)
    }

    /// Retain file and hunk rows under stable folds while preserving the raw patch action.
    pub fn render(
        renderer: &TranscriptRenderer<'_>,
        id: &str,
        label: &str,
        suffix: &str,
        text: &str,
        file_label: Option<(&str, &str)>,
        declaration: Option<(&crate::session::DeclarationRevision, bool)>,
    ) -> Result<Self> {
        Self::render_with_labels(
            renderer,
            id,
            label,
            suffix,
            text,
            file_label.map(|(path, label)| FileLabel::Override { path, label }),
            declaration,
        )
    }

    /// Render an operation in Edits with labels relative to its session's plan workspace.
    pub(super) fn render_edit(
        renderer: &TranscriptRenderer<'_>,
        id: &str,
        text: &str,
        session_id: &str,
    ) -> Result<Self> {
        Self::render_with_labels(
            renderer,
            id,
            "Changed",
            "",
            text,
            Some(FileLabel::SessionEdits(session_id)),
            None,
        )
    }

    fn render_with_labels(
        renderer: &TranscriptRenderer<'_>,
        id: &str,
        label: &str,
        suffix: &str,
        text: &str,
        file_label: Option<FileLabel<'_>>,
        declaration: Option<(&crate::session::DeclarationRevision, bool)>,
    ) -> Result<Self> {
        let mut tree = Self {
            block: Vec::new(),
            action: HashMap::new(),
        };
        let patch = match UnifiedPatch::parse(text) {
            Ok(patch) => patch,
            Err(error) => {
                let mut block = renderer.literal(
                    BlockId(id.into()),
                    &format!("◇ {label}: preview unavailable ({error}){suffix}"),
                    2,
                )?;
                TranscriptRenderer::heading_marker(&mut block, "ForgeText");
                tree.push_action(
                    block,
                    TranscriptAction::Diff {
                        source: DiffSource::Patch {
                            text: Arc::new(text.into()),
                            checkpoint: None,
                        },
                        syntax: false,
                    },
                )?;
                return Ok(tree);
            }
        };
        let patch = patch.display()?;
        if patch.file.is_empty() {
            return Ok(tree);
        }
        let unit = if declaration.is_some_and(|(_, document)| document) {
            "section"
        } else {
            "file"
        };
        let heading = summary_heading(
            renderer,
            BlockId(id.into()),
            label,
            unit,
            suffix,
            patch.stats(),
        )?;
        tree.push_action(
            heading,
            TranscriptAction::Diff {
                source: DiffSource::Patch {
                    text: Arc::new(text.into()),
                    checkpoint: None,
                },
                syntax: true,
            },
        )?;
        let presenter = forge_diff_view::presentation::DiffPresenter::new(Default::default());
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
            let label_path = |path: &str| {
                if let Some(FileLabel::SessionEdits(session_id)) = file_label
                    && let Some(label) =
                        crate::session::planning::authoring_edit_label(path, session_id)
                {
                    return label;
                }
                path.to_owned()
            };
            let display_path = match file_label {
                Some(FileLabel::Override {
                    path: source,
                    label,
                }) if source.replace('\\', "/") == path.replace('\\', "/") => {
                    label.replace(['\n', '\r'], " ")
                }
                _ if matches!(status, FileChange::Renamed) => {
                    let old = label_path(file.old_path.as_deref().unwrap());
                    format!("{old} → {}", label_path(path))
                }
                _ => label_path(path),
            };
            let heading = presenter.fitted_file(
                renderer.content_width(),
                BlockId(file_id.clone()),
                status,
                &display_path,
                (!file.binary).then_some((added as u64, removed as u64)),
            )?;
            if let Some(path) = &file.new_path {
                tree.push_action(heading, file_action(path, 1, false, declaration))?;
            } else if declaration.is_some() {
                tree.push_action(heading, file_action(path, 1, true, declaration))?;
            } else {
                tree.block.push(heading);
            }
            if file.hunk.is_empty() && file.line_ending_changes == 0 {
                let label = if file.binary {
                    forge_diff_view::file_header::binary_summary(None)
                } else {
                    "No textual diff".into()
                };
                tree.block.push(forge_diff_view::projection::header(
                    BlockId(format!("{file_id}:empty")),
                    vec![TextChunk {
                        text: label,
                        capture: "ForgeMuted".into(),
                    }],
                    0,
                )?);
            }
            let navigation = declaration
                .is_none()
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
                    for (row_index, row) in rows.iter().enumerate() {
                        let location = if let (Some(path), Some(line)) = (
                            &file.new_path,
                            row.new_coordinate().map(|coordinate| coordinate.line),
                        ) {
                            Some((path, line, false))
                        } else if declaration.is_some() {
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
                            tree.action
                                .insert(target, file_action(path, line + 1, baseline, declaration));
                        }
                    }
                    tree.block.push(block);
                }
                tree.fold(hunk_start, &hunk_id, false)?;
            }
            tree.fold(file_start, &file_id, true)?;
        }
        tree.fold(0, id, false)?;
        Ok(tree)
    }

    pub(super) fn push_action(
        &mut self,
        mut block: BufferBlock,
        action: TranscriptAction,
    ) -> Result<()> {
        let target = TargetId(block.id.0.clone());
        block.metadata.target.push(TargetRange {
            id: target.clone(),
            range: whole_block(&block),
        });
        self.action.insert(target, action);
        self.block.push(block);
        Ok(())
    }

    fn fold(&mut self, start: usize, id: &str, expand_children: bool) -> Result<()> {
        let last = self.block.last().expect("change heading exists");
        let end = BlockAnchor {
            block: last.id.clone(),
            position: TextPosition {
                row: last.text.row_count(),
                column: 0,
            },
        };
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
            TranscriptRenderer::fold_marker(&mut self.block[start]);
        }
        Ok(())
    }
}

pub(super) fn summary_heading(
    renderer: &TranscriptRenderer<'_>,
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
    let mut heading = renderer.literal(id, &summary, 2)?;
    TranscriptRenderer::heading_marker(&mut heading, "ForgeText");
    decorate_counts(&mut heading, additions, deletions);
    Ok(heading)
}

pub(super) fn whole_block(block: &BufferBlock) -> TextRange {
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
