use crate::error::{Context, Result, ensure};
use forge_buffer::input::DocumentInput;

use super::ReviewService;
use crate::review::{ReviewDocument, ReviewTarget, file::syntax_failures};

#[derive(Debug, serde::Serialize)]
pub struct ReviewActionResult {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub timing: Option<super::ReviewDiffTiming>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) diff_view: Option<forge_diff_view::view::DiffViewOptions>,
    pub patch: Vec<forge_buffer::patch::BufferPatch>,
    /// Inline comment anchors for targets supplied by the returned patches.
    #[serde(skip_serializing_if = "std::collections::BTreeMap::is_empty")]
    pub inline_anchor: std::collections::BTreeMap<
        forge_buffer::identity::TargetId,
        crate::comments::CommentAnchor,
    >,
    #[serde(rename = "effect")]
    pub command: Option<ReviewEditorCommand>,
    /// Why code this input loaded shows without highlighting.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub syntax_diagnostic: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) comment: Option<crate::review::ReviewCommentSnapshot>,
}

/// A command Neovim can run for a review input.
#[derive(Debug, serde::Serialize)]
pub struct ReviewEditorCommand {
    id: String,
    #[serde(flatten)]
    input: DocumentInput,
    #[serde(flatten)]
    pub operation: ReviewEditorOperation,
}

/// The payload for one editor operation.
#[derive(Debug, serde::Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum ReviewEditorOperation {
    OpenFile { path: String },
    OpenCommit { workspace: String, oid: String },
    ComposeComment,
    Browser { url: String },
}

impl ReviewEditorCommand {
    fn new(input: DocumentInput, operation: ReviewEditorOperation) -> Self {
        let action = match &operation {
            ReviewEditorOperation::OpenFile { .. } => "file",
            ReviewEditorOperation::OpenCommit { .. } => "commit",
            ReviewEditorOperation::ComposeComment => "compose_comment",
            ReviewEditorOperation::Browser { .. } => "browser",
        };
        Self {
            id: format!("review-{action}-{}", input.sequence.0),
            input,
            operation,
        }
    }
}

pub(super) async fn act(
    owner: std::sync::Arc<super::RetainedReview>,
    reviews: &ReviewService,
    input: DocumentInput,
    directory: std::path::PathBuf,
) -> Result<ReviewActionResult> {
    let (mut target, gap) = {
        let mut document = owner.document.lock().expect("review document poisoned");
        let target = capture_input(&mut document, &input)?;
        let gap = if matches!(target, ReviewTarget::SourceGap { .. }) {
            let block = document
                .buffer
                .as_ref()
                .and_then(|buffer| buffer.block(&input.block))
                .context("review gap disappeared")?;
            Some(forge_diff_view::view::action::gap_request(&input, block)?)
        } else {
            None
        };
        (target, gap)
    };
    if input.action == "open"
        && let ReviewTarget::FileDiff { path } | ReviewTarget::SourceSection { path, .. } =
            &target
    {
        target = ReviewTarget::WorkspaceFile { path: path.clone() };
    }
    let mut action_result = ReviewActionResult {
        timing: None,
        diff_view: None,
        patch: Vec::new(),
        inline_anchor: std::collections::BTreeMap::new(),
        command: None,
        syntax_diagnostic: None,
        comment: None,
    };
    if input.action == "expand"
        && !matches!(
            target,
            ReviewTarget::FileDiff { .. }
                | ReviewTarget::CommitDiff { .. }
                | ReviewTarget::FileMore { .. }
                | ReviewTarget::SourceSection { .. }
                | ReviewTarget::CommitSource { .. }
        )
    {
        return Ok(action_result);
    }
    match target {
        ReviewTarget::DiffView { action } => {
            let changed = super::file_view::change_diff_view(reviews, &input.document, action).await?;
            action_result.patch = changed.patch;
            action_result.diff_view = changed.options;
        }
        ReviewTarget::SourceGap { path, commit } => {
            let change = super::file::FileViewChange::Gap(gap.context("missing gap input")?);
            let patch = if let Some(commit) = commit {
                super::commit::change_commit_source(reviews, &input.document, commit, path, change)
                    .await?
            } else {
                super::file::change_file_view(reviews, &input.document, path, change)
                    .await?
                    .patch
            };
            action_result.patch.extend(patch);
        }
        ReviewTarget::SourceSection { path, identity } => {
            let result = super::file::change_file_view(reviews,
                    &input.document,
                    path,
                    super::file::FileViewChange::Declaration {
                        identity,
                        expanded: input.action != "source_collapse",
                    },
                )
                .await?;
            if let Some(patch) = result.patch {
                action_result.patch.push(patch);
            }
        }
        ReviewTarget::CommitSource {
            commit,
            path,
            declaration,
        } => {
            let change = match declaration {
                Some(identity) => super::file::FileViewChange::Declaration {
                    identity,
                    expanded: input.action != "source_collapse",
                },
                None => super::file::FileViewChange::Continuation,
            };
            if let Some(patch) = super::commit::change_commit_source(reviews, &input.document, commit, path, change)
                .await?
            {
                action_result.patch.push(patch);
            }
        }
        ReviewTarget::FileMore { path } => {
            if let Some(patch) = reviews.read_file_more(&input.document, path).await?.patch {
                action_result.patch.push(patch);
            }
        }
        ReviewTarget::FileDiff { path } => {
            let result = reviews.read_file(&input.document, directory, path).await?;
            action_result.syntax_diagnostic = syntax_failures([&result.file]);
            action_result.timing = result.timing;
            if let Some(patch) = result.patch {
                action_result.patch.push(patch);
            }
        }
        ReviewTarget::WorkspaceFile { path } => {
            let workspace = owner
                .workspace
                .as_ref()
                .context("review working-file target requires a captured workspace")?;
            let path = workspace_file_path(workspace, &path)?;
            action_result.command = Some(ReviewEditorCommand::new(
                input,
                ReviewEditorOperation::OpenFile { path },
            ));
        }
        ReviewTarget::CommitMessage { oid } => {
            ensure!(
                oid.len() == 40 && oid.bytes().all(|byte| byte.is_ascii_hexdigit()),
                "review commit target has an invalid object ID"
            );
            action_result.command = Some(ReviewEditorCommand::new(
                input,
                ReviewEditorOperation::OpenCommit {
                    workspace: directory.to_string_lossy().into_owned(),
                    oid,
                },
            ));
        }
        ReviewTarget::CommitDiff { oid, anchor } => {
            let result = reviews
                .read_commit_diff(&input.document, directory, oid, anchor)
                .await?;
            action_result.syntax_diagnostic = result.syntax_diagnostic;
            action_result.timing = result.timing;
            if let Some(patch) = result.patch {
                action_result.patch.push(patch);
            }
        }
        ReviewTarget::InlineComment { anchor } => {
            // New comments open the shared composer; nothing is drafted before the reviewer saves.
            anchor.validate()?;
            action_result.command = Some(ReviewEditorCommand::new(
                input,
                ReviewEditorOperation::ComposeComment,
            ));
        }
        ReviewTarget::Browser { url } => {
            validate_browser_url(&url)?;
            action_result.command = Some(ReviewEditorCommand::new(
                input,
                ReviewEditorOperation::Browser { url },
            ));
        }
        ReviewTarget::ConversationComment {
            node_id,
            database_id,
        } => {
            let pull_request = owner
                .document
                .lock()
                .expect("review document poisoned")
                .target
                .clone();
            let imported = reviews
                .comment(
                    &input.document,
                    vec![],
                    crate::review::ReviewCommentCommand::Load {
                        target: Box::new(forge_github::comment::CommentTarget {
                            pull_request,
                            node_id,
                            database_id,
                        }),
                    },
                )
                .await?;
            action_result.patch.extend(imported.patch);
            action_result.comment = Some(imported.snapshot);
        }
    }
    if !action_result.patch.is_empty() {
        let document = owner.document.lock().expect("review document poisoned");
        action_result.inline_anchor = super::document::inline_anchors(&document,
            action_result
                .patch
                .iter()
                .flat_map(|patch| &patch.metadata_edit)
                .flat_map(|edit| &edit.metadata.target)
                .map(|target| &target.id),
        );
    }
    Ok(action_result)
}

pub(super) fn capture_input(document: &mut ReviewDocument, input: &DocumentInput) -> Result<ReviewTarget> {
    input.validate()?;
    ensure!(input.document == document.id, "review input document changed");
    let buffer = document
        .buffer
        .as_ref()
        .context("review presentation is missing")?;
    ensure!(
        buffer.revision() == input.revision,
        "review input revision is stale"
    );
    ensure!(
        document.input
            .get(&input.view)
            .is_some_and(|previous| *previous < input.sequence),
        "review input view or sequence is stale"
    );
    let block = buffer
        .block(&input.block)
        .context("review input block disappeared")?;
    let row = block
        .text
        .row(input.position.row)
        .context("review input row disappeared")?;
    ensure!(
        row.is_char_boundary(input.position.column),
        "review input byte position is invalid"
    );
    if let Some(action) = forge_diff_view::view::DiffViewAction::from_command(&input.action) {
        document.input.insert(input.view.clone(), input.sequence);
        return Ok(ReviewTarget::DiffView { action });
    }
    if input.action.starts_with("source_gap:") {
        let target = document
            .rendered_targets
            .get(&forge_buffer::identity::TargetId(input.block.0.clone()))
            .filter(|target| matches!(target, ReviewTarget::SourceGap { .. }))
            .cloned()
            .context("review gap owner is missing")?;
        document.input.insert(input.view.clone(), input.sequence);
        return Ok(target);
    }
    if matches!(input.action.as_str(), "source_expand" | "source_collapse") {
        let owner = block
            .metadata
            .content_node
            .as_ref()
            .context("review source section is missing")?;
        let target = document
            .rendered_targets
            .get(&forge_buffer::identity::TargetId(owner.0.clone()))
            .filter(|target| {
                matches!(
                    target,
                    ReviewTarget::SourceSection { .. }
                        | ReviewTarget::CommitSource {
                            declaration: Some(_),
                            ..
                        }
                )
            })
            .cloned()
            .context("review source section is no longer retained")?;
        document.input.insert(input.view.clone(), input.sequence);
        return Ok(target);
    }
    if input.action == "edit_message" {
        let (prefix, _) = input
            .block
            .0
            .rsplit_once(':')
            .context("missing comment block")?;
        let identity = forge_buffer::identity::TargetId(format!("{prefix}:edit"));
        let target = document
            .rendered_targets
            .get(&identity)
            .filter(|target| matches!(target, ReviewTarget::ConversationComment { .. }))
            .cloned()
            .context("No editable GitHub comment on this row")?;
        document.input.insert(input.view.clone(), input.sequence);
        return Ok(target);
    }
    if input.action == "browse" {
        let selected = if let Some(target) = &input.target {
            ensure!(
                block.target_at(input.position) == Some(target),
                "review input target does not match captured position"
            );
            document.rendered_targets.get(target).cloned().or_else(|| {
                document.rendered_links
                    .get(&input.block)?
                    .iter()
                    .find(|link| &link.target == target)
                    .map(|link| ReviewTarget::Browser {
                        url: link.destination.clone(),
                    })
            })
        } else {
            None
        };
        let target = match selected {
            Some(target @ ReviewTarget::Browser { .. }) => target,
            _ => ReviewTarget::Browser {
                url: format!(
                    "https://{}/{}/pull/{}",
                    document.target.repository.hostname(),
                    document.target.repository.repository_name(),
                    document.target.number
                ),
            },
        };
        document.input.insert(input.view.clone(), input.sequence);
        return Ok(target);
    }
    let target = input
        .target
        .as_ref()
        .context("review input target is missing")?;
    ensure!(
        block.metadata.target.iter().any(|range| &range.id == target
            && range.range.start <= input.position
            && input.position < range.range.end),
        "review input target does not match captured position"
    );
    let selected = document
        .rendered_targets
        .get(target)
        .cloned()
        .or_else(|| {
            document.rendered_links
                .get(&input.block)?
                .iter()
                .find(|link| &link.target == target)
                .map(|link| ReviewTarget::Browser {
                    url: link.destination.clone(),
                })
        })
        .context("review input target is not retained")?;
    document.input.insert(input.view.clone(), input.sequence);
    Ok(selected)
}

fn workspace_file_path(workspace: &std::path::Path, relative: &str) -> Result<String> {
    ensure!(
        !relative.is_empty() && !relative.contains('\0'),
        "review working-file target has an invalid path"
    );
    let relative = std::path::Path::new(relative);
    ensure!(
        relative
            .components()
            .all(|component| matches!(component, std::path::Component::Normal(_))),
        "review working-file target escapes its captured workspace"
    );
    let path = workspace.join(relative);
    let bytes = path.as_os_str().as_encoded_bytes();
    ensure!(
        path.is_absolute() && !bytes.contains(&0),
        "review working-file path is invalid"
    );
    Ok(path.to_string_lossy().into_owned())
}

fn validate_browser_url(url: &str) -> Result<()> {
    let authority = url
        .strip_prefix("https://")
        .or_else(|| url.strip_prefix("http://"))
        .and_then(|remainder| remainder.split('/').next());
    ensure!(
        !url.contains(char::is_control) && authority.is_some_and(|authority| !authority.is_empty()),
        "review browser target has an invalid URL"
    );
    Ok(())
}
