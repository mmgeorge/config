use crate::error::{Context, Result, ensure};
use forge_buffer::identity::{DocumentId, InputSequence, ViewId};
use forge_buffer::input::DocumentInput;
use forge_buffer::width::WidthProfile;

use super::{ReviewMaterialization, ReviewService};
use crate::review::{ReviewDocument, ReviewTarget, section::ReviewThread};

#[derive(Debug, serde::Serialize)]
pub struct ReviewActionResult {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub timing: Option<super::ReviewDiffTiming>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub diff_view: Option<forge_diff_view::view::DiffViewOptions>,
    pub patch: Vec<forge_buffer::patch::BufferPatch>,
    /// Inline comment anchors for targets supplied by the returned patches.
    #[serde(skip_serializing_if = "std::collections::BTreeMap::is_empty")]
    pub inline_anchor: std::collections::BTreeMap<
        forge_buffer::identity::TargetId,
        crate::comments::CommentAnchor,
    >,
    #[serde(rename = "effect")]
    pub command: Option<ReviewEditorCommand>,
    pub diagnostic: Option<String>,
    pub refresh: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub comment: Option<crate::review::ReviewCommentSnapshot>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub choice: Option<Vec<ReviewActionChoice>>,
}

#[derive(Debug, serde::Serialize)]
pub struct ReviewActionChoice {
    pub key: &'static str,
    pub label: &'static str,
    pub value: &'static str,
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
    Notify { message: String, level: u8 },
    OpenFile { path: String },
    OpenCommit { workspace: String, oid: String },
    ComposeComment,
    ComposeReply,
    Browser { url: String },
    Cursor,
}

impl ReviewEditorCommand {
    fn new(input: DocumentInput, operation: ReviewEditorOperation) -> Self {
        let action = match &operation {
            ReviewEditorOperation::Notify { .. } => "lifecycle",
            ReviewEditorOperation::OpenFile { .. } => "file",
            ReviewEditorOperation::OpenCommit { .. } => "commit",
            ReviewEditorOperation::ComposeComment => "compose_comment",
            ReviewEditorOperation::ComposeReply => "compose_reply",
            ReviewEditorOperation::Browser { .. } => "browser",
            ReviewEditorOperation::Cursor => "comment",
        };
        Self {
            id: format!("review-{action}-{}", input.sequence.0),
            input,
            operation,
        }
    }
}

impl ReviewService {
    pub async fn act(
        &self,
        input: DocumentInput,
        directory: std::path::PathBuf,
    ) -> Result<ReviewActionResult> {
        ensure!(
            matches!(
                input.action.as_str(),
                "activate"
                    | "edit_message"
                    | "open"
                    | "browse"
                    | "expand"
                    | "toggle_visibility"
                    | "toggle_presentation"
                    | "toggle_context"
                    | "source_expand"
                    | "source_collapse"
                    | "lifecycle:draft"
                    | "lifecycle:open"
                    | "lifecycle:closed"
            ) || input.action.starts_with("source_gap:")
                || forge_diff_view::view::DiffViewAction::from_command(&input.action).is_some(),
            "unsupported review input action"
        );
        let owner = self.owner(&input.document)?;
        owner.validate_directory(&directory)?;
        let (mut target, gap) = {
            let mut document = owner.document.lock().expect("review document poisoned");
            let target = document.capture_input(&input)?;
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
            diagnostic: None,
            refresh: false,
            comment: None,
            choice: None,
        };
        ensure!(
            !input.action.starts_with("lifecycle:")
                || matches!(target, ReviewTarget::Lifecycle { .. }),
            "review lifecycle action requires its status target"
        );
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
                let changed = self.change_diff_view(&input.document, action).await?;
                action_result.patch = changed.patch;
                action_result.diff_view = changed.options;
            }
            ReviewTarget::SourceGap { path, commit } => {
                let change = super::file::FileViewChange::Gap(gap.context("missing gap input")?);
                let patch = if let Some(commit) = commit {
                    self.change_commit_source(&input.document, commit, path, change)
                        .await?
                } else {
                    self.change_file_view(&input.document, path, change)
                        .await?
                        .patch
                };
                action_result.patch.extend(patch);
            }
            ReviewTarget::SourceSection { path, identity } => {
                let result = self
                    .change_file_view(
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
                if let Some(patch) = self
                    .change_commit_source(&input.document, commit, path, change)
                    .await?
                {
                    action_result.patch.push(patch);
                }
            }
            ReviewTarget::Lifecycle { available } => {
                if matches!(input.action.as_str(), "activate" | "open") {
                    action_result.choice = Some(available.into_iter().map(lifecycle_choice).collect());
                    return Ok(action_result);
                }
                let desired = available
                    .into_iter()
                    .find(|desired| lifecycle_choice(*desired).value == input.action)
                    .context("review lifecycle choice is no longer available")?;
                let result = self.transition(&input.document, desired).await?;
                let (message, level) = if result.fresh_required {
                    ("Pull request lifecycle outcome is unknown. Resolve or reconcile it before another transition.".into(), 3)
                } else if let Some(lifecycle) = result.lifecycle {
                    (
                        format!("Pull request lifecycle is {}", lifecycle.label()),
                        2,
                    )
                } else {
                    ("Pull request lifecycle change was rejected.".into(), 3)
                };
                action_result.command = Some(ReviewEditorCommand::new(
                    input,
                    ReviewEditorOperation::Notify { message, level },
                ));
                action_result.refresh = true;
            }
            ReviewTarget::FileMore { path } => {
                if let Some(patch) = self.read_file_more(&input.document, path).await?.patch {
                    action_result.patch.push(patch);
                }
            }
            ReviewTarget::FileDiff { path } => {
                let result = self.read_file(&input.document, directory, path).await?;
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
                let result = self
                    .read_commit_diff(&input.document, directory, oid, anchor)
                    .await?;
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
                let imported = self
                    .comment(
                        &input.document,
                        vec![],
                        crate::review::ReviewCommentCommand::Load {
                            target: Box::new(forge_github::comment::CommentTarget {
                                pull_request,
                                kind: forge_github::comment::CommentKind::IssueComment,
                                node_id,
                                database_id,
                            }),
                            anchor: None,
                        },
                    )
                    .await?;
                action_result.patch.extend(imported.patch);
                action_result.comment = Some(imported.snapshot);
            }
            ReviewTarget::ThreadComment {
                thread,
                comment,
                reply,
            } => {
                let imported = self
                    .comment(
                        &input.document,
                        vec![],
                        crate::review::ReviewCommentCommand::LoadThreadComment {
                            thread_node_id: thread,
                            comment_node_id: comment,
                        },
                    )
                    .await?;
                if let Some(patch) = imported.patch {
                    action_result.patch.push(patch);
                }
                let selected = imported.snapshot;
                action_result.comment = Some(selected.clone());
                if reply {
                    action_result.command = Some(ReviewEditorCommand::new(
                        input,
                        ReviewEditorOperation::ComposeReply,
                    ));
                    return Ok(action_result);
                }
                let document = owner.document.lock().expect("review document poisoned");
                if document.input.get(&input.view) == Some(&input.sequence) {
                    let buffer = document
                        .buffer
                        .as_ref()
                        .context("review presentation disappeared")?;
                    let block =
                        forge_buffer::identity::BlockId(format!("region:{}", selected.region.0));
                    if buffer.block(&block).is_some() {
                        let mut input = input;
                        input.revision = buffer.revision();
                        input.block = block;
                        input.position = forge_buffer::block::TextPosition { row: 0, column: 0 };
                        input.target = None;
                        action_result.command = Some(ReviewEditorCommand::new(
                            input,
                            ReviewEditorOperation::Cursor,
                        ));
                    }
                }
            }
            ReviewTarget::ThreadMore { thread, cursor } => {
                let result = self
                    .read_thread(
                        &input.document,
                        directory,
                        owner.remote.clone(),
                        thread,
                        Some(cursor),
                    )
                    .await?;
                if let Some(patch) = result.patch {
                    action_result.patch.push(patch);
                }
            }
        }
        if !action_result.patch.is_empty() {
            let document = owner.document.lock().expect("review document poisoned");
            action_result.inline_anchor = document.inline_anchors(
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

    pub async fn view(
        &self,
        identity: &DocumentId,
        view: ViewId,
        width: WidthProfile,
    ) -> Result<Option<ReviewMaterialization>> {
        let owner = self.owner(identity)?;
        let width = {
            let mut document = owner.document.lock().expect("review document poisoned");
            let changed = document.views.open(view.clone(), width)?;
            document.input.entry(view).or_insert(InputSequence(0));
            if !changed {
                return Ok(None);
            }
            document
                .views
                .profile()
                .cloned()
                .context("review width owner is missing")?
        };
        self.materialize(identity, width).await.map(Some)
    }

    pub async fn close_view(
        &self,
        identity: &DocumentId,
        view: &ViewId,
    ) -> Result<Option<ReviewMaterialization>> {
        let owner = self.owner(identity)?;
        let width = {
            let mut document = owner.document.lock().expect("review document poisoned");
            document.input.remove(view);
            if !document.views.close(view) {
                return Ok(None);
            }
            document.views.profile().cloned()
        };
        match width {
            Some(width) => self.materialize(identity, width).await.map(Some),
            None => Ok(None),
        }
    }
}

fn lifecycle_choice(
    desired: forge_github::pull_request::DesiredPullRequestState,
) -> ReviewActionChoice {
    use forge_github::pull_request::DesiredPullRequestState;
    match desired {
        DesiredPullRequestState::Draft => ReviewActionChoice {
            key: "d",
            label: "DRAFT",
            value: "lifecycle:draft",
        },
        DesiredPullRequestState::Open => ReviewActionChoice {
            key: "o",
            label: "OPEN",
            value: "lifecycle:open",
        },
        DesiredPullRequestState::Closed => ReviewActionChoice {
            key: "c",
            label: "CLOSED",
            value: "lifecycle:closed",
        },
    }
}

impl ReviewDocument {
    pub(super) fn capture_input(&mut self, input: &DocumentInput) -> Result<ReviewTarget> {
        input.validate()?;
        ensure!(input.document == self.id, "review input document changed");
        let buffer = self
            .buffer
            .as_ref()
            .context("review presentation is missing")?;
        ensure!(
            buffer.revision() == input.revision,
            "review input revision is stale"
        );
        ensure!(
            self.input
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
            self.input.insert(input.view.clone(), input.sequence);
            return Ok(ReviewTarget::DiffView { action });
        }
        if input.action.starts_with("source_gap:") {
            let target = self
                .rendered_targets
                .get(&forge_buffer::identity::TargetId(input.block.0.clone()))
                .filter(|target| matches!(target, ReviewTarget::SourceGap { .. }))
                .cloned()
                .context("review gap owner is missing")?;
            self.input.insert(input.view.clone(), input.sequence);
            return Ok(target);
        }
        if matches!(input.action.as_str(), "source_expand" | "source_collapse") {
            let owner = block
                .metadata
                .content_node
                .as_ref()
                .context("review source section is missing")?;
            let target = self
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
            self.input.insert(input.view.clone(), input.sequence);
            return Ok(target);
        }
        if input.action == "edit_message" {
            let (prefix, _) = input
                .block
                .0
                .rsplit_once(':')
                .context("missing comment block")?;
            let identity = forge_buffer::identity::TargetId(format!("{prefix}:edit"));
            let target = self
                .rendered_targets
                .get(&identity)
                .filter(|target| {
                    matches!(
                        target,
                        ReviewTarget::ConversationComment { .. }
                            | ReviewTarget::ThreadComment { reply: false, .. }
                    )
                })
                .cloned()
                .context("No editable GitHub comment on this row")?;
            self.input.insert(input.view.clone(), input.sequence);
            return Ok(target);
        }
        if input.action == "browse" {
            let selected = if let Some(target) = &input.target {
                ensure!(
                    block.target_at(input.position) == Some(target),
                    "review input target does not match captured position"
                );
                self.rendered_targets.get(target).cloned().or_else(|| {
                    self.rendered_links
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
                        self.target.repository.hostname(),
                        self.target.repository.repository_name(),
                        self.target.number
                    ),
                },
            };
            self.input.insert(input.view.clone(), input.sequence);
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
        let selected = self
            .rendered_targets
            .get(target)
            .cloned()
            .or_else(|| {
                self.rendered_links
                    .get(&input.block)?
                    .iter()
                    .find(|link| &link.target == target)
                    .map(|link| ReviewTarget::Browser {
                        url: link.destination.clone(),
                    })
            })
            .context("review input target is not retained")?;
        match &selected {
            ReviewTarget::ThreadComment {
                thread,
                comment,
                reply,
            } => {
                let thread = self.retained_thread(thread)?;
                let member = thread
                    .comment
                    .iter()
                    .find(|member| member.node_id == *comment)
                    .context("review input comment is no longer retained")?;
                ensure!(
                    if *reply {
                        thread.can_reply
                    } else {
                        member.viewer_did_author
                    },
                    "review input comment permission changed"
                );
            }
            ReviewTarget::ThreadMore { thread, cursor } => {
                ensure!(
                    self.retained_thread(thread)?.next_cursor.as_ref() == Some(cursor),
                    "review input continuation is stale"
                );
            }
            ReviewTarget::ConversationComment { .. }
            | ReviewTarget::FileDiff { .. }
            | ReviewTarget::FileMore { .. }
            | ReviewTarget::WorkspaceFile { .. }
            | ReviewTarget::CommitMessage { .. }
            | ReviewTarget::CommitDiff { .. }
            | ReviewTarget::InlineComment { .. }
            | ReviewTarget::Lifecycle { .. }
            | ReviewTarget::DiffView { .. }
            | ReviewTarget::SourceGap { .. }
            | ReviewTarget::SourceSection { .. }
            | ReviewTarget::CommitSource { .. }
            | ReviewTarget::Browser { .. } => {}
        }
        self.input.insert(input.view.clone(), input.sequence);
        Ok(selected)
    }

    fn retained_thread(&self, identity: &str) -> Result<&ReviewThread> {
        self.section
            .get(&super::ReviewSectionKind::Threads)
            .and_then(|section| {
                section
                    .item
                    .iter()
                    .filter_map(|item| item.thread.as_deref())
                    .find(|thread| thread.node_id == identity)
            })
            .context("review input thread is no longer retained")
    }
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
