use std::path::PathBuf;

use forge_git::store::RepositoryStore;

use crate::error::{Context, Result, ensure};
use serde::{Deserialize, Serialize};

use crate::model::GithubRepositoryId;
use crate::remote::RemoteError;

/// Expected PR identity, validated again against remote truth before a transition.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
#[serde(deny_unknown_fields)]
pub struct PullRequestTarget {
    pub repository: GithubRepositoryId,
    pub number: u64,
    pub node_id: String,
}

impl PullRequestTarget {
    pub fn validate(&self) -> Result<()> {
        ensure!(
            self.number > 0 && self.number <= i32::MAX as u64,
            "invalid GitHub pull request number"
        );
        ensure!(
            !self.node_id.is_empty()
                && self.node_id.len() <= 256
                && self.node_id.bytes().all(|byte| byte.is_ascii_graphic()),
            "invalid GitHub pull request node identity"
        );
        Ok(())
    }
}

#[derive(Clone, Copy, Debug, Deserialize, Serialize, Eq, PartialEq)]
#[serde(rename_all = "UPPERCASE")]
pub enum PullRequestLifecycle {
    Open,
    Closed,
    Merged,
}

#[derive(Clone, Copy, Debug, Deserialize, Serialize, Eq, PartialEq)]
#[serde(rename_all = "UPPERCASE")]
pub enum DesiredPullRequestState {
    Open,
    Closed,
    Draft,
}

/// Remote lifecycle observation bound to one node and repository number.
#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
pub struct PullRequestState {
    #[serde(rename = "id")]
    pub node_id: String,
    pub number: u64,
    pub state: PullRequestLifecycle,
    #[serde(rename = "isDraft")]
    pub is_draft: bool,
    /// Title selected by edit or reconciliation reads, absent from lifecycle-only observations.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub title: Option<String>,
    /// Raw body selected by edit or reconciliation reads, without Markdown normalization.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub body: Option<String>,
}

/// Submitted fields. None leaves a field unchanged, while an empty body clears it.
#[derive(Clone, Debug, Deserialize, Serialize, Eq, PartialEq)]
#[serde(deny_unknown_fields)]
pub struct PullRequestEdit {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub title: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub body: Option<String>,
}

impl PullRequestEdit {
    /// Prepare the title and optional template for a new pull request.
    pub async fn prepare(
        repositories: &RepositoryStore,
        directory: PathBuf,
        base_commit: String,
        head_commit: String,
    ) -> Result<Self> {
        let repository = repositories
            .open(directory)
            .await?
            .context("PR preparation requires a Git worktree")?;
        let template = repository
            .identity
            .worktree_root
            .as_ref()
            .context("PR preparation requires a Git worktree")?
            .join(".forge/templates/pr.md");
        let title = forge_git::revision::comparison::pull_request_title(
            repositories,
            repository,
            base_commit,
            head_commit,
        )
        .await?;
        Self::prepare_fields(title, template).await
    }

    async fn prepare_fields(title: String, template: PathBuf) -> Result<Self> {
        let body = match tokio::fs::read_to_string(&template).await {
            Ok(body) => body,
            Err(failure) if failure.kind() == std::io::ErrorKind::NotFound => String::new(),
            Err(failure) => {
                return Err(failure)
                    .with_context(|| format!("Read PR template {}", template.display()));
            }
        };
        let fields = Self {
            title: Some(title),
            body: Some(body),
        };
        fields.validate()?;
        Ok(fields)
    }

    /// Validate submitted PR fields without changing their text.
    pub fn validate(&self) -> Result<()> {
        ensure!(
            self.title.is_some() || self.body.is_some(),
            "GitHub PR edit has no submitted fields"
        );
        if let Some(title) = &self.title {
            ensure!(
                !title.trim().is_empty() && !title.contains(['\r', '\n', '\0']),
                "invalid GitHub PR title"
            );
        }
        if let Some(body) = &self.body {
            ensure!(!body.contains('\0'), "GitHub PR body contains NUL");
        }
        Ok(())
    }
}

impl PullRequestState {
    pub fn validate(&self, target: &PullRequestTarget) -> Result<()> {
        ensure!(
            self.node_id == target.node_id && self.number == target.number,
            "GitHub returned a different pull request identity"
        );
        Ok(())
    }
}

/// Reject a write only when the implementation can prove the request made no change.
#[derive(Debug)]
pub enum PullRequestMutationOutcome {
    Confirmed(PullRequestState),
    Rejected(RemoteError),
    Uncertain(RemoteError),
}

#[derive(Clone, Copy, Debug, Serialize, Eq, PartialEq)]
#[serde(rename_all = "snake_case")]
pub enum PullRequestOutcome {
    Confirmed,
    Rejected,
    OutcomeUnknown,
}

/// Outcome of one submitted field edit, with its diagnostic when GitHub did not confirm it.
#[derive(Debug, Serialize)]
pub struct PullRequestResult {
    pub outcome: PullRequestOutcome,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub message: Option<String>,
}

impl PullRequestResult {
    /// Get the review document’s save outcome from an edit or reviewer receipt.
    pub fn from_field_receipt(phase: &crate::recovery::RecoveryPhase) -> Self {
        use crate::recovery::RecoveryPhase;
        let (outcome, message) = match phase {
            RecoveryPhase::Confirmed { .. } => (PullRequestOutcome::Confirmed, None),
            RecoveryPhase::Rejected { diagnostic } => {
                (PullRequestOutcome::Rejected, Some(diagnostic.clone()))
            }
            RecoveryPhase::OutcomeUnknown { diagnostic } => {
                (PullRequestOutcome::OutcomeUnknown, Some(diagnostic.clone()))
            }
            _ => (
                PullRequestOutcome::OutcomeUnknown,
                Some("remote settlement remains unresolved".into()),
            ),
        };
        Self { outcome, message }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_git::test_support::{
        init_repository, stage_and_commit, write_commit, write_index_tree,
    };

    #[tokio::test]
    async fn pull_request_draft_uses_first_commit_line_and_optional_template() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let root = directory.path();
        init_repository(root);
        let file = root.join("file.txt");
        std::fs::write(&file, "base")?;
        let base = stage_and_commit(root, &["file.txt"], "Base");
        std::fs::write(&file, "first")?;
        stage_and_commit(root, &["file.txt"], "First line\nContinuation\n\nBody");
        std::fs::write(&file, "second")?;
        let head = stage_and_commit(root, &["file.txt"], "Second commit");
        let templates = root.join(".forge/templates");
        std::fs::create_dir_all(&templates)?;
        let template = templates.join("pr.md");
        let body = "## Testing\n\n- [ ] Manual\n";
        std::fs::write(&template, body)?;
        assert_eq!(
            PullRequestEdit::prepare(
                &forge_git::store::RepositoryStore::default(),
                root.to_owned(),
                base.to_string(),
                head.to_string(),
            )
            .await?,
            PullRequestEdit {
                title: Some("First line".into()),
                body: Some(body.into())
            }
        );
        Ok(())
    }

    #[tokio::test]
    async fn missing_template_leaves_body_empty_but_invalid_utf8_fails() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let template = directory.path().join("pr.md");
        let fields = PullRequestEdit::prepare_fields("First line".into(), template.clone()).await?;
        assert_eq!(fields.body.as_deref(), Some(""));
        std::fs::write(&template, [0xff])?;
        let failure = PullRequestEdit::prepare_fields("First line".into(), template)
            .await
            .unwrap_err();
        assert!(failure.to_string().contains("Read PR template"));
        Ok(())
    }

    #[tokio::test]
    async fn pull_request_draft_rejects_unchanged_and_conflicting_comparisons() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let root = directory.path();
        init_repository(root);
        let file = root.join("file.txt");
        std::fs::write(&file, "base")?;
        let base = stage_and_commit(root, &["file.txt"], "Base");
        std::fs::write(&file, "head")?;
        let head = stage_and_commit(root, &["file.txt"], "Head");
        let repositories = forge_git::store::RepositoryStore::default();
        let prepare =
            |base, head| PullRequestEdit::prepare(&repositories, root.to_owned(), base, head);
        let failure = prepare(base.to_string(), base.to_string())
            .await
            .unwrap_err();
        assert_eq!(
            failure.to_string(),
            "No changes between the selected base and head"
        );
        std::fs::write(&file, "conflict")?;
        stage_and_commit(root, &["file.txt"], "Conflicting change");
        let divergent = write_commit(root, write_index_tree(root), &[base], "Divergent base");
        let failure = prepare(divergent.to_string(), head.to_string())
            .await
            .unwrap_err();
        assert_eq!(
            failure.to_string(),
            "Merge conflicts. Resolve them before creating the PR."
        );
        Ok(())
    }
}
