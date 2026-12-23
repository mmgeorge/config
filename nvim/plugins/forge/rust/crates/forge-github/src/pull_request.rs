use std::{path::PathBuf, sync::Arc};

use forge_git::store::RepositoryStore;

use crate::error::{Context, Result, ensure};
use serde::{Deserialize, Serialize};

use crate::model::GithubRepositoryId;
use crate::queue::{RemoteCompletion, RemoteOperation};
use crate::remote::{GithubRemote, RemoteFailure};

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

    async fn prepare_fields(
        title: String,
        template: PathBuf,
    ) -> Result<Self> {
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

    fn matches(&self, observed: &PullRequestState) -> bool {
        self.title
            .as_ref()
            .is_none_or(|title| observed.title.as_ref() == Some(title))
            && self
                .body
                .as_ref()
                .is_none_or(|body| observed.body.as_ref() == Some(body))
    }

    pub(crate) fn retained_bytes(&self) -> usize {
        self.title.as_ref().map_or(0, String::capacity)
            + self.body.as_ref().map_or(0, String::capacity)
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

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum PullRequestMutation {
    Close,
    Reopen,
    Draft,
    Ready,
    Edit(Box<PullRequestEdit>),
}

/// A write failure is rejected only when the implementation proves it did not take effect.
#[derive(Debug)]
pub enum PullRequestMutationOutcome {
    Confirmed(PullRequestState),
    Rejected(RemoteFailure),
    Uncertain(RemoteFailure),
}

#[derive(Clone, Debug, Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
pub enum PullRequestOperation {
    Transition { desired: DesiredPullRequestState },
    Edit { edit: PullRequestEdit },
    Reconcile,
    ReconcileEdit { edit: PullRequestEdit },
}

#[derive(Clone, Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct PullRequestRequest {
    pub target: PullRequestTarget,
    pub request: PullRequestOperation,
}

#[derive(Clone, Copy, Debug, Serialize, Eq, PartialEq)]
#[serde(rename_all = "snake_case")]
pub enum PullRequestOutcome {
    Confirmed,
    Rejected,
    OutcomeUnknown,
    Reconciled,
}

/// Final observation or an explicit unresolved outcome. Unknown writes expose no current state.
#[derive(Debug, Serialize)]
pub struct PullRequestResult {
    pub ok: bool,
    pub outcome: PullRequestOutcome,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub state: Option<PullRequestLifecycle>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub is_draft: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub message: Option<String>,
    /// Equality of every submitted field with observed values, absent for lifecycle requests.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub matches_submission: Option<bool>,
    /// Exact remote fields returned by reconciliation for feature-owned saved baselines.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub text: Option<PullRequestEdit>,
}

impl PullRequestResult {
    /// Project an edit or reviewer receipt into the save outcome observed by the review document.
    pub fn from_field_receipt(phase: &crate::recovery::RecoveryPhase) -> Self {
        use crate::recovery::RecoveryPhase;
        let (outcome, message, result) = match phase {
            RecoveryPhase::Confirmed { result } => {
                (PullRequestOutcome::Confirmed, None, Some(result))
            }
            RecoveryPhase::Rejected { diagnostic } => {
                (PullRequestOutcome::Rejected, Some(diagnostic.clone()), None)
            }
            RecoveryPhase::OutcomeUnknown { diagnostic } => (
                PullRequestOutcome::OutcomeUnknown,
                Some(diagnostic.clone()),
                None,
            ),
            _ => (
                PullRequestOutcome::OutcomeUnknown,
                Some("remote settlement remains unresolved".into()),
                None,
            ),
        };
        let state = match result {
            Some(crate::remote::ReviewReceipt::PullRequest(state)) => Some(state),
            _ => None,
        };
        let confirmed = outcome == PullRequestOutcome::Confirmed;
        Self {
            ok: confirmed,
            outcome,
            message,
            state: state.map(|receipt| receipt.state),
            is_draft: state.map(|receipt| receipt.is_draft),
            matches_submission: confirmed.then_some(true),
            text: None,
        }
    }
}

/// Reads truth and applies one text edit or at most two lifecycle transitions under one owner.
///
/// Reconciliation performs no mutation. A failed or malformed write is never retried, and an
/// uncertain result prevents later writes until a separate successful reconciliation request.
pub(crate) async fn run_pull_request(
    remote: Arc<dyn GithubRemote>,
    request: PullRequestRequest,
    mut operation: RemoteOperation,
) -> Result<PullRequestResult> {
    let edit = match &request.request {
        PullRequestOperation::Edit { edit } | PullRequestOperation::ReconcileEdit { edit } => {
            Some(edit)
        }
        _ => None,
    };
    let include_text = edit.is_some() || matches!(request.request, PullRequestOperation::Reconcile);
    let mut observed = remote
        .read_pull_request(request.target.clone(), include_text)
        .await?;
    observed.validate(&request.target)?;
    if include_text {
        ensure!(
            observed.title.is_some() && observed.body.is_some(),
            "GitHub PR read omitted editable text"
        );
    }
    if matches!(
        request.request,
        PullRequestOperation::Reconcile | PullRequestOperation::ReconcileEdit { .. }
    ) {
        operation.complete(RemoteCompletion::Reconciled)?;
        return Ok(observation(observed, PullRequestOutcome::Reconciled, edit));
    }
    if observed.state == PullRequestLifecycle::Merged && edit.is_none() {
        operation.complete(RemoteCompletion::Unchanged)?;
        let mut result = observation(observed, PullRequestOutcome::Rejected, edit);
        result.message = Some("A merged pull request cannot change lifecycle state".into());
        return Ok(result);
    }
    for _ in 0..2 {
        let next = match &request.request {
            PullRequestOperation::Transition { desired } => next_transition(&observed, *desired),
            PullRequestOperation::Edit { edit } if !edit.matches(&observed) => {
                Some(PullRequestMutation::Edit(Box::new(edit.clone())))
            }
            _ => None,
        };
        let Some(mutation) = next else {
            operation.complete(RemoteCompletion::Confirmed)?;
            return Ok(observation(observed, PullRequestOutcome::Confirmed, edit));
        };
        operation.begin_mutation()?;
        match remote
            .mutate_pull_request(request.target.clone(), mutation.clone())
            .await
        {
            PullRequestMutationOutcome::Confirmed(updated) => {
                if updated.validate(&request.target).is_err()
                    || !confirms_transition(&updated, &mutation)
                {
                    operation.complete(RemoteCompletion::Uncertain)?;
                    return Ok(uncertain(
                        "GitHub mutation returned an inconsistent pull request state".into(),
                    ));
                }
                observed = updated;
            }
            PullRequestMutationOutcome::Rejected(failure) => {
                operation.complete(RemoteCompletion::Confirmed)?;
                let mut result = observation(observed, PullRequestOutcome::Rejected, edit);
                result.message = Some(failure.to_string());
                return Ok(result);
            }
            PullRequestMutationOutcome::Uncertain(failure) => {
                operation.complete(RemoteCompletion::Uncertain)?;
                return Ok(uncertain(failure.to_string()));
            }
        }
    }
    if let PullRequestOperation::Transition { desired } = request.request {
        ensure!(
            next_transition(&observed, desired).is_none(),
            "GitHub state transition did not converge"
        );
    }
    operation.complete(RemoteCompletion::Confirmed)?;
    Ok(observation(observed, PullRequestOutcome::Confirmed, edit))
}

fn next_transition(
    observed: &PullRequestState,
    desired: DesiredPullRequestState,
) -> Option<PullRequestMutation> {
    match desired {
        DesiredPullRequestState::Closed if observed.state != PullRequestLifecycle::Closed => {
            Some(PullRequestMutation::Close)
        }
        DesiredPullRequestState::Closed => None,
        _ if observed.state == PullRequestLifecycle::Closed => Some(PullRequestMutation::Reopen),
        DesiredPullRequestState::Draft if !observed.is_draft => Some(PullRequestMutation::Draft),
        DesiredPullRequestState::Open if observed.is_draft => Some(PullRequestMutation::Ready),
        _ => None,
    }
}

fn confirms_transition(observed: &PullRequestState, mutation: &PullRequestMutation) -> bool {
    match mutation {
        PullRequestMutation::Close => observed.state == PullRequestLifecycle::Closed,
        PullRequestMutation::Reopen => observed.state == PullRequestLifecycle::Open,
        PullRequestMutation::Draft => {
            observed.state == PullRequestLifecycle::Open && observed.is_draft
        }
        PullRequestMutation::Ready => {
            observed.state == PullRequestLifecycle::Open && !observed.is_draft
        }
        PullRequestMutation::Edit(edit) => edit.matches(observed),
    }
}

fn observation(
    observed: PullRequestState,
    outcome: PullRequestOutcome,
    edit: Option<&PullRequestEdit>,
) -> PullRequestResult {
    PullRequestResult {
        ok: outcome != PullRequestOutcome::Rejected,
        outcome,
        state: Some(observed.state),
        is_draft: Some(observed.is_draft),
        message: None,
        matches_submission: edit.map(|edit| edit.matches(&observed)),
        text: (outcome == PullRequestOutcome::Reconciled).then_some(PullRequestEdit {
            title: observed.title,
            body: observed.body,
        }),
    }
}

fn uncertain(message: String) -> PullRequestResult {
    PullRequestResult {
        ok: false,
        outcome: PullRequestOutcome::OutcomeUnknown,
        state: None,
        is_draft: None,
        message: Some(message),
        matches_submission: None,
        text: None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_git::test_support::{
        init_repository, stage_and_commit, write_commit, write_index_tree,
    };

    #[tokio::test]
    async fn draft_preparation_reads_first_commit_line_and_optional_template() -> Result<()> {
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
    async fn draft_preparation_rejects_unchanged_and_conflicting_comparisons() -> Result<()> {
        let directory = tempfile::tempdir()?;
        let root = directory.path();
        init_repository(root);
        let file = root.join("file.txt");
        std::fs::write(&file, "base")?;
        let base = stage_and_commit(root, &["file.txt"], "Base");
        std::fs::write(&file, "head")?;
        let head = stage_and_commit(root, &["file.txt"], "Head");
        let repositories = forge_git::store::RepositoryStore::default();
        let prepare = |base, head| {
            PullRequestEdit::prepare(
                &repositories,
                root.to_owned(),
                base,
                head,
            )
        };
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
