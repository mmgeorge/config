use std::path::PathBuf;

use super::reply;
use crate::error::{Context, Result};
use forge_github::model::GithubRepositoryId;
use forge_github::recovery::RecoveryResource;
use forge_github::remote::{GithubRemote, PendingReviewExpected};
use forge_github::review_mutation::{RecoveryResolution, ReviewMutationRequest};
use forge_github_review::review::DraftFields;
use forge_protocol::message::Response;
use serde::Deserialize;

use crate::runtime::ForgeRuntime;

pub(crate) enum GithubRoute {
    ActorGet,
    PullRequestCreationContext,
    PullRequestCreationPrepare,
    ReviewSubmissionContext,
    NotificationList,
    NotificationAction,
    ReviewMutate,
    RecoveryInspect,
    RecoveryResolve,
    RecoveryAcknowledge,
    RecoveryDraftSettle,
    ReviewDraftGet,
    ReviewDraftSave,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct CreationContextParams {
    directory: PathBuf,
}

#[derive(Deserialize, serde::Serialize)]
#[serde(deny_unknown_fields)]
struct CreationPrepareParams {
    directory: PathBuf,
    base_commit: String,
    head_commit: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewSubmissionContextParams {
    repository: GithubRepositoryId,
    number: u64,
    pending_review_id: Option<u64>,
    expected: Vec<PendingReviewExpected>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct NotificationPageParams {
    directory: PathBuf,
    request: forge_github::notification::NotificationReadRequest,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ActorParams {
    repository: GithubRepositoryId,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewMutateParams {
    request: ReviewMutationRequest,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RecoveryInspectParams {
    resource: RecoveryResource,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RecoveryResolveParams {
    resource: RecoveryResource,
    operation_id: String,
    resolution: RecoveryResolution,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RecoveryAcknowledgeParams {
    resource: RecoveryResource,
    operation_id: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RecoverySettleDraftParams {
    resource: RecoveryResource,
    operation_id: String,
    draft: DraftFields,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewDraftWriteParams {
    resource: RecoveryResource,
    draft: DraftFields,
}

async fn prepare_pull_request(
    repositories: &forge_git::store::RepositoryStore,
    params: CreationPrepareParams,
) -> Result<forge_github::pull_request::PullRequestEdit> {
    let repository = repositories
        .open(params.directory)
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
        params.base_commit,
        params.head_commit,
    )
    .await?;
    prepare_fields(title, template).await
}

async fn prepare_fields(
    title: String,
    template: PathBuf,
) -> Result<forge_github::pull_request::PullRequestEdit> {
    let body = match tokio::fs::read_to_string(&template).await {
        Ok(body) => body,
        Err(failure) if failure.kind() == std::io::ErrorKind::NotFound => String::new(),
        Err(failure) => {
            return Err(failure)
                .with_context(|| format!("Read PR template {}", template.display()));
        }
    };
    let fields = forge_github::pull_request::PullRequestEdit {
        title: Some(title),
        body: Some(body),
    };
    fields.validate()?;
    Ok(fields)
}

pub(super) async fn route(
    host: &ForgeRuntime,
    operation: GithubRoute,
    request: forge_protocol::message::Request,
) -> Result<Response> {
    Ok(match operation {
        GithubRoute::PullRequestCreationContext => {
            let params: CreationContextParams = request.decode_params()?;
            Response::success(
                request.id,
                host.github_remote
                    .creation_context(params.directory)
                    .await?,
            )?
        }
        GithubRoute::PullRequestCreationPrepare => {
            let params: CreationPrepareParams = request.decode_params()?;
            Response::success(
                request.id,
                prepare_pull_request(&host.repositories, params).await?,
            )?
        }
        GithubRoute::NotificationAction => {
            let params = request.decode_params()?;
            let remote = std::sync::Arc::clone(&host.github_remote);
            Response::success(
                request.id,
                host.github.notification_action(remote, params).await?,
            )?
        }
        GithubRoute::NotificationList => {
            let params: NotificationPageParams = request.decode_params()?;
            let remote = std::sync::Arc::clone(&host.github_remote);
            Response::success(
                request.id,
                host.github
                    .notification_page(params.directory, remote, params.request)
                    .await?,
            )?
        }
        GithubRoute::ReviewSubmissionContext => {
            let params: ReviewSubmissionContextParams = request.decode_params()?;
            let remote = std::sync::Arc::clone(&host.github_remote);
            Response::success(
                request.id,
                remote
                    .submission_context(
                        params.repository,
                        params.number,
                        params.pending_review_id,
                        params.expected,
                    )
                    .await?,
            )?
        }
        GithubRoute::ActorGet => {
            let params: ActorParams = request.decode_params()?;
            let remote = std::sync::Arc::clone(&host.github_remote);
            Response::success(request.id, remote.read_actor(params.repository).await?)?
        }
        GithubRoute::ReviewMutate => {
            let params: ReviewMutateParams = request.decode_params()?;
            let remote = std::sync::Arc::clone(&host.github_remote);
            Response::success(
                request.id,
                host.github.review_mutation(remote, params.request).await?,
            )?
        }
        GithubRoute::RecoveryInspect => {
            let params: RecoveryInspectParams = request.decode_params()?;
            Response::success(
                request.id,
                host.github.recovery_inspect(params.resource).await?,
            )?
        }
        GithubRoute::RecoveryResolve => {
            let params: RecoveryResolveParams = request.decode_params()?;
            let remote = std::sync::Arc::clone(&host.github_remote);
            Response::success(
                request.id,
                host.github
                    .recovery_resolve(
                        remote,
                        params.resource,
                        params.operation_id,
                        params.resolution,
                    )
                    .await?,
            )?
        }
        GithubRoute::RecoveryAcknowledge => {
            let params: RecoveryAcknowledgeParams = request.decode_params()?;
            host.github
                .recovery_acknowledge(params.resource, params.operation_id)
                .await?;
            Response::success(request.id, reply::Acknowledged { acknowledged: true })?
        }
        GithubRoute::RecoveryDraftSettle => {
            let params: RecoverySettleDraftParams = request.decode_params()?;
            host.github
                .recovery_settle_draft(params.resource, params.operation_id, params.draft)
                .await?;
            Response::success(request.id, reply::Acknowledged { acknowledged: true })?
        }
        GithubRoute::ReviewDraftGet => {
            let params: RecoveryInspectParams = request.decode_params()?;
            Response::success(
                request.id,
                host.github
                    .review_draft::<forge_github_review::review::ReviewFields>(params.resource)
                    .await?,
            )?
        }
        GithubRoute::ReviewDraftSave => {
            let params: ReviewDraftWriteParams = request.decode_params()?;
            host.github
                .review_draft_write(params.resource, params.draft)
                .await?;
            Response::success(request.id, reply::Saved { saved: true })?
        }
    })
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
            prepare_pull_request(
                &forge_git::store::RepositoryStore::default(),
                CreationPrepareParams {
                    directory: root.to_owned(),
                    base_commit: base.to_string(),
                    head_commit: head.to_string(),
                },
            )
            .await?,
            forge_github::pull_request::PullRequestEdit {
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
        let fields = prepare_fields("First line".into(), template.clone()).await?;
        assert_eq!(fields.body.as_deref(), Some(""));
        std::fs::write(&template, [0xff])?;
        let failure = prepare_fields("First line".into(), template)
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
            prepare_pull_request(
                &repositories,
                CreationPrepareParams {
                    directory: root.to_owned(),
                    base_commit: base,
                    head_commit: head,
                },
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
