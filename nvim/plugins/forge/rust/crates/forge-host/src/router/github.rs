use forge_github::{
    comment::{CommentOperation, CommentTarget},
    metadata::MetadataRequest,
    pull_request::PullRequestRequest,
};
use std::path::PathBuf;

use super::reply;
use crate::error::Result;
use forge_github::model::GithubRepositoryId;
use forge_github::recovery::RecoveryResource;
use forge_github::remote::{GithubRemote, PendingReviewExpected};
use forge_github::review_mutation::{RecoveryResolution, ReviewMutationRequest};
use forge_github_documents::draft::DraftFields;
use forge_protocol::message::Response;
use serde::Deserialize;

pub(crate) enum GithubRoute {
    ActorGet,
    RepositoryMetadata,
    Comment,
    PullRequest,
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

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct MetadataParams {
    cache_directory: PathBuf,
    request: MetadataRequest,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct CommentParams {
    target: CommentTarget,
    request: CommentOperation,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct PullRequestParams {
    request: PullRequestRequest,
}

pub(super) async fn route(
    github: &forge_github::service::GithubService,
    remote: &std::sync::Arc<forge_github::remote::GithubClient>,
    repositories: &forge_git::store::RepositoryStore,
    operation: GithubRoute,
    mut request: forge_protocol::message::Request,
) -> Result<Response> {
    Ok(match operation {
        GithubRoute::RepositoryMetadata => {
            let params: MetadataParams = request.take_params()?;
            let remote = std::sync::Arc::clone(remote);
            let metadata = github
                .metadata(remote, params.cache_directory, params.request)
                .await?;
            Response::success(request.id, metadata)?
        }
        GithubRoute::Comment => {
            let params: CommentParams = request.take_params()?;
            let remote = std::sync::Arc::clone(remote);
            let result = github
                .comment(remote, params.target, params.request)
                .await?;
            Response::success(request.id, result)?
        }
        GithubRoute::PullRequest => {
            let params: PullRequestParams = request.take_params()?;
            let remote = std::sync::Arc::clone(remote);
            let result = github.pull_request(remote, params.request).await?;
            Response::success(request.id, result)?
        }

        GithubRoute::PullRequestCreationContext => {
            let params: CreationContextParams = request.decode_params()?;
            Response::success(request.id, remote.creation_context(params.directory).await?)?
        }
        GithubRoute::PullRequestCreationPrepare => {
            let params: CreationPrepareParams = request.decode_params()?;
            Response::success(
                request.id,
                forge_github::pull_request::PullRequestEdit::prepare(
                    repositories,
                    params.directory,
                    params.base_commit,
                    params.head_commit,
                )
                .await?,
            )?
        }
        GithubRoute::NotificationAction => {
            let params = request.decode_params()?;
            let remote = std::sync::Arc::clone(remote);
            Response::success(
                request.id,
                github.notification_action(remote, params).await?,
            )?
        }
        GithubRoute::NotificationList => {
            let params: NotificationPageParams = request.decode_params()?;
            let remote = std::sync::Arc::clone(remote);
            Response::success(
                request.id,
                github
                    .notification_page(params.directory, remote, params.request)
                    .await?,
            )?
        }
        GithubRoute::ReviewSubmissionContext => {
            let params: ReviewSubmissionContextParams = request.decode_params()?;
            let remote = std::sync::Arc::clone(remote);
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
            let remote = std::sync::Arc::clone(remote);
            Response::success(request.id, remote.read_actor(params.repository).await?)?
        }
        GithubRoute::ReviewMutate => {
            let params: ReviewMutateParams = request.decode_params()?;
            let remote = std::sync::Arc::clone(remote);
            Response::success(
                request.id,
                github.review_mutation(remote, params.request).await?,
            )?
        }
        GithubRoute::RecoveryInspect => {
            let params: RecoveryInspectParams = request.decode_params()?;
            Response::success(request.id, github.recovery_inspect(params.resource).await?)?
        }
        GithubRoute::RecoveryResolve => {
            let params: RecoveryResolveParams = request.decode_params()?;
            let remote = std::sync::Arc::clone(remote);
            Response::success(
                request.id,
                github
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
            github
                .recovery_acknowledge(params.resource, params.operation_id)
                .await?;
            Response::success(request.id, reply::Acknowledged { acknowledged: true })?
        }
        GithubRoute::RecoveryDraftSettle => {
            let params: RecoverySettleDraftParams = request.decode_params()?;
            github
                .recovery_settle_draft(params.resource, params.operation_id, params.draft)
                .await?;
            Response::success(request.id, reply::Acknowledged { acknowledged: true })?
        }
        GithubRoute::ReviewDraftGet => {
            let params: RecoveryInspectParams = request.decode_params()?;
            Response::success(
                request.id,
                github
                    .review_draft::<forge_github_documents::review::ReviewFields>(params.resource)
                    .await?,
            )?
        }
        GithubRoute::ReviewDraftSave => {
            let params: ReviewDraftWriteParams = request.decode_params()?;
            github
                .review_draft_write(params.resource, params.draft)
                .await?;
            Response::success(request.id, reply::Saved { saved: true })?
        }
    })
}
