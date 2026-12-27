use std::path::PathBuf;

use super::reply;
use crate::error::Result;
use forge_github::metadata::MetadataRequest;
use forge_github::model::GithubRepositoryId;
use forge_github::recovery::RecoveryResource;
use forge_github::remote::GithubRemote;
use forge_github::review_mutation::{
    RecoveryResolution, ReviewCreationRequest, ReviewMutationRequest,
};
use forge_github_view::draft::DraftFields;
use forge_protocol::message::Response;
use serde::Deserialize;

pub(crate) enum GithubRoute {
    ActorGet,
    RepositoryMetadata,
    PullRequestCreationContext,
    PullRequestCreationPrepare,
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
struct NotificationPageParams {
    directory: PathBuf,
    request: forge_github::notification::NotificationReadRequest,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ActorParams {
    repository: GithubRepositoryId,
}

/// Require a distinct field for new intent. An incomplete capture must fail decoding.
#[derive(Deserialize)]
#[serde(untagged, deny_unknown_fields)]
enum ReviewMutateParams {
    Captured { request: ReviewMutationRequest },
    Creation { creation: ReviewCreationRequest },
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RecoveryInspectParams {
    resource: RecoveryResource,
}

#[derive(Deserialize)]
#[serde(untagged, deny_unknown_fields)]
enum RecoveryResolveParams {
    Captured {
        resource: RecoveryResource,
        operation_id: String,
        resolution: RecoveryResolution,
    },
    Creation {
        resource: RecoveryResource,
        operation_id: String,
        decision: CreationDecision,
    },
}

#[derive(Deserialize)]
#[serde(untagged, deny_unknown_fields)]
enum CreationDecision {
    Resolve(RecoveryResolution),
    Retry { resolution: SettlementAction },
}

#[derive(Deserialize)]
#[serde(rename_all = "snake_case")]
enum SettlementAction {
    RetrySettlement,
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
        GithubRoute::ActorGet => {
            let params: ActorParams = request.decode_params()?;
            let remote = std::sync::Arc::clone(remote);
            Response::success(request.id, remote.read_actor(params.repository).await?)?
        }
        GithubRoute::ReviewMutate => {
            let params: ReviewMutateParams = request.decode_params()?;
            let remote = std::sync::Arc::clone(remote);
            match params {
                ReviewMutateParams::Captured { request: capture } => {
                    Response::success(request.id, github.review_mutation(remote, capture).await?)?
                }
                ReviewMutateParams::Creation { creation } => Response::success(
                    request.id,
                    github
                        .create_review_item::<forge_github_view::review::ReviewFields>(remote, creation)
                        .await?,
                )?,
            }
        }
        GithubRoute::RecoveryInspect => {
            let params: RecoveryInspectParams = request.decode_params()?;
            Response::success(request.id, github.recovery_inspect(params.resource).await?)?
        }
        GithubRoute::RecoveryResolve => {
            let params: RecoveryResolveParams = request.decode_params()?;
            let remote = std::sync::Arc::clone(remote);
            let record = match params {
                RecoveryResolveParams::Captured { resource, operation_id, resolution } => {
                    github.recovery_resolve(remote, resource, operation_id, resolution).await?
                }
                RecoveryResolveParams::Creation { resource, operation_id, decision } => {
                    let resolution = match decision {
                        CreationDecision::Resolve(resolution) => Some(resolution),
                        CreationDecision::Retry { resolution: SettlementAction::RetrySettlement } => None,
                    };
                    github
                        .recover_review_creation::<forge_github_view::review::ReviewFields>(
                            remote, resource, operation_id, resolution,
                        )
                        .await?
                }
            };
            Response::success(request.id, record)?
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
                    .review_draft::<forge_github_view::review::ReviewFields>(params.resource)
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
