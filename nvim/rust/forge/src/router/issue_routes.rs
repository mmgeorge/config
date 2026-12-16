use std::{path::PathBuf, time::Duration};

use super::reply;
use crate::error::Result;
use forge_buffer::edit::RegionEdit;
use forge_buffer::{
    identity::{DocumentId, RegionId, ViewId},
    input::DocumentInput,
    width::WidthProfile,
};
use forge_github::{
    issue_store::IssueStore,
    model::GithubRepositoryId,
    remote::{ChoiceField, IssueDetailRequest, ProjectChange},
};
use forge_protocol::message::{Request, Response};
use serde::Deserialize;

use crate::runtime::ForgeRuntime;

#[derive(Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
enum IssueRequest {
    ConversationHead {
        repository: GithubRepositoryId,
        number: u64,
    },
    UploadImage {
        repository: GithubRepositoryId,
        path: PathBuf,
        digest: String,
    },
    Projects {
        repository: GithubRepositoryId,
        number: u64,
    },
    ProjectChange {
        repository: GithubRepositoryId,
        change: ProjectChange,
    },
    Choices {
        repository: GithubRepositoryId,
        field: ChoiceField,
    },
    Open {
        document: DocumentId,
        database: PathBuf,
        repository: GithubRepositoryId,
        number: u64,
    },
    Preview {
        document: DocumentId,
        database: PathBuf,
        repository: GithubRepositoryId,
        number: u64,
        updated_at: Option<String>,
        width: WidthProfile,
    },
    Snapshot {
        document: DocumentId,
    },
    Save {
        document: DocumentId,
        region: Option<RegionId>,
        #[serde(default)]
        capture: Vec<RegionEdit>,
    },
    Reply {
        document: DocumentId,
        comment_id: Option<u64>,
        body: String,
        operation_id: String,
    },
    Refresh {
        document: DocumentId,
    },
    View {
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
    },
    CloseView {
        document: DocumentId,
        view: ViewId,
    },
    Act {
        input: DocumentInput,
    },
    Resolve {
        document: DocumentId,
        operation_id: String,
        resolution: forge_github::review_mutation::RecoveryResolution,
    },
    Close {
        document: DocumentId,
    },
}

pub(super) async fn route(host: &ForgeRuntime, request: Request) -> Result<Response> {
    Ok(match request.decode_params()? {
        IssueRequest::ConversationHead { repository, number } => Response::success(
            request.id,
            host.github_remote
                .conversation_head(&repository, number)
                .await?,
        )?,
        IssueRequest::UploadImage {
            repository,
            path,
            digest,
        } => Response::success(
            request.id,
            host.github_remote
                .upload_image(&repository, path, digest)
                .await?,
        )?,
        IssueRequest::Projects { repository, number } => Response::success(
            request.id,
            host.github_remote.projects(&repository, number).await?,
        )?,
        IssueRequest::ProjectChange { repository, change } => Response::success(
            request.id,
            host.github_remote
                .project_change(&repository, change)
                .await?,
        )?,
        IssueRequest::Choices { repository, field } => Response::success(
            request.id,
            host.github_remote
                .header_choices(&repository, field)
                .await?,
        )?,
        IssueRequest::Open {
            document,
            database,
            repository,
            number,
        } => {
            let store = issue_store(database, &repository)?;
            let remote = std::sync::Arc::clone(&host.github_remote);
            Response::success(
                request.id,
                host.issues
                    .open(document, store, repository, number, remote)
                    .await?,
            )?
        }
        IssueRequest::Preview {
            document,
            database,
            repository,
            number,
            updated_at,
            width,
        } => {
            let store = issue_store(database, &repository)?;
            let detail = IssueDetailRequest { repository, number };
            let remote = std::sync::Arc::clone(&host.github_remote);
            let snapshot = host
                .issues
                .preview(document, store, detail, updated_at, width, remote)
                .await?;
            Response::success(request.id, snapshot)?
        }
        IssueRequest::Snapshot { document } => {
            Response::success(request.id, host.issues.snapshot(&document).await?)?
        }
        IssueRequest::Save {
            document,
            capture,
            region,
        } => {
            let result = match region {
                Some(region) => host.issues.save_field(&document, region, capture).await?,
                None => host.issues.save(&document, capture).await?,
            };
            Response::success(request.id, result)?
        }
        IssueRequest::Reply {
            document,
            comment_id,
            body,
            operation_id,
        } => Response::success(
            request.id,
            host.issues
                .comment(&document, comment_id, body, operation_id)
                .await?,
        )?,
        IssueRequest::Refresh { document } => {
            Response::success(request.id, host.issues.refresh(&document).await?)?
        }
        IssueRequest::View {
            document,
            view,
            width,
        } => Response::success(request.id, host.issues.view(&document, view, width).await?)?,
        IssueRequest::CloseView { document, view } => {
            Response::success(request.id, host.issues.close_view(&document, &view).await?)?
        }
        IssueRequest::Act { input } => {
            Response::success(request.id, host.issues.act(input).await?)?
        }
        IssueRequest::Resolve {
            document,
            operation_id,
            resolution,
        } => Response::success(
            request.id,
            host.issues
                .resolve(&document, operation_id, resolution)
                .await?,
        )?,
        IssueRequest::Close { document } => Response::success(
            request.id,
            reply::Collected {
                collected: host.issues.close_collected(&document).await,
            },
        )?,
    })
}

/// Open the repository's issue cache with the same lock deadline for editors and previews.
fn issue_store(database: PathBuf, repository: &GithubRepositoryId) -> Result<IssueStore> {
    Ok(IssueStore::new(
        database,
        &repository.repository_name(),
        Duration::from_secs(1),
    )?)
}
