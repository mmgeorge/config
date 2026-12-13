use std::{path::PathBuf, time::Duration};

use super::reply;
use anyhow::Result;
use forge_buffer::edit::RegionEdit;
use forge_buffer::{
    identity::{DocumentId, ViewId},
    input::DocumentInput,
    width::WidthProfile,
};
use forge_github::{issue_store::IssueStore, model::GithubRepositoryId};
use forge_protocol::message::{Request, Response};
use serde::Deserialize;

use crate::runtime::ForgeRuntime;

#[derive(Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
enum IssueRequest {
    Open {
        document: DocumentId,
        database: PathBuf,
        repository: GithubRepositoryId,
        number: u64,
    },
    Snapshot {
        document: DocumentId,
    },
    Save {
        document: DocumentId,
        #[serde(default)]
        capture: Vec<RegionEdit>,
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
    Ok(match serde_json::from_value(request.params)? {
        IssueRequest::Open {
            document,
            database,
            repository,
            number,
        } => {
            let store = IssueStore::new(
                database,
                &repository.repository_name(),
                Duration::from_secs(1),
            )?;
            let remote = std::sync::Arc::clone(&host.github_remote);
            Response::success(
                request.id,
                host.issues
                    .open(document, store, repository, number, remote)
                    .await?,
            )?
        }
        IssueRequest::Snapshot { document } => {
            Response::success(request.id, host.issues.snapshot(&document).await?)?
        }
        IssueRequest::Save { document, capture } => {
            Response::success(request.id, host.issues.save(&document, capture).await?)?
        }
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
