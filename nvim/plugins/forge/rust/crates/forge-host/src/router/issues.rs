use forge_github::{
    service::IssueOperation,
    sync::{SyncProgress, SyncRequest},
};
use forge_protocol::{
    contract::RequestEventName,
    message::{Message, RequestEvent},
    outbound::MessageSender,
};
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
    remote::{ChoiceField, IssueDetailRequest, ProjectChange, ProjectChangeResult},
    service::{ProjectEdit, ProjectEditMode, ProjectEditOutcome},
};
use forge_protocol::message::{Request, Response};
use serde::Deserialize;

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
        number: Option<u64>,
        baseline: Option<forge_github::remote::projects::FieldValue>,
        #[serde(default)]
        mode: ProjectEditMode,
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
        summary: Option<Box<forge_github::model::IssueDetail>>,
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

pub(crate) enum Route {
    Document,
    Get,
    Sync,
    List,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct IssueDetailParams {
    database: PathBuf,
    request: IssueDetailRequest,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct IssueSyncRequest {
    database: PathBuf,
    request: SyncRequest,
    #[serde(default)]
    progress: bool,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct IssueListParams {
    database: PathBuf,
    repo: String,
    request: IssueOperation,
}

pub(super) async fn route(
    issues: &forge_github_documents::issues::issue_service::IssueDocumentService,
    github: &forge_github::service::GithubService,
    remote: &std::sync::Arc<forge_github::remote::GithubClient>,
    route: Route,
    mut request: Request,
    sink: &MessageSender,
) -> Result<Response> {
    Ok(match route {
        Route::Document => document(issues, github, remote, request).await?,
        Route::Get => {
            let params: IssueDetailParams = request.take_params()?;
            let store = issue_store(
                params.database,
                &params.request.repository.repository_name(),
            )?;
            let remote = std::sync::Arc::clone(remote);
            let detail = github.fetch_detail(remote, store, params.request).await?;
            Response::success(request.id, detail)?
        }
        Route::Sync => {
            let params: IssueSyncRequest = request.take_params()?;
            let store = issue_store(
                params.database,
                &params.request.repository.repository_name(),
            )?;
            let remote = std::sync::Arc::clone(remote);
            let (sender, mut progress) = tokio::sync::watch::channel(SyncProgress::default());
            let mut observing = params.progress;
            let sync = github.sync(remote, store, params.request, observing.then_some(sender));
            tokio::pin!(sync);
            let result = loop {
                tokio::select! {
                    biased;
                    result = &mut sync => break result?,
                    changed = progress.changed(), if observing => {
                        if changed.is_err() { observing = false; continue; }
                        let update = progress.borrow_and_update().clone();
                        sink.send_progress(Message::RequestEvent(RequestEvent::new(
                            request.id,
                            RequestEventName::GithubIssueSyncProgress,
                            update,
                        )?))?;
                    }
                }
            };
            Response::success(request.id, result)?
        }
        Route::List => {
            let params: IssueListParams = request.take_params()?;
            let store = issue_store(params.database, &params.repo)?;
            let result = github.execute(store, params.request).await?;
            Response::success(request.id, result)?
        }
    })
}

async fn document(
    issues: &forge_github_documents::issues::issue_service::IssueDocumentService,
    github: &forge_github::service::GithubService,
    remote: &std::sync::Arc<forge_github::remote::GithubClient>,
    request: Request,
) -> Result<Response> {
    Ok(match request.decode_params()? {
        IssueRequest::ConversationHead { repository, number } => Response::success(
            request.id,
            remote.conversation_head(&repository, number).await?,
        )?,
        IssueRequest::UploadImage {
            repository,
            path,
            digest,
        } => Response::success(
            request.id,
            remote.upload_image(&repository, path, digest).await?,
        )?,
        IssueRequest::Projects { repository, number } => Response::success(
            request.id,
            github.projects(remote.clone(), repository, number).await?,
        )?,
        IssueRequest::ProjectChange {
            repository,
            number,
            baseline,
            mode,
            change,
        } => {
            let edit = ProjectEdit {
                change,
                baseline,
                mode,
            };
            match github
                .project_edit(remote.clone(), repository, number, edit)
                .await
            {
                Ok(ProjectEditOutcome::Applied { item_id }) => {
                    Response::success(request.id, ProjectChangeResult { item_id })?
                }
                Ok(ProjectEditOutcome::Unchanged) => Response::failure(
                    request.id,
                    "project_change_unchanged",
                    "Original project state still present",
                ),
                Ok(ProjectEditOutcome::Conflict) => Response::failure(
                    request.id,
                    "project_change_conflict",
                    "GitHub project state changed",
                ),
                Err(error) if mode == ProjectEditMode::Apply && error.is_not_started() => {
                    Response::failure(request.id, "project_change_not_started", error.to_string())
                }
                Err(error) => return Err(error.into()),
            }
        }
        IssueRequest::Choices { repository, field } => {
            Response::success(request.id, remote.header_choices(&repository, field).await?)?
        }
        IssueRequest::Open {
            document,
            database,
            repository,
            number,
        } => {
            let store = issue_store(database, &repository.repository_name())?;
            let remote = std::sync::Arc::clone(remote);
            Response::success(
                request.id,
                issues
                    .open(document, store, repository, number, remote)
                    .await?,
            )?
        }
        IssueRequest::Preview {
            document,
            database,
            repository,
            number,
            summary,
            width,
        } => {
            let store = issue_store(database, &repository.repository_name())?;
            let detail = IssueDetailRequest { repository, number };
            let snapshot = issues
                .preview(document, store, detail, summary.map(|item| *item), width)
                .await?;
            Response::success(request.id, snapshot)?
        }
        IssueRequest::Snapshot { document } => {
            Response::success(request.id, issues.snapshot(&document).await?)?
        }
        IssueRequest::Save {
            document,
            capture,
            region,
        } => {
            let result = match region {
                Some(region) => issues.save_field(&document, region, capture).await?,
                None => issues.save(&document, capture).await?,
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
            issues
                .comment(&document, comment_id, body, operation_id)
                .await?,
        )?,
        IssueRequest::Refresh { document } => {
            Response::success(request.id, issues.refresh(&document).await?)?
        }
        IssueRequest::View {
            document,
            view,
            width,
        } => Response::success(request.id, issues.view(&document, view, width).await?)?,
        IssueRequest::CloseView { document, view } => {
            Response::success(request.id, issues.close_view(&document, &view).await?)?
        }
        IssueRequest::Act { input } => Response::success(request.id, issues.act(input).await?)?,
        IssueRequest::Resolve {
            document,
            operation_id,
            resolution,
        } => Response::success(
            request.id,
            issues.resolve(&document, operation_id, resolution).await?,
        )?,
        IssueRequest::Close { document } => Response::success(
            request.id,
            reply::Collected {
                collected: issues.close_collected(&document).await,
            },
        )?,
    })
}

/// Open the repository's issue cache with the same lock deadline for editors and previews.
fn issue_store(database: PathBuf, repository: &str) -> Result<IssueStore> {
    Ok(IssueStore::new(
        database,
        repository,
        Duration::from_secs(1),
    )?)
}
