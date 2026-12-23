use super::{reply, send_completed_result};
use crate::error::{Context, Result};
use base64::{Engine, engine::general_purpose::STANDARD};
use forge_buffer::identity::DocumentId;
use forge_protocol::{
    message::{Request, Response},
    outbound::MessageSender,
};
use serde::Deserialize;
use std::path::PathBuf;

pub(crate) enum Route {
    TextInitialize,
    EditorPreferences,
    HarperSettings,
    TextCorrect,
    RepositorySourceDocument,
}

#[derive(Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
enum SourceRequest {
    BeforeAfter {
        document: DocumentId,
        directory: PathBuf,
        #[serde(default)]
        hide_rename_references: bool,
    },
    Open {
        document: DocumentId,
        workspace: PathBuf,
        revision: String,
        path: String,
    },
    Demand {
        input: forge_buffer::input::DocumentInput,
    },
    Snapshot {
        document: DocumentId,
    },
    CloseView {
        document: DocumentId,
        view: forge_buffer::identity::ViewId,
    },
    Close {
        document: DocumentId,
    },
}

pub(super) async fn route(
    operation: Route,
    text: &forge_spelling::TextCorrectionService,
    sources: &forge_source_view::source_document::SourceDocumentService,
    mut request: Request,
    sink: &MessageSender,
) -> Result<()> {
    match operation {
        Route::TextInitialize => {
            let params: forge_spelling::contract::InitializeRequest = request.take_params()?;
            let result = text.initialize(params).await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::EditorPreferences => {
            #[derive(serde::Deserialize)]
            struct Request {
                paths: Vec<std::path::PathBuf>,
            }
            let params: Request = request.take_params()?;
            let result = tokio::task::spawn_blocking(move || {
                forge_harness::settings::PortableSettings::editor_preferences(params.paths)
            })
            .await??;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::HarperSettings => {
            let params: forge_harness::harper_settings::Request = request.take_params()?;
            let result = tokio::task::spawn_blocking(move || params.apply()).await??;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::TextCorrect => {
            let params: forge_spelling::contract::CorrectRequest = request.take_params()?;
            let result = text.correct(params).await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::RepositorySourceDocument => {
            let params: SourceRequest = request.take_params()?;
            let response = match params {
                SourceRequest::BeforeAfter {
                    document,
                    directory,
                    hide_rename_references,
                } => Response::success(
                    request.id,
                    sources
                        .open_before_after(document, directory, hide_rename_references)
                        .await?,
                )?,
                SourceRequest::Open {
                    document,
                    workspace,
                    revision,
                    path,
                } => {
                    let path = STANDARD
                        .decode(path)
                        .context("source path is not valid base64")?;
                    Response::success(
                        request.id,
                        sources.open(document, workspace, revision, path).await?,
                    )?
                }
                SourceRequest::Demand { input } => {
                    Response::success(request.id, sources.demand(input).await?)?
                }
                SourceRequest::Snapshot { document } => {
                    Response::success(request.id, sources.snapshot_state(&document).await?)?
                }
                SourceRequest::CloseView { document, view } => {
                    sources.close_view(&document, &view).await?;
                    Response::success(request.id, reply::Closed { closed: true })?
                }
                SourceRequest::Close { document } => Response::success(
                    request.id,
                    reply::Closed {
                        closed: sources.close_collected(&document).await,
                    },
                )?,
            };
            sink.send_response(response).await?;
        }
    }
    Ok(())
}
