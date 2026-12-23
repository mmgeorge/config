use std::path::PathBuf;

use super::reply;
use crate::error::Result;
use forge_buffer::{
    identity::{DocumentId, ViewId},
    input::DocumentInput,
    width::WidthProfile,
};
use forge_protocol::message::{Request, Response};
use serde::{Deserialize, Serialize};

use crate::runtime::ForgeRuntime;

#[derive(Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
enum WalkthroughRequest {
    Open {
        document: DocumentId,
        workspace: PathBuf,
        inventory: Option<bool>,
    },
    Snapshot {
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
    Change {
        input: DocumentInput,
        document: DocumentId,
        annotation_document: DocumentId,
        review: Option<bool>,
    },
    AnnotationSource {
        document: DocumentId,
        input: DocumentInput,
    },
    ReviewInput {
        document: DocumentId,
        input: DocumentInput,
    },
    AnnotationSnapshot {
        document: DocumentId,
        annotation: DocumentId,
    },
    AnnotationView {
        document: DocumentId,
        annotation: DocumentId,
        view: ViewId,
        width: WidthProfile,
    },
    AnnotationCloseView {
        document: DocumentId,
        annotation: DocumentId,
        view: ViewId,
    },
    AnnotationClose {
        document: DocumentId,
        annotation: DocumentId,
    },
    Close {
        document: DocumentId,
    },
}

#[derive(Serialize)]
struct WalkthroughSource {
    #[serde(flatten)]
    source: forge_source_view::source_document::SourceOpen,
    annotation: forge_buffer::patch::BufferSnapshot,
    source_row: usize,
    stale: bool,
    review: bool,
    review_diff_view: Option<forge_diff_view::view::DiffViewOptions>,
}

pub(super) async fn route(host: &ForgeRuntime, request: Request) -> Result<Response> {
    Ok(match request.decode_params()? {
        WalkthroughRequest::Open {
            document,
            workspace,
            inventory,
        } => Response::success(
            request.id,
            host.walkthrough
                .open(document, workspace, inventory.unwrap_or(true))
                .await?,
        )?,
        WalkthroughRequest::Snapshot { document } => {
            Response::success(request.id, host.walkthrough.snapshot(&document)?)?
        }
        WalkthroughRequest::View {
            document,
            view,
            width,
        } => Response::success(request.id, host.walkthrough.view(&document, view, width)?)?,
        WalkthroughRequest::CloseView { document, view } => {
            Response::success(request.id, host.walkthrough.close_view(&document, &view)?)?
        }
        WalkthroughRequest::Change {
            input,
            document,
            annotation_document,
            review,
        } => {
            let parent = input.document.clone();
            let mut change = host
                .walkthrough
                .resolve_change(input.clone(), annotation_document.clone())
                .await?;
            if review.unwrap_or(false)
                && let Err(failure) = host
                    .walkthrough
                    .project_review(
                        &input,
                        &annotation_document,
                        &mut change,
                        &host.diff,
                        &host.syntax,
                    )
                    .await
            {
                if let Err(cleanup) = host
                    .walkthrough
                    .close_annotation(&parent, &annotation_document)
                {
                    return Err(crate::HostError::combine(failure.into(), cleanup.into()));
                }
                return Err(failure.into());
            }
            let source = match host
                .sources
                .open_version(document, change.path, change.source)
                .await
            {
                Ok(source) => source,
                Err(failure) => {
                    if let Err(cleanup) = host
                        .walkthrough
                        .close_annotation(&parent, &annotation_document)
                    {
                        return Err(crate::HostError::combine(failure.into(), cleanup.into()));
                    }
                    return Err(failure.into());
                }
            };
            Response::success(
                request.id,
                WalkthroughSource {
                    review_diff_view: if review.unwrap_or(false) {
                        Some(
                            host.walkthrough
                                .review_snapshot(&parent, &annotation_document)?
                                .diff_view,
                        )
                    } else {
                        None
                    },
                    source,
                    annotation: change.annotation,
                    source_row: change.row,
                    stale: change.stale,
                    review: review.unwrap_or(false),
                },
            )?
        }
        WalkthroughRequest::AnnotationSource { document, input } => Response::success(
            request.id,
            reply::AnnotationSource {
                source_row: host.walkthrough.annotation_source(&document, input)?,
            },
        )?,
        WalkthroughRequest::ReviewInput { document, input } => Response::success(
            request.id,
            host.walkthrough
                .review_input(&document, input, &host.syntax)
                .await?,
        )?,
        WalkthroughRequest::AnnotationSnapshot {
            document,
            annotation,
        } => Response::success(
            request.id,
            host.walkthrough.review_snapshot(&document, &annotation)?,
        )?,
        WalkthroughRequest::AnnotationView {
            document,
            annotation,
            view,
            width,
        } => Response::success(
            request.id,
            host.walkthrough
                .annotation_view(&document, &annotation, view, Some(width))?,
        )?,
        WalkthroughRequest::AnnotationCloseView {
            document,
            annotation,
            view,
        } => Response::success(
            request.id,
            host.walkthrough
                .annotation_view(&document, &annotation, view, None)?,
        )?,
        WalkthroughRequest::AnnotationClose {
            document,
            annotation,
        } => Response::success(
            request.id,
            reply::Closed {
                closed: host.walkthrough.close_annotation(&document, &annotation)?,
            },
        )?,
        WalkthroughRequest::Close { document } => Response::success(
            request.id,
            reply::Closed {
                closed: host.walkthrough.close_collected(&document).await,
            },
        )?,
    })
}
