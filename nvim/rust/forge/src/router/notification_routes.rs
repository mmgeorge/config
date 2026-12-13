use std::path::PathBuf;

use super::reply;
use anyhow::Result;
use forge_buffer::{
    identity::{DocumentId, ViewId},
    input::DocumentInput,
    width::WidthProfile,
};
use forge_protocol::message::{Request, Response};
use serde::Deserialize;

use crate::runtime::ForgeRuntime;

#[derive(Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
enum NotificationRequest {
    Open {
        document: DocumentId,
        workspace: PathBuf,
        hostname: String,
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
    Act {
        input: DocumentInput,
    },
    Close {
        document: DocumentId,
    },
}

pub(super) async fn route(host: &ForgeRuntime, request: Request) -> Result<Response> {
    Ok(match serde_json::from_value(request.params)? {
        NotificationRequest::Open {
            document,
            workspace,
            hostname,
        } => {
            let remote = std::sync::Arc::clone(&host.github_remote);
            Response::success(
                request.id,
                host.notifications
                    .open(document, workspace, hostname, remote)
                    .await?,
            )?
        }
        NotificationRequest::Snapshot { document } => {
            Response::success(request.id, host.notifications.snapshot(&document)?)?
        }
        NotificationRequest::View {
            document,
            view,
            width,
        } => Response::success(request.id, host.notifications.view(&document, view, width)?)?,
        NotificationRequest::CloseView { document, view } => {
            Response::success(request.id, host.notifications.close_view(&document, &view)?)?
        }
        NotificationRequest::Act { input } => {
            Response::success(request.id, host.notifications.act(input).await?)?
        }
        NotificationRequest::Close { document } => Response::success(
            request.id,
            reply::Closed {
                closed: host.notifications.close_collected(&document).await,
            },
        )?,
    })
}
