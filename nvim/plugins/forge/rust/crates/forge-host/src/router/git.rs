use super::send_result;
use crate::error::{Context, Result, ensure};
use crate::rpc::{RevisionPage, RevisionRequest};
use base64::{Engine, engine::general_purpose::STANDARD};
use forge_git::store::RepositoryStore;
use forge_protocol::{message::Request, outbound::MessageSender};
use std::sync::Arc;

pub(crate) enum Route {
    RepositoryWrite,
    RepositoryRevisionList,
}

pub(super) async fn route(
    operation: Route,
    repositories: &Arc<RepositoryStore>,
    writer: &forge_git::writer::GitWriteService,
    reservations: &forge_git::reservations::WriteReservations,
    mut request: Request,
    sink: &MessageSender,
) -> Result<()> {
    match operation {
        Route::RepositoryWrite => {
            let params = request.take_params()?;
            let response = crate::rpc::git::request(
                repositories,
                writer,
                reservations,
                params,
                request.id,
                sink,
            )
            .await?;
            sink.send_response(response).await?;
        }
        Route::RepositoryRevisionList => {
            let page = revision_page(repositories, request.take_params()?).await?;
            send_result(sink, request.id, page).await?;
        }
    }
    Ok(())
}

const PAGE_BYTES: usize = 128 * 1024;

async fn revision_page(
    repositories: &Arc<RepositoryStore>,
    params: RevisionRequest,
) -> Result<RevisionPage> {
    let repository = repositories
        .open(params.workspace)
        .await?
        .context("revision lookup requires a Git repository")?;
    let identity = STANDARD.encode(repository.identity.git_directory.as_os_str().as_encoded_bytes());
    let branches = match params.revision {
        Some(id) => {
            let branches = repository.branches().context("branch list was invalidated")?;
            ensure!(branches.id.0 == id, "branch list was superseded");
            ensure!(
                params.repository.as_ref() == Some(&identity),
                "revision page repository identity changed"
            );
            branches
        }
        None => {
            ensure!(params.offset == 0, "initial revision request requires zero offset");
            repository.refresh_branches(repositories).await?
        }
    };
    // The paging protocol encodes the list revision as a fixed-width source identifier.
    let revision = branches.id.0;
    let reference_digest = format!("{revision:064x}");
    if params.revision.is_some() {
        ensure!(
            params.reference_digest.as_ref() == Some(&reference_digest),
            "revision page source identity changed"
        );
    }
    let offset = params.offset;
    let (payload, total_bytes) = branches.page(&repository, offset, PAGE_BYTES)?;
    Ok(RevisionPage {
        revision,
        repository: identity,
        reference_digest,
        offset,
        next_offset: offset + payload.len(),
        total_bytes,
        count: branches.count,
        data: STANDARD.encode(payload),
    })
}
