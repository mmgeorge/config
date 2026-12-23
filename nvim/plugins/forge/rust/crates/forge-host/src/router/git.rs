use super::send_completed_result;
use crate::error::{Context, Result, ensure};
use crate::rpc::{RevisionPage, RevisionRequest};
use base64::{Engine, engine::general_purpose::STANDARD};
use forge_git::{completion::RevisionCandidates, repository::RepositoryState};
use forge_protocol::{message::Request, outbound::MessageSender};
use std::sync::Arc;

pub(crate) enum Route {
    RepositoryWrite,
    RepositoryRevisionList,
}

pub(super) async fn route(
    operation: Route,
    repositories: &Arc<forge_git::store::RepositoryStore>,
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
            let params: RevisionRequest = request.take_params()?;
            let repository = repositories
                .open(params.workspace)
                .await?
                .context("revision completion requires a Git repository")?;
            let candidates = if let Some(revision) = params.revision {
                let candidates = repository
                    .current_revisions()
                    .context("revision candidate snapshot was invalidated")?;
                ensure!(
                    candidates.revision.0 == revision,
                    "revision candidate snapshot was superseded"
                );
                ensure!(
                    params.repository.as_deref()
                        == Some(
                            STANDARD
                                .encode(
                                    repository
                                        .identity
                                        .git_directory
                                        .as_os_str()
                                        .as_encoded_bytes()
                                )
                                .as_str()
                        ),
                    "revision page repository identity changed"
                );
                ensure!(
                    params.reference_digest.as_deref()
                        == Some(candidates.reference_digest.to_string().as_str()),
                    "revision page source identity changed"
                );
                candidates
            } else {
                ensure!(
                    params.offset == 0,
                    "initial revision request requires zero offset"
                );
                repository.refresh_revisions(repositories).await?
            };
            let page = revision_page(&repository, &candidates, params.offset)?;
            send_completed_result(sink, request.id, page).await?;
        }
    }
    Ok(())
}

const PAGE_BYTES: usize = 128 * 1024;

fn revision_page(
    repository: &RepositoryState,
    candidates: &RevisionCandidates,
    offset: usize,
) -> Result<RevisionPage> {
    let (payload, total) = candidates.page(repository, offset, PAGE_BYTES)?;
    let count = candidates.count;
    Ok(RevisionPage {
        revision: candidates.revision.0,
        repository: STANDARD.encode(
            repository
                .identity
                .git_directory
                .as_os_str()
                .as_encoded_bytes(),
        ),
        reference_digest: candidates.reference_digest.to_string(),
        offset,
        next_offset: offset + payload.len(),
        total_bytes: total,
        count,
        data: STANDARD.encode(payload),
    })
}
