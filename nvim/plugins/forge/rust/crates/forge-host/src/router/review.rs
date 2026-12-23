use super::{reply, send_completed_result};
use crate::error::Result;
use forge_buffer::{
    edit::RegionEdit,
    identity::{DocumentId, RegionId},
};
use forge_github_documents::review::ReviewCommentCommand;
use forge_protocol::{message::Request, outbound::MessageSender};
use serde::Deserialize;
use std::{path::PathBuf, sync::Arc};

pub(crate) enum Route {
    Comment,
    Open,
    FileGet,
    FilePageGet,
    ThreadGet,
    ViewSet,
    InputApply,
    Transition,
    LifecycleReconcile,
    LifecycleResolve,
    BatchBegin,
    FileViewedSet,
    BatchSubmit,
    BatchDraftApply,
    BatchRecover,
    WalkthroughPrompt,
    WalkthroughSet,
    WalkthroughReveal,
    HeaderLoad,
    Load,
    SectionGet,
    Render,
    Save,
    Reconcile,
    Close,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewOpenParams {
    initial: Option<forge_github_documents::service::PullRequestSnapshot>,
    directory: PathBuf,
    target: Option<forge_github::pull_request::PullRequestTarget>,
    repository: Option<forge_github::model::GithubRepositoryId>,
    number: Option<u64>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewDocumentParams {
    document: DocumentId,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewSaveParams {
    document: DocumentId,
    region: Option<RegionId>,
    #[serde(default)]
    capture: Vec<RegionEdit>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewRenderParams {
    document: DocumentId,
    width: forge_buffer::width::WidthProfile,
    #[serde(default)]
    overview: bool,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewSectionParams {
    document: DocumentId,
    directory: PathBuf,
    section: forge_github_documents::service::ReviewSectionKind,
    cursor: Option<String>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewLoadParams {
    document: DocumentId,
    directory: PathBuf,
    initial: Option<forge_github_documents::service::PullRequestSnapshot>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewFileParams {
    document: DocumentId,
    directory: PathBuf,
    path: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewFilePageParams {
    document: DocumentId,
    path: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewThreadParams {
    document: DocumentId,
    directory: PathBuf,
    thread_node_id: String,
    cursor: Option<String>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewViewParams {
    document: DocumentId,
    view: forge_buffer::identity::ViewId,
    width: forge_buffer::width::WidthProfile,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewInputParams {
    input: forge_buffer::input::DocumentInput,
    directory: PathBuf,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewTransitionParams {
    document: DocumentId,
    desired: forge_github::pull_request::DesiredPullRequestState,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewLifecycleResolveParams {
    document: DocumentId,
    operation_id: String,
    resolution: forge_github::review_mutation::RecoveryResolution,
}

#[derive(Deserialize)]
struct ReviewSetViewedParams {
    document: DocumentId,
    #[serde(flatten)]
    selection: forge_github_documents::service::ReviewSelection,
    viewed: bool,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewWalkthroughPromptParams {
    document: DocumentId,
    directory: PathBuf,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewWalkthroughSetParams {
    document: DocumentId,
    directory: PathBuf,
    head: String,
    text: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewWalkthroughRevealParams {
    document: DocumentId,
    directory: PathBuf,
    step: usize,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewBatchSubmitParams {
    document: DocumentId,
    verdict: forge_github_documents::review::ReviewVerdict,
    /// Draft revision the editor last observed.
    revision: forge_github_documents::review::ReviewDraftRevision,
    /// Latest summary text from the editor, saved or not.
    summary: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewDraftApplyParams {
    document: DocumentId,
    /// Draft revision the editor last observed.
    revision: forge_github_documents::review::ReviewDraftRevision,
    /// One summary save, comment upsert, or comment deletion.
    draft: forge_github_documents::review::ReviewDraftOperation,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewBatchRecoverParams {
    document: DocumentId,
    operation_id: String,
    resolution: forge_github::review_mutation::RecoveryResolution,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewCommentParams {
    document: DocumentId,
    command: ReviewCommentCommand,
    #[serde(default)]
    capture: Vec<RegionEdit>,
}

pub(super) async fn route(
    operation: Route,
    review: &forge_github_documents::service::ReviewService,
    github_remote: &Arc<forge_github::remote::GithubClient>,
    mut request: Request,
    sink: &MessageSender,
) -> Result<()> {
    match operation {
        Route::Comment => {
            let params: ReviewCommentParams = request.take_params()?;
            let result = review
                .comment(&params.document, params.capture, params.command)
                .await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::Open => {
            let params: ReviewOpenParams = request.take_params()?;
            let remote = std::sync::Arc::clone(github_remote);
            let snapshot = match (params.target, params.repository, params.number) {
                (Some(target), None, None) => {
                    review
                        .open_pr_in_directory(params.directory, remote, target)
                        .await?
                }
                (None, Some(repository), Some(number)) => {
                    if let Some(initial) = params.initial {
                        review
                            .open_pr_snapshot(params.directory, remote, repository, number, initial)
                            .await?
                    } else {
                        review
                            .open_repository_pr(params.directory, remote, repository, number)
                            .await?
                    }
                }
                _ => crate::error::bail!(
                    "review open requires exactly one captured target or repository and number"
                ),
            };
            send_completed_result(sink, request.id, snapshot).await?;
        }
        Route::FileGet => {
            let params: ReviewFileParams = request.take_params()?;
            let result = review
                .read_file(&params.document, params.directory, params.path)
                .await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::FilePageGet => {
            let params: ReviewFilePageParams = request.take_params()?;
            let result = review.read_file_more(&params.document, params.path).await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::ThreadGet => {
            let params: ReviewThreadParams = request.take_params()?;
            let remote = std::sync::Arc::clone(github_remote);
            let result = review
                .read_thread(
                    &params.document,
                    params.directory,
                    remote,
                    params.thread_node_id,
                    params.cursor,
                )
                .await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::ViewSet => {
            let params: ReviewViewParams = request.take_params()?;
            let result = review
                .view(&params.document, params.view, params.width)
                .await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::InputApply => {
            let params: ReviewInputParams = request.take_params()?;
            let result = review.act(params.input, params.directory).await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::Transition => {
            let params: ReviewTransitionParams = request.take_params()?;
            let result = review.transition(&params.document, params.desired).await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::LifecycleReconcile => {
            let params: ReviewDocumentParams = request.take_params()?;
            let result = review.lifecycle_reconcile(&params.document).await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::LifecycleResolve => {
            let params: ReviewLifecycleResolveParams = request.take_params()?;
            let result = review
                .resolve_lifecycle(&params.document, params.operation_id, params.resolution)
                .await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::BatchBegin => {
            let params: ReviewDocumentParams = request.take_params()?;
            let result = review.begin_batched(&params.document).await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::FileViewedSet => {
            let params: ReviewSetViewedParams = request.take_params()?;
            let result = review
                .set_viewed(&params.document, params.selection, params.viewed)
                .await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::BatchSubmit => {
            let params: ReviewBatchSubmitParams = request.take_params()?;
            let result = review
                .submit_batched(
                    &params.document,
                    params.revision,
                    params.summary,
                    params.verdict,
                )
                .await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::BatchDraftApply => {
            let params: ReviewDraftApplyParams = request.take_params()?;
            let result = review
                .apply_draft(&params.document, params.revision, params.draft)
                .await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::BatchRecover => {
            let params: ReviewBatchRecoverParams = request.take_params()?;
            let result = review
                .recover_batched_submission(
                    &params.document,
                    params.operation_id,
                    params.resolution,
                )
                .await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::WalkthroughPrompt => {
            let params: ReviewWalkthroughPromptParams = request.take_params()?;
            let result = review.walkthrough_prompt(&params.document, params.directory)?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::WalkthroughSet => {
            let params: ReviewWalkthroughSetParams = request.take_params()?;
            let result = review
                .walkthrough_set(&params.document, params.directory, params.head, params.text)
                .await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::WalkthroughReveal => {
            let params: ReviewWalkthroughRevealParams = request.take_params()?;
            let result = review
                .walkthrough_reveal(&params.document, params.directory, params.step)
                .await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::HeaderLoad => {
            let params: ReviewLoadParams = request.take_params()?;
            if let Some(initial) = params.initial {
                review.retain_pr_snapshot(&params.document, &params.directory, initial)?;
            }
            let remote = std::sync::Arc::clone(github_remote);
            let comparison_changed = review
                .header(&params.document, params.directory, remote)
                .await?;
            let timing = review.section_timings(&params.document)?;
            send_completed_result(
                sink,
                request.id,
                reply::ReviewHeader {
                    ready: true,
                    comparison_changed,
                    timing,
                },
            )
            .await?;
        }
        Route::Load => {
            let params: ReviewLoadParams = request.take_params()?;
            let remote = std::sync::Arc::clone(github_remote);
            let diagnostic = review
                .load(&params.document, params.directory, remote)
                .await
                .into_iter()
                .map(|error| error.to_string())
                .collect();
            let timing = review.section_timings(&params.document)?;
            send_completed_result(sink, request.id, reply::ReviewLoad { diagnostic, timing })
                .await?;
        }
        Route::SectionGet => {
            let params: ReviewSectionParams = request.take_params()?;
            let remote = std::sync::Arc::clone(github_remote);
            let result = review
                .read_section(
                    &params.document,
                    params.directory,
                    remote,
                    params.section,
                    params.cursor,
                )
                .await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::Render => {
            let params: ReviewRenderParams = request.take_params()?;
            if params.overview {
                review.show_overview(&params.document).await?;
            }
            let result = review.materialize(&params.document, params.width).await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::Save => {
            let params: ReviewSaveParams = request.take_params()?;
            send_completed_result(
                sink,
                request.id,
                review
                    .save_capture(&params.document, params.capture, params.region)
                    .await?,
            )
            .await?;
        }
        Route::Reconcile => {
            let params: ReviewDocumentParams = request.take_params()?;
            send_completed_result(sink, request.id, review.reconcile(&params.document).await?)
                .await?;
        }
        Route::Close => {
            let params: ReviewDocumentParams = request.take_params()?;
            review.close_document(&params.document)?;
            send_completed_result(sink, request.id, reply::Closed { closed: true }).await?;
        }
    }
    Ok(())
}
