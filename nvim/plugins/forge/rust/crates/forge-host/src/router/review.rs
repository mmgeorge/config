use {
  super::reply,
  crate::error::Result,
  forge_buffer::{
    edit::RegionEdit,
    identity::{DocumentId, RegionId},
  },
  forge_github_view::review::ReviewCommentCommand,
  forge_protocol::message::Request,
  serde::Deserialize,
  std::{path::PathBuf, sync::Arc},
};

pub(crate) enum Route {
  Comment,
  Open,
  ViewSet,
  InputApply,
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
  initial: Option<forge_github_view::service::PullRequestSnapshot>,
  directory: PathBuf,
  repository: forge_github::model::GithubRepositoryId,
  number: u64,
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
  section: forge_github_view::service::ReviewSectionKind,
  cursor: Option<String>,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewLoadParams {
  document: DocumentId,
  directory: PathBuf,
  initial: Option<forge_github_view::service::PullRequestSnapshot>,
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
struct ReviewSetViewedParams {
  document: DocumentId,
  #[serde(flatten)]
  selection: forge_github_view::service::ReviewSelection,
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
  verdict: forge_github_view::review::ReviewVerdict,
  /// Draft revision last shown in the editor.
  revision: forge_github_view::review::ReviewDraftRevision,
  /// Latest summary text from the editor, saved or not.
  summary: String,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewDraftApplyParams {
  document: DocumentId,
  /// Draft revision last shown in the editor.
  revision: forge_github_view::review::ReviewDraftRevision,
  /// One summary save, comment upsert, or comment deletion.
  draft: forge_github_view::review::ReviewDraftOperation,
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewBatchRecoverParams {
  document: DocumentId,
  operation_id: String,
  /// Whether the user found the review on GitHub.
  posted: bool,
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
  review: &forge_github_view::service::ReviewService,
  github_remote: &Arc<forge_github::remote::GithubClient>,
  mut request: Request,
) -> Result<reply::Payload> {
  match operation {
    Route::Comment => {
      let params: ReviewCommentParams = request.take_params()?;
      let result = review
        .comment(&params.document, params.capture, params.command)
        .await?;
      reply::encode(result)
    },
    Route::Open => {
      let params: ReviewOpenParams = request.take_params()?;
      let remote = std::sync::Arc::clone(github_remote);
      let snapshot = if let Some(initial) = params.initial {
        review
          .open_pr_snapshot(params.directory, remote, params.repository, params.number, initial)
          .await?
      }
      else {
        review
          .open_repository_pr(params.directory, remote, params.repository, params.number)
          .await?
      };
      reply::encode(snapshot)
    },
    Route::ViewSet => {
      let params: ReviewViewParams = request.take_params()?;
      let result = review
        .view(&params.document, params.view, params.width)
        .await?;
      reply::encode(result)
    },
    Route::InputApply => {
      let params: ReviewInputParams = request.take_params()?;
      let result = review.act(params.input, params.directory).await?;
      reply::encode(result)
    },
    Route::BatchBegin => {
      let params: ReviewDocumentParams = request.take_params()?;
      let result = review.begin_batched(&params.document).await?;
      reply::encode(result)
    },
    Route::FileViewedSet => {
      let params: ReviewSetViewedParams = request.take_params()?;
      review
        .set_viewed(&params.document, params.selection, params.viewed)
        .await?;
      reply::encode(reply::Saved { saved: true })
    },
    Route::BatchSubmit => {
      let params: ReviewBatchSubmitParams = request.take_params()?;
      let result = review
        .submit_batched(&params.document, params.revision, params.summary, params.verdict)
        .await?;
      reply::encode(result)
    },
    Route::BatchDraftApply => {
      let params: ReviewDraftApplyParams = request.take_params()?;
      let result = review
        .apply_draft(&params.document, params.revision, params.draft)
        .await?;
      reply::encode(result)
    },
    Route::BatchRecover => {
      let params: ReviewBatchRecoverParams = request.take_params()?;
      let result = review
        .recover_batched_submission(&params.document, params.operation_id, params.posted)
        .await?;
      reply::encode(result)
    },
    Route::WalkthroughPrompt => {
      let params: ReviewWalkthroughPromptParams = request.take_params()?;
      let result = review.walkthrough_prompt(&params.document, params.directory)?;
      reply::encode(result)
    },
    Route::WalkthroughSet => {
      let params: ReviewWalkthroughSetParams = request.take_params()?;
      let result = review
        .walkthrough_set(&params.document, params.directory, params.head, params.text)
        .await?;
      reply::encode(result)
    },
    Route::WalkthroughReveal => {
      let params: ReviewWalkthroughRevealParams = request.take_params()?;
      let result = review
        .walkthrough_reveal(&params.document, params.directory, params.step)
        .await?;
      reply::encode(result)
    },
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
      reply::encode(reply::ReviewHeader {
        comparison_changed,
        timing,
      })
    },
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
      reply::encode(reply::ReviewLoad { diagnostic, timing })
    },
    Route::SectionGet => {
      let params: ReviewSectionParams = request.take_params()?;
      let remote = std::sync::Arc::clone(github_remote);
      let section = review
        .read_section(&params.document, params.directory, remote, params.section, params.cursor)
        .await?;
      let timing = section.timing;
      reply::encode(reply::ReviewSection { timing })
    },
    Route::Render => {
      let params: ReviewRenderParams = request.take_params()?;
      if params.overview {
        review.show_overview(&params.document).await?;
      }
      let result = review.materialize(&params.document, params.width).await?;
      reply::encode(result)
    },
    Route::Save => {
      let params: ReviewSaveParams = request.take_params()?;
      reply::encode(
        review
          .save_capture(&params.document, params.capture, params.region)
          .await?,
      )
    },
    Route::Reconcile => {
      let params: ReviewDocumentParams = request.take_params()?;
      reply::encode(review.reconcile(&params.document).await?)
    },
    Route::Close => {
      let params: ReviewDocumentParams = request.take_params()?;
      review.close_document(&params.document)?;
      reply::encode(reply::Closed { closed: true })
    },
  }
}
