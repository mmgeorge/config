use super::super::*;

// Drive registered operations using typed inputs for scenarios with an injected remote.
impl ReviewService {
  pub(super) async fn open(
    &self,
    directory: PathBuf,
    repository: GithubRepositoryId,
    number: u64,
    initial: Option<PullRequestSnapshot>,
  ) -> Result<ReviewSnapshot> {
    self.rpc_open(ReviewOpenParams { directory, repository, number, initial }).await
  }

  pub(super) async fn view(
    &self,
    identity: &DocumentId,
    view: ViewId,
    width: WidthProfile,
  ) -> Result<Option<ReviewMaterialization>> {
    self.rpc_view_set(ReviewViewParams { document: identity.clone(), view, width }).await
  }

  pub(super) async fn act(
    &self,
    input: DocumentInput,
    directory: std::path::PathBuf,
  ) -> Result<ReviewActionResult> {
    self.rpc_input_apply(ReviewInputParams { input, directory }).await
  }

  pub(super) async fn begin_batched(&self, id: &DocumentId) -> Result<BatchedReviewState> {
    self.rpc_batch_begin(ReviewDocumentParams { document: id.clone() }).await
  }

  pub(super) async fn set_viewed(
    &self,
    id: &DocumentId,
    selection: ReviewSelection,
    viewed: bool,
  ) -> Result<()> {
    self.rpc_file_viewed_set(ReviewSetViewedParams { document: id.clone(), selection, viewed }).await.map(|_| ())
  }

  pub(super) async fn submit_batched(
    &self,
    id: &DocumentId,
    revision: ReviewDraftRevision,
    summary: String,
    verdict: ReviewVerdict,
  ) -> Result<ReviewSubmissionResult> {
    self.rpc_batch_submit(ReviewBatchSubmitParams { document: id.clone(), revision, summary, verdict }).await
  }

  pub(super) async fn apply_draft(
    &self,
    id: &DocumentId,
    revision: crate::documents::review::ReviewDraftRevision,
    operation: crate::documents::review::ReviewDraftOperation,
  ) -> Result<crate::documents::review::ReviewDraftUpdate> {
    self.rpc_batch_draft_apply(ReviewDraftApplyParams { document: id.clone(), revision, draft: operation }).await
  }

  pub(super) async fn recover_batched_submission(
    &self,
    id: &DocumentId,
    operation_id: String,
    posted: bool,
  ) -> Result<BatchedReviewState> {
    self.rpc_batch_recover(ReviewBatchRecoverParams { document: id.clone(), operation_id, posted }).await
  }

  pub(super) fn walkthrough_prompt(
    &self,
    id: &DocumentId,
    directory: PathBuf,
  ) -> Result<WalkthroughPrompt> {
    self.rpc_walkthrough_prompt(ReviewWalkthroughPromptParams { document: id.clone(), directory })
  }

  pub(super) async fn walkthrough_set(
    &self,
    id: &DocumentId,
    directory: PathBuf,
    head: String,
    text: String,
  ) -> Result<ReviewWalkthroughResult> {
    self.rpc_walkthrough_set(ReviewWalkthroughSetParams { document: id.clone(), directory, head, text }).await
  }

  pub(super) async fn walkthrough_reveal(
    &self,
    id: &DocumentId,
    directory: PathBuf,
    step: usize,
  ) -> Result<ReviewWalkthroughResult> {
    self.rpc_walkthrough_reveal(ReviewWalkthroughRevealParams { document: id.clone(), directory, step }).await
  }

  pub(super) async fn save_capture(
    &self,
    id: &DocumentId,
    capture: Vec<RegionEdit>,
    region: Option<RegionId>,
  ) -> Result<ReviewSaveResult> {
    self.rpc_save(ReviewSaveParams { document: id.clone(), capture, region }).await
  }

  pub(super) async fn reconcile(&self, id: &DocumentId) -> Result<ReviewSnapshot> {
    self.rpc_reconcile(ReviewDocumentParams { document: id.clone() }).await
  }

  pub(super) fn close_document(&self, id: &DocumentId) -> Result<()> {
    self.rpc_close(ReviewDocumentParams { document: id.clone() }).map(|_| ())
  }
}
