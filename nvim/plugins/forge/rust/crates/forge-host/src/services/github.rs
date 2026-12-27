use {
  forge_rpc_macros::commands,
  crate::{Result, services::reply},
  forge_git::store::RepositoryStore,
  forge_github::{
    metadata::{MetadataRequest, RepositoryMetadata},
    notification::{
      NotificationActionParams, NotificationActionResult, NotificationPage, NotificationReadRequest,
    },
    pull_request::PullRequestEdit,
    recovery::{RecoveryRecord, RecoveryResource},
    remote::GithubClient,
    review_mutation::{
      RecoveryResolution, ReviewCreationRequest, ReviewCreationResult, ReviewMutationRequest,
    },
    service::{GithubService, RecoveryAcknowledged},
  },
  forge_github_view::{draft::DraftFields, review::ReviewFields},
  serde::{Deserialize, Serialize},
  std::{path::PathBuf, sync::Arc},
};

/// Result of review mutation or creation in the original wire shape.
#[derive(Serialize)]
#[serde(untagged)]
enum ReviewMutateResult {
  Captured(RecoveryRecord),
  Creation(ReviewCreationResult),
}

/// Coordinate GitHub requests that use the remote, local checkout or review view.
pub(crate) struct GithubHost {
  /// GitHub storage and mutation queue.
  pub(crate) github: Arc<GithubService>,
  /// Shared GitHub HTTP client.
  pub(crate) remote: Arc<GithubClient>,
  /// Local checkouts used by the pull request form.
  pub(crate) repositories: Arc<RepositoryStore>,
}

#[commands]
impl GithubHost {
  #[command("github.repository.metadata")]
  async fn repository_metadata(&self, params: MetadataParams) -> Result<RepositoryMetadata> {
    Ok(self
      .github
      .metadata(self.remote.clone(), params.cache_directory, params.request)
      .await?)
  }

  #[command("github.pull_request.creation.prepare")]
  async fn pull_request_creation_prepare(
    &self,
    params: CreationPrepareParams,
  ) -> Result<PullRequestEdit> {
    Ok(PullRequestEdit::prepare(
      &self.repositories,
      params.directory,
      params.base_commit,
      params.head_commit,
    )
    .await?)
  }

  #[command("github.notification.list")]
  async fn notification_list(&self, params: NotificationPageParams) -> Result<NotificationPage> {
    Ok(self
      .github
      .notification_page(params.directory, self.remote.clone(), params.request)
      .await?)
  }

  #[command("github.notification.action")]
  async fn notification_action(
    &self,
    params: NotificationActionParams,
  ) -> Result<NotificationActionResult> {
    Ok(self.github.notification_action(self.remote.clone(), params).await?)
  }

  #[command("github.review.mutate")]
  async fn review_mutate(&self, params: ReviewMutateParams) -> Result<ReviewMutateResult> {
    let remote = Arc::clone(&self.remote);
    let result = match params {
      ReviewMutateParams::Captured { request } => {
        ReviewMutateResult::Captured(self.github.review_mutation(remote, request).await?)
      },
      ReviewMutateParams::Creation { creation } => ReviewMutateResult::Creation(
        self.github.create_review_item::<ReviewFields>(remote, creation).await?,
      ),
    };
    Ok(result)
  }

  #[command("github.recovery.resolve")]
  async fn recovery_resolve(&self, params: RecoveryResolveParams) -> Result<RecoveryRecord> {
    let remote = Arc::clone(&self.remote);
    let record = match params {
      RecoveryResolveParams::Captured { resource, operation_id, resolution } => {
        self.github
          .recovery_resolve(remote, resource, operation_id, resolution)
          .await?
      },
      RecoveryResolveParams::Creation { resource, operation_id, decision } => {
        let resolution = match decision {
          CreationDecision::Resolve(resolution) => Some(resolution),
          CreationDecision::Retry { resolution: SettlementAction::RetrySettlement } => None,
        };
        self
          .github
          .recover_review_creation::<ReviewFields>(remote, resource, operation_id, resolution)
          .await?
      },
    };
    Ok(record)
  }

  #[command("github.recovery.draft.settle")]
  async fn recovery_draft_settle(
    &self,
    params: RecoverySettleDraftParams,
  ) -> Result<RecoveryAcknowledged> {
    self
      .github
      .recovery_settle_draft(params.resource, params.operation_id, params.draft)
      .await?;
    Ok(RecoveryAcknowledged { acknowledged: true })
  }

  #[command("github.review.draft.get")]
  async fn review_draft_get(&self, params: ReviewDraftReadParams) -> Result<Option<DraftFields>> {
    Ok(self.github.review_draft::<ReviewFields>(params.resource).await?)
  }

  #[command("github.review.draft.save")]
  async fn review_draft_save(&self, params: ReviewDraftWriteParams) -> Result<reply::Saved> {
    self.github.review_draft_write(params.resource, params.draft).await?;
    Ok(reply::Saved { saved: true })
  }
}

/// Checkout and commit pair captured in the creation form.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct CreationPrepareParams {
  directory: PathBuf,
  base_commit: String,
  head_commit: String,
}

/// Workspace and repository inbox or archive selection.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct NotificationPageParams {
  directory: PathBuf,
  request: NotificationReadRequest,
}

/// Require a distinct field for new intent. An incomplete capture must fail
/// decoding.
#[derive(Deserialize)]
#[serde(untagged, deny_unknown_fields)]
enum ReviewMutateParams {
  Captured { request: ReviewMutationRequest },
  Creation { creation: ReviewCreationRequest },
}

/// Resource whose review draft the editor requests.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewDraftReadParams {
  resource: RecoveryResource,
}

/// Recovery decision for a captured mutation or captured creation.
#[derive(Deserialize)]
#[serde(untagged, deny_unknown_fields)]
enum RecoveryResolveParams {
  Captured {
    resource: RecoveryResource,
    operation_id: String,
    resolution: RecoveryResolution,
  },
  Creation {
    resource: RecoveryResource,
    operation_id: String,
    decision: CreationDecision,
  },
}

/// Resolve a creation or retry settling an already confirmed result.
#[derive(Deserialize)]
#[serde(untagged, deny_unknown_fields)]
enum CreationDecision {
  Resolve(RecoveryResolution),
  Retry { resolution: SettlementAction },
}

/// Action for a creation with a pending local settlement.
#[derive(Deserialize)]
#[serde(rename_all = "snake_case")]
enum SettlementAction {
  RetrySettlement,
}

/// Recovered operation and its final draft contents.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RecoverySettleDraftParams {
  resource: RecoveryResource,
  operation_id: String,
  draft: DraftFields,
}

/// Editable review fields for one resource.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ReviewDraftWriteParams {
  resource: RecoveryResource,
  draft: DraftFields,
}

/// Repository metadata selection and its cache directory.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct MetadataParams {
  cache_directory: PathBuf,
  request: MetadataRequest,
}
