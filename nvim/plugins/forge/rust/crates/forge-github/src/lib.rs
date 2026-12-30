//! GitHub commands and their shared client, storage, and documents.

mod comment;
mod documents;
mod draft;
mod error;
mod header;
mod issue_store;
mod json_file;
mod lease;
mod metadata;
mod model;
mod notification;
mod pull_request;
mod queue;
mod recovery;
mod remote;
mod review_api;
mod review_mutation;
mod service;
mod sync;

pub use {documents::error::GithubViewError, error::GithubError};

use {
  documents::{issues::editor::IssueDocumentService, service::ReviewService},
  forge_diff::engine::DiffEngine,
  forge_git::store::RepositoryStore,
  forge_protocol::{Commands, DecodeError, DeliveryError, Handler},
  forge_syntax::{syntax::SourceAnalysis, workers::AnalysisPool},
  recovery::RecoveryStore,
  remote::GithubClient,
  service::GithubService,
  std::{path::{Path, PathBuf}, sync::Arc, time::Duration},
};

/// Own GitHub commands and their work for one host lifetime.
pub struct Github {
  client: Arc<GithubClient>,
  storage: Arc<GithubService>,
  review: Arc<ReviewService>,
  issues: Arc<IssueDocumentService>,
}

impl Github {
  /// Validate the configured recovery directory before acknowledging a connection.
  pub fn validate_recovery_directory(directory: &Path) -> Result<(), GithubError> {
    RecoveryStore::validate_directory(directory)
  }

  /// Create the GitHub feature with the host's existing repository and analysis resources.
  pub fn new(
    executable: PathBuf,
    recovery_directory: Option<PathBuf>,
    repositories: Arc<RepositoryStore>,
    diff: Arc<DiffEngine>,
    syntax: Arc<SourceAnalysis>,
    pool: Arc<AnalysisPool>,
  ) -> Result<Self, GithubError> {
    let recovery = recovery_directory.map(RecoveryStore::new).transpose()?;
    let client = Arc::new(GithubClient::new(executable)?);
    let storage = Arc::new(GithubService::new(Arc::clone(&client), recovery));
    let review = Arc::new(ReviewService::new(
      storage.clone(), repositories, diff, syntax,
    ));
    let issues = Arc::new(IssueDocumentService::new(
      storage.clone(), forge_buffer::edit::EditBudget::default(), pool,
    ));
    Ok(Self { client, storage, review, issues })
  }

  /// Drain each GitHub owner concurrently and report its shutdown outcome.
  pub async fn shutdown(&self, timeout: Duration) -> GithubShutdown {
    let (review, issues, storage, remote) = tokio::join!(
      self.review.shutdown(timeout),
      self.issues.shutdown(timeout),
      self.storage.shutdown(timeout),
      self.client.shutdown(timeout),
    );
    GithubShutdown { review, issues, storage, remote }
  }
}

impl<E> Commands<E> for Github
where
  E: From<GithubError> + From<GithubViewError> + From<DecodeError> + From<DeliveryError>,
{
  fn register(self: Arc<Self>, mut add: impl FnMut(&'static str, Handler<E>)) {
    self.storage.clone().register(&mut add);
    self.client.clone().register(&mut add);
    self.review.clone().register(&mut add);
    self.issues.clone().register(add);
  }
}

/// Separate drain results in the host's diagnostic order.
pub struct GithubShutdown {
  /// Pull request review jobs.
  pub review: Result<(), GithubViewError>,
  /// Issue document jobs.
  pub issues: Result<(), GithubViewError>,
  /// Storage, synchronization, and mutation jobs.
  pub storage: Result<(), GithubError>,
  /// Native client reads.
  pub remote: Result<(), GithubError>,
}
