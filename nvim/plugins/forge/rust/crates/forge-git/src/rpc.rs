//! Request and response types for the repository store.

/// Editor-allowed Git writes and their progress and receipts.
pub mod write;

use {
  forge_protocol::RpcRequest,
  serde::{Deserialize, Serialize},
  std::path::PathBuf,
};

/// Set the cache used for locating the system Git configuration.
#[derive(Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct InitializeGit {
  /// Absolute cache file path.
  pub cache_path: PathBuf,
}

impl RpcRequest for InitializeGit {
  type Response = CacheStatus;

  const METHOD: &'static str = "git.initialize";
}

/// Cache configuration outcome, including a diagnostic if setup failed.
#[derive(Debug, Serialize, Deserialize)]
pub struct CacheStatus {
  state: String,
  #[serde(skip_serializing_if = "Option::is_none")]
  warning: Option<String>,
}

impl From<crate::error::Result<&'static str>> for CacheStatus {
  fn from(configured: crate::error::Result<&'static str>) -> Self {
    match configured {
      Ok(state) => Self { state: state.into(), warning: None },
      Err(error) => Self {
        state: "error".into(),
        warning: Some(format!("Git configuration location cache: {error:#}")),
      },
    }
  }
}

/// Request the first page or continue the same repository revision snapshot.
#[derive(Default, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct RevisionRequest {
  /// Path used to resolve the repository.
  pub workspace: PathBuf,
  /// Snapshot revision from the preceding page.
  pub revision: Option<u64>,
  /// Repository identity from the preceding page.
  pub repository: Option<String>,
  /// Source identity from the preceding page.
  pub reference_digest: Option<String>,
  /// Byte offset in the encoded snapshot before Base64.
  #[serde(default)]
  pub offset: usize,
}

impl RpcRequest for RevisionRequest {
  type Response = RevisionPage;

  const METHOD: &'static str = "repository.revision.list";
}

/// One page of a repository revision snapshot.
#[derive(Debug, Serialize, Deserialize)]
pub struct RevisionPage {
  pub(super) revision: u64,
  pub(super) repository: String,
  pub(super) reference_digest: String,
  pub(super) offset: usize,
  pub(super) next_offset: usize,
  pub(super) total_bytes: usize,
  pub(super) count: usize,
  pub(super) data: String,
}
