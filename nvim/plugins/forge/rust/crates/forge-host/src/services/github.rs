pub(super) use forge_github::{
  metadata::RepositoryMetadata,
  notification::{NotificationActionParams, NotificationActionResult, NotificationPage},
};

use {
  forge_github::{metadata::MetadataRequest, notification::NotificationReadRequest},
  serde::Deserialize,
  std::path::PathBuf,
};

/// Workspace and repository inbox or archive selection.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(super) struct NotificationPageParams {
  pub(super) directory: PathBuf,
  pub(super) request: NotificationReadRequest,
}

/// Repository metadata selection and its cache directory.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(super) struct MetadataParams {
  pub(super) cache_directory: PathBuf,
  pub(super) request: MetadataRequest,
}
