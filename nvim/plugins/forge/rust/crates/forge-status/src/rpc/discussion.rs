//! Store discussion anchors against the source versions shown in Status.

use {
  crate::{
    StatusService,
    error::{Result, StatusError, ensure},
    service::{DiscussionPlacement, DiscussionSource},
  },
  forge_buffer::identity::DocumentId,
  forge_history::objects,
  forge_syntax::source::SourceSide,
  serde::{Deserialize, Serialize},
  std::path::PathBuf,
};

/// Capture displayed source or map ranges from a previously captured blob.
#[derive(Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
pub(crate) enum DiscussionRequest {
  CaptureDiscussion { source: DiscussionAddress },
  MapDiscussion { source: DiscussionAddress, blob: String, ranges: Vec<[u64; 2]> },
}

/// Captured blob or the placement of its ranges in the current source.
#[derive(Serialize)]
#[serde(untagged)]
pub(crate) enum DiscussionReply {
  Discussion(DiscussionSnapshot),
  Placement(DiscussionPlacement),
}

/// Address the displayed source for a specific file generation.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct DiscussionAddress {
  data_root: PathBuf,
  document: DocumentId,
  base: String,
  checkout: Option<String>,
  file: u64,
  generation: u64,
  side: SourceSide,
}

impl DiscussionAddress {
  async fn resolve(self, status: &StatusService) -> Result<(PathBuf, PathBuf, DiscussionSource)> {
    ensure!(self.data_root.is_absolute(), "Harness data root must be absolute");
    let (workspace, source) = status
      .discussion_source(
        &self.document,
        &self.base,
        self.checkout.as_deref(),
        self.file,
        self.generation,
        self.side,
      )
      .await?;
    Ok((self.data_root, workspace, source))
  }
}

/// Identify a captured discussion blob and its resolved side.
#[derive(Serialize)]
pub(crate) struct DiscussionSnapshot {
  /// Object ID for the captured bytes.
  pub(crate) blob: String,
  /// Side from which Status resolved the displayed source.
  pub(crate) side: SourceSide,
}

/// Resolve the displayed source and use leased history storage for the requested operation.
pub(crate) async fn discussion(
  status: &StatusService,
  request: DiscussionRequest,
) -> Result<DiscussionReply> {
  match request {
    DiscussionRequest::CaptureDiscussion { source } => {
      let (root, workspace, source) = source.resolve(status).await?;
      tokio::task::spawn_blocking(move || {
        let objects = objects::open(&root)
          .map_err(|error| StatusError::Rejected(error.to_string()))?;
        let blob = objects
          .put_status_blob(&workspace, source.version.bytes())
          .map_err(|error| StatusError::Rejected(error.to_string()))?;
        Ok(DiscussionReply::Discussion(DiscussionSnapshot { blob, side: source.side }))
      })
      .await?
    },
    DiscussionRequest::MapDiscussion { source, blob, ranges } => {
      let (root, _, source) = source.resolve(status).await?;
      tokio::task::spawn_blocking(move || {
        let objects = objects::open(&root)
          .map_err(|error| StatusError::Rejected(error.to_string()))?;
        let original = objects
          .read_status_blob(&blob)
          .map_err(|error| StatusError::Rejected(error.to_string()))?;
        Ok(DiscussionReply::Placement(source.translate(&original, ranges)?))
      })
      .await?
    },
  }
}
