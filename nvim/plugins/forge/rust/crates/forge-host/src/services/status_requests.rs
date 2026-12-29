mod status_anchor;

use {
  crate::error::Result,
  forge_protocol::RequestContext,
  forge_source_view::source_document::{SourceDocumentService, SourceOpen},
  forge_status::{
    DiscussionPlacement, StatusService,
    rpc::{
      DiscussionSnapshot, StatusContextOutcome, StatusContextRequest, StatusDocumentOutcome,
      StatusRequest,
    },
  },
  serde::Serialize,
};

/// Combine a repository context result with text published in the shared source registry.
#[derive(Serialize)]
#[serde(untagged)]
pub(super) enum StatusContextReply {
  Status(forge_status::rpc::StatusContextReply),
  Text(SourceOpen),
}

/// Combine a Status result with a discussion storage result.
#[derive(Serialize)]
#[serde(untagged)]
pub(super) enum StatusDocumentReply {
  Status(forge_status::rpc::StatusDocumentReply),
  Discussion(DiscussionSnapshot),
  Placement(DiscussionPlacement),
}

/// Execute a Status context operation and publish any returned source.
pub(super) async fn context(
  status: &StatusService,
  sources: &SourceDocumentService,
  request: StatusContextRequest,
) -> Result<StatusContextReply> {
  Ok(match status.context_operation(request).await? {
    StatusContextOutcome::Reply(reply) => StatusContextReply::Status(reply),
    StatusContextOutcome::Text { document, title, contents } => {
      StatusContextReply::Text(sources.open_text(document, title, contents)?)
    },
  })
}

/// Execute a Status document operation and perform any required history object access.
pub(super) async fn document(
  status: &StatusService,
  request: StatusRequest,
  context: &RequestContext,
) -> Result<StatusDocumentReply> {
  Ok(match status.document_operation(request, context).await? {
    StatusDocumentOutcome::Reply(reply) => StatusDocumentReply::Status(reply),
    StatusDocumentOutcome::Capture { data_root, workspace, source } => {
      StatusDocumentReply::Discussion(status_anchor::capture(data_root, workspace, source).await?)
    },
    StatusDocumentOutcome::Map { data_root, source, blob, ranges } => {
      StatusDocumentReply::Placement(status_anchor::translate(data_root, source, blob, ranges).await?)
    },
  })
}
