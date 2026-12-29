use {
  forge_buffer::{identity::DocumentId, input::DocumentInput},
  forge_harness::{harness::sessions::SessionViewReply, session::timeline::ViewRequest},
  forge_source_view::source_document::SourceOpen,
  serde::{Deserialize, Serialize},
};

/// Read a session view or open saved diff source in the host's document service.
#[derive(Deserialize)]
#[serde(untagged)]
pub(super) enum SessionDocumentRequest {
  Source(SessionSourceRequest),
  View(ViewRequest),
}

/// Wire responses for session view operations and saved diff source.
#[derive(Serialize)]
#[serde(untagged)]
pub(super) enum SessionDocumentReply {
  Source(SourceOpen),
  View(SessionViewReply),
}

/// Open a saved diff as an independently owned source document.
#[derive(Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
pub(super) enum SessionSourceRequest {
  OpenDiff {
    document: DocumentId,
    input: DocumentInput,
  },
}
