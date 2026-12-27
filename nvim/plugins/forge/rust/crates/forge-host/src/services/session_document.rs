use {
  forge_rpc_macros::commands,
  crate::error::Result,
  forge_buffer::{identity::DocumentId, input::DocumentInput},
  forge_harness::{
    harness::sessions::{HarnessHost, SessionViewReply},
    session::timeline::ViewRequest,
  },
  forge_source_view::source_document::{SourceDocumentService, SourceOpen},
  serde::{Deserialize, Serialize},
  std::sync::Arc,
};

pub(crate) struct SessionDocuments {
  pub(crate) harness: Arc<HarnessHost>,
  pub(crate) sources: Arc<SourceDocumentService>,
}

#[commands]
impl SessionDocuments {
  #[command("session.active.document")]
  async fn session_document(
    &self,
    params: SessionDocumentRequest,
    context: &forge_protocol::RequestContext,
  ) -> Result<SessionDocumentReply> {
    let session = context.session_id().map(str::to_owned);
    match params {
      SessionDocumentRequest::Source(SessionSourceRequest::OpenDiff { document, input }) => {
        let source = self.harness.saved_diff(session, input).await?;
        let result = self.sources.open_saved_diff(document, "Saved diff".into(), source).await?;
        Ok(SessionDocumentReply::Source(result))
      },
      SessionDocumentRequest::View(params) => {
        Ok(SessionDocumentReply::View(self.harness.view(session, params).await?))
      },
    }
  }
}

/// Read a session view or open saved diff source in the host's document service.
#[derive(Deserialize)]
#[serde(untagged)]
enum SessionDocumentRequest {
  Source(SessionSourceRequest),
  View(ViewRequest),
}

/// Wire responses for session view operations and saved diff source.
#[derive(Serialize)]
#[serde(untagged)]
enum SessionDocumentReply {
  Source(SourceOpen),
  View(SessionViewReply),
}

/// Open a saved diff as an independently owned source document.
#[derive(Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
enum SessionSourceRequest {
  OpenDiff {
    document: DocumentId,
    input: DocumentInput,
  },
}
