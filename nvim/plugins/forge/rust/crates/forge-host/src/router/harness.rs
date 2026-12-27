use {
  super::reply,
  crate::error::Result,
  forge_buffer::identity::DocumentId,
  forge_protocol::message::Request,
  serde::Deserialize,
};

pub(crate) enum Route {
  SessionDocument,
  UtilitySettings,
}

#[derive(Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
enum SessionSourceRequest {
  OpenDiff {
    document: DocumentId,
    input: forge_buffer::input::DocumentInput,
  },
}

pub(super) async fn route(
  operation: Route,
  harness: &forge_harness::harness::sessions::HarnessHost,
  sources: &forge_source_view::source_document::SourceDocumentService,
  session_id: Option<String>,
  mut request: Request,
) -> Result<reply::Payload> {
  match operation {
    Route::SessionDocument => {
      #[derive(Deserialize)]
      struct Operation<'a> {
        operation: &'a str,
      }
      if request
        .decode_params::<Operation>()
        .is_ok_and(|value| value.operation == "open_diff")
      {
        let SessionSourceRequest::OpenDiff { document, input } = request.take_params()?;
        let text = harness.saved_diff(session_id, input).await?;
        let result = sources
          .open_saved_diff(document, "Saved diff".into(), text)
          .await?;
        return reply::encode(result);
      }
      let params = request.take_params()?;
      let result = harness.view(session_id, params).await?;
      reply::encode(result)
    },
    Route::UtilitySettings => {
      let result =
        forge_harness::settings::utility::apply_async(harness.providers, request.take_params()?)
          .await?;
      reply::encode(result)
    },
  }
}
