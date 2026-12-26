use super::send_result;
use crate::error::Result;
use forge_buffer::identity::DocumentId;
use forge_protocol::{message::Request, outbound::MessageSender};
use serde::Deserialize;

pub(crate) enum Route {
    SessionDocument,
    UtilitySettings,
    SessionInitialize,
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
    harness: &forge_harness_service::HarnessService,
    sources: &forge_source_view::source_document::SourceDocumentService,
    session_id: Option<String>,
    mut request: Request,
    sink: &MessageSender,
) -> Result<()> {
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
                send_result(sink, request.id, result).await?;
                return Ok(());
            }
            let params = request.take_params()?;
            let result = harness.document(session_id, params).await?;
            send_result(sink, request.id, result).await?;
        }
        Route::UtilitySettings => {
            let result = forge_harness::settings::utility::apply_async(
                harness.sessions.providers,
                request.take_params()?,
            )
            .await?;
            send_result(sink, request.id, result).await?;
        }
        Route::SessionInitialize => {
            harness
                .sessions
                .initialize_session(request.id, request.take_params()?, sink)
                .await?;
        }
    }
    Ok(())
}
