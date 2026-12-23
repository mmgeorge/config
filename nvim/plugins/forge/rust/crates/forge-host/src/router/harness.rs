use super::{reply, send_completed_result};
use crate::error::{Result, ensure};
use crate::rpc::InitializeSession;
use forge_buffer::identity::DocumentId;
use forge_protocol::{
    contract::SessionEventName,
    message::{Request, SessionEvent},
    outbound::MessageSender,
};
use serde::Deserialize;

pub(crate) enum Route {
    SessionDocument,
    BackgroundSessionDocument,
    BackgroundSettings,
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
                send_completed_result(sink, request.id, result).await?;
                return Ok(());
            }
            let params = request.take_params()?;
            let result = harness.document(session_id, params).await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::BackgroundSessionDocument => {
            let result = harness
                .sessions
                .background
                .timeline(request.take_params()?)
                .await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::BackgroundSettings => {
            let result = forge_harness::settings::utility::dispatch(
                harness.sessions.providers,
                request.take_params()?,
            )
            .await?;
            send_completed_result(sink, request.id, result).await?;
        }
        Route::SessionInitialize => {
            ensure!(
                request.params.is_object(),
                "session.initialize requires an object"
            );
            let attachment = request
                .params
                .as_object_mut()
                .and_then(|fields| fields.remove("attachment"));
            let use_saved_provider = request
                .params
                .as_object_mut()
                .and_then(|fields| fields.remove("use_saved_provider"))
                .map(serde_json::from_value::<bool>)
                .transpose()?
                .unwrap_or(false);
            let InitializeSession {
                services_only,
                mut initialize,
            } = request.take_params()?;
            if use_saved_provider
                && initialize.session_id.is_none()
                && let Some(saved) = harness
                    .sessions
                    .provider_preference(std::path::Path::new(&initialize.data_root), None)?
                && let Some(launch) = initialize
                    .provider_launch_by_provider
                    .iter()
                    .find(|(id, _)| id.as_str() == saved)
                    .map(|(_, launch)| launch.clone())
            {
                initialize.provider = launch;
            }
            let response = if services_only {
                harness.initialize_services(request.id, initialize).await?
            } else if attachment.is_some() {
                harness
                    .open_interactive_session(request.id, initialize)
                    .await?
            } else {
                harness.open_session(request.id, initialize).await?
            };
            #[derive(Deserialize)]
            struct OpenedSession {
                session: SessionId,
            }
            #[derive(Deserialize)]
            struct SessionId {
                id: String,
            }
            let opened_session = if services_only {
                None
            } else {
                response
                    .decode_result::<OpenedSession>()?
                    .map(|snapshot| snapshot.session.id)
            };
            if let (Some(id), Some(attachment)) = (&opened_session, attachment.as_ref()) {
                harness
                    .sessions
                    .attach_initial(id, response, attachment, sink)
                    .await?;
                return Ok(());
            }
            sink.send_response(response).await?;
            if let Some(session_id) = opened_session
                && let Err(error) = harness
                    .sessions
                    .start_provider_session(&session_id, sink)
                    .await
            {
                sink.send_event(SessionEvent::new(
                    session_id,
                    SessionEventName::ProviderEvent,
                    reply::ProviderEvent::Error {
                        text: format!(
                            "Provider initialization failed: {}",
                            forge_harness::history::error_message(&error)
                        ),
                    },
                )?)
                .await?;
            }
        }
    }
    Ok(())
}
