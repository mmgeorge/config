//! Decode settings intent and observe the exchange owner's finite command completion.

use super::*;
use crate::exchange::command::{
    Command, CommandId, CommandRequest, ConfigurationChange, InputControl,
    SessionConfigurationPatch,
};
use crate::protocol::configuration::{ConfigurationAction, ConfigurationReceipt, ConfigureSession};
use forge_protocol::RpcRequest;
use serde::Deserialize;

/// Recognize settings intent without excluding a separate question-model mutation path.
pub(super) fn handles(request: &Request) -> bool {
    request.method == "session.active.command.apply"
        && requested_action(request) == Some("configure")
        || request.method == ConfigureSession::METHOD
}

/// Normalize transport metadata separately from the immutable settings patch.
pub(super) fn decode_command(request: &Request) -> Result<CommandRequest> {
    let (operation_id, patch) = if request.method == "session.active.command.apply" {
        #[derive(serde::Deserialize)]
        #[serde(rename_all = "snake_case")]
        enum Action {
            Configure,
        }
        #[derive(serde::Deserialize)]
        #[serde(deny_unknown_fields)]
        struct Selection {
            #[serde(rename = "action")]
            _action: Action,
            #[serde(default, deserialize_with = "operation_id")]
            operation_id: Option<String>,
            config: SessionConfigurationPatch,
        }
        fn operation_id<'de, D: serde::Deserializer<'de>>(
            input: D,
        ) -> std::result::Result<Option<String>, D::Error> {
            String::deserialize(input).map(Some)
        }
        let Selection {
            operation_id,
            config,
            ..
        } = Selection::deserialize(&request.params)?;
        (operation_id, config)
    } else {
        ConfigureSession::deserialize(&request.params)?.into_patch()?
    };
    let id = CommandId::new(operation_id.unwrap_or_else(|| uuid::Uuid::new_v4().to_string()))?;
    Ok(CommandRequest {
        id,
        command: Command::ConfigureSession(ConfigurationChange::Settings(Box::new(patch))),
        input_control: InputControl::AtExecution,
    })
}

/// Submit one settings command; its caller never owns collection or the replacement response.
pub(super) async fn apply(
    controller: &SessionController,
    request: &Request,
    messages: &MessageSender,
) -> Result<()> {
    let command = decode_command(request)?;
    let id = command.id.clone();
    if tracing::enabled!(tracing::Level::TRACE) {
        let settings = request.params.get("config").unwrap_or(&request.params);
        if let Some(fields) = settings.as_object() {
            for setting in fields.keys().filter(|key| *key != "operation_id") {
                tracing::trace!(
                    event_name = "session.configure",
                    session_id = controller.observer.session_id(),
                    request_id = request.id,
                    command_id = id.as_str(),
                    setting = setting.as_str(),
                );
            }
        }
    }
    let result = controller.execute_command(command, messages).await;
    let response =
        ConfigurationReceipt::response(request, id, ConfigurationAction::Configure, result)?;
    messages.send_control_response(response).await?;
    Ok(())
}
