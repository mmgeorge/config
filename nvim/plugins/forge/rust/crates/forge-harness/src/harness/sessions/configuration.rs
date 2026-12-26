//! Decode and apply session configuration at the RPC boundary.

use super::*;
use crate::protocol::configuration::{
    ConfigurationAction, ConfigurationReceipt, ConfigurationState, ConfigureSession, SetPermission,
};
use crate::session::command::{
    Command, CommandId, CommandOutcome, CommandRequest, CommandResult, ConfigurationChange,
    ConfigurationOutcome, ExecuteCommandError, PermissionChange, SessionConfigurationPatch,
};
use forge_protocol::RpcRequest;
use serde::Deserialize;

/// Select a supported transport spelling before entering the typed configuration path.
#[derive(Clone, Copy)]
pub(super) enum ConfigurationRoute {
    CheckEditing,
    TuiTest,
}

impl ConfigurationRoute {
    /// Identify the configuration operation requested by the editor.
    pub(super) fn decode(request: &Request) -> Option<Self> {
        match request.method.as_str() {
            "session.active.check.editing.set" => Some(Self::CheckEditing),
            "session.active.tui_test.toggle" => Some(Self::TuiTest),
            _ => None,
        }
    }
}

/// Apply a native configuration command and send its recorded result.
pub(super) async fn apply_native(
    handle: &SessionHandle,
    request: &Request,
    action: ConfigurationAction,
    messages: &MessageSender,
) -> Result<()> {
    let command = match action {
        ConfigurationAction::Configure => decode_settings(request)?,
        ConfigurationAction::Permission => decode_permission(request)?,
    };
    if action == ConfigurationAction::Configure {
        trace_settings(handle, request, &command.id);
    }
    execute(handle, request, action, command, messages).await
}

/// Apply settings already saved at this revision to the live session.
pub(super) async fn apply_saved_settings(
    handle: &SessionHandle,
    request: &Request,
    operation_id: String,
    revision: u64,
    messages: &MessageSender,
) -> Result<()> {
    let command = CommandRequest {
        id: CommandId::new(operation_id)?,
        command: Command::ConfigureSession(ConfigurationChange::Settings(Box::new(
            SessionConfigurationPatch::application(revision),
        ))),
    };
    execute(
        handle,
        request,
        ConfigurationAction::Configure,
        command,
        messages,
    )
    .await
}

async fn execute(
    handle: &SessionHandle,
    request: &Request,
    action: ConfigurationAction,
    command: CommandRequest,
    messages: &MessageSender,
) -> Result<()> {
    let id = command.id.clone();
    let result = handle.execute_command(command, messages).await;
    let response = configuration_response(request, id, action, result)?;
    messages.send_control_response(response).await?;
    Ok(())
}

fn trace_settings(handle: &SessionHandle, request: &Request, id: &CommandId) {
    if !tracing::enabled!(tracing::Level::TRACE) {
        return;
    }
    let settings = request.params.get("config").unwrap_or(&request.params);
    if let Some(fields) = settings.as_object() {
        for setting in fields.keys().filter(|key| *key != "operation_id") {
            tracing::trace!(
                event_name = "session.configure",
                session_id = handle.services.view.session_id(),
                request_id = request.id,
                command_id = id.as_str(),
                setting = setting.as_str(),
            );
        }
    }
}

/// Normalize a local policy patch, execute it in FIFO order, and translate only at the RPC boundary.
pub(super) async fn apply_local(
    handle: &SessionHandle,
    request: &Request,
    route: ConfigurationRoute,
    messages: &MessageSender,
) -> Result<()> {
    #[derive(Deserialize)]
    #[serde(deny_unknown_fields)]
    struct PolicyRequest<T> {
        #[serde(default, rename = "operation_id")]
        _operation_id: Option<serde::de::IgnoredAny>,
        #[serde(flatten)]
        patch: T,
    }
    ensure!(
        request.params.is_object(),
        "configuration parameters must be an object"
    );
    let identity =
        OperationIdentity::deserialize(&request.params).context("operation_id must be a string")?;
    let id = CommandId::new(
        identity
            .operation_id
            .unwrap_or_else(|| uuid::Uuid::new_v4().to_string()),
    )?;
    let change = match route {
        ConfigurationRoute::CheckEditing => {
            #[derive(serde::Deserialize)]
            #[serde(deny_unknown_fields)]
            struct Selection {
                enabled: bool,
            }
            let Selection { enabled } =
                PolicyRequest::<Selection>::deserialize(&request.params)?.patch;
            ConfigurationChange::Permission(PermissionChange::SetCheckEditing { enabled })
        }
        ConfigurationRoute::TuiTest => {
            #[derive(Deserialize)]
            #[serde(deny_unknown_fields)]
            struct Toggle {
                #[serde(rename = "operation_id")]
                _operation_id: Option<serde::de::IgnoredAny>,
            }
            Toggle::deserialize(&request.params).context("tui-test toggle takes no arguments")?;
            ConfigurationChange::Permission(PermissionChange::ToggleTuiTest)
        }
    };
    let result = handle
        .execute_command(
            CommandRequest {
                id,
                command: Command::ConfigureSession(change),
            },
            messages,
        )
        .await;
    let response = match result {
        Ok(result) if result.outcome.configuration_resume_failed() => Response::failure(
            request.id,
            CommandOutcome::CONFIGURATION_RESUME_FAILURE_CODE,
            CommandOutcome::CONFIGURATION_RESUME_FAILURE,
        ),
        Ok(result) => Response::success(request.id, super::command::command_response(&result)?)?,
        Err(error) => Response::failure(request.id, error.code(), error.to_string()),
    };
    messages.send_response(response).await?;
    Ok(())
}

/// Decode execution-policy intent without accepting caller-controlled restart authority.
pub(super) fn decode_permission(request: &Request) -> Result<CommandRequest> {
    let SetPermission {
        operation_id,
        change,
    } = SetPermission::deserialize(&request.params)?;
    let id = CommandId::new(operation_id.unwrap_or_else(|| uuid::Uuid::new_v4().to_string()))?;
    Ok(CommandRequest {
        id,
        command: Command::ConfigureSession(ConfigurationChange::Permission(
            PermissionChange::ExecutionPolicy { change },
        )),
    })
}

/// Normalize transport metadata separately from the immutable settings patch.
fn decode_settings(request: &Request) -> Result<CommandRequest> {
    let (operation_id, patch) = ConfigureSession::deserialize(&request.params)?.into_patch()?;
    let id = CommandId::new(operation_id.unwrap_or_else(|| uuid::Uuid::new_v4().to_string()))?;
    Ok(CommandRequest {
        id,
        command: Command::ConfigureSession(ConfigurationChange::Settings(Box::new(patch))),
    })
}

/// Preserve direct configure errors while command and permission callers receive a receipt.
fn configuration_response(
    request: &Request,
    id: CommandId,
    action: ConfigurationAction,
    result: Result<CommandResult, ExecuteCommandError>,
) -> Result<Response> {
    let mut receipt = ConfigurationReceipt {
        id: id.as_str().to_owned(),
        action,
        state: ConfigurationState::Completed,
        sequence: None,
        revision: None,
        outcome: None,
        ask_model: None,
        error: None,
        error_code: None,
    };
    match result {
        Ok(result) => {
            receipt.sequence = Some(result.sequence);
            receipt.revision = Some(result.revision);
            if action == ConfigurationAction::Configure {
                receipt.ask_model = Some(match &result.outcome {
                    CommandOutcome::Configured(ConfigurationOutcome::Settings {
                        ask_model,
                        ..
                    }) => ask_model.clone(),
                    _ => None,
                });
            }
            if result.outcome.configuration_resume_failed() {
                receipt.state = ConfigurationState::Failed;
                receipt.error = Some(CommandOutcome::CONFIGURATION_RESUME_FAILURE.into());
                receipt.error_code = Some(CommandOutcome::CONFIGURATION_RESUME_FAILURE_CODE.into());
            }
            receipt.outcome = Some(result.outcome);
        }
        Err(ExecuteCommandError::Failed(error)) if request.method == ConfigureSession::METHOD => {
            return Ok(Response::failure(
                request.id,
                error.code(),
                error.to_string(),
            ));
        }
        Err(ExecuteCommandError::Failed(error)) => {
            receipt.state = ConfigurationState::Failed;
            receipt.error = Some(error.to_string());
            receipt.error_code = Some(error.code().into());
        }
        Err(
            error @ (ExecuteCommandError::OutcomeUncommitted
            | ExecuteCommandError::OutcomeUncommittedWithCause(_)
            | ExecuteCommandError::ReplyLost),
        ) => {
            receipt.state = ConfigurationState::OutcomeUnknown;
            receipt.error = Some(error.to_string());
            receipt.error_code = Some(error.code().into());
        }
        Err(error) => {
            return Ok(Response::failure(
                request.id,
                error.code(),
                error.to_string(),
            ));
        }
    }
    Ok(Response::success(request.id, receipt)?)
}
