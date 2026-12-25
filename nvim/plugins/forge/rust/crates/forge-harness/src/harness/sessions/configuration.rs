//! Decode and apply session configuration at the RPC boundary.

use super::*;
use crate::protocol::configuration::{
    ConfigurationAction, ConfigurationReceipt, ConfigurationState, ConfigureSession, SetPermission,
};
use crate::session::command::{
    CheckPreferencesUpdate, Command, CommandId, CommandOutcome, CommandRequest, CommandResult,
    ConfigurationChange, ConfigurationOutcome, ExecuteCommandError, PermissionChange,
    SessionConfigurationPatch,
};
use forge_protocol::RpcRequest;
use serde::Deserialize;

/// Select a supported transport spelling before entering the typed configuration path.
#[derive(Clone, Copy)]
pub(super) enum ConfigurationRoute {
    CheckEditing,
    TuiTest,
    CheckPreferences,
    CheckOverrides,
}

impl ConfigurationRoute {
    /// Identify the configuration operation requested by the editor.
    pub(super) fn decode(request: &Request) -> Option<Self> {
        match request.method.as_str() {
            "session.active.check.override" => Some(Self::CheckOverrides),
            "session.active.check.editing.set" => Some(Self::CheckEditing),
            "session.active.tui_test.toggle" => Some(Self::TuiTest),
            "session.active.configure" => {
                #[derive(Deserialize)]
                #[serde(deny_unknown_fields)]
                struct PreferenceKeys {
                    #[serde(default, deserialize_with = "supplied")]
                    check_timing: Option<serde::de::IgnoredAny>,
                    #[serde(default, deserialize_with = "supplied")]
                    automatic_checks: Option<serde::de::IgnoredAny>,
                    #[serde(rename = "operation_id")]
                    _operation_id: Option<serde::de::IgnoredAny>,
                }
                let keys = PreferenceKeys::deserialize(&request.params).ok()?;
                (keys.check_timing.is_some() || keys.automatic_checks.is_some())
                    .then_some(Self::CheckPreferences)
            }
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
    let id = command.id.clone();
    if action == ConfigurationAction::Configure {
        trace_settings(handle, request, &id);
    }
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
        ConfigurationRoute::CheckPreferences => {
            let patch =
                PolicyRequest::<CheckPreferencesUpdate>::deserialize(&request.params)?.patch;
            ConfigurationChange::CheckPreferences(patch)
        }
        ConfigurationRoute::CheckOverrides => {
            let values = PolicyRequest::<crate::session::checks::CheckOverrides>::deserialize(
                &request.params,
            )?
            .patch;
            if let Some(previous) = handle.sender.command_status(id.clone()).await? {
                let Command::ConfigureSession(ConfigurationChange::CheckPreferences(patch)) =
                    &previous.request.command
                else {
                    crate::error::bail!(
                        "command identity was reused for a different configuration"
                    );
                };
                ensure!(
                    patch
                        .overrides()
                        .is_some_and(|selection| selection.values() == &values),
                    "command identity was reused for different check preferences"
                );
                ConfigurationChange::CheckPreferences(patch.clone())
            } else {
                let session_view = &handle.services.view;
                let runtime = session_view.session_cache.runtime()?;
                let configuration = crate::session::checks::load_effective(
                    session_view.input.workspace(),
                    &session_view.data_root,
                )?;
                ConfigurationChange::CheckPreferences(CheckPreferencesUpdate::capture_overrides(
                    runtime.active_task.as_ref(),
                    configuration.digest,
                    values,
                )?)
            }
        }
    };
    let command = Command::ConfigureSession(change);
    let result = handle
        .execute_command(
            CommandRequest {
                id,
                command: command.clone(),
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
        Ok(result) => {
            Response::success(request.id, handle.command_response(&command, &result)?)?
        }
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
        ..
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
                receipt.error_code =
                    Some(CommandOutcome::CONFIGURATION_RESUME_FAILURE_CODE.into());
            }
            receipt.outcome = Some(result.outcome);
        }
        Err(ExecuteCommandError::Failed(error))
            if request.method == ConfigureSession::METHOD =>
        {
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
