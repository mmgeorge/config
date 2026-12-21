//! Decode local policy requests once and observe the command owner's typed completion.

use super::*;
use crate::exchange::command::{
    CheckPreferencesUpdate, Command, CommandId, CommandOutcome, CommandRequest, ConfigurationChange,
    InputControl, InputTimeoutConfiguration, PermissionChange,
};

/// Select a supported transport spelling before entering the typed configuration path.
#[derive(Clone, Copy)]
enum ConfigurationRoute {
    CheckEditing,
    TuiTest,
    CheckPreferences,
    CheckOverrides,
    InputTimeouts,
}

impl ConfigurationRoute {
    /// Decode external method spelling without exposing it to the owner.
    fn decode(request: &Request) -> Option<Self> {
        match request.method.as_str() {
            "session.active.check.override" => Some(Self::CheckOverrides),
            "session.active.check.editing.set" => Some(Self::CheckEditing),
            "session.active.tui_test.toggle" => Some(Self::TuiTest),
            "session.active.input.timeout.configure" => Some(Self::InputTimeouts),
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

/// Recognize session policy routes handled by the configuration owner.
pub(super) fn handles(request: &Request) -> bool {
    ConfigurationRoute::decode(request).is_some()
}

/// Normalize a local policy patch, execute it in FIFO order, and translate only at the RPC boundary.
pub(super) async fn apply(
    controller: &SessionController,
    request: &Request,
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
    let change = match ConfigurationRoute::decode(request)
        .context("method is not a local configuration command")?
    {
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
            let values =
                PolicyRequest::<crate::checks::CheckOverrides>::deserialize(&request.params)?.patch;
            if let Some(previous) = controller.exchange_owner.command_status(id.clone()).await? {
                let Command::ConfigureSession(ConfigurationChange::CheckPreferences(patch)) =
                    previous.request.command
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
                ConfigurationChange::CheckPreferences(patch)
            } else {
                let snapshot = controller.observer.snapshot()?;
                let configuration = crate::checks::load_effective(
                    std::path::Path::new(&snapshot.session.workspace),
                    &controller.data_root,
                )?;
                ConfigurationChange::CheckPreferences(CheckPreferencesUpdate::capture_overrides(
                    snapshot.session.active_task.as_ref(),
                    configuration.digest,
                    values,
                )?)
            }
        }
        ConfigurationRoute::InputTimeouts => {
            let patch =
                PolicyRequest::<InputTimeoutConfiguration>::deserialize(&request.params)?.patch;
            ConfigurationChange::InputTimeouts(patch)
        }
    };
    let command = Command::ConfigureSession(change);
    let result = controller
        .execute_command(
            CommandRequest {
                id,
                command: command.clone(),
                input_control: InputControl::default(),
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
            Response::success(request.id, controller.command_response(&command, &result)?)?
        }
        Err(error) => Response::failure(request.id, error.code(), error.to_string()),
    };
    messages.send_response(response).await?;
    Ok(())
}
