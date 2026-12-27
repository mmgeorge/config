//! Decode and apply session configuration at the RPC boundary.

use {
  super::*,
  crate::{
    protocol::configuration::{
      ConfigurationAction, ConfigurationReceipt, ConfigurationState, ConfigureSession,
      SetPermission,
    },
    session::command::{
      Command, CommandId, CommandOutcome, CommandRequest, CommandResult, ConfigurationChange,
      ConfigurationOutcome, ExecuteCommandError, PermissionChange, SessionConfigurationPatch,
    },
  },
  forge_protocol::{Message, Responder, RpcRequest},
  serde::Deserialize,
};

/// A native configuration command and its RPC outcome policy.
pub(super) struct NativeConfiguration {
  command: CommandRequest,
  action: ConfigurationAction,
  direct: bool,
  settings: Vec<String>,
}

impl NativeConfiguration {
  /// Decode a settings patch or execution-policy change and retain trace field names.
  pub(super) fn decode(request: &Request, action: ConfigurationAction) -> Result<Self> {
    let command = match action {
      ConfigurationAction::Configure => decode_settings(request)?,
      ConfigurationAction::Permission => decode_permission(request)?,
    };
    let settings = if action == ConfigurationAction::Configure
      && tracing::enabled!(tracing::Level::TRACE)
    {
      request.params.get("config").unwrap_or(&request.params).as_object()
        .into_iter()
        .flat_map(|fields| fields.keys())
        .filter(|key| *key != "operation_id")
        .cloned()
        .collect()
    }
    else {
      Vec::new()
    };
    Ok(Self { command, action, direct: request.method == ConfigureSession::METHOD, settings })
  }
}

/// Apply a native configuration command and send its recorded result.
pub(super) async fn apply_native(
  handle: &SessionHandle,
  message: Message<NativeConfiguration, ConfigurationReceipt>,
  turn: crate::session::RequestTurn,
) -> Result<()> {
  let (patch, reply) = message.into_parts();
  execute(handle, patch, reply, turn).await
}

/// Apply settings already saved at this revision to the live session.
pub(super) async fn apply_saved_settings<T: From<ConfigurationReceipt> + serde::Serialize>(
  handle: &SessionHandle,
  operation_id: String,
  revision: u64,
  reply: Responder<T>,
  turn: crate::session::RequestTurn,
) -> Result<()> {
  let command = CommandRequest {
    id: CommandId::new(operation_id)?,
    command: Command::ConfigureSession(ConfigurationChange::Settings(Box::new(
      SessionConfigurationPatch::application(revision),
    ))),
  };
  let patch = NativeConfiguration {
    command,
    action: ConfigurationAction::Configure,
    direct: false,
    settings: Vec::new(),
  };
  execute(handle, patch, reply, turn).await
}

async fn execute<T: From<ConfigurationReceipt> + serde::Serialize>(
  handle: &SessionHandle,
  patch: NativeConfiguration,
  reply: Responder<T>,
  turn: crate::session::RequestTurn,
) -> Result<()> {
  let NativeConfiguration { command, action, direct, settings } = patch;
  let id = command.id.clone();
  for setting in settings {
    tracing::trace!(
      event_name = "session.configure",
      session_id = handle.services.view.session_id(),
      request_id = reply.id(),
      command_id = id.as_str(),
      setting = setting.as_str(),
    );
  }
  let result = handle.execute_command(command, reply.sender(), turn).await;
  match configuration_response(direct, id, action, result) {
    Ok(receipt) => reply.send_control(receipt.into()).await?,
    Err(error) => reply.fail_control(error.code(), error.to_string()).await?,
  }
  Ok(())
}

/// Decode a local policy operation into its session command.
pub(super) fn decode_local(request: &Request, method: RuntimeMethod) -> Result<CommandRequest> {
  #[derive(Deserialize)]
  #[serde(deny_unknown_fields)]
  struct PolicyRequest<T> {
    #[serde(default, rename = "operation_id")]
    _operation_id: Option<serde::de::IgnoredAny>,
    #[serde(flatten)]
    patch: T,
  }
  ensure!(request.params.is_object(), "configuration parameters must be an object");
  let identity =
    OperationIdentity::deserialize(&request.params).context("operation_id must be a string")?;
  let id = CommandId::new(
    identity
      .operation_id
      .unwrap_or_else(|| uuid::Uuid::new_v4().to_string()),
  )?;
  let change = match method {
    RuntimeMethod::SessionCheckEditingSet => {
      #[derive(serde::Deserialize)]
      #[serde(deny_unknown_fields)]
      struct Selection {
        enabled: bool,
      }
      let Selection { enabled } = PolicyRequest::<Selection>::deserialize(&request.params)?.patch;
      ConfigurationChange::Permission(PermissionChange::SetCheckEditing { enabled })
    },
    RuntimeMethod::SessionTuiTestToggle => {
      #[derive(Deserialize)]
      #[serde(deny_unknown_fields)]
      struct Toggle {
        #[serde(rename = "operation_id")]
        _operation_id: Option<serde::de::IgnoredAny>,
      }
      Toggle::deserialize(&request.params).context("tui-test toggle takes no arguments")?;
      ConfigurationChange::Permission(PermissionChange::ToggleTuiTest)
    },
    _ => unreachable!("only local configuration methods use this decoder"),
  };
  Ok(CommandRequest { id, command: Command::ConfigureSession(change) })
}

/// Apply a local policy command and return its recorded outcome.
pub(super) async fn apply_local(
  handle: &SessionHandle,
  message: Message<CommandRequest, super::command::CompletedCommand>,
  turn: crate::session::RequestTurn,
) -> Result<()> {
  let (command, reply) = message.into_parts();
  match handle.execute_command(command, reply.sender(), turn).await {
    Ok(result) if result.outcome.configuration_resume_failed() => reply.fail(
      CommandOutcome::CONFIGURATION_RESUME_FAILURE_CODE,
      CommandOutcome::CONFIGURATION_RESUME_FAILURE,
    ).await?,
    Ok(result) => reply.send(super::command::command_response(result)?).await?,
    Err(error) => reply.fail(error.code(), error.to_string()).await?,
  }
  Ok(())
}

/// Decode execution-policy intent without accepting caller-controlled restart
/// authority.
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

/// Preserve direct configure errors while command and permission callers
/// receive a receipt.
fn configuration_response(
  direct: bool,
  id: CommandId,
  action: ConfigurationAction,
  result: Result<CommandResult, ExecuteCommandError>,
) -> Result<ConfigurationReceipt, ExecuteCommandError> {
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
          CommandOutcome::Configured(ConfigurationOutcome::Settings { ask_model, .. }) => {
            ask_model.clone()
          },
          _ => None,
        });
      }
      if result.outcome.configuration_resume_failed() {
        receipt.state = ConfigurationState::Failed;
        receipt.error = Some(CommandOutcome::CONFIGURATION_RESUME_FAILURE.into());
        receipt.error_code = Some(CommandOutcome::CONFIGURATION_RESUME_FAILURE_CODE.into());
      }
      receipt.outcome = Some(result.outcome);
    },
    Err(error @ ExecuteCommandError::Failed(_)) if direct => return Err(error),
    Err(ExecuteCommandError::Failed(error)) => {
      receipt.state = ConfigurationState::Failed;
      receipt.error = Some(error.to_string());
      receipt.error_code = Some(error.code().into());
    },
    Err(
      error @ (ExecuteCommandError::OutcomeUncommitted
      | ExecuteCommandError::OutcomeUncommittedWithCause(_)
      | ExecuteCommandError::ReplyLost),
    ) => {
      receipt.state = ConfigurationState::OutcomeUnknown;
      receipt.error = Some(error.to_string());
      receipt.error_code = Some(error.code().into());
    },
    Err(error) => return Err(error),
  }
  Ok(receipt)
}
