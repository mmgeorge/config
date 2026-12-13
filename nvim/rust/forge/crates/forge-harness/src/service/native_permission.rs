//! Normalize execution permission intent while the exchange owner chooses collection and restart.

use super::*;
use crate::exchange::command::{
    Command, CommandId, CommandRequest, ConfigurationChange, ExecuteCommandError, InputControl,
    PermissionChange,
};

/// Recognize supported compatibility routes without exposing internal restart stages.
pub(super) fn handles(request: &Request) -> bool {
    request.method == "session.active.permission.set"
        || request.method == "session.active.command.apply"
            && request.params["action"] == "permission"
}

/// Decode execution-policy intent without accepting caller-controlled restart authority.
pub(super) fn decode_command(request: &Request) -> Result<CommandRequest> {
    #[derive(serde::Deserialize)]
    #[serde(rename_all = "snake_case")]
    enum Action {
        Permission,
    }
    #[derive(serde::Deserialize)]
    #[serde(deny_unknown_fields)]
    struct Selection {
        operation_id: Option<String>,
        #[serde(rename = "action")]
        _action: Option<Action>,
        change: crate::task::PermissionChange,
    }
    let Selection {
        operation_id,
        _action: _,
        change,
    } = serde_json::from_value(request.params.clone())?;
    let id = CommandId::new(operation_id.unwrap_or_else(|| uuid::Uuid::new_v4().to_string()))?;
    Ok(CommandRequest {
        id,
        command: Command::ConfigureSession(ConfigurationChange::Permission(
            PermissionChange::ExecutionPolicy { change },
        )),
        input_control: InputControl::AtExecution,
    })
}

/// Submit one immutable policy change and wait for committed policy plus any required handoff.
pub(super) async fn apply(
    controller: &SessionController,
    request: &Request,
    messages: &MessageSender,
) -> Result<()> {
    let command = decode_command(request)?;
    let id = command.id.clone();
    let result = controller.execute_command(command, messages).await;
    let response = match result {
        Ok(result) => {
            let mut response = json!({
                "id":result.id.as_str(),"action":"permission","state":"completed",
                "sequence":result.sequence,"revision":result.revision,"outcome":result.outcome,
            });
            if result.outcome.configuration_resume_failed() {
                super::command::mark_configuration_resume_failure(&mut response);
            }
            Response::success(request.id, response)?
        }
        Err(ExecuteCommandError::Failed(error)) => Response::success(
            request.id,
            json!({
                "id":id.as_str(),"action":"permission","state":"failed","error":error.to_string(),"error_code":error.code(),
            }),
        )?,
        Err(
            error
            @ (ExecuteCommandError::OutcomeUncommitted | ExecuteCommandError::ObservationLost),
        ) => Response::success(
            request.id,
            json!({
                "id":id.as_str(),"action":"permission","state":"outcome_unknown","error":error.to_string(),"error_code":error.code(),
            }),
        )?,
        Err(error) => Response::failure(request.id, error.code(), error.to_string()),
    };
    messages.send_control_response(response).await?;
    Ok(())
}
