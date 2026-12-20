//! Normalize execution permission intent while the exchange owner chooses collection and restart.

use super::*;
use crate::exchange::command::{
    Command, CommandId, CommandRequest, ConfigurationChange, InputControl, PermissionChange,
};
use crate::protocol::configuration::{ConfigurationAction, ConfigurationReceipt, SetPermission};
use forge_protocol::RpcRequest;
use serde::Deserialize;

/// Recognize supported compatibility routes without exposing internal restart stages.
pub(super) fn handles(request: &Request) -> bool {
    request.method == SetPermission::METHOD
        || request.method == "session.active.command.apply"
            && requested_action(request) == Some("permission")
}

/// Decode execution-policy intent without accepting caller-controlled restart authority.
pub(super) fn decode_command(request: &Request) -> Result<CommandRequest> {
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
    let response =
        ConfigurationReceipt::response(request, id, ConfigurationAction::Permission, result)?;
    messages.send_control_response(response).await?;
    Ok(())
}
