//! Decode permission changes that can interrupt and restart a turn.

use super::*;
use crate::protocol::configuration::{ConfigurationAction, ConfigurationReceipt, SetPermission};
use crate::session::command::{
    Command, CommandId, CommandRequest, ConfigurationChange, PermissionChange,
};
use serde::Deserialize;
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
    })
}

/// Submit one immutable policy change and wait for committed policy plus any required handoff.
pub(super) async fn apply(
    handle: &SessionHandle,
    request: &Request,
    messages: &MessageSender,
) -> Result<()> {
    let command = decode_command(request)?;
    let id = command.id.clone();
    let result = handle.execute_command(command, messages).await;
    let response =
        ConfigurationReceipt::response(request, id, ConfigurationAction::Permission, result)?;
    messages.send_control_response(response).await?;
    Ok(())
}
