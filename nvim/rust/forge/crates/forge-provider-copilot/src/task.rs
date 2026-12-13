use forge_provider_api::terminal::{TerminalId, TerminalInventory, TerminalInventoryError};
use forge_provider_runtime::terminal::terminal_identity;
use serde_json::Value;

/// Restrict the task list to shells that the binding can manage.
pub(crate) fn parse_snapshot(value: &Value) -> Result<TerminalInventory, TerminalInventoryError> {
    forge_provider_runtime::terminal::parse_snapshot(
        value.get("tasks"),
        "id",
        copilot_background_shell,
    )
}

/// Read cancellable Copilot task identities without requiring terminal display metadata.
pub(crate) fn copilot_task_identities(
    tasks: &[Value],
) -> Result<Vec<TerminalId>, TerminalInventoryError> {
    let mut identities = Vec::new();
    for task in tasks.iter().filter(|task| copilot_background_shell(task)) {
        let id = terminal_identity(task, "id")?;
        if !identities.contains(&id) {
            identities.push(id);
        }
    }
    Ok(identities)
}

/// Apply the same native ownership and liveness selection to display and collection.
fn copilot_background_shell(row: &Value) -> bool {
    row.get("type").and_then(Value::as_str) == Some("shell")
        && matches!(
            row.get("status").and_then(Value::as_str),
            Some("running" | "idle")
        )
        && row.get("executionMode").and_then(Value::as_str) != Some("sync")
        && (row.get("attachmentMode").and_then(Value::as_str) != Some("attached")
            || row.get("executionMode").and_then(Value::as_str) == Some("background"))
}
