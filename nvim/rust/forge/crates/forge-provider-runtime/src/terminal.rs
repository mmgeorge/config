use forge_provider_api::terminal::{
    BackgroundTerminal, TerminalId, TerminalInventory, TerminalInventoryError,
};
use serde_json::Value;

/// Normalize the selected terminal rows and preserve the first occurrence of each ID.
pub fn parse_snapshot(
    rows: Option<&Value>,
    identity: &str,
    include: impl Fn(&Value) -> bool,
) -> Result<TerminalInventory, TerminalInventoryError> {
    let rows = rows
        .and_then(Value::as_array)
        .ok_or(TerminalInventoryError::MissingInventory)?;
    let mut terminal = Vec::new();
    for row in rows {
        if !include(row) {
            continue;
        }
        let id = terminal_identity(row, identity)?;
        let command = row
            .get("command")
            .and_then(Value::as_str)
            .ok_or(TerminalInventoryError::MissingCommand)?;
        if !terminal
            .iter()
            .any(|item: &BackgroundTerminal| item.id == id)
        {
            terminal.push(BackgroundTerminal {
                id,
                command: forge_shell::command::display_command(
                    command,
                    forge_shell::shell::CommandShell::default(),
                )
                .source,
            });
        }
    }
    Ok(TerminalInventory::observed(terminal))
}

/// Validate the native identity before returning a cancellable terminal.
pub fn terminal_identity(row: &Value, field: &str) -> Result<TerminalId, TerminalInventoryError> {
    let id = row
        .get(field)
        .and_then(Value::as_str)
        .ok_or(TerminalInventoryError::MissingIdentity)?;
    TerminalId::new(id).map_err(|_| TerminalInventoryError::InvalidIdentity)
}
