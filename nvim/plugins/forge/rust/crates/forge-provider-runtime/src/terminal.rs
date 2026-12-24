use forge_provider_api::terminal::{
    BackgroundTerminal, TerminalId, TerminalInventory, TerminalInventoryError,
};
/// Display fields selected by each adapter after applying native ownership and liveness rules.
pub struct TerminalRow<'a> {
    /// Native identity, validated before displaying or cancelling a terminal.
    pub id: Option<&'a str>,
    /// Native command text, required for display only.
    pub command: Option<&'a str>,
}

/// Normalize the selected terminal rows and preserve the first occurrence of each ID.
pub fn parse_snapshot<'a>(
    rows: impl IntoIterator<Item = TerminalRow<'a>>,
) -> Result<TerminalInventory, TerminalInventoryError> {
    let mut terminal = Vec::new();
    for row in rows {
        let id = terminal_identity(row.id)?;
        let command = row.command.ok_or(TerminalInventoryError::MissingCommand)?;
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
    Ok(TerminalInventory::complete(terminal))
}

/// Validate the native identity before returning a cancellable terminal.
pub fn terminal_identity(id: Option<&str>) -> Result<TerminalId, TerminalInventoryError> {
    let id = id.ok_or(TerminalInventoryError::MissingIdentity)?;
    TerminalId::new(id).map_err(|_| TerminalInventoryError::InvalidIdentity)
}
