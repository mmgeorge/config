use forge_provider_api::terminal::{TerminalId, TerminalInventory, TerminalInventoryError};
use forge_provider_runtime::terminal::{TerminalRow, terminal_identity};

/// Restrict the task list to shells that the binding can manage.
pub(crate) fn parse_snapshot<'a>(
    tasks: impl Iterator<Item = Task<'a>>,
) -> Result<TerminalInventory, TerminalInventoryError> {
    forge_provider_runtime::terminal::parse_snapshot(background_shells(tasks).map(|task| {
        TerminalRow {
            id: task.id,
            command: task.command,
        }
    }))
}

/// Read cancellable Copilot task identities without requiring terminal display metadata.
pub(crate) fn copilot_task_identities<'a>(
    tasks: impl Iterator<Item = Task<'a>>,
) -> Result<Vec<TerminalId>, TerminalInventoryError> {
    let mut identities = Vec::new();
    for task in background_shells(tasks) {
        let id = terminal_identity(task.id)?;
        if !identities.contains(&id) {
            identities.push(id);
        }
    }
    Ok(identities)
}

#[derive(Default, serde::Deserialize)]
#[serde(default, rename_all = "camelCase")]
pub(crate) struct Task<'a> {
    #[serde(rename = "type")]
    kind: Option<&'a str>,
    status: Option<&'a str>,
    #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
    id: Option<&'a str>,
    #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
    command: Option<&'a str>,
    #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
    execution_mode: Option<&'a str>,
    #[serde(borrow, deserialize_with = "crate::transport::wire::optional")]
    attachment_mode: Option<&'a str>,
}

/// Apply the same native ownership and liveness selection to display and collection.
fn background_shells<'a>(tasks: impl Iterator<Item = Task<'a>>) -> impl Iterator<Item = Task<'a>> {
    tasks.filter(|task| {
        task.kind == Some("shell")
            && matches!(task.status, Some("running" | "idle"))
            && task.execution_mode != Some("sync")
            && (task.attachment_mode != Some("attached")
                || task.execution_mode == Some("background"))
    })
}
