//! Commit local configuration only when its command reaches the session owner.

use super::command::{Command, ConfigurationChange, ConfigurationOutcome, PermissionChange};
use super::command_queue::QueuedCommand;
use super::services::SessionServices;

/// Commit a validated local policy without taking native execution or cleanup ownership.
pub(super) fn apply_configuration(
    command: &QueuedCommand,
    services: &SessionServices,
    live: &mut crate::session::Session,
) -> Result<ConfigurationOutcome, ConfigurationCommitError> {
    let outcome = commit_configuration(command, services, live)?;
    let snapshot = services
        .view
        .snapshot()
        .map_err(ConfigurationCommitError::Snapshot)?;
    services
        .editor
        .send_batch(vec![
            forge_protocol::message::SessionEvent::new(
                services.view.session_id().into(),
                forge_protocol::contract::SessionEventName::SessionConfigured,
                crate::session::event::EventDetails::Configuration {
                    snapshot: &snapshot,
                    operation_id: command.request.id.as_str(),
                },
            )
            .expect("session event is serializable"),
        ])
        .map_err(ConfigurationCommitError::SendUpdates)?;
    Ok(outcome)
}

/// Apply the local policy before sending the updated view.
fn commit_configuration(
    command: &QueuedCommand,
    services: &SessionServices,
    live: &mut crate::session::Session,
) -> Result<ConfigurationOutcome, ConfigurationCommitError> {
    let view = &services.view;
    let change = match &command.request.command {
        Command::ConfigureSession(change) => change,
        Command::Task(_)
        | Command::CancelExchange(_)
        | Command::CompactContext(_)
        | Command::Input { .. }
        | Command::Rollback(_) => {
            unreachable!("configuration effects require an active configuration command")
        }
    };
    match change {
        ConfigurationChange::Permission(PermissionChange::SetCheckEditing { enabled }) => {
            super::provider_settings::set_check_editing(live, *enabled)
                .map_err(ConfigurationCommitError::Settings)?;
            Ok(ConfigurationOutcome::CheckEditing {
                enabled: *enabled,
                resume_failed: false,
            })
        }
        ConfigurationChange::Permission(PermissionChange::ToggleTuiTest) => {
            let enabled = view
                .toggle_tui_test()
                .map_err(ConfigurationCommitError::Settings)?;
            Ok(ConfigurationOutcome::TuiTest { enabled })
        }
        ConfigurationChange::Settings(_)
        | ConfigurationChange::Permission(PermissionChange::ExecutionPolicy { .. }) => {
            unreachable!("execution policy uses the staged native configuration path")
        }
    }
}

/// Explain why a configuration change could not be committed.
#[derive(Debug, thiserror::Error)]
pub(super) enum ConfigurationCommitError {
    /// The committed policy could not be sent to the editor.
    #[error("could not send configuration update: {0}")]
    SendUpdates(#[source] super::editor::EditorError),
    /// The committed policy snapshot could not be read.
    #[error("configuration snapshot failed: {0}")]
    Snapshot(#[source] crate::error::HarnessError),
    /// The existing settings store could not commit or read back the selected policy.
    #[error("configuration settings commit failed: {0}")]
    Settings(#[source] crate::error::HarnessError),
}
