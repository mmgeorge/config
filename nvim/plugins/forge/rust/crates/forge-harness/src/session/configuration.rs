//! Commit local configuration only when its command reaches the session owner.

use super::{
  command::{Command, ConfigurationChange, ConfigurationOutcome, PermissionChange},
  command_queue::QueuedCommand,
};

/// Commit a validated local policy without taking native execution or cleanup
/// ownership.
pub(super) fn apply_configuration(
  command: &QueuedCommand,
  live: &mut crate::session::SessionRuntime,
) -> Result<ConfigurationOutcome, ConfigurationCommitError> {
  let outcome = commit_configuration(command, live)?;
  let snapshot = live
    .view
    .snapshot()
    .map_err(ConfigurationCommitError::Snapshot)?;
  live.output
    .send(
      forge_protocol::message::SessionEvent::new(
        live.view.session_id().into(),
        forge_protocol::contract::SessionEventName::SessionConfigured,
        crate::session::event::EventDetails::Configuration {
          snapshot: &snapshot,
          operation_id: command.request.id.as_str(),
        },
      )
      .expect("session event is serializable"),
    )
    .map_err(ConfigurationCommitError::SendUpdates)?;
  Ok(outcome)
}

/// Apply the local policy before sending the updated view.
fn commit_configuration(
  command: &QueuedCommand,
  live: &mut crate::session::SessionRuntime,
) -> Result<ConfigurationOutcome, ConfigurationCommitError> {
  let change = match &command.request.command {
    Command::ConfigureSession(change) => change,
    Command::Task(_)
    | Command::CancelExchange(_)
    | Command::CompactContext(_)
    | Command::Input { .. }
    | Command::Rollback(_) => {
      unreachable!("configuration effects require an active configuration command")
    },
  };
  match change {
    ConfigurationChange::Permission(PermissionChange::SetCheckEditing { enabled }) => {
      super::provider_settings::set_check_editing(live, *enabled)
        .map_err(ConfigurationCommitError::Settings)?;
      Ok(ConfigurationOutcome::CheckEditing {
        enabled: *enabled,
        resume_failed: false,
      })
    },
    ConfigurationChange::Permission(PermissionChange::ToggleTuiTest) => {
      let enabled = toggle_tui_test(&live.view)
        .map_err(ConfigurationCommitError::Settings)?;
      Ok(ConfigurationOutcome::TuiTest { enabled })
    },
    ConfigurationChange::Settings(_)
    | ConfigurationChange::Permission(PermissionChange::ExecutionPolicy { .. }) => {
      unreachable!("execution policy uses the staged native configuration path")
    },
  }
}

/// Toggle the session's persisted tui-test setting.
fn toggle_tui_test(view: &super::SessionView) -> crate::error::Result<bool> {
  use crate::error::Context;
  let session = crate::history::ReadStore::current(&view.data_root)?
    .load_session(view.session_id())?
    .context("session is missing")?
    .details;
  let mut settings = crate::settings::SettingsStore::open(&view.data_root)?;
  let enabled = !settings
    .get(&session.workspace, &session.id, &session.provider)?
    .desired
    .tui_test
    .unwrap_or(false);
  settings.patch(
    crate::settings::SettingTarget {
      scope: crate::settings::SettingScope::Session,
      workspace: &session.workspace,
      session: &session.id,
    },
    &crate::settings::PortableSettings {
      tui_test: Some(enabled),
      ..Default::default()
    },
  )?;
  view.record_tui_test(enabled)?;
  Ok(enabled)
}

/// Explain why a configuration change could not be committed.
#[derive(Debug, thiserror::Error)]
pub(super) enum ConfigurationCommitError {
  /// The committed policy could not be sent to the editor.
  #[error("could not send configuration update: {0}")]
  SendUpdates(#[source] super::output::OutputError),
  /// The committed policy snapshot could not be read.
  #[error("configuration snapshot failed: {0}")]
  Snapshot(#[source] crate::error::HarnessError),
  /// The existing settings store could not commit or read back the selected
  /// policy.
  #[error("configuration settings commit failed: {0}")]
  Settings(#[source] crate::error::HarnessError),
}
