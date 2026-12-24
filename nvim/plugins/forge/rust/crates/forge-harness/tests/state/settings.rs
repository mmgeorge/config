#![allow(
    clippy::disallowed_methods,
    reason = "the fixture owns each history writer and checks recovery through a new connection"
)]

use super::fixtures::session;
use forge_harness::error::Result;
use forge_harness::history::HistoryStore;
use forge_harness::settings::{PortableSettings, SettingScope, SettingsStore};

/// An older provider callback cannot replace the confirmed layer while a newer one is pending.
#[test]
fn stale_application_cannot_replace_the_last_confirmed_settings() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut history = HistoryStore::open(root.path())?;
    let source = session("source", "/workspace")?;
    history.save_session(&source)?;
    let mut store = SettingsStore::open(root.path())?;
    let first = PortableSettings {
        lsp_tools: Some(true),
        ..Default::default()
    };
    let revision = store.get(&source.workspace, &source.id, "mock")?.revision;
    let applied = store.update(
        revision,
        SettingScope::Global,
        &source.workspace,
        &source.id,
        &first,
    )?;
    store.begin_application(&source.id, "first", applied)?;
    store.confirm_application(&source.id, "first", applied, first)?;
    let desired = store.update(
        applied,
        SettingScope::Global,
        &source.workspace,
        &source.id,
        &PortableSettings {
            lsp_tools: Some(false),
            ..Default::default()
        },
    )?;
    store.begin_application(&source.id, "second", desired)?;
    assert!(
        store
            .confirm_application(&source.id, "first", applied, PortableSettings::default())
            .is_err()
    );
    drop(store);
    let reopened = SettingsStore::open(root.path())?;
    let current = reopened.application(&source.id)?;
    assert_eq!(current.operation_id.as_deref(), Some("second"));
    assert_eq!(current.desired_revision, desired);
    assert_eq!(current.applied_revision, Some(applied));
    assert_eq!(
        current.effective.and_then(|settings| settings.lsp_tools),
        Some(true)
    );
    assert_eq!(
        reopened
            .get(&source.workspace, &source.id, "mock")?
            .desired
            .lsp_tools,
        Some(false)
    );
    Ok(())
}

#[test]
fn incompatible_settings_report_their_cause_without_reset() -> Result<()> {
    let root = tempfile::tempdir()?;
    let store = SettingsStore::open(root.path())?;
    let path = root.path().join("config.toml");
    let invalid = "[settings]\nstatus_thoughts = 'invalid'";
    std::fs::write(&path, invalid)?;
    let error = store.get("workspace", "session", "mock").unwrap_err();
    assert!(error.to_string().contains("config.toml"), "{error}");
    assert_eq!(std::fs::read_to_string(path)?, invalid);
    Ok(())
}
