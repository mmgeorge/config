//! Verify that clearing history skips held leases and preserves settings.
#![allow(
    clippy::disallowed_methods,
    reason = "the fixture owns each history writer and checks recovery through a new connection"
)]

use super::fixtures::session;
use forge_harness::error::Result;
use forge_harness::history::HistoryStore;

#[test]
fn clear_versions_skips_held_leases() -> Result<()> {
    let root = tempfile::tempdir()?;
    use forge_harness::history::state::{clear, directory};
    use forge_history::{layout, state::StateLease};
    use std::fs;
    layout::prepare(root.path())?;
    let old = root.path().join("state/v1");
    fs::create_dir_all(old.join("objects"))?;
    fs::write(old.join("objects/retained"), "captured file")?;
    fs::create_dir_all(old.join("plan-workspaces/session/plan/files"))?;
    fs::write(
        old.join("plan-workspaces/session/plan/files/retained.rs"),
        "pub fn retained();",
    )?;
    let old_lease = StateLease::open_version(root.path(), 1)?;
    let mut store = HistoryStore::open(root.path())?;
    store.save_session(&session("session", "workspace")?)?;
    let locked = clear(root.path())?;
    assert!(!locked.current_cleared);
    assert_eq!(locked.retained.len(), 2);
    assert!(old.join("objects/retained").is_file());
    assert!(
        old.join("plan-workspaces/session/plan/files/retained.rs")
            .is_file()
    );
    drop(store);

    let partial = clear(root.path())?;
    assert!(partial.current_cleared);
    assert_eq!(partial.removed, vec![directory(root.path())]);
    assert_eq!(partial.retained.len(), 1);
    assert!(old.join("objects/retained").is_file());
    assert!(
        old.join("plan-workspaces/session/plan/files/retained.rs")
            .is_file()
    );
    drop(old_lease);
    let complete = clear(root.path())?;
    assert!(complete.retained.is_empty());
    assert!(!old.exists());
    let fresh = HistoryStore::open(root.path())?;
    assert!(fresh.load_session("session")?.is_none());
    Ok(())
}

#[test]
fn history_clear_preserves_host_preferences_and_permission_rules() -> Result<()> {
    use std::fs;
    let root = tempfile::tempdir()?;
    let store = HistoryStore::open(root.path())?;
    let mut pins = forge_history::model_pin::ModelPinStore::open(root.path())?;
    pins.set("mock", "chosen-model", true)?;
    let mut editor = forge_history::preferences::Records::edit(root.path())?;
    editor.set("provider", &"mock")?;
    editor.set("logging", &forge_trace::LogLevel::Warn)?;
    editor.commit()?;
    use forge_harness::session::approvals::document::{
        PermissionDecision, default_permission_document, parse_permission_document,
        serialize_permission_document, set_permission_rule,
    };
    let mut permissions = default_permission_document();
    set_permission_rule(
        &mut permissions,
        "read",
        "retained/**",
        PermissionDecision::Allow,
    )?;
    set_permission_rule(
        &mut permissions,
        "edit",
        "protected/**",
        PermissionDecision::Deny,
    )?;
    fs::write(
        root.path().join("permissions.toml"),
        serialize_permission_document(&permissions)?,
    )?;
    drop(store);
    assert!(forge_harness::history::state::clear(root.path())?.current_cleared);
    assert_eq!(
        forge_history::preferences::host_get::<String>(root.path(), "provider")?.as_deref(),
        Some("mock")
    );
    assert_eq!(
        forge_history::preferences::host_get::<forge_trace::LogLevel>(root.path(), "logging")?,
        Some(forge_trace::LogLevel::Warn)
    );
    assert_eq!(
        parse_permission_document(&fs::read_to_string(root.path().join("permissions.toml"))?)?,
        permissions
    );
    assert!(pins.load("mock")?.is_empty());
    Ok(())
}

#[test]
fn history_clear_preserves_workspace_and_provider_settings() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = HistoryStore::open(root.path())?;
    store.save_session(&session("session", "workspace")?)?;
    let preference = forge_harness::session::HarnessPreference {
        access: Default::default(),
        shell: Default::default(),
        model: "chosen-model".into(),
        effort: "high".into(),
        model_setting: Default::default(),
        service_tier: forge_harness::session::provider::ServiceTier::Fast,
        plan_executor: Default::default(),
        approval_timeout: Default::default(),
        tool_timeout: Default::default(),
    };
    store.save_preference("workspace", "mock", &preference)?;
    let mut settings = forge_harness::settings::SettingsStore::open(root.path())?;
    let workspace = root.path().join("workspace");
    let workspace = workspace.to_str().unwrap();
    let revision = settings.get(workspace, "session", "mock")?.revision;
    settings.update(
        revision,
        forge_harness::settings::SettingScope::Workspace,
        workspace,
        "session",
        &forge_harness::settings::PortableSettings {
            status_thoughts: Some(true),
            ..Default::default()
        },
    )?;
    let captured = settings.get(workspace, "session", "mock")?;
    drop(settings);
    drop(store);
    assert!(forge_harness::history::state::clear(root.path())?.current_cleared);
    let fresh = HistoryStore::open(root.path())?;
    let reopened = forge_harness::settings::SettingsStore::open(root.path())?;
    let after = reopened.get(workspace, "session", "mock")?;
    assert_eq!(after.desired, captured.desired);
    assert_eq!(after.provider, captured.provider);
    assert_eq!(after.revision, captured.revision);
    assert_eq!(fresh.load_preference("workspace", "mock")?, None);
    Ok(())
}
