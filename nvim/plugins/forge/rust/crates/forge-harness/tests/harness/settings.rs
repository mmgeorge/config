use forge_harness::error::{Context, Result};
use forge_harness::settings::{PortableSettings, SettingScope, SettingsStore};

fn provider_patch(
    model: Option<&'static str>,
    effort: Option<Option<&'static str>>,
) -> forge_harness::settings::ProviderPreferences {
    forge_harness::settings::ProviderPreferences::tuning(
        model.map(|model| Some(model.into())),
        effort.map(|effort| effort.map(str::to_owned)),
    )
}

/// Exercise all three settings files, explicit false, inheritance and user-authored comments.
#[test]
fn scope_precedence_and_unset_preserve_sibling_tables() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = SettingsStore::open(root.path())?;
    let workspace = root.path().join("example");
    let path = workspace.to_str().unwrap();
    std::fs::write(
        root.path().join("config.toml"),
        "[settings]\nstatus_thoughts = true\n",
    )?;
    let mut user = PortableSettings {
        status_thoughts: Some(false),
        ..Default::default()
    };
    let rev = store.update(0, SettingScope::User, path, "", &user)?;
    assert_eq!(
        store.get(path, "", "mock")?.desired.status_thoughts,
        Some(false)
    );
    let file = workspace.join(".forge/config.toml");
    std::fs::create_dir_all(file.parent().unwrap())?;
    let original = "# preserved\n[worktree]\nbranch_prefix = 'sample/'\n";
    std::fs::write(&file, original)?;
    user.status_thoughts = Some(true);
    let rev = store.update(rev, SettingScope::Workspace, path, "", &user)?;
    assert_eq!(
        store.get(path, "", "mock")?.desired.status_thoughts,
        Some(true)
    );
    store.reset(rev, SettingScope::Workspace, path, "")?;
    assert_eq!(
        store.get(path, "", "mock")?.desired.status_thoughts,
        Some(false)
    );
    assert_eq!(std::fs::read_to_string(file)?, original);
    assert!(!root.path().join("settings.db").exists());
    Ok(())
}

#[test]
fn scoped_settings_drop_retired_preferences_and_preserve_other_choices() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = SettingsStore::open(root.path())?;
    let file = root.path().join("config.toml");
    std::fs::write(
        &file,
        "[settings]\nautomatic_checks = true\ncheck_timing = 'between_work'\n\
         auto_compaction = { enabled = true, threshold_tokens = 24000 }\n\
         plan_compact = true\nstatus_thoughts = true\n",
    )?;
    let mut layer = store.layer_settings(SettingScope::Global, "", "")?;
    assert_eq!(layer.automatic_checks, None);
    assert_eq!(layer.check_timing, None);
    assert_eq!(layer.status_thoughts, Some(true));
    layer.status_thoughts = Some(false);
    store.update(0, SettingScope::Global, "", "", &layer)?;
    let saved = std::fs::read_to_string(file)?;
    assert!(!saved.contains("automatic_checks"));
    assert!(!saved.contains("check_timing"));
    assert!(!saved.contains("auto_compaction"));
    assert!(!saved.contains("plan_compact"));
    assert!(saved.contains("status_thoughts = false"));
    Ok(())
}

#[test]
fn clearing_access_keeps_legacy_restrictions_and_follows_lower_scope_changes() -> Result<()> {
    use forge_harness::session::{AccessPolicy, ApprovalMode, WriteScope};

    let root = tempfile::tempdir()?;
    let mut store = SettingsStore::open(root.path())?;
    let user = root.path().join("user");
    std::fs::create_dir_all(&user)?;
    std::fs::write(
        user.join("config.toml"),
        "[settings]\napproval_mode = 'deny'\naccess = { sandbox = false, write_access = 'off', writable_directory = [] }\n",
    )?;
    let revision = store.reset(0, SettingScope::User, "", "")?;
    let reset = store.get("", "", "mock")?.desired;
    let access = reset.access.context("missing inherited access")?;
    assert!(access.sandbox);
    assert_eq!(access.write_access, WriteScope::Off);
    assert_eq!(reset.approval_mode, Some(ApprovalMode::Deny));

    let defaults = PortableSettings {
        access: Some(AccessPolicy {
            sandbox: false,
            ..AccessPolicy::default()
        }),
        ..PortableSettings::default()
    };
    store.update(revision, SettingScope::Global, "", "", &defaults)?;
    let changed = store.get("", "", "mock")?.desired;
    let access = changed.access.context("missing updated access")?;
    assert!(!access.sandbox);
    assert_eq!(access.write_access, WriteScope::Off);
    Ok(())
}

#[test]
fn workspace_edits_preserve_unapproved_controls_without_enabling_them() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = SettingsStore::open(root.path())?;
    let workspace = root.path().join("garden");
    let path = workspace.to_str().unwrap();
    let file = workspace.join(".forge/config.toml");
    std::fs::create_dir_all(file.parent().unwrap())?;
    std::fs::write(
        &file,
        "[settings]\nlsp_tools = false\nsubagent_tools = true\ncheck_editing = true\n",
    )?;
    let mut layer = store.get(path, "", "mock")?.desired;
    assert_eq!(layer.lsp_tools, Some(false));
    assert_eq!(layer.check_editing, None);
    layer.status_thoughts = Some(true);
    store.update(0, SettingScope::Workspace, path, "", &layer)?;
    let saved = std::fs::read_to_string(file)?;
    assert!(saved.contains("subagent_tools = true"));
    assert!(!saved.contains("check_editing"));
    assert_eq!(store.get(path, "", "mock")?.desired, layer);
    Ok(())
}

/// Check that concurrent provider patches preserve unmodified preferences.
#[test]
fn provider_patch_preserves_other_preferences_and_rejects_stale_writers() {
    let fixture = tempfile::tempdir().unwrap();
    let mut first = SettingsStore::open(fixture.path()).unwrap();
    let mut second = SettingsStore::open(fixture.path()).unwrap();
    first
        .save_provider(
            0,
            "commit",
            &provider_patch(Some("haiku"), Some(Some("low"))),
        )
        .unwrap();
    assert!(
        second
            .save_provider(0, "commit", &provider_patch(Some("other"), None))
            .is_err()
    );
    second
        .save_provider(1, "commit", &provider_patch(None, Some(Some("high"))))
        .unwrap();
    let snapshot = first.get("workspace", "session", "commit").unwrap();
    assert_eq!(snapshot.revision, 2);
    assert_eq!(
        snapshot.provider.unwrap(),
        provider_patch(Some("haiku"), Some(Some("high")))
    );
    assert!(
        first
            .get("workspace", "session", "fixture-delta")
            .unwrap()
            .provider
            .is_none()
    );
    first
        .save_provider(2, "commit", &provider_patch(None, Some(None)))
        .unwrap();
    assert_eq!(
        first
            .get("workspace", "session", "commit")
            .unwrap()
            .provider
            .unwrap(),
        provider_patch(Some("haiku"), None)
    );
}
