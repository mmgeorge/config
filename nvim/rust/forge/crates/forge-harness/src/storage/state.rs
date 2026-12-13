use anyhow::Result;
pub(super) use forge_harness_storage::state::version_directory;
pub use forge_harness_storage::state::{ClearFailure, ClearReport, VERSION, database, directory};
pub(crate) use forge_harness_storage::state::{StateLease, exclusive_file_lock};
use std::path::Path;

/// Hold the repository owner's guards through each version's deletion.
pub fn clear(root: &Path) -> Result<ClearReport> {
    use crate::workspace_lock;
    forge_harness_storage::state::clear(
        root,
        forge_harness_storage::state::RetiredJournals {
            preflight: workspace_lock::reset_preflight,
            remove: workspace_lock::clear_retired,
        },
        workspace_lock::clear_version,
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{session::SessionStore, storage::SqliteStore};
    use std::fs::{self, OpenOptions};

    /// Preserve the whole locked version and clear unlocked siblings, then retry after release.
    #[test]
    fn clear_versions_excludes_live_owners_and_preserves_settings() -> Result<()> {
        let root = tempfile::tempdir()?;
        super::super::layout::prepare(root.path())?;
        let old = root.path().join("state/v1");
        fs::create_dir_all(old.join("objects"))?;
        fs::write(old.join("objects/retained"), "captured file")?;
        fs::create_dir_all(old.join("plan-workspaces/session/plan/files"))?;
        fs::write(
            old.join("plan-workspaces/session/plan/files/retained.rs"),
            "pub fn retained();",
        )?;
        let old_owner = StateLease::open_version(root.path(), 1)?;
        let mut store = SqliteStore::open(root.path())?;
        store.save_session(&crate::storage::test::session("session", "workspace"))?;
        let mut pins = crate::storage::model_pin::ModelPinStore::open(root.path())?;
        pins.set("mock", "chosen-model", true)?;
        super::super::preferences::host_set(root.path(), "provider", &"mock")?;
        super::super::preferences::host_set(root.path(), "logging", &forge_trace::LogLevel::Warn)?;
        let preference = crate::session::HarnessPreference {
            access: Default::default(),
            shell: Default::default(),
            model: "chosen-model".into(),
            effort: "high".into(),
            model_setting: Default::default(),
            service_tier: crate::provider::ServiceTier::Fast,
            plan_executor: Default::default(),
            plan_compact: true,
            approval_timeout: Default::default(),
            tool_timeout: Default::default(),
            confirmed_revision: None,
        };
        store.save_preference("workspace", "mock", &preference)?;
        let mut settings = crate::settings::SettingsStore::open(root.path())?;
        settings.save_provider(
            0,
            "mock",
            &serde_json::json!({"model":"provider-default","effort":"medium"}),
        )?;
        let readable = root.path().join("readable");
        let writable = root.path().join("writable");
        fs::create_dir_all(&readable)?;
        fs::create_dir_all(&writable)?;
        settings.grant_directories(&[
            crate::permissions::directory::DirectoryGrant {
                operation: crate::permissions::directory::DirectoryOperation::Read,
                path: readable.to_string_lossy().into_owned(),
            },
            crate::permissions::directory::DirectoryGrant {
                operation: crate::permissions::directory::DirectoryOperation::Write,
                path: writable.to_string_lossy().into_owned(),
            },
        ])?;
        let revision = settings.get("workspace", "session", "mock")?.revision;
        settings.update(
            revision,
            crate::settings::SettingScope::Workspace,
            "workspace",
            "session",
            &crate::settings::PortableSettings {
                status_thoughts: Some(true),
                ..Default::default()
            },
        )?;
        let captured = settings.get("workspace", "session", "mock")?;
        let captured_settings =
            serde_json::to_value((&captured.desired, &captured.provider, captured.revision))?;
        // Inspect persistent rows between clears without recreating the disposable database.
        let persistent_layers = || -> Result<_> {
            let database = super::super::preferences::open(root.path())?;
            let revision =
                database.query_row("SELECT revision FROM setting_revision", [], |row| {
                    row.get::<_, i64>(0)
                })?;
            let layers = database
                .prepare("SELECT scope, identity, payload FROM persistent_setting_layer ORDER BY scope, identity")?
                .query_map([], |row| {
                    Ok((
                        row.get::<_, String>(0)?,
                        row.get::<_, String>(1)?,
                        row.get::<_, String>(2)?,
                    ))
                })?
                .collect::<rusqlite::Result<Vec<_>>>()?;
            Ok((revision, layers))
        };
        let saved_layers = persistent_layers()?;
        use crate::permissions::document::{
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
            root.path().join("permissions.json"),
            serialize_permission_document(&permissions)?,
        )?;
        let assert_persistent_settings = || -> Result<()> {
            assert_eq!(
                super::super::preferences::host_get::<String>(root.path(), "provider")?.as_deref(),
                Some("mock")
            );
            assert_eq!(
                super::super::preferences::host_get::<forge_trace::LogLevel>(
                    root.path(),
                    "logging"
                )?,
                Some(forge_trace::LogLevel::Warn)
            );
            assert_eq!(persistent_layers()?, saved_layers);
            assert_eq!(
                parse_permission_document(&fs::read_to_string(
                    root.path().join("permissions.json")
                )?)?,
                permissions
            );
            Ok(())
        };
        drop(settings);
        let locked = clear(root.path())?;
        assert!(!locked.current_cleared);
        assert_eq!(locked.retained.len(), 2);
        assert!(old.join("objects/retained").is_file());
        assert!(
            old.join("plan-workspaces/session/plan/files/retained.rs")
                .is_file()
        );
        assert_persistent_settings()?;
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
        assert_eq!(pins.load("mock")?, vec!["chosen-model"]);
        assert_persistent_settings()?;
        drop(old_owner);
        let complete = clear(root.path())?;
        assert!(complete.retained.is_empty());
        assert!(!old.exists());
        assert_persistent_settings()?;
        let fresh = SqliteStore::open(root.path())?;
        assert!(fresh.load_session("session")?.is_none());
        let reopened = crate::settings::SettingsStore::read_only(root.path())?;
        let after = reopened.get("workspace", "session", "mock")?;
        assert_eq!(
            serde_json::to_value((&after.desired, &after.provider, after.revision))?,
            captured_settings
        );
        assert_eq!(pins.load("mock")?, vec!["chosen-model"]);
        assert_eq!(
            serde_json::to_value(fresh.load_preference("workspace", "mock")?.unwrap())?,
            serde_json::to_value(preference)?
        );
        Ok(())
    }

    /// A legacy-only lease protects its whole version while unlocked siblings can be removed.
    #[test]
    fn legacy_lease_retains_only_its_version() -> Result<()> {
        let root = tempfile::tempdir()?;
        super::super::layout::prepare(root.path())?;
        fs::create_dir_all(root.path().join("state/v1"))?;
        fs::create_dir_all(root.path().join("state/v2"))?;
        fs::create_dir_all(root.path().join("state-locks"))?;
        let owner = OpenOptions::new()
            .read(true)
            .write(true)
            .create_new(true)
            .open(root.path().join("state-locks/v1.lock"))?;
        owner.lock_shared()?;
        fs::write(root.path().join("state/v1/retained"), "keep")?;
        let report = clear(root.path())?;
        assert_eq!(report.retained.len(), 1);
        assert!(root.path().join("state/v1/retained").is_file());
        assert!(!root.path().join("state/v2").exists());
        Ok(())
    }
}
