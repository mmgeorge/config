use crate::error::Result;
use forge_checks::ConfigSnapshot;
use std::path::Path;

/// Apply the worktree's exclusions without changing the authored digest.
pub(crate) fn load_effective(workspace: &Path, data_root: &Path) -> Result<ConfigSnapshot> {
    let mut snapshot = ConfigSnapshot::load(workspace)?;
    snapshot.exclude_checks(
        &forge_history::preferences::WorkspaceExclusion::Check.load(data_root, workspace)?,
    );
    Ok(snapshot)
}

/// Configure an explicit empty gate for fixtures unrelated to command selection.
#[cfg(test)]
pub(crate) fn configure_fixture(workspace: &Path) {
    let document = forge_checks::config::read_document(workspace).unwrap();
    if document.checks.missing() {
        let directory = forge_checks::config::checks_directory(workspace).unwrap();
        std::fs::create_dir_all(&directory).unwrap();
        std::fs::write(directory.join("checks.toml"), "checks = []\n").unwrap();
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_checks::explicit::test_target;
    use forge_history::preferences::WorkspaceExclusion;

    fn write_checks(workspace: &Path, source: &str) -> Result<()> {
        std::fs::create_dir_all(workspace.join(".forge"))?;
        std::fs::write(
            workspace.join(forge_checks::config::CHECK_CONFIG_PATH),
            source,
        )?;
        Ok(())
    }

    #[test]
    fn exclusions_change_selection_without_changing_the_authored_digest() -> Result<()> {
        let data_root = tempfile::tempdir()?;
        let workspace = tempfile::tempdir()?;
        write_checks(
            workspace.path(),
            "[[checks]]\nname = 'web'\nbuiltin = 'vitest'\n\n[[checks]]\nname = 'core'\nbuiltin = 'rust-nextest'\n",
        )?;
        let checks = load_effective(workspace.path(), data_root.path())?;
        assert!(checks.definition("web").is_some());

        WorkspaceExclusion::Check.set(data_root.path(), workspace.path(), "web", true)?;
        let filtered = load_effective(workspace.path(), data_root.path())?;
        assert_eq!(checks.digest, filtered.digest);
        assert!(filtered.definition("web").is_none());
        assert!(test_target(&filtered.definitions, "web").is_err());
        assert!(test_target(&filtered.definitions, "core").is_ok());
        Ok(())
    }

    #[test]
    fn exclusions_cannot_hide_an_ambiguous_check_definition() -> Result<()> {
        let data_root = tempfile::tempdir()?;
        let workspace = tempfile::tempdir()?;
        write_checks(
            workspace.path(),
            "[[checks]]\nname = 'test'\nbuiltin = 'vitest'\n\n[[checks]]\nname = 'test'\nbuiltin = 'rust-nextest'\n",
        )?;
        WorkspaceExclusion::Check.set(data_root.path(), workspace.path(), "test", true)?;
        let result = load_effective(workspace.path(), data_root.path());
        assert!(result.is_err_and(|error| error.to_string().contains("duplicate check name")));
        Ok(())
    }
}
