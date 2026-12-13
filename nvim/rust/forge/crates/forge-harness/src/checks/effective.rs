use anyhow::Result;
use forge_checks::ConfigSnapshot;
use std::path::Path;

/// Apply the worktree's exclusions without changing the authored digest.
pub(crate) fn load_effective(workspace: &Path, data_root: &Path) -> Result<ConfigSnapshot> {
    let mut snapshot = ConfigSnapshot::load(workspace)?;
    snapshot.exclude_checks(
        &crate::storage::preferences::WorkspaceExclusion::Check.load(data_root, workspace)?,
    );
    Ok(snapshot)
}

#[cfg(test)]
/// Configures an explicit empty gate for fixtures whose subject is unrelated to command selection.
pub(crate) fn configure_fixture(workspace: &Path) {
    let mut document = forge_checks::config::read_document(workspace).unwrap();
    if document.get("checks").is_none() {
        document["checks"] = serde_json::json!([]);
        std::fs::write(
            workspace.join(".forge.json"),
            serde_json::to_vec(&document).unwrap(),
        )
        .unwrap();
    }
}
