use std::{
    fs,
    fs::File,
    path::{Path, PathBuf},
};

use crate::ensure;
use crate::{Context, Result};

/// Create the Harness root, rejecting roots that are aliases or shared configuration directories.
pub fn prepare(root: &Path) -> Result<()> {
    checked_root(root).map(|_| ())
}

/// Resolve the root and reject filesystem roots, aliases, and broad configuration directories.
fn checked_root(root: &Path) -> Result<PathBuf> {
    ensure!(root.is_absolute(), "Harness root must be absolute");
    let mut absolute = PathBuf::new();
    for component in std::path::absolute(root)?.components() {
        match component {
            std::path::Component::CurDir => {}
            std::path::Component::ParentDir => {
                ensure!(absolute.pop(), "Harness root escapes its filesystem root");
            }
            component => absolute.push(component.as_os_str()),
        }
    }
    ensure!(
        absolute
            .parent()
            .is_some_and(|parent| parent.parent().is_some()),
        "Harness root is too broad"
    );
    for ancestor in absolute.ancestors() {
        if ancestor.try_exists()? {
            ensure!(
                !is_link(ancestor)?,
                "Harness root crosses a symlink or junction: {}",
                ancestor.display()
            );
        }
    }
    let name = absolute
        .file_name()
        .and_then(|name| name.to_str())
        .context("Harness root has no name")?;
    ensure!(
        ![
            ".config",
            "config",
            "AppData",
            "Local",
            "Roaming",
            "nvim",
            "nvim-data",
            "forge",
            "Users"
        ]
        .iter()
        .any(|reserved| name.eq_ignore_ascii_case(reserved)),
        "Harness root names a broader configuration directory"
    );
    fs::create_dir_all(&absolute)?;
    Ok(dunce::canonicalize(absolute)?)
}

/// Retain every discovered owner until all preflight checks finish.
#[derive(Default)]
pub(super) struct CleanupOwnership {
    leases: Vec<File>,
    databases: Vec<(PathBuf, rusqlite::Connection)>,
}

impl CleanupOwnership {
    /// Inspect a complete tree without following links or deleting dependent files.
    pub(super) fn inspect(&mut self, root: &Path) -> Result<()> {
        ensure!(
            !is_link(root)?,
            "cleanup refuses symlink or junction {}",
            root.display()
        );
        for entry in fs::read_dir(root)? {
            let path = entry?.path();
            // Generated provider resources link outside state; their targets are not owned here.
            if is_link(&path)? {
                continue;
            }
            if path.is_dir() {
                self.inspect(&path)?;
            } else if path
                .extension()
                .is_some_and(|extension| extension == "lock")
                && path
                    .parent()
                    .and_then(Path::file_name)
                    .is_none_or(|name| name != "owners")
            {
                let owner = fs::OpenOptions::new().read(true).write(true).open(&path)?;
                owner.try_lock().with_context(|| {
                    format!("live Harness owner blocks cleanup: {}", path.display())
                })?;
                self.leases.push(owner);
            } else if path
                .extension()
                .and_then(|extension| extension.to_str())
                .is_some_and(|extension| {
                    extension.eq_ignore_ascii_case("db")
                        || extension.eq_ignore_ascii_case("sqlite3")
                })
            {
                #[expect(
                    clippy::disallowed_methods,
                    reason = "cleanup verifies retired database ownership without interpreting its schema"
                )]
                let connection = rusqlite::Connection::open_with_flags(
                    &path,
                    rusqlite::OpenFlags::SQLITE_OPEN_READ_WRITE,
                )?;
                connection.busy_timeout(std::time::Duration::ZERO)?;
                connection.pragma_update(None, "locking_mode", "EXCLUSIVE")?;
                connection
                    .execute_batch("BEGIN EXCLUSIVE")
                    .with_context(|| {
                        format!("database owner blocks cleanup: {}", path.display())
                    })?;
                self.databases.push((path, connection));
            }
        }
        Ok(())
    }

    pub(super) fn close_databases(&mut self) {
        self.databases.clear();
    }
}

/// Identify reparse points as well as ordinary symbolic links without following them.
pub fn is_link(path: &Path) -> Result<bool> {
    let metadata = fs::symlink_metadata(path)?;
    #[cfg(windows)]
    {
        use std::os::windows::fs::MetadataExt;
        Ok(metadata.file_attributes() & 0x400 != 0)
    }
    #[cfg(not(windows))]
    {
        Ok(metadata.file_type().is_symlink())
    }
}

#[cfg(all(test, windows))]
mod tests {
    use super::*;

    /// Remove generated skill junctions while preserving their external targets.
    #[test]
    fn cleanup_preserves_external_junction_targets() -> Result<()> {
        let external = tempfile::tempdir()?;
        fs::write(external.path().join("settings"), "keep")?;
        let root = tempfile::tempdir()?;
        prepare(root.path())?;
        let skills = root
            .path()
            .join("state/v1/provider-runtime/codex/session/skills");
        fs::create_dir_all(&skills)?;
        let link = skills.join("academic-pseudocode");
        junction::create(external.path(), &link)?;
        let report = super::super::state::clear(root.path(), |_| Ok(()))?;
        assert!(report.retained.is_empty());
        assert!(!link.exists());
        assert_eq!(
            fs::read_to_string(external.path().join("settings"))?,
            "keep"
        );
        Ok(())
    }
}
