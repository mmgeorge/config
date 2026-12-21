use std::path::{Path, PathBuf};

use crate::error::{Context, Result, ensure};

use super::{CheckpointFile, CheckpointRecord};
use crate::objects::ObjectStore;

/// Capture a folder without Git as a complete immutable file inventory.
/// Harness data and Git administrative directories do not belong to the workspace snapshot.
/// Links retain their targets; capture never traverses them outside the workspace.
pub fn capture_directory(
    workspace: &Path,
    data_root: &Path,
    objects: &ObjectStore,
    session_id: String,
    now_ms: i64,
) -> Result<CheckpointRecord> {
    let workspace = dunce::canonicalize(workspace)?;
    let data_root = dunce::canonicalize(data_root)?;
    ensure!(
        workspace != data_root,
        "folder snapshots require Harness data in a separate directory; select a data_root outside the workspace root"
    );
    let mut file = Vec::new();
    let mut excluded = std::collections::BTreeSet::new();
    let mut pending = vec![workspace.clone()];
    while let Some(directory) = pending.pop() {
        let mut entries = std::fs::read_dir(&directory)?
            .map(|entry| entry.map(|entry| entry.path()))
            .collect::<std::io::Result<Vec<PathBuf>>>()?;
        entries.sort();
        for path in entries {
            if path == data_root || path.file_name().is_some_and(|name| name == ".git") {
                continue;
            }
            let metadata = std::fs::symlink_metadata(&path)?;
            if metadata.is_dir() && !metadata.is_symlink() {
                pending.push(path);
                continue;
            }
            let relative = path
                .strip_prefix(&workspace)?
                .to_str()
                .context("workspace snapshot path is not UTF-8")?
                .replace('\\', "/");
            let kind = super::file_kind::classify(&path, &metadata)?;
            if matches!(kind, super::file_kind::FileKind::Excluded) {
                excluded.insert(relative);
                continue;
            }
            let (object_id, mode) = if matches!(kind, super::file_kind::FileKind::Symlink) {
                let target = std::fs::read_link(&path)?;
                (
                    objects.put(target.as_os_str().as_encoded_bytes())?,
                    0o120000,
                )
            } else if metadata.is_file() {
                #[cfg(unix)]
                let mode = {
                    use std::os::unix::fs::PermissionsExt;
                    if metadata.permissions().mode() & 0o111 == 0 {
                        0o100644
                    } else {
                        0o100755
                    }
                };
                #[cfg(not(unix))]
                let mode = 0o100644;
                let Some(captured) =
                    objects.capture_file(&path, &workspace, None, &mut || Ok(()))?
                else {
                    excluded.insert(relative);
                    continue;
                };
                (
                    captured
                        .object_id
                        .context("capture without a baseline requires an object")?,
                    mode,
                )
            } else {
                crate::error::bail!(
                    "workspace snapshot cannot capture special file {}",
                    path.display()
                );
            };
            file.push(CheckpointFile {
                directory_link: super::file_kind::is_directory_link(&metadata),
                path: relative,
                object_id,
                mode,
            });
        }
    }
    file.sort_by(|left, right| left.path.cmp(&right.path));
    let id = crate::digest_serialized(&(&session_id, &workspace, &file, &excluded))?;
    Ok(CheckpointRecord {
        id,
        session_id,
        workspace: workspace.to_string_lossy().into_owned(),
        head: "UNTRACKED".into(),
        tree: None,
        retained: None,
        file,
        deleted: Vec::new(),
        checkout: Default::default(),
        excluded,
        created_at_ms: now_ms,
    })
}
