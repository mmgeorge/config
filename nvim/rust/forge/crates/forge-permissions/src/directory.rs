use anyhow::{Context, Result, ensure};
use std::path::{Component, Path, PathBuf};

/// Persist one saved host directory grant together with the operation it authorizes.
#[derive(Clone, Debug, serde::Deserialize, Eq, PartialEq, serde::Serialize)]
pub struct DirectoryGrant {
    pub operation: forge_provider_api::access::DirectoryOperation,
    pub path: String,
}

/// Resolve each existing component before applying parent traversal to a reported path.
pub fn resolve_path(path: &Path, workspace: &Path) -> Result<PathBuf> {
    ensure!(
        !path.as_os_str().is_empty(),
        "file permission target is empty"
    );
    let absolute = if path.is_absolute() {
        path.to_owned()
    } else {
        workspace.join(path)
    };
    ensure!(
        absolute.is_absolute(),
        "file permission workspace must be absolute"
    );
    let mut resolved = PathBuf::new();
    for component in absolute.components() {
        match component {
            Component::CurDir => continue,
            Component::ParentDir => {
                ensure!(resolved.pop(), "file target escapes filesystem root");
            }
            component => resolved.push(component.as_os_str()),
        }
        if !resolved.is_absolute() {
            continue;
        }
        match dunce::canonicalize(&resolved) {
            Ok(canonical) => resolved = canonical,
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
                ensure!(
                    std::fs::symlink_metadata(&resolved).is_err(),
                    "file target contains a dangling symlink"
                );
            }
            Err(error) => {
                return Err(error).with_context(|| {
                    format!("resolve file permission target {}", resolved.display())
                });
            }
        }
    }
    Ok(resolved)
}
