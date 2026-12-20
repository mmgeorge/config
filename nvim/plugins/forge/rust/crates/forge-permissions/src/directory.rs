use std::path::{Component, Path, PathBuf};

/// Report invalid directory targets and preserve filesystem resolution causes.
/// Classify invalid targets and retain filesystem resolution failures.
#[derive(Debug, thiserror::Error)]
pub enum ResolvePathError {
    #[error("file permission target is empty")]
    EmptyTarget,
    #[error("file permission workspace must be absolute")]
    WorkspaceNotAbsolute,
    #[error("file target escapes filesystem root")]
    EscapesFilesystemRoot,
    #[error("file target contains a dangling symlink")]
    DanglingSymlink,
    #[error("resolve file permission target {path}")]
    Resolve {
        path: PathBuf,
        #[source]
        source: std::io::Error,
    },
}

/// Persist one saved host directory grant together with the operation it authorizes.
#[derive(Clone, Debug, serde::Deserialize, Eq, PartialEq, serde::Serialize)]
pub struct DirectoryGrant {
    pub operation: forge_provider_api::access::DirectoryOperation,
    pub path: String,
}

/// Resolve each existing component before applying parent traversal to a reported path.
pub fn resolve_path(path: &Path, workspace: &Path) -> Result<PathBuf, ResolvePathError> {
    if path.as_os_str().is_empty() {
        return Err(ResolvePathError::EmptyTarget);
    }
    let absolute = if path.is_absolute() {
        path.to_owned()
    } else {
        workspace.join(path)
    };
    if !absolute.is_absolute() {
        return Err(ResolvePathError::WorkspaceNotAbsolute);
    }
    let mut resolved = PathBuf::new();
    for component in absolute.components() {
        match component {
            Component::CurDir => continue,
            Component::ParentDir => {
                if !resolved.pop() {
                    return Err(ResolvePathError::EscapesFilesystemRoot);
                }
            }
            component => resolved.push(component.as_os_str()),
        }
        if !resolved.is_absolute() {
            continue;
        }
        match dunce::canonicalize(&resolved) {
            Ok(canonical) => resolved = canonical,
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
                if std::fs::symlink_metadata(&resolved).is_ok() {
                    return Err(ResolvePathError::DanglingSymlink);
                }
            }
            Err(error) => {
                return Err(ResolvePathError::Resolve {
                    path: resolved,
                    source: error,
                });
            }
        }
    }
    Ok(resolved)
}
