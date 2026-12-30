use {
  super::{SuggestionEdit, preview::Preview},
  crate::error::Result,
  forge_buffer::identity::TargetId,
  forge_diff::engine::DiffEngine,
  forge_syntax::syntax::SourceAnalysis,
  std::{
    io,
    path::{Path, PathBuf},
    sync::Arc,
  },
};

/// Resolve a verified edit against live text or a regular file within the
/// workspace.
pub async fn resolve_suggestion(
  edit: &SuggestionEdit,
  id: &TargetId,
  workspace: Option<&Path>,
  buffer: Option<&str>,
  applied: bool,
  syntax: &Arc<SourceAnalysis>,
  diff: &Arc<DiffEngine>,
) -> Result<Preview> {
  if applied {
    return Ok(Preview::Applied);
  }
  let file = match (buffer, workspace) {
    (None, Some(root)) => suggestion_source(root, &edit.path).await?,
    _ => None,
  };
  let Some(text) = buffer.or(file.as_deref())
  else {
    return Ok(Preview::Outdated);
  };
  Ok(Preview::resolve(edit, id, text, syntax, diff).await?)
}

/// Read only a regular file under the current workspace. Suggestion paths are
/// already decoded.
async fn suggestion_source(workspace: &Path, path: &str) -> io::Result<Option<String>> {
  let Some(file) = local_source(workspace, path.as_bytes().to_vec()).await?
  else {
    return Ok(None);
  };
  match tokio::fs::read_to_string(file).await {
    Ok(text) => Ok(Some(text)),
    Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(None),
    Err(error) => Err(error),
  }
}

/// Resolve a decoded relative path to a regular file inside the workspace.
pub async fn local_source(workspace: &Path, decoded: Vec<u8>) -> io::Result<Option<PathBuf>> {
  let Ok(relative) = forge_git::RepositoryPath::new(decoded)
  else {
    return Ok(None);
  };
  let Ok(relative) = forge_git::resolve_argument(&relative)
  else {
    return Ok(None);
  };
  let root = tokio::fs::canonicalize(workspace).await?;
  let file = match tokio::fs::canonicalize(root.join(relative)).await {
    Ok(file) => file,
    Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(None),
    Err(error) => return Err(error),
  };
  if !file.starts_with(&root) {
    return Ok(None);
  }
  let metadata = match tokio::fs::metadata(&file).await {
    Ok(metadata) => metadata,
    Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(None),
    Err(error) => return Err(error),
  };
  Ok(metadata.is_file().then_some(file))
}
