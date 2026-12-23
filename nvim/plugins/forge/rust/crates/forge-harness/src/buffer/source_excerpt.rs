use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::time::Instant;

use forge_markdown::markdown::LinkedCodeFence;
use forge_session_view::source_excerpt::declaration_context;
pub(super) use forge_session_view::source_excerpt::{ExcerptCache, ExcerptContext};
use forge_syntax::syntax::SourceAnalysis;

/// Obtain declaration boundaries and source captures for an exact workspace excerpt.
pub(super) async fn context(
    workspace: &Path,
    fence: &LinkedCodeFence,
    engine: &Arc<SourceAnalysis>,
    deadline: Instant,
) -> crate::error::Result<Option<ExcerptContext>> {
    let Some(path) = workspace_source(workspace, &fence.path).await? else {
        return Ok(None);
    };
    let source = match tokio::fs::read_to_string(&path).await {
        Ok(source) => source,
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(None),
        Err(error) => return Err(error.into()),
    };
    let lines: Vec<_> = source.lines().collect();
    let Some(excerpt) = lines.get(fence.source.clone()) else {
        return Ok(None);
    };
    if !excerpt.iter().copied().eq(fence.text.lines()) {
        return Ok(None);
    }
    declaration_context(&path, source, fence, engine, deadline)
        .await
        .map_err(crate::error::HarnessError::from)
}

/// Resolve an encoded relative path to a regular file contained by the session workspace.
async fn workspace_source(workspace: &Path, path: &str) -> crate::error::Result<Option<PathBuf>> {
    let mut decoded = Vec::with_capacity(path.len());
    let mut encoded = path.as_bytes().iter().copied();
    while let Some(byte) = encoded.next() {
        if byte == b'%' {
            let (Some(high), Some(low)) = (encoded.next(), encoded.next()) else {
                return Ok(None);
            };
            let mut byte = [0];
            if hex::decode_to_slice([high, low], &mut byte).is_err() {
                return Ok(None);
            }
            decoded.push(byte[0]);
        } else {
            decoded.push(byte);
        }
    }
    local_source(workspace, decoded).await
}

/// Resolve a verified edit against live text or a regular file within the workspace.
pub async fn resolve_suggestion(
    edit: &forge_markdown::suggestion::SuggestionEdit,
    id: &forge_buffer::identity::TargetId,
    workspace: Option<&Path>,
    buffer: Option<&str>,
    applied: bool,
    syntax: &Arc<SourceAnalysis>,
    diff: &Arc<forge_diff::engine::DiffEngine>,
) -> crate::error::Result<forge_diff_view::view::suggestion::Preview> {
    use forge_diff_view::view::suggestion::Preview;
    if applied {
        return Ok(Preview::Applied);
    }
    let file = match (buffer, workspace) {
        (None, Some(root)) => suggestion_source(root, &edit.path).await?,
        _ => None,
    };
    let Some(text) = buffer.or(file.as_deref()) else {
        return Ok(Preview::Outdated);
    };
    Ok(Preview::resolve(edit, id, text, syntax, diff).await?)
}

/// Read only a regular file under the current workspace. Suggestion paths are already decoded.
async fn suggestion_source(workspace: &Path, path: &str) -> crate::error::Result<Option<String>> {
    let Some(file) = local_source(workspace, path.as_bytes().to_vec()).await? else {
        return Ok(None);
    };
    match tokio::fs::read_to_string(file).await {
        Ok(text) => Ok(Some(text)),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(None),
        Err(error) => Err(error.into()),
    }
}

async fn local_source(workspace: &Path, decoded: Vec<u8>) -> crate::error::Result<Option<PathBuf>> {
    let Ok(relative) = forge_git::RepositoryPath::new(decoded) else {
        return Ok(None);
    };
    let Ok(relative) = forge_git::resolve_argument(&relative) else {
        return Ok(None);
    };
    let root = tokio::fs::canonicalize(workspace).await?;
    let file = match tokio::fs::canonicalize(root.join(relative)).await {
        Ok(file) => file,
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(None),
        Err(error) => return Err(error.into()),
    };
    if !file.starts_with(&root) {
        return Ok(None);
    }
    let metadata = match tokio::fs::metadata(&file).await {
        Ok(metadata) => metadata,
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(None),
        Err(error) => return Err(error.into()),
    };
    Ok(metadata.is_file().then_some(file))
}
