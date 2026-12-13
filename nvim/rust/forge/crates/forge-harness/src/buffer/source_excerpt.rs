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
) -> Option<ExcerptContext> {
    let path = workspace_source(workspace, &fence.path).await?;
    let source = tokio::fs::read_to_string(&path).await.ok()?;
    let lines: Vec<_> = source.lines().collect();
    let excerpt = lines.get(fence.source.clone())?;
    if !excerpt.iter().copied().eq(fence.text.lines()) {
        return None;
    }
    Some(
        declaration_context(&path, source, fence, engine, deadline)
            .await
            .unwrap_or_default(),
    )
}

/// Resolve an encoded relative path to a regular file contained by the session workspace.
async fn workspace_source(workspace: &Path, path: &str) -> Option<PathBuf> {
    let mut decoded = Vec::with_capacity(path.len());
    let mut encoded = path.as_bytes().iter().copied();
    while let Some(byte) = encoded.next() {
        if byte == b'%' {
            let mut byte = [0];
            hex::decode_to_slice([encoded.next()?, encoded.next()?], &mut byte).ok()?;
            decoded.push(byte[0]);
        } else {
            decoded.push(byte);
        }
    }
    let relative = forge_git::RepositoryPath::new(decoded).ok()?;
    let relative = forge_git::resolve_argument(&relative).ok()?;
    let root = tokio::fs::canonicalize(workspace).await.ok()?;
    let file = tokio::fs::canonicalize(root.join(relative)).await.ok()?;
    (file.starts_with(&root) && tokio::fs::metadata(&file).await.ok()?.is_file()).then_some(file)
}
