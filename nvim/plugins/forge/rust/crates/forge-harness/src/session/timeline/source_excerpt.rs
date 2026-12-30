pub(super) use forge_transcript::source_excerpt::ExcerptContext;
use {
  forge_markdown::{markdown::LinkedCodeFence, suggestion::local_source},
  forge_syntax::syntax::SourceAnalysis,
  forge_transcript::source_excerpt::declaration_context,
  std::{
    path::{Path, PathBuf},
    sync::Arc,
    time::Instant,
  },
};

/// Obtain declaration boundaries and source captures for an exact workspace
/// excerpt.
pub(super) async fn context(
  workspace: &Path,
  fence: &LinkedCodeFence,
  engine: &Arc<SourceAnalysis>,
  deadline: Instant,
) -> crate::error::Result<Option<ExcerptContext>> {
  let Some(path) = workspace_source(workspace, &fence.path).await?
  else {
    return Ok(None);
  };
  let source = match tokio::fs::read_to_string(&path).await {
    Ok(source) => source,
    Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(None),
    Err(error) => return Err(error.into()),
  };
  let lines: Vec<_> = source.lines().collect();
  let Some(excerpt) = lines.get(fence.source.clone())
  else {
    return Ok(None);
  };
  if !excerpt.iter().copied().eq(fence.text.lines()) {
    return Ok(None);
  }
  declaration_context(&path, source, fence, engine, deadline)
    .await
    .map_err(crate::error::HarnessError::from)
}

/// Resolve an encoded relative path to a regular file contained by the session
/// workspace.
async fn workspace_source(workspace: &Path, path: &str) -> crate::error::Result<Option<PathBuf>> {
  let mut decoded = Vec::with_capacity(path.len());
  let mut encoded = path.as_bytes().iter().copied();
  while let Some(byte) = encoded.next() {
    if byte == b'%' {
      let (Some(high), Some(low)) = (encoded.next(), encoded.next())
      else {
        return Ok(None);
      };
      let mut byte = [0];
      if hex::decode_to_slice([high, low], &mut byte).is_err() {
        return Ok(None);
      }
      decoded.push(byte[0]);
    }
    else {
      decoded.push(byte);
    }
  }
  Ok(local_source(workspace, decoded).await?)
}
