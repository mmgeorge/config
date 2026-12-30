//! Render and style editor-owned Markdown previews.

use {
  crate::{
    error::Result, math::MarkdownMath, preview, source_style,
    source_style::SourceStyleRequest, suggestion::preview::SuggestionStore,
  },
  forge_diff::engine::DiffEngine,
  forge_protocol::RequestContext,
  forge_rpc_macros::commands,
  forge_syntax::syntax::SourceAnalysis,
  std::sync::Arc,
};

/// Own the suggestion pages retained across preview requests.
pub struct MarkdownService {
  math: Arc<MarkdownMath>,
  syntax: Arc<SourceAnalysis>,
  diff: Arc<DiffEngine>,
  previews: SuggestionStore,
}

#[commands]
impl MarkdownService {
  /// Share the renderers and analysis workers used by the editor.
  pub fn new(
    math: Arc<MarkdownMath>,
    syntax: Arc<SourceAnalysis>,
    diff: Arc<DiffEngine>,
  ) -> Self {
    Self { math, syntax, diff, previews: SuggestionStore::default() }
  }

  #[command("markdown.preview")]
  async fn preview(
    &self,
    operation: preview::Operation,
    context: &RequestContext,
  ) -> Result<Option<preview::PreviewResult>> {
    match operation {
      preview::Operation::Release(request) => {
        self.previews.release(request.id, request.release_generation);
        Ok(None)
      },
      preview::Operation::Render(request) => {
        preview::render(&self.math, &self.previews, &self.syntax, &self.diff, context, request)
          .await
          .map(Some)
      },
    }
  }

  #[command("markdown.source_style")]
  async fn source_style(
    &self,
    request: SourceStyleRequest,
  ) -> Result<source_style::SourceStyleResult> {
    source_style::style(&self.syntax, request).await
  }
}
