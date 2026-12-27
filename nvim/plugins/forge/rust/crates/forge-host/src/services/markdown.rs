use {
  forge_rpc_macros::commands,
  crate::{
    error::Result,
    rpc::{
      markdown_preview::{self, Operation, PreviewResult},
      markdown_source_style::{self, SourceStyleRequest, SourceStyleResult},
    },
  },
  forge_diff::engine::DiffEngine,
  forge_diff_view::view::suggestion::SuggestionStore,
  forge_harness::markdown_math::MarkdownMath,
  forge_protocol::RequestContext,
  forge_syntax::syntax::SourceAnalysis,
  std::sync::Arc,
};

/// Coordinate math, syntax and suggestion previews for editor-owned Markdown.
pub(crate) struct Markdown {
  /// Math rendering and its cache.
  pub(crate) math: Arc<MarkdownMath>,
  /// Retained suggestion previews.
  pub(crate) previews: Arc<SuggestionStore>,
  /// Shared source analysis.
  pub(crate) syntax: Arc<SourceAnalysis>,
  /// Shared comparison engine.
  pub(crate) diff: Arc<DiffEngine>,
}

#[commands]
impl Markdown {
  #[command("markdown.preview")]
  async fn preview(
    &self,
    params: Operation,
    context: &RequestContext,
  ) -> Result<Option<PreviewResult>> {
    let params = match params {
      Operation::Render(params) => params,
      Operation::Release(params) => {
        self.previews.release(params.id, params.release_generation);
        return Ok(None);
      },
    };
    let preview = markdown_preview::render(
      &self.math,
      &self.previews,
      &self.syntax,
      &self.diff,
      context.sender(),
      context.id(),
      params,
    )
    .await?;
    Ok(Some(preview))
  }

  #[command("markdown.source_style")]
  async fn source_style(&self, params: SourceStyleRequest) -> Result<SourceStyleResult> {
    markdown_source_style::style(&self.syntax, params).await
  }
}
