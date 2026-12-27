use {
  super::reply,
  crate::error::Result,
  forge_protocol::{message::Request, outbound::MessageSender},
  std::sync::Arc,
};

pub(crate) enum Route {
  MarkdownPreview,
  MarkdownSourceStyle,
}

pub(super) async fn route(
  operation: Route,
  syntax: &Arc<forge_syntax::syntax::SourceAnalysis>,
  previews: &forge_diff_view::view::suggestion::SuggestionStore,
  markdown_math: &forge_harness::markdown_math::MarkdownMath,
  diff: &Arc<forge_diff::engine::DiffEngine>,
  mut request: Request,
  sink: &MessageSender,
) -> Result<reply::Payload> {
  match operation {
    Route::MarkdownPreview => {
      use crate::rpc::markdown_preview::{self, Operation};
      match request.take_params()? {
        Operation::Render(params) => {
          let result = markdown_preview::render(
            markdown_math,
            previews,
            syntax,
            diff,
            sink,
            request.id,
            params,
          )
          .await?;
          reply::encode(result)
        },
        Operation::Release(params) => {
          previews.release(params.id, params.release_generation);
          reply::encode(())
        },
      }
    },
    Route::MarkdownSourceStyle => {
      let params = request.take_params()?;
      let result = crate::rpc::markdown_source_style::style(syntax, params).await?;
      reply::encode(result)
    },
  }
}
