use super::send_completed_result;
use crate::error::Result;
use forge_protocol::{message::Request, outbound::MessageSender};
use std::sync::Arc;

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
) -> Result<()> {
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
                    send_completed_result(sink, request.id, result).await?;
                }
                Operation::Release(params) => {
                    previews.release(params.id, params.release_generation);
                    send_completed_result(sink, request.id, ()).await?;
                }
            }
        }
        Route::MarkdownSourceStyle => {
            let params = request.take_params()?;
            let result = crate::rpc::markdown_source_style::style(syntax, params).await?;
            send_completed_result(sink, request.id, result).await?;
        }
    }
    Ok(())
}
