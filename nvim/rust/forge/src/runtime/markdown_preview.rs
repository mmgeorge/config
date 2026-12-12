use std::time::{Duration, Instant};

use anyhow::{Result, ensure};
use forge_buffer::block::BufferBlock;
use forge_buffer::identity::BlockId;
use forge_buffer::markdown::{
    MarkdownCode, MarkdownLink, MarkdownRenderer, MarkdownSourceRange, RenderedMarkdown,
};
use forge_buffer::suggestion::SuggestionTarget;
use forge_buffer::width::WidthProfile;
use forge_harness::buffer::markdown_code_decorate;
use forge_protocol::contract::RequestEventName;
use forge_protocol::message::{Message, RequestEvent};
use forge_protocol::outbound::MessageSender;
use serde::{Deserialize, Serialize};

use super::ForgeRuntime;

/// Source and layout belonging to one editor preview generation.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct PreviewRequest {
    id: BlockId,
    generation: u64,
    source: String,
    width: WidthProfile,
    /// Thread requests that let a completed reply's suggestion fence render as a preview.
    #[serde(default)]
    suggestion: Option<SuggestionContext>,
}

/// The thread text a discussion card answers, from which the host reads a
/// suggestion target.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct SuggestionContext {
    /// Prompt the reply answers.
    request: String,
    /// Opening request of the same discussion, consulted when `request` has no linked fence.
    #[serde(default)]
    opening: Option<String>,
}

/// One immutable render and the editor generation that requested it.
#[derive(Serialize)]
pub(crate) struct PreviewResult {
    generation: u64,
    block: BufferBlock,
    link: Vec<MarkdownLink>,
    source: Vec<MarkdownSourceRange>,
    code: Vec<MarkdownCode>,
    /// Preview rows and the verified edit, present for a valid suggestion.
    #[serde(skip_serializing_if = "Option::is_none")]
    suggestion: Option<forge_buffer::suggestion::RenderedSuggestion>,
}

/// Turn a valid reply suggestion into preview rows when the card supplied its thread requests.
fn apply_suggestion(
    rendered: &mut RenderedMarkdown,
    context: Option<&SuggestionContext>,
) -> Result<()> {
    let Some(context) = context else {
        return Ok(());
    };
    if let Some(target) =
        SuggestionTarget::resolve(&context.request, context.opening.as_deref())
    {
        forge_buffer::suggestion::project(rendered, &target)?;
    }
    Ok(())
}

/// Project editor-owned source without opening a session or persisting a document.
pub(crate) async fn render(
    host: &ForgeRuntime,
    sink: &MessageSender,
    request_id: u64,
    request: PreviewRequest,
) -> Result<PreviewResult> {
    let PreviewRequest {
        id,
        generation,
        source,
        width,
        suggestion,
    } = request;
    ensure!(
        generation <= forge_buffer::MAX_COUNTER,
        "Markdown preview generation exceeds the wire range"
    );
    let mut rendered = MarkdownRenderer::render(id.clone(), &source, &width)?;
    if !host.markdown_math.is_settled(&rendered.math) {
        #[derive(Serialize)]
        struct PendingPreview<'render> {
            generation: u64,
            block: &'render BufferBlock,
            link: &'render [MarkdownLink],
            source: &'render [MarkdownSourceRange],
            code: &'render [MarkdownCode],
        }
        let payload = serde_json::to_value(PendingPreview {
            generation,
            block: &rendered.block,
            link: &rendered.link,
            source: &rendered.source,
            code: &rendered.code,
        })?;
        let event = Message::RequestEvent(RequestEvent {
            request_id,
            event: RequestEventName::MarkdownPreviewProgress.as_str().into(),
            payload,
        });
        // The final response also supports multipart delivery when the interim frame cannot fit.
        sink.send_inline(&event, None).await?;
    }
    let output = host.markdown_math.resolve(&rendered.math).await;
    if !output.is_empty() {
        rendered = MarkdownRenderer::render_with_math(id, &source, &width, &output)?;
    }
    apply_suggestion(&mut rendered, suggestion.as_ref())?;
    let syntax_deadline = Instant::now() + Duration::from_secs(10);
    if let Err(error) = markdown_code_decorate(
        &mut rendered.block,
        &rendered.code,
        &host.syntax,
        syntax_deadline,
    )
    .await
    {
        tracing::warn!(%error, "Markdown preview syntax analysis failed");
    }
    let RenderedMarkdown {
        block,
        link,
        source,
        code,
        suggestion,
        ..
    } = rendered;
    Ok(PreviewResult {
        generation,
        block,
        link,
        source,
        code,
        suggestion,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn preview_with_suggestion_context_returns_edit() {
        let reply = "Rename it.\n\n```suggestion 2-2\nTWO\n```\n";
        let context = SuggestionContext {
            request: "Can this be clearer?".into(),
            opening: Some("```lua a.lua#L1-L3\none\ntwo\nthree\n```".into()),
        };
        let mut rendered =
            MarkdownRenderer::render(BlockId("card".into()), reply, &WidthProfile::default())
                .unwrap();
        apply_suggestion(&mut rendered, Some(&context)).unwrap();
        let suggestion = rendered.suggestion.expect("suggestion result");
        assert_eq!((suggestion.edit.start_line, suggestion.edit.end_line), (2, 2));
        assert_eq!(suggestion.edit.replacement, ["TWO"]);

        let mut plain =
            MarkdownRenderer::render(BlockId("card".into()), reply, &WidthProfile::default())
                .unwrap();
        apply_suggestion(&mut plain, None).unwrap();
        assert!(plain.suggestion.is_none());
    }
}
