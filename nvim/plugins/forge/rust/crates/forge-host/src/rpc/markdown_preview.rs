use forge_diff_view::view::suggestion::SuggestionPages;
use forge_syntax::syntax::SourceAnalysis;
use std::{
    sync::Arc,
    time::{Duration, Instant},
};

use crate::error::{Result, ensure};
use forge_buffer::block::BufferBlock;
use forge_buffer::identity::BlockId;
use forge_buffer::width::WidthProfile;
use forge_diff_view::code::analyze_code;
use forge_markdown::markdown::{
    MarkdownCode, MarkdownLink, MarkdownRenderer, MarkdownSourceRange, RenderedMarkdown,
};
use forge_markdown::suggestion::SuggestionTarget;
use forge_protocol::contract::RequestEventName;
use forge_protocol::message::{Message, RequestEvent};
use forge_protocol::outbound::MessageSender;
use serde::{Deserialize, Serialize};

#[derive(Deserialize)]
#[serde(untagged)]
pub(crate) enum Operation {
    Render(PreviewRequest),
    Release(Release),
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Release {
    pub(crate) id: BlockId,
    pub(crate) release_generation: u64,
}

/// Source and layout belonging to one editor preview generation.
#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PreviewRequest {
    pub id: BlockId,
    pub generation: u64,
    pub source: String,
    pub width: WidthProfile,
    /// Thread requests that let a completed reply's suggestion fence render as a preview.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub suggestion: Option<SuggestionContext>,
}

/// The thread text a discussion card answers, from which the host reads a
/// suggestion target.
#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct SuggestionContext {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    workspace: Option<std::path::PathBuf>,
    #[serde(default)]
    applied: bool,
    /// Prompt the reply answers.
    request: String,
    /// Opening request of the same discussion, consulted when `request` has no linked fence.
    #[serde(default)]
    opening: Option<String>,
    /// Number of comparison pages requested by this card generation.
    #[serde(default)]
    pages: usize,
    #[serde(default)]
    base: Option<u64>,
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
    suggestion: Option<forge_markdown::suggestion::RenderedSuggestion>,
}

/// Turn a valid reply suggestion into preview rows when the card supplied its thread requests.
fn apply_suggestion(
    rendered: &mut RenderedMarkdown,
    context: Option<&SuggestionContext>,
    resolved_target: Option<&SuggestionTarget>,
    retained: Option<&SuggestionPages>,
) -> Result<Option<SuggestionPages>> {
    let Some(context) = context else {
        return Ok(None);
    };
    ensure!(
        context.base.is_some() == retained.is_some(),
        "expired suggestion generation"
    );
    let Some(target) = resolved_target else {
        ensure!(retained.is_none(), "suggestion target changed");
        return Ok(None);
    };
    let pages = context.pages.max(1);
    ensure!(
        pages == retained.map_or(1, |stream| stream.pages() + 1),
        "stale suggestion extent"
    );
    let next = forge_diff_view::view::suggestion::embed_preview(rendered, target, retained, pages)?;
    ensure!(
        retained.is_none() || next.is_some(),
        "suggestion fence changed"
    );
    Ok(next.filter(|_| !rendered.block.metadata.section.is_empty()))
}

/// Project editor-owned source without opening a session or persisting a document.
pub(crate) async fn render(
    markdown_math: &forge_harness::markdown_math::MarkdownMath,
    previews: &forge_diff_view::view::suggestion::SuggestionStore,
    syntax: &Arc<SourceAnalysis>,
    diff: &Arc<forge_diff::engine::DiffEngine>,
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
    if !markdown_math.is_settled(&rendered.math) {
        #[derive(Serialize)]
        struct PendingPreview<'render> {
            generation: u64,
            block: &'render BufferBlock,
            link: &'render [MarkdownLink],
            source: &'render [MarkdownSourceRange],
            code: &'render [MarkdownCode],
        }
        let payload = PendingPreview {
            generation,
            block: &rendered.block,
            link: &rendered.link,
            source: &rendered.source,
            code: &rendered.code,
        };
        let event = Message::RequestEvent(RequestEvent::new(
            request_id,
            RequestEventName::MarkdownPreviewProgress,
            payload,
        )?);
        // The final response also supports multipart transfer when the interim frame cannot fit.
        sink.send_inline(&event, None).await?;
    }
    let output = markdown_math.resolve(&rendered.math).await;
    if !output.is_empty() {
        rendered = MarkdownRenderer::render_with_math(id, &source, &width, &output)?;
    }
    let previous = suggestion.as_ref().and_then(|context| context.base);
    let retained = previous.and_then(|base| previews.snapshot(&rendered.block.id, base));
    let target = suggestion.as_ref().and_then(|context| {
        SuggestionTarget::resolve(&context.request, context.opening.as_deref())
    });
    let stream = if let Some(context) = &suggestion
        && context.base.is_none()
        && let Some(workspace) = &context.workspace
        && let Some(target) = &target
        && let forge_markdown::suggestion::SuggestionOutcome::Proposed(edit) =
            forge_markdown::suggestion::interpret(&rendered.suggestion_fence, target)
    {
        let id = forge_markdown::suggestion::target_id(&rendered.block.id);
        let preview = forge_harness::session::timeline::resolve_suggestion(
            &edit,
            &id,
            Some(workspace),
            None,
            context.applied,
            syntax,
            diff,
        )
        .await?;
        preview
            .render(&mut rendered, target, 1)?
            .filter(|_| !rendered.block.metadata.section.is_empty())
    } else {
        apply_suggestion(
            &mut rendered,
            suggestion.as_ref(),
            target.as_ref(),
            retained.as_ref(),
        )?
    };
    let syntax_deadline = Instant::now() + Duration::from_secs(10);
    if let Err(error) =
        analyze_code(&mut rendered.block, &rendered.code, syntax, syntax_deadline).await
    {
        tracing::warn!(error = %error, "Markdown preview code decoration failed");
    }
    previews.publish(rendered.block.id.clone(), previous, generation, stream)?;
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
    fn suggestion_continuation_requires_original_edit_and_generation() {
        let mut context = SuggestionContext {
            workspace: None,
            applied: false,
            request: "```lua a.lua#L5-L5\ncall()\n```".into(),
            opening: None,
            pages: 1,
            base: None,
        };
        let render = |line: &str| {
            let source = format!("```suggestion 5-5\n{}```", line.repeat(260));
            MarkdownRenderer::render(BlockId("card".into()), &source, &WidthProfile::default())
                .unwrap()
        };
        let mut original = render("new()\n");
        let target = SuggestionTarget::resolve(&context.request, context.opening.as_deref());
        let stream = apply_suggestion(&mut original, Some(&context), target.as_ref(), None)
            .unwrap()
            .unwrap();
        context.pages = 2;
        context.base = Some(1);
        assert!(
            apply_suggestion(
                &mut render("new()\n"),
                Some(&context),
                target.as_ref(),
                None
            )
            .is_err()
        );
        assert!(
            apply_suggestion(
                &mut render("other()\n"),
                Some(&context),
                target.as_ref(),
                Some(&stream)
            )
            .is_err()
        );
        let next = apply_suggestion(
            &mut render("new()\n"),
            Some(&context),
            target.as_ref(),
            Some(&stream),
        )
        .unwrap()
        .unwrap();
        assert_eq!(next.pages(), 2);

        let store = forge_diff_view::view::suggestion::SuggestionStore::default();
        let id = original.block.id;
        store.publish(id.clone(), None, 1, Some(stream)).unwrap();
        store.publish(id.clone(), Some(1), 2, Some(next)).unwrap();
        assert!(store.publish(id.clone(), Some(1), 3, None).is_err());
        assert_eq!(store.snapshot(&id, 2).unwrap().pages(), 2);
        store.release(id.clone(), 2);
        assert!(store.snapshot(&id, 2).is_none());
    }

    /// Use the captured Rust source language for the replacement in a Status card.
    #[tokio::test]
    async fn suggestion_highlights_the_replacement_in_the_selected_language() {
        let context = SuggestionContext {
            workspace: None,
            applied: false,
            pages: 1,
            base: None,
            request: "Simplify".into(),
            opening: Some("Selected source:\n```rust arena.rs#L1-L1\nfn old() {}\n```".into()),
        };
        let mut rendered = MarkdownRenderer::render(
            BlockId("card".into()),
            "```suggestion 1-1\nfn new() {}\n```",
            &WidthProfile::default(),
        )
        .unwrap();
        let target = SuggestionTarget::resolve(&context.request, context.opening.as_deref());
        apply_suggestion(&mut rendered, Some(&context), target.as_ref(), None).unwrap();
        let syntax = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(
            forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
                workers: 1,
                jobs: 1,
            }),
        ));
        analyze_code(
            &mut rendered.block,
            &rendered.code,
            &syntax,
            Instant::now() + Duration::from_secs(10),
        )
        .await
        .unwrap();
        let row = rendered
            .block
            .text
            .rows()
            .position(|line| line == "fn new() {}")
            .unwrap();
        assert!(rendered.suggestion.unwrap().rows.contains(&row));
        assert!(
            rendered
                .block
                .metadata
                .visible_decoration
                .iter()
                .any(|span| span.range.start.row == row
                    && span.capture.starts_with("@")
                    && span.range.end.column > span.range.start.column)
        );
    }

    #[test]
    fn preview_with_suggestion_context_returns_edit() {
        let reply = "Rename it.\n\n```suggestion 2-2\nTWO\n```\n";
        let context = SuggestionContext {
            workspace: None,
            applied: false,
            pages: 1,
            base: None,
            request: "Can this be clearer?".into(),
            opening: Some("```lua a.lua#L1-L3\none\ntwo\nthree\n```".into()),
        };
        let mut rendered =
            MarkdownRenderer::render(BlockId("card".into()), reply, &WidthProfile::default())
                .unwrap();
        let target = SuggestionTarget::resolve(&context.request, context.opening.as_deref());
        apply_suggestion(&mut rendered, Some(&context), target.as_ref(), None).unwrap();
        let suggestion = rendered.suggestion.expect("suggestion result");
        assert_eq!(
            (suggestion.edit.start_line, suggestion.edit.end_line),
            (2, 2)
        );
        assert_eq!(suggestion.edit.replacement, ["TWO"]);

        let mut plain =
            MarkdownRenderer::render(BlockId("card".into()), reply, &WidthProfile::default())
                .unwrap();
        apply_suggestion(&mut plain, None, None, None).unwrap();
        assert!(plain.suggestion.is_none());
    }
}
