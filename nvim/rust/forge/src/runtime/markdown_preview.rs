use forge_diff_view::view::suggestion::SuggestionPages;
use std::{
    collections::HashMap,
    sync::Mutex,
    time::{Duration, Instant},
};

use crate::error::{Result, ensure};
use forge_buffer::block::BufferBlock;
use forge_buffer::identity::BlockId;
use forge_buffer::width::WidthProfile;
use forge_harness::buffer::markdown_code_decorate;
use forge_markdown::markdown::{
    MarkdownCode, MarkdownLink, MarkdownRenderer, MarkdownSourceRange, RenderedMarkdown,
};
use forge_markdown::suggestion::SuggestionTarget;
use forge_protocol::contract::RequestEventName;
use forge_protocol::message::{Message, RequestEvent};
use forge_protocol::outbound::MessageSender;
use serde::{Deserialize, Serialize};

use super::ForgeRuntime;

/// Only partial previews retain a cursor. Its parent generation is a single-use lease.
#[derive(Default)]
pub(crate) struct PreviewStore(Mutex<HashMap<(BlockId, u64), SuggestionPages>>);

#[derive(Deserialize)]
#[serde(untagged)]
pub(crate) enum Operation {
    Render(PreviewRequest),
    Release(Release),
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct Release {
    id: BlockId,
    release_generation: u64,
}

impl PreviewStore {
    pub(crate) fn release(&self, request: Release) {
        self.0
            .lock()
            .unwrap()
            .remove(&(request.id, request.release_generation));
    }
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
    retained: Option<&SuggestionPages>,
) -> Result<Option<SuggestionPages>> {
    let Some(context) = context else {
        return Ok(None);
    };
    ensure!(
        context.base.is_some() == retained.is_some(),
        "expired suggestion generation"
    );
    let Some(target) = SuggestionTarget::resolve(&context.request, context.opening.as_deref())
    else {
        ensure!(retained.is_none(), "suggestion target changed");
        return Ok(None);
    };
    let pages = context.pages.max(1);
    ensure!(
        pages == retained.map_or(1, |stream| stream.pages() + 1),
        "stale suggestion extent"
    );
    let next = forge_diff_view::view::suggestion::project(rendered, &target, retained, pages)?;
    ensure!(
        retained.is_none() || next.is_some(),
        "suggestion fence changed"
    );
    Ok(next.filter(|_| !rendered.block.metadata.section.is_empty()))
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
        // The final response also supports multipart delivery when the interim frame cannot fit.
        sink.send_inline(&event, None).await?;
    }
    let output = host.markdown_math.resolve(&rendered.math).await;
    if !output.is_empty() {
        rendered = MarkdownRenderer::render_with_math(id, &source, &width, &output)?;
    }
    let previous = suggestion.as_ref().and_then(|context| context.base);
    let retained = previous.and_then(|base| {
        host.previews
            .0
            .lock()
            .unwrap()
            .get(&(rendered.block.id.clone(), base))
            .cloned()
    });
    let stream = if let Some(context) = &suggestion
        && context.base.is_none()
        && let Some(workspace) = &context.workspace
        && let Some(target) = SuggestionTarget::resolve(&context.request, context.opening.as_deref())
        && let forge_markdown::suggestion::SuggestionOutcome::Proposed(edit) =
            forge_markdown::suggestion::interpret(&rendered.suggestion_fence, &target)
    {
        use forge_diff_view::view::suggestion::Preview;
        let preview = if context.applied {
            Preview::Applied
        } else if let Some(text) = forge_harness::buffer::suggestion_source(workspace, &edit.path).await? {
            let id = forge_buffer::identity::TargetId(format!("{}:suggestion", rendered.block.id.0));
            Preview::resolve(
                &edit, &id, &text, forge_syntax::syntax::SyntaxLanguage::for_path(&edit.path),
                &host.syntax, &host.diff,
            ).await?
        } else {
            Preview::Outdated
        };
        preview.render(&mut rendered, &target, 1)?
            .filter(|_| !rendered.block.metadata.section.is_empty())
    } else {
        apply_suggestion(&mut rendered, suggestion.as_ref(), retained.as_ref())?
    };
    let syntax_deadline = Instant::now() + Duration::from_secs(10);
    if let Err(error) = markdown_code_decorate(
        &mut rendered.block,
        &rendered.code,
        &host.syntax,
        syntax_deadline,
    )
    .await
    {
        tracing::warn!(error = %error, "Markdown preview code decoration failed");
    }
    {
        let mut previews = host.previews.0.lock().unwrap();
        if let Some(base) = previous {
            ensure!(
                previews
                    .remove(&(rendered.block.id.clone(), base))
                    .is_some(),
                "suggestion generation retired during render"
            );
        }
        if let Some(stream) = stream {
            previews.insert((rendered.block.id.clone(), generation), stream);
        }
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
        let stream = apply_suggestion(&mut original, Some(&context), None)
            .unwrap()
            .unwrap();
        context.pages = 2;
        context.base = Some(1);
        assert!(apply_suggestion(&mut render("new()\n"), Some(&context), None).is_err());
        assert!(apply_suggestion(&mut render("other()\n"), Some(&context), Some(&stream)).is_err());
        let next = apply_suggestion(&mut render("new()\n"), Some(&context), Some(&stream))
            .unwrap()
            .unwrap();
        assert_eq!(next.pages(), 2);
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
        apply_suggestion(&mut rendered, Some(&context), None).unwrap();
        let syntax = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits { workers: 1, jobs: 1 })));
        markdown_code_decorate(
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
        apply_suggestion(&mut rendered, Some(&context), None).unwrap();
        let suggestion = rendered.suggestion.expect("suggestion result");
        assert_eq!(
            (suggestion.edit.start_line, suggestion.edit.end_line),
            (2, 2)
        );
        assert_eq!(suggestion.edit.replacement, ["TWO"]);

        let mut plain =
            MarkdownRenderer::render(BlockId("card".into()), reply, &WidthProfile::default())
                .unwrap();
        apply_suggestion(&mut plain, None, None).unwrap();
        assert!(plain.suggestion.is_none());
    }
}
