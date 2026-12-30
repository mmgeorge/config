use {
  crate::{
    code::analyze_code,
    error::{MarkdownError, Result},
    markdown::{
      MarkdownCode, MarkdownLink, MarkdownRenderer, MarkdownSourceRange, RenderedMarkdown,
    },
    math::MarkdownMath,
    suggestion::{
      self, SuggestionTarget,
      preview::{SuggestionPages, SuggestionStore, embed_preview},
    },
  },
  forge_buffer::{block::BufferBlock, identity::BlockId, width::WidthProfile},
  forge_protocol::{
    contract::RequestEventName,
    message::RequestEvent,
    RequestContext,
  },
  forge_syntax::syntax::SourceAnalysis,
  serde::{Deserialize, Serialize},
  std::{
    sync::Arc,
    time::{Duration, Instant},
  },
};

/// Render a preview or release the retained pages for one generation.
#[derive(Deserialize)]
#[serde(untagged)]
pub(super) enum Operation {
  Render(PreviewRequest),
  Release(Release),
}

/// Identity and generation of the preview pages to release.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub(super) struct Release {
  pub(super) id: BlockId,
  pub(super) release_generation: u64,
}

/// Source and layout belonging to one editor preview generation.
#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PreviewRequest {
  pub id: BlockId,
  pub generation: u64,
  pub source: String,
  pub width: WidthProfile,
  /// Thread requests that let a completed reply's suggestion fence render as a
  /// preview.
  #[serde(default, skip_serializing_if = "Option::is_none")]
  pub suggestion: Option<SuggestionContext>,
}

impl forge_protocol::HostRequest for PreviewRequest {
  fn method(&self) -> &'static str {
    "markdown.preview"
  }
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
  /// Opening request of the same discussion, consulted when `request` has no
  /// linked fence.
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
pub(super) struct PreviewResult {
  generation: u64,
  block: BufferBlock,
  link: Vec<MarkdownLink>,
  source: Vec<MarkdownSourceRange>,
  code: Vec<MarkdownCode>,
  /// Preview rows and the verified edit, present for a valid suggestion.
  #[serde(skip_serializing_if = "Option::is_none")]
  suggestion: Option<suggestion::RenderedSuggestion>,
}

/// Turn a valid reply suggestion into preview rows when the card supplied its
/// thread requests.
fn apply_suggestion(
  rendered: &mut RenderedMarkdown,
  context: Option<&SuggestionContext>,
  resolved_target: Option<&SuggestionTarget>,
  retained: Option<&SuggestionPages>,
) -> Result<Option<SuggestionPages>> {
  let Some(context) = context
  else {
    return Ok(None);
  };
  if context.base.is_some() != retained.is_some() {
    return Err(MarkdownError::Rejected("expired suggestion generation".into()));
  }
  let Some(target) = resolved_target
  else {
    if retained.is_some() {
      return Err(MarkdownError::Rejected("suggestion target changed".into()));
    }
    return Ok(None);
  };
  let pages = context.pages.max(1);
  if pages != retained.map_or(1, |stream| stream.pages() + 1) {
    return Err(MarkdownError::Rejected("stale suggestion extent".into()));
  }
  let next = embed_preview(rendered, target, retained, pages)?;
  if retained.is_some() && next.is_none() {
    return Err(MarkdownError::Rejected("suggestion fence changed".into()));
  }
  Ok(next.filter(|_| !rendered.block.metadata.section.is_empty()))
}

/// Project editor-owned source without opening a session or persisting a
/// document.
pub(super) async fn render(
  markdown_math: &MarkdownMath,
  previews: &SuggestionStore,
  syntax: &Arc<SourceAnalysis>,
  diff: &Arc<forge_diff::engine::DiffEngine>,
  context: &RequestContext,
  request: PreviewRequest,
) -> Result<PreviewResult> {
  let PreviewRequest {
    id,
    generation,
    source,
    width,
    suggestion,
  } = request;
  if generation > forge_buffer::MAX_COUNTER {
    return Err(MarkdownError::Rejected(
      "Markdown preview generation exceeds the wire range".into(),
    ));
  }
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
    let event = RequestEvent::new(
      context.id(),
      RequestEventName::MarkdownPreviewProgress,
      payload,
    )?;
    context.sender().send(event).await?;
  }
  let output = markdown_math.resolve(&rendered.math).await;
  if !output.is_empty() {
    rendered = MarkdownRenderer::render_with_math(id, &source, &width, &output)?;
  }
  let previous = suggestion.as_ref().and_then(|context| context.base);
  let retained = previous.and_then(|base| previews.snapshot(&rendered.block.id, base));
  let target = suggestion
    .as_ref()
    .and_then(|context| SuggestionTarget::resolve(&context.request, context.opening.as_deref()));
  let stream = if let Some(context) = &suggestion
    && context.base.is_none()
    && let Some(workspace) = &context.workspace
    && let Some(target) = &target
    && let suggestion::SuggestionOutcome::Proposed(edit) =
      suggestion::interpret(&rendered.suggestion_fence, target)
  {
    let id = suggestion::target_id(&rendered.block.id);
    let preview = suggestion::resolve_suggestion(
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
  }
  else {
    apply_suggestion(&mut rendered, suggestion.as_ref(), target.as_ref(), retained.as_ref())?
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
      MarkdownRenderer::render(BlockId("card".into()), &source, &WidthProfile::default()).unwrap()
    };
    let mut original = render("new()\n");
    let target = SuggestionTarget::resolve(&context.request, context.opening.as_deref());
    let stream = apply_suggestion(&mut original, Some(&context), target.as_ref(), None)
      .unwrap()
      .unwrap();
    context.pages = 2;
    context.base = Some(1);
    assert!(
      apply_suggestion(&mut render("new()\n"), Some(&context), target.as_ref(), None).is_err()
    );
    assert!(
      apply_suggestion(&mut render("other()\n"), Some(&context), target.as_ref(), Some(&stream))
        .is_err()
    );
    let next =
      apply_suggestion(&mut render("new()\n"), Some(&context), target.as_ref(), Some(&stream))
        .unwrap()
        .unwrap();
    assert_eq!(next.pages(), 2);

    let store = SuggestionStore::default();
    let id = original.block.id;
    store.publish(id.clone(), None, 1, Some(stream)).unwrap();
    store.publish(id.clone(), Some(1), 2, Some(next)).unwrap();
    assert!(store.publish(id.clone(), Some(1), 3, None).is_err());
    assert_eq!(store.snapshot(&id, 2).unwrap().pages(), 2);
    store.release(id.clone(), 2);
    assert!(store.snapshot(&id, 2).is_none());
  }

  /// Use the captured Rust source language for the replacement in a Status
  /// card.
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
}
