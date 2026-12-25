//! Capture, analyze and install syntax for the current transcript.
use std::collections::HashMap;
use std::path::Path;
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};

use super::{Records, SessionTimeline, linked_diff};
use crate::error::Result;
use forge_buffer::block::{BlockMetadata, BufferBlock};
use forge_buffer::identity::{BlockId, DocumentId, TargetId};
use forge_buffer::text::BufferText;
use forge_diff::patch::UnifiedPatch;
use forge_diff_view::code::analyze_code;
use forge_diff_view::code::{CodeCaptures, MarkdownCodeSource};
use forge_diff_view::presentation::patch_syntax::PatchHunkSource;
use forge_markdown::markdown::LinkedCodeFence;
use forge_syntax::syntax::{SourceAnalysis, SyntaxLanguage};
use forge_transcript::{
    Transcript,
    action::{DiffSource, TranscriptAction},
    source_excerpt::MarkdownSyntax,
};

/// Analyze a manual request without holding the timeline lock across provider or file access.
pub(crate) async fn highlight(
    timeline: &Mutex<SessionTimeline>,
    document: &DocumentId,
    engine: &Arc<SourceAnalysis>,
    workspace: Option<&Path>,
    convert: Option<&crate::markdown_math::MarkdownMath>,
    reader: linked_diff::Reader<'_>,
) -> Result<()> {
    let (source, lifetime) = {
        let mut timeline = SessionTimeline::lock(timeline)?;
        let Some(source) = SyntaxSource::next(&mut timeline, document)? else {
            return Ok(());
        };
        (source, Arc::clone(&timeline.document_lifetime))
    };
    let analysis = source.analyze(engine, workspace, convert, reader).await?;
    let mut timeline = SessionTimeline::lock(timeline)?;
    if Arc::ptr_eq(&lifetime, &timeline.document_lifetime) {
        source.install(&mut timeline, analysis)?;
    }
    Ok(())
}

pub(crate) enum SyntaxSource {
    Patch { target: TargetId, text: Arc<String> },
    Markdown { source: MarkdownSyntax, exchange: Option<String> },
}

impl SyntaxSource {
    fn target(&self) -> &TargetId {
        match self {
            Self::Patch { target, .. } => target,
            Self::Markdown { source, .. } => &source.target,
        }
    }

    /// Capture the next source. Prefer untouched work before retrying an unfinished source.
    pub(crate) fn next(
        timeline: &mut SessionTimeline,
        document: &DocumentId,
    ) -> Result<Option<Self>> {
        timeline.flush_document()?;
        let open = Transcript::document_mut(&mut timeline.open, document)?;
        let Some(source) = select_source(open, &timeline.records, false)
            .or_else(|| select_source(open, &timeline.records, true))
        else {
            return Ok(None);
        };
        open.start_highlight(source.target().clone());
        Ok(Some(source))
    }

    /// Analyze immutable source outside the timeline lock.
    pub(crate) async fn analyze(
        &self,
        engine: &Arc<SourceAnalysis>,
        workspace: Option<&Path>,
        convert: Option<&crate::markdown_math::MarkdownMath>,
        reader: linked_diff::Reader<'_>,
    ) -> Result<SyntaxAnalysis> {
        match self {
            SyntaxSource::Patch { target, text } => Ok(SyntaxAnalysis {
                block: analyze_patch(target, text, engine).await?,
                ..SyntaxAnalysis::default()
            }),
            SyntaxSource::Markdown { source, exchange } => {
                let mut analysis = analyze_markdown(source, engine, workspace, convert).await?;
                if let Some(proposal) = &source.suggestion {
                    analysis.suggestion = Some(
                        super::resolve_suggestion(
                            &proposal.edit,
                            &proposal.target,
                            workspace,
                            source.buffer.as_deref(),
                            source.applied,
                            engine,
                            reader.engine,
                        )
                        .await?,
                    );
                }
                if let Some(exchange) = exchange {
                    analysis.linked_diff = reader
                        .resolve(exchange, &source.block, &source.linked_diff)
                        .await;
                }
                Ok(analysis)
            }
        }
    }

    /// Discard results if the source changed while analysis was running.
    pub(crate) fn install(
        self,
        timeline: &mut SessionTimeline,
        mut analysis: SyntaxAnalysis,
    ) -> Result<()> {
        let Some(open) = timeline.open.as_mut() else {
            return Ok(());
        };
        match &self {
            SyntaxSource::Markdown { source, .. } => {
                if install_markdown(open, source, &mut analysis)? {
                    return Ok(());
                }
                if open.syntax.get(&source.target) != Some(source) {
                    return Ok(());
                }
            }
            SyntaxSource::Patch { target, text } => {
                if open.action.get(target).and_then(patch_text) != Some(text) {
                    return Ok(());
                }
            }
        }

        open.apply_highlights(analysis.block)?;
        match self {
            Self::Patch { target, .. } => open.complete_highlight(target),
            Self::Markdown { source, .. } => open.complete_markdown_highlight(source),
        }
        Ok(())
    }
}

/// Results that a syntax worker can install after checking its document lifetime.
#[derive(Default)]
pub(crate) struct SyntaxAnalysis {
    suggestion: Option<forge_diff_view::view::suggestion::Preview>,
    linked_diff: forge_transcript::source_excerpt::LinkedDiffMap,
    code: HashMap<MarkdownCodeSource, CodeCaptures>,
    block: Vec<BufferBlock>,
    excerpt: Vec<(
        LinkedCodeFence,
        Result<Option<super::source_excerpt::ExcerptContext>>,
    )>,
    math: HashMap<String, String>,
}

/// Reserve the live document's syntax queue while the worker owns the token.
pub(crate) fn reserve_queue(timeline: &mut SessionTimeline) -> Option<(DocumentId, Arc<()>)> {
    timeline.open.as_mut()?.reserve_highlight_worker()
}

/// Check whether the worker still owns the open document's syntax queue.
pub(crate) fn owns_queue(timeline: &SessionTimeline, token: &Arc<()>) -> bool {
    timeline.open
        .as_ref()
        .is_some_and(|open| open.owns_highlight_worker(token))
}

/// Identify unanalysed sources without cloning the captured work.
pub(super) fn pending(open: &Transcript, timeline: &Records) -> bool {
    pending_patches(open).next().is_some() || pending_markdown(open, timeline).next().is_some()
}

fn select_source(open: &Transcript, timeline: &Records, retry: bool) -> Option<SyntaxSource> {
    let eligible = |target: &TargetId| retry || !open.highlight_running(target);
    if let Some((target, text)) = pending_patches(open).find(|(target, _)| eligible(target)) {
        return Some(SyntaxSource::Patch {
            target: target.clone(),
            text: Arc::clone(text),
        });
    }
    let (_, source) = pending_markdown(open, timeline).find(|(target, _)| eligible(target))?;
    Some(SyntaxSource::Markdown {
        source: source.clone(),
        exchange: linked_diff_exchange(source, open).map(str::to_owned),
    })
}

fn pending_patches(open: &Transcript) -> impl Iterator<Item = (&TargetId, &Arc<String>)> {
    open.action.iter().filter_map(move |(target, action)| {
        let text = patch_text(action)?;
        (!open.highlight_ready(target)
            && !open.diff.contains(target)
            && open.sections.expansion(&target.0) == Some(true))
            .then_some((target, text))
    })
}

fn patch_text(action: &TranscriptAction) -> Option<&Arc<String>> {
    match action {
        TranscriptAction::Diff {
            source: DiffSource::Patch { text, .. },
            syntax: true,
        } => Some(text),
        _ => None,
    }
}

fn pending_markdown<'a>(
    open: &'a Transcript,
    timeline: &'a Records,
) -> impl Iterator<Item = (&'a TargetId, &'a MarkdownSyntax)> {
    open.syntax.iter().filter(move |(target, job)| {
        !open.highlight_ready(target) && markdown_syntax_ready(job, open, timeline)
    })
}

fn markdown_syntax_ready(
    job: &MarkdownSyntax,
    open: &Transcript,
    timeline: &Records,
) -> bool {
    let pending = job.suggestion.is_some()
        || !job.code.is_empty()
        || !job.linked_fence.is_empty()
        || !job.linked_diff.is_empty()
        || !job.math.is_empty();
    pending
        && !linked_diff_exchange(job, open)
            .and_then(|id| timeline.exchange(id))
            .is_some_and(|exchange| !exchange.is_finished())
}

fn linked_diff_exchange<'a>(
    job: &MarkdownSyntax,
    open: &'a Transcript,
) -> Option<&'a str> {
    if job.linked_diff.is_empty() {
        return None;
    }
    open
        .transcript
        .document
        .block(&job.block)?
        .metadata
        .transcript_exchange
        .as_deref()
}

fn install_markdown(
    open: &mut Transcript,
    job: &MarkdownSyntax,
    analysis: &mut SyntaxAnalysis,
) -> Result<bool> {
    let Some(current) = open.syntax.get(&job.target) else {
        return Ok(false);
    };
    let exact = current == job;
    if exact {
        open.excerpts.code.extend(std::mem::take(&mut analysis.code));
    }
    let Some(message) = &current.message else {
        return Ok(false);
    };
    let mut matched = false;
    if exact && let (Some(proposal), Some(preview)) = (&job.suggestion, analysis.suggestion.take()) {
        open.excerpts.preview_set(job.block.clone(), proposal.clone(), preview);
        matched = true;
    }
    if exact && !analysis.linked_diff.is_empty() {
        open.excerpts.linked_diff.entry(job.block.clone()).or_default()
            .extend(std::mem::take(&mut analysis.linked_diff));
        matched = true;
    }
    // A later delta can append to the message while its fences are being analyzed.
    for (fence, context) in std::mem::take(&mut analysis.excerpt) {
        if current.linked_fence.contains(&fence) {
            match context {
                Ok(context) => {
                    open.excerpts.remember(&job.block, fence, context);
                    matched = true;
                }
                Err(error) => tracing::warn!(error = %error, "optional source excerpt unavailable"),
            }
        }
    }
    // Math can reflow its surroundings. Reanalyze syntax against the replacement rows.
    if exact && !analysis.math.is_empty() {
        open.excerpts.math.entry(job.block.clone()).or_default()
            .extend(std::mem::take(&mut analysis.math));
        matched = true;
    }
    let Some(previous) = open.transcript.document.block(&job.block).filter(|_| matched) else {
        return Ok(false);
    };
    let mut replacement = open.excerpts
        .render_message(previous, message, Some(current.role), current.indent, open.width(), None)?
        .at_message_offset(current.origin);
    if let Some(next) = &mut replacement.syntax {
        next.refresh = current.refresh;
        if !exact {
            next.buffer = current.buffer.clone();
            next.applied = current.applied;
        }
    }
    let changed = open.replace_message(replacement.into(), None)?;
    if exact && job.suggestion.is_some() {
        open.complete_highlight(job.target.clone());
    }
    if changed {
        open.update_sections()?;
    }
    Ok(true)
}

/// Map code-language captures onto literal rows without altering displayed Markdown.
async fn analyze_markdown(
    job: &MarkdownSyntax,
    engine: &Arc<SourceAnalysis>,
    workspace: Option<&Path>,
    convert: Option<&crate::markdown_math::MarkdownMath>,
) -> Result<SyntaxAnalysis> {
    let deadline = Instant::now() + Duration::from_secs(10);
    let mut block = BufferBlock {
        id: job.block.clone(),
        text: job.text.clone(),
        metadata: BlockMetadata::default(),
    };
    let code = analyze_code(&mut block, &job.code, engine, deadline).await?;
    let mut excerpt = Vec::new();
    if let Some(workspace) = workspace {
        for fence in job.linked_fence.iter() {
            let context = super::source_excerpt::context(workspace, fence, engine, deadline).await;
            excerpt.push((fence.clone(), context));
        }
    }
    let math = match convert {
        Some(converter) => converter.resolve(&job.math).await,
        None => HashMap::new(),
    };
    Ok(SyntaxAnalysis {
        suggestion: None,
        code,
        block: vec![block],
        excerpt,
        math,
        linked_diff: HashMap::new(),
    })
}

// Parse only included source fragments and keep the text coordinates of each row.
async fn analyze_patch(
    target: &TargetId,
    text: &str,
    engine: &Arc<SourceAnalysis>,
) -> Result<Vec<BufferBlock>> {
    let patch = UnifiedPatch::parse(text)?.display()?;
    let deadline = Instant::now() + Duration::from_secs(10);
    let mut block = Vec::new();
    for file in &patch.file {
        let Some(path) = file.new_path.as_deref().or(file.old_path.as_deref()) else {
            continue;
        };
        let Some(language) = SyntaxLanguage::for_path(path) else {
            continue;
        };
        let file_id = forge_transcript::rows::changes::file_identity(&target.0, path);
        for (hunk_index, hunk) in file.hunk.iter().enumerate() {
            let syntax = PatchHunkSource::capture(hunk, language)?
                .analyze(engine, deadline)
                .await?;
            let hunk_id = format!("{file_id}:hunk:{hunk_index}");
            for (batch, rows) in hunk.row.chunks(128).enumerate() {
                let mut result = BufferBlock {
                    id: BlockId(format!("{hunk_id}:rows:{batch}")),
                    text: BufferText::from_rows(
                        rows.iter().map(|row| row.text.trim_end_matches('\r')),
                    )?,
                    metadata: BlockMetadata::default(),
                };
                for (index, row) in rows.iter().enumerate() {
                    syntax.append_row(
                        &mut result.metadata,
                        row.coordinates(),
                        index,
                        row.text.trim_end_matches('\r'),
                    )?;
                }
                block.push(result);
            }
        }
    }
    Ok(block)
}
