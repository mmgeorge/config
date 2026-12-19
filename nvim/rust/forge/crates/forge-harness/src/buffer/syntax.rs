use std::collections::HashMap;
use std::path::Path;
use std::sync::Arc;
use std::time::{Duration, Instant};

use crate::error::Result;
use forge_buffer::block::{BlockMetadata, BufferBlock};
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::text::BufferText;
use forge_diff::patch::UnifiedPatch;
use forge_diff_view::code::analyze_code;
use forge_diff_view::code::{CodeCaptures, MarkdownCodeSource};
use forge_diff_view::presentation::patch_syntax::PatchHunkSource;
use forge_markdown::markdown::LinkedCodeFence;
pub(crate) use forge_session_view::source_excerpt::MarkdownSyntax;
use forge_syntax::syntax::{SourceAnalysis, SyntaxLanguage};

/// Captures one saved diff independently of the mutable presentation and its lock.
pub(crate) struct SavedDiffSyntax {
    pub target: TargetId,
    pub text: String,
}

/// Captured syntax work shares one asynchronous service admission path.
pub(crate) enum TranscriptSyntax {
    Diff(SavedDiffSyntax),
    Markdown {
        source: MarkdownSyntax,
        exchange: Option<String>,
    },
}

#[derive(Default)]
pub(crate) struct SyntaxAnalysis {
    pub suggestion: Option<forge_diff_view::view::suggestion::Preview>,
    pub linked_diff: forge_session_view::source_excerpt::LinkedDiffMap,
    pub code: HashMap<MarkdownCodeSource, CodeCaptures>,
    pub block: Vec<BufferBlock>,
    pub excerpt: Vec<(
        LinkedCodeFence,
        Result<Option<super::source_excerpt::ExcerptContext>>,
    )>,
    pub math: HashMap<String, String>,
}

impl TranscriptSyntax {
    /// Identify the source whose completion is retained by the presentation.
    pub fn target(&self) -> &TargetId {
        match self {
            Self::Diff(job) => &job.target,
            Self::Markdown { source, .. } => &source.target,
        }
    }

    /// Analyze immutable source outside the presentation lock.
    pub async fn analyze(
        &self,
        engine: &Arc<SourceAnalysis>,
        workspace: Option<&Path>,
        convert: Option<&crate::markdown_math::MarkdownMath>,
        reader: super::linked_diff::Reader<'_>,
    ) -> Result<SyntaxAnalysis> {
        match self {
            Self::Diff(job) => Ok(SyntaxAnalysis {
                block: job.analyze(engine).await?,
                ..SyntaxAnalysis::default()
            }),
            Self::Markdown { source, exchange } => {
                let mut analysis = analyze_markdown(source, engine, workspace, convert).await?;
                if let Some(proposal) = &source.suggestion {
                    use forge_diff_view::view::suggestion::Preview;
                    let edit = &proposal.edit;
                    let file = match (source.buffer.as_deref(), workspace) {
                        (None, Some(root)) if !source.applied => super::suggestion_source(root, &edit.path).await?,
                        _ => None,
                    };
                    analysis.suggestion = Some(if source.applied {
                        Preview::Applied
                    } else if let Some(text) = source.buffer.as_deref().or(file.as_deref()) {
                        Preview::resolve(edit, &proposal.target, text, SyntaxLanguage::for_path(&edit.path), engine, reader.engine).await?
                    } else {
                        Preview::Outdated
                    });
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

impl SavedDiffSyntax {
    /// Parse only included source fragments, then project captures into unchanged diff rows.
    pub async fn analyze(&self, engine: &Arc<SourceAnalysis>) -> Result<Vec<BufferBlock>> {
        let patch = UnifiedPatch::parse(&self.text)?.display()?;
        let deadline = Instant::now() + Duration::from_secs(10);
        let mut block = Vec::new();
        for file in &patch.file {
            let Some(path) = file.new_path.as_deref().or(file.old_path.as_deref()) else {
                continue;
            };
            let Some(language) = SyntaxLanguage::for_path(path) else {
                continue;
            };
            let file_id = super::changes::file_identity(&self.target.0, path);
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
}
