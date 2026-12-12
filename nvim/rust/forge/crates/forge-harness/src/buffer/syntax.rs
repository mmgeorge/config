use std::collections::HashMap;
use std::path::Path;
use std::sync::Arc;
use std::time::{Duration, Instant};

use anyhow::Result;
use forge_buffer::block::{BlockMetadata, BufferBlock};
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::markdown::{LinkedCodeFence, MarkdownCode, MarkdownFormula};
use forge_buffer::text::BufferText;
use forge_diff::patch::UnifiedPatch;
use forge_diff::presentation::patch_syntax::PatchHunkSource;
use forge_diff::source::{Representation, SourceVersion};
use forge_diff::syntax::{SourceAnalysis, HighlightedSource, SyntaxLanguage, ParseRequest};
use forge_diff::workers::WorkPriority;

/// Captures one saved diff independently of the mutable presentation and its lock.
pub(crate) struct SavedDiffSyntax {
    pub target: TargetId,
    pub text: String,
}

/// Captured syntax work shares one asynchronous service admission path.
pub(crate) enum TranscriptSyntax {
    Diff(SavedDiffSyntax),
    Markdown(MarkdownSyntax),
}

#[derive(Default)]
pub(crate) struct SyntaxAnalysis {
    pub code: HashMap<MarkdownCodeSource, CodeCaptures>,
    pub block: Vec<BufferBlock>,
    pub excerpt: Vec<(
        LinkedCodeFence,
        Option<super::source_excerpt::ExcerptContext>,
    )>,
    pub math: HashMap<String, String>,
}

impl TranscriptSyntax {
    /// Identify the source whose completion is retained by the presentation.
    pub fn target(&self) -> &TargetId {
        match self {
            Self::Diff(job) => &job.target,
            Self::Markdown(job) => &job.target,
        }
    }

    /// Analyze immutable source outside the presentation lock.
    pub async fn analyze(
        &self,
        engine: &Arc<SourceAnalysis>,
        workspace: Option<&Path>,
        convert: Option<&crate::markdown_math::MarkdownMath>,
    ) -> Result<SyntaxAnalysis> {
        match self {
            Self::Diff(job) => Ok(SyntaxAnalysis {
                block: job.analyze(engine).await?,
                ..SyntaxAnalysis::default()
            }),
            Self::Markdown(job) => job.analyze(engine, workspace, convert).await,
        }
    }
}

/// Retain literal fenced source and its exact rendered positions for stale-result checks.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct MarkdownSyntax {
    /// Authored byte position of this fragment in the owning message.
    pub origin: usize,
    pub target: TargetId,
    pub block: BlockId,
    pub text: BufferText,
    pub code: Arc<Vec<MarkdownCode>>,
    pub linked_fence: Arc<Vec<LinkedCodeFence>>,
    pub message: Option<Arc<str>>,
    pub math: Arc<Vec<MarkdownFormula>>,
    pub(super) role: super::projection::MarkdownRole,
    /// Original parent margin, including the transcript's reserved marker column.
    pub(super) indent: usize,
    /// Effective layout width used to project the pending result.
    pub(super) columns: usize,
}

impl MarkdownSyntax {
    /// Map code-language captures onto literal rows without altering displayed Markdown.
    pub async fn analyze(
        &self,
        engine: &Arc<SourceAnalysis>,
        workspace: Option<&Path>,
        convert: Option<&crate::markdown_math::MarkdownMath>,
    ) -> Result<SyntaxAnalysis> {
        let deadline = Instant::now() + Duration::from_secs(10);
        let mut block = BufferBlock {
            id: self.block.clone(),
            text: self.text.clone(),
            metadata: BlockMetadata::default(),
        };
        let code = analyze_code(&mut block, &self.code, engine, deadline).await?;
        let mut excerpt = Vec::new();
        if let Some(workspace) = workspace {
            for fence in self.linked_fence.iter() {
                let context =
                    super::source_excerpt::context(workspace, fence, engine, deadline).await;
                excerpt.push((fence.clone(), context));
            }
        }
        let math = match convert {
            Some(converter) => converter.resolve(&self.math).await,
            None => HashMap::new(),
        };
        Ok(SyntaxAnalysis {
            code,
            block: vec![block],
            excerpt,
            math,
        })
    }
}

/// Identify a fenced code fragment independently of its rendered position.
#[derive(Hash, PartialEq, Eq)]
pub(crate) struct MarkdownCodeSource {
    language: SyntaxLanguage,
    text: String,
}

impl MarkdownCodeSource {
    /// Capture the literal code for a fence whose language supports syntax analysis.
    pub(crate) fn capture(code: &MarkdownCode) -> Option<Self> {
        let language = SyntaxLanguage::from_name(&code.language)?;
        let text = code
            .row
            .iter()
            .map(|row| row.text.as_str())
            .collect::<Vec<_>>()
            .join("\n");
        Some(Self { language, text })
    }

    /// Analyze the fragment in its own language with the supplied deadline.
    pub(crate) async fn analyze(
        &self,
        engine: &Arc<SourceAnalysis>,
        deadline: Instant,
    ) -> Result<HighlightedSource> {
        engine
            .analyze(ParseRequest {
                source: SourceVersion::new(self.text.as_bytes().to_vec(), Representation::Raw)?,
                language: self.language,
                priority: WorkPriority::Visible,
                deadline: Some(deadline),
            })
            .await
            .map_err(|error| anyhow::anyhow!("Markdown code syntax analysis failed: {error:?}"))
    }
}

/// Append language captures at the byte positions of rendered Markdown code rows.
pub async fn markdown_code_decorate(
    block: &mut BufferBlock,
    code_blocks: &[MarkdownCode],
    engine: &Arc<SourceAnalysis>,
    deadline: Instant,
) -> Result<()> {
    analyze_code(block, code_blocks, engine, deadline).await?;
    Ok(())
}

async fn analyze_code(
    block: &mut BufferBlock,
    code_blocks: &[MarkdownCode],
    engine: &Arc<SourceAnalysis>,
    deadline: Instant,
) -> Result<HashMap<MarkdownCodeSource, CodeCaptures>> {
    let mut analyzed = HashMap::new();
    for code in code_blocks {
        let Some(source) = MarkdownCodeSource::capture(code) else {
            continue;
        };
        let captures = match analyzed.entry(source) {
            std::collections::hash_map::Entry::Occupied(entry) => entry.into_mut(),
            std::collections::hash_map::Entry::Vacant(entry) => {
                let syntax = entry.key().analyze(engine, deadline).await?;
                entry.insert(CodeCaptures::new(code, &syntax)?)
            }
        };
        captures.apply(&mut block.metadata, code);
    }
    Ok(analyzed)
}

/// Retain row-relative spans without pinning the syntax engine's parse trees.
pub(crate) struct CodeCaptures(Vec<forge_buffer::block::Decoration>);

impl CodeCaptures {
    fn new(code: &MarkdownCode, syntax: &HighlightedSource) -> Result<Self> {
        let mut metadata = BlockMetadata::default();
        for (index, row) in code.row.iter().enumerate() {
            forge_diff::projection::append_syntax_row(
                &mut metadata, syntax, index, index, &row.text,
            )?;
        }
        Ok(Self(metadata.visible_decoration))
    }

    pub(super) fn apply(&self, metadata: &mut BlockMetadata, code: &MarkdownCode) {
        for mut span in self.0.iter().cloned() {
            let position = code.row[span.range.start.row].position;
            span.range.start.row = position.row;
            span.range.end.row = position.row;
            span.range.start.column += position.column;
            span.range.end.column += position.column;
            span.priority = span.priority.saturating_add(20);
            metadata.visible_decoration.push(span);
        }
    }
}

/// Place analyzed code captures at the byte positions of the current layout.
pub(crate) fn markdown_code_apply(
    metadata: &mut BlockMetadata,
    code: &MarkdownCode,
    syntax: &HighlightedSource,
) -> Result<()> {
    CodeCaptures::new(code, syntax)?.apply(metadata, code);
    Ok(())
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
                    .await
                    .map_err(|error| {
                        anyhow::anyhow!("Saved diff syntax analysis failed: {error:?}")
                    })?;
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
