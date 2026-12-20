use std::collections::HashMap;
use std::sync::Arc;
use std::time::Instant;

use forge_buffer::block::{BlockMetadata, BufferBlock};
use forge_markdown::markdown::MarkdownCode;
use forge_syntax::source::{Representation, SourceVersion};
use forge_syntax::syntax::{HighlightedSource, ParseRequest, SourceAnalysis, SyntaxLanguage};
use forge_syntax::workers::WorkPriority;
use thiserror::Error;

/// Failures produced while analyzing and decorating Markdown code.
#[derive(Debug, Error)]
pub enum CodeDecorationError {
    /// Syntax analysis rejected the captured source.
    #[error("Markdown code syntax analysis failed: {failure:?}")]
    SyntaxAnalysis {
        failure: forge_syntax::syntax::SyntaxError,
    },
    /// The source bytes could not be represented as valid syntax input.
    #[error(transparent)]
    Source(#[from] forge_syntax::source::SourceError),
    /// The rendered syntax spans violate the buffer decoration contract.
    #[error(transparent)]
    Contract(#[from] forge_buffer::ContractError),
}

/// Identify a fenced code fragment independently of its rendered position.
#[derive(Clone, Hash, PartialEq, Eq)]
pub struct MarkdownCodeSource {
    language: SyntaxLanguage,
    text: String,
}

impl MarkdownCodeSource {
    /// Capture the literal code for a fence whose language supports syntax analysis.
    pub fn capture(code: &MarkdownCode) -> Option<Self> {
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
    pub async fn analyze(
        &self,
        engine: &Arc<SourceAnalysis>,
        deadline: Instant,
    ) -> std::result::Result<HighlightedSource, CodeDecorationError> {
        engine
            .parse(ParseRequest {
                source: SourceVersion::new(self.text.as_bytes().to_vec(), Representation::Raw)?,
                language: self.language,
                priority: WorkPriority::Visible,
                deadline: Some(deadline),
            })
            .await
            .map(HighlightedSource::scoped)
            .map_err(|failure| CodeDecorationError::SyntaxAnalysis { failure })
    }
}

/// Append language captures at the byte positions of rendered Markdown code rows.
pub async fn markdown_code_decorate(
    block: &mut BufferBlock,
    code_blocks: &[MarkdownCode],
    engine: &Arc<SourceAnalysis>,
    deadline: Instant,
) -> std::result::Result<(), CodeDecorationError> {
    analyze_code(block, code_blocks, engine, deadline).await?;
    Ok(())
}

pub async fn analyze_code(
    block: &mut BufferBlock,
    code_blocks: &[MarkdownCode],
    engine: &Arc<SourceAnalysis>,
    deadline: Instant,
) -> std::result::Result<HashMap<MarkdownCodeSource, CodeCaptures>, CodeDecorationError> {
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
pub struct CodeCaptures(Vec<forge_buffer::block::Decoration>);

impl CodeCaptures {
    fn new(
        code: &MarkdownCode,
        syntax: &HighlightedSource,
    ) -> std::result::Result<Self, CodeDecorationError> {
        let mut metadata = BlockMetadata::default();
        for (index, row) in code.row.iter().enumerate() {
            crate::projection::append_syntax_row(&mut metadata, syntax, index, index, &row.text)?;
        }
        Ok(Self(metadata.visible_decoration))
    }

    pub fn apply(&self, metadata: &mut BlockMetadata, code: &MarkdownCode) {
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
pub fn markdown_code_apply(
    metadata: &mut BlockMetadata,
    code: &MarkdownCode,
    syntax: &HighlightedSource,
) -> std::result::Result<(), CodeDecorationError> {
    CodeCaptures::new(code, syntax)?.apply(metadata, code);
    Ok(())
}
