//! Language highlights for the contiguous source available on each side of a patch hunk.

use std::{sync::Arc, time::Instant};

use forge_buffer::{ContractError, block::BlockMetadata};

use crate::projection::append_syntax_row;
use forge_diff::RowCoordinates;
use forge_diff::patch::PatchHunk;
use forge_syntax::source::{Representation, SourceError, SourceSide, SourceVersion};
use forge_syntax::syntax::{
    HighlightedSource, ParseRequest, SourceAnalysis, SyntaxError, SyntaxLanguage,
};
use forge_syntax::workers::WorkPriority;

/// Own the available source and coordinate mapping for each side of one saved hunk.
#[derive(Clone)]
pub struct PatchHunkSource {
    language: SyntaxLanguage,
    old: PatchFragment<SourceVersion>,
    new: PatchFragment<SourceVersion>,
}

/// Retain hunk-local syntax captures without treating either fragment as a full file.
#[derive(Clone)]
pub struct PatchHunkSyntax {
    old: PatchFragment<Option<HighlightedSource>>,
    new: PatchFragment<Option<HighlightedSource>>,
}

#[derive(Clone)]
struct PatchFragment<Content> {
    content: Content,
    first_line: usize,
    prefix_rows: usize,
}

impl PatchHunkSource {
    /// Collect only the source lines included in each side and retain their file coordinates.
    pub fn capture(hunk: &PatchHunk<'_>, language: SyntaxLanguage) -> Result<Self, SourceError> {
        Ok(Self {
            language,
            old: fragment(hunk, SourceSide::Old, language)?,
            new: fragment(hunk, SourceSide::New, language)?,
        })
    }

    /// Parse the captured source through the shared syntax cache and workers.
    pub async fn analyze(
        &self,
        engine: &Arc<SourceAnalysis>,
        deadline: Instant,
    ) -> Result<PatchHunkSyntax, SyntaxError> {
        let parse = |source: &PatchFragment<SourceVersion>| {
            let PatchFragment {
                content: source,
                first_line,
                prefix_rows,
            } = source.clone();
            async move {
                let content = if source.text().is_empty() {
                    None
                } else {
                    Some(
                        HighlightedSource::scoped(
                            engine
                                .parse(ParseRequest {
                                    source,
                                    language: self.language,
                                    priority: WorkPriority::Visible,
                                    deadline: Some(deadline),
                                })
                                .await?,
                        ),
                    )
                };
                Ok::<_, forge_syntax::syntax::SyntaxError>(PatchFragment {
                    content,
                    first_line,
                    prefix_rows,
                })
            }
        };
        let (old, new) = tokio::try_join!(parse(&self.old), parse(&self.new))?;
        Ok(PatchHunkSyntax { old, new })
    }
}

impl PatchHunkSyntax {
    /// Map language captures to a displayed row while leaving its file coordinates unchanged.
    pub fn append_row(
        &self,
        metadata: &mut BlockMetadata,
        coordinates: RowCoordinates,
        row: usize,
        text: &str,
    ) -> Result<(), ContractError> {
        let (fragment, line) = match coordinates {
            RowCoordinates::Removed { old_line } => (&self.old, old_line),
            RowCoordinates::Added { new_line } | RowCoordinates::Context { new_line, .. } => {
                (&self.new, new_line)
            }
        };
        if let Some(syntax) = &fragment.content {
            let source_row = line
                .checked_sub(fragment.first_line)
                .ok_or(ContractError("diff row precedes its syntax fragment"))?;
            append_syntax_row(
                metadata,
                syntax,
                source_row + fragment.prefix_rows,
                row,
                text,
            )?;
        }
        Ok(())
    }
}

fn fragment(
    hunk: &PatchHunk<'_>,
    side: SourceSide,
    language: SyntaxLanguage,
) -> Result<PatchFragment<SourceVersion>, SourceError> {
    let mut source = String::new();
    for row in &hunk.row {
        let line = match side {
            SourceSide::Old => row.old_line(),
            SourceSide::New => row.new_line(),
        };
        if line.is_some() {
            source.push_str(row.text);
            if !row.no_newline {
                source.push('\n');
            }
        }
    }
    // JSON queries recognize keys and values through object pairs. Supply the missing opener
    // when the hunk starts at a property, then skip that synthetic row when mapping captures.
    let prefix_rows =
        usize::from(language == SyntaxLanguage::Json && starts_with_json_property(&source));
    if prefix_rows != 0 {
        source.insert_str(0, "{\n");
    }
    Ok(PatchFragment {
        content: SourceVersion::new(source.into_bytes(), Representation::DisplayOnly)?,
        first_line: match side {
            SourceSide::Old => hunk.old_lines.start,
            SourceSide::New => hunk.new_lines.start,
        },
        prefix_rows,
    })
}

fn starts_with_json_property(source: &str) -> bool {
    let source = source.trim_start();
    if !source.starts_with('"') {
        return false;
    }
    let mut value = serde_json::Deserializer::from_str(source).into_iter::<String>();
    value.next().is_some_and(|name| name.is_ok())
        && source[value.byte_offset()..].trim_start().starts_with(':')
}
