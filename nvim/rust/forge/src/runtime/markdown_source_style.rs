use std::time::{Duration, Instant};

use crate::error::{Result, ensure};
use forge_buffer::block::{BlockMetadata, BufferBlock};
use forge_buffer::identity::BlockId;
use forge_buffer::text::BufferText;
use forge_syntax::source::{Representation, SourceVersion};
use forge_syntax::syntax::{ParseRequest, SyntaxLanguage};
use forge_syntax::workers::WorkPriority;
use serde::{Deserialize, Serialize};

use super::ForgeRuntime;

/// Longest time one style request waits for Markdown syntax analysis: ten
/// seconds, matching `markdown.preview`.
const SYNTAX_DEADLINE: Duration = Duration::from_secs(10);

/// Authored Markdown that an editor view wants styled as rendered text.
#[derive(Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct SourceStyleRequest {
    /// Editor-chosen identity of the styled source, echoed in the result block.
    pub id: BlockId,
    /// Editor generation that a newer request for the same identity supersedes.
    pub generation: u64,
    /// Exact authored source, with rows separated by `\n`.
    pub source: String,
}

/// Rendered-mode marks for one source generation.
///
/// The block's text is the source split into rows, unchanged, so the editor can
/// confirm that a row still holds the styled text before it draws that row's
/// marks. Only `source_highlight`, `conceal`, and `source_overlay` are filled.
#[derive(Serialize, Deserialize)]
pub struct SourceStyleResult {
    /// Generation copied from the request.
    pub generation: u64,
    /// Source rows and their rendered-mode marks in source byte coordinates.
    pub block: BufferBlock,
}

/// Style editor-owned Markdown without opening a document or a session.
///
/// A failed syntax analysis is an error rather than an empty result, so the
/// editor keeps showing source text instead of silently dropping its marks.
pub(crate) async fn style(
    host: &ForgeRuntime,
    request: SourceStyleRequest,
) -> Result<SourceStyleResult> {
    let SourceStyleRequest {
        id,
        generation,
        source,
    } = request;
    ensure!(
        generation <= forge_buffer::MAX_COUNTER,
        "Markdown source style generation exceeds the wire range"
    );
    ensure!(!source.contains('\0'), "Markdown source contains NUL");
    id.validate()?;
    let syntax = host
        .syntax
        .analyze(ParseRequest {
            source: SourceVersion::new(source.as_bytes().to_vec(), Representation::Raw)?,
            language: SyntaxLanguage::Markdown,
            priority: WorkPriority::Visible,
            deadline: Some(Instant::now() + SYNTAX_DEADLINE),
        })
        .await
        .map_err(crate::HostError::from)
        .map_err(|failure| failure.context("Markdown source style analysis failed"))?;
    let text = BufferText::from_rows(source.split('\n'))?;
    let mut metadata = BlockMetadata::default();
    for row in 0..text.row_count() {
        let row_text = text.row(row).expect("styled source row");
        forge_diff_view::projection::append_markdown_render_row(
            &mut metadata,
            &syntax,
            row,
            row,
            row_text,
        )?;
    }
    let block = BufferBlock { id, text, metadata };
    block.validate()?;
    Ok(SourceStyleResult { generation, block })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn request(source: &str) -> SourceStyleRequest {
        SourceStyleRequest {
            id: BlockId("description:test".into()),
            generation: 3,
            source: source.to_owned(),
        }
    }

    /// Headings, bullets, fences, and emphasis produce marks at their source
    /// columns, and plain rows produce none.
    #[tokio::test]
    async fn source_style_marks_rendered_markdown_at_source_columns() -> Result<()> {
        let host = ForgeRuntime::new()?;
        let source =
            "## Heading\n- item\nSome **bold** text\n```lua\nlocal x = 1\n```\nPlain prose";
        let result = style(&host, request(source)).await?;
        assert_eq!(result.generation, 3);
        let rows: Vec<_> = (0..result.block.text.row_count())
            .map(|row| result.block.text.row(row).unwrap().to_owned())
            .collect();
        assert_eq!(rows.join("\n"), source);
        let metadata = &result.block.metadata;
        let on_row = |row: usize| {
            (
                metadata
                    .conceal
                    .iter()
                    .filter(|mark| mark.range.start.row == row)
                    .collect::<Vec<_>>(),
                metadata
                    .source_overlay
                    .iter()
                    .filter(|mark| mark.range.start.row == row)
                    .collect::<Vec<_>>(),
                metadata
                    .source_highlight
                    .iter()
                    .filter(|mark| mark.range.start.row == row)
                    .collect::<Vec<_>>(),
            )
        };

        let (conceal, _, highlight) = on_row(0);
        assert!(
            conceal
                .iter()
                .any(|mark| mark.range.start.column == 0 && mark.range.end.column == 2),
            "heading marker is not concealed: {conceal:?}"
        );
        assert!(
            highlight
                .iter()
                .any(|mark| mark.capture == "RenderMarkdownH2Bg"),
            "heading band is missing: {highlight:?}"
        );

        let (_, overlay, _) = on_row(1);
        assert!(
            overlay
                .iter()
                .any(|mark| mark.text == "●" && mark.range.start.column == 0),
            "bullet overlay is missing: {overlay:?}"
        );

        let (conceal, _, _) = on_row(2);
        let mut hidden: Vec<_> = conceal
            .iter()
            .flat_map(|mark| mark.range.start.column..mark.range.end.column)
            .collect();
        hidden.sort_unstable();
        assert_eq!(
            hidden,
            [5, 6, 11, 12],
            "emphasis delimiters are not concealed"
        );

        let (conceal, overlay, _) = on_row(3);
        assert!(
            conceal
                .iter()
                .any(|mark| mark.range.start.column == 0 && mark.range.end.column == 6),
            "fence line is not concealed: {conceal:?}"
        );
        assert!(
            overlay
                .iter()
                .any(|mark| mark.capture == "RenderMarkdownCodeInfo:lua"),
            "fence language label is missing: {overlay:?}"
        );

        let (conceal, overlay, highlight) = on_row(6);
        assert!(
            conceal.is_empty() && overlay.is_empty() && highlight.is_empty(),
            "plain prose gained marks"
        );
        assert!(metadata.decoration.is_empty() && metadata.visible_decoration.is_empty());
        Ok(())
    }
}
