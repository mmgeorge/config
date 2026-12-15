use std::collections::HashMap;

use crate::error::{Context, Result, ensure};
use forge_buffer::{
    block::{
        BlockAnchor, BlockMetadata, BufferBlock, Decoration, FoldRange, TargetRange, TextPosition,
        TextRange,
    },
    identity::{BlockId, FoldId, TargetId},
    text::BufferText,
    width::WidthProfile,
};
use forge_github::model::IssueDetail;
use forge_github_review::header;
use forge_markdown::markdown::{MarkdownLinkKind, MarkdownRenderer};

pub struct IssueProjection {
    pub block: Vec<BufferBlock>,
    pub target: HashMap<TargetId, String>,
}

pub fn project(
    detail: &IssueDetail,
    fields: Vec<BufferBlock>,
    width: &WidthProfile,
) -> Result<IssueProjection> {
    project_at_width(detail, fields, width, false)
}

pub(crate) fn project_at_width(
    detail: &IssueDetail,
    fields: Vec<BufferBlock>,
    width: &WidthProfile,
    preview: bool,
) -> Result<IssueProjection> {
    width.validate()?;
    ensure!(
        fields.len() == crate::issue::ISSUE_FIELD.len(),
        "issue projection requires every canonical field"
    );
    let mut field: HashMap<_, _> = fields
        .into_iter()
        .map(|block| (block.id.clone(), block))
        .collect();
    let mut block = Vec::new();
    let mut target = HashMap::new();
    let mut take = |name: &str| {
        field
            .remove(&BlockId(format!("region:{name}")))
            .with_context(|| format!("missing issue field {name}"))
    };
    block.push(take("title")?);
    let mut repository = metadata(
        "issue:metadata",
        "Repo",
        &format!("{} #{}", detail.repo, detail.number),
        "ForgeStatusRemote",
    )?;
    source_target(&mut repository, "issue:browse", &detail.url, &mut target);
    block.push(repository);
    let author = if detail.author.is_empty() {
        String::new()
    } else {
        format!("@{}", detail.author.trim_start_matches('@'))
    };
    block.push(metadata("issue:author", "Author", &author, "Normal")?);
    for name in ["status", "assignees", "labels", "milestone"] {
        block.push(take(name)?);
    }
    let activity =
        forge_buffer::presentation_time::latest_activity(
            [&detail.updated_at, &detail.created_at]
                .into_iter()
                .map(String::as_str)
                .chain(detail.comments.iter().flat_map(|comment| {
                    [comment.updated_at.as_str(), comment.created_at.as_str()]
                })),
        );
    block.push(metadata(
        "issue:activity",
        "Activity",
        &activity,
        "ForgeStatusDate",
    )?);
    block.push(readonly("issue:body-gap", "")?);
    // The thread renderer needs the original Markdown at the card's inner width.
    if !preview {
        block.push(readonly(
            "issue:body-heading",
            &message_heading(&detail.author, &detail.created_at, detail.body_edited),
        )?);
        block.push(take("body")?);
        for (index, comment) in detail.comments.iter().enumerate() {
            let edited = !comment.updated_at.is_empty() && comment.updated_at != comment.created_at;
            let mut heading = readonly(
                &format!("issue:comment:{index}:label"),
                &message_heading(&comment.author, &comment.created_at, edited),
            )?;
            let destination = match comment.editable_id {
                Some(id) => format!("issue:comment:{index}:browse:{id}"),
                None => format!("issue:comment:{index}:browse"),
            };
            source_target(&mut heading, &destination, &comment.url, &mut target);
            block.push(heading);
            block.push(readonly(
                &format!("issue:comment:{index}:body"),
                &comment.body,
            )?);
        }
        return Ok(IssueProjection { block, target });
    }
    block.push(label("issue:body-label", "Description:")?);
    let mut body = take("body")?;
    description(&mut body, width)?;
    block.push(body);
    block.push(readonly("issue:comments-gap", "")?);
    let mut comments = label(
        "issue:comments-label",
        &format!("Comments ({}):", detail.comments_count),
    )?;
    if !detail.comments.is_empty() {
        comments.metadata.fold.push(FoldRange {
            collapsed_suffix: None,
            heading_start: None,
            collapse_children: false,
            expand_children: false,
            heading_marker: false,
            id: FoldId("issue:comments".into()),
            start: TextPosition { row: 0, column: 0 },
            end: BlockAnchor {
                block: BlockId("issue:comments-end".into()),
                position: TextPosition { row: 0, column: 0 },
            },
            closed: false,
        });
    }
    block.push(comments);
    let mut bytes = block
        .iter()
        .map(|block| block.text.byte_count())
        .sum::<usize>();
    let date: Vec<_> = detail
        .comments
        .iter()
        .map(|comment| {
            forge_buffer::presentation_time::latest_activity([
                comment.updated_at.as_str(),
                comment.created_at.as_str(),
            ])
        })
        .collect();
    let author_width = detail
        .comments
        .iter()
        .map(|comment| width.cells(&comment.author, 0))
        .collect::<Result<Vec<_>, _>>()?
        .into_iter()
        .max()
        .unwrap_or(0);
    let date_width = date
        .iter()
        .map(|text| width.cells(text, 0))
        .collect::<Result<Vec<_>, _>>()?
        .into_iter()
        .max()
        .unwrap_or(0);
    for (index, comment) in detail.comments.iter().enumerate() {
        let heading_id = format!("issue:comment:{index}:label");
        let body_id = BlockId(format!("issue:comment:{index}:body"));
        let displayed_date = if index > 0 && date[index] == date[index - 1] {
            ""
        } else {
            date[index].as_str()
        };
        let prefix = format!(
            "󰅺 {}{} {}{}  ",
            comment.author,
            " ".repeat(author_width.saturating_sub(width.cells(&comment.author, 0)?)),
            displayed_date,
            " ".repeat(date_width.saturating_sub(width.cells(displayed_date, 0)?))
        );
        let preview = MarkdownRenderer::sentence_preview(&comment.body).unwrap_or_default();
        let available = width.columns.saturating_sub(width.cells(&prefix, 0)?);
        let preview = truncate_comment_preview(&preview, available + 4, width)?;
        let heading_rows = wrap_comment_heading(&format!("{prefix}{preview}"), width)?;
        let mut heading = readonly(&heading_id, &heading_rows.join("\n"))?;
        decorate_rows(&mut heading, "ForgeReviewComment");
        source_target(
            &mut heading,
            &format!("issue:comment:{index}:browse"),
            &comment.url,
            &mut target,
        );
        let rendered = MarkdownRenderer::render_transcript(body_id.clone(), &comment.body, width)?;
        let mut body = rendered.block;
        for link in rendered.link {
            if matches!(link.kind, MarkdownLinkKind::Inline)
                && (link.destination.starts_with("https://")
                    || link.destination.starts_with("http://"))
            {
                target.insert(link.target, link.destination);
            }
        }
        body.metadata
            .target
            .retain(|range| target.contains_key(&range.id));
        decorate_rows(&mut body, "ForgeReviewComment");
        heading.metadata.fold.push(FoldRange {
            collapsed_suffix: None,
            heading_start: None,
            collapse_children: false,
            expand_children: false,
            heading_marker: false,
            id: FoldId(format!("issue:comment:{index}")),
            start: TextPosition {
                row: heading.text.row_count() - 1,
                column: 0,
            },
            end: BlockAnchor {
                block: body_id,
                position: TextPosition {
                    row: body.text.row_count(),
                    column: 0,
                },
            },
            closed: true,
        });
        bytes = bytes
            .checked_add(heading.text.byte_count())
            .and_then(|bytes| bytes.checked_add(body.text.byte_count()))
            .context("issue projection size overflow")?;
        block.push(heading);
        block.push(body);
    }
    block.push(readonly("issue:comments-end", "")?);
    Ok(IssueProjection { block, target })
}

/// Format the original posting time independently of subsequent edits.
fn message_heading(author: &str, created_at: &str, edited: bool) -> String {
    let author = author.trim_start_matches('@');
    let mut heading = if author.is_empty() { "ghost" } else { author }.to_owned();
    if !created_at.is_empty() {
        heading.push_str(" · ");
        heading.push_str(&forge_buffer::presentation_time::relative(created_at));
    }
    if edited {
        heading.push_str(" · edited");
    }
    heading
}

/// Reapply source decorations to a description whose authored text changed.
pub(crate) fn description(block: &mut BufferBlock, width: &WidthProfile) -> Result<()> {
    let source = block.text.wire_rows().join("\n");
    let source_style = MarkdownRenderer::source(block.id.clone(), &source, width)?;
    block.metadata.decoration = source_style.block.metadata.decoration;
    Ok(())
}

fn readonly(id: &str, text: &str) -> Result<BufferBlock> {
    Ok(BufferBlock {
        id: BlockId(id.into()),
        text: BufferText::from_rows(text.split('\n'))?,
        metadata: BlockMetadata::default(),
    })
}

/// Draw a generated header value with the same alignment as editable fields.
fn metadata(id: &str, name: &str, value: &str, capture: &str) -> Result<BufferBlock> {
    let mut block = readonly(id, value)?;
    header::label(&mut block, name);
    decorate_rows(&mut block, capture);
    Ok(block)
}

fn decorate_rows(block: &mut BufferBlock, capture: &str) {
    block.metadata.decoration.push(Decoration {
        range: TextRange {
            start: TextPosition { row: 0, column: 0 },
            end: TextPosition {
                row: block.text.row_count(),
                column: 0,
            },
        },
        capture: capture.into(),
        priority: 90,
    });
}

fn truncate_preview(source: &str, columns: usize, width: &WidthProfile) -> Result<String> {
    if width.cells(source, 0)? <= columns {
        return Ok(source.into());
    }
    if columns < 3 {
        return Ok(".".repeat(columns));
    }
    let mut start = 0;
    let mut end = source.len();
    while start < end {
        let middle = source.ceil_char_boundary(start + (end - start).div_ceil(2));
        if width.cells(&source[..middle], 0)? <= columns - 3 {
            start = middle;
        } else {
            end = source.floor_char_boundary(middle - 1);
        }
    }
    let mut result = source[..start].to_owned();
    result.push_str("...");
    Ok(result)
}

fn truncate_comment_preview(source: &str, columns: usize, width: &WidthProfile) -> Result<String> {
    if width.cells(source, 0)? <= columns || columns <= 4 {
        return truncate_preview(source, columns, width);
    }
    let truncated = truncate_preview(source, columns - 1, width)?;
    Ok(format!("{} ...", truncated.trim_end_matches('.')))
}

fn wrap_comment_heading(source: &str, width: &WidthProfile) -> Result<Vec<String>> {
    if width.cells(source, 0)? <= width.columns {
        return Ok(vec![source.into()]);
    }
    let mut split = None;
    let mut previous_split = None;
    for (offset, character) in source.char_indices() {
        if character.is_whitespace() && width.cells(&source[..offset], 0)? <= width.columns {
            previous_split = split;
            split = Some(offset);
        }
    }
    let mut split = split.context("comment heading has no wrap boundary")?;
    if source[split..].trim_start().starts_with("...") {
        split = previous_split.context("comment preview suffix has no word boundary")?;
    }
    Ok(vec![
        source[..split].into(),
        source[split..].trim_start().into(),
    ])
}

fn label(id: &str, text: &str) -> Result<BufferBlock> {
    let mut block = readonly(id, text)?;
    block.metadata.decoration.push(Decoration {
        range: TextRange {
            start: TextPosition { row: 0, column: 0 },
            end: TextPosition {
                row: block.text.row_count(),
                column: 0,
            },
        },
        capture: "ForgeStatusHeader".into(),
        priority: 200,
    });
    Ok(block)
}

fn source_target(
    block: &mut BufferBlock,
    id: &str,
    url: &str,
    target: &mut HashMap<TargetId, String>,
) {
    if url.is_empty() {
        return;
    }
    let id = TargetId(id.into());
    target.insert(id.clone(), url.into());
    block.metadata.target.push(TargetRange {
        id,
        range: TextRange {
            start: TextPosition { row: 0, column: 0 },
            end: TextPosition {
                row: block.text.row_count(),
                column: 0,
            },
        },
    });
}
