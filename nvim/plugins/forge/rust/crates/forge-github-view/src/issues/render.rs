use std::collections::HashMap;

use crate::error::{Context, Result, ensure};
use crate::header;
use forge_buffer::{
    block::{BlockMetadata, BufferBlock, Decoration, TargetRange, TextPosition, TextRange},
    identity::{BlockId, TargetId},
    text::BufferText,
    width::WidthProfile,
};
use forge_github::model::IssueDetail;

pub(crate) struct IssueRows {
    pub(crate) block: Vec<BufferBlock>,
    pub(crate) target: HashMap<TargetId, String>,
}

pub(super) fn render(
    detail: &IssueDetail,
    fields: Vec<BufferBlock>,
    width: &WidthProfile,
) -> Result<IssueRows> {
    width.validate()?;
    ensure!(
        fields.len() == crate::issues::document::ISSUE_FIELD.len(),
        "rendering an issue requires every canonical field"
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
    block.push(metadata("issue:author", "Author", &author, "ForgeText")?);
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
    Ok(IssueRows { block, target })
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
