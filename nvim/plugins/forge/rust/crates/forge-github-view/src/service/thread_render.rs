use std::collections::BTreeMap;
use std::hash::{Hash, Hasher};

use crate::error::{Context, Result, ensure};
use crate::review::{ReviewTarget, section::ReviewThread};
use forge_buffer::block::{BlockMetadata, BufferBlock, Decoration, TargetRange, TextPosition, TextRange};
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::text::BufferText;
use forge_buffer::width::WidthProfile;
use forge_markdown::markdown::{MarkdownLink, MarkdownRenderer};

use super::blocks::fold_blocks;

pub(super) struct ThreadRows {
    pub block: Vec<BufferBlock>,
    pub link: BTreeMap<BlockId, Vec<MarkdownLink>>,
    pub target: BTreeMap<TargetId, ReviewTarget>,
}

pub(super) fn render(thread: &ReviewThread, width: &WidthProfile) -> Result<ThreadRows> {
    render_range(thread, width, 0, true)
}

pub(super) fn render_range(
    thread: &ReviewThread,
    width: &WidthProfile,
    start: usize,
    complete: bool,
) -> Result<ThreadRows> {
    let mut rows = ThreadRows {
        block: Vec::new(),
        link: BTreeMap::new(),
        target: BTreeMap::new(),
    };
    let prefix = identity("thread", &thread.node_id);
    if complete {
        rows.boundary(format!("{prefix}:start"))?;
    }
    for (comment_offset, comment) in thread.comment[start..].iter().enumerate() {
        let prefix = identity(&prefix, &comment.node_id);
        let comment_start = rows.block.len();
        let author = comment.author.as_deref().unwrap_or("Deleted user");
        let is_reply = start + comment_offset > 0;
        let icon = if is_reply { "↳" } else { "󰅺" };
        let action = if is_reply { "replied" } else { "commented" };
        let timestamp = comment
            .updated_at
            .as_deref()
            .or(comment.created_at.as_deref());
        let date = timestamp
            .map(forge_buffer::presentation_time::relative)
            .unwrap_or_default();
        let left = format!(
            "{icon} {author} {action}{} ",
            if date.is_empty() {
                String::new()
            } else {
                format!(" {date}")
            }
        );
        let line = comment.line.or(thread.line);
        let right = if is_reply {
            String::new()
        } else {
            format!(
                " L{}",
                line.map_or_else(|| "?".into(), |line| line.to_string())
            )
        };
        rows.comment_rule(format!("{prefix}:author"), &left, &right, width, timestamp)?;
        rows.comment_body(format!("{prefix}:body"), &comment.body, width)?;
        if comment.viewer_did_author {
            rows.action(
                format!("{prefix}:edit"),
                "Edit comment",
                ReviewTarget::ThreadComment {
                    thread: thread.node_id.clone(),
                    comment: comment.node_id.clone(),
                    reply: false,
                },
            )?;
        }
        if thread.can_reply {
            rows.action(
                format!("{prefix}:reply"),
                "Reply",
                ReviewTarget::ThreadComment {
                    thread: thread.node_id.clone(),
                    comment: comment.node_id.clone(),
                    reply: true,
                },
            )?;
        }
        if !comment.url.is_empty() {
            rows.action(
                format!("{prefix}:browser"),
                "Open comment in browser",
                ReviewTarget::Browser {
                    url: comment.url.clone(),
                },
            )?;
        }
        rows.comment_footer(format!("{prefix}:footer"), width)?;
        fold_blocks(&mut rows.block[comment_start..], format!("review:{prefix}"), true);
    }
    if let Some(cursor) = &thread.next_cursor {
        rows.action(
            format!("{prefix}:more"),
            "Load additional thread comments",
            ReviewTarget::ThreadMore {
                thread: thread.node_id.clone(),
                cursor: cursor.clone(),
            },
        )?;
    }
    if complete {
        rows.boundary(format!("{prefix}:end"))?;
    }
    Ok(rows)
}

impl crate::review::ReviewDocument {
    pub(super) fn replace_thread_rows(
        &mut self,
        thread: &str,
        continuation: bool,
        rows: ThreadRows,
    ) -> Result<Option<forge_buffer::patch::BufferPatch>> {
        let Some(buffer) = self.buffer.as_mut() else {
            return Ok(None);
        };
        let prefix = identity("thread", thread);
        let range = if continuation {
            let index = buffer
                .block_index(&BlockId(format!("{prefix}:more")))
                .context("thread continuation marker is no longer presented")?;
            index..index + 1
        } else {
            let start = buffer
                .block_index(&BlockId(format!("{prefix}:start")))
                .context("thread presentation start is missing")?;
            let end = buffer
                .block_index(&BlockId(format!("{prefix}:end")))
                .context("thread presentation end is missing")?;
            ensure!(start <= end, "thread presentation anchors are reversed");
            start..end + 1
        };
        let mut removed_block = Vec::new();
        let mut removed_target = std::collections::BTreeSet::new();
        for block in buffer.blocks(buffer.revision(), range.clone())? {
            removed_block.push(block.id.clone());
            removed_target.extend(block.metadata.target.iter().map(|target| target.id.clone()));
        }
        ensure!(
            rows
                .target
                .keys()
                .all(|target| !self.rendered_targets.contains_key(target)
                    || removed_target.contains(target)),
            "review target identity collision"
        );
        let patch = buffer.edit(range, rows.block)?;
        for block in removed_block {
            self.rendered_links.remove(&block);
        }
        for target in removed_target {
            self.rendered_targets.remove(&target);
        }
        self.rendered_links.extend(rows.link);
        self.rendered_targets.extend(rows.target);
        Ok(patch)
    }
}

impl ThreadRows {
    fn boundary(&mut self, identity: String) -> Result<()> {
        self.block.push(BufferBlock {
            id: BlockId(identity),
            text: BufferText::from_rows([""])?,
            metadata: BlockMetadata::default(),
        });
        Ok(())
    }
    fn comment_rule(
        &mut self,
        identity: String,
        left: &str,
        right: &str,
        width: &WidthProfile,
        timestamp: Option<&str>,
    ) -> Result<()> {
        let text = rule_line(left, right, width)?;
        let mut metadata = full_row_style(&text, "ForgeReviewCommentHeader");
        if let Some(timestamp) = timestamp {
            let date = forge_buffer::presentation_time::relative(timestamp);
            if !date.is_empty() {
                append_term(&mut metadata, &text, &date, "ForgeStatusDate");
            }
        }
        self.block.push(BufferBlock {
            id: BlockId(identity),
            text: BufferText::from_rows([text])?,
            metadata,
        });
        Ok(())
    }

    fn comment_body(&mut self, identity: String, source: &str, width: &WidthProfile) -> Result<()> {
        let id = BlockId(identity);
        let mut rendered = MarkdownRenderer::render_transcript(id.clone(), source, width)?;
        rendered.block.metadata.decoration.insert(
            0,
            Decoration {
                range: TextRange {
                    start: TextPosition { row: 0, column: 0 },
                    end: TextPosition {
                        row: rendered.block.text.row_count(),
                        column: 0,
                    },
                },
                capture: "ForgeReviewComment".into(),
                priority: 90,
            },
        );
        self.link.insert(id, rendered.link);
        self.block.push(rendered.block);
        Ok(())
    }

    fn comment_footer(&mut self, identity: String, width: &WidthProfile) -> Result<()> {
        let text = "-".repeat(width.columns);
        self.block.push(BufferBlock {
            id: BlockId(identity),
            text: BufferText::from_rows([text.clone()])?,
            metadata: full_row_style(&text, "ForgeReviewCommentHeader"),
        });
        Ok(())
    }

    fn action(&mut self, identity: String, label: &str, target: ReviewTarget) -> Result<()> {
        let target_id = TargetId(identity.clone());
        self.target.insert(target_id.clone(), target);
        self.block.push(BufferBlock {
            id: BlockId(identity),
            text: BufferText::from_rows([label])?,
            metadata: BlockMetadata {
                target: vec![TargetRange {
                    id: target_id,
                    range: TextRange {
                        start: TextPosition { row: 0, column: 0 },
                        end: TextPosition {
                            row: 0,
                            column: label.len(),
                        },
                    },
                }],
                visible_decoration: full_row_style(label, "ForgeReviewComment").visible_decoration,
                ..BlockMetadata::default()
            },
        });
        Ok(())
    }
}

fn rule_line(left: &str, right: &str, width: &WidthProfile) -> Result<String> {
    let mut left = left.to_owned();
    let mut right = right.to_owned();
    let mut fixed = width.cells(&format!("{left}{right}"), 0)?;
    if fixed > width.columns {
        let available = width.columns.saturating_sub(width.cells(&right, 0)?);
        left = truncate_display(&left, available, width)?;
        fixed = width.cells(&format!("{left}{right}"), 0)?;
    }
    if fixed > width.columns {
        let available = width.columns.saturating_sub(width.cells(&left, 0)?);
        right = truncate_display(&right, available, width)?;
        fixed = width.cells(&format!("{left}{right}"), 0)?;
    }
    Ok(format!(
        "{left}{}{right}",
        "-".repeat(width.columns.saturating_sub(fixed))
    ))
}

fn truncate_display(text: &str, available: usize, width: &WidthProfile) -> Result<String> {
    let mut rendered = String::new();
    for character in text.chars() {
        let candidate = format!("{rendered}{character}");
        if width.cells(&candidate, 0)? > available {
            break;
        }
        rendered.push(character);
    }
    Ok(rendered)
}

fn full_row_style(text: &str, capture: &str) -> BlockMetadata {
    BlockMetadata {
        visible_decoration: vec![Decoration {
            range: TextRange {
                start: TextPosition { row: 0, column: 0 },
                end: TextPosition {
                    row: 0,
                    column: text.len(),
                },
            },
            capture: capture.into(),
            priority: 200,
        }],
        ..Default::default()
    }
}

fn append_term(metadata: &mut BlockMetadata, text: &str, term: &str, capture: &str) {
    let Some(column) = text.find(term) else {
        return;
    };
    metadata.visible_decoration.push(Decoration {
        range: TextRange {
            start: TextPosition { row: 0, column },
            end: TextPosition {
                row: 0,
                column: column + term.len(),
            },
        },
        capture: capture.into(),
        priority: 210,
    });
}

fn identity(prefix: &str, source: &str) -> String {
    let mut hash = std::hash::DefaultHasher::new();
    source.hash(&mut hash);
    format!("{prefix}:{:016x}", hash.finish())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn thread_body_matches_transcript_markdown() -> Result<()> {
        let id = BlockId("thread:comment:body".into());
        let source = "Checking **the diff** in [parser](src/parser.rs). `a*b` \\*";
        let width = WidthProfile::default();
        let transcript = MarkdownRenderer::render_transcript(id.clone(), source, &width)?;
        let mut thread = ThreadRows {
            block: Vec::new(),
            link: BTreeMap::new(),
            target: BTreeMap::new(),
        };
        thread.comment_body(id.0.clone(), source, &width)?;
        let body = &thread.block[0];
        body.validate()?;
        assert_eq!(body.text.row(0), Some("Checking the diff in parser. a*b *"));
        assert_eq!(body.text, transcript.block.text);
        assert_eq!(body.metadata.target, transcript.block.metadata.target);
        assert_eq!(
            body.metadata.decoration[1..],
            transcript.block.metadata.decoration
        );
        assert_eq!(thread.link[&id][0].destination, "src/parser.rs");
        assert_eq!(thread.link[&id][0].target, transcript.link[0].target);
        Ok(())
    }
}
