use forge_buffer::block::{ContentLayout, FoldRange, TextChunk, TextPosition};
use forge_buffer::identity::{FoldId, TargetId};
use forge_buffer::node::{NodeDisplay, NodeKind, NodeState};
use forge_plan::{PlanAnnotation, PlanReviewMessageKind, PlanReviewTarget};

use crate::error::Result;
use crate::rows::{entry::EntryBlocks, whole_target};

use super::{EntryRenderer, MarkdownRole, TranscriptAction};

impl EntryRenderer<'_> {
    /// Attach each comment and reply to its saved discussion as the row is drawn.
    pub(super) fn review_comments(
        &mut self,
        identity: &str,
        plan_id: &str,
        revision: u32,
        annotations: &[PlanAnnotation],
    ) -> Result<()> {
        let blocks = &mut self.blocks;
        for (index, annotation) in annotations.iter().enumerate() {
            let id = format!("{identity}:annotation:{index}");
            let review = annotation.review.as_ref();
            let mut link = |target, reply_index| {
                self.action.insert(
                    target,
                    TranscriptAction::PlanReview {
                        plan_id: plan_id.to_owned(),
                        revision,
                        annotation_id: review.and_then(|comment| comment.annotation_id.clone()),
                        thread_id: review.and_then(|comment| comment.thread_id.clone()),
                        reply_index,
                    },
                );
            };
            let title = blocks
                .content_width()
                .inset(2)
                .clip_path_tail(&label(annotation))?;
            let heading = blocks.literal(&id, &format!("▸ {title}"))?;
            link(whole_target(heading), None);
            let section = blocks.begin_section(2);
            if let Some(review) = review {
                for (position, message) in review.messages.iter().enumerate() {
                    let target = review_message(
                        blocks,
                        &format!("{id}:message:{position}"),
                        &message.body,
                        message.kind,
                    )?;
                    link(target, Some(message.reply_index));
                }
            }
            let target = review_message(
                blocks,
                &format!("{id}:request"),
                review.map_or(&annotation.body, |comment| &comment.body),
                PlanReviewMessageKind::Prompt,
            )?;
            link(target, None);
            blocks.finish_section(section, &id, true);
        }
        Ok(())
    }
}

fn review_message(
    blocks: &mut EntryBlocks<'_>,
    id: &str,
    body: &str,
    kind: PlanReviewMessageKind,
) -> Result<TargetId> {
    let mut block = blocks.markdown_block(id, body, MarkdownRole::Message, None)?;
    let (dot, capture) = match kind {
        PlanReviewMessageKind::Prompt => ("●", "ForgeHarnessPrompt"),
        PlanReviewMessageKind::Response => ("○", "ForgeHarnessResponse"),
    };
    let first = blocks
        .content_width()
        .inset(2)
        .wrapped_row_preview(&block.text, 0, 0, 1)?;
    let folded = first.more || block.text.row_count() > 1;
    block.metadata.layout = Some(ContentLayout {
        indent: 2,
        source_indent: 0,
        marker: Some(TextChunk {
            text: if folded { "▸" } else { dot }.into(),
            capture: if folded { "ForgeText" } else { capture }.into(),
        }),
    });
    if folded {
        let fold = FoldId(id.to_owned());
        block.metadata.node = Some(NodeState::new(
            fold.clone(),
            NodeKind::Group,
            NodeDisplay::Heading,
        ));
        block.metadata.fold.push(FoldRange::within_block(
            &block,
            fold,
            TextPosition {
                row: 0,
                column: first.end,
            },
            true,
        ));
    }
    let target = whole_target(&mut block);
    blocks.push(block);
    Ok(target)
}

fn label(annotation: &PlanAnnotation) -> String {
    if let Some(diff) = &annotation.diff {
        return diff.caption.clone();
    }
    match annotation.subject.first().map(|subject| &subject.target) {
        Some(PlanReviewTarget::Walkthrough { path, symbol, .. }) => format!("{path} · {symbol}"),
        Some(PlanReviewTarget::Declaration { path, line, .. }) => format!("{path} · L{line}"),
        Some(PlanReviewTarget::Behavior { path, owner, .. }) => format!("{path} · {owner}"),
        _ => annotation.label.clone(),
    }
}
