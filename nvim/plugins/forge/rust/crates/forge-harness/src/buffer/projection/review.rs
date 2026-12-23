use super::{
    BlockAnchor, ContentLayout, FoldId, FoldRange, MarkdownRole, NodeDisplay, NodeKind, NodeState,
    Result, TextPosition, TimelineRenderer, TranscriptAction, message,
};
use forge_buffer::block::TextChunk;
use forge_plan::{PlanAnnotation, PlanReviewMessageKind, PlanReviewTarget};

impl TimelineRenderer<'_> {
    pub(super) fn review_comments(
        &mut self,
        identity: &str,
        plan_id: &str,
        revision: u32,
        annotations: &[PlanAnnotation],
    ) -> Result<()> {
        for (index, annotation) in annotations.iter().enumerate() {
            let id = format!("{identity}:annotation:{index}");
            let review = annotation.review.as_ref();
            let action = |reply_index| TranscriptAction::PlanReview {
                plan_id: plan_id.to_owned(),
                revision,
                annotation_id: review.and_then(|comment| comment.annotation_id.clone()),
                thread_id: review.and_then(|comment| comment.thread_id.clone()),
                reply_index,
            };
            let title = self.content_width().inset(2).clip_path_tail(&label(annotation))?;
            self.literal(&id, &format!("▸ {title}"), Some(action(None)))?;
            let section = self.begin_section(2);
            if let Some(review) = review {
                for (position, message) in review.messages.iter().enumerate() {
                    self.review_message(
                        &format!("{id}:message:{position}"),
                        &message.body,
                        message.kind,
                        action(Some(message.reply_index)),
                    )?;
                }
            }
            self.review_message(
                &format!("{id}:request"),
                review.map_or(&annotation.body, |comment| &comment.body),
                PlanReviewMessageKind::Prompt,
                action(None),
            )?;
            self.finish_section(section, &id, true);
        }
        Ok(())
    }

    fn review_message(
        &mut self,
        id: &str,
        body: &str,
        kind: PlanReviewMessageKind,
        action: TranscriptAction,
    ) -> Result<()> {
        let mut block = message::markdown_block(self, id, body, MarkdownRole::Message)?;
        let (dot, capture) = match kind {
            PlanReviewMessageKind::Prompt => ("●", "ForgeHarnessPrompt"),
            PlanReviewMessageKind::Response => ("○", "ForgeHarnessResponse"),
        };
        let first = self.content_width().inset(2).wrapped_row_preview(&block.text, 0, 0, 1)?;
        let folded = first.more || block.text.row_count() > 1;
        block.metadata.layout = Some(ContentLayout {
            indent: 2,
            source_indent: 0,
            marker: Some(TextChunk {
                text: if folded { "▸" } else { dot }.into(),
                capture: if folded { "Normal" } else { capture }.into(),
            }),
        });
        if folded {
            let fold = FoldId(id.to_owned());
            block.metadata.node = Some(NodeState::new(fold.clone(), NodeKind::Group, NodeDisplay::Heading));
            block.metadata.fold.push(FoldRange {
                id: fold,
                start: TextPosition { row: 0, column: first.end },
                heading_start: Some(BlockAnchor {
                    block: block.id.clone(),
                    position: TextPosition { row: 0, column: 0 },
                }),
                end: BlockAnchor {
                    block: block.id.clone(),
                    position: TextPosition { row: block.text.row_count(), column: 0 },
                },
                closed: true,
                collapsed_suffix: None,
                collapse_children: false,
                expand_children: false,
                heading_marker: false,
            });
        }
        self.literal_action(&mut block, Some(action));
        self.push(block)
    }
}

fn label(annotation: &PlanAnnotation) -> String {
    if let Some(diff) = &annotation.diff {
        return diff.caption.clone();
    }
    match annotation.subject.first().map(|subject| &subject.target) {
        Some(PlanReviewTarget::Walkthrough { path, symbol, .. }) => format!("{path} · {symbol}"),
        Some(PlanReviewTarget::Declaration { path, line, .. }) => format!("{path} · L{line}"),
        Some(PlanReviewTarget::Call { path, owner, .. } | PlanReviewTarget::Behavior { path, owner, .. }) => {
            format!("{path} · {owner}")
        }
        _ => annotation.label.clone(),
    }
}
