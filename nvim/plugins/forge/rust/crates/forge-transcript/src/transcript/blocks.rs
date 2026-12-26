use forge_buffer::block::{BufferBlock, DiffGap, GapExpansion};
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::sequence::SequenceEdit;

use crate::Transcript;
use crate::entry_document::TranscriptChange;
use crate::error::{Context, Result};
use crate::render::RenderedMessage;

impl Transcript {
    /// Expose another page of the captured source excerpt.
    pub fn expand_excerpt(
        &mut self,
        block: &BlockId,
        gap: &DiffGap,
        expansion: &GapExpansion,
    ) -> Result<()> {
        let prior = self
            .excerpts
            .expand_source_gap(block, gap, expansion)?
            .context("source excerpt is no longer retained")?;
        if let Err(error) = self.replace_excerpt(block) {
            self.excerpts.restore_source_gap(block, &gap.id, prior);
            return Err(error);
        }
        self.queue_section_refresh();
        Ok(())
    }

    /// Replace a message and its action and syntax targets. Report whether source rows changed.
    pub fn replace_message(
        &mut self,
        rendered: RenderedMessage,
        heading: Option<BufferBlock>,
    ) -> Result<bool> {
        let id = &rendered.block.id;
        let previous = self
            .transcript
            .document
            .block(id)
            .context("message block is missing")?;
        let entry_id = self
            .transcript
            .entry_for_block(id)
            .context("message has no entry")?;
        let entry = self
            .entry
            .get_mut(entry_id)
            .context("message entry is missing")?;
        let retired: Vec<_> = previous
            .metadata
            .target
            .iter()
            .map(|target| target.id.clone())
            .collect();
        let syntax = TargetId(format!("{}:markdown-syntax", id.0));
        let suggestion = rendered
            .suggestion_source
            .map(|source| (id.clone(), source));
        let message = (rendered.block != *previous).then_some(rendered.block);
        let heading =
            heading.filter(|block| self.transcript.document.block(&block.id) != Some(block));
        let changed = heading.is_some() || message.is_some();
        if changed {
            self.transcript
                .edit(
                    heading
                        .into_iter()
                        .chain(message)
                        .map(|block| TranscriptChange::Block {
                            block: Box::new(block),
                        }),
                )?;
        }
        self.excerpts.retain_suggestions(suggestion);
        for target in &retired {
            self.action.remove(target);
            entry.target.remove(target);
        }
        entry.target.extend(rendered.action.keys().cloned());
        self.action.extend(rendered.action);
        self.syntax.remove(&syntax);
        self.highlight_state.remove(&syntax);
        entry.syntax.remove(&syntax);
        entry.syntax.extend(rendered.syntax.keys().cloned());
        self.syntax.extend(rendered.syntax);
        Ok(changed)
    }

    /// Apply the highlight batch if its spans still align with the current rows.
    pub fn apply_highlights(&mut self, highlighted: Vec<BufferBlock>) -> Result<()> {
        let mut edits = Vec::new();
        for syntax in highlighted {
            let Some(index) = self.transcript.document.block_index(&syntax.id) else {
                return Ok(());
            };
            let current = self
                .transcript
                .document
                .blocks(self.transcript.document.revision(), index..index + 1)?
                .next()
                .context("highlighted block is unavailable")?;
            if current.text.row_count() != syntax.text.row_count() {
                return Ok(());
            }
            if syntax.metadata.visible_decoration.is_empty() {
                continue;
            }
            let Some(block) = align_highlights(current, syntax) else {
                return Ok(());
            };
            edits.push(SequenceEdit {
                range: index..index + 1,
                block: vec![block],
            });
        }
        for edit in &edits {
            self.transcript.mark_block_dirty(&edit.block[0].id);
        }
        if self.transcript.document.edit_many(edits)?.is_some() {
            self.queue_section_refresh();
        }
        Ok(())
    }

    fn replace_excerpt(&mut self, block: &BlockId) -> Result<()> {
        let target = TargetId(format!("{}:markdown-syntax", block.0));
        let source = self.syntax.get(&target).context("missing excerpt source")?;
        let message = source
            .message
            .as_deref()
            .context("missing excerpt message")?;
        let previous = self
            .transcript
            .document
            .block(block)
            .context("missing excerpt block")?;
        let rendered = self
            .excerpts
            .render_message(
                previous,
                message,
                Some(source.role),
                source.indent,
                self.width(),
                None,
            )?
            .at_message_offset(source.origin);
        self.replace_message(rendered.into(), None)?;
        Ok(())
    }
}

fn align_highlights(current: &BufferBlock, mut syntax: BufferBlock) -> Option<BufferBlock> {
    let spans = &mut syntax.metadata.visible_decoration;
    for span in spans.iter_mut() {
        let row = span.range.start.row;
        let prefix = current.text.row(row)?.strip_suffix(syntax.text.row(row)?)?;
        span.range.start.column += prefix.len();
        span.range.end.column += prefix.len();
    }
    let mut block = current.clone();
    block.metadata.visible_decoration.append(spans);
    Some(block)
}
