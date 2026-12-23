use crate::error::Result;
use forge_buffer::block::{BufferBlock, ContentLayout};
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::width::WidthProfile;
use forge_markdown::markdown::MarkdownSuffixReplacement;
use forge_transcript::message::MessageTail;
use std::collections::{HashMap, HashSet};
/// Record the vacant response slot at the end of a transcript entry.
pub struct ResponseTail {
    pub section_id: String,
    /// The admitted turn that can place its first answer in this slot.
    pub turn_id: Option<String>,
    pub order: usize,
}

/// A terminal activity section that accepts source-tail prose without displacing siblings.
pub struct ActivityTail {
    pub section_id: String,
    pub next_order: usize,
}

/// Live entry positions and retained tails. Harness supplies the heading measurements.
pub struct EntryPresentation<Activity> {
    pub streams: HashMap<BlockId, forge_markdown::markdown::stream::MarkdownStream>,
    pub order: Option<forge_exchange::timeline::order::DisplayOrder>,
    pub prompt: Vec<forge_buffer::identity::BlockId>,
    pub response: Vec<forge_buffer::identity::BlockId>,
    pub response_exchange: Option<bool>,
    pub response_tail: Option<ResponseTail>,
    pub activity_tail: Option<ActivityTail>,
    pub target: HashSet<TargetId>,
    pub syntax: HashSet<TargetId>,
    pub tool: Vec<forge_transcript::identity::DisplayId>,
    pub activity: Activity,
    pub message_tail: HashMap<forge_buffer::identity::BlockId, RenderedTail>,
}
/// A Markdown continuation certified against the last block published at this width.
pub struct RenderedTail {
    id: BlockId,
    layout: Option<ContentLayout>,
    width: WidthProfile,
    text: forge_buffer::text::BufferText,
    tail: forge_transcript::message::MessageTail,
}

impl RenderedTail {
    /// Bind the source boundary to the materialized block, including its role marker.
    pub fn capture(
        block: &BufferBlock,
        width: &WidthProfile,
        tail: forge_transcript::message::MessageTail,
    ) -> Self {
        Self {
            id: block.id.clone(),
            layout: block.metadata.layout.clone(),
            width: width.clone(),
            text: block.text.clone(),
            tail,
        }
    }

    /// Advance the prefix only after a matching append. A mismatch requires a full redraw.
    pub fn append_at(
        &mut self,
        previous: &BufferBlock,
        append: &forge_exchange::MessageAppend,
        offset: usize,
        width: &WidthProfile,
    ) -> Result<forge_transcript::message::TailEdit> {
        use forge_transcript::message::TailEdit;
        if !self.matches(previous, width) {
            return Ok(TailEdit::Reparse);
        }
        let change = if offset == 0 {
            self.tail.append(previous, append, width)?
        } else {
            self.tail.append_at(previous, append, offset, width)?
        };
        if let TailEdit::Replace(block) = &change {
            self.text.clone_from(&block.text);
        }
        Ok(change)
    }

    /// Retain sealed Markdown rows while all display and source dependencies still match.
    pub fn reparse(
        &self,
        previous: &BufferBlock,
        source: &str,
        append: &forge_exchange::MessageAppend,
        width: &WidthProfile,
    ) -> Result<Option<(MarkdownSuffixReplacement, MessageTail)>> {
        if !self.matches(previous, width) {
            return Ok(None);
        }
        Ok(self.tail.resolve_source(previous, source, append, width)?)
    }
    /// Check the visible predecessor independently of the timeline's source offset.
    fn matches(&self, previous: &BufferBlock, width: &WidthProfile) -> bool {
        self.id == previous.id
            && self.layout == previous.metadata.layout
            && self.width == *width
            && self.text == previous.text
    }
}
