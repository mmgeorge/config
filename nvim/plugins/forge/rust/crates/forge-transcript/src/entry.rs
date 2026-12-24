use std::collections::HashSet;

use forge_buffer::identity::{BlockId, TargetId};

use crate::render::RenderedEntry;

/// Display resources for a single entry, retired when its blocks are replaced.
pub(crate) struct EntryState {
    pub streams: crate::streaming::MessageStreams,
    pub order: Option<forge_exchange::timeline::order::DisplayOrder>,
    pub prompt: Vec<BlockId>,
    pub response: Vec<BlockId>,
    pub response_exchange: Option<bool>,
    pub response_tail: Option<crate::render::ResponseTail>,
    pub activity_tail: Option<crate::render::ActivityTail>,
    pub target: HashSet<TargetId>,
    pub syntax: HashSet<TargetId>,
    pub tool: Vec<crate::identity::DisplayId>,
    pub activity: crate::render::ActivityHeadings,
}

impl EntryState {
    /// Take display resources before the caller installs the entry blocks and action maps.
    pub(crate) fn take(rendered: &mut RenderedEntry) -> Self {
        Self {
            streams: crate::streaming::MessageStreams::new(std::mem::take(&mut rendered.message_tail)),
            order: rendered.order,
            prompt: std::mem::take(&mut rendered.prompt),
            response: rendered
                .entry
                .block
                .iter()
                .filter(|block| {
                    block.metadata.node.as_ref().is_some_and(|node| {
                        node.kind == forge_buffer::node::NodeKind::Message
                            && node.lifecycle == forge_buffer::node::NodeLifecycle::Live
                    })
                })
                .map(|block| block.id.clone())
                .collect(),
            response_exchange: rendered.entry.has_exchange_response(),
            response_tail: rendered.response_tail.take(),
            activity_tail: rendered.activity_tail.take(),
            target: rendered.action.keys().cloned().collect(),
            syntax: rendered.syntax.keys().cloned().collect(),
            tool: rendered.tool.keys().cloned().collect(),
            activity: crate::render::ActivityHeadings {
                fork: rendered.fork.take(),
                tool_group: std::mem::take(&mut rendered.tool_groups),
                exchange: std::mem::take(&mut rendered.exchange_headings),
            },
        }
    }
}
