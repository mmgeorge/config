use std::collections::{HashMap, HashSet};

use forge_buffer::identity::{BlockId, TargetId};

use crate::Transcript;
use crate::action::TranscriptAction;
use crate::identity::DisplayId;
use crate::render::RenderedEntry;
use crate::source_excerpt::MarkdownSyntax;
use crate::tool_output::ToolOutputView;

/// Display resources for a single entry, retired when its blocks are replaced.
pub struct EntryState {
    pub(crate) streams: crate::streaming::MessageStreams,
    pub(crate) order: Option<forge_exchange::timeline::order::DisplayOrder>,
    pub(crate) prompt: Vec<BlockId>,
    pub(crate) response: Vec<BlockId>,
    pub(crate) response_exchange: Option<bool>,
    pub(crate) target: HashSet<TargetId>,
    pub(crate) syntax: HashSet<TargetId>,
    pub(crate) tool: Vec<crate::identity::DisplayId>,
    pub(crate) activity: crate::render::ActivityHeadings,
}

impl EntryState {
    /// Collect the addresses owned by this entry before its blocks move into the document.
    fn take(rendered: &mut RenderedEntry) -> Self {
        Self {
            streams: crate::streaming::MessageStreams::new(std::mem::take(
                &mut rendered.message_tail,
            )),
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

/// Stage an entry's display resources until its source blocks have been committed.
pub(crate) struct EntryResources {
    pub(crate) id: String,
    pub(crate) state: EntryState,
    pub(crate) action: HashMap<TargetId, TranscriptAction>,
    syntax: HashMap<TargetId, MarkdownSyntax>,
    pub(crate) tool: HashMap<DisplayId, ToolOutputView>,
}

impl EntryResources {
    /// Split the display resources from the blocks and saved body addresses.
    pub(crate) fn take(rendered: &mut RenderedEntry) -> Self {
        let id = rendered.entry.id.clone();
        for output in rendered.tool.values_mut() {
            output.set_entry(&id);
        }
        Self {
            id,
            state: EntryState::take(rendered),
            action: std::mem::take(&mut rendered.action),
            syntax: std::mem::take(&mut rendered.syntax),
            tool: std::mem::take(&mut rendered.tool),
        }
    }

    /// Install the committed entry and reuse output cursors for unchanged captures.
    pub(crate) fn install(
        mut self,
        open: &mut Transcript,
        retained: &mut HashMap<DisplayId, ToolOutputView>,
    ) {
        for (call, output) in &mut self.tool {
            if let Some(mut previous) = retained.remove(call)
                && previous.retain(output)
            {
                *output = previous;
            }
        }
        open.entry.insert(self.id, self.state);
        open.action.extend(self.action);
        open.syntax.extend(self.syntax);
        open.sections.nodes.tool.extend(self.tool);
    }
}
