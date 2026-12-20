use crate::error::{Context, Result};
use forge_buffer::{
    block::BufferBlock, identity::BlockId, node::NodeLifecycle, width::WidthProfile,
};

use crate::{heading::heading_width, tool::ToolOutputView, transcript::TranscriptRenderer};

/// Render output pages for one fold without changing its document or expansion choice.
pub struct InlineOutput<'a> {
    renderer: TranscriptRenderer<'a>,
    previous: &'a BufferBlock,
    call_id: crate::identity::DisplayId,
    source: &'a ToolOutputView,
    expanded: bool,
    chunks: usize,
}

impl<'a> InlineOutput<'a> {
    /// Measure only the visible prefix. Closing a tool never loads another page.
    pub fn new(
        width: &'a WidthProfile,
        previous: &'a BufferBlock,
        call_id: crate::identity::DisplayId,
        source: &'a ToolOutputView,
        expanded: bool,
        limit: usize,
    ) -> Result<Self> {
        Ok(Self {
            renderer: TranscriptRenderer::new(heading_width(width, previous))?,
            previous,
            call_id,
            source,
            expanded,
            chunks: if expanded {
                source.inline_prefix_chunks(limit)?
            } else {
                1
            },
        })
    }

    /// Get the end of the visible chunk range.
    pub fn chunks(&self) -> usize {
        self.chunks
    }

    /// Locate a preview or continuation in the retained document.
    pub fn identity(&self, chunk: usize) -> BlockId {
        let call_id = self.call_id;
        BlockId(if chunk == 0 {
            format!("{call_id}:preview")
        } else {
            format!("{call_id}:output:{chunk}")
        })
    }

    /// Rebuild an expanded or collapsed heading under its original fold.
    pub fn heading(&self, now_ms: i64) -> Result<BufferBlock> {
        let (call, captured) = self
            .source
            .header()
            .context("inline tool heading source is missing")?;
        let instant = forge_exchange::turn::ToolInstant {
            wall_ms: now_ms,
            active_ms: captured.active_ms,
        };
        let ticking = !self.previous.metadata.clocks.is_empty();
        let mut heading = self.renderer.tool_header(
            self.previous.id.clone(),
            self.previous.metadata.target[0].id.clone(),
            output_heading(call, self.source, instant, self.expanded)
                .with_live_clock(now_ms, ticking),
        )?;
        heading
            .metadata
            .layout
            .clone_from(&self.previous.metadata.layout);
        heading
            .metadata
            .fold
            .clone_from(&self.previous.metadata.fold);
        heading
            .metadata
            .node
            .clone_from(&self.previous.metadata.node);
        heading
            .metadata
            .transcript_exchange
            .clone_from(&self.previous.metadata.transcript_exchange);
        if let Some(node) = &mut heading.metadata.node {
            node.more = self.expanded && self.chunks < self.source.inline_chunks()?;
            node.resolve(Some(self.expanded));
        }
        Ok(heading)
    }

    /// Refresh only the paging indicator after an output append.
    pub fn paging_change(&self) -> Result<Option<BufferBlock>> {
        let more = self.chunks < self.source.inline_chunks()?;
        if self
            .previous
            .metadata
            .node
            .as_ref()
            .is_none_or(|node| node.more == more)
        {
            return Ok(None);
        }
        let mut heading = self.previous.clone();
        if let Some(node) = &mut heading.metadata.node {
            node.more = more;
        }
        Ok(Some(heading))
    }

    /// Render one requested chunk at the heading's indent without its marker.
    pub fn body(&self, chunk: usize) -> Result<BufferBlock> {
        let mut block = if self.collapsed_check() {
            placeholder(self.identity(chunk))
        } else {
            self.renderer
                .tool_body(&self.call_id, self.source, self.expanded, chunk)?
        };
        block.metadata.layout = self.body_layout();
        Ok(block)
    }

    /// Render the hidden-row count under its fixed end anchor.
    pub fn hidden(&self) -> Result<BufferBlock> {
        let mut block = if self.collapsed_check() {
            placeholder(BlockId(format!("{}:hidden", self.call_id)))
        } else {
            self.renderer
                .tool_hidden(&self.call_id, self.source, self.expanded)?
        };
        block.metadata.layout = self.body_layout();
        Ok(block)
    }

    /// Keep check logs unloaded until the reader opens them.
    fn collapsed_check(&self) -> bool {
        !self.expanded
            && self
                .source
                .header()
                .is_some_and(|(call, _)| call.kind == "check")
    }

    /// Preserve indentation without duplicating the header marker.
    fn body_layout(&self) -> Option<forge_buffer::block::ContentLayout> {
        self.previous.metadata.layout.clone().map(|mut layout| {
            layout.marker = None;
            layout
        })
    }
}

/// Refresh a call's lifecycle and marker without disturbing an open body.
pub fn refresh_call(
    previous: &BufferBlock,
    width: &WidthProfile,
    call: &forge_exchange::turn::ToolCall,
    output: &ToolOutputView,
    instant: forge_exchange::turn::ToolInstant,
    ticking: bool,
) -> Result<BufferBlock> {
    let expanded = previous
        .metadata
        .node
        .as_ref()
        .is_some_and(|node| node.expansion == Some(true));
    let heading = output_heading(call, output, instant, expanded)
        .with_live_clock(instant.wall_ms, ticking);
    let mut tool = TranscriptRenderer::new(heading_width(width, previous))?
        .refresh_tool_heading(previous, heading)?;
    if let Some(node) = &mut tool.metadata.node {
        node.lifecycle = lifecycle(call);
    }
    TranscriptRenderer::resolve_marker(&mut tool)?;
    Ok(tool)
}

/// Distinguish unfinished calls from those with a terminal outcome.
pub fn lifecycle(call: &forge_exchange::turn::ToolCall) -> NodeLifecycle {
    if call.state() == forge_exchange::turn::ToolState::Running {
        NodeLifecycle::Live
    } else {
        NodeLifecycle::Settled
    }
}

/// Preserve the host's outcome marker when the provider reports a different outcome.
pub fn output_heading<'call>(
    call: &'call forge_exchange::turn::ToolCall,
    output: &ToolOutputView,
    instant: forge_exchange::turn::ToolInstant,
    expanded: bool,
) -> crate::transcript::ToolHeading<'call> {
    let mut heading = crate::transcript::ToolHeading::of(call, instant, expanded);
    if let Some(state) = output.heading_state() {
        heading.state = state;
    }
    heading
}

/// Reserve an address for a body that has not been requested.
pub fn placeholder(id: BlockId) -> BufferBlock {
    BufferBlock {
        id,
        text: Default::default(),
        metadata: Default::default(),
    }
}
