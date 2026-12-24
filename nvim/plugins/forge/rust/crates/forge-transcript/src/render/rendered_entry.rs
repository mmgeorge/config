//! Own rendered rows and the retained sources used for updates and inspection.
use std::collections::HashMap;

use forge_buffer::block::{BufferBlock, TargetRange};
use forge_buffer::identity::{BlockId, FoldId, TargetId};
use forge_buffer::node::{NodeDisplay, NodeKind, NodeState};
use forge_buffer::width::WidthProfile;

use super::{ExchangeHeading, MarkdownRole, RenderedMessage, ToolGroupSummary};
use crate::action::{DiffSource, TranscriptAction};
use crate::blocks;
use crate::entry_document::TranscriptEntry;
use crate::error::Result;
use crate::identity::DisplayId;
use crate::message::RenderedTail;
use crate::rows::{activity_literal, finalize};
use crate::tool_group::refresh_retained_tool_labels;
use crate::tool_output::ToolOutputView;

/// Rendered document blocks and the source data needed to inspect or update them.
pub struct RenderedEntry {
    pub order: Option<forge_exchange::timeline::order::DisplayOrder>,
    /// Original session of a closed saved exchange that can supply a warm fork.
    pub fork_source: Option<String>,
    /// Identify a saved Agents fold without loading child rows to issue its expansion target.
    pub agent_summary_version: Option<String>,
    pub fork: Option<forge_history::fork_lineage::ForkNotice>,
    pub workspace_error: Option<String>,
    pub entry: TranscriptEntry,
    pub prompt: Vec<BlockId>,
    pub action: HashMap<TargetId, TranscriptAction>,
    pub tool: HashMap<DisplayId, ToolOutputView>,
    pub text_body: HashMap<BlockId, crate::saved::DocumentTextBody>,
    pub tool_groups: HashMap<String, ToolGroupSummary>,
    pub exchange_headings: HashMap<String, ExchangeHeading>,
    pub message_tail: HashMap<BlockId, RenderedTail>,
    pub response_tail: Option<ResponseTail>,
    pub activity_tail: Option<ActivityTail>,
    pub syntax: HashMap<TargetId, crate::source_excerpt::MarkdownSyntax>,
    /// Suggestion sources retained for paging and reflow of settled replies.
    pub suggestion: HashMap<BlockId, Box<crate::source_excerpt::SuggestionSource>>,
}

/// A response slot reserved for the admitted turn.
pub struct ResponseTail {
    pub section_id: String,
    pub turn_id: Option<String>,
    pub order: usize,
}

/// The last activity section that accepts appended prose.
pub struct ActivityTail {
    pub section_id: String,
    pub next_order: usize,
}

impl RenderedEntry {
    /// Collapse responses that have left the recent-response window.
    pub(crate) fn settle_responses(&mut self) {
        for block in &mut self.entry.block {
            crate::message::settle(block);
        }
    }

    /// Retain read-only links through the child's pinned prefix.
    pub(crate) fn restrict_fork_navigation(&mut self) {
        self.suggestion.clear();
        for job in self.syntax.values_mut() {
            job.suggestion = None;
        }
        self.action.retain(|_, action| {
            matches!(
                action,
                TranscriptAction::File { .. }
                    | TranscriptAction::Url { .. }
                    | TranscriptAction::SourceLine { .. }
                    | TranscriptAction::AgentExchange { .. }
            )
        });
        for block in &mut self.entry.block {
            block.metadata.prompt_input_id = None;
            block
                .metadata
                .target
                .retain(|target| self.action.contains_key(&target.id));
        }
    }

    /// Render saved prose with the same links and source decorations as live prose.
    pub(crate) fn retained_prose(
        id: BlockId,
        text: &str,
        role: MarkdownRole,
        node: Option<NodeState>,
        exchange_id: &str,
        width: &WidthProfile,
    ) -> Result<Self> {
        Self::retained_markdown(id, text, role, node, exchange_id, width, None)
    }

    /// Render saved Markdown with its opening prompt when both bodies are complete.
    pub(crate) fn retained_markdown(
        id: BlockId,
        text: &str,
        role: MarkdownRole,
        node: Option<NodeState>,
        exchange_id: &str,
        width: &WidthProfile,
        suggestion_prompt: Option<&str>,
    ) -> Result<Self> {
        let message = crate::source_excerpt::ExcerptCache::default().render(
            &id.0, text, role, width.into(), 2, suggestion_prompt,
        )?;
        let mut rendered: RenderedMessage = message.into();
        if node.is_some() {
            rendered.block.metadata.node = node;
        }
        rendered.block.metadata.transcript_exchange = Some(exchange_id.to_owned());
        let mut entry = Self::retained_block(rendered.block, width, false)?;
        entry.action = rendered.action;
        entry.syntax = rendered.syntax;
        if let Some(source) = rendered.suggestion_source {
            entry.suggestion.insert(id, source);
        }
        Ok(entry)
    }

    /// Show the summary now and load the comparison when the user opens it.
    pub(crate) fn saved_patch(
        width: &WidthProfile,
        exchange_id: &str,
        id: String,
        label: &str,
        unit: &str,
        stats: forge_diff::patch::PatchStats,
        source: forge_history::timeline::diff::SavedDiff,
    ) -> Result<Self> {
        let action = TranscriptAction::Diff { source: DiffSource::Saved(source), syntax: false };
        let target = TargetId(id.clone());
        let row_width = forge_buffer::width::LayoutWidth::from(width);
        let mut heading = crate::rows::changes::summary_heading(
            row_width,
            BlockId(id.clone()),
            label,
            unit,
            "",
            stats,
        )?;
        heading.metadata.transcript_exchange = Some(exchange_id.to_owned());
        let range = crate::rows::changes::whole_block(&heading);
        heading.metadata.target.push(TargetRange {
            id: target.clone(),
            range,
        });
        let mut rendered = Self::retained_block(heading, width, false)?;
        rendered.entry.block.push(BufferBlock {
            id: BlockId(format!("{id}:unloaded")),
            text: Default::default(),
            metadata: Default::default(),
        });
        crate::rows::retained_fold(&mut rendered.entry.block, 0, NodeKind::Changes)?;
        blocks::fold_marker(&mut rendered.entry.block[0]);
        blocks::resolve_marker(&mut rendered.entry.block[0])?;
        rendered.action.insert(target, action);
        Ok(rendered)
    }

    /// Render the loaded calls under the stable fold for their original activity boundary.
    pub(crate) fn retained_tool_group(
        width: &WidthProfile,
        exchange_id: &str,
        boundary: i64,
        rows: impl IntoIterator<Item = Self>,
    ) -> Result<Self> {
        let id = format!("history-tools:{boundary}");
        let row_width = forge_buffer::width::LayoutWidth::from(width);
        let mut heading = activity_literal(row_width, BlockId(id.clone()), "▸ Tools")?;
        heading.metadata.transcript_exchange = Some(exchange_id.to_owned());
        let mut group = Self::retained_block(heading, width, false)?;
        group.retain_rows(rows);
        group.finish_activity(&id, NodeKind::ToolGroup)?;
        refresh_retained_tool_labels(&mut group.entry.block, width, |id| group.tool.get(&id))?;
        group.tool.clear();
        Ok(group)
    }

    /// Apply the timeline's section structure to already materialized history rows.
    pub(crate) fn finish_activity(&mut self, id: &str, kind: NodeKind) -> Result<()> {
        Ok(crate::rows::finish_retained_activity(&mut self.entry.block, id, kind)?)
    }

    /// Join indexed rows into the entry for their exchange.
    pub(crate) fn retain_rows(&mut self, rows: impl IntoIterator<Item = Self>) {
        for mut row in rows {
            self.entry.block.append(&mut row.entry.block);
            self.prompt.append(&mut row.prompt);
            self.action.extend(row.action);
            self.tool.extend(row.tool);
            self.text_body.extend(row.text_body);
            self.syntax.extend(row.syntax);
            self.suggestion.extend(row.suggestion);
        }
    }

    /// Register an indexed tool with the ordinary fold and output action.
    pub(crate) fn retained_tool(
        width: &WidthProfile,
        exchange_id: &str,
        call_id: DisplayId,
        call: &forge_exchange::turn::ToolCall,
        outcome: Option<String>,
    ) -> Result<Self> {
        let id = format!("{call_id}:tool");
        let instant = forge_exchange::turn::ToolInstant::wall(0);
        let row_width = forge_buffer::width::LayoutWidth::from(width);
        let mut heading = blocks::tool_header(
            row_width,
            BlockId(id.clone()),
            TargetId(id.clone()),
            blocks::ToolHeading::of(call, instant, false),
        )?;
        heading.metadata.target.clear();
        let mut node = NodeState::new(FoldId(id), NodeKind::Tool, NodeDisplay::Heading);
        node.lifecycle = crate::inline::lifecycle(call);
        heading.metadata.node = Some(node);
        heading.metadata.transcript_exchange = Some(exchange_id.to_owned());
        let mut entry = Self::retained_block(heading, width, false)?;
        if let Some(outcome) = outcome.as_deref().or_else(|| {
            (call.state() == forge_exchange::turn::ToolState::Denied).then_some("Permission denied")
        }) {
            let outcome =
                blocks::literal(row_width, BlockId(format!("{call_id}:outcome")), outcome, 3)?;
            entry.retain_rows([Self::retained_block(outcome, width, false)?]);
        }
        let mut heading_source = ToolOutputView::new(call_id, "");
        heading_source.heading(call, instant);
        entry.tool.insert(call_id, heading_source);
        Ok(entry)
    }

    /// Finish a history block with the same layout preparation used by the live timeline.
    pub(crate) fn retained_block(
        mut block: BufferBlock,
        width: &WidthProfile,
        prompt: bool,
    ) -> Result<Self> {
        finalize(&mut block, width)?;
        let prompt = prompt.then(|| block.id.clone()).into_iter().collect();
        Ok(Self {
            order: None,
            agent_summary_version: None,
            fork: None,
            fork_source: None,
            workspace_error: None,
            entry: TranscriptEntry {
                id: block.id.0.clone(),
                block: vec![block],
            },
            prompt,
            action: HashMap::new(),
            tool: HashMap::new(),
            text_body: HashMap::new(),
            tool_groups: HashMap::new(),
            exchange_headings: HashMap::new(),
            message_tail: HashMap::new(),
            response_tail: None,
            activity_tail: None,
            syntax: HashMap::new(),
            suggestion: HashMap::new(),
        })
    }

    pub fn require_workspace_preview(&self) -> Result<()> {
        if let Some(error) = &self.workspace_error {
            crate::error::bail!(
                "Checkpoint preview failed, retaining the previous document: {error}"
            );
        }
        Ok(())
    }
}

/// Retain the exchange address used to resolve a question set from saved history.
pub(crate) fn retained_saved_question_action(
    entry: &mut RenderedEntry,
    exchange_id: i64,
    question_set_id: &str,
) {
    retained_row_action(
        entry,
        TranscriptAction::SavedQuestion {
            exchange_id,
            question_set_id: question_set_id.to_owned(),
        },
    );
}

/// Bind a historical block's complete text range to its saved action target.
pub(crate) fn retained_row_action(entry: &mut RenderedEntry, action: TranscriptAction) {
    let target = TargetId(entry.entry.block[0].id.0.clone());
    retained_row_action_at(entry, target, action);
}

/// Bind all rows in the historical block to the supplied action address.
pub(crate) fn retained_row_action_at(
    entry: &mut RenderedEntry,
    target: TargetId,
    action: TranscriptAction,
) {
    let block = &mut entry.entry.block[0];
    block.metadata.target.push(TargetRange {
        id: target.clone(),
        range: crate::rows::changes::whole_block(block),
    });
    entry.action.insert(target, action);
}
