use std::collections::HashMap;

use forge_buffer::block::BufferBlock;
use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::width::{LayoutWidth, WidthProfile};
use forge_exchange::Exchange;
use forge_exchange::timeline::{SessionEventKind, SessionEventRecord};

use crate::action::TranscriptAction;
use crate::blocks;
use crate::error::Result;
use crate::event::session_event_text;
use crate::heading::{self, HeadingDisplay};
use crate::identity::{DisplayId, EntryDisplayIds};
use crate::rows::changes::ChangeTree;
use crate::rows::entry::{EntryDocument, MarkdownResources};
use crate::rows::live_heading::HeadingActivity;
use crate::rows::notice_block;
use crate::tool_output::{INITIAL_INLINE_BYTES, ToolOutputView};

mod activity;
mod agent_summary;
mod checks;
mod compaction;
mod entry;
mod exchange;
mod file_changes;
pub mod implementation_report;
mod message;
mod plan;
mod rendered_entry;
mod review;
pub(crate) mod tool;
pub mod workspace;

pub use crate::rows::activity::{
    ActivityPart, ContentGroupKind, INITIAL_COMMENTARY, commentary_sections,
};
pub use crate::rows::{activity_literal, mark_progress};
pub use agent_summary::refresh_agent_summary_blocks;
pub use entry::{EntrySource, RenderOptions, render, render_with_options};
pub use file_changes::{FileChangeTail, file_change_blocks, settle_file_change_group};
pub use heading::heading_width;
pub use message::{
    MarkdownRole, RenderedMessage, markdown_actions, message_block, message_suffix_block,
    replace_message_block, response_tail_block,
};
pub use rendered_entry::{ActivityTail, RenderedEntry, ResponseTail};
pub(crate) use rendered_entry::{
    retained_row_action, retained_row_action_at, retained_saved_question_action,
};
pub(crate) use exchange::{FirstToolGroup, first_tool_group};
pub use crate::tool_group::ToolGroupSummary;
pub(crate) use tool::tool_append_blocks;

/// Heading facts retained by the currently displayed entry.
pub struct ActivityHeadings {
    pub fork: Option<forge_history::fork_lineage::ForkNotice>,
    pub exchange: HashMap<String, ExchangeHeading>,
    pub tool_group: HashMap<String, ToolGroupSummary>,
}

/// Retain the heading facts and append position for one rendered exchange.
pub struct ExchangeHeading {
    /// Visible assistant item that subsequent pending prompts follow.
    pub output: Option<String>,
    /// Next top-level sibling in the entry.
    pub next_order: usize,
    activity: HeadingActivity,
    clock_sensitive_fold: bool,
    pub current_file_change: Option<FileChangeTail>,
}

impl ExchangeHeading {
    /// Refresh this heading using its exchange clock and cached facts.
    pub fn refresh(
        &self,
        exchange: &Exchange,
        previous: &BufferBlock,
        width: &WidthProfile,
        now_ms: i64,
        heading_display: HeadingDisplay,
    ) -> Result<BufferBlock> {
        self.activity
            .refresh(exchange, previous, width, now_ms, heading_display)
    }

    /// Include the first live tool under a retained commentary fold.
    pub fn attach_live_tool(&mut self) {
        self.clock_sensitive_fold = true;
    }

    /// Check whether a retained commentary fold depends on the current activity.
    pub fn has_clock_sensitive_fold(&self) -> bool {
        self.clock_sensitive_fold
    }

    /// Clear the current fold's live clock state.
    pub fn settle_current_activity(&mut self) {
        self.clock_sensitive_fold = false;
    }

    /// Change the activity label while retaining the presentation's heading facts.
    pub fn refresh_activity(
        &mut self,
        exchange: &Exchange,
        previous: &BufferBlock,
        width: &WidthProfile,
        now_ms: i64,
        heading_display: HeadingDisplay,
    ) -> Result<BufferBlock> {
        self.activity = HeadingActivity::for_exchange(exchange);
        self.refresh(exchange, previous, width, now_ms, heading_display)
    }

    /// Refresh a paused heading when the clock state of its descendants permits it.
    pub fn refresh_after_pause(
        &mut self,
        exchange: &Exchange,
        previous: &BufferBlock,
        width: &WidthProfile,
        now_ms: i64,
        heading_display: HeadingDisplay,
    ) -> Result<Option<BufferBlock>> {
        if self.clock_sensitive_fold || exchange.tool_counter.running != 0 {
            return Ok(None);
        }
        self.refresh_activity(exchange, previous, width, now_ms, heading_display)
            .map(Some)
    }

    fn for_exchange(exchange: &Exchange) -> Self {
        Self {
            output: None,
            next_order: 0,
            activity: HeadingActivity::for_exchange(exchange),
            clock_sensitive_fold: false,
            current_file_change: None,
        }
    }
}

struct EntryRenderer<'profile> {
    workspace_error: Option<String>,
    check_source_root: Option<std::path::PathBuf>,
    display: EntryDisplayIds<'profile>,
    now_ms: i64,
    blocks: EntryDocument<'profile>,
    prompt: Vec<BlockId>,
    action: HashMap<TargetId, TranscriptAction>,
    tool: HashMap<DisplayId, ToolOutputView>,
    tool_groups: HashMap<String, ToolGroupSummary>,
    exchange_headings: HashMap<String, ExchangeHeading>,
    response_tail: Option<String>,
    activity_tail: Option<String>,
    leading_separator: bool,
    heading_display: HeadingDisplay,
    expansion: &'profile HashMap<String, bool>,
    tool_limit: &'profile HashMap<String, usize>,
}

impl<'profile> EntryRenderer<'profile> {
    fn new(
        display: EntryDisplayIds<'profile>,
        width: LayoutWidth<'profile>,
        now_ms: i64,
        options: RenderOptions<'profile>,
        expansion: &'profile HashMap<String, bool>,
        tool_limit: &'profile HashMap<String, usize>,
    ) -> Self {
        Self {
            workspace_error: None,
            check_source_root: None,
            display,
            now_ms,
            blocks: EntryDocument::new(width, options.excerpts),
            prompt: Vec::new(),
            action: HashMap::new(),
            tool: HashMap::new(),
            tool_groups: HashMap::new(),
            exchange_headings: HashMap::new(),
            response_tail: None,
            activity_tail: None,
            leading_separator: options.leading_separator,
            heading_display: options.heading_display,
            expansion,
            tool_limit,
        }
    }

    fn question(
        &mut self,
        id: &str,
        question: &forge_plan::PlanQuestionSet,
        answer: Option<&str>,
    ) -> Result<()> {
        let header = question
            .questions
            .iter()
            .map(|question| question.header.as_str())
            .collect::<Vec<_>>()
            .join(", ");
        self.literal(
            id,
            &format!("▸ Question presented: {header}"),
            Some(TranscriptAction::Question {
                question_set_id: question.id.clone(),
            }),
        )?;
        let section = self.blocks.begin_section(2);
        for (index, question) in question.questions.iter().enumerate() {
            self.blocks.markdown(
                &format!("{id}:question:{index}"),
                &question.question,
                MarkdownRole::Detail,
            )?;
            for (option, value) in question.options.iter().enumerate() {
                self.literal(
                    &format!("{id}:question:{index}:option:{option}"),
                    &format!("{}: {}", value.label, value.description),
                    None,
                )?;
            }
        }
        if let Some(answer) = answer {
            self.blocks.markdown(&format!("{id}:answer"), answer, MarkdownRole::Detail)?;
        }
        self.blocks.finish_section(section, id, true);
        Ok(())
    }

    fn session_event(&mut self, event: &SessionEventRecord) -> Result<()> {
        if let SessionEventKind::TaskStarted { start, prompt } = &event.detail {
            return self.task_notice(&format!("{}:start", event.id), &start.heading(), prompt);
        }
        if let SessionEventKind::Compaction { compaction } = &event.detail {
            return compaction::render(self, &event.id, compaction, false);
        }
        let text = session_event_text(&event.detail);
        let (heading, body) = text.split_once('\n').unwrap_or((&text, ""));
        self.event_row(&event.id, heading, body, None)
    }

    fn event_row(
        &mut self,
        identity: &str,
        heading: &str,
        body: &str,
        action: Option<TranscriptAction>,
    ) -> Result<()> {
        let (mut block, heading_rows) = notice_block(
            self.blocks.content_width(),
            BlockId(identity.into()),
            heading,
            body,
        )?;
        self.literal_action(&mut block, action);
        self.blocks.push_notice(block, heading_rows);
        Ok(())
    }

    /// Render a task start or continuation as one notice whose Harness-authored input stays folded.
    ///
    /// The provider receives the input, but the user reads only the notice heading; a multi-line
    /// literal starts as a closed fold, so the complete instruction remains inspectable without
    /// filling the transcript.
    fn task_notice(&mut self, identity: &str, heading: &str, input: &str) -> Result<()> {
        self.event_row(identity, heading, input, None)?;
        self.prompt.push(BlockId(identity.to_owned()));
        Ok(())
    }

    fn diff(
        &mut self,
        id: &str,
        label: &str,
        text: &str,
        suffix: &str,
        file_label: Option<(&str, &str)>,
        declaration: Option<(&forge_exchange::DeclarationRevision, bool)>,
    ) -> Result<()> {
        if text.is_empty() {
            return Ok(());
        }
        let tree = ChangeTree::render(
            forge_buffer::width::LayoutWidth::from(self.blocks.content_width()),
            id,
            label,
            suffix,
            text,
            file_label,
            declaration,
        )?;
        self.push_change_tree(tree);
        Ok(())
    }

    fn push_change_tree(&mut self, tree: ChangeTree) {
        self.action.extend(tree.action);
        for block in tree.block {
            self.blocks.push(block);
        }
    }

    fn markdown_reply(
        &mut self, id: &str, text: &str, role: MarkdownRole, prompt: Option<&str>,
    ) -> Result<()> {
        let block = self.blocks.markdown_block(id, text, role, prompt)?;
        self.blocks.push(block);
        Ok(())
    }

    fn take_markdown(&mut self) -> MarkdownResources {
        let mut markdown = self.blocks.take_markdown();
        self.action.extend(markdown_actions(
            std::mem::take(&mut markdown.links),
            std::mem::take(&mut markdown.suggestions),
        ));
        markdown
    }

    /// Render positive native user content with the same sender treatment as submitted prompts.
    fn native_user_message(&mut self, id: &str, text: &str) -> Result<()> {
        let block = blocks::prompt(BlockId(id.into()), text)?;
        self.prompt.push(block.id.clone());
        self.blocks.push(block);
        Ok(())
    }

    fn literal(&mut self, id: &str, text: &str, action: Option<TranscriptAction>) -> Result<()> {
        let mut block = activity_literal(self.blocks.content_width(), BlockId(id.into()), text)?;
        self.literal_action(&mut block, action);
        self.blocks.push(block);
        Ok(())
    }

    /// Bind an action to the complete literal, including its wrapped rows.
    fn literal_action(&mut self, block: &mut BufferBlock, action: Option<TranscriptAction>) {
        if let Some(action) = action {
            let target = crate::rows::whole_target(block);
            self.action.insert(target, action);
        }
    }

    fn push_tool_output(
        &mut self,
        call_id: DisplayId,
        output: &ToolOutputView,
        expanded: bool,
    ) -> Result<bool> {
        if !expanded {
            for suffix in ["preview", "hidden"] {
                let id = BlockId(format!("{call_id}:{suffix}"));
                self.blocks.push(crate::inline::placeholder(id));
            }
            return Ok(false);
        }
        let limit = self
            .tool_limit
            .get(&format!("{call_id}:tool"))
            .copied()
            .unwrap_or(INITIAL_INLINE_BYTES);
        let width = self.blocks.content_width();
        let chunks = output.inline_prefix_chunks(limit)?;
        for chunk in 0..chunks {
            let block = blocks::tool_body(width, &call_id, output, true, chunk)?;
            self.push_tool_block(block, call_id);
        }
        let hidden = blocks::tool_hidden(width, &call_id, output, true)?;
        self.push_tool_block(hidden, call_id);
        Ok(chunks < output.inline_chunks()?)
    }

    fn push_tool_block(&mut self, block: BufferBlock, call_id: DisplayId) {
        self.action.extend(
            block
                .metadata
                .target
                .iter()
                .map(|target| (target.id.clone(), TranscriptAction::Tool { call_id })),
        );
        self.blocks.push(block);
    }
}

/// Format throughput from the same normally completed turns that supplied the active time.
pub fn exchange_speed(interaction: &Exchange) -> Option<String> {
    let (output, duration) = interaction.model_throughput_measurement();
    heading::response_speed(output, duration)
}

#[cfg(test)]
use crate::rows::live_heading::live_measurements;
#[cfg(test)]
use heading::settled_exchange_heading;

#[cfg(test)]
fn exchange_activity_heading(
    interaction: &Exchange,
    now_ms: i64,
    width: &WidthProfile,
    heading_display: HeadingDisplay,
) -> Result<BufferBlock> {
    Ok(HeadingActivity::for_exchange(interaction).render(
        interaction,
        &interaction.id,
        now_ms,
        width.into(),
        heading_display,
    )?)
}

#[cfg(test)]
pub mod tests {
    use super::{HeadingDisplay, live_measurements, settled_exchange_heading};
    use forge_exchange::ExchangeState;
    use forge_buffer::{identity::BlockId, width::WidthProfile};
    use std::collections::HashMap;

    /// Check all combinations against the same measured exchange before and after settlement.
    #[test]
    fn live_and_settled_metrics_match_for_each_display_setting() -> crate::error::Result<()> {
        use forge_exchange::agent::AgentState;
        use crate::agent::summary::ChildSummary;
        use forge_exchange::agent::AgentTotals;
        use forge_exchange::metrics::context::TurnTokenCounts;
        use forge_provider_api::agent::AgentOutcome;

        let mut parent = forge_exchange::test_support::running_exchange("parent");
        let turn = forge_exchange::turn::test_support::address(&parent, "turn");
        parent.start_turn(turn.clone(), 0)?;
        parent.metrics.reported_output_tokens = Some(60);
        parent.metrics.context.apply(
            turn.turn_id.as_str(),
            TurnTokenCounts {
                before: Some(0),
                after: Some(58_700),
                compacted: None,
            },
        );
        let child_summary = ChildSummary {
            key: "child-0".into(),
            native_id: None,
            profile_pending: false,
            name: "research".into(),
            line_counts: None,
            profile: None,
            model: None,
            state: AgentState::Finished(AgentOutcome::Completed),
            started: 50,
            finished: Some(5_000),
            totals: AgentTotals {
                agent_completed_count: Some(1),
                agent_elapsed_ms: Some(4_950),
                agent_token_output_count: Some(60),
                ..Default::default()
            },
            has_plan_edits: false,
        };
        let width = WidthProfile::default();
        let exchange = &parent;
        let measurements = live_measurements(exchange, &exchange.tool_clock(), 2);
        for tokens in [false, true] {
            for growth in [false, true] {
                let display = HeadingDisplay::from_settings(Some(tokens), Some(growth));
                let live = super::exchange_activity_heading(exchange, 2, &width, display)?;
                let settled = settled_exchange_heading(
                    &width,
                    BlockId("saved:summary".into()),
                    ExchangeState::Complete,
                    &measurements,
                    display,
                )?;
                let live = live.text.wire_rows().join("");
                let settled = settled.text.wire_rows().join("");
                assert_eq!(live.contains("out 60"), tokens, "{live}");
                assert_eq!(live.contains(" │ 0 → 58.7k"), growth, "{live}");
                assert_eq!(
                    live.split(" │ ").skip(1).collect::<Vec<_>>(),
                    settled.split(" │ ").skip(1).collect::<Vec<_>>()
                );
                let rendered = super::render_with_options(
                    super::EntrySource::Exchange {
                        id: &parent.id,
                        exchange,
                        summaries: std::slice::from_ref(&child_summary),
                        order: None,
                    },
                    &WidthProfile::default(),
                    6_000,
                    super::RenderOptions {
                        excerpts: &Default::default(),
                        leading_separator: false,
                        heading_display: display,
                    },
                    &HashMap::new(),
                    &HashMap::new(),
                    &mut Default::default(),
                )?;
                let child = rendered
                    .entry
                    .block
                    .iter()
                    .find(|block| block.id.0.starts_with("parent:agents:"))
                    .expect("child result");
                let label = child.text.wire_rows().join("");
                assert_eq!(label.contains("out 60"), tokens, "{label}");
                assert!(!label.contains('→'), "{label}");
                assert!(child.metadata.target.iter().any(|target| matches!(
                    rendered.action.get(&target.id),
                    Some(super::TranscriptAction::AgentExchange { session_id, exchange_id })
                        if session_id == "child-0" && exchange_id == "parent"
                )));
            }
        }
        let display = HeadingDisplay::from_settings(Some(true), Some(true));
        let exchange = &mut parent;
        exchange.metrics.context.apply(
            turn.turn_id.as_str(),
            TurnTokenCounts {
                before: None,
                after: Some(58_700),
                compacted: None,
            },
        );
        let live = super::exchange_activity_heading(exchange, 2, &width, display)?;
        assert!(!live.text.wire_rows().join("").contains('→'));
        let mut missing = measurements;
        missing.context_after = None;
        let settled = settled_exchange_heading(
            &width,
            BlockId("saved:missing".into()),
            ExchangeState::Complete,
            &missing,
            display,
        )?;
        assert!(!settled.text.wire_rows().join("").contains('→'));
        Ok(())
    }

    #[test]
    fn refresh_agent_summary_blocks_preserves_fold_when_child_wraps() -> crate::error::Result<()> {
        let parent = forge_exchange::test_support::running_exchange("parent");
        let running = crate::agent::summary::ChildSummary {
            key: "child-0".into(),
            native_id: None,
            profile_pending: false,
            name: "Worker".into(),
            line_counts: None,
            profile: None,
            model: Some("model-a".into()),
            state: forge_exchange::agent::AgentState::Active(
                forge_provider_api::agent::AgentActiveState::Running,
            ),
            started: 10,
            finished: None,
            totals: Default::default(),
            has_plan_edits: false,
        };
        let width = WidthProfile {
            columns: 44,
            ..Default::default()
        };
        let display = HeadingDisplay::from_settings(Some(true), Some(true));
        let rendered = super::render_with_options(
            super::EntrySource::Exchange {
                id: &parent.id,
                exchange: &parent,
                summaries: std::slice::from_ref(&running),
                order: None,
            },
            &width,
            6_000,
            super::RenderOptions {
                excerpts: &Default::default(),
                leading_separator: false,
                heading_display: display,
            },
            &HashMap::new(),
            &HashMap::new(),
            &mut Default::default(),
        )?;
        let initial_heading = rendered
            .entry
            .block
            .iter()
            .find(|block| block.id.0 == "parent:agents")
            .expect("agents heading")
            .clone();
        let initial_child = rendered
            .entry
            .block
            .iter()
            .find(|block| block.id.0 == "parent:agents:child-0")
            .expect("agents child")
            .clone();
        let expected_marker = initial_heading
            .metadata
            .layout
            .as_ref()
            .and_then(|layout| layout.marker.as_ref())
            .expect("heading marker")
            .clone();
        assert_eq!(expected_marker.text, "▸");
        let expected_child_indent = initial_child.metadata.layout.as_ref().map(|l| l.indent);

        let mut document = forge_buffer::document::BufferDocument::new(
            forge_buffer::identity::DocumentId("test".into()),
            rendered.entry.block,
        )?;
        let completed = crate::agent::summary::ChildSummary {
            state: forge_exchange::agent::AgentState::Finished(
                forge_provider_api::agent::AgentOutcome::Completed,
            ),
            finished: Some(1_010),
            totals: forge_exchange::agent::AgentTotals {
                agent_tool_count: Some(5),
                agent_tool_success_count: Some(5),
                agent_elapsed_ms: Some(1_000),
                agent_file_changed_count: Some(2),
                ..Default::default()
            },
            ..running
        };
        let updates = super::refresh_agent_summary_blocks(
            "parent",
            &[completed],
            &document,
            &width,
            display,
        )?
        .expect("in-place summary refresh");
        for block in updates {
            document.replace_block(block)?;
        }
        let refreshed_heading = document
            .block(&initial_heading.id)
            .expect("refreshed heading");
        let refreshed_child = document.block(&initial_child.id).expect("refreshed child");
        assert!(refreshed_child.text.row_count() > initial_child.text.row_count());
        let end = &refreshed_heading.metadata.fold[0].end;
        assert_eq!(end.block, refreshed_child.id);
        assert_eq!(end.position.row, refreshed_child.text.row_count());
        assert_eq!(
            refreshed_heading
                .metadata
                .layout
                .as_ref()
                .and_then(|layout| layout.marker.as_ref()),
            Some(&expected_marker)
        );
        assert_eq!(
            refreshed_heading.metadata.layout.as_ref().map(|l| l.indent),
            initial_heading.metadata.layout.as_ref().map(|l| l.indent)
        );
        assert_eq!(
            refreshed_child.metadata.layout.as_ref().map(|l| l.indent),
            expected_child_indent
        );
        Ok(())
    }
}
