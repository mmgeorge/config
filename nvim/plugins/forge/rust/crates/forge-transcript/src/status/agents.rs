use std::iter::Peekable;
use std::slice::Iter;

use forge_buffer::block::{BufferBlock, LiveClock, TextPosition};
use forge_buffer::identity::BlockId;
use forge_buffer::text::BufferText;
use forge_buffer::width::WidthProfile;
use forge_exchange::{ExchangeClock, ToolTiming};
use serde::Serialize;

use crate::duration::elapsed_label;
use crate::error::Result;

use super::reasoning::ReasoningPreview;
use super::rows::{decorate_status_hint, status_spinner};

/// One unfinished child exchange as the status area renders it.
#[derive(Clone, Debug, Eq, PartialEq, Serialize)]
pub struct StatusAgent {
    /// Child exchange identity, unique across the session's delegation tree.
    pub exchange_id: String,
    /// Nesting below the root session: zero for a root's direct child.
    pub depth: usize,
    /// Stable identity of the delegating agent, absent for children of the root session.
    pub parent_id: Option<String>,
    /// Child task name.
    pub label: String,
    /// Child profile reported by the provider.
    pub profile: Option<String>,
    /// Profile lookup still in progress.
    #[serde(skip)]
    pub profile_pending: bool,
    /// Child model and reasoning effort when known.
    pub model_label: Option<String>,
    /// Whether the child exchange is still waiting to start.
    pub starting: bool,
    /// The child exchange's active execution clock.
    pub clock: ExchangeClock,
    /// The child exchange's tool interval accounting.
    pub tool_timing: ToolTiming,
    /// Successfully completed tool calls in the child exchange.
    pub tool_completed: usize,
    /// Every tool call in the child exchange, including running and failed calls.
    pub tool_total: usize,
    /// Newest readable reasoning summary of the child's running turn, when shown.
    pub reasoning_summary: Option<String>,
}

impl StatusAgent {
    /// Get the child's active execution time at `now_ms`.
    pub fn elapsed_ms(&self, now_ms: i64) -> u64 {
        if self.starting {
            0
        } else {
            self.clock.elapsed(now_ms)
        }
    }

    /// Get the union of the child's tool execution intervals at `now_ms`.
    pub fn tool_ms(&self, now_ms: i64) -> Option<u64> {
        self.tool_timing.elapsed(self.elapsed_ms(now_ms))
    }
}

struct AgentGroup<'a> {
    members: Vec<&'a StatusAgent>,
    children: Vec<AgentGroup<'a>>,
}

impl AgentGroup<'_> {
    fn append_rows(
        &self,
        cells: &mut [AgentCell<'_>],
        block: &mut BufferBlock,
        rows: &mut Vec<String>,
        prefix: String,
        width: &WidthProfile,
    ) -> Result<()> {
        let title = self.heading();
        if let [cell] = cells {
            let index = block.text.row_count() + rows.len();
            let row = cell.standalone_row(block, index, prefix, &title, width)?;
            rows.push(row);
            return Ok(());
        }
        let indent = width.cells(&prefix, 0)?;
        let row_prefix = if title.is_empty() {
            prefix
        } else {
            rows.push(format!("{prefix}{title}"));
            " ".repeat(indent)
        };
        let columns = AgentColumns::measure(cells, indent, width)?;
        columns.append_rows(block, rows, cells, &row_prefix, width)
    }

    fn matches(&self, agent: &StatusAgent) -> bool {
        let first = self.members[0];
        first.depth == agent.depth
            && first.parent_id == agent.parent_id
            && first.profile == agent.profile
            && first.model_label == agent.model_label
    }

    fn heading(&self) -> String {
        let agent = self.members[0];
        let profile = agent
            .profile
            .as_deref()
            .filter(|name| self.members.len() > 1 || *name != agent.label);
        match (profile, agent.model_label.as_deref()) {
            (Some(profile), Some(model)) => format!("{profile} · {model}"),
            (profile, model) => profile.or(model).unwrap_or_default().to_owned(),
        }
    }
}

struct AgentCell<'a> {
    name: &'a str,
    elapsed: String,
    live_clock: Option<(i64, u64)>,
    tools: String,
    thought: Option<ReasoningPreview>,
}

impl<'a> AgentCell<'a> {
    fn new(
        agent: &'a StatusAgent,
        id: &BlockId,
        now_ms: i64,
        width: &WidthProfile,
        live_clocks: bool,
    ) -> Result<Self> {
        let live_clock = if live_clocks && !agent.starting {
            match agent.clock {
                ExchangeClock::Running {
                    elapsed_ms,
                    started_at_ms,
                } => Some((started_at_ms, elapsed_ms)),
                ExchangeClock::Paused { .. } => None,
            }
        } else {
            None
        };
        let elapsed = if agent.starting {
            "starting".to_owned()
        } else if live_clock.is_some() {
            String::new()
        } else {
            elapsed_label(agent.elapsed_ms(now_ms) / 1000)
        };
        let tools = format!("{}/{}", agent.tool_completed, agent.tool_total);
        let thought = agent
            .reasoning_summary
            .as_deref()
            .map(|summary| {
                ReasoningPreview::new(
                    BlockId(format!("{}:agent:{}:thought", id.0, agent.exchange_id)),
                    summary,
                    width,
                )
            })
            .transpose()?
            .flatten();
        Ok(Self {
            name: &agent.label,
            elapsed,
            live_clock,
            tools,
            thought,
        })
    }

    fn standalone_row(
        &mut self,
        block: &mut BufferBlock,
        index: usize,
        mut row: String,
        title: &str,
        width: &WidthProfile,
    ) -> Result<String> {
        self.append_identity(block, index, &mut row, title);
        let reserved = self.append_metrics(block, index, &mut row, None);
        let available = width
            .columns
            .saturating_sub(width.cells(&row, 0)? + reserved + 3);
        self.append_preview(block, index, &mut row, available, width)?;
        Ok(row)
    }

    fn append_identity(
        &self,
        block: &mut BufferBlock,
        index: usize,
        row: &mut String,
        title: &str,
    ) {
        block
            .metadata
            .decoration
            .push(status_spinner(index, row.len(), "◐"));
        row.push_str("◐ ");
        row.push_str(self.name);
        if !title.is_empty() {
            row.push_str(" · ");
            row.push_str(title);
        }
    }

    fn append_metrics(
        &self,
        block: &mut BufferBlock,
        index: usize,
        row: &mut String,
        columns: Option<&AgentColumns>,
    ) -> usize {
        let prefix = if columns.is_some() { " " } else { " · " };
        let reserved = if let Some((started_at_ms, base_elapsed_ms)) = self.live_clock {
            block.metadata.clocks.push(LiveClock {
                row: index,
                column: row.len(),
                started_at_ms: Some(started_at_ms),
                base_elapsed_ms,
                countdown_to_ms: None,
                prefix: prefix.into(),
                suffix: String::new(),
                width: columns.map(|columns| columns.elapsed as u8),
                capture: "ForgeStatusHint".into(),
            });
            columns.map_or(7, |columns| columns.elapsed + 1)
        } else {
            let elapsed = columns.map_or(0, |columns| columns.elapsed);
            row.push_str(&format!("{prefix}{:>elapsed$}", self.elapsed));
            0
        };
        let tools = columns.map_or(0, |columns| columns.tools);
        row.push_str(&format!(" · {:>tools$}", self.tools));
        reserved
    }

    fn append_preview(
        &mut self,
        block: &mut BufferBlock,
        index: usize,
        row: &mut String,
        available: usize,
        width: &WidthProfile,
    ) -> Result<()> {
        if available > 0
            && let Some(thought) = self.thought.take()
        {
            row.push_str(" · ");
            row.push_str(&thought.append_inline(
                block,
                TextPosition { row: index, column: row.len() },
                available,
                width,
            )?);
        }
        Ok(())
    }
}

#[derive(Default)]
struct AgentColumns {
    name: usize,
    elapsed: usize,
    tools: usize,
    preview: [usize; 2],
    right_start: Option<usize>,
}

impl AgentColumns {
    fn append_rows(
        &self,
        block: &mut BufferBlock,
        rows: &mut Vec<String>,
        cells: &mut [AgentCell<'_>],
        prefix: &str,
        width: &WidthProfile,
    ) -> Result<()> {
        let columns = if self.right_start.is_some() { 2 } else { 1 };
        let first_row = block.text.row_count();
        for pair in cells.chunks_mut(columns) {
            let index = first_row + rows.len();
            let mut row = prefix.to_owned();
            let mut reserved = 0;
            for (side, cell) in pair.iter_mut().enumerate() {
                if side == 1 {
                    let start = self.right_start.expect("paired agents have two columns");
                    row.push_str(
                        &" ".repeat(start.saturating_sub(width.cells(&row, 0)? + reserved)),
                    );
                }
                cell.append_identity(block, index, &mut row, "");
                row.push_str(&" ".repeat(self.name - width.cells(cell.name, 0)?));
                reserved = cell.append_metrics(block, index, &mut row, Some(self));
                cell.append_preview(block, index, &mut row, self.preview[side], width)?;
            }
            rows.push(row);
        }
        Ok(())
    }

    fn measure(cells: &[AgentCell<'_>], indent: usize, width: &WidthProfile) -> Result<Self> {
        let mut columns = Self::default();
        let mut left_preview = 0;
        for (index, cell) in cells.iter().enumerate() {
            columns.name = columns.name.max(width.cells(cell.name, 0)?);
            columns.elapsed = columns.elapsed.max(if cell.live_clock.is_some() {
                4
            } else {
                width.cells(&cell.elapsed, 0)?
            });
            columns.tools = columns.tools.max(width.cells(&cell.tools, 0)?);
            if index % 2 == 0
                && let Some(thought) = &cell.thought
            {
                left_preview = left_preview.max(width.cells(thought.text(), 0)?);
            }
        }
        let fixed = width.cells("◐   · ", 0)? + columns.name + columns.elapsed + columns.tools;
        let available = width.columns.saturating_sub(indent);
        if available < fixed * 2 + 4 {
            columns.preview[0] = available.saturating_sub(fixed + 3);
            return Ok(columns);
        }
        let spare = available - fixed * 2 - 4;
        let left = if left_preview == 0 {
            0
        } else {
            (left_preview + 3).min(spare / 2)
        };
        columns.preview = [left.saturating_sub(3), (spare - left).saturating_sub(3)];
        columns.right_start = Some(indent + fixed + left + 4);
        Ok(columns)
    }
}

/// Group siblings by profile, model and effort, preserving the order of their subtrees.
pub(super) fn append_agents(
    block: &mut BufferBlock,
    agents: &[StatusAgent],
    heading: bool,
    now_ms: i64,
    width: &WidthProfile,
    live_clocks: bool,
) -> Result<()> {
    let groups = agent_groups(&mut agents.iter().peekable(), 0);
    let heading = heading && (agents.len() > 1 || groups.is_empty());
    if !heading && groups.is_empty() {
        return Ok(());
    }
    let mut rows = Vec::new();
    let start = block.text.row_count();
    if heading {
        rows.push(format!("└ {}", agents_heading(agents)));
    }
    append_agent_groups(
        &groups,
        block,
        &mut rows,
        heading,
        width,
        now_ms,
        live_clocks,
    )?;
    let mut text = block.text.wire_rows();
    text.extend(rows.iter().map(String::as_str));
    block.text = BufferText::from_rows(text)?;
    decorate_status_hint(block, start);
    Ok(())
}

/// Count running children for the agents branch heading.
pub(super) fn agents_heading(agents: &[StatusAgent]) -> String {
    format!("Agents · {} running", agents.len())
}

fn agent_groups<'a>(
    agents: &mut Peekable<Iter<'a, StatusAgent>>,
    depth: usize,
) -> Vec<AgentGroup<'a>> {
    let mut groups = Vec::<AgentGroup<'a>>::new();
    while let Some(agent) = agents.next_if(|agent| agent.depth >= depth) {
        let children = if agent.profile_pending
            || agents.peek().is_some_and(|next| next.depth > agent.depth)
        {
            agent_groups(agents, agent.depth + 1)
        } else {
            Vec::new()
        };
        if agent.profile_pending {
            groups.extend(children);
        } else if let Some(group) = groups.iter_mut().find(|group| group.matches(agent)) {
            group.members.push(agent);
            group.children.extend(children);
        } else {
            groups.push(AgentGroup {
                members: vec![agent],
                children,
            });
        }
    }
    groups
}

fn append_agent_groups(
    groups: &[AgentGroup<'_>],
    block: &mut BufferBlock,
    rows: &mut Vec<String>,
    heading: bool,
    width: &WidthProfile,
    now_ms: i64,
    live_clocks: bool,
) -> Result<()> {
    for (index, group) in groups.iter().enumerate() {
        let branch = if index + 1 == groups.len() {
            "└"
        } else {
            "├"
        };
        let indent = "  ".repeat(group.members[0].depth + usize::from(heading));
        let prefix = format!("{indent}{branch} ");
        let mut cells = group
            .members
            .iter()
            .map(|agent| AgentCell::new(agent, &block.id, now_ms, width, live_clocks))
            .collect::<Result<Vec<_>>>()?;
        group.append_rows(&mut cells, block, rows, prefix, width)?;
        append_agent_groups(
            &group.children,
            block,
            rows,
            heading,
            width,
            now_ms,
            live_clocks,
        )?;
    }
    Ok(())
}

