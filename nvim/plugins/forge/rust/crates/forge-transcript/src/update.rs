//! Apply a session revision to the visible transcript without retaining the session.
use std::collections::HashMap;

use forge_buffer::identity::{BlockId, TargetId};
use forge_buffer::width::WidthProfile;
use forge_exchange::Exchange;
use forge_exchange::timeline::TimelineEntry;
use forge_provider_api::ExchangeId;

use crate::Transcript;
use crate::entry_document::TranscriptChange;
use crate::entry::EntryState;
use crate::error::{Context, Result};
use crate::heading::HeadingDisplay;
use crate::history::LivePosition;
use crate::action::TranscriptAction;
use crate::render::{EntrySource, RenderOptions, RenderedEntry, render_with_options};
use crate::status::StatusChange;

mod message;
mod tool;

use message::{edit_fragments, update_message};
use tool::{append_tool_output, refresh_tool, replace_tool_output};

/// Borrow the committed entries and index together for one session revision.
pub struct TimelineView<'a> {
    pub session_id: &'a str,
    pub revision: u64,
    pub entries: &'a [TimelineEntry],
    pub positions: &'a HashMap<String, usize>,
    pub comparison: Option<EntrySource<'a>>,
    pub heading_display: HeadingDisplay,
    pub now_ms: i64,
}

impl TimelineView<'_> {
    /// Borrow the exchange whose ID owns the indexed entry.
    pub(crate) fn exchange(&self, id: &str) -> Option<&Exchange> {
        let (_, entry) = self.indexed_entry(id)?;
        entry.exchange().filter(|exchange| exchange.id == id)
    }

    fn changed_entry(&self, id: &str) -> Result<&TimelineEntry> {
        self.indexed_entry(id)
            .map(|(_, entry)| entry)
            .context("changed timeline entry is missing")
    }

    fn indexed_entry(&self, id: &str) -> Option<(usize, &TimelineEntry)> {
        let &index = self.positions.get(id)?;
        Some((index, self.entries.get(index)?))
    }
}

/// Describe the part of the session that changed in this revision.
#[derive(Debug)]
pub enum TimelineOperation {
    Insert {
        index: usize,
        entry: TranscriptEntryUpdate,
    },
    Replace {
        index: usize,
        entry: TranscriptEntryUpdate,
    },
    Remove {
        index: usize,
        id: String,
    },
    /// The item changed without changing the exchange's input or settlement state.
    ToolLifecycle {
        exchange_id: ExchangeId,
        call: forge_exchange::turn::ToolAddress,
    },
    /// Update the paused clock and collection state without changing content ownership.
    ClockPaused {
        exchange_id: ExchangeId,
    },
    /// Refresh a parent's wait heading after a committed occupancy change.
    AgentWait {
        exchange_id: ExchangeId,
    },
    ExchangeUsage {
        exchange_id: ExchangeId,
    },
    /// Refresh the parent summary and any changed Thought activity.
    AgentSummaries {
        activity_changed: bool,
        exchange_id: ExchangeId,
    },
    ToolOutput {
        exchange_id: ExchangeId,
        output: forge_exchange::ToolOutputAppend,
    },
    /// Replace a tool's output with the bytes in its exchange record.
    ToolOutputReplaced {
        exchange_id: ExchangeId,
        call: forge_exchange::turn::ToolAddress,
    },
    Message {
        exchange_id: ExchangeId,
        change: forge_exchange::MessageChange,
    },
}

impl TimelineOperation {
    /// Check whether the selected child may have been removed or replaced.
    pub fn changes_membership(&self) -> bool {
        match self {
            Self::Insert { .. } | Self::Remove { .. } => true,
            Self::Replace { entry, .. } => entry.change == EntryChange::Full,
            _ => false,
        }
    }

    fn changes_responses(&self, timeline: &TimelineView<'_>) -> bool {
        match self {
            Self::Remove { .. } => true,
            Self::Message { change, .. } => change.layout_changed,
            Self::Insert { entry, .. } | Self::Replace { entry, .. } => {
                entry.change == EntryChange::Full
                    && matches!(timeline.indexed_entry(entry.id.as_str()), Some((_, TimelineEntry::Exchange { .. })))
            }
            Self::ToolOutput { .. }
            | Self::ToolOutputReplaced { .. }
            | Self::ToolLifecycle { .. }
            | Self::ClockPaused { .. }
            | Self::AgentWait { .. }
            | Self::ExchangeUsage { .. }
            | Self::AgentSummaries { .. } => false,
        }
    }
}

/// Identify a transcript row group, including notices that have no exchange.
#[derive(Debug, Eq, PartialEq, Hash)]
pub struct TranscriptEntryId(String);

impl TranscriptEntryId {
    /// Borrow the document key for indexed block lookups.
    pub fn as_str(&self) -> &str {
        &self.0
    }
}

/// Describe the affected entry and any changes to pending input rows.
#[derive(Debug)]
pub struct TranscriptEntryUpdate {
    pub id: TranscriptEntryId,
    pub change: EntryChange,
}

/// Limit a replacement to the rows whose content or input state changed.
#[derive(Debug, Eq, PartialEq)]
pub enum EntryChange {
    Full,
    Content,
    Accepted { ids: Vec<String>, transcript_changed: bool },
    Consumed { ids: Vec<String>, transcript_changed: bool },
}

impl From<&TimelineEntry> for TranscriptEntryUpdate {
    fn from(entry: &TimelineEntry) -> Self {
        Self {
            id: TranscriptEntryId(entry.id()),
            change: EntryChange::Full,
        }
    }
}

#[derive(Default)]
struct TranscriptEdits<'timeline, 'operation> {
    changed: Vec<TranscriptChange>,
    rendered: Vec<StagedEntry>,
    removed: Vec<&'operation str>,
    starts: Vec<(String, BlockId, &'timeline str)>,
    retired_comparison: Option<String>,
    status: Option<StatusChange>,
}

struct StagedEntry {
    id: String,
    entry: EntryState,
    action: HashMap<TargetId, TranscriptAction>,
    tool: HashMap<crate::identity::DisplayId, crate::tool_output::ToolOutputView>,
    syntax: HashMap<TargetId, crate::source_excerpt::MarkdownSyntax>,
}

impl TranscriptEdits<'_, '_> {
    fn stage_entry(&mut self, index: usize, insert: bool, mut source: RenderedEntry) {
        let entry = EntryState::take(&mut source);
        self.rendered.push(StagedEntry {
            id: source.entry.id.clone(),
            entry,
            action: source.action,
            tool: source.tool,
            syntax: source.syntax,
        });
        self.changed.push(if insert {
            TranscriptChange::Insert {
                index,
                entry: source.entry,
            }
        } else {
            TranscriptChange::Replace {
                index,
                entry: source.entry,
            }
        });
    }
}

impl Transcript {
    /// Recalculate recent responses only when content or a saved page could change that set.
    pub fn needs_response_window(&self, timeline: &TimelineView<'_>, operations: &[TimelineOperation]) -> bool {
        (self.history.is_some() && operations.is_empty())
            || operations.iter().any(|operation| operation.changes_responses(timeline))
    }

    /// Render changed rows and commit the visible edits as a single revision.
    pub fn update<'operation>(
        &mut self,
        timeline: &TimelineView<'_>,
        base_revision: u64,
        operations: impl Iterator<Item = &'operation TimelineOperation>,
        unsettled: Option<&[String]>,
        status: Option<StatusChange>,
    ) -> Result<()> {
        let width = self.width().clone();
        let mut edits = TranscriptEdits::default();
        settle_departed_responses(self, unsettled, &mut edits.changed);
        for operation in operations {
            update_entry(self, timeline, operation, &width, &mut edits)?;
        }
        if let Some(status) = status {
            edits.status = Some(status);
            stage_status(self, timeline, &width, &mut edits)?;
        }
        apply_edits(self, timeline, base_revision, &width, edits)
    }

    /// Apply a child message or tool append without rebuilding its siblings.
    /// Reject changes that require rebuilding the selected scope.
    pub fn update_child(
        &mut self,
        timeline: &TimelineView<'_>,
        base_revision: u64,
        exchange: &Exchange,
        change: &forge_exchange::ExchangeChange,
    ) -> Result<()> {
        use forge_exchange::{ExchangeChange, ToolEdit};

        let width = self.width().clone();
        let mut edits = TranscriptEdits::default();
        match change {
            ExchangeChange::Tool(ToolEdit::Append(output)) => {
                append_tool_output(self, &exchange.id, output, &width, &mut edits.changed)?;
            }
            ExchangeChange::Message(message) => {
                if !update_message(self, exchange, message, &width, &mut edits)? {
                    let position = self.transcript.entry_position(&exchange.id)
                        .context("selected child exchange has no transcript entry")?;
                    let source = EntrySource::standalone(exchange);
                    let row = render_live_entry(self, timeline, &width, position > 0, source)?;
                    edits.stage_entry(position, false, row);
                }
            }
            _ => crate::error::bail!("child update requires a message or a tool output append"),
        }
        apply_edits(self, timeline, base_revision, &width, edits)
    }
}

fn update_entry<'timeline, 'operation>(
    open: &mut Transcript,
    timeline: &'timeline TimelineView<'_>,
    operation: &'operation TimelineOperation,
    width: &WidthProfile,
    edits: &mut TranscriptEdits<'timeline, 'operation>,
) -> Result<()> {
    let now_ms = timeline.now_ms;
    let heading_display = timeline.heading_display;
    let (index, source, insert) = match operation {
        TimelineOperation::Insert { index, entry } => {
            let source = timeline.changed_entry(entry.id.as_str())?;
            (*index, EntrySource::from(source), true)
        }
        TimelineOperation::Replace { index, entry } => {
            if matches!(
                entry.change,
                EntryChange::Accepted { transcript_changed: false, .. }
                    | EntryChange::Consumed { transcript_changed: false, .. }
            ) {
                return Ok(());
            }
            let source = timeline.changed_entry(entry.id.as_str())?;
            if entry.change != EntryChange::Full {
                replace_entry(open, source)?
            } else {
                (*index, EntrySource::from(source), false)
            }
        }
        TimelineOperation::Remove { index, id } => {
            edits.removed.push(id);
            edits.changed.push(TranscriptChange::Remove {
                index: *index,
                id: id.clone(),
            });
            return Ok(());
        }
        TimelineOperation::ToolLifecycle { exchange_id, call } => {
            let entry = timeline.changed_entry(exchange_id.as_str())?;
            if let Some(exchange) = entry.exchange()
                && refresh_tool(open, timeline, exchange, call, width, &mut edits.changed)?
            {
                return Ok(());
            }
            replace_entry(open, entry)?
        }
        TimelineOperation::ClockPaused { exchange_id } => {
            let id = exchange_id.as_str();
            let (index, entry) = timeline
                .indexed_entry(id)
                .context("paused exchange is missing")?;
            if let Some(exchange) = entry.exchange()
                && let Some((heading, previous)) = summary_heading(open, id)
                && let Some(block) =
                    heading.refresh_after_pause(exchange, previous, width, now_ms, heading_display)?
            {
                edits.changed.push(TranscriptChange::Block {
                    block: Box::new(block),
                });
                return Ok(());
            }
            (index, EntrySource::from(entry), false)
        }
        TimelineOperation::AgentWait { exchange_id } => {
            let id = exchange_id.as_str();
            let (index, entry) = timeline
                .indexed_entry(id)
                .context("waiting exchange is missing")?;
            if let Some(exchange) = entry.exchange()
                && let Some((heading, previous)) = summary_heading(open, id)
            {
                let block = heading.refresh_activity(
                    exchange,
                    previous,
                    width,
                    now_ms,
                    heading_display,
                )?;
                edits.changed.push(TranscriptChange::Block {
                    block: Box::new(block),
                });
                return Ok(());
            }
            (index, EntrySource::from(entry), false)
        }
        TimelineOperation::ExchangeUsage { exchange_id } => {
            let id = exchange_id.as_str();
            let entry = timeline.changed_entry(id)?;
            if let Some(exchange) = entry.exchange()
                && let Some((heading, previous)) = summary_heading(open, id)
            {
                let block = heading.refresh(
                    exchange,
                    previous,
                    width,
                    now_ms,
                    heading_display,
                )?;
                edits.changed.push(TranscriptChange::Block {
                    block: Box::new(block),
                });
                return Ok(());
            }
            replace_entry(open, entry)?
        }
        TimelineOperation::AgentSummaries {
            activity_changed,
            exchange_id,
        } => {
            let id = exchange_id.as_str();
            let entry = timeline.changed_entry(id)?;
            if !*activity_changed
                && let TimelineEntry::Exchange {
                    agent_summaries, ..
                } = entry
                && let Some(blocks) = crate::render::refresh_agent_summary_blocks(
                    id,
                    agent_summaries,
                    &open.transcript.document,
                    width,
                    heading_display,
                )?
            {
                edits.changed.extend(blocks.into_iter().map(|block| TranscriptChange::Block {
                    block: Box::new(block),
                }));
                return Ok(());
            }
            replace_entry(open, entry)?
        }
        TimelineOperation::ToolOutput { exchange_id, output } => {
            return append_tool_output(open, exchange_id.as_str(), output, width, &mut edits.changed);
        }
        TimelineOperation::ToolOutputReplaced { exchange_id, call } => {
            let id = exchange_id.as_str();
            let (_, tool, _) = timeline
                .changed_entry(id)?
                .exchange()
                .and_then(|exchange| exchange.tool_history_record(call))
                .context("replacement tool output is missing")?;
            return replace_tool_output(open, id, call, &tool.output, now_ms);
        }
        TimelineOperation::Message { exchange_id, change } => {
            let entry = timeline.changed_entry(exchange_id.as_str())?;
            let exchange = entry.exchange().context("message exchange is missing")?;
            if update_message(open, exchange, change, width, edits)? {
                return Ok(());
            }
            replace_entry(open, entry)?
        }
    };
    let leading_separator = index > 0
        || open.scoped_saved_history().is_some_and(|history| !history.entries.is_empty());
    let entry = render_live_entry(open, timeline, width, leading_separator, source)?;
    edits.stage_entry(index, insert, entry);
    Ok(())
}

pub(crate) fn render_live_entry(
    open: &mut Transcript,
    timeline: &TimelineView<'_>,
    width: &WidthProfile,
    leading_separator: bool,
    source: EntrySource<'_>,
) -> Result<RenderedEntry> {
    let mut entry = render_with_options(
        source,
        width,
        timeline.now_ms,
        RenderOptions {
            excerpts: &open.excerpts,
            leading_separator,
            heading_display: timeline.heading_display,
        },
        &open.sections.nodes.choice,
        &open.sections.nodes.tool_limit,
        &mut open.display,
    )?;
    if open.entry.contains_key(&entry.entry.id) {
        entry.require_workspace_preview()?;
    }
    open.diff.overlay(
        &open.transcript,
        open.width(),
        open.rendered_width(),
        &mut entry.entry.block,
        entry.action.keys(),
    )?;
    if !open.unsettled_exchange.contains(&entry.entry.id) {
        entry.settle_responses();
    }
    open.excerpts
        .retain_suggestions(std::mem::take(&mut entry.suggestion));
    Ok(entry)
}

/// Replace a rendered entry in its current document position.
fn replace_entry<'timeline>(
    open: &Transcript,
    entry: &'timeline TimelineEntry,
) -> Result<(usize, EntrySource<'timeline>, bool)> {
    let position = open
        .transcript
        .entry_position(entry.id_ref())
        .context("changed timeline entry has no transcript entry")?;
    Ok((position, EntrySource::from(entry), false))
}

fn summary_heading<'a>(
    open: &'a mut Transcript,
    id: &str,
) -> Option<(&'a mut crate::render::ExchangeHeading, &'a forge_buffer::block::BufferBlock)> {
    let heading = open.entry.get_mut(id)?.activity.exchange.get_mut(id)?;
    let previous = open
        .transcript
        .document
        .block(&BlockId(format!("{id}:summary")))?;
    Some((heading, previous))
}

fn settle_departed_responses(
    open: &mut Transcript,
    unsettled: Option<&[String]>,
    changed: &mut Vec<TranscriptChange>,
) {
    let Some(unsettled) = unsettled.filter(|&unsettled| open.unsettled_exchange != unsettled)
    else {
        return;
    };
    for id in open
        .unsettled_exchange
        .iter()
        .filter(|id| !unsettled.contains(id))
    {
        let Some(entry) = open.entry.get_mut(id) else {
            continue;
        };
        for response in entry.response.drain(..) {
            if let Some(previous) = open.transcript.document.block(&response) {
                let mut block = previous.clone();
                crate::message::settle(&mut block);
                changed.push(TranscriptChange::Block {
                    block: block.into(),
                });
            }
        }
    }
    open.unsettled_exchange = unsettled.to_vec();
}

fn stage_status(
    open: &mut Transcript,
    timeline: &TimelineView<'_>,
    width: &WidthProfile,
    edits: &mut TranscriptEdits<'_, '_>,
) -> Result<()> {
    let status_id = format!("{}:status", timeline.session_id);
    let present = open.entry.contains_key(&status_id);
    if let Some(source @ EntrySource::Comparison { id, .. }) = timeline.comparison {
        let entry = render_with_options(
            source,
            width,
            timeline.now_ms,
            RenderOptions {
                excerpts: &open.excerpts,
                leading_separator: open
                    .transcript
                    .entry_ids()
                    .any(|existing| existing != id),
                heading_display: timeline.heading_display,
            },
            &open.sections.nodes.choice,
            &open.sections.nodes.tool_limit,
            &mut open.display,
        )?;
        let index = open
            .transcript
            .entry_position(id)
            .unwrap_or_else(|| open.transcript.entry_ids().count());
        edits.stage_entry(index, !present, entry);
    } else if present {
        let index = open
            .transcript
            .entry_position(&status_id)
            .expect("present comparison position");
        edits.retired_comparison = Some(status_id.clone());
        edits.changed.push(TranscriptChange::Remove {
            index,
            id: status_id,
        });
    }
    Ok(())
}

fn apply_edits(
    open: &mut Transcript,
    timeline: &TimelineView<'_>,
    base_revision: u64,
    width: &WidthProfile,
    edits: TranscriptEdits<'_, '_>,
) -> Result<()> {
    let TranscriptEdits {
        changed,
        rendered,
        mut removed,
        starts,
        retired_comparison,
        status,
    } = edits;
    let indexed_root = open.history.is_some() && open.selected_child.is_none();
    let changed = if indexed_root {
        open.history
            .as_mut()
            .context("indexed root history is missing")?
            .merge(
                &open.transcript,
                changed,
                |id| open.entry.get(id).and_then(|entry| entry.order),
                |id| {
                    let (rank, entry) = timeline.indexed_entry(id)?;
                    Some(LivePosition {
                        rank,
                        order: entry.display_order(),
                        exchange: matches!(entry, TimelineEntry::Exchange { .. }),
                    })
                },
            )?
    } else {
        changed
    };
    open.transcript.apply_event(
        timeline.session_id,
        base_revision,
        timeline.revision,
        changed,
    )?;
    let mut retained_tool = HashMap::new();
    if let Some(history) = open.history.as_ref().filter(|_| indexed_root) {
        removed.retain(|id| !history.entries.contains_key(*id));
    }
    let retired = retired_comparison.as_deref().into_iter().chain(removed);
    for id in retired.clone() {
        open.sections.retire_entry(id);
    }
    for id in retired.chain(rendered.iter().map(|entry| entry.id.as_str())) {
        if let Some(previous) = open.entry.remove(id) {
            for target in previous.target {
                open.highlight_state.remove(&target);
                open.action.remove(&target);
            }
            for call in previous.tool {
                if let Some(tool) = open.sections.nodes.tool.remove(&call) {
                    retained_tool.insert(call, tool);
                }
            }
            for target in previous.syntax {
                open.highlight_state.remove(&target);
                open.syntax.remove(&target);
            }
        }
    }
    for StagedEntry {
        id,
        entry,
        action,
        mut tool,
        syntax,
    } in rendered
    {
        if indexed_root && open.transcript.entry_position(&id).is_none() {
            continue;
        }
        for (call, output) in &mut tool {
            output.set_entry(&id);
            if let Some(mut previous) = retained_tool.remove(call)
                && previous.retain(output)
            {
                *output = previous;
            }
        }
        open.entry.insert(id, entry);
        open.action.extend(action);
        open.sections.nodes.tool.extend(tool);
        open.syntax.extend(syntax);
    }
    // Start fragments after the event installs their message blocks and entry state.
    for (entry_id, id, text) in starts {
        if let Some(change) = edit_fragments(open, &entry_id, &id, text, None, width)? {
            open.transcript.edit(vec![change])?;
            open.transcript.combine_section_changes();
        }
    }
    open.update_sections()?;
    if let Some(update) = status {
        open.status.apply(update)?;
    }
    Ok(())
}

/// Fill a vacant reply slot without redrawing preceding activity.
/// Preserve the expanded diff branch. Its existing refresh path compares the new source on sync.
pub fn refresh_reported_edits(
    open: &mut Transcript,
    timeline: &TimelineView<'_>,
    base_revision: u64,
    exchange_id: &str,
    edits: &forge_exchange::change::replay::ReportedEdits,
) -> Result<bool> {
    use crate::render::workspace::{self, Checkpoint, Edits};

    let target = TargetId(format!("{exchange_id}:results:edits"));
    if edits.stats.file_count == 0 || edits.patch.is_empty() {
        open.diff.retire(&target);
        return Ok(false);
    }
    if !open.action.contains_key(&target) {
        return Ok(false);
    }
    let Some(previous) = open
        .transcript
        .document
        .block(&BlockId(target.0.clone()))
    else {
        return Ok(false);
    };
    let width = open.width();
    let row_width = forge_buffer::width::LayoutWidth::from(width);
    let Some(row) = workspace::rows(
        row_width,
        exchange_id,
        Some(Edits::live(edits)),
        Checkpoint::Absent,
    )?
    .pop() else {
        return Ok(false);
    };
    let mut result = workspace::retained(row, width, exchange_id)?;
    let mut block = result.entry.block.remove(0);
    if previous.text.row_count() != block.text.row_count() {
        return Ok(false);
    }
    block.metadata.node.clone_from(&previous.metadata.node);
    block.metadata.fold.clone_from(&previous.metadata.fold);
    open.transcript.apply_event(
        timeline.session_id,
        base_revision,
        timeline.revision,
        vec![TranscriptChange::Block {
            block: Box::new(block),
        }],
    )?;
    open.action.extend(result.action);
    open.update_sections()?;
    Ok(true)
}
