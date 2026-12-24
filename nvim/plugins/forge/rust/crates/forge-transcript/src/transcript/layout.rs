//! Assemble an open transcript from saved blocks and borrowed live entries.
use std::collections::HashMap;
use std::time::Instant;

use forge_buffer::identity::{BlockId, DocumentId, TargetId, ViewId};
use forge_buffer::width::WidthProfile;
use forge_exchange::timeline::TimelineEntry;

use super::Transcript;
use crate::entry_document::{EntryDocument, TranscriptChange, TranscriptEntry};
use crate::entry::EntryState;
use crate::error::{Context, Result};
use crate::history::entry::{DocumentPage, fork_divider};
use crate::history::{SavedHistory, render_text};
use crate::identity::{DisplayId, DisplayRegistry};
use crate::action::TranscriptAction;
use crate::render::{
    EntrySource, RenderOptions, RenderedEntry, RenderedMessage, render_with_options,
};
use crate::saved::DocumentTextRole;
use crate::source_excerpt::{ExcerptCache, MarkdownSyntax};
use crate::input_rows::InputRows;
use crate::tool_output::ToolOutputView;
use crate::update::TimelineView;

/// Elapsed milestones measured from the start of the open request.
#[derive(serde::Serialize)]
pub struct OpenTimes {
    #[serde(rename = "entries_projected_ms")]
    entries_rendered_ms: f64,
    transcript_created_ms: f64,
    sections_created_ms: f64,
}

/// Collect blocks with the actions, syntax jobs and tool cursors owned by those blocks.
#[derive(Default)]
struct Layout {
    blocks: Vec<TranscriptEntry>,
    entries: HashMap<String, EntryState>,
    actions: HashMap<TargetId, TranscriptAction>,
    syntax: HashMap<TargetId, MarkdownSyntax>,
    tools: HashMap<DisplayId, ToolOutputView>,
    visible: bool,
}

impl Transcript {
    /// Render the initial document without retaining the session's exchange records.
    pub fn open(
        document: DocumentId,
        view: ViewId,
        width: WidthProfile,
        timeline: &TimelineView<'_>,
        saved: Option<DocumentPage>,
        mut recent: Vec<String>,
        started: Instant,
    ) -> Result<(Self, OpenTimes)> {
        let mut input_rows = InputRows::new(timeline.entries.iter().filter_map(|entry| {
            let TimelineEntry::Exchange { id, exchange, .. } = entry else {
                return None;
            };
            Some((id.as_str(), exchange.as_ref()))
        }));
        let mut layout = Layout::default();
        let mut excerpts = ExcerptCache::default();
        let history = saved.map(|page| layout.load_history(page, &mut input_rows, &mut excerpts, &mut recent));
        let mut display = DisplayRegistry::default();
        let saved_count = layout.blocks.len();
        layout.render_on_open(
            timeline,
            &width,
            history.is_some(),
            &recent,
            &mut display,
            &mut excerpts,
        )?;
        let elapsed = || started.elapsed().as_secs_f64() * 1000.0;
        let entries_rendered_ms = elapsed();
        if history.is_some() && layout.blocks.len() > saved_count {
            layout.blocks.sort_by_key(|row| {
                let order = layout.entries[&row.id].order;
                (order.is_none(), order)
            });
        }
        let blocks = EntryDocument::initialize(
            document.clone(),
            timeline.session_id.to_owned(),
            timeline.revision,
            layout.blocks,
        )?;
        let transcript_created_ms = elapsed();
        let mut open = Self::new(document, view, width, blocks, display)?;
        open.sections.nodes.tool = layout.tools;
        open.entry = layout.entries;
        open.action = layout.actions;
        open.syntax = layout.syntax;
        open.excerpts = excerpts;
        open.unsettled_exchange = recent;
        open.history = history;
        open.input_rows = input_rows;
        let times = OpenTimes {
            entries_rendered_ms,
            transcript_created_ms,
            sections_created_ms: elapsed(),
        };
        Ok((open, times))
    }

    /// Copy a complete, collapsed history prefix through a validated exchange.
    /// Reuse inherited rows only when the requested turn matches the session's saved pin.
    pub fn fork_page(
        &self,
        boundary_exchange_id: &str,
        keep_inherited_prefix: bool,
    ) -> Option<DocumentPage> {
        let session_id = self.transcript.session_id()?;
        let history = self.scoped_saved_history().filter(|history| history.before.is_none())?;
        let source = history.entries.get(boundary_exchange_id)?.as_ref()?;
        let inherited_pin = source != session_id;
        if inherited_pin && !keep_inherited_prefix {
            return None;
        }
        let boundary_order = self.entry.get(boundary_exchange_id)?.order?;
        let mut entries = Vec::new();
        let mut saw_boundary = false;
        let mut previous = None;
        for id in self.transcript.entry_ids() {
            let Some(Some(source_session_id)) = history.entries.get(id) else {
                continue;
            };
            let order = self.entry.get(id)?.order?;
            if source_session_id == session_id && (inherited_pin || order > boundary_order) {
                continue;
            }
            // A nested fork removes the old divider. Clock skew can then reorder its two sides.
            let key = (order.0, order.2);
            if previous.is_some_and(|earlier| earlier > key) {
                return None;
            }
            previous = Some(key);
            // Expanded detail can carry local actions and loaded body pages.
            if history
                .expanded
                .get(id)
                .is_some_and(|folds| !folds.is_empty())
            {
                return None;
            }
            entries.push(self.fork_entry(id, source_session_id, !entries.is_empty()).ok()??);
            saw_boundary |= id == boundary_exchange_id;
        }
        saw_boundary.then(|| DocumentPage {
            entries,
            history_root: history.root.clone(),
            before: None,
        })
    }

    /// Copy a closed saved entry for a warm fork, with the same read-only replies
    /// as an indexed open. Return no entry if a required separator is unavailable.
    fn fork_entry(
        &self,
        id: &str,
        source_session_id: &str,
        leading_separator: bool,
    ) -> Result<Option<RenderedEntry>> {
        let history = self.scoped_saved_history().context("saved history is not open")?;
        let state = self.entry.get(id).context("missing entry state")?;
        let source = self.transcript.source_entry(id)?;
        let separator = BlockId(format!("{id}:separator"));
        if leading_separator && source.block.first().is_some_and(|block| block.id != separator) {
            return Ok(None);
        }
        let mut fork = RenderedEntry {
            order: state.order,
            fork_source: Some(source_session_id.to_owned()),
            agent_summary_version: None,
            fork: None,
            workspace_error: None,
            entry: TranscriptEntry { id: id.to_owned(), block: Vec::with_capacity(source.block.len()) },
            prompt: state.prompt.clone(),
            action: state.target.iter()
                .filter_map(|id| Some((id.clone(), self.action.get(id)?.clone())))
                .collect(),
            syntax: state.syntax.iter()
                .filter_map(|id| Some((id.clone(), self.syntax.get(id)?.clone())))
                .collect(),
            text_body: HashMap::new(),
            tool: HashMap::new(),
            tool_groups: HashMap::new(),
            exchange_headings: HashMap::new(),
            message_tail: HashMap::new(),
            response_tail: None,
            activity_tail: None,
            suggestion: HashMap::new(),
        };
        for block in source.block {
            if leading_separator || block.id != separator {
                self.copy_fork_block(&mut fork, history, block)?;
            }
        }
        fork.restrict_fork_navigation();
        Ok(Some(fork))
    }

    /// Rebuild the selected scope at the current width without reloading saved content.
    /// Report a width change so the session can refresh its pending input rows.
    pub fn redraw(
        &mut self,
        timeline: &TimelineView<'_>,
        child: Option<&crate::agent::ChildView<'_>>,
        unsettled: Vec<String>,
    ) -> Result<bool> {
        let width = self.width().clone();
        if &width != self.rendered_width() {
            reflow_saved(self, &width, timeline.now_ms)?;
        }
        let mut layout = Layout::default();
        layout.keep_saved_blocks(self, &width)?;
        self.unsettled_exchange = unsettled;
        if self.selected_child.is_none() {
            for entry in timeline.entries {
                if self.includes_live(entry) {
                    layout.render(self, timeline, &width, EntrySource::from(entry))?;
                }
            }
            if let Some(comparison) = timeline.comparison {
                layout.render(self, timeline, &width, comparison)?;
            }
        } else if let Some(child) = child {
            // An incomplete run includes its own heading and frozen clock.
            if child.exchanges.is_empty() || child.unavailable_at_ms.is_some() {
                layout.render(self, timeline, &width, EntrySource::Child(child))?;
            } else {
                for exchange in child.exchanges {
                    layout.render(self, timeline, &width, EntrySource::standalone(exchange))?;
                }
            }
        }
        let indexed = self.scoped_saved_history().is_some();
        self.reflow(
            std::mem::take(&mut layout.blocks),
            timeline.revision,
            indexed,
        )?;
        layout.keep_saved_resources(self);
        self.highlight_state.clear();
        self.entry = layout.entries;
        self.action = layout.actions;
        self.syntax = layout.syntax;
        let width_changed = self.reflow_tools(layout.tools, width);
        self.update_sections()?;
        Ok(width_changed)
    }

    fn includes_live(&self, entry: &TimelineEntry) -> bool {
        let Some(history) = &self.history else { return true };
        if entry.exchange().is_some() {
            return true;
        }
        let id = entry.id();
        !history.entries.contains_key(&id) && self.transcript.entry_position(&id).is_some()
    }

    fn copy_fork_block(
        &self,
        fork: &mut RenderedEntry,
        history: &SavedHistory,
        block: &forge_buffer::block::BufferBlock,
    ) -> Result<()> {
        let body = history.text_body.get(&block.id);
        if let Some(body) = body {
            fork.text_body.insert(block.id.clone(), body.clone());
        }
        if !self.excerpts.has_suggestion(&block.id) {
            fork.entry.block.push(block.clone());
            return Ok(());
        }
        // A comparison page belongs to the source session. Rebuild the inherited reply from
        // its captured text so no stale comparison rows, paging targets or validation jobs survive.
        let body = body.context("forked suggestion has no saved reply")?;
        let reply: RenderedMessage =
            render_text(block, body, self.width(), &ExcerptCache::default(), None)?.into();
        for target in &block.metadata.target {
            fork.action.remove(&target.id);
        }
        fork.syntax.remove(&TargetId(format!("{}:markdown-syntax", block.id.0)));
        fork.action.extend(reply.action);
        fork.syntax.extend(reply.syntax);
        fork.entry.block.push(reply.block);
        Ok(())
    }
}

impl Layout {
    fn load_history(
        &mut self,
        mut page: DocumentPage,
        input_rows: &mut InputRows,
        excerpts: &mut ExcerptCache,
        recent: &mut Vec<String>,
    ) -> SavedHistory {
        *recent = page.settle_responses(std::mem::take(recent));
        let mut history = SavedHistory {
            root: page.history_root,
            before: page.before,
            page_rows: 0,
            entries: HashMap::with_capacity(page.entries.len()),
            expanded: Default::default(),
            body: Default::default(),
            text_body: Default::default(),
        };
        for mut row in page.entries {
            let id = &row.entry.id;
            input_rows.retain_summary_inputs(id, &row.entry.block);
            history.entries.insert(id.clone(), row.fork_source.take());
            history.text_body.extend(row.text_body.drain());
            excerpts.retain_suggestions(row.suggestion.drain());
            self.push(row);
        }
        history
    }

    fn render_on_open(
        &mut self,
        timeline: &TimelineView<'_>,
        width: &WidthProfile,
        has_history: bool,
        recent: &[String],
        display: &mut DisplayRegistry,
        excerpts: &mut ExcerptCache,
    ) -> Result<()> {
        let choices = HashMap::new();
        let limits = HashMap::new();
        let live = timeline
            .entries
            .iter()
            .filter(|entry| !has_history || entry.exchange().is_some())
            .map(EntrySource::from)
            .chain(timeline.comparison);
        for source in live {
            let mut row = render_with_options(
                source,
                width,
                timeline.now_ms,
                RenderOptions {
                    excerpts,
                    leading_separator: self.visible,
                    heading_display: timeline.heading_display,
                },
                &choices,
                &limits,
                display,
            )?;
            if !recent.contains(&row.entry.id) {
                row.settle_responses();
            }
            excerpts.retain_suggestions(row.suggestion.drain());
            self.push(row);
        }
        Ok(())
    }

    fn keep_saved_blocks(&mut self, open: &Transcript, width: &WidthProfile) -> Result<()> {
        let Some(history) = open.scoped_saved_history() else {
            return Ok(());
        };
        for id in open
            .transcript
            .entry_ids()
            .filter(|id| history.entries.contains_key(*id))
        {
            let source = open.transcript.source_entry(id)?;
            let mut block = source.block.into_iter().cloned().collect::<Vec<_>>();
            if width != open.rendered_width()
                && let Some(entry) = open.entry.get(id)
            {
                open.diff.overlay(
                    &open.transcript, width, open.rendered_width(), &mut block, &entry.target,
                )?;
            }
            for block in &mut block {
                crate::message::prepare(block, width)?;
            }
            self.push_blocks(TranscriptEntry { id: source.id.to_owned(), block });
        }
        Ok(())
    }

    fn keep_saved_resources(&mut self, open: &mut Transcript) {
        let Some(history) = open
            .history
            .as_ref()
            .filter(|_| open.selected_child.is_none())
        else {
            return;
        };
        for id in open
            .transcript
            .entry_ids()
            .filter(|id| history.entries.contains_key(*id))
        {
            let Some((id, previous)) = open.entry.remove_entry(id) else {
                continue;
            };
            for target in &previous.target {
                if let Some(action) = open.action.remove(target) {
                    self.actions.insert(target.clone(), action);
                }
            }
            for target in &previous.syntax {
                if let Some(job) = open.syntax.remove(target) {
                    self.syntax.insert(target.clone(), job);
                }
            }
            for call in &previous.tool {
                if let Some(tool) = open.sections.nodes.tool.remove(call) {
                    self.tools.insert(*call, tool);
                }
            }
            self.entries.insert(id, previous);
        }
    }

    fn render(
        &mut self,
        open: &mut Transcript,
        timeline: &TimelineView<'_>,
        width: &WidthProfile,
        source: EntrySource<'_>,
    ) -> Result<()> {
        self.push(crate::update::render_live_entry(open, timeline, width, self.visible, source)?);
        Ok(())
    }

    fn push(&mut self, mut row: RenderedEntry) {
        for tool in row.tool.values_mut() {
            tool.set_entry(&row.entry.id);
        }
        self.entries.insert(row.entry.id.clone(), EntryState::take(&mut row));
        self.actions.extend(row.action);
        self.syntax.extend(row.syntax);
        self.tools.extend(row.tool);
        self.push_blocks(row.entry);
    }

    fn push_blocks(&mut self, entry: TranscriptEntry) {
        self.visible |= entry.block.iter().any(|block| block.text.row_count() > 0);
        self.blocks.push(entry);
    }
}

/// Rewrap only the authored blocks already materialized in the indexed document.
fn reflow_saved(open: &mut Transcript, width: &WidthProfile, now_ms: i64) -> Result<()> {
    // Rebuild from the original parent name, even after a narrower view clipped it.
    for (id, entry) in &open.entry {
        if let Some(notice) = &entry.activity.fork {
            let session = id
                .strip_prefix("fork-notice:")
                .context("invalid fork entry")?;
            let divider = fork_divider(session, notice, width, false, now_ms)?;
            open.transcript.edit(
                divider
                    .entry
                    .block
                    .into_iter()
                    .map(|block| TranscriptChange::Block {
                        block: Box::new(block),
                    }),
            )?;
        }
    }
    let Some(history) = open.scoped_saved_history() else {
        return Ok(());
    };
    let mut replacement = Vec::new();
    for (id, body) in &history.text_body {
        if matches!(
            body.role,
            DocumentTextRole::Response | DocumentTextRole::Commentary
        ) && let Some(block) = open.transcript.document.block(id)
        {
            replacement.push(render_text(block, body, width, &open.excerpts, None)?);
        }
    }
    for rendered in replacement {
        open.replace_message(rendered.into(), None)?;
    }
    Ok(())
}
