//! Assemble an open transcript from saved blocks and borrowed live entries.
use std::collections::HashMap;

use forge_buffer::identity::{DocumentId, TargetId, ViewId};
use forge_buffer::width::WidthProfile;
use forge_exchange::timeline::TimelineEntry;

use super::Transcript;
use crate::action::TranscriptAction;
use crate::entry::EntryState;
use crate::entry_document::{EntryDocument, TranscriptChange, TranscriptEntry};
use crate::error::{Context, Result};
use crate::history::entry::{DocumentPage, fork_divider};
use crate::history::{SavedHistory, render_text};
use crate::identity::{DisplayId, DisplayRegistry};
use crate::input_rows::InputRows;
use crate::render::{EntrySource, RenderOptions, RenderedEntry, render_with_options};
use crate::saved::DocumentTextRole;
use crate::source_excerpt::{ExcerptCache, MarkdownSyntax};
use crate::tool_output::ToolOutputView;
use crate::update::TimelineView;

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
    ) -> Result<Self> {
        let mut input_rows = InputRows::new(timeline.entries.iter().filter_map(|entry| {
            let TimelineEntry::Exchange { id, exchange, .. } = entry else {
                return None;
            };
            Some((id.as_str(), exchange.as_ref()))
        }));
        let mut layout = Layout::default();
        let mut excerpts = ExcerptCache::default();
        let history = saved
            .map(|page| layout.load_history(page, &mut input_rows, &mut excerpts, &mut recent));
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
        let mut open = Self::new(document, view, width, blocks, display)?;
        open.sections.nodes.tool = layout.tools;
        open.entry = layout.entries;
        open.action = layout.actions;
        open.syntax = layout.syntax;
        open.excerpts = excerpts;
        open.unsettled_exchange = recent;
        open.history = history;
        open.input_rows = input_rows;
        Ok(open)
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
        let saved = self.scoped_saved_history().is_some();
        self.reflow(std::mem::take(&mut layout.blocks), timeline.revision, saved)?;
        layout.keep_saved_resources(self);
        self.highlight_state.clear();
        self.entry = layout.entries;
        self.action = layout.actions;
        self.syntax = layout.syntax;
        let width_changed = self.reflow_tools(layout.tools, width);
        self.queue_section_refresh();
        Ok(width_changed)
    }

    fn includes_live(&self, entry: &TimelineEntry) -> bool {
        let Some(history) = &self.history else {
            return true;
        };
        if entry.exchange().is_some() {
            return true;
        }
        let id = entry.id();
        !history.entries.contains_key(&id) && self.transcript.entry_position(&id).is_some()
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
            history
                .entries
                .insert(id.clone(), row.source_session.take());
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
            .map(EntrySource::from);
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
                    &open.transcript,
                    width,
                    open.rendered_width(),
                    &mut block,
                    &entry.target,
                )?;
            }
            for block in &mut block {
                crate::message::prepare(block, width)?;
            }
            self.push_blocks(TranscriptEntry {
                id: source.id.to_owned(),
                block,
            });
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
        self.push(crate::update::render_live_entry(
            open,
            timeline,
            width,
            self.visible,
            source,
        )?);
        Ok(())
    }

    fn push(&mut self, mut row: RenderedEntry) {
        for tool in row.tool.values_mut() {
            tool.set_entry(&row.entry.id);
        }
        self.entries
            .insert(row.entry.id.clone(), EntryState::take(&mut row));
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

/// Rewrap only the authored blocks already materialized in the saved document.
fn reflow_saved(open: &mut Transcript, width: &WidthProfile, now_ms: i64) -> Result<()> {
    // Rebuild from the original parent name, even after a narrower view clipped it.
    for (id, entry) in &open.entry {
        if let Some(notice) = &entry.activity.fork {
            let session = id
                .strip_prefix("fork-notice:")
                .context("invalid fork entry")?;
            let divider = fork_divider(session, notice, width, false, now_ms)?;
            open.transcript
                .edit(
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
