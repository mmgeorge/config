//! Assemble an open transcript from saved blocks and borrowed live entries.
use std::collections::HashMap;

use forge_buffer::width::WidthProfile;

use super::Transcript;
use crate::entry::EntryResources;
use crate::entry_document::{TranscriptChange, TranscriptEntry};
use crate::error::{Context, Result};
use crate::history::entry::{DocumentPage, fork_divider};
use crate::history::{SavedHistory, render_text};
use crate::identity::DisplayRegistry;
use crate::input_rows::InputRows;
use crate::render::{EntrySource, RenderOptions, RenderedEntry, render_with_options};
use crate::saved::DocumentTextRole;
use crate::source_excerpt::ExcerptCache;
use crate::update::TimelineView;

/// Collect blocks with the actions, syntax jobs and tool cursors owned by those blocks.
#[derive(Default)]
pub(super) struct Layout {
    pub(super) blocks: Vec<TranscriptEntry>,
    pub(super) entries: Vec<EntryResources>,
    visible: bool,
}

impl Layout {
    pub(super) fn load_history(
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

    pub(super) fn render_on_open(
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

    pub(super) fn keep_saved_blocks(&mut self, open: &Transcript, width: &WidthProfile) -> Result<()> {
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

    pub(super) fn render(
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
        self.entries.push(EntryResources::take(&mut row));
        self.push_blocks(row.entry);
    }

    fn push_blocks(&mut self, entry: TranscriptEntry) {
        self.visible |= entry.block.iter().any(|block| block.text.row_count() > 0);
        self.blocks.push(entry);
    }
}

/// Rewrap only the authored blocks already materialized in the saved document.
pub(super) fn reflow_saved(open: &mut Transcript, width: &WidthProfile, now_ms: i64) -> Result<()> {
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
