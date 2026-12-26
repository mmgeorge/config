use std::collections::{HashMap, HashSet};

use crate::clock::{Clock as _, SystemClock};
use crate::error::{Context, Result, ensure};
use crate::history::HistoryStore;
use forge_buffer::identity::{BlockId, FoldId};
use forge_buffer::width::WidthProfile;
use forge_history::activity::{self, DisplayOrder};
use forge_history::reader::HistoryReader;
use forge_history::timeline;
use forge_transcript::heading::HeadingDisplay;
use forge_transcript::history::entry::{self, HistoryView};
use forge_transcript::render::RenderedEntry;
use forge_transcript::sections::PAGE_BYTES;

use forge_history::reader::HistorySource;
use forge_transcript::history::entry::DocumentPage;
use forge_transcript::saved::DocumentBodyPage;

impl HistoryStore {
    /// Locate an item in the session timeline at its exchange's current position.
    pub(crate) fn capture_timeline_placement(
        &self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<forge_exchange::timeline::TimelinePlacement> {
        let exchange = self
            .load_exchange_metadata(exchange_id)?
            .context("timeline placement refers to a missing exchange")?;
        ensure!(
            exchange.session_id == session_id,
            "timeline placement refers to another session"
        );
        Ok(forge_exchange::timeline::TimelinePlacement::exchange(
            &exchange,
        ))
    }

    /// Check that the saved item position still belongs to the selected exchange.
    pub(crate) fn validate_timeline_placement(
        &self,
        placement: &forge_exchange::timeline::TimelinePlacement,
    ) -> Result<()> {
        ensure!(
            !placement.session_id().is_empty(),
            "timeline placement requires a session identity"
        );
        if let forge_exchange::timeline::TimelinePlacement::Exchange {
            exchange_id,
            node_count,
            ..
        } = placement
        {
            let exchange = if *node_count != 0 {
                self.load_exchange(exchange_id)?
            } else {
                self.load_exchange_metadata(exchange_id)?
            }
            .context("timeline placement refers to a missing exchange")?;
            placement.validate_exchange(&exchange)?;
        }
        Ok(())
    }

    /// Resolve a historical question action from the session's saved display rows.
    pub(crate) fn saved_question_set(
        &self,
        session_id: &str,
        exchange_id: i64,
        question_set_id: &str,
    ) -> Result<Vec<forge_history::question::display::HistoricalQuestion>> {
        self.read_snapshot(|| {
            let questions = timeline::body::question_set(
                &self.connection,
                session_id,
                exchange_id,
                question_set_id,
            )?;
            ensure!(
                !questions.is_empty(),
                "saved question set is no longer visible"
            );
            questions
                .into_iter()
                .map(|(question, details)| Ok(question.historical(&self.connection, &details)?))
                .collect()
        })
    }

    /// Read collapsed rows with the session's token display preference.
    #[cfg(test)]
    pub(crate) fn saved_transcript_summaries_with_usage(
        &self,
        session_id: &str,
        width: &WidthProfile,
        heading_display: HeadingDisplay,
    ) -> Result<DocumentPage> {
        self.history_window(
            HistoryView {
                session_id,
                width,
                heading_display,
            },
            HistorySource::Recorded,
            None,
            None,
        )
    }

    /// Project a standalone compaction under the same identity as in the collapsed transcript.
    pub(crate) fn saved_transcript_compaction(
        &self,
        session_id: &str,
        thread_id: &str,
        operation_id: &str,
        width: &WidthProfile,
    ) -> Result<Option<RenderedEntry>> {
        let row = self.read_snapshot(|| {
            Ok(activity::standalone_compaction(
                &self.connection,
                session_id,
                thread_id,
                operation_id,
            )?)
        })?;
        let Some(row) = row else { return Ok(None) };
        Ok(entry::compaction_row(width, &row)?)
    }

    /// Read the latest committed view of a visible settled exchange.
    #[cfg(test)]
    pub(crate) fn saved_transcript_summary(
        &self,
        session_id: &str,
        exchange_id: &str,
        width: &WidthProfile,
    ) -> Result<Option<RenderedEntry>> {
        self.saved_transcript_summary_with_usage(
            session_id,
            exchange_id,
            width,
            HeadingDisplay::default(),
        )
    }

    /// Read a saved exchange using the same token display preference as the live transcript.
    pub(crate) fn saved_transcript_summary_with_usage(
        &self,
        session_id: &str,
        exchange_id: &str,
        width: &WidthProfile,
        heading_display: HeadingDisplay,
    ) -> Result<Option<RenderedEntry>> {
        let exchange_id = exchange_id
            .parse::<i64>()
            .context("invalid saved exchange ID")?;
        self.read_snapshot(|| {
            let reader = HistoryReader::new(&self.connection);
            let Some(selected) = reader.exchange(session_id, exchange_id)? else {
                return Ok(None);
            };
            let view = HistoryView {
                session_id,
                width,
                heading_display,
            };
            Ok(Some(entry::collapsed_exchange(&reader, view, &selected)?))
        })
    }

    /// Render the expanded scopes of the addressed settled exchange.
    #[cfg(test)]
    pub(crate) fn saved_transcript_expansion(
        &self,
        session_id: &str,
        exchange_id: &str,
        width: &WidthProfile,
        expanded: &HashSet<FoldId>,
    ) -> Result<Option<RenderedEntry>> {
        self.saved_transcript_expansion_with_usage(
            session_id,
            exchange_id,
            width,
            expanded,
            HeadingDisplay::default(),
        )
    }

    /// Materialize a selected saved scope with the current token display preference.
    #[cfg(test)]
    pub(crate) fn saved_transcript_expansion_with_usage(
        &self,
        session_id: &str,
        exchange_id: &str,
        width: &WidthProfile,
        expanded: &HashSet<FoldId>,
        heading_display: HeadingDisplay,
    ) -> Result<Option<RenderedEntry>> {
        self.saved_transcript_expansion_with_checks(
            session_id,
            exchange_id,
            width,
            expanded,
            heading_display,
            None,
        )
    }

    /// Materialize saved facts with optional raw output from the live check owner.
    pub(crate) fn saved_transcript_expansion_with_checks(
        &self,
        session_id: &str,
        exchange_id: &str,
        width: &WidthProfile,
        expanded: &HashSet<FoldId>,
        heading_display: HeadingDisplay,
        checks: Option<&forge_exchange::checks::model::LiveCheckRuns>,
    ) -> Result<Option<RenderedEntry>> {
        let exchange_id = exchange_id
            .parse::<i64>()
            .context("invalid saved exchange ID")?;
        self.read_snapshot(|| {
            let reader = HistoryReader::new(&self.connection);
            let Some(selected) = reader.exchange(session_id, exchange_id)? else {
                return Ok(None);
            };
            let view = HistoryView {
                session_id,
                width,
                heading_display,
            };
            Ok(Some(entry::exchange_with_folds(
                &reader,
                &self.objects,
                view,
                &selected,
                expanded,
                checks,
            )?))
        })
    }

    /// Get the saved tool identity for its exact owner and provider item.
    pub(crate) fn saved_tool_opening(
        &self,
        session_id: &str,
        address: &forge_exchange::turn::ToolAddress,
    ) -> Result<Option<i64>> {
        timeline::indexed_tool_opening(&self.connection, session_id, address)
            .map_err(crate::HarnessError::from)
    }

    /// Read a merged page of exchanges, notices and compactions from the selected lineage.
    pub(crate) fn history_window(
        &self,
        view: HistoryView<'_>,
        source: HistorySource<'_>,
        before: Option<DisplayOrder>,
        limit: Option<usize>,
    ) -> Result<DocumentPage> {
        let window = self.read_snapshot(|| {
            Ok(HistoryReader::new(&self.connection).window(
                view.session_id,
                source,
                before,
                limit,
                PAGE_BYTES,
            )?)
        })?;
        let (entries, before) = entry::render_window(view, window, SystemClock.now_ms())?;
        Ok(DocumentPage {
            entries,
            history_root: self.data_root.clone(),
            before,
        })
    }

    /// Refresh saved rows and their open folds from one history snapshot.
    pub(crate) fn refresh_history(
        &self,
        view: HistoryView<'_>,
        source: HistorySource<'_>,
        oldest: Option<DisplayOrder>,
        rows: Option<usize>,
        expanded: &HashMap<String, HashSet<FoldId>>,
        checks: &forge_exchange::checks::model::LiveCheckRuns,
    ) -> Result<DocumentPage> {
        self.read_snapshot(|| {
            let reader = HistoryReader::new(&self.connection);
            let window =
                reader.refresh_window(view.session_id, source, oldest, rows, PAGE_BYTES)?;
            let (entries, before) = entry::refresh_window(
                &reader,
                &self.objects,
                view,
                window,
                expanded,
                checks,
                SystemClock.now_ms(),
            )?;
            Ok(DocumentPage {
                entries,
                history_root: self.data_root.clone(),
                before,
            })
        })
    }

    /// Read the workspace and provider needed to resolve a saved preview's display settings.
    pub(crate) fn saved_preview_scope(&self, session_id: &str) -> Result<Option<(String, String)>> {
        timeline::indexed_preview_scope(&self.connection, session_id)
            .map_err(crate::HarnessError::from)
    }

    /// Read the newest window sufficient for the saved session's preview viewport.
    pub(crate) fn saved_preview_window(
        &self,
        session_id: &str,
        width: &WidthProfile,
        heading_display: HeadingDisplay,
        viewport_rows: usize,
    ) -> Result<DocumentPage> {
        self.history_viewport(
            HistoryView {
                session_id,
                width,
                heading_display,
            },
            HistorySource::Recorded,
            Some(viewport_rows.max(1)),
        )
    }

    /// Read enough saved rows to fill the viewport, or all rows when no viewport was supplied.
    pub(crate) fn history_viewport(
        &self,
        view: HistoryView<'_>,
        source: HistorySource<'_>,
        rows: Option<usize>,
    ) -> Result<DocumentPage> {
        let mut page = self.history_window(view, source, None, rows)?;
        let Some(rows) = rows else { return Ok(page) };
        while let Some(before) = page.before {
            let visible_rows = page
                .entries
                .iter()
                .flat_map(|entry| &entry.entry.block)
                .map(|block| block.text.row_count())
                .sum::<usize>();
            if visible_rows >= rows {
                break;
            }
            let mut older = self.history_window(view, source, Some(before), Some(rows))?;
            older.entries.append(&mut page.entries);
            page = older;
        }
        Ok(page)
    }

    /// Read the entry and byte range selected by a transcript in one snapshot.
    pub(crate) fn saved_node(
        &self,
        view: HistoryView<'_>,
        source: &forge_transcript::SavedNode,
        request: &forge_transcript::nodes::NodeRequest,
        checks: &forge_exchange::checks::model::LiveCheckRuns,
    ) -> Result<forge_transcript::NodePage> {
        self.read_snapshot(|| {
            let reader = HistoryReader::new(&self.connection);
            Ok(source.load(&reader, &self.objects, view, request, checks)?)
        })
    }

    /// Read the first page after an expanded compaction summary changes.
    pub(crate) fn summary_page(
        &self,
        session_id: &str,
        block: &BlockId,
    ) -> Result<DocumentBodyPage> {
        self.read_snapshot(|| {
            let reader = HistoryReader::new(&self.connection);
            DocumentBodyPage::load(&reader, &self.objects, session_id, block, 0, PAGE_BYTES)?
                .context("retained summary is outside the visible transcript")
        })
    }
}

#[cfg(test)]
mod tests;
