//! Read saved transcript pages and details from an existing SQLite snapshot.

use std::{
    collections::HashMap,
    time::Instant,
};

use crate::Result;
use crate::content::ContentPage;
use crate::activity::{self, ActivityRow, DisplayKind, DisplayOrder};
use crate::fork_lineage::{self, ForkLineage, ForkNotice};
use crate::notice::{self, Notice};
use crate::objects::ObjectStore;
use crate::timeline::body::{self, BodyKey, SavedBody};
use crate::timeline::exchange::{self, SavedExchange, TimelineExchange};
use crate::timeline::version::{self, SectionSource};
use crate::timeline::Body;
use rusqlite::Connection;

/// Select which ancestor rows a saved transcript can read.
#[derive(Clone, Copy)]
pub enum HistorySource<'lineage> {
    /// Resolve the session's recorded lineage.
    Recorded,
    /// Skip lineage lookup for a known root.
    Root,
    /// Use lineage captured before writing the fork session.
    Provisional(&'lineage ForkLineage),
}

impl<'lineage> HistorySource<'lineage> {
    /// Select the recorded or captured lineage for attaching a view.
    pub fn for_attachment(known_root: bool, lineage: Option<&'lineage ForkLineage>) -> Self {
        match (lineage, known_root) {
            (Some(lineage), _) => Self::Provisional(lineage),
            (None, true) => Self::Root,
            (None, false) => Self::Recorded,
        }
    }
}

/// Ordered records and exclusive older-page cursor for a saved window.
pub struct HistoryWindow {
    /// Oldest-to-newest rows, with attached notices grouped under their exchanges.
    pub rows: Vec<(DisplayOrder, HistoryRow)>,
    /// Cursor for another older page.
    pub before: Option<DisplayOrder>,
}

/// One visible entry selected from history.
pub enum HistoryRow {
    /// Opening, summary, bounded previews and attached notice headers.
    Exchange(SavedExchange),
    /// A notice without an owning exchange.
    Notice(Notice),
    /// A context compaction without an owning exchange.
    Compaction(ActivityRow),
    /// Boundary between inherited history and local entries.
    Fork(ForkNotice),
}

/// An individually addressed exchange and its position in the transcript.
pub struct SavedExchangeEntry {
    /// The saved exchange and its notice headers.
    pub exchange: SavedExchange,
    /// Position among the viewing session's entries.
    pub order: DisplayOrder,
    /// Whether a separator precedes its opening.
    pub leading_separator: bool,
}

/// Read visible history from the caller's existing SQLite snapshot.
pub struct HistoryReader<'snapshot> {
    connection: &'snapshot Connection,
}

impl<'snapshot> HistoryReader<'snapshot> {
    /// Borrow the snapshot shared by metadata and content reads.
    pub fn new(connection: &'snapshot Connection) -> Self {
        Self { connection }
    }

    /// Validate the retained version using the same snapshot as selection.
    pub fn section_version(&self, session_id: &str, source: SectionSource<'_>) -> Result<Option<String>> {
        version::read(self.connection, session_id, source)
    }

    /// Read bytes within the body extent selected by this snapshot.
    pub fn text_page(
        &self,
        body: Body<'_>,
        offset: usize,
        limit: usize,
    ) -> Result<ContentPage<Vec<u8>>> {
        body.read(self.connection, offset, limit)
    }

    /// Read compact child summaries for an exchange selected in this snapshot.
    pub fn child_summaries(
        &self,
        exchange_id: i64,
    ) -> Result<Vec<forge_exchange::agent::ChildSummary>> {
        crate::timeline::children::summaries(self.connection, exchange_id)
    }

    /// Read a page of an addressed body visible to this session.
    pub fn body(
        &self,
        objects: &ObjectStore,
        session_id: &str,
        key: BodyKey,
        offset: usize,
        limit: usize,
    ) -> Result<Option<SavedBody>> {
        body::read(self.connection, objects, session_id, key, offset, limit)
    }

    /// Read one visible notice outside an exchange.
    pub fn standalone_notice(&self, session_id: &str, id: i64) -> Result<Option<Notice>> {
        Ok(notice::current_for_session_by_id(self.connection, session_id, id)?
            .filter(|notice| notice.exchange_id.is_none()))
    }

    /// Read one visible compaction outside an exchange.
    pub fn standalone_compaction(&self, session_id: &str, id: i64) -> Result<Option<activity::Compaction>> {
        if !crate::timeline::standalone_compaction(self.connection, session_id, id)? {
            return Ok(None);
        }
        activity::visible_local_compaction_by_id(self.connection, session_id, id)
    }

    /// Select an addressed exchange with its notice headers and leading separator.
    pub fn exchange(&self, session_id: &str, exchange_id: i64) -> Result<Option<SavedExchangeEntry>> {
        let lineage = fork_lineage::timeline_lineage(self.connection, session_id, None, None)?;
        let Some(exchange) = exchange::exchange_with_notices(
            self.connection,
            session_id,
            exchange_id,
            &lineage.exchange_ids,
        )? else {
            return Ok(None);
        };
        let order = exchange_order(&exchange.record, session_id, lineage.notice.is_some());
        let leading_separator = if lineage.notice.is_some() {
            // Inherited rows precede the divider even if local clocks ran earlier.
            order.1 != DisplayKind::InheritedExchange
                || lineage.exchange_ids.first() != Some(&exchange_id)
        } else {
            crate::timeline::has_preceding_entry(
                self.connection,
                session_id,
                &lineage.exchange_ids,
                order,
            )?
        };
        Ok(Some(SavedExchangeEntry { exchange, order, leading_separator }))
    }

    /// Read visible activity for one expanded exchange.
    pub fn exchange_activity(&self, exchange_id: i64) -> Result<Vec<ActivityRow>> {
        activity::exchange(self.connection, exchange_id)
    }

    /// Load the committed check results attached to an expanded exchange.
    pub fn check_results(
        &self,
        objects: &ObjectStore,
        key: crate::exchange::ExchangeKey<'_>,
    ) -> Result<Vec<forge_exchange::checks::CheckRun>> {
        let mut runs = Vec::new();
        for check in crate::check::record::runs_in_order(self.connection, key)? {
            if let Some(run) = check.load_result(self.connection, objects, key)? {
                runs.push(run);
            }
        }
        Ok(runs)
    }

    /// Load the report referenced by a visible expanded notice.
    pub fn implementation_report(
        &self,
        objects: &ObjectStore,
        artifact_id: crate::artifact::record::ArtifactId,
    ) -> Result<forge_plan::implementation_report::ImplementationReport> {
        crate::exchange::report::read_saved(self.connection, objects, artifact_id)
    }

    /// Load the plan review referenced by a visible expanded notice.
    pub fn plan_review(
        &self,
        objects: &ObjectStore,
        artifact_id: crate::artifact::record::ArtifactId,
    ) -> Result<notice::PlanReviewDetail> {
        notice::read_plan_review(self.connection, objects, artifact_id)
    }

    /// List the question headings for one visible exchange.
    pub fn questions(&self, exchange_id: i64) -> Result<Vec<crate::question::display::SavedQuestion>> {
        crate::question::display::list(self.connection, &[exchange_id])
    }

    /// Load the discussion records for one expanded question.
    pub fn question_details(
        &self,
        question: &crate::question::display::SavedQuestion,
    ) -> Result<crate::question::display::SavedQuestionDetails> {
        crate::question::display::details(self.connection, question)
    }

    /// Read the text visible within an expanded question.
    pub fn question_branch<'a>(
        &self,
        question: &'a crate::question::display::SavedQuestion,
        details: &'a crate::question::display::SavedQuestionDetails,
    ) -> Result<crate::question::display::SavedQuestionBranch<'a>> {
        question.branch(self.connection, details)
    }

    /// Refresh only the range a transcript already loaded, including newer rows.
    /// The oldest visible row stays inclusive even when new rows displace it.
    pub fn refresh_window(
        &self,
        session_id: &str,
        source: HistorySource<'_>,
        oldest: Option<DisplayOrder>,
        rows: Option<usize>,
        preview_bytes: usize,
    ) -> Result<HistoryWindow> {
        let mut window = self.window(session_id, source, None, rows, preview_bytes)?;
        let Some(oldest) = oldest else { return Ok(window) };
        while window.before.is_some_and(|before| before > oldest) {
            let mut older = self.window(session_id, source, window.before, rows, preview_bytes)?;
            older.rows.append(&mut window.rows);
            window = older;
        }
        let skip = window.rows.partition_point(|(order, _)| *order < oldest);
        if skip > 0 {
            window.rows.drain(..skip);
            window.before = Some(oldest);
        }
        Ok(window)
    }

    /// Read a merged window without opening a transaction or loading section details.
    pub fn window(
        &self,
        session_id: &str,
        source: HistorySource<'_>,
        before: Option<DisplayOrder>,
        limit: Option<usize>,
        preview_bytes: usize,
    ) -> Result<HistoryWindow> {
        let sample = limit.map(|limit| limit.saturating_add(1));
        let (inherited_ids, fork_notice) = match source {
            HistorySource::Provisional(lineage) => (
                lineage.exchange_window(self.connection, before, sample)?,
                lineage.notice.clone(),
            ),
            HistorySource::Root => (Vec::new(), None),
            HistorySource::Recorded => {
                let lineage =
                    fork_lineage::timeline_lineage(self.connection, session_id, before, sample)?;
                (lineage.exchange_ids, lineage.notice)
            }
        };
        let local_before = before.map(|order| match order.1 {
            DisplayKind::InheritedExchange | DisplayKind::ForkNotice => {
                DisplayOrder(i64::MIN, DisplayKind::Exchange, i64::MIN)
            }
            _ => order,
        });
        let exchanges = timed_rows(session_id, "T1", || match sample {
            Some(sample) => exchange::collapsed_exchange_window(
                self.connection,
                session_id,
                &inherited_ids,
                preview_bytes,
                local_before,
                Some(sample),
                fork_notice.is_some(),
            ),
            None => exchange::collapsed_exchanges(
                self.connection,
                session_id,
                &inherited_ids,
                preview_bytes,
            ),
        })?;
        let ids = exchanges
            .iter()
            .map(|exchange| exchange.id)
            .collect::<Vec<_>>();
        let notices = timed_rows(session_id, "T2", || match sample {
            Some(sample) => notice::current_timeline_window(
                self.connection,
                session_id,
                &ids,
                local_before,
                sample,
            ),
            None => notice::current_for_timeline(self.connection, session_id, &ids),
        })?;
        let compactions = timed_rows(session_id, "T3", || match sample {
            Some(sample) => activity::standalone_compaction_window(
                self.connection,
                session_id,
                local_before,
                sample,
            ),
            None => activity::standalone_compactions(self.connection, session_id),
        })?;
        let has_fork_notice = fork_notice.is_some();
        let fork_notice =
            fork_notice.filter(|notice| before.is_none_or(|before| notice.display_order() < before));
        let mut rows = window_rows(session_id, exchanges, notices, compactions, fork_notice, has_fork_notice);
        rows.sort_unstable_by_key(|(position, _)| *position);
        let before = if let Some(limit) = limit {
            crate::ensure!(limit > 0, "timeline window must contain at least one entry");
            if rows.len() > limit {
                rows.drain(..rows.len() - limit);
                Some(rows[0].0)
            } else {
                None
            }
        } else {
            None
        };
        Ok(HistoryWindow { rows, before })
    }
}

fn window_rows(
    session_id: &str,
    exchanges: Vec<TimelineExchange>,
    notices: Vec<Notice>,
    compactions: Vec<ActivityRow>,
    fork_notice: Option<ForkNotice>,
    has_fork_notice: bool,
) -> Vec<(DisplayOrder, HistoryRow)> {
    let mut rows = Vec::with_capacity(exchanges.len() + compactions.len() + usize::from(fork_notice.is_some()));
    let mut attached = HashMap::<i64, Vec<Notice>>::new();
    for notice in notices {
        if let Some(exchange_id) = notice.exchange_id {
            attached.entry(exchange_id).or_default().push(notice);
        } else {
            let position = DisplayOrder(notice.display_at_ms, DisplayKind::Notice, notice.id);
            rows.push((position, HistoryRow::Notice(notice)));
        }
    }
    for record in exchanges {
        let position = exchange_order(&record, session_id, has_fork_notice);
        let notices = attached.remove(&record.id).unwrap_or_default();
        rows.push((position, HistoryRow::Exchange(SavedExchange { record, notices })));
    }
    rows.extend(compactions.into_iter().map(|row| (row.display_order(), HistoryRow::Compaction(row))));
    rows.extend(fork_notice.map(|notice| (notice.display_order(), HistoryRow::Fork(notice))));
    rows
}

fn exchange_order(record: &TimelineExchange, session_id: &str, has_fork_notice: bool) -> DisplayOrder {
    let mut order = record.display_order();
    if has_fork_notice && record.opening.session_id != session_id {
        order.1 = DisplayKind::InheritedExchange;
    }
    order
}

fn timed_rows<T>(
    session_id: &str,
    phase: &str,
    read: impl FnOnce() -> Result<Vec<T>>,
) -> Result<Vec<T>> {
    let started = Instant::now();
    let rows = read()?;
    tracing::info!(
        event_name = "startup.sql",
        session_id,
        phase,
        duration_ms = started.elapsed().as_secs_f64() * 1000.0,
        rows = rows.len()
    );
    Ok(rows)
}
