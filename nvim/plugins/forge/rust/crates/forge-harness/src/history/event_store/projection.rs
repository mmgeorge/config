use std::{collections::HashSet, path::Path, sync::Arc};

use crate::error::{Context, Result, ensure};
use forge_buffer::block::{BlockMetadata, BufferBlock, ContentLayout};
use forge_buffer::identity::{BlockId, FoldId};
use forge_buffer::width::WidthProfile;
use rusqlite::Connection;
use serde::{Deserialize, Serialize};

use crate::session::presentation::projection::ProjectedEntry;
use forge_transcript::heading::HeadingDisplay;

use crate::history::SqliteStore;
pub(crate) use display::render_resident_compaction;
use forge_transcript::transcript::TranscriptRenderer;

use super::{activity, fork_lineage};
use forge_history::activity::{DisplayKind, DisplayOrder};
use forge_history::projection::{self as persisted, Body};

pub(super) mod display;
mod saved_transcript;
pub use saved_transcript::{SavedTranscriptDetail, SavedTranscriptTarget};
mod summary_plan;
pub use summary_plan::IndexedPlanPatch;

/// Local entries and source location for an indexed history document.
pub(crate) struct DocumentPage {
    pub(crate) entries: Vec<ProjectedEntry>,
    pub(crate) history_root: std::path::PathBuf,
    /// Exclusive stable position for fetching the next older window.
    pub(crate) before: Option<DisplayOrder>,
}

/// Byte window for an explicitly expanded indexed transcript block.
pub(crate) struct DocumentBodyPage {
    pub(crate) bytes: Vec<u8>,
    pub(crate) next_offset: Option<usize>,
}

/// A visible authored body selected in the page's lineage snapshot.
#[derive(Clone)]
pub(crate) struct DocumentTextBody {
    stream_id: String,
    byte_end: usize,
    bytes: Arc<[u8]>,
    pub(crate) role: DocumentTextRole,
    pub(crate) access_label: Option<String>,
}

/// Retain one authored body's renderer across its source pages.
#[derive(Clone, Copy, Debug, Deserialize, Serialize)]
pub(crate) enum DocumentTextRole {
    Prompt,
    Response,
    Commentary,
}

impl DocumentTextBody {
    /// Expose loaded text and its display facts without exposing the storage address.
    pub(crate) fn presentation_text(&self) -> Result<forge_timeline::history::IndexedText<'_>> {
        use forge_transcript::message::MarkdownRole;

        let role = match self.role {
            DocumentTextRole::Prompt => None,
            DocumentTextRole::Response => Some(MarkdownRole::Response),
            DocumentTextRole::Commentary => Some(MarkdownRole::Commentary),
        };
        Ok(forge_timeline::history::IndexedText {
            text: self.text()?,
            role,
            access_label: self.access_label.as_deref(),
            more: self.has_more(),
        })
    }

    fn preview(connection: &Connection, body: Body<'_>, role: DocumentTextRole) -> Result<Self> {
        let page = body.read(
            connection,
            0,
            crate::session::presentation::sections::PAGE_BYTES,
        )?;
        Ok(Self {
            stream_id: body.stream_id.to_owned(),
            byte_end: page.total,
            bytes: page.content.into(),
            role,
            access_label: None,
        })
    }

    /// Check whether the text has more byte ranges in its pinned extent.
    pub(crate) fn has_more(&self) -> bool {
        self.bytes.len() < self.byte_end
    }

    /// Read the text through the last complete UTF-8 scalar in the loaded prefix.
    pub(crate) fn text(&self) -> Result<&str> {
        DocumentBodyPage::visible_text(&self.bytes, self.has_more())
    }

    pub(crate) fn retain_prefix(&mut self, previous: &Self) -> bool {
        if self.stream_id != previous.stream_id
            || self.byte_end != previous.byte_end
            || previous.bytes.len() <= self.bytes.len()
        {
            return false;
        }
        self.bytes = Arc::clone(&previous.bytes);
        true
    }

    pub(crate) fn release_prefix(&mut self) -> bool {
        let preview = crate::session::presentation::sections::PAGE_BYTES;
        if self.bytes.len() <= preview {
            return false;
        }
        self.bytes = Arc::from(&self.bytes[..preview]);
        true
    }

    /// Read the next byte range without reselecting the stream.
    #[expect(
        clippy::disallowed_methods,
        reason = "read only the requested saved content range without constructing session state"
    )]
    pub(crate) fn load_more(&self, root: &Path) -> Result<Self> {
        let connection = crate::history::database::HistoryConnection::read_only(root)?;
        let snapshot = connection.unchecked_transaction()?;
        let source = Body {
            stream_id: &self.stream_id,
            byte_end: Some(self.byte_end),
        };
        let page = source.read(
            &snapshot,
            self.bytes.len(),
            crate::session::presentation::sections::PAGE_BYTES,
        )?;
        snapshot.commit()?;
        let mut bytes = self.bytes.to_vec();
        bytes.extend_from_slice(&page.content);
        Ok(Self {
            stream_id: self.stream_id.clone(),
            byte_end: self.byte_end,
            role: self.role,
            access_label: self.access_label.clone(),
            bytes: bytes.into(),
        })
    }
}

impl DocumentBodyPage {
    /// Keep a scalar split across byte pages in the prefix for the next read.
    pub(crate) fn visible_text(bytes: &[u8], has_more: bool) -> Result<&str> {
        match std::str::from_utf8(bytes) {
            Ok(text) => Ok(text),
            Err(error) if error.error_len().is_none() && has_more => {
                Ok(std::str::from_utf8(&bytes[..error.valid_up_to()])?)
            }
            Err(error) => Err(error.into()),
        }
    }
}

impl SqliteStore {
    /// Resolve a historical question action from the session's saved display rows.
    pub(crate) fn indexed_question_set(
        &self,
        session_id: &str,
        exchange_id: i64,
        question_set_id: &str,
    ) -> Result<Vec<forge_history::question::display::HistoricalQuestion>> {
        self.read_snapshot(|| {
            let questions = display::saved_question_set(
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
    pub(crate) fn indexed_transcript_summaries_with_usage(
        &self,
        session_id: &str,
        width: &WidthProfile,
        heading_display: HeadingDisplay,
    ) -> Result<Option<DocumentPage>> {
        self.collapsed_document(session_id, width, heading_display, false)
            .map(Some)
    }

    /// Project a standalone compaction under the same identity as in the collapsed transcript.
    pub(crate) fn indexed_transcript_compaction(
        &self,
        session_id: &str,
        thread_id: &str,
        operation_id: &str,
        width: &WidthProfile,
    ) -> Result<Option<ProjectedEntry>> {
        self.read_snapshot(|| {
            display::standalone_compaction(
                &self.connection,
                session_id,
                thread_id,
                operation_id,
                width,
            )
        })
    }

    /// Read the latest committed projection of one visible settled exchange.
    #[cfg(test)]
    pub(crate) fn indexed_transcript_summary(
        &self,
        session_id: &str,
        exchange_id: &str,
        width: &WidthProfile,
    ) -> Result<Option<ProjectedEntry>> {
        self.indexed_transcript_summary_with_usage(
            session_id,
            exchange_id,
            width,
            HeadingDisplay::default(),
        )
    }

    /// Read a saved exchange using the same token display preference as the live transcript.
    pub(crate) fn indexed_transcript_summary_with_usage(
        &self,
        session_id: &str,
        exchange_id: &str,
        width: &WidthProfile,
        heading_display: HeadingDisplay,
    ) -> Result<Option<ProjectedEntry>> {
        let exchange_id = exchange_id
            .parse::<i64>()
            .context("invalid saved exchange ID")?;
        self.read_snapshot(|| {
            display::collapsed_exchange(
                &self.connection,
                session_id,
                exchange_id,
                width,
                heading_display,
            )
        })
    }

    /// Render the expanded scopes of the addressed settled exchange.
    #[cfg(test)]
    pub(crate) fn indexed_transcript_expansion(
        &self,
        session_id: &str,
        exchange_id: &str,
        width: &WidthProfile,
        expanded: &HashSet<FoldId>,
    ) -> Result<Option<ProjectedEntry>> {
        self.indexed_transcript_expansion_with_usage(
            session_id,
            exchange_id,
            width,
            expanded,
            HeadingDisplay::default(),
        )
    }

    /// Materialize a selected saved scope with the current token display preference.
    #[cfg(test)]
    pub(crate) fn indexed_transcript_expansion_with_usage(
        &self,
        session_id: &str,
        exchange_id: &str,
        width: &WidthProfile,
        expanded: &HashSet<FoldId>,
        heading_display: HeadingDisplay,
    ) -> Result<Option<ProjectedEntry>> {
        self.indexed_transcript_expansion_with_checks(
            session_id,
            exchange_id,
            width,
            expanded,
            heading_display,
            None,
        )
    }

    /// Materialize saved facts with optional raw output from the live check owner.
    pub(crate) fn indexed_transcript_expansion_with_checks(
        &self,
        session_id: &str,
        exchange_id: &str,
        width: &WidthProfile,
        expanded: &HashSet<FoldId>,
        heading_display: HeadingDisplay,
        checks: Option<&crate::session::checks::ResidentCheckRuns>,
    ) -> Result<Option<ProjectedEntry>> {
        let exchange_id = exchange_id
            .parse::<i64>()
            .context("invalid saved exchange ID")?;
        self.read_snapshot(|| {
            display::expanded_exchange(
                display::DisplayReader {
                    connection: &self.connection,
                    objects: &self.objects,
                },
                display::DisplayView {
                    session_id,
                    width,
                    heading_display,
                },
                exchange_id,
                expanded,
                checks,
            )
        })
    }

    /// Translate explicitly opened live Thought and Tools folds to their durable addresses.
    pub(crate) fn indexed_transcript_fold_aliases(
        &self,
        exchange: &crate::session::Exchange,
        chosen: &HashSet<FoldId>,
    ) -> Result<HashSet<FoldId>> {
        let mut aliases = chosen.clone();
        let initial = format!("{}:initial", exchange.id);
        if chosen.iter().any(|fold| {
            fold.0 == initial
                || exchange.turn.iter().any(|turn| {
                    fold.0
                        .strip_prefix(turn.id())
                        .is_some_and(|suffix| suffix.starts_with(":content:"))
                })
        }) {
            aliases.insert(FoldId(format!("{}:exchange", exchange.id)));
        }
        Ok(aliases)
    }

    /// Get the saved tool identity for its exact owner and provider item.
    pub(crate) fn indexed_tool_opening(
        &self,
        session_id: &str,
        address: &forge_exchange::turn::ToolAddress,
    ) -> Result<Option<i64>> {
        persisted::indexed_tool_opening(&self.connection, session_id, address)
            .map_err(crate::HarnessError::from)
    }

    fn collapsed_document(
        &self,
        session_id: &str,
        width: &WidthProfile,
        heading_display: HeadingDisplay,
        known_root: bool,
    ) -> Result<DocumentPage> {
        self.collapsed_document_window(session_id, width, heading_display, known_root, None, None)
    }

    /// Read a merged page with separately bounded exchange, standalone notice, and compaction streams.
    pub(crate) fn collapsed_document_window(
        &self,
        session_id: &str,
        width: &WidthProfile,
        heading_display: HeadingDisplay,
        known_root: bool,
        before: Option<DisplayOrder>,
        limit: Option<usize>,
    ) -> Result<DocumentPage> {
        self.collapsed_document_window_with_lineage(
            session_id,
            width,
            heading_display,
            known_root,
            before,
            limit,
            None,
        )
    }

    /// Resolve a provisional fork against its selected parent pin before its session row exists.
    #[expect(
        clippy::too_many_arguments,
        reason = "same page cursor and display contract with a provisional lineage"
    )]
    pub(crate) fn collapsed_document_window_with_lineage(
        &self,
        session_id: &str,
        width: &WidthProfile,
        heading_display: HeadingDisplay,
        known_root: bool,
        before: Option<DisplayOrder>,
        limit: Option<usize>,
        lineage: Option<&fork_lineage::PreparedLineage>,
    ) -> Result<DocumentPage> {
        let (mut records, mut notices, mut compactions, fork_notice) =
            self.read_snapshot(|| {
                let sample = limit.map(|limit| limit.saturating_add(1));
                let (inherited_ids, fork_notice) = if let Some(lineage) = lineage {
                    (
                        lineage.exchange_window(&self.connection, before, sample)?,
                        lineage.notice.clone(),
                    )
                } else if known_root {
                    (Vec::new(), None)
                } else {
                    let lineage = fork_lineage::timeline_lineage(
                        &self.connection,
                        session_id,
                        before,
                        sample,
                    )?;
                    (lineage.exchange_ids, lineage.notice)
                };
                // Reuse the local streams' seek when paging entirely within inherited history.
                let local_before = before.map(|order| match order.1 {
                    DisplayKind::InheritedExchange | DisplayKind::ForkNotice => {
                        DisplayOrder(i64::MIN, DisplayKind::Exchange, i64::MIN)
                    }
                    _ => order,
                });
                let (records, notices, compactions) = if let Some(sample) = sample {
                    let started = std::time::Instant::now();
                    let records = persisted::exchange::collapsed_exchange_window(
                        &self.connection,
                        session_id,
                        &inherited_ids,
                        crate::session::presentation::sections::PAGE_BYTES,
                        local_before,
                        Some(sample),
                        fork_notice.is_some(),
                    )?;
                    tracing::info!(
                        event_name = "startup.sql",
                        session_id,
                        phase = "T1",
                        duration_ms = started.elapsed().as_secs_f64() * 1000.0,
                        rows = records.len()
                    );
                    let ids = records
                        .iter()
                        .map(|exchange| exchange.id)
                        .collect::<Vec<_>>();
                    let started = std::time::Instant::now();
                    let notices = forge_history::notice::current_timeline_window(
                        &self.connection,
                        session_id,
                        &ids,
                        local_before,
                        sample,
                    )?;
                    tracing::info!(
                        event_name = "startup.sql",
                        session_id,
                        phase = "T2",
                        duration_ms = started.elapsed().as_secs_f64() * 1000.0,
                        rows = notices.len()
                    );
                    let started = std::time::Instant::now();
                    let compactions = activity::standalone_compaction_window(
                        &self.connection,
                        session_id,
                        local_before,
                        sample,
                    )?;
                    tracing::info!(
                        event_name = "startup.sql",
                        session_id,
                        phase = "T3",
                        duration_ms = started.elapsed().as_secs_f64() * 1000.0,
                        rows = compactions.len()
                    );
                    (records, notices, compactions)
                } else {
                    let (records, notices) =
                        display::read_collapsed(&self.connection, session_id, &inherited_ids)?;
                    let started = std::time::Instant::now();
                    let compactions =
                        activity::standalone_compactions(&self.connection, session_id)?;
                    tracing::info!(
                        event_name = "startup.sql",
                        session_id,
                        phase = "T3",
                        duration_ms = started.elapsed().as_secs_f64() * 1000.0,
                        rows = compactions.len()
                    );
                    (records, notices, compactions)
                };
                Ok((records, notices, compactions, fork_notice))
            })?;
        let has_fork_notice = fork_notice.is_some();
        let mut fork_notice = fork_notice
            .filter(|notice| before.is_none_or(|before| notice.display_order() < before));
        let mut next_before = None;
        if let Some(limit) = limit {
            ensure!(limit > 0, "timeline window must contain at least one entry");
            let exchange_order = |row: &persisted::exchange::TimelineExchange| {
                let kind =
                    exchange_display_kind(has_fork_notice, &row.opening.session_id, session_id);
                DisplayOrder(row.opening.opened_at_ms, kind, row.id)
            };
            let notice_order = |row: &forge_history::notice::Notice| {
                DisplayOrder(row.display_at_ms, DisplayKind::Notice, row.id)
            };
            let mut positions = records
                .iter()
                .map(exchange_order)
                .chain(
                    notices
                        .iter()
                        .filter(|row| row.exchange_id.is_none())
                        .map(notice_order),
                )
                .chain(compactions.iter().map(activity::ActivityRow::display_order))
                .chain(
                    fork_notice
                        .iter()
                        .map(fork_lineage::ForkNotice::display_order),
                )
                .collect::<Vec<_>>();
            positions.sort_unstable();
            if positions.len() > limit {
                let boundary = positions[positions.len() - limit];
                next_before = Some(boundary);
                records.retain(|row| exchange_order(row) >= boundary);
                let retained = records.iter().map(|row| row.id).collect::<HashSet<_>>();
                notices.retain(|row| {
                    row.exchange_id.map_or_else(
                        || notice_order(row) >= boundary,
                        |id| retained.contains(&id),
                    )
                });
                compactions.retain(|row| row.display_order() >= boundary);
                fork_notice = fork_notice.filter(|notice| notice.display_order() >= boundary);
            }
        }
        let render_started = std::time::Instant::now();
        let mut standalone_notices = Vec::new();
        let mut exchange_notices = std::collections::HashMap::<i64, Vec<_>>::new();
        for notice in notices {
            if let Some(exchange_id) = notice.exchange_id {
                exchange_notices
                    .entry(exchange_id)
                    .or_default()
                    .push(notice);
            } else {
                standalone_notices.push(notice);
            }
        }
        let exchanges = display::collapsed_exchanges(
            &self.connection,
            session_id,
            records,
            exchange_notices,
            width,
            heading_display,
        )?;
        let mut rows = exchanges
            .into_iter()
            .map(|(mut position, entry)| {
                if let Some((owner, _)) = &entry.saved_exchange {
                    position.1 = exchange_display_kind(has_fork_notice, owner, session_id);
                }
                (position, entry, true)
            })
            .collect::<Vec<_>>();
        if let Some(notice) = fork_notice {
            rows.push((
                notice.display_order(),
                display::fork_notice(session_id, &notice, width, false)?,
                true,
            ));
        }
        rows.extend(
            display::standalone_notices(standalone_notices, session_id, width)?
                .into_iter()
                .map(|(position, entry)| (position, entry, false)),
        );
        rows.extend(
            display::standalone_compactions(compactions, width)?
                .into_iter()
                .map(|(position, entry)| (position, entry, false)),
        );
        rows.sort_unstable_by_key(|(position, ..)| *position);
        let mut entries = Vec::with_capacity(rows.len());
        for (position, mut entry, needs_separator) in rows {
            entry.order = Some(position);
            if needs_separator && (!entries.is_empty() || next_before.is_some()) {
                prepend_exchange_separator(width, &mut entry)?;
            }
            entries.push(entry);
        }
        tracing::info!(
            event_name = "startup.render",
            session_id,
            duration_ms = render_started.elapsed().as_secs_f64() * 1000.0,
            rows = entries.len()
        );
        Ok(DocumentPage {
            entries,
            history_root: self.data_root.clone(),
            before: next_before,
        })
    }

    /// Read the workspace and provider needed to resolve a saved preview's display settings.
    pub(crate) fn indexed_preview_scope(
        &self,
        session_id: &str,
    ) -> Result<Option<(String, String)>> {
        persisted::indexed_preview_scope(&self.connection, session_id)
            .map_err(crate::HarnessError::from)
    }

    /// Read the newest window sufficient for the saved session's preview viewport.
    pub(crate) fn indexed_preview_window(
        &self,
        session_id: &str,
        width: &WidthProfile,
        heading_display: HeadingDisplay,
        viewport_rows: usize,
    ) -> Result<DocumentPage> {
        let rows = viewport_rows.max(1);
        let mut page = self.collapsed_document_window(
            session_id,
            width,
            heading_display,
            false,
            None,
            Some(rows),
        )?;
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
            let mut older = self.collapsed_document_window(
                session_id,
                width,
                heading_display,
                false,
                Some(before),
                Some(rows),
            )?;
            older.entries.append(&mut page.entries);
            page = older;
        }
        Ok(page)
    }

    /// Read a visible document body's bytes on demand.
    ///
    /// The stable block identity fixes the introduction, and the current visible state
    /// selects its stream. An unknown block yields no indexed body.
    #[expect(
        clippy::disallowed_methods,
        reason = "read only the requested saved content range without constructing session state"
    )]
    pub(crate) fn indexed_transcript_body(
        root: &Path,
        session_id: &str,
        block: &BlockId,
        offset: usize,
        limit: usize,
    ) -> Result<Option<DocumentBodyPage>> {
        let connection = crate::history::database::HistoryConnection::read_only(root)?;
        let snapshot = connection.unchecked_transaction()?;
        let objects = crate::history::objects::open(root)?;
        let page = display::body_page(&snapshot, &objects, session_id, block, offset, limit)?;
        snapshot.commit()?;
        Ok(page)
    }
}

fn exchange_display_kind(has_fork_notice: bool, owner: &str, session_id: &str) -> DisplayKind {
    if has_fork_notice && owner != session_id {
        return DisplayKind::InheritedExchange;
    }
    DisplayKind::Exchange
}

fn windowed_document_body(bytes: Vec<u8>, offset: usize, limit: usize) -> DocumentBodyPage {
    let start = offset.min(bytes.len());
    let end = start.saturating_add(limit).min(bytes.len());
    DocumentBodyPage {
        bytes: bytes[start..end].to_vec(),
        next_offset: (end < bytes.len()).then_some(end),
    }
}

fn prepend_exchange_separator(width: &WidthProfile, entry: &mut ProjectedEntry) -> Result<()> {
    let separator = TranscriptRenderer::new(width)?.literal(
        BlockId(format!("{}:separator", entry.entry.id)),
        "",
        0,
    )?;
    entry.entry.block.insert(0, separator);
    Ok(())
}

fn retained_text(
    body: DocumentTextBody,
    renderer: &TranscriptRenderer<'_>,
    id: BlockId,
    exchange_id: &str,
    width: &WidthProfile,
) -> Result<ProjectedEntry> {
    use forge_buffer::identity::FoldId;
    use forge_buffer::node::{NodeDisplay, NodeKind, NodeLifecycle, NodeState};
    use forge_transcript::message::MarkdownRole;

    let text = body.text()?;
    let mut entry = match body.role {
        DocumentTextRole::Response | DocumentTextRole::Commentary => {
            let response = matches!(body.role, DocumentTextRole::Response);
            let node = (response || body.has_more()).then(|| {
                let mut node =
                    NodeState::new(FoldId(id.0.clone()), NodeKind::Message, NodeDisplay::Full);
                node.more = body.has_more();
                if response {
                    node.lifecycle = NodeLifecycle::Live;
                }
                node
            });
            let role = if response {
                MarkdownRole::Response
            } else {
                MarkdownRole::Commentary
            };
            ProjectedEntry::retained_prose(id.clone(), text, role, node, exchange_id, width)?
        }
        DocumentTextRole::Prompt => {
            let mut block =
                renderer.prompt_with_access(id.clone(), text, body.access_label.as_deref())?;
            block.metadata.transcript_exchange = Some(exchange_id.to_owned());
            let node = block
                .metadata
                .node
                .as_mut()
                .context("retained prompt has no message node")?;
            node.more = body.has_more();
            ProjectedEntry::retained_block(block, width, true)?
        }
    };
    entry.text_body.insert(id, body);
    Ok(entry)
}

fn deferred_block(heading: &BlockId, exchange_id: &str) -> BufferBlock {
    BufferBlock {
        id: BlockId(format!("{}:unloaded", heading.0)),
        text: Default::default(),
        metadata: BlockMetadata {
            transcript_exchange: Some(exchange_id.to_owned()),
            ..Default::default()
        },
    }
}

fn retain_indexed_summary(entry: &mut ProjectedEntry, identity: &str) -> Result<()> {
    let Some(heading) = entry
        .entry
        .block
        .iter()
        .position(|block| block.id.0 == identity)
    else {
        return Ok(());
    };
    entry.entry.block.push(BufferBlock {
        id: BlockId(format!("{identity}:summary")),
        text: Default::default(),
        metadata: BlockMetadata {
            layout: Some(ContentLayout {
                indent: 4,
                marker: None,
                source_indent: 0,
            }),
            ..Default::default()
        },
    });
    ProjectedEntry::retained_fold(
        &mut entry.entry.block,
        heading,
        forge_buffer::node::NodeKind::Group,
    )?;
    entry.entry.block[heading]
        .metadata
        .node
        .as_mut()
        .context("retained summary fold has no node")?
        .more = true;
    Ok(())
}

#[cfg(test)]
mod tests;
