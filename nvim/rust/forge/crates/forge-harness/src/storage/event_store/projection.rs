use std::{collections::HashSet, path::Path};

use anyhow::{Context, Result, ensure};
use forge_buffer::block::{BlockMetadata, BufferBlock, ContentLayout};
use forge_buffer::identity::{BlockId, FoldId};
use forge_buffer::width::WidthProfile;
use forge_provider_api::{AgentMessageRole, MessageClassification, ToolDescriptor, ToolOutcome};
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::buffer::projection::{ProjectedEntry, RetainedFileChange};
use crate::buffer::tool_outcome;
use crate::buffer::transcript::TranscriptRenderer;
use crate::storage::SqliteStore;
use crate::timeline::{SessionEventKind, SessionEventRecord, TimelineEntry, TimelineOwner};
use crate::turn::{MessageKind, ToolState};

use super::{
    check, content, exchange, exchange_summary, message, question, tool, transcript, turn,
};

mod managed;
mod summary;
mod summary_check;
mod summary_host_change;
mod summary_plan;
mod summary_terminal;
pub(super) use summary::{
    ExchangeSummary, refresh_exchange_summary, summarize_exchange, summarize_live_exchange,
};
pub(crate) use summary_plan::IndexedPlanPatch;

/// Local entries and source location for an indexed history document.
pub(crate) struct DocumentPage {
    pub(crate) entries: Vec<ProjectedEntry>,
    #[cfg(test)]
    pub(crate) next: Option<DocumentCursor>,
    pub(crate) history_root: std::path::PathBuf,
}

/// Position in indexed history for an older document request.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
#[cfg(test)]
pub(crate) struct DocumentCursor(transcript::Cursor);

/// Byte window for an explicitly expanded indexed transcript block.
pub(crate) struct DocumentBodyPage {
    pub(crate) bytes: Vec<u8>,
    pub(crate) next_offset: Option<usize>,
    pub(crate) total_bytes: usize,
}

/// A visible authored body selected in the page's lineage snapshot.
pub(crate) struct DocumentTextBody {
    stream_id: String,
    byte_end: usize,
    bytes: Vec<u8>,
    pub(crate) role: DocumentTextRole,
    pub(crate) access_label: Option<String>,
}

/// Retain one authored body's renderer across its source pages.
#[derive(Clone, Copy, Debug, Deserialize, Serialize)]
pub(crate) enum DocumentTextRole {
    Prompt,
    UnconfirmedPrompt,
    Response,
    Commentary,
}

impl DocumentTextBody {
    fn preview(connection: &Connection, body: Body<'_>, role: DocumentTextRole) -> Result<Self> {
        let page = body.read(connection, 0, crate::buffer::sections::PAGE_BYTES)?;
        Ok(Self {
            stream_id: body.stream_id.to_owned(),
            byte_end: page.total,
            bytes: page.content,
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
        self.bytes.clone_from(&previous.bytes);
        true
    }

    pub(crate) fn release_prefix(&mut self) -> bool {
        let preview = crate::buffer::sections::PAGE_BYTES;
        if self.bytes.len() <= preview {
            return false;
        }
        self.bytes.truncate(preview);
        self.bytes.shrink_to_fit();
        true
    }

    /// Read the next byte range without reselecting the stream.
    pub(crate) fn load_more(&self, root: &Path) -> Result<Self> {
        let connection = crate::storage::database::HistoryConnection::read_only_schema(
            root,
            super::HISTORY_SCHEMA,
        )?;
        let snapshot = connection.unchecked_transaction()?;
        let source = Body {
            stream_id: &self.stream_id,
            byte_end: Some(self.byte_end),
        };
        let page = source.read(
            &snapshot,
            self.bytes.len(),
            crate::buffer::sections::PAGE_BYTES,
        )?;
        snapshot.commit()?;
        let mut bytes = self.bytes.clone();
        bytes.extend_from_slice(&page.content);
        Ok(Self {
            stream_id: self.stream_id.clone(),
            byte_end: self.byte_end,
            role: self.role,
            access_label: self.access_label.clone(),
            bytes,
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

#[cfg(test)]
impl DocumentTextRole {
    fn render(
        self,
        renderer: &TranscriptRenderer<'_>,
        id: BlockId,
        text: &str,
        access_label: Option<&str>,
    ) -> Result<TextBlock> {
        Ok(match self {
            Self::Prompt => {
                TextBlock::Prompt(renderer.prompt_with_access(id, text, access_label)?)
            }
            Self::UnconfirmedPrompt => TextBlock::Prompt(renderer.unconfirmed_prompt(id, text)?),
            Self::Response | Self::Commentary => TextBlock::Prose,
        })
    }
}

/// First window of the selected tool output, with its stream and committed extent.
pub(crate) struct IndexedToolOutput {
    /// Selected stream, including an explicit empty replacement, if present.
    pub(crate) stream_id: Option<String>,
    /// Bytes touched by this request.
    pub(crate) bytes: Vec<u8>,
    /// Byte extent of the selected stream at the opening snapshot.
    pub(crate) total: u64,
}

#[derive(Clone, Copy)]
enum HistoryPresentation {
    Transcript,
    DetachedPreview,
}

impl SqliteStore {
    /// Read all collapsed entries owned by the selected session in one snapshot.
    pub(crate) fn indexed_transcript_summaries(
        &self,
        session_id: &str,
        width: &WidthProfile,
    ) -> Result<Option<DocumentPage>> {
        if !self.uses_event_history() {
            return Ok(None);
        }
        self.read_snapshot(|| self.collapsed_document(session_id, width, None).map(Some))
    }

    /// Project a standalone compaction under the same identity as in the collapsed transcript.
    pub(crate) fn indexed_transcript_compaction(
        &self,
        session_id: &str,
        item_id: &str,
        width: &WidthProfile,
    ) -> Result<Option<ProjectedEntry>> {
        if !self.uses_event_history() {
            return Ok(None);
        }
        self.read_snapshot(|| {
            let Some(entry) = transcript::local_compaction(&self.connection, session_id, item_id)?
            else {
                return Ok(None);
            };
            let has_summary = Body::from_entry(&entry).is_some();
            let notice = project_notice(session_id.to_owned(), &entry)?
                .context("compaction has no projection")?;
            project_document_notice(&notice, has_summary, width, true).map(Some)
        })
    }

    /// Read the latest committed projection of one settled local exchange.
    pub(crate) fn indexed_transcript_summary(
        &self,
        session_id: &str,
        exchange_id: &str,
        width: &WidthProfile,
    ) -> Result<Option<ProjectedEntry>> {
        if !self.uses_event_history() {
            return Ok(None);
        }
        self.read_snapshot(|| {
            let Some(saved) =
                exchange_summary::read_one(&self.connection, session_id, exchange_id)?
            else {
                return Ok(None);
            };
            let mut entry =
                saved
                    .summary
                    .render(&self.connection, width, session_id, exchange_id)?;
            if transcript::has_preceding_root(&self.connection, session_id, saved.opening_event_id)?
            {
                prepend_exchange_separator(width, &mut entry)?;
            }
            Ok(Some(entry))
        })
    }

    /// Render the expanded scopes of the addressed settled exchange.
    pub(crate) fn indexed_transcript_expansion(
        &self,
        session_id: &str,
        exchange_id: &str,
        width: &WidthProfile,
        expanded: &HashSet<FoldId>,
    ) -> Result<Option<ProjectedEntry>> {
        self.indexed_transcript_expansion_with_live(session_id, exchange_id, width, expanded, None)
    }

    /// Materialize a settled scope and reuse matching committed prose from its resident exchange.
    pub(crate) fn indexed_transcript_expansion_with_live(
        &self,
        session_id: &str,
        exchange_id: &str,
        width: &WidthProfile,
        expanded: &HashSet<FoldId>,
        latest: Option<&crate::exchange::Exchange>,
    ) -> Result<Option<ProjectedEntry>> {
        if !self.uses_event_history() {
            return Ok(None);
        }
        self.read_snapshot(|| {
            let Some(saved) =
                exchange_summary::read_one(&self.connection, session_id, exchange_id)?
            else {
                return Ok(None);
            };
            let mut entry = saved.summary.expand(
                &self.connection,
                &self.data_root,
                session_id,
                exchange_id,
                width,
                saved.opening_event_id,
                DetailScope { expanded, latest },
            )?;
            if transcript::has_preceding_root(&self.connection, session_id, saved.opening_event_id)?
            {
                prepend_exchange_separator(width, &mut entry)?;
            }
            Ok(Some(entry))
        })
    }

    /// Translate explicitly opened live Thought and Tools folds to their durable addresses.
    pub(crate) fn indexed_transcript_fold_aliases(
        &self,
        exchange: &crate::exchange::Exchange,
        chosen: &HashSet<FoldId>,
    ) -> Result<HashSet<FoldId>> {
        let mut aliases = chosen.clone();
        if !self.uses_event_history() || aliases.is_empty() {
            return Ok(aliases);
        }
        self.read_snapshot(|| {
            let Some(saved) =
                exchange_summary::read_one(&self.connection, &exchange.session_id, &exchange.id)?
            else {
                return Ok(aliases);
            };
            let mut commentary = self.connection.prepare_cached(
                "SELECT event_id FROM session_event
                 WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3
                   AND item_id = ?4 AND kind = 'commentary_opened'",
            )?;
            for fold in chosen {
                if fold.0 == format!("{}:initial", exchange.id) {
                    aliases.insert(FoldId(format!(
                        "history-thought:{}",
                        saved.opening_event_id
                    )));
                    continue;
                }
                let Some((turn, item)) = exchange.turn.iter().find_map(|turn| {
                    fold.0
                        .strip_prefix(turn.id())?
                        .strip_prefix(":content:")
                        .map(|item| (turn, item))
                }) else {
                    continue;
                };
                let (native_tool, item, tools) = if let Some(item) = item.strip_suffix(":tools") {
                    (true, item, true)
                } else if let Some(item) = item.strip_suffix(":initial") {
                    (true, item, false)
                } else {
                    (false, item.strip_suffix(":activity").unwrap_or(item), false)
                };
                let position: Option<i64> = if native_tool {
                    native_tool_opening(
                        &self.connection,
                        &exchange.session_id,
                        &exchange.id,
                        turn.provider().scope.turn_id.as_str(),
                        item,
                    )?
                } else {
                    commentary
                        .query_row(
                            params![
                                exchange.session_id,
                                exchange.id,
                                turn.provider().scope.turn_id.as_str(),
                                item
                            ],
                            |row| row.get(0),
                        )
                        .optional()?
                };
                let Some(position) = position else {
                    continue;
                };
                let group = if native_tool {
                    transcript::grouping_boundary(
                        &self.connection,
                        saved.opening_event_id,
                        transcript::SourcePosition::at(position),
                        i64::MAX,
                    )?
                    .map(|event| event.position())
                    .transpose()?
                    .map_or(saved.opening_event_id, |position| position.event_id)
                } else {
                    position
                };
                let kind = if tools { "tools" } else { "thought" };
                aliases.insert(FoldId(format!("history-{kind}:{group}")));
            }
            Ok(aliases)
        })
    }

    /// Select the current output of a visible tool and load its first byte window.
    ///
    /// The caller can read subsequent windows from the returned stream up to its reported extent.
    pub(crate) fn indexed_tool_output(
        root: &Path,
        session_id: &str,
        event_id: i64,
        limit: u64,
    ) -> Result<IndexedToolOutput> {
        let connection = crate::storage::database::HistoryConnection::read_only_schema(
            root,
            super::HISTORY_SCHEMA,
        )?;
        let transaction = connection.unchecked_transaction()?;
        let entry = transcript::entry(&transaction, session_id, event_id)?
            .filter(|entry| entry.introduction.kind == transcript::EventKind::ToolOpened)
            .context("tool opening is outside the visible transcript")?;
        let result = if let Some(body) = Body::from_entry(&entry) {
            let page = body.read(&transaction, 0, usize::try_from(limit)?)?;
            IndexedToolOutput {
                stream_id: Some(body.stream_id.to_owned()),
                bytes: page.content,
                total: u64::try_from(page.total)?,
            }
        } else {
            IndexedToolOutput {
                stream_id: None,
                bytes: Vec::new(),
                total: 0,
            }
        };
        transaction.commit()?;
        Ok(result)
    }

    /// Get the persisted introduction for the tool's exact original native address.
    pub(crate) fn indexed_tool_opening(
        &self,
        session_id: &str,
        address: &crate::turn::ToolAddress,
    ) -> Result<Option<i64>> {
        if !self.uses_event_history() {
            return Ok(None);
        }
        let scope = &address.turn.scope;
        native_tool_opening(
            &self.connection,
            session_id,
            scope.exchange_id.as_str(),
            scope.turn_id.as_str(),
            address.item_id.as_str(),
        )
    }

    /// Read a byte window from the stream pinned by an indexed tool output view.
    pub(crate) fn indexed_tool_stream(
        root: &Path,
        stream_id: &str,
        offset: u64,
        limit: u64,
    ) -> Result<(Vec<u8>, u64)> {
        let connection = crate::storage::database::HistoryConnection::read_only_schema(
            root,
            super::HISTORY_SCHEMA,
        )
        .with_context(|| format!("read indexed tool output stream {stream_id}"))?;
        let transaction = connection.unchecked_transaction()?;
        let page = content::read_bytes(
            &transaction,
            stream_id,
            usize::try_from(offset)?,
            usize::try_from(limit)?,
        )?;
        transaction.commit()?;
        Ok((page.content, u64::try_from(page.total)?))
    }

    /// Read the first or next older indexed page for a transcript document.
    ///
    /// A legacy history store leaves document loading to its timeline reader.
    #[cfg(test)]
    pub(crate) fn indexed_transcript_page(
        &self,
        session_id: &str,
        cursor: Option<DocumentCursor>,
        limit: usize,
        width: &WidthProfile,
    ) -> Result<Option<DocumentPage>> {
        if !self.uses_event_history() {
            return Ok(None);
        }
        self.read_snapshot(|| {
            document_page(
                &self.connection,
                &self.data_root,
                session_id,
                cursor,
                limit,
                width,
                HistoryPresentation::Transcript,
            )
            .map(Some)
        })
    }

    /// Read a session preview without starting its runtime owner or settling work.
    pub(crate) fn indexed_session_preview(
        &self,
        session_id: &str,
        limit: usize,
        width: &WidthProfile,
    ) -> Result<Option<DocumentPage>> {
        if !self.uses_event_history() {
            return Ok(None);
        }
        let presentation = if self.session_owner_live(session_id)? {
            HistoryPresentation::Transcript
        } else {
            HistoryPresentation::DetachedPreview
        };
        self.read_snapshot(|| {
            self.collapsed_document(session_id, width, Some((limit, presentation)))
                .map(Some)
        })
    }

    fn collapsed_document(
        &self,
        session_id: &str,
        width: &WidthProfile,
        preview: Option<(usize, HistoryPresentation)>,
    ) -> Result<DocumentPage> {
        let mut ordered = Vec::new();
        let summaries = exchange_summary::read_local(&self.connection, session_id)?;
        let skip = preview.map_or(0, |(limit, _)| summaries.len().saturating_sub(limit));
        for saved in summaries.into_iter().skip(skip) {
            let entry =
                saved
                    .summary
                    .render(&self.connection, width, session_id, &saved.exchange_id)?;
            ordered.push((saved.opening_event_id, entry, true));
        }
        for entry in transcript::local_notices(&self.connection, session_id)? {
            let position = entry.introduction.event_id;
            let has_summary = Body::from_entry(&entry).is_some();
            if let Some(notice) = project_notice(session_id.to_owned(), &entry)? {
                ordered.push((
                    position,
                    project_document_notice(&notice, has_summary, width, true)?,
                    false,
                ));
            }
        }
        if let Some((_, presentation)) = preview
            && let Some(opening) =
                transcript::local_unfinished_opening(&self.connection, session_id)?
            && let Some((root, page)) = transcript::local_activity(
                &self.connection,
                session_id,
                opening,
                transcript::SourcePosition::at(opening),
                None,
                |_| Ok(true),
            )?
        {
            let page = project_exchange(&self.connection, opening, page)?;
            let source = SessionPage {
                entries: vec![SessionEntry::Exchange {
                    root,
                    continued: false,
                    page,
                }],
                #[cfg(test)]
                next: None,
            };
            let projected = project_document(
                &self.connection,
                &self.data_root,
                session_id,
                source,
                width,
                presentation,
                None,
            )?;
            ordered.extend(
                projected
                    .entries
                    .into_iter()
                    .map(|entry| (opening, entry, true)),
            );
        }
        ordered.sort_unstable_by_key(|(event_id, ..)| *event_id);
        let skip = preview.map_or(0, |(limit, _)| ordered.len().saturating_sub(limit));
        let mut entries = Vec::with_capacity(ordered.len() - skip + 1);
        if let Some(origin) = fork_origin(&self.connection, session_id, width)? {
            entries.push(origin);
        }
        for (_, mut entry, exchange) in ordered.into_iter().skip(skip) {
            if exchange && !entries.is_empty() {
                prepend_exchange_separator(width, &mut entry)?;
            }
            entries.push(entry);
        }
        Ok(DocumentPage {
            entries,
            #[cfg(test)]
            next: None,
            history_root: self.data_root.clone(),
        })
    }

    /// Read a visible document body's bytes on demand.
    ///
    /// The stable block identity fixes the introduction, and the current visible state
    /// selects its stream. An unknown block yields no indexed body.
    pub(crate) fn indexed_transcript_body(
        root: &Path,
        session_id: &str,
        block: &BlockId,
        offset: usize,
        limit: usize,
    ) -> Result<Option<DocumentBodyPage>> {
        let event = block.0.strip_prefix("history-event:").or_else(|| {
            block
                .0
                .strip_prefix("display:indexed:")?
                .strip_suffix(":tool")
        });
        let report = event.and_then(|event| event.strip_suffix(":implementation-report"));
        let event_id = report.or(event).and_then(|event| event.parse::<i64>().ok());
        let opening_owner = block
            .0
            .strip_suffix(":start")
            .or_else(|| block.0.strip_suffix(":origin"))
            .or_else(|| block.0.strip_suffix(":prompt"));
        if event_id.is_none() && opening_owner.is_none() {
            return Ok(None);
        }
        let connection = crate::storage::database::HistoryConnection::read_only_schema(
            root,
            super::HISTORY_SCHEMA,
        )?;
        let snapshot = connection.unchecked_transaction()?;
        let event_id = if let Some(event_id) = event_id {
            event_id
        } else {
            let opening = snapshot
                .prepare_cached(
                    "SELECT event_id, details FROM session_event
                 WHERE session_id = ?1 AND exchange_id = ?2 AND kind = 'exchange_opened'",
                )?
                .query_row(params![session_id, opening_owner], |row| {
                    Ok((row.get::<_, i64>(0)?, row.get::<_, Option<String>>(1)?))
                })
                .optional()?;
            let Some((event_id, details)) = opening else {
                return Ok(None);
            };
            if block.0.ends_with(":prompt")
                && let Some(details) = details
                && let exchange::OpeningInput::Generated {
                    content: crate::input::UserInputContent::QuestionResponse { responses },
                } = serde_json::from_str::<exchange::Opening>(&details)?.input
            {
                let body = answered_opening_markdown(&responses);
                snapshot.commit()?;
                return Ok(Some(windowed_document_body(
                    body.into_bytes(),
                    offset,
                    limit,
                )));
            }
            event_id
        };
        if report.is_some() {
            let objects = crate::storage::objects::ObjectStore::open_version(
                root,
                super::HISTORY_SCHEMA.version,
            )?;
            let page =
                exchange::report::body(&snapshot, &objects, session_id, event_id)?.map(|report| {
                    windowed_document_body(
                        implementation_report_markdown(&report).into_bytes(),
                        offset,
                        limit,
                    )
                });
            snapshot.commit()?;
            return Ok(page);
        }
        let page = read_body(&snapshot, session_id, event_id, offset, limit)?.map(|page| {
            DocumentBodyPage {
                bytes: page.content,
                next_offset: page.next_offset,
                total_bytes: page.total,
            }
        });
        snapshot.commit()?;
        Ok(page)
    }
}

fn windowed_document_body(bytes: Vec<u8>, offset: usize, limit: usize) -> DocumentBodyPage {
    let start = offset.min(bytes.len());
    let end = start.saturating_add(limit).min(bytes.len());
    DocumentBodyPage {
        bytes: bytes[start..end].to_vec(),
        next_offset: (end < bytes.len()).then_some(end),
        total_bytes: bytes.len(),
    }
}

fn answered_opening_markdown(responses: &[crate::input::QuestionReplyContent]) -> String {
    use crate::plan::PlanQuestionResponse;
    responses
        .iter()
        .map(|response| {
            let answer = match &response.value {
                PlanQuestionResponse::Selected {
                    option,
                    feedback: Some(feedback),
                } => format!("{option} · {feedback}"),
                PlanQuestionResponse::Selected {
                    option,
                    feedback: None,
                } => option.clone(),
                PlanQuestionResponse::Other { text } => text.clone(),
                PlanQuestionResponse::Skipped => "Skipped".into(),
            };
            format!(
                "### {}\n\n{}\n\nYou answered: {answer}",
                response.question.header, response.question.question
            )
        })
        .collect::<Vec<_>>()
        .join("\n\n")
}

struct RetainedFollowUp {
    id: String,
    first: usize,
    activity: usize,
    finished: bool,
}

#[derive(Clone, Copy)]
struct DetailScope<'scope> {
    expanded: &'scope HashSet<FoldId>,
    latest: Option<&'scope crate::exchange::Exchange>,
}

#[cfg(test)]
fn document_page(
    connection: &Connection,
    history_root: &Path,
    session_id: &str,
    cursor: Option<DocumentCursor>,
    limit: usize,
    width: &WidthProfile,
    presentation: HistoryPresentation,
) -> Result<DocumentPage> {
    let page = session_page(connection, session_id, cursor.map(|cursor| cursor.0), limit)?;
    project_document(
        connection,
        history_root,
        session_id,
        page,
        width,
        presentation,
        None,
    )
}

fn project_document(
    connection: &Connection,
    history_root: &Path,
    session_id: &str,
    page: SessionPage,
    width: &WidthProfile,
    presentation: HistoryPresentation,
    detail: Option<DetailScope<'_>>,
) -> Result<DocumentPage> {
    use std::collections::HashMap;

    use crate::buffer::identity::DisplayRegistry;
    use crate::buffer::projection;
    use forge_buffer::node::NodeKind;
    use transcript::EventKind;

    let expanded = detail.map(|detail| detail.expanded);
    let renderer = TranscriptRenderer::new(width)?;
    let mut entries = Vec::new();
    let mut display = DisplayRegistry::default();
    for entry in page.entries {
        let prompt = entry
            .prompt()
            .map(|body| DocumentTextBody::preview(connection, body, DocumentTextRole::Prompt))
            .transpose()?;
        match entry {
            SessionEntry::Notice {
                notice,
                has_summary,
            } => {
                entries.push(project_document_notice(
                    &notice,
                    has_summary,
                    width,
                    !entries.is_empty(),
                )?);
            }
            SessionEntry::Exchange {
                root,
                page,
                continued,
            } => {
                let exchange_id = root
                    .exchange_id
                    .as_deref()
                    .context("exchange page has no owning exchange")?;
                let owner = exchange::ExchangeOwner {
                    session_id: &root.owner,
                    exchange_id,
                };
                let managed_positions = if continued {
                    let mut positions = page.rows.iter().filter_map(|row| {
                        let event = &row.entry.introduction;
                        (event.kind == EventKind::Delegation).then_some(event.event_id)
                    });
                    positions
                        .next()
                        .map(|first| first..=positions.last().unwrap_or(first))
                } else {
                    Some(i64::MIN..=root.cutoff)
                };
                let managed = managed_positions
                    .map(|positions| {
                        managed::ManagedSection::read(connection, owner, root.cutoff, positions)
                    })
                    .transpose()?;
                let approvals = exchange::wait::approval_decisions(connection, owner, root.cutoff)?;
                let thread = crate::provider::ThreadOwner::root(&root.owner).thread_id();
                let opening = block_id(root.event.event_id);
                let has_prompt = prompt.is_some();
                let mut follow_up_time = page
                    .rows
                    .iter()
                    .map(|row| Ok(row.entry.introduction.follow_up()?.map(|(_, at)| at)))
                    .collect::<Result<Vec<_>>>()?
                    .into_iter()
                    .flatten()
                    .chain(page.following_follow_up_at_ms);
                let mut next_at = follow_up_time.next();
                let split = page.preceding_follow_up.is_some() || next_at.is_some();
                let initial_next_at = page
                    .preceding_follow_up
                    .as_ref()
                    .map(transcript::Event::follow_up)
                    .transpose()?
                    .flatten()
                    .map(|(_, at)| at)
                    .or(next_at);
                let mut exchange = match prompt {
                    Some(mut prompt) => {
                        prompt.access_label = turn::opening_access(
                            connection,
                            &root.owner,
                            exchange_id,
                            root.cutoff,
                            root.event.details.as_deref(),
                        )?;
                        retained_text(prompt, &renderer, opening, exchange_id, width)?
                    }
                    None => {
                        let mut header = renderer.literal(opening, "Exchange", 0)?;
                        header.metadata.transcript_exchange = Some(exchange_id.to_owned());
                        ProjectedEntry::retained_block(header, width, false)?
                    }
                };
                let mut fold_start = 0;
                if !continued && root.event.details.is_some() {
                    // The prompt owns a message node even when its entire body is loaded.
                    if has_prompt || split {
                        fold_start = exchange.entry.block.len();
                    }
                    exchange.retain_rows([retained_exchange_heading(
                        connection,
                        &root,
                        exchange_id,
                        width,
                        presentation,
                        initial_next_at,
                    )?]);
                }
                let mut follow_up = page
                    .preceding_follow_up
                    .as_ref()
                    .map(|event| {
                        retain_follow_up_opening(
                            connection,
                            &root,
                            event,
                            next_at,
                            &renderer,
                            width,
                            presentation,
                            &mut exchange,
                        )
                    })
                    .transpose()?;
                let mut first_activity_end = None;
                let mut response_tail = None;
                let mut last_response = None;
                let mut row_start = entries.len();
                let mut thought = None;
                let mut deferred_tools = false;
                let mut file_changes = Vec::new();
                let mut read_siblings = Vec::new();
                let mut rows = page.rows.into_iter().peekable();
                while let Some(row) = rows.next() {
                    let event = &row.entry.introduction;
                    if event.follow_up()?.is_some() {
                        retain_group(
                            &mut exchange,
                            entries.drain(row_start..),
                            std::mem::take(&mut file_changes),
                            thought,
                            width,
                            exchange_id,
                            detail,
                        )?;
                        exchange.retain_rows(read_siblings.drain(..));
                        if let Some(section) = follow_up.take() {
                            finish_follow_up(&mut exchange, section, response_tail.take())?;
                        } else {
                            first_activity_end =
                                Some(response_tail.take().unwrap_or(exchange.entry.block.len()));
                        }
                        next_at = follow_up_time.next();
                        follow_up = Some(retain_follow_up_opening(
                            connection,
                            &root,
                            event,
                            next_at,
                            &renderer,
                            width,
                            presentation,
                            &mut exchange,
                        )?);
                        row_start = entries.len();
                        thought = None;
                        deferred_tools = false;
                        last_response = None;
                        continue;
                    }
                    if matches!(row.text_role, Some(DocumentTextRole::Response)) {
                        last_response = Some(block_id(event.event_id));
                    }
                    let response = event.kind == EventKind::MessageOpened
                        && matches!(row.text_role, Some(DocumentTextRole::Response));
                    let group = match event.kind {
                        EventKind::CommentaryOpened => Some(event.event_id),
                        EventKind::ToolOpened => {
                            Some(row.group_event_id.unwrap_or(root.event.event_id))
                        }
                        EventKind::InstructionRead | EventKind::SkillRead => row.group_event_id,
                        EventKind::SteeringConfirmed
                        | EventKind::QuestionOpened
                        | EventKind::QuestionPositioned
                        | EventKind::PlanLifecycle
                        | EventKind::PlanAmendment
                        | EventKind::Delegation
                        | EventKind::ImplementationReport => None,
                        EventKind::MessageOpened if response => None,
                        _ => thought,
                    };
                    if group != thought {
                        retain_group(
                            &mut exchange,
                            entries.drain(row_start..),
                            std::mem::take(&mut file_changes),
                            thought,
                            width,
                            exchange_id,
                            detail,
                        )?;
                        exchange.retain_rows(read_siblings.drain(..));
                        row_start = entries.len();
                        thought = group;
                        deferred_tools = false;
                        if let Some(group) = group {
                            let label = if event.kind != EventKind::CommentaryOpened
                                && row.commentary_event_id.is_none()
                            {
                                "Considering initial steps"
                            } else {
                                "Thought"
                            };
                            let mut header = renderer.literal(
                                BlockId(format!("history-thought:{group}")),
                                label,
                                0,
                            )?;
                            header.metadata.transcript_exchange = Some(exchange_id.to_owned());
                            let mut heading = ProjectedEntry::retained_block(header, width, false)?;
                            if expanded
                                .is_some_and(|expanded| !group_expanded(expanded, "thought", group))
                            {
                                let id = heading.entry.block[0].id.clone();
                                heading
                                    .entry
                                    .block
                                    .push(summary::deferred_block(&id, exchange_id));
                            }
                            entries.push(heading);
                        }
                    }
                    if response && response_tail.is_none() {
                        response_tail =
                            Some(exchange.entry.block.len() + entries.len() - row_start);
                    } else if !response {
                        response_tail = None;
                    }
                    if let Some(expanded) = expanded
                        && let Some(group) = thought
                        && !matches!(
                            event.kind,
                            EventKind::InstructionRead | EventKind::SkillRead
                        )
                        && !group_expanded(expanded, "thought", group)
                    {
                        continue;
                    }
                    let is_tool = event.kind == EventKind::ToolOpened;
                    let file_change = detail.is_some()
                        && is_tool
                        && retained_tool_kind(event)? == crate::turn::ToolKind::FileChange;
                    if let (Some(expanded), Some(group)) = (expanded, thought)
                        && is_tool
                        && !file_change
                        && !group_expanded(expanded, "tools", group)
                    {
                        if !deferred_tools {
                            let id = BlockId(format!("history-tools:{group}"));
                            let placeholder = ProjectedEntry::retained_block(
                                summary::deferred_block(&id, exchange_id),
                                width,
                                false,
                            )?;
                            entries.push(ProjectedEntry::retained_tool_group(
                                width,
                                exchange_id,
                                group,
                                [placeholder],
                            )?);
                            deferred_tools = true;
                        }
                        continue;
                    }
                    let (mut block, prompt) = match row.entry.introduction.kind {
                        EventKind::ToolOpened => {
                            let call_id = crate::buffer::identity::DisplayId::indexed(
                                row.entry.introduction.event_id,
                            );
                            let opening = decode::<tool::ToolOpening>(event)?;
                            let turn_id = event
                                .turn_id
                                .as_deref()
                                .context("tool event has no turn ID")?;
                            let item_id = event
                                .item_id
                                .as_deref()
                                .context("tool event has no item ID")?;
                            let timeout =
                                tool::timeout::for_item(connection, owner, item_id, root.cutoff)?;
                            let native_turn = if approvals.is_empty() {
                                None
                            } else {
                                connection.prepare_cached(
                                    "SELECT json_extract(details, '$.native_turn_id') FROM session_event
                                     WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3
                                       AND kind = 'turn_resolved' AND event_id <= ?4",
                                )?.query_row(params![root.owner, exchange_id, turn_id, root.cutoff], |row| row.get::<_, String>(0))
                                    .optional()?
                            };
                            let approvals = approvals.iter().filter(|approval| {
                                tool_outcome::matches_item(
                                    approval,
                                    &thread,
                                    native_turn.as_deref().unwrap_or(turn_id),
                                    opening.native_item_id.as_str(),
                                )
                            });
                            let denied = approvals.clone().any(|approval| {
                                use crate::provider::{PermissionApprovalEvent, PermissionDecision};
                                matches!(approval, PermissionApprovalEvent::Resolved(approval)
                                    if approval.targets.iter().any(|target| matches!(
                                        target.decision, PermissionDecision::Deny { .. } | PermissionDecision::TimedOut
                                    )))
                            });
                            let (call, outcome) = row.tool_call(
                                &opening,
                                timeout.as_ref(),
                                approvals.clone().find_map(tool_outcome::approval_line),
                                denied,
                            )?;
                            if opening.kind == crate::turn::ToolKind::FileChange
                                && call.state() == ToolState::Completed
                            {
                                let tool = tool::ToolOwner {
                                    turn: turn::TurnOwner {
                                        session_id: &root.owner,
                                        exchange_id,
                                        turn_id,
                                    },
                                    item_id,
                                };
                                if let Some((summary, source)) = tool::changes::display(
                                    connection,
                                    tool,
                                    session_id,
                                    event.event_id,
                                )? {
                                    let entry = ProjectedEntry::retained_file_changes(
                                        width,
                                        exchange_id,
                                        call_id,
                                        summary,
                                        source,
                                    )?;
                                    if file_change {
                                        file_changes.push(RetainedFileChange {
                                            entry,
                                            state: call.state(),
                                            failed: call.failed,
                                        });
                                    } else {
                                        entries.push(entry);
                                    }
                                    continue;
                                }
                            }
                            let output = match call.state() {
                                ToolState::Denied => crate::buffer::tool::ToolOutputView::new(
                                    call_id,
                                    outcome.as_deref().unwrap_or("Permission denied"),
                                ),
                                _ => crate::buffer::tool::ToolOutputView::indexed(
                                    history_root,
                                    session_id,
                                    event.event_id,
                                ),
                            };
                            let entry = ProjectedEntry::retained_tool(
                                width,
                                exchange_id,
                                call_id,
                                &call,
                                output,
                                outcome,
                            )?;
                            if file_change {
                                file_changes.push(RetainedFileChange {
                                    entry,
                                    state: call.state(),
                                    failed: call.failed,
                                });
                            } else {
                                entries.push(entry);
                            }
                            if let Some(timeout) = timeout
                                && detail.is_none()
                            {
                                entries.push(tool_notice(
                                    &renderer,
                                    width,
                                    exchange_id,
                                    BlockId(format!("history-tool-timeout:{}", event.event_id)),
                                    &tool_outcome::timeout_notice_for(Some(&call), &timeout),
                                )?);
                            }
                            for approval in approvals {
                                use crate::provider::{
                                    PermissionApprovalEvent, PermissionDecision,
                                };
                                let PermissionApprovalEvent::Resolved(approval) = approval else {
                                    continue;
                                };
                                if !approval.targets.iter().any(|target| {
                                    matches!(target.decision, PermissionDecision::TimedOut)
                                }) {
                                    continue;
                                }
                                let action = opening
                                    .runtime
                                    .as_ref()
                                    .map(|runtime| {
                                        crate::provider::approval_timeout::execution_display(
                                            &runtime.execution,
                                        )
                                    })
                                    .transpose()?
                                    .unwrap_or_default();
                                entries.push(tool_notice(
                                    &renderer, width, exchange_id,
                                    BlockId(format!("history-approval-timeout:{}", approval.request_id.as_str())),
                                    &format!(
                                        "◇ An approval timed out\nRequest\n  {}\n\nAction{action}\n\n{}",
                                        call.title, crate::provider::approval_timeout::TIMEOUT_OUTCOME,
                                    ),
                                )?);
                            }
                            continue;
                        }
                        EventKind::InstructionRead | EventKind::SkillRead => {
                            let read = retained_read(exchange_id, event, width, &mut display)?;
                            if thought.is_some() {
                                read_siblings.push(read);
                            } else {
                                entries.push(read);
                            }
                            continue;
                        }
                        EventKind::Delegation => {
                            let section = managed
                                .as_ref()
                                .context("indexed spawn has no assignment section")?;
                            entries.push(section.spawn(event.event_id, width, &mut display)?);
                            continue;
                        }
                        EventKind::MessageOpened
                        | EventKind::CommentaryOpened
                        | EventKind::SteeringConfirmed
                        | EventKind::SteeringUnconfirmed
                        | EventKind::SteeringAdopted => {
                            let Some(body) = row.body() else {
                                continue;
                            };
                            let role = row.text_role()?;
                            let body = match detail.and_then(|scope| scope.latest) {
                                Some(latest)
                                    if latest.id == exchange_id
                                        && latest.session_id == root.owner =>
                                {
                                    row.preview_resident(connection, body, role, latest)?
                                }
                                _ => DocumentTextBody::preview(connection, body, role)?,
                            };
                            let id = if detail.is_some() {
                                authored_message_id(event)
                            } else {
                                block_id(event.event_id)
                            };
                            entries.push(retained_text(body, &renderer, id, exchange_id, width)?);
                            continue;
                        }
                        EventKind::QuestionOpened | EventKind::QuestionPositioned => {
                            let first = retained_question(connection, &root, event)?;
                            let identity = block_id(first.opening);
                            if detail.is_some() && !first.answers.is_empty() {
                                let position = event.position()?;
                                let mut answers = first.answers;
                                while let Some(next) =
                                    rows.peek().map(|row| &row.entry.introduction)
                                    && matches!(
                                        next.kind,
                                        EventKind::QuestionOpened | EventKind::QuestionPositioned
                                    )
                                    && (next.kind == EventKind::QuestionOpened
                                        && event.kind == EventKind::QuestionOpened
                                        || next.position()?.event_id == position.event_id)
                                {
                                    let next = retained_question(connection, &root, next)?;
                                    if next.answers.is_empty() {
                                        break;
                                    }
                                    answers.extend(next.answers);
                                    rows.next();
                                }
                                entries.push(ProjectedEntry::retained_answered_questions(
                                    width,
                                    exchange_id,
                                    identity,
                                    &answers,
                                )?);
                                continue;
                            }
                            entries.push(projection::project(
                                projection::ProjectionSource::RetainedQuestion {
                                    identity: &identity.0,
                                    exchange_id,
                                    question: &first.question,
                                    answer: first.answer.as_deref(),
                                },
                                width,
                                0,
                                !entries.is_empty(),
                                &HashMap::new(),
                                &HashMap::new(),
                                &mut display,
                            )?);
                            continue;
                        }
                        EventKind::PlanLifecycle | EventKind::PlanAmendment => {
                            let (plan_event, nodes) =
                                retained_plan_submission(connection, exchange_id, event)?;
                            entries.push(projection::project(
                                projection::ProjectionSource::RetainedPlanSubmission {
                                    exchange_id,
                                    resolution: nodes.resolution.as_ref(),
                                    artifact: Some(&nodes.artifact),
                                    event: &plan_event,
                                },
                                width,
                                0,
                                false,
                                &HashMap::new(),
                                &HashMap::new(),
                                &mut display,
                            )?);
                            continue;
                        }
                        EventKind::CheckStarted | EventKind::CheckFinished => (
                            retained_check(
                                connection,
                                &renderer,
                                &root.owner,
                                exchange_id,
                                &row.entry.introduction,
                            )?,
                            false,
                        ),
                        EventKind::ImplementationReport => {
                            let reference: crate::plan::implementation_report::ImplementationReportRef =
                                decode(event)?;
                            let id =
                                format!("history-event:{}:implementation-report", event.event_id);
                            let mut block = renderer.literal(
                                BlockId(id.clone()),
                                &format!("▸ {}", reference.summary()),
                                0,
                            )?;
                            block.metadata.transcript_exchange = Some(exchange_id.to_owned());
                            let mut entry = ProjectedEntry::retained_block(block, width, false)?;
                            retain_indexed_summary(&mut entry, &id)?;
                            entries.push(entry);
                            continue;
                        }
                        EventKind::CompactionStarted
                        | EventKind::CompactionFinished
                        | EventKind::TaskTimeline => {
                            if let Some(notice) = project_notice(root.owner.clone(), &row.entry)? {
                                let mut projected = projection::project(
                                    &notice,
                                    width,
                                    0,
                                    false,
                                    &HashMap::new(),
                                    &HashMap::new(),
                                    &mut display,
                                )?;
                                if matches!(
                                    event.kind,
                                    EventKind::CompactionStarted | EventKind::CompactionFinished
                                ) && row.body().is_some()
                                {
                                    retain_indexed_summary(&mut projected, &notice.id())?;
                                }
                                for block in &mut projected.entry.block {
                                    block.metadata.transcript_exchange =
                                        Some(exchange_id.to_owned());
                                }
                                entries.push(projected);
                            }
                            continue;
                        }
                        _ => continue,
                    };
                    block.metadata.transcript_exchange = Some(exchange_id.to_owned());
                    entries.push(ProjectedEntry::retained_block(block, width, prompt)?);
                }
                retain_group(
                    &mut exchange,
                    entries.drain(row_start..),
                    file_changes,
                    thought,
                    width,
                    exchange_id,
                    detail,
                )?;
                exchange.retain_rows(read_siblings);
                if !continued
                    && let Some(checklist) =
                        super::checklist::visible(connection, owner, root.cutoff)?
                {
                    let section = follow_up
                        .as_ref()
                        .map_or(exchange_id, |section| section.id.as_str());
                    let finished = match follow_up.as_ref() {
                        Some(section) => section.finished,
                        None => retained_section_phase(
                            connection,
                            &root,
                            exchange_id,
                            presentation,
                            None,
                            None,
                        )?
                        .0
                        .completed_at_ms()
                        .is_some(),
                    };
                    let blocks = &mut exchange.entry.block;
                    let order = last_response
                        .as_ref()
                        .and_then(|id| blocks.iter().position(|block| &block.id == id))
                        .unwrap_or(blocks.len());
                    let checklist = projection::retained_checklist_blocks(
                        &checklist, section, finished, order, width,
                    )?;
                    if let Some(tail) = response_tail.as_mut().filter(|tail| order <= **tail) {
                        *tail += checklist.len();
                    }
                    blocks.splice(order..order, checklist);
                }
                if !continued
                    && let Some(section) = &managed
                    && let Some(summary) =
                        section.summary(connection, owner, &root, width, &mut display)?
                {
                    exchange.retain_rows([summary]);
                }
                if !continued
                    && let Some((summary, source)) =
                        super::checkpoint::visible_edits(connection, owner, root.cutoff)?
                {
                    use super::checkpoint::EditsSummary;
                    match summary {
                        EditsSummary::Compared { files: 0, .. } => {}
                        EditsSummary::Compared {
                            files,
                            additions,
                            deletions,
                        } => {
                            let stats = forge_diff::patch::PatchStats {
                                file_count: files,
                                additions,
                                deletions,
                            };
                            exchange.retain_rows([ProjectedEntry::retained_edits(
                                width,
                                exchange_id,
                                stats,
                                source,
                            )?]);
                        }
                        EditsSummary::Unavailable { reason } => {
                            let mut block = renderer.literal(
                                BlockId(format!("{exchange_id}:results:changes")),
                                &format!("◇ Edits unavailable: {reason}"),
                                0,
                            )?;
                            block.metadata.transcript_exchange = Some(exchange_id.to_owned());
                            exchange.retain_rows([ProjectedEntry::retained_block(
                                block, width, false,
                            )?]);
                        }
                    }
                }
                if let Some(section) = follow_up {
                    first_activity_end.get_or_insert(section.first);
                    finish_follow_up(&mut exchange, section, response_tail)?;
                } else {
                    first_activity_end
                        .get_or_insert(response_tail.unwrap_or(exchange.entry.block.len()));
                }
                if split {
                    for block in &mut exchange.entry.block {
                        block
                            .metadata
                            .transcript_exchange
                            .get_or_insert_with(|| exchange_id.to_owned());
                    }
                }
                if continued {
                    exchange.entry.block.remove(0);
                    if detail.is_some() {
                        exchange.nest_retained(0)?;
                    }
                } else {
                    if let Some(end) = first_activity_end.filter(|end| *end > fold_start + 1) {
                        ProjectedEntry::retained_fold(
                            &mut exchange.entry.block[..end],
                            fold_start,
                            NodeKind::Exchange,
                        )?;
                    }
                    if root.event.details.is_some() && initial_next_at.is_some() {
                        finish_activity_heading(&mut exchange.entry.block[fold_start], true);
                    }
                }
                if !exchange.entry.block.is_empty() {
                    entries.push(exchange);
                }
            }
        }
    }
    Ok(DocumentPage {
        entries,
        #[cfg(test)]
        next: page.next.map(DocumentCursor),
        history_root: history_root.to_path_buf(),
    })
}

fn group_expanded(expanded: &HashSet<FoldId>, kind: &str, event_id: i64) -> bool {
    expanded.contains(&FoldId(format!("history-{kind}:{event_id}")))
}

fn retained_tool_kind(event: &transcript::Event) -> Result<crate::turn::ToolKind> {
    #[derive(Deserialize)]
    struct OpeningKind {
        kind: crate::turn::ToolKind,
    }
    Ok(decode::<OpeningKind>(event)?.kind)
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

fn native_tool_opening(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
    turn_id: &str,
    native_item: &str,
) -> Result<Option<i64>> {
    let source: Option<(i64, String)> = connection
        .prepare_cached(
            "SELECT event_id, kind FROM session_event
         WHERE session_id = ?1 AND exchange_id = ?2 AND turn_id = ?3
           AND json_extract(details, '$.native_item_id') = ?4
           AND kind IN ('message_opened', 'commentary_opened', 'tool_opened')",
        )?
        .query_row(
            params![session_id, exchange_id, turn_id, native_item],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )
        .optional()?;
    Ok(source
        .filter(|(_, kind)| kind == "tool_opened")
        .map(|(event_id, _)| event_id))
}

fn tool_notice(
    renderer: &TranscriptRenderer<'_>,
    width: &WidthProfile,
    exchange_id: &str,
    id: BlockId,
    text: &str,
) -> Result<ProjectedEntry> {
    let mut block = renderer.literal(id, text, 0)?;
    block.metadata.transcript_exchange = Some(exchange_id.to_owned());
    ProjectedEntry::retained_block(block, width, false)
}

fn retained_read(
    exchange_id: &str,
    event: &transcript::Event,
    width: &WidthProfile,
    display: &mut crate::buffer::identity::DisplayRegistry,
) -> Result<ProjectedEntry> {
    use crate::buffer::projection::{self, ProjectionSource, ReadRow};
    use std::collections::HashMap;

    let id = event
        .item_id
        .as_deref()
        .context("indexed read has no source identity")?;
    let details = event
        .details
        .as_deref()
        .context("indexed read has no file metadata")?;
    let mut project = |read| {
        projection::project(
            ProjectionSource::RetainedRead {
                exchange_id,
                id,
                read,
            },
            width,
            0,
            false,
            &HashMap::new(),
            &HashMap::new(),
            display,
        )
    };
    match event.kind {
        transcript::EventKind::InstructionRead => {
            project(ReadRow::Instruction(&crate::codec::from_str(details)?))
        }
        transcript::EventKind::SkillRead => {
            project(ReadRow::Skill(&crate::codec::from_str(details)?))
        }
        _ => anyhow::bail!("invalid indexed read introduction"),
    }
}

fn retained_text(
    body: DocumentTextBody,
    renderer: &TranscriptRenderer<'_>,
    id: BlockId,
    exchange_id: &str,
    width: &WidthProfile,
) -> Result<ProjectedEntry> {
    use crate::buffer::projection::MarkdownRole;
    use forge_buffer::identity::FoldId;
    use forge_buffer::node::{NodeDisplay, NodeKind, NodeLifecycle, NodeState};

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
        DocumentTextRole::Prompt | DocumentTextRole::UnconfirmedPrompt => {
            let mut block = if matches!(body.role, DocumentTextRole::UnconfirmedPrompt) {
                renderer.unconfirmed_prompt(id.clone(), text)?
            } else {
                renderer.prompt_with_access(id.clone(), text, body.access_label.as_deref())?
            };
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

fn implementation_report_markdown(
    report: &crate::plan::implementation_report::ImplementationReport,
) -> String {
    use std::fmt::Write as _;

    let mut text = format!(
        "Original revision {} · accepted revision {}\n",
        report.original_revision, report.accepted_revision,
    );
    for revision in &report.revisions {
        let _ = writeln!(
            text,
            "- Revision {} ({}): {}",
            revision.revision, revision.approval, revision.reason
        );
    }
    for file in &report.file {
        let _ = writeln!(text, "\n### {}", file.path);
        for detail in &file.contract {
            let _ = writeln!(text, "- Contract: {detail}");
        }
        for helper in &file.internal {
            let _ = writeln!(text, "- Internal addition: `{helper}`");
        }
    }
    for unavailable in &report.unavailable {
        let _ = writeln!(text, "\nUnavailable: {unavailable}");
    }
    text
}

fn retained_plan_submission(
    connection: &Connection,
    exchange_id: &str,
    event: &transcript::Event,
) -> Result<(
    crate::plan::ExchangePlanEvent,
    crate::exchange::PlanSubmissionNodes,
)> {
    let stream = event
        .stream_id
        .as_deref()
        .context("plan submission has no node stream")?;
    let (anchored, nodes) = if event.kind == transcript::EventKind::PlanAmendment {
        let details: super::plan::AmendmentEvent = decode(event)?;
        (
            crate::timeline::execution_event(&details.execution_id, details.lifecycle),
            crate::exchange::PlanSubmissionNodes {
                resolution: None,
                artifact: super::plan::read_amendment_artifact(connection, stream)?,
            },
        )
    } else {
        (
            crate::timeline::lifecycle_event(decode(event)?, ""),
            super::plan::read_submission_nodes(connection, stream)?,
        )
    };
    let (anchored_exchange, plan_event) =
        anchored.context("plan submission has no exchange anchor")?;
    ensure!(
        anchored_exchange == exchange_id,
        "plan submission has a mismatched exchange anchor"
    );
    Ok((plan_event, nodes))
}

fn retained_exchange_heading(
    connection: &Connection,
    root: &transcript::Root,
    exchange_id: &str,
    width: &WidthProfile,
    presentation: HistoryPresentation,
    next_at_ms: Option<i64>,
) -> Result<ProjectedEntry> {
    let (phase, elapsed) = retained_section_phase(
        connection,
        root,
        exchange_id,
        presentation,
        None,
        next_at_ms,
    )?;
    let id = BlockId(format!("history-event:{}:activity", root.event.event_id));
    let mut heading =
        crate::buffer::projection::retained_exchange_heading(width, id, &phase, elapsed, None)?;
    heading.metadata.transcript_exchange = Some(exchange_id.to_owned());
    ProjectedEntry::retained_block(heading, width, false)
}

#[allow(clippy::too_many_arguments)]
fn retain_follow_up_opening(
    connection: &Connection,
    root: &transcript::Root,
    event: &transcript::Event,
    next_at_ms: Option<i64>,
    renderer: &TranscriptRenderer<'_>,
    width: &WidthProfile,
    presentation: HistoryPresentation,
    exchange: &mut ProjectedEntry,
) -> Result<RetainedFollowUp> {
    let exchange_id = root
        .exchange_id
        .as_deref()
        .context("follow-up has no owning exchange")?;
    let (prompt_id, at_ms) = event
        .follow_up()?
        .context("follow-up opening has no accepted prompt")?;
    let id = format!("{exchange_id}:follow-up:{prompt_id}");
    let first = exchange.entry.block.len();
    let stream_id = event
        .stream_id
        .as_deref()
        .context("follow-up has no authored stream")?;
    let mut body = DocumentTextBody::preview(
        connection,
        Body {
            stream_id,
            byte_end: None,
        },
        DocumentTextRole::Prompt,
    )?;
    if let Some(turn_id) = event.turn_id.as_deref() {
        let turn = turn::TurnOwner {
            session_id: &root.owner,
            exchange_id,
            turn_id,
        };
        body.access_label = turn
            .timing_through(connection, root.cutoff)?
            .and_then(|(_, timing)| timing.access_label);
    }
    let mut prompt = retained_text(body, renderer, BlockId(format!("{id}:prompt")), &id, width)?;
    prompt.entry.block[0].metadata.prompt_input_id = Some(prompt_id.to_owned());
    exchange.retain_rows([prompt]);

    let activity = exchange.entry.block.len();
    let (phase, elapsed) = retained_section_phase(
        connection,
        root,
        exchange_id,
        presentation,
        Some(at_ms),
        next_at_ms,
    )?;
    let finished = phase.completed_at_ms().is_some();
    let heading = crate::buffer::projection::retained_exchange_heading(
        width,
        BlockId(format!("{id}:exchange")),
        &phase,
        elapsed,
        None,
    )?;
    exchange.retain_rows([ProjectedEntry::retained_block(heading, width, false)?]);
    Ok(RetainedFollowUp {
        id,
        first,
        activity,
        finished,
    })
}

fn finish_follow_up(
    exchange: &mut ProjectedEntry,
    section: RetainedFollowUp,
    response_tail: Option<usize>,
) -> Result<()> {
    use forge_buffer::node::NodeKind;

    let blocks = &mut exchange.entry.block;
    for block in &mut blocks[section.first..] {
        block.metadata.transcript_exchange = Some(section.id.clone());
    }
    let end = response_tail.unwrap_or(blocks.len());
    if end > section.activity + 1 {
        ProjectedEntry::retained_fold(
            &mut blocks[section.first..end],
            section.activity - section.first,
            NodeKind::Exchange,
        )?;
    }
    finish_activity_heading(&mut blocks[section.activity], section.finished);
    Ok(())
}

fn finish_activity_heading(heading: &mut BufferBlock, finished: bool) {
    use forge_buffer::{
        identity::FoldId,
        node::{NodeDisplay, NodeKind, NodeLifecycle, NodeState},
    };

    let node = heading.metadata.node.get_or_insert_with(|| {
        NodeState::new(
            FoldId(heading.id.0.clone()),
            NodeKind::Exchange,
            NodeDisplay::Full,
        )
    });
    if finished {
        node.lifecycle = NodeLifecycle::Settled;
        node.default_display = NodeDisplay::Heading;
        node.display = NodeDisplay::Heading;
        for fold in &mut heading.metadata.fold {
            fold.closed = true;
        }
    } else {
        node.lifecycle = NodeLifecycle::Live;
    }
}

fn retained_section_phase(
    connection: &Connection,
    root: &transcript::Root,
    exchange_id: &str,
    presentation: HistoryPresentation,
    opened_at_ms: Option<i64>,
    next_at_ms: Option<i64>,
) -> Result<(crate::exchange::ExchangePhase, Option<u64>)> {
    use crate::exchange::{ExchangeOutcome, ExchangeState};

    let owner = exchange::ExchangeOwner {
        session_id: &root.owner,
        exchange_id,
    };
    let opening: exchange::Opening = decode(&root.event)?;
    let mut phase = owner.phase_through(connection, root.cutoff, &opening)?;
    let clock = exchange::runtime::clock_observation(connection, owner, root.cutoff)?;
    if let Some(next) = next_at_ms {
        phase.complete(ExchangeOutcome::Complete, next);
    }
    let preview_outcome = if matches!(presentation, HistoryPresentation::DetachedPreview)
        && root.cutoff == i64::MAX
    {
        match phase.state() {
            ExchangeState::Running
                if check::outstanding(connection, owner)?.is_empty()
                    && !exchange::hydrate::has_required_question(
                        connection,
                        owner,
                        root.cutoff,
                    )? =>
            {
                Some(
                    if clock
                        .as_ref()
                        .is_some_and(|clock| clock.cancellation_requested)
                    {
                        ExchangeOutcome::Cancelled
                    } else {
                        ExchangeOutcome::Interrupted
                    },
                )
            }
            ExchangeState::Finalizing => phase.outcome(),
            _ => None,
        }
    } else {
        None
    };
    if let Some(outcome) = preview_outcome {
        phase.complete(outcome, root.event.occurred_at_ms);
    }
    let elapsed = if opened_at_ms.is_some() || next_at_ms.is_some() {
        phase.completed_at_ms().and_then(|end| {
            u64::try_from(end.saturating_sub(opened_at_ms.unwrap_or(root.event.occurred_at_ms)))
                .ok()
        })
    } else if preview_outcome.is_some() {
        clock.map(|clock| clock.observed_elapsed_ms())
    } else {
        clock.map(|clock| clock.clock.duration_ms())
    };
    Ok((phase, elapsed))
}

fn retain_group(
    exchange: &mut ProjectedEntry,
    mut rows: impl Iterator<Item = ProjectedEntry>,
    file_changes: Vec<RetainedFileChange>,
    thought: Option<i64>,
    width: &WidthProfile,
    exchange_id: &str,
    detail: Option<DetailScope<'_>>,
) -> Result<()> {
    if let Some(thought) = thought {
        let mut group = rows.next().context("indexed thought lost its heading")?;
        let mut rows: Vec<_> = rows.collect();
        let is_tool = ProjectedEntry::retains_tool;
        if let Some(first) = rows.iter().position(is_tool) {
            let end = rows.iter().rposition(is_tool).unwrap_or(first) + 1;
            group.retain_rows(rows.drain(..first));
            group.retain_rows([ProjectedEntry::retained_tool_group(
                width,
                exchange_id,
                thought,
                rows.drain(..end - first),
            )?]);
        }
        group.retain_rows(rows);
        if !file_changes.is_empty() {
            group.retain_rows([ProjectedEntry::retained_file_change_group(
                width,
                exchange_id,
                thought,
                file_changes,
            )?]);
        }
        if group.entry.block.len() > 1 {
            if detail.is_some() {
                group.nest_retained(1)?;
            }
            ProjectedEntry::retained_fold(
                &mut group.entry.block,
                0,
                forge_buffer::node::NodeKind::Thought,
            )?;
        }
        exchange.retain_rows([group]);
    } else {
        exchange.retain_rows(rows);
    }
    Ok(())
}

struct RetainedQuestion {
    opening: i64,
    question: crate::plan::PlanQuestionSet,
    answer: Option<String>,
    answers: Vec<crate::buffer::projection::RetainedQuestionAnswer>,
}

fn retained_question(
    connection: &Connection,
    root: &transcript::Root,
    event: &transcript::Event,
) -> Result<RetainedQuestion> {
    use crate::question::{QuestionAnswer, QuestionResolution};

    let id = crate::question::QuestionId::try_from(
        event
            .item_id
            .clone()
            .context("question event has no item identity")?,
    )?;
    let current = question::get(connection, &root.owner, &id, root.cutoff)?
        .context("question opening has no visible question")?;
    let (answered, has_own_opening) = match &current.resolution {
        QuestionResolution::Answered { message_id, .. } => (
            true,
            answer_opens_another_exchange(connection, root, &current, message_id)?,
        ),
        QuestionResolution::Pending
        | QuestionResolution::Dismissed
        | QuestionResolution::Withdrawn { .. }
        | QuestionResolution::Retired { .. } => (false, false),
    };
    let answer = match current.resolution {
        QuestionResolution::Pending => None,
        QuestionResolution::Answered {
            answer: QuestionAnswer::Other { text },
            ..
        } => Some(text),
        QuestionResolution::Answered {
            answer:
                QuestionAnswer::Selected {
                    option_id,
                    feedback,
                },
            ..
        } => current
            .content
            .options
            .iter()
            .find(|option| option.id == option_id)
            .map(|option| match feedback {
                Some(feedback) => format!("{}: {feedback}", option.label),
                None => option.label.clone(),
            }),
        QuestionResolution::Dismissed => Some("Dismissed".into()),
        QuestionResolution::Withdrawn { reason } | QuestionResolution::Retired { reason } => {
            Some(reason)
        }
    }
    .filter(|_| !has_own_opening);
    if let Some(elicitation) =
        question::interaction::visible(connection, &root.owner, &id, root.cutoff)?
    {
        let answers = elicitation
            .question_set
            .questions
            .iter()
            .filter(|_| !has_own_opening)
            .filter_map(|question| {
                let answer = elicitation
                    .answer
                    .iter()
                    .find(|answer| answer.question_id == question.id)?;
                Some(crate::buffer::projection::RetainedQuestionAnswer {
                    question_set: elicitation.question_set.id.clone(),
                    question: question.clone(),
                    answer: plan_question_answer(&answer.response),
                })
            })
            .collect();
        return Ok(RetainedQuestion {
            opening: current.opening_event_id,
            question: elicitation.question_set,
            answer,
            answers,
        });
    }
    let id = String::from(id);
    let question = crate::plan::PlanQuestionSet {
        id: id.clone(),
        questions: vec![crate::plan::PlanQuestion {
            id,
            header: current.content.header,
            question: current.content.question,
            options: current
                .content
                .options
                .into_iter()
                .map(|option| crate::plan::PlanQuestionOption {
                    recommended: option.recommended,
                    label: option.label,
                    description: option.description,
                })
                .collect(),
            allow_freeform: true,
        }],
    };
    let answers = answer
        .as_ref()
        .filter(|_| answered)
        .map(|answer| crate::buffer::projection::RetainedQuestionAnswer {
            question_set: question.id.clone(),
            question: question.questions[0].clone(),
            answer: answer.clone(),
        })
        .into_iter()
        .collect();
    Ok(RetainedQuestion {
        opening: current.opening_event_id,
        question,
        answer,
        answers,
    })
}

fn answer_opens_another_exchange(
    connection: &Connection,
    root: &transcript::Root,
    question: &question::CurrentQuestion,
    message_id: &str,
) -> Result<bool> {
    // A recovered answer uses its original message ID. A grouped delivery has
    // its own ID in the prepared outbox entry from the answer's transaction.
    let grouped_delivery: Option<String> = connection
        .prepare_cached(
            "SELECT json_extract(prepared.details, '$.delivery.id')
         FROM session_event AS answered
         JOIN session_event AS prepared ON prepared.event_id > answered.event_id
           AND prepared.event_id < (
             SELECT event_id FROM session_event
             WHERE event_id > answered.event_id AND event_id <= ?3
               AND session_id = ?1 AND kind = 'question_commit'
             ORDER BY event_id LIMIT 1
           )
         WHERE answered.event_id = ?2
           AND json_extract(answered.details, '$.batch_id') GLOB 'question-revision:*'
           AND prepared.session_id = ?1 AND prepared.kind = 'question_runtime_fact'
           AND json_extract(prepared.details, '$.kind') = 'delivery_prepared'
           AND (
             (json_extract(prepared.details, '$.delivery.reply.question_id') = ?4
               AND json_extract(prepared.details, '$.delivery.reply.message_id') = ?5)
             OR EXISTS (
               SELECT 1 FROM json_each(prepared.details, '$.delivery.additional_replies') AS reply
               WHERE json_extract(reply.value, '$.question_id') = ?4
                 AND json_extract(reply.value, '$.message_id') = ?5
             )
           )",
        )?
        .query_row(
            params![
                root.owner,
                question.latest_event_id,
                root.cutoff,
                question.id.as_str(),
                message_id
            ],
            |row| row.get(0),
        )
        .optional()?;
    Ok(connection.prepare_cached(
        "SELECT EXISTS (
           SELECT 1 FROM session_event AS attached
           JOIN session_event AS opening ON opening.exchange_id = attached.exchange_id
             AND opening.kind = 'exchange_opened'
           WHERE attached.session_id = ?1 AND attached.kind = 'exchange_generated_input'
             AND attached.item_id IN (?5, ?6) AND attached.exchange_id != ?4
             AND attached.event_id <= ?3 AND opening.event_id > ?2
             AND EXISTS (
               SELECT 1 FROM json_each(opening.details, '$.input.content.responses') AS response
               WHERE json_extract(response.value, '$.reply.question_id') = ?7
                 AND json_extract(response.value, '$.reply.message_id') = ?5
             )
             AND NOT EXISTS (
               SELECT 1 FROM session_event AS retracted
               WHERE retracted.exchange_id = attached.exchange_id AND retracted.kind = 'exchange_retracted'
                 AND retracted.event_id <= ?3
             )
             AND NOT EXISTS (
               SELECT 1 FROM session_event AS rolled_back
               WHERE rolled_back.exchange_id = attached.exchange_id AND rolled_back.kind = 'exchange_rolled_back'
                 AND rolled_back.event_id <= ?3
             )
         )",
    )?.query_row(
        params![root.owner, question.latest_event_id, root.cutoff, question.exchange_id, message_id,
            grouped_delivery, question.id.as_str()],
        |row| row.get(0),
    )?)
}

fn plan_question_answer(response: &crate::plan::PlanQuestionResponse) -> String {
    use crate::plan::PlanQuestionResponse;
    match response {
        PlanQuestionResponse::Selected {
            option,
            feedback: Some(feedback),
        } => format!("{option} — {feedback}"),
        PlanQuestionResponse::Selected {
            option,
            feedback: None,
        } => option.clone(),
        PlanQuestionResponse::Other { text } => text.clone(),
        PlanQuestionResponse::Skipped => "Skipped".into(),
    }
}

fn retained_check(
    connection: &Connection,
    renderer: &TranscriptRenderer<'_>,
    owner: &str,
    exchange_id: &str,
    event: &transcript::Event,
) -> Result<BufferBlock> {
    let run = check::CheckOwner {
        exchange: exchange::ExchangeOwner {
            session_id: owner,
            exchange_id,
        },
        check_id: event
            .item_id
            .as_deref()
            .context("check event has no item identity")?,
    };
    let record = run
        .current(connection)?
        .context("check event has no admitted run")?;
    let label = if event.kind == transcript::EventKind::CheckFinished {
        let finish: check::CheckFinish = decode(event)?;
        format!("Check {} · {}", record.name, check_outcome(finish.outcome))
    } else {
        format!("Check {} started", record.name)
    };
    renderer.literal(block_id(event.event_id), &label, 0)
}

fn check_outcome(outcome: crate::checks::CheckState) -> &'static str {
    use crate::checks::CheckState;

    match outcome {
        CheckState::Pending => "pending",
        CheckState::Running => "running",
        CheckState::Passed => "passed",
        CheckState::Failed => "failed",
        CheckState::Blocked => "blocked",
        CheckState::Interrupted => "interrupted",
        CheckState::Skipped => "skipped",
        CheckState::ConfigurationError => "configuration error",
        CheckState::ExecutionError => "execution error",
        CheckState::Stale => "stale",
        CheckState::Stopped => "stopped",
    }
}

/// A source range selected by an event in the caller's read snapshot.
#[derive(Debug)]
pub(super) struct Body<'entry> {
    stream_id: &'entry str,
    byte_end: Option<usize>,
}

/// Placement and render inputs for a bounded page of exchange entries.
pub(super) struct ExchangePage {
    /// Entries in physical transcript order, oldest first.
    pub(super) rows: Vec<Row>,
    /// Grouping context when the page starts within prior activity.
    pub(super) preceding_boundary: Option<transcript::Event>,
    preceding_follow_up: Option<transcript::Event>,
    following_follow_up_at_ms: Option<i64>,
    /// Exclusive cursor for the next page of earlier introductions.
    pub(super) next_before_event_id: Option<transcript::SourcePosition>,
}

/// A bounded session page ready for the existing transcript renderers.
pub(super) struct SessionPage {
    /// Session entries in chronological presentation order.
    pub(super) entries: Vec<SessionEntry>,
    /// Cursor used to prepend an older page.
    #[cfg(test)]
    pub(super) next: Option<transcript::Cursor>,
}

/// A bounded exchange slice or a source for the existing session-event renderer.
pub(super) enum SessionEntry {
    Exchange {
        root: transcript::Root,
        continued: bool,
        page: ExchangePage,
    },
    Notice {
        notice: TimelineEntry,
        has_summary: bool,
    },
}

impl SessionEntry {
    /// Get admission metadata for the exchange that owns this slice.
    pub(super) fn opening(&self) -> Result<Option<exchange::Opening>> {
        match self {
            Self::Exchange { root, .. } => root
                .event
                .details
                .as_ref()
                .map(|_| decode(&root.event))
                .transpose(),
            Self::Notice { .. } => Ok(None),
        }
    }

    /// Get the admitted prompt stream for an opening that is new to this page.
    pub(super) fn prompt(&self) -> Option<Body<'_>> {
        match self {
            Self::Exchange {
                root,
                continued: false,
                ..
            } => Some(Body {
                stream_id: root.event.stream_id.as_deref()?,
                byte_end: None,
            }),
            Self::Exchange {
                continued: true, ..
            }
            | Self::Notice { .. } => None,
        }
    }
}

/// Stable introduction and commentary placement with independently resolved state.
pub(super) struct Row {
    /// Event that establishes the position for this row and all its later updates.
    pub(super) entry: transcript::DisplayEntry,
    /// Commentary anchor, or `None` for rows outside commentary and initial tool groups.
    pub(super) commentary_event_id: Option<i64>,
    /// Boundary of a tool group or the Thought preceding a read sibling.
    group_event_id: Option<i64>,
    text_role: Option<DocumentTextRole>,
}

/// Distinguish the prompt rendering inspected by tests from other authored roles.
#[cfg(test)]
pub(super) enum TextBlock {
    /// Authored user input rendered with the prompt layout.
    Prompt(BufferBlock),
    /// Provider prose uses the ordinary Markdown presenter.
    Prose,
}

impl Body<'_> {
    /// Read up to `limit` bytes inside the event's visible body extent.
    ///
    /// The caller owns the read snapshot. Invalid offsets and zero limits fail.
    /// Byte boundaries can split UTF-8 sequences.
    pub(super) fn read(
        &self,
        connection: &Connection,
        offset: usize,
        limit: usize,
    ) -> Result<content::ContentPage<Vec<u8>>> {
        ensure!(limit > 0, "body page limit must be greater than zero");
        let Some(byte_end) = self.byte_end else {
            return content::read_bytes(connection, self.stream_id, offset, limit);
        };
        ensure!(offset <= byte_end, "body offset exceeds its visible extent");
        let count = limit.min(byte_end - offset);
        if count == 0 {
            return Ok(content::ContentPage {
                content: Vec::new(),
                total: byte_end,
                next_offset: None,
            });
        }
        let mut page = content::read_bytes(connection, self.stream_id, offset, count)?;
        ensure!(
            page.total >= byte_end,
            "body extent exceeds its committed stream"
        );
        page.total = byte_end;
        page.next_offset = (offset + count < byte_end).then_some(offset + count);
        Ok(page)
    }
}

impl<'entry> Body<'entry> {
    fn from_entry(entry: &'entry transcript::DisplayEntry) -> Option<Self> {
        let introduction = &entry.introduction;
        if matches!(
            introduction.kind,
            transcript::EventKind::PlanLifecycle
                | transcript::EventKind::PlanAmendment
                | transcript::EventKind::Delegation
        ) {
            return None;
        }
        let (stream_id, byte_end) = if introduction.kind == transcript::EventKind::ToolOpened {
            (entry.tool_output.as_ref()?.stream_id.as_deref()?, None)
        } else if matches!(
            introduction.kind,
            transcript::EventKind::CompactionStarted | transcript::EventKind::CompactionFinished
        ) {
            (
                entry
                    .revision
                    .as_ref()
                    .unwrap_or(introduction)
                    .stream_id
                    .as_deref()?,
                None,
            )
        } else if let Some(body) = &entry.message_body {
            (body.stream_id.as_str(), Some(body.byte_end))
        } else {
            (introduction.stream_id.as_deref()?, None)
        };
        Some(Body {
            stream_id,
            byte_end,
        })
    }
}

impl Row {
    /// Get the body associated with the introduction or its latest eligible output.
    pub(super) fn body(&self) -> Option<Body<'_>> {
        Body::from_entry(&self.entry)
    }

    fn preview_resident(
        &self,
        connection: &Connection,
        source: Body<'_>,
        role: DocumentTextRole,
        latest: &crate::exchange::Exchange,
    ) -> Result<DocumentTextBody> {
        let event = &self.entry.introduction;
        if matches!(event.kind, transcript::EventKind::MessageOpened | transcript::EventKind::CommentaryOpened)
            && let (Some(turn_id), Some(item_id), Some(byte_end)) =
                (event.turn_id.as_deref(), event.item_id.as_deref(), source.byte_end)
            // A replacement has its own durable stream and cannot use the original's resident bytes.
            && source.stream_id.strip_prefix("message:") == Some(item_id)
            && let Some(turn) = latest.turn.iter().find(|turn| turn.provider().scope.turn_id.as_str() == turn_id)
            && let Some(message) = turn.message(item_id)
            && message.state != crate::turn::MessageState::Streaming
            && message.text.len() == byte_end
            && message.provider_id == decode::<message::Opening>(event)?.native_item_id
        {
            return Ok(DocumentTextBody {
                stream_id: source.stream_id.to_owned(),
                byte_end,
                bytes: message.text.as_bytes()[..byte_end.min(crate::buffer::sections::PAGE_BYTES)]
                    .to_vec(),
                role,
                access_label: None,
            });
        }
        DocumentTextBody::preview(connection, source, role)
    }

    fn text_role(&self) -> Result<DocumentTextRole> {
        self.text_role.with_context(|| {
            format!(
                "{:?} has no authored text renderer",
                self.entry.introduction.kind
            )
        })
    }

    fn resolve_text_role(
        entry: &transcript::DisplayEntry,
        mut has_check_result: impl FnMut(&str) -> Result<bool>,
    ) -> Result<Option<DocumentTextRole>> {
        use transcript::EventKind;

        let role = match entry.introduction.kind {
            EventKind::SteeringConfirmed => DocumentTextRole::Prompt,
            EventKind::SteeringUnconfirmed | EventKind::SteeringAdopted => {
                let consumed = entry
                    .revision
                    .as_ref()
                    .is_some_and(|event| event.kind == EventKind::SteeringRestartConsumed);
                if consumed {
                    DocumentTextRole::Prompt
                } else {
                    DocumentTextRole::UnconfirmedPrompt
                }
            }
            EventKind::MessageOpened | EventKind::CommentaryOpened => {
                let opened: message::Opening = decode(&entry.introduction)?;
                let (classification, pending_check_ids) = entry
                    .revision
                    .as_ref()
                    .filter(|event| event.kind == EventKind::MessageClassified)
                    .map(decode::<message::Classification>)
                    .transpose()?
                    .map(|classification| {
                        (
                            MessageClassification::Known(classification.role),
                            classification.pending_check_ids,
                        )
                    })
                    .unwrap_or((opened.classification, opened.pending_check_ids));
                match (opened.kind, classification) {
                    (MessageKind::User, _) => DocumentTextRole::Prompt,
                    (_, MessageClassification::Known(AgentMessageRole::Response)) => {
                        for run in &pending_check_ids {
                            if !has_check_result(run)? {
                                return Ok(Some(DocumentTextRole::Commentary));
                            }
                        }
                        DocumentTextRole::Response
                    }
                    _ => DocumentTextRole::Commentary,
                }
            }
            _ => return Ok(None),
        };
        Ok(Some(role))
    }

    /// Capture the committed heading without reading its output stream.
    fn tool_call(
        &self,
        opening: &tool::ToolOpening,
        timeout: Option<&crate::provider::tool_timeout::ToolTimeoutRecord>,
        approval: Option<String>,
        denied: bool,
    ) -> Result<(crate::turn::ToolCall, Option<String>)> {
        use forge_provider_api::tool::ToolSemantics;
        use transcript::EventKind;

        let introduction = &self.entry.introduction;
        ensure!(
            introduction.kind == EventKind::ToolOpened,
            "row does not introduce a tool"
        );
        let descriptor: ToolDescriptor = match self.entry.revision.as_ref() {
            Some(event) if event.kind == EventKind::ToolMetadataChanged => decode(event)?,
            _ => opening.descriptor.clone(),
        };
        let shell = match &descriptor.semantics {
            ToolSemantics::Command { shell, .. } => shell.as_deref(),
            ToolSemantics::Read { .. } | ToolSemantics::Other => None,
        };
        let (state, elapsed_ms, outcome) = match self.entry.tool_lifecycle.as_ref() {
            Some(event) if event.kind == EventKind::ToolFinished => {
                let finish: tool::ToolFinish = decode(event)?;
                let (state, outcome) = match finish.outcome {
                    ToolOutcome::Succeeded => (ToolState::Completed, None),
                    ToolOutcome::Failed { diagnostic } => (
                        ToolState::Failed,
                        Some(format!("Failed: {}", diagnostic.message.as_str())),
                    ),
                    ToolOutcome::Denied { reason } => {
                        (ToolState::Denied, Some(reason.as_str().to_owned()))
                    }
                    ToolOutcome::Cancelled => (ToolState::Cancelled, Some("Cancelled".into())),
                    ToolOutcome::Interrupted => (
                        ToolState::Interrupted,
                        Some("Interrupted before it finished.".into()),
                    ),
                };
                (state, finish.observed_duration_ms, outcome)
            }
            _ => (ToolState::Running, None, None),
        };
        let duration = elapsed_ms.map(i64::try_from).transpose()?;
        let completed_at = duration
            .and_then(|_| self.entry.tool_lifecycle.as_ref())
            .map(|event| event.occurred_at_ms);
        let started_at = completed_at
            .zip(duration)
            .and_then(|(end, duration)| end.checked_sub(duration));
        let shell = shell.map(str::to_owned);
        let mut call = crate::turn::ToolCall::projection(
            introduction
                .item_id
                .clone()
                .context("tool event has no item ID")?,
            opening.kind.label().to_owned(),
            descriptor.title,
            if timeout.is_some() {
                ToolState::Failed
            } else if denied {
                ToolState::Denied
            } else {
                state
            },
            started_at,
            completed_at,
        );
        call.command_shell = shell;
        Ok((
            call,
            timeout
                .map(tool_outcome::timeout_line)
                .or(approval)
                .or(outcome),
        ))
    }
}

/// Read an expansion from a visible introduction, using the same snapshot for selection and bytes.
///
/// A target outside the lineage or without a body yields no page. Inherited tools use their
/// original output stream, including later updates.
pub(super) fn read_body(
    connection: &Connection,
    session_id: &str,
    introduction_event_id: i64,
    offset: usize,
    limit: usize,
) -> Result<Option<content::ContentPage<Vec<u8>>>> {
    let entry = transcript::entry(connection, session_id, introduction_event_id)?;
    entry
        .as_ref()
        .and_then(Body::from_entry)
        .map(|body| body.read(connection, offset, limit))
        .transpose()
}

/// Read a visible exchange page and reconstruct each tool's original commentary anchor.
///
/// Use the same SQLite snapshot for the page and its subsequent body range reads.
/// Group boundaries affect placement in chronological order. Late tool state and output
/// affect only the original tool row.
#[cfg(test)]
pub(super) fn exchange_page(
    connection: &Connection,
    session_id: &str,
    opening_event_id: i64,
    before_event_id: Option<i64>,
    limit: usize,
) -> Result<ExchangePage> {
    let page = transcript::exchange_page(
        connection,
        session_id,
        opening_event_id,
        before_event_id.map(transcript::SourcePosition::at),
        limit,
    )?;
    project_exchange(connection, opening_event_id, page)
}

/// Get the first or next older page with one budget for the entire session.
///
/// The caller can hold a read snapshot across additional content reads. An
/// autocommit connection gets a read transaction for selecting and projecting this page.
#[cfg(test)]
pub(super) fn session_page(
    connection: &Connection,
    session_id: &str,
    cursor: Option<transcript::Cursor>,
    limit: usize,
) -> Result<SessionPage> {
    if connection.is_autocommit() {
        let transaction = connection.unchecked_transaction()?;
        let page = project_session(&transaction, session_id, cursor, limit)?;
        transaction.commit()?;
        return Ok(page);
    }
    project_session(connection, session_id, cursor, limit)
}

#[cfg(test)]
fn project_session(
    connection: &Connection,
    session_id: &str,
    cursor: Option<transcript::Cursor>,
    limit: usize,
) -> Result<SessionPage> {
    let page = transcript::session_page(connection, session_id, cursor, limit)?;
    let entries = page
        .entries
        .into_iter()
        .rev()
        .map(|entry| match entry {
            transcript::SessionEntry::Exchange {
                root,
                continued,
                page,
            } => {
                let page = project_exchange(connection, root.event.event_id, page)?;
                Ok(Some(SessionEntry::Exchange {
                    root,
                    continued,
                    page,
                }))
            }
            transcript::SessionEntry::Notice { owner, entry } => {
                let has_summary = matches!(
                    entry.introduction.kind,
                    transcript::EventKind::CompactionStarted
                        | transcript::EventKind::CompactionFinished
                ) && Body::from_entry(&entry).is_some();
                Ok(
                    project_notice(owner, &entry)?.map(|notice| SessionEntry::Notice {
                        notice,
                        has_summary,
                    }),
                )
            }
        })
        .collect::<Result<Vec<_>>>()?;
    Ok(SessionPage {
        entries: entries.into_iter().flatten().collect(),
        next: page.next,
    })
}

fn project_exchange(
    connection: &Connection,
    opening_event_id: i64,
    page: transcript::ExchangePage,
) -> Result<ExchangePage> {
    let mut section_start = page
        .preceding_follow_up
        .as_ref()
        .map(transcript::Event::position)
        .transpose()?
        .map_or(opening_event_id, |position| position.event_id);
    let mut earlier_tool = connection.prepare_cached(
        "SELECT EXISTS(SELECT 1 FROM session_event
         WHERE exchange_id = (SELECT exchange_id FROM session_event WHERE event_id = ?1)
           AND event_id >= ?2 AND (event_id > ?2 OR ?4 = 0) AND event_id < ?3 AND kind = 'tool_opened')",
    )?;
    let rows = page
        .display
        .entries
        .into_iter()
        .rev()
        .map(|entry| {
            use transcript::EventKind;

            let read = matches!(
                entry.introduction.kind,
                EventKind::InstructionRead | EventKind::SkillRead
            );
            let position = entry.introduction.position()?;
            if entry.introduction.follow_up()?.is_some() {
                section_start = position.event_id;
            }
            let text_role = if Body::from_entry(&entry).is_some() {
                Row::resolve_text_role(&entry, |run| {
                    check::result::precedes_response(
                        connection,
                        opening_event_id,
                        run,
                        section_start,
                        position.event_id,
                        page.cutoff,
                    )
                })?
            } else {
                None
            };
            let mut group = if read || entry.introduction.kind == EventKind::ToolOpened {
                transcript::grouping_boundary(connection, opening_event_id, position, page.cutoff)?
                    .map(|event| -> Result<_> {
                        Ok((event.position()?, event.kind == EventKind::CommentaryOpened))
                    })
                    .transpose()?
            } else {
                None
            };
            if read && !group.is_some_and(|(_, commentary)| commentary) {
                let start = group.map_or_else(
                    || transcript::SourcePosition::at(opening_event_id),
                    |(start, _)| start,
                );
                // A read beside an initial tool group follows it only if a tool already exists.
                let has_group: bool = earlier_tool.query_row(
                    params![
                        opening_event_id,
                        start.event_id,
                        position.event_id,
                        start.relative
                    ],
                    |row| row.get(0),
                )?;
                group = has_group.then_some((start, false));
            }
            Ok(Row {
                entry,
                commentary_event_id: group
                    .filter(|(_, commentary)| *commentary)
                    .map(|(position, _)| position.event_id),
                group_event_id: group.map(|(position, _)| position.event_id),
                text_role,
            })
        })
        .collect::<Result<Vec<_>>>()?;
    Ok(ExchangePage {
        rows,
        preceding_boundary: page.preceding_boundary,
        preceding_follow_up: page.preceding_follow_up,
        following_follow_up_at_ms: page.following_follow_up_at_ms,
        next_before_event_id: page.display.next_before_event_id,
    })
}

fn project_notice(
    owner: String,
    entry: &transcript::DisplayEntry,
) -> Result<Option<TimelineEntry>> {
    use transcript::EventKind;

    let event = &entry.introduction;
    let detail = match event.kind {
        EventKind::CompactionStarted | EventKind::CompactionFinished => {
            SessionEventKind::Compaction {
                compaction: Box::new(decode(entry.revision.as_ref().unwrap_or(event))?),
            }
        }
        EventKind::TaskTimeline => {
            let mut notice: SessionEventRecord = decode(event)?;
            ensure!(
                notice.session_id == owner
                    && notice.owner.session_id() == owner
                    && event.item_id.as_deref() == Some(notice.id.as_str()),
                "task notice differs from its durable owner or identity"
            );
            if let Some(id) = transcript::task_terminal_id(&owner, &notice.id) {
                let disposition = entry.revision.as_ref().map(decode).transpose()?;
                let Some(detail) = super::plan::task_notice_detail(notice.detail, id, disposition)
                else {
                    return Ok(None);
                };
                notice.detail = detail;
            }
            return Ok(Some(TimelineEntry::SessionEvent {
                id: notice.id.clone(),
                created_at_ms: event.occurred_at_ms,
                event: notice,
            }));
        }
        ref kind => anyhow::bail!("{kind:?} is not a session notice"),
    };
    Ok(Some(session_notice(
        owner,
        event.event_id,
        event.occurred_at_ms,
        detail,
    )))
}

fn fork_origin(
    connection: &Connection,
    session_id: &str,
    width: &WidthProfile,
) -> Result<Option<ProjectedEntry>> {
    let Some((source_session_id, source_session_name)) = connection
        .prepare_cached(
            "SELECT child.parent_id, parent.name FROM session AS child
         JOIN session AS parent ON parent.id = child.parent_id
         WHERE child.id = ?1 AND child.deleted = 0",
        )?
        .query_row([session_id], |row| {
            Ok((row.get(0)?, row.get::<_, String>(1)?))
        })
        .optional()?
    else {
        return Ok(None);
    };
    ProjectedEntry::retained_fork_origin(width, session_id, source_session_id, &source_session_name)
        .map(Some)
}

fn project_document_notice(
    notice: &TimelineEntry,
    has_summary: bool,
    width: &WidthProfile,
    separated: bool,
) -> Result<ProjectedEntry> {
    use crate::buffer::{identity::DisplayRegistry, projection};
    use std::collections::HashMap;

    let mut entry = projection::project(
        notice,
        width,
        0,
        separated,
        &HashMap::new(),
        &HashMap::new(),
        &mut DisplayRegistry::default(),
    )?;
    if has_summary {
        retain_indexed_summary(&mut entry, &notice.id())?;
    }
    Ok(entry)
}

fn session_notice(
    session_id: String,
    event_id: i64,
    occurred_at_ms: i64,
    detail: SessionEventKind,
) -> TimelineEntry {
    let id = block_id(event_id).0;
    TimelineEntry::SessionEvent {
        id: id.clone(),
        created_at_ms: occurred_at_ms,
        event: SessionEventRecord {
            id,
            owner: TimelineOwner::session(&session_id),
            session_id,
            created_at_ms: occurred_at_ms,
            detail,
        },
    }
}

fn block_id(event_id: i64) -> BlockId {
    BlockId(format!("history-event:{event_id}"))
}

fn authored_message_id(event: &transcript::Event) -> BlockId {
    if matches!(
        event.kind,
        transcript::EventKind::MessageOpened | transcript::EventKind::CommentaryOpened
    ) && let Some(item) = event.item_id.as_deref()
        && let Some((turn, ordinal)) = item.rsplit_once(":message:")
        && ordinal.parse::<usize>().is_ok_and(|ordinal| ordinal > 0)
    {
        return BlockId(format!("{turn}:content:{item}"));
    }
    block_id(event.event_id)
}

fn decode<Payload: serde::de::DeserializeOwned>(event: &transcript::Event) -> Result<Payload> {
    let details = event
        .details
        .as_deref()
        .context("history event has no display payload")?;
    serde_json::from_str(details)
        .with_context(|| format!("decode display event {}", event.event_id))
}

#[cfg(test)]
mod tests;
