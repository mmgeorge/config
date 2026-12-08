use std::{collections::HashSet, path::Path, sync::Arc};

use anyhow::{Context, Result, ensure};
use forge_buffer::block::{BlockMetadata, BufferBlock, ContentLayout};
use forge_buffer::identity::{BlockId, FoldId};
use forge_buffer::width::WidthProfile;
use rusqlite::{Connection, OptionalExtension, params};
use serde::{Deserialize, Serialize};

use crate::buffer::projection::ProjectedEntry;
use crate::buffer::transcript::TranscriptRenderer;
use crate::storage::SqliteStore;

use super::{content, transcript};

pub(super) mod display;
mod summary_plan;
pub(crate) use summary_plan::IndexedPlanPatch;

enum HistoryView {
    Transcript,
    Preview { owned: bool },
}

/// Local entries and source location for an indexed history document.
pub(crate) struct DocumentPage {
    pub(crate) entries: Vec<ProjectedEntry>,
    #[cfg(test)]
    pub(crate) next: Option<usize>,
    pub(crate) history_root: std::path::PathBuf,
}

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
    bytes: Arc<[u8]>,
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
        let preview = crate::buffer::sections::PAGE_BYTES;
        if self.bytes.len() <= preview {
            return false;
        }
        self.bytes = Arc::from(&self.bytes[..preview]);
        true
    }

    /// Read the next byte range without reselecting the stream.
    pub(crate) fn load_more(&self, root: &Path) -> Result<Self> {
        let connection = crate::storage::database::HistoryConnection::read_only(root)?;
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

/// First window of the selected tool output, with its stream and committed extent.
pub(crate) struct IndexedToolOutput {
    /// Selected stream, including an explicit empty replacement, if present.
    pub(crate) stream_id: Option<String>,
    /// Bytes touched by this request.
    pub(crate) bytes: Vec<u8>,
    /// Byte extent of the selected stream at the opening snapshot.
    pub(crate) total: u64,
}

impl SqliteStore {
    /// Resolve a historical question action from local display rows or its inherited snapshot.
    pub(crate) fn indexed_question_set(
        &self,
        session_id: &str,
        exchange_id: i64,
        question_set_id: &str,
    ) -> Result<Vec<crate::buffer::projection::HistoricalQuestion>> {
        self.read_snapshot(|| {
            let questions = display::saved_question_set(
                &self.connection,
                &self.objects,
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
                .map(|(question, details)| question.historical(&self.connection, &details))
                .collect()
        })
    }

    /// Read all collapsed entries owned by the selected session in one snapshot.
    pub(crate) fn indexed_transcript_summaries(
        &self,
        session_id: &str,
        width: &WidthProfile,
    ) -> Result<Option<DocumentPage>> {
        self.indexed_transcript_summaries_with_usage(session_id, width, true)
    }

    /// Read collapsed local and inherited rows with the session's token display preference.
    pub(crate) fn indexed_transcript_summaries_with_usage(
        &self,
        session_id: &str,
        width: &WidthProfile,
        show_token_usage: bool,
    ) -> Result<Option<DocumentPage>> {
        self.read_snapshot(|| {
            self.collapsed_document(session_id, width, show_token_usage, HistoryView::Transcript)
                .map(Some)
        })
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

    /// Read the latest committed projection of one settled local exchange.
    pub(crate) fn indexed_transcript_summary(
        &self,
        session_id: &str,
        exchange_id: &str,
        width: &WidthProfile,
    ) -> Result<Option<ProjectedEntry>> {
        self.indexed_transcript_summary_with_usage(session_id, exchange_id, width, true)
    }

    /// Read a saved exchange using the same token display preference as the live transcript.
    pub(crate) fn indexed_transcript_summary_with_usage(
        &self,
        session_id: &str,
        exchange_id: &str,
        width: &WidthProfile,
        show_token_usage: bool,
    ) -> Result<Option<ProjectedEntry>> {
        let exchange_id = exchange_id
            .parse::<i64>()
            .context("invalid saved exchange ID")?;
        self.read_snapshot(|| {
            if let Some((position, mut entry)) = display::collapsed_exchange(
                &self.connection,
                session_id,
                exchange_id,
                width,
                show_token_usage,
            )? {
                if display::has_preceding_entry(&self.connection, session_id, position)? {
                    prepend_exchange_separator(width, &mut entry)?;
                }
                return Ok(Some(entry));
            }
            display::inherited_exchange(
                &self.connection,
                &self.objects,
                session_id,
                exchange_id,
                width,
                show_token_usage,
            )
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
        self.indexed_transcript_expansion_with_usage(session_id, exchange_id, width, expanded, true)
    }

    /// Materialize a selected saved scope with the current token display preference.
    pub(crate) fn indexed_transcript_expansion_with_usage(
        &self,
        session_id: &str,
        exchange_id: &str,
        width: &WidthProfile,
        expanded: &HashSet<FoldId>,
        show_token_usage: bool,
    ) -> Result<Option<ProjectedEntry>> {
        let exchange_id = exchange_id
            .parse::<i64>()
            .context("invalid saved exchange ID")?;
        self.read_snapshot(|| {
            display::expanded_exchange(
                display::DisplayReader {
                    connection: &self.connection,
                    objects: &self.objects,
                    root: &self.data_root,
                },
                display::DisplayView {
                    session_id,
                    width,
                    show_token_usage,
                },
                exchange_id,
                expanded,
            )
        })
    }

    /// Translate explicitly opened live Thought and Tools folds to their durable addresses.
    pub(crate) fn indexed_transcript_fold_aliases(
        &self,
        exchange: &crate::exchange::Exchange,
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

    /// Select the current output of a visible tool and load its first byte window.
    ///
    /// The caller can read subsequent windows from the returned stream up to its reported extent.
    pub(crate) fn indexed_tool_output(
        root: &Path,
        session_id: &str,
        tool_call_id: i64,
        limit: u64,
    ) -> Result<IndexedToolOutput> {
        let connection = crate::storage::database::HistoryConnection::read_only(root)?;
        let transaction = connection.unchecked_transaction()?;
        let objects = crate::storage::objects::ObjectStore::open(root)?;
        let result = display::tool_output(&transaction, &objects, session_id, tool_call_id, limit)?;
        transaction.commit()?;
        Ok(result)
    }

    /// Get the saved tool identity for its exact owner and provider item.
    pub(crate) fn indexed_tool_opening(
        &self,
        session_id: &str,
        address: &crate::turn::ToolAddress,
    ) -> Result<Option<i64>> {
        let scope = &address.turn.scope;
        let exchange_id = scope.exchange_id.as_str().parse::<i64>()?;
        let turn_id = scope.turn_id.as_str().parse::<i64>()?;
        Ok(self.connection.query_row(
            "SELECT tool.id FROM tool_call AS tool JOIN exchange AS owner ON owner.id = tool.exchange_id
             WHERE owner.session_id = ?1 AND tool.exchange_id = ?2 AND tool.turn_id = ?3 AND tool.item_id = ?4",
            params![session_id, exchange_id, turn_id, address.item_id.as_str()],
            |row| row.get(0),
        ).optional()?)
    }

    /// Read a byte window from the stream pinned by an indexed tool output view.
    pub(crate) fn indexed_tool_stream(
        root: &Path,
        stream_id: &str,
        offset: u64,
        limit: u64,
    ) -> Result<(Vec<u8>, u64)> {
        let connection = crate::storage::database::HistoryConnection::read_only(root)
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

    /// Read saved entries through the same renderer used by the transcript.
    #[cfg(test)]
    pub(crate) fn indexed_transcript_page(
        &self,
        session_id: &str,
        cursor: Option<usize>,
        limit: usize,
        width: &WidthProfile,
    ) -> Result<Option<DocumentPage>> {
        let mut page = self.indexed_session_preview_with_usage(session_id, width, true)?;
        let end = cursor.unwrap_or(page.entries.len()).min(page.entries.len());
        let start = end.saturating_sub(limit);
        page.entries = page.entries.drain(start..end).collect();
        page.next = (start > 0).then_some(start);
        Ok(Some(page))
    }

    fn collapsed_document(
        &self,
        session_id: &str,
        width: &WidthProfile,
        show_token_usage: bool,
        view: HistoryView,
    ) -> Result<DocumentPage> {
        let mut local =
            display::collapsed_exchanges(&self.connection, session_id, width, show_token_usage)?
                .into_iter()
                .map(|(position, entry)| (transcript::SourcePosition::at(position), entry, true))
                .collect::<Vec<_>>();
        local.extend(
            display::standalone_notices(&self.connection, session_id, width)?
                .into_iter()
                .map(|(position, entry)| (position, entry, false)),
        );
        local.extend(
            display::standalone_compactions(&self.connection, session_id, width)?
                .into_iter()
                .map(|(position, entry)| (position, entry, false)),
        );
        if let HistoryView::Preview { owned } = view
            && let Some((position, entry)) = display::unfinished_preview(
                &self.connection,
                &self.objects,
                session_id,
                width,
                show_token_usage,
                owned,
            )?
        {
            local.push((transcript::SourcePosition::at(position), entry, true));
        }
        local.sort_unstable_by_key(|(position, ..)| *position);
        let inherited = display::inherited_entries(
            &self.connection,
            &self.objects,
            session_id,
            width,
            show_token_usage,
        )?;
        let mut entries = Vec::with_capacity(inherited.len() + local.len() + 1);
        if let Some(origin) = fork_origin(&self.connection, session_id, width)? {
            entries.push(origin);
        }
        for (mut entry, exchange) in inherited.into_iter().chain(
            local
                .into_iter()
                .map(|(_, entry, exchange)| (entry, exchange)),
        ) {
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

    /// Read the workspace and provider needed to resolve a saved preview's display settings.
    pub(crate) fn indexed_preview_scope(
        &self,
        session_id: &str,
    ) -> Result<Option<(String, String)>> {
        Ok(self
            .connection
            .query_row(
                "SELECT workspace_path, provider FROM session WHERE id = ?1 AND deleted = 0",
                [session_id],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )
            .optional()?)
    }

    /// Read a session preview without acquiring a runtime owner or reading its operational events.
    pub(crate) fn indexed_session_preview_with_usage(
        &self,
        session_id: &str,
        width: &WidthProfile,
        show_token_usage: bool,
    ) -> Result<DocumentPage> {
        let owned = self.session_owner_live(session_id)?;
        self.read_snapshot(|| {
            self.collapsed_document(
                session_id,
                width,
                show_token_usage,
                HistoryView::Preview { owned },
            )
        })
    }

    #[cfg(test)]
    pub(crate) fn indexed_session_preview(
        &self,
        session_id: &str,
        width: &WidthProfile,
    ) -> Result<Option<DocumentPage>> {
        self.indexed_session_preview_with_usage(session_id, width, true)
            .map(Some)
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
        let connection = crate::storage::database::HistoryConnection::read_only(root)?;
        let snapshot = connection.unchecked_transaction()?;
        let objects = crate::storage::objects::ObjectStore::open(root)?;
        let page = display::body_page(&snapshot, &objects, session_id, block, offset, limit)?;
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

fn fork_origin(
    connection: &Connection,
    session_id: &str,
    width: &WidthProfile,
) -> Result<Option<ProjectedEntry>> {
    let Some((source_session_id, source_session_name)) = connection
        .prepare_cached(
            "SELECT child.parent_id, parent.name FROM session AS child
         JOIN session AS parent ON parent.id = child.parent_id
         WHERE child.id = ?1 AND child.deleted = 0 AND child.session_type IN (1, 3, 5)",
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

pub(super) struct Body<'entry> {
    stream_id: &'entry str,
    byte_end: Option<usize>,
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

#[cfg(test)]
mod tests;
