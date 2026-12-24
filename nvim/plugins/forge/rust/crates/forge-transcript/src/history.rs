use crate::entry_document::{TranscriptChange, EntryDocument, TranscriptEntry};
use crate::error::{Context, Result};
use crate::message::{self, MarkdownRole};
use crate::render::RenderedEntry;
use crate::saved::{DocumentTextBody, DocumentTextRole};
use crate::sections::{self, VisibleSections};
use crate::source_excerpt::{ExcerptCache, MessageBlock};
use crate::blocks;
use forge_buffer::identity::{BlockId, FoldId};
use forge_buffer::{
    block::BufferBlock,
    identity::DocumentId,
    patch::BufferSnapshot,
    width::WidthProfile,
};
use forge_exchange::timeline::order::DisplayOrder;
use forge_history::reader::HistoryReader;
use serde::{Deserialize, Serialize};
use std::{
    collections::{HashMap, HashSet},
    path::PathBuf,
};

pub mod entry;
mod expansion;
mod question;
mod rows;

pub use expansion::SavedExpansion;

/// Result of reading the requested fold or text page.
#[derive(Debug, Serialize, Deserialize)]
#[serde(tag = "status", rename_all = "snake_case")]
pub enum SavedTranscriptDetail {
    /// The expanded rows and requests for their remaining details.
    Ok {
        block_id: BlockId,
        block: Vec<BufferBlock>,
        #[serde(rename = "target")]
        expansions: Vec<SavedExpansion>,
    },
    /// The requested row is outside the visible history.
    Missing { block_id: BlockId },
    /// The section or body has different committed contents.
    Changed { block_id: BlockId },
}

/// Rows and expansion requests from one committed history snapshot.
pub struct SavedTranscriptSource {
    /// Entries selected for the saved timeline.
    entries: Vec<TranscriptEntry>,
    /// Expansion requests verified against the same history snapshot.
    expansions: Vec<SavedExpansion>,
    /// Candidate focus within the selected entries.
    focus: Option<BlockId>,
    /// Whether the request requires a visible focus.
    focus_requested: bool,
}

impl SavedTranscriptSource {
    /// Build expansion requests and resolve focus inside the history snapshot.
    pub fn from_entries(
        reader: &HistoryReader<'_>,
        session_id: &str,
        entries: Vec<RenderedEntry>,
        focus: Option<(&str, &str)>,
    ) -> Result<Self> {
        let mut expansions = Vec::new();
        for entry in &entries {
            expansions.extend(SavedExpansion::for_entry(reader, session_id, entry, None)?);
        }
        let focused = focus.and_then(|(exchange, stream)| {
            entries.iter().find_map(|entry| {
                entry
                    .entry
                    .block
                    .iter()
                    .find(|block| {
                        block.metadata.transcript_exchange.as_deref() == Some(exchange)
                            && entry
                                .text_body
                                .get(&block.id)
                                .is_some_and(|body| body.stream_id() == stream)
                    })
                    .map(|block| block.id.clone())
            })
        });
        Ok(Self {
            entries: entries
                .into_iter()
                .map(|rendered| rendered.entry)
                .collect(),
            expansions,
            focus: focused,
            focus_requested: focus.is_some(),
        })
    }

    /// Render the selected entries and publish only visible expansion requests and focus.
    pub fn render(
        mut self,
        session_id: &str,
    ) -> Result<(BufferSnapshot, Vec<SavedExpansion>, Option<BlockId>)> {
        let mut snapshot = preview_snapshot(session_id, self.entries)?;
        retain_visible_expansions(&snapshot.block, &mut self.expansions);
        mark_available_sections(&mut snapshot.block, &self.expansions, None);
        let focused = self.focus.filter(|id| {
            snapshot
                .block
                .iter()
                .any(|block| &block.id == id && block.text.row_count() > 0)
        });
        crate::error::ensure!(
            !self.focus_requested || focused.is_some(),
            "discussion message is no longer visible in the fork's saved timeline"
        );
        Ok((snapshot, self.expansions, focused))
    }
}

/// Result of loading one fold or text page from history.
pub enum SavedDetailRead {
    /// Prepared detail with a matching row and version.
    Loaded {
        entry: TranscriptEntry,
        block_id: BlockId,
        intent: HashMap<String, bool>,
        expansions: Vec<SavedExpansion>,
        continuation: Option<SavedExpansion>,
    },
    /// Requested row outside the visible history.
    Missing(BlockId),
    /// Requested row with a different committed version.
    Changed(BlockId),
}

impl SavedDetailRead {
    /// Render the detail or report a missing or changed row.
    pub fn render(self) -> Result<SavedTranscriptDetail> {
        let (entry, block_id, intent, mut expansions, continuation) = match self {
            Self::Loaded { entry, block_id, intent, expansions, continuation } => {
                (entry, block_id, intent, expansions, continuation)
            }
            Self::Missing(block_id) => return Ok(SavedTranscriptDetail::Missing { block_id }),
            Self::Changed(block_id) => return Ok(SavedTranscriptDetail::Changed { block_id }),
        };
        let mut block = sections::saved_detail(entry, &intent)?.block;
        let Some(start) = block.iter().position(|row| row.id == block_id) else {
            return Ok(SavedTranscriptDetail::Missing { block_id });
        };
        let end = block[start]
            .metadata
            .fold
            .first()
            .and_then(|fold| block.iter().position(|row| row.id == fold.end.block))
            .unwrap_or(start);
        block = block.drain(start..=end.max(start)).collect();
        retain_visible_expansions(&block, &mut expansions);
        expansions.extend(continuation);
        mark_available_sections(&mut block, &expansions, Some(&block_id));
        Ok(SavedTranscriptDetail::Ok {
            block_id,
            block,
            expansions,
        })
    }
}

/// Render a saved message at its existing placement and preserve paging metadata.
pub(crate) fn render_text(
    previous: &BufferBlock,
    body: &DocumentTextBody,
    width: &WidthProfile,
    excerpts: &ExcerptCache,
    suggestion_prompt: Option<&str>,
) -> Result<MessageBlock> {
    let text = body.text()?;
    let mut rendered = if let Some(label) = body.access_label.as_deref() {
        let mut block = blocks::prompt_with_access(previous.id.clone(), text, Some(label))?;
        block
            .metadata
            .prompt_input_id
            .clone_from(&previous.metadata.prompt_input_id);
        message::replace(previous, &mut block, width)?;
        MessageBlock {
            block,
            link: Vec::new(),
            syntax: None,
            tail: None,
            suggestion: None,
            suggestion_source: None,
        }
    } else {
        let role = match body.role {
            DocumentTextRole::Prompt => None,
            DocumentTextRole::Response => Some(MarkdownRole::Response),
            DocumentTextRole::Commentary => Some(MarkdownRole::Commentary),
        };
        render_body(previous, text, role, width, excerpts, suggestion_prompt)?
    };
    if let Some(node) = &mut rendered.block.metadata.node {
        node.more = body.has_more();
    }
    Ok(rendered)
}

/// Render a saved summary page with the detail style and its existing layout.
pub(crate) fn render_summary(
    previous: &BufferBlock,
    text: &str,
    width: &WidthProfile,
    excerpts: &ExcerptCache,
) -> Result<MessageBlock> {
    render_body(previous, text, Some(MarkdownRole::Detail), width, excerpts, None)
}

fn render_body(
    previous: &BufferBlock,
    text: &str,
    role: Option<MarkdownRole>,
    width: &WidthProfile,
    excerpts: &ExcerptCache,
    suggestion_prompt: Option<&str>,
) -> Result<MessageBlock> {
    let indent = previous
        .metadata
        .layout
        .as_ref()
        .map_or(2, |layout| layout.indent);
    excerpts.render_message(previous, text, role, indent, width, suggestion_prompt)
}

/// Create a read-only snapshot using the live transcript section layout.
pub fn preview_snapshot(
    session_id: &str,
    mut entries: Vec<TranscriptEntry>,
) -> Result<BufferSnapshot> {
    let open = indexed_response_window(
        Vec::new(),
        entries.iter().rev().filter_map(|entry| {
            entry.has_exchange_response().map(|response| (entry.id.as_str(), response))
        }),
    );
    for entry in &mut entries {
        if !open.contains(&entry.id) {
            for block in &mut entry.block {
                message::settle(block);
            }
        }
    }
    let document = DocumentId("session-preview".into());
    let mut source =
        EntryDocument::initialize(document.clone(), session_id.to_owned(), 0, entries)?;
    Ok(VisibleSections::new(&mut source, document)?
        .document
        .snapshot()?)
}

/// Keep the newest exchange and the two preceding exchanges with a final response open.
pub fn indexed_response_window<'entry>(
    mut live: Vec<String>,
    mut saved: impl Iterator<Item = (&'entry str, bool)>,
) -> Vec<String> {
    if live.is_empty()
        && let Some((last, _)) = saved.next()
    {
        live.push(last.to_owned());
    }
    for (id, response) in saved {
        if live.len() >= 3 {
            break;
        }
        if response && !live.iter().any(|active| active == id) {
            live.push(id.to_owned());
        }
    }
    live
}

fn mark_available_sections(
    blocks: &mut [BufferBlock],
    expansions: &[SavedExpansion],
    opened: Option<&BlockId>,
) {
    let expandable: HashSet<_> = expansions.iter().map(|request| &request.block_id).collect();
    for block in blocks {
        if opened == Some(&block.id) || expandable.contains(&block.id) {
            continue;
        }
        block.metadata.section.clear();
        if let Some(node) = &mut block.metadata.node {
            node.more = false;
        }
    }
}

fn retain_visible_expansions(blocks: &[BufferBlock], expansions: &mut Vec<SavedExpansion>) {
    let visible: HashMap<_, _> = blocks.iter().map(|block| (&block.id, block)).collect();
    expansions.retain_mut(|request| {
        visible
            .get(&request.block_id)
            .is_some_and(|block| request.update_display(block))
    });
}

/// Loaded parent history with the cursors needed to read additional data on demand.
pub struct SavedHistory {
    /// Store root for the loaded history.
    pub root: PathBuf,
    /// Exclusive cursor for the next older page.
    pub before: Option<DisplayOrder>,
    /// Row budget for a request for older history.
    pub page_rows: usize,
    /// Loaded entry IDs. The value records the source session of a closed exchange for warm forks.
    pub(crate) entries: HashMap<String, Option<String>>,
    /// Explicit fold choices needed to load a saved entry's current detail scopes.
    pub expanded: HashMap<String, HashSet<FoldId>>,
    /// Loaded prefixes for summary bodies.
    pub body: HashMap<String, IndexedBodyPrefix>,
    /// Loaded messages pinned to the range selected by their history snapshot.
    pub text_body: HashMap<BlockId, DocumentTextBody>,
}

pub struct IndexedBodyPrefix {
    pub bytes: Vec<u8>,
    pub next_offset: Option<usize>,
}
/// Committed timeline position used to place a live entry among loaded history rows.
pub struct LivePosition {
    pub rank: usize,
    pub order: Option<DisplayOrder>,
    pub exchange: bool,
}

impl SavedHistory {
    pub fn contains(&self, id: &str) -> bool {
        self.entries.contains_key(id)
    }

    /// Reload the same window, or all of history if its first page is already visible.
    pub fn refresh_rows(&self) -> Option<usize> {
        self.before.map(|_| self.entries.len())
    }

    /// Merge incoming live rows into the same chronology as indexed history.
    pub fn merge(
        &mut self,
        transcript: &EntryDocument,
        changes: Vec<TranscriptChange>,
        retained_order: impl Fn(&str) -> Option<DisplayOrder>,
        position: impl Fn(&str) -> Option<LivePosition>,
    ) -> Result<Vec<TranscriptChange>> {
        let read_order = || {
            transcript
                .entry_ids()
                .map(str::to_owned)
                .collect::<Vec<_>>()
        };
        let index_of = |order: Option<&[String]>, id: &str| {
            order.map_or_else(
                || transcript.entry_position(id),
                |entries| entries.iter().position(|entry| entry == id),
            )
        };
        let mut order = None;
        let mut removed_history = HashSet::new();
        let mut edits = Vec::with_capacity(changes.len());
        let mut changes = changes.into_iter();
        while let Some(change) = changes.next() {
            let change = match change {
                TranscriptChange::Insert { entry, .. } => {
                    if let Some(index) = index_of(order.as_deref(), &entry.id) {
                        if self.entries.contains_key(&entry.id)
                            && position(&entry.id).is_some_and(|live| live.exchange)
                        {
                            removed_history.insert(entry.id.clone());
                        }
                        edits.push(TranscriptChange::Replace { index, entry });
                        continue;
                    }
                    let live = position(&entry.id).context("new live entry is missing")?;
                    let precedes = |existing: &str| {
                        let previous = retained_order(existing)
                            .or_else(|| position(existing).and_then(|other| other.order));
                        match (previous, live.order) {
                            (Some(previous), Some(key)) => previous <= key,
                            _ => position(existing).is_none_or(|other| other.rank <= live.rank),
                        }
                    };
                    // A single insertion can search the document directly. Only subsequent
                    // changes in the same patch need a working copy of the shifted positions.
                    let position = if order.is_none() && changes.len() == 0 {
                        transcript.insertion_index(precedes)
                    } else {
                        let entries = order.get_or_insert_with(read_order);
                        let position = entries.partition_point(|id| precedes(id));
                        entries.insert(position, entry.id.clone());
                        position
                    };
                    TranscriptChange::Insert {
                        index: position,
                        entry,
                    }
                }
                TranscriptChange::Replace { entry, .. } => {
                    let Some(index) = index_of(order.as_deref(), &entry.id) else {
                        continue;
                    };
                    TranscriptChange::Replace { index, entry }
                }
                TranscriptChange::Remove { id, .. } => {
                    let Some(index) = index_of(order.as_deref(), &id) else {
                        continue;
                    };
                    if self.entries.contains_key(&id) {
                        // A reordered live notice keeps its saved display position.
                        if position(&id).is_some() {
                            continue;
                        }
                        removed_history.insert(id.clone());
                    }
                    if changes.len() > 0 {
                        order.get_or_insert_with(read_order).remove(index);
                    }
                    TranscriptChange::Remove { index, id }
                }
                change => change,
            };
            edits.push(change);
        }
        for id in &removed_history {
            self.entries.remove(id);
            self.expanded.remove(id);
            for block in transcript.source_entry(id)?.block {
                self.text_body.remove(&block.id);
                self.body.remove(&block.id.0);
            }
        }
        Ok(edits)
    }
}
