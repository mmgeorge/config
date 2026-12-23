use crate::document::{TranscriptDocument, TranscriptEntry};
use crate::error::{Context, Result};
use crate::sections::{self, SectionProjection};
use crate::source_excerpt::{ExcerptCache, MessageProjection};
use crate::{document::TranscriptChange, presentation::OpenPresentation};
use forge_buffer::identity::{BlockId, FoldId};
use forge_buffer::{
    block::BufferBlock,
    identity::DocumentId,
    node::NodeDisplay,
    patch::BufferSnapshot,
    width::{LayoutWidth, WidthProfile},
};
use forge_exchange::timeline::order::DisplayOrder;
use forge_transcript::{
    message::{self, MarkdownRole},
    transcript::TranscriptRenderer,
};
use serde::{Deserialize, Serialize};
use std::{
    collections::{HashMap, HashSet},
    path::PathBuf,
};

/// One block's saved continuation or expandable section in a transcript snapshot.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct SavedTranscriptTarget {
    /// Row addressed by this continuation or section.
    pub block_id: BlockId,
    /// Committed detail revision.
    pub version: String,
    /// Exact fold or body position.
    #[serde(flatten)]
    pub address: DetailAddress,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum DetailAddress {
    /// Address a committed section.
    Section {
        owner: EntryOwner,
        fold_id: FoldId,
        thought_child: bool,
    },
    /// Address the next page of a retained body.
    Body {
        owner: EntryOwner,
        next_offset: usize,
        prefix: String,
        thought_child: bool,
    },
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "kind", content = "id", rename_all = "snake_case")]
pub enum EntryOwner {
    /// Committed exchange identity.
    Exchange(String),
    /// Recorded notice identity.
    Notice(String),
    /// Recorded context compaction identity.
    Compaction(String),
}

impl SavedTranscriptTarget {
    /// Read the byte offset and Markdown prefix retained for the next body page.
    pub fn continuation(&self) -> Option<(usize, &str)> {
        match &self.address {
            DetailAddress::Body {
                next_offset,
                prefix,
                ..
            } => Some((*next_offset, prefix)),
            DetailAddress::Section { .. } => None,
        }
    }
}

/// Result of validating and reading a single saved detail address.
#[derive(Debug, Serialize, Deserialize)]
#[serde(tag = "status", rename_all = "snake_case")]
pub enum SavedTranscriptDetail {
    /// The visible section and replacement targets for its rows.
    Ok {
        block_id: BlockId,
        block: Vec<BufferBlock>,
        target: Vec<SavedTranscriptTarget>,
    },
    /// The addressed row has left the session's projection.
    Missing { block_id: BlockId },
    /// The section or body has different committed contents.
    Changed { block_id: BlockId },
}

/// Prepared rows and verified targets for the initial saved transcript.
pub struct SavedTranscriptSource {
    /// Entries selected for the saved timeline.
    pub entries: Vec<TranscriptEntry>,
    /// Targets verified against the same committed snapshot.
    pub targets: Vec<SavedTranscriptTarget>,
    /// Candidate focus within the selected entries.
    pub focus: Option<BlockId>,
    /// Whether the request requires a visible focus.
    pub focus_requested: bool,
}

impl SavedTranscriptSource {
    /// Render the selected entries and publish only visible targets and focus.
    pub fn render(
        mut self,
        session_id: &str,
    ) -> Result<(BufferSnapshot, Vec<SavedTranscriptTarget>, Option<BlockId>)> {
        let mut snapshot = preview_snapshot(session_id, self.entries)?;
        retain_visible_targets(&snapshot.block, &mut self.targets);
        keep_available_sections(&mut snapshot.block, &self.targets, None);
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
        Ok((snapshot, self.targets, focused))
    }
}

/// Prepared entry and verified targets for one saved detail.
pub struct SavedDetailSource {
    /// Prepared entry that owns the selected row.
    pub entry: TranscriptEntry,
    /// Selected row identity.
    pub block_id: BlockId,
    /// Fold choices for the selected row and its ancestors.
    pub intent: HashMap<String, bool>,
    /// Valid targets before selecting visible rows.
    pub target: Vec<SavedTranscriptTarget>,
    /// Continuation after the displayed text prefix.
    pub continuation: Option<SavedTranscriptTarget>,
}

impl SavedDetailSource {
    /// Publish the selected row and its visible descendants.
    pub fn render(mut self) -> Result<SavedTranscriptDetail> {
        let mut block = sections::saved_detail(self.entry, &self.intent)?.block;
        let Some(start) = block.iter().position(|row| row.id == self.block_id) else {
            return Ok(SavedTranscriptDetail::Missing {
                block_id: self.block_id,
            });
        };
        let end = block[start]
            .metadata
            .fold
            .first()
            .and_then(|fold| block.iter().position(|row| row.id == fold.end.block))
            .unwrap_or(start);
        block = block.drain(start..=end.max(start)).collect();
        retain_visible_targets(&block, &mut self.target);
        self.target.extend(self.continuation);
        keep_available_sections(&mut block, &self.target, Some(&self.block_id));
        Ok(SavedTranscriptDetail::Ok {
            block_id: self.block_id,
            block,
            target: self.target,
        })
    }
}

/// Result of loading one detail address from history.
pub enum SavedDetailRead {
    /// Prepared detail with a matching address and version.
    Loaded(SavedDetailSource),
    /// Requested row outside the visible history.
    Missing(BlockId),
    /// Requested row with a different committed version.
    Changed(BlockId),
}

impl SavedDetailRead {
    /// Render the detail or preserve its address validation failure.
    pub fn render(self) -> Result<SavedTranscriptDetail> {
        match self {
            Self::Loaded(source) => source.render(),
            Self::Missing(block_id) => Ok(SavedTranscriptDetail::Missing { block_id }),
            Self::Changed(block_id) => Ok(SavedTranscriptDetail::Changed { block_id }),
        }
    }
}

/// Visible text and presentation facts for a retained message.
pub struct IndexedText<'a> {
    /// Loaded text through its last complete scalar.
    pub text: &'a str,
    /// Markdown role for nonliteral text.
    pub role: Option<MarkdownRole>,
    /// Access banner for a saved prompt.
    pub access_label: Option<&'a str>,
    /// Whether the record retains unread source bytes.
    pub more: bool,
}

/// Render a saved message at its existing placement and preserve paging metadata.
pub fn render_text(
    previous: &BufferBlock,
    text: IndexedText<'_>,
    width: &WidthProfile,
    excerpts: &ExcerptCache,
) -> Result<MessageProjection> {
    let mut rendered = if let Some(label) = text.access_label {
        let mut block = TranscriptRenderer::new(width)?.prompt_with_access(
            previous.id.clone(),
            text.text,
            Some(label),
        )?;
        block
            .metadata
            .prompt_input_id
            .clone_from(&previous.metadata.prompt_input_id);
        plain_message(block)
    } else {
        render_body(previous, text.text, text.role, width, excerpts)?
    };
    message::replace(previous, &mut rendered.block, width)?;
    if let Some(node) = &mut rendered.block.metadata.node {
        node.more = text.more;
    }
    Ok(rendered)
}

/// Replace a saved summary body and repair its heading's fold endpoints.
pub fn replace_summary(
    blocks: &mut [BufferBlock],
    heading: usize,
    text: &str,
    more: bool,
    width: &WidthProfile,
) -> Result<()> {
    let (head, tail) = blocks.split_at_mut(heading + 1);
    let heading = &mut head[heading];
    let body = tail.first_mut().context("saved summary body is missing")?;
    let mut rendered = render_body(
        body,
        text,
        Some(MarkdownRole::Detail),
        width,
        &ExcerptCache::default(),
    )?;
    message::replace(body, &mut rendered.block, width)?;
    *body = rendered.block;
    heading
        .metadata
        .node
        .as_mut()
        .context("saved summary heading has no node")?
        .more = more;
    for fold in &mut heading.metadata.fold {
        if fold.end.block == body.id {
            fold.end.position.row = body.text.row_count();
        }
    }
    Ok(())
}

fn render_body(
    previous: &BufferBlock,
    text: &str,
    role: Option<MarkdownRole>,
    width: &WidthProfile,
    excerpts: &ExcerptCache,
) -> Result<MessageProjection> {
    let indent = previous
        .metadata
        .layout
        .as_ref()
        .map_or(2, |layout| layout.indent);
    let content_width = LayoutWidth::from(width).inset(indent.saturating_sub(2));
    if let Some(role) = role {
        return excerpts.render(&previous.id.0, text, role, content_width, 2, None);
    }
    Ok(plain_message(
        TranscriptRenderer::new(content_width)?.prompt(previous.id.clone(), text)?,
    ))
}

fn plain_message(block: BufferBlock) -> MessageProjection {
    MessageProjection {
        block,
        link: Vec::new(),
        syntax: None,
        tail: None,
        suggestion: None,
        target: None,
    }
}

/// Create a read-only snapshot using the live transcript section layout.
pub fn preview_snapshot(
    session_id: &str,
    mut entries: Vec<TranscriptEntry>,
) -> Result<BufferSnapshot> {
    let open = indexed_response_window(
        Vec::new(),
        entries.iter().rev().filter_map(|entry| {
            response_exchange(entry).map(|response| (entry.id.as_str(), response))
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
        TranscriptDocument::initialize(document.clone(), session_id.to_owned(), 0, entries)?;
    Ok(SectionProjection::new(&mut source, document)?
        .document
        .snapshot()?)
}

/// Determine whether the entry belongs to an exchange and contains a final response.
pub fn response_exchange(entry: &TranscriptEntry) -> Option<bool> {
    let mut exchange = false;
    for block in &entry.block {
        if block.metadata.transcript_exchange.as_deref() != Some(entry.id.as_str()) {
            continue;
        }
        exchange = true;
        if block
            .metadata
            .layout
            .as_ref()
            .and_then(|layout| layout.marker.as_ref())
            .is_some_and(|marker| marker.capture == "ForgeHarnessResponse")
        {
            return Some(true);
        }
    }
    exchange.then_some(false)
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

fn keep_available_sections(
    block: &mut [BufferBlock],
    target: &[SavedTranscriptTarget],
    expanded: Option<&BlockId>,
) {
    for block in block {
        if expanded == Some(&block.id) || target.iter().any(|target| target.block_id == block.id) {
            continue;
        }
        block.metadata.section.clear();
        if let Some(node) = &mut block.metadata.node {
            node.more = false;
        }
    }
}

fn retain_visible_targets(block: &[BufferBlock], target: &mut Vec<SavedTranscriptTarget>) {
    let visible: HashMap<_, _> = block.iter().map(|block| (&block.id, block)).collect();
    target.retain_mut(|target| {
        let Some(block) = visible.get(&target.block_id) else {
            return false;
        };
        if let DetailAddress::Body {
            next_offset,
            prefix,
            ..
        } = &mut target.address
        {
            let full = block
                .metadata
                .node
                .as_ref()
                .is_none_or(|node| node.display == NodeDisplay::Full);
            if !full {
                *next_offset = 0;
                prefix.clear();
            }
            return !full || *next_offset != 0;
        }
        true
    });
}

pub struct IndexedHistory<TextBody> {
    pub root: PathBuf,
    /// Saved owners present in the canonical document, whose entry order lives in the document.
    pub entries: HashSet<String>,
    /// Explicit fold choices needed to load a saved entry's current detail scopes.
    pub expanded: HashMap<String, HashSet<FoldId>>,
    pub body: HashMap<String, IndexedBodyPrefix>,
    pub text_body: HashMap<BlockId, TextBody>,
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

impl<TextBody> IndexedHistory<TextBody> {
    /// Merge incoming live rows into the same chronology as indexed history.
    pub fn merge<Activity>(
        &mut self,
        view: &OpenPresentation<Activity>,
        changes: Vec<TranscriptChange>,
        position: impl Fn(&str) -> Option<LivePosition>,
    ) -> Result<Vec<TranscriptChange>> {
        let read_order = || {
            view.transcript
                .entry_ids()
                .map(str::to_owned)
                .collect::<Vec<_>>()
        };
        let index_of = |order: Option<&[String]>, id: &str| {
            order.map_or_else(
                || view.transcript.entry_position(id),
                |entries| entries.iter().position(|entry| entry == id),
            )
        };
        let mut order = None;
        let mut removed_history = HashSet::new();
        let mut projected = Vec::with_capacity(changes.len());
        let mut changes = changes.into_iter();
        while let Some(change) = changes.next() {
            let change = match change {
                TranscriptChange::Insert { entry, .. } => {
                    if let Some(index) = index_of(order.as_deref(), &entry.id) {
                        if self.entries.contains(&entry.id)
                            && position(&entry.id).is_some_and(|live| live.exchange)
                        {
                            removed_history.insert(entry.id.clone());
                        }
                        projected.push(TranscriptChange::Replace { index, entry });
                        continue;
                    }
                    let live = position(&entry.id).context("new live entry is missing")?;
                    let precedes = |existing: &str| {
                        let previous = view
                            .entry
                            .get(existing)
                            .and_then(|entry| entry.order)
                            .or_else(|| position(existing).and_then(|other| other.order));
                        match (previous, live.order) {
                            (Some(previous), Some(key)) => previous <= key,
                            _ => position(existing).is_none_or(|other| other.rank <= live.rank),
                        }
                    };
                    // A single insertion can search the document directly. Only subsequent
                    // changes in the same patch need a working copy of the shifted positions.
                    let position = if order.is_none() && changes.len() == 0 {
                        view.transcript.insertion_index(precedes)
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
                    if self.entries.contains(&id) {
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
            projected.push(change);
        }
        for id in &removed_history {
            self.entries.remove(id);
            self.expanded.remove(id);
            for block in view.transcript.source_entry(id)?.block {
                self.text_body.remove(&block.id);
                self.body.remove(&block.id.0);
            }
        }
        Ok(projected)
    }
}
