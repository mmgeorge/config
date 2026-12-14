use std::collections::{HashMap, HashSet};

use crate::error::{Context, Result};
use forge_buffer::{
    block::BufferBlock,
    identity::{BlockId, FoldId},
    node::{NodeDisplay, NodeKind},
    patch::BufferSnapshot,
    width::WidthProfile,
};
use forge_harness_storage::projection as persisted;
use rusqlite::Connection;
use serde::{Deserialize, Serialize};

use crate::buffer::{projection::ProjectedEntry, sections, session::preview_snapshot};
use crate::storage::SqliteStore;
use forge_transcript::heading::HeadingDisplay;

use super::super::{
    activity, check::record as check, exchange::ExchangeOwner, notice,
    question::display as question,
};
use super::{Body, DocumentBodyPage, HistoryView, display};

/// One block's saved continuation or expandable section in a transcript snapshot.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct SavedTranscriptTarget {
    pub block_id: BlockId,
    version: String,
    #[serde(flatten)]
    address: DetailAddress,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum DetailAddress {
    Section {
        owner: EntryOwner,
        fold_id: FoldId,
        thought_child: bool,
    },
    Body {
        owner: EntryOwner,
        next_offset: usize,
        prefix: String,
        thought_child: bool,
    },
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "kind", content = "id", rename_all = "snake_case")]
enum EntryOwner {
    Exchange(String),
    Notice(String),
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

impl SqliteStore {
    /// Project the recorded timeline and resolve an optional focus by its owning exchange and stream.
    pub(crate) fn saved_transcript(
        &self,
        session_id: &str,
        width: &WidthProfile,
        heading_display: HeadingDisplay,
        focus: Option<(&str, &str)>,
    ) -> Result<(BufferSnapshot, Vec<SavedTranscriptTarget>, Option<BlockId>)> {
        self.read_snapshot(|| {
            let page =
                self.collapsed_document(session_id, width, heading_display, HistoryView::Recorded)?;
            let mut target = Vec::new();
            for entry in &page.entries {
                target.extend(entry_targets(&self.connection, session_id, entry, None)?);
            }
            let focused = focus.and_then(|(exchange, stream)| {
                page.entries.iter().find_map(|entry| {
                    entry
                        .entry
                        .block
                        .iter()
                        .find(|block| {
                            block.metadata.transcript_exchange.as_deref() == Some(exchange)
                                && entry
                                    .text_body
                                    .get(&block.id)
                                    .is_some_and(|body| body.stream_id == stream)
                        })
                        .map(|block| block.id.clone())
                })
            });
            let mut snapshot = preview_snapshot(session_id, page.entries)?;
            retain_visible_targets(&snapshot.block, &mut target);
            keep_available_sections(&mut snapshot.block, &target, None);
            let focused = focused.filter(|id| {
                snapshot
                    .block
                    .iter()
                    .any(|block| &block.id == id && block.text.row_count() > 0)
            });
            crate::error::ensure!(
                focus.is_none() || focused.is_some(),
                "discussion message is no longer visible in the fork's saved timeline"
            );
            Ok((snapshot, target, focused))
        })
    }

    /// Resolve and validate a single target against the session's committed visibility.
    pub(crate) fn saved_transcript_detail(
        &self,
        session_id: &str,
        width: &WidthProfile,
        heading_display: HeadingDisplay,
        target: SavedTranscriptTarget,
    ) -> Result<SavedTranscriptDetail> {
        self.read_snapshot(|| {
            self.read_saved_transcript_detail(
                display::DisplayView {
                    session_id,
                    width,
                    heading_display,
                },
                target,
            )
        })
    }

    fn read_saved_transcript_detail(
        &self,
        view: display::DisplayView<'_>,
        detail: SavedTranscriptTarget,
    ) -> Result<SavedTranscriptDetail> {
        let SavedTranscriptTarget {
            block_id,
            version,
            address,
        } = detail;
        let (owner, fold, page, thought_child) = match &address {
            DetailAddress::Section {
                owner,
                fold_id,
                thought_child,
            } => (owner, Some(fold_id), None, *thought_child),
            DetailAddress::Body {
                owner,
                next_offset,
                prefix,
                thought_child,
            } => {
                crate::error::ensure!(
                    prefix.len() == *next_offset,
                    "saved body offset differs from its prefix"
                );
                (
                    owner,
                    None,
                    Some((*next_offset, prefix.as_str())),
                    *thought_child,
                )
            }
        };
        let mut folds = HashSet::new();
        let mut intent = HashMap::new();
        if let Some(fold) = fold {
            intent.insert(fold.0.clone(), true);
        }
        if thought_child && let EntryOwner::Exchange(exchange) = owner {
            let thought = FoldId(format!("{exchange}:exchange"));
            intent.insert(thought.0.clone(), true);
            folds.insert(thought);
        }
        // A saved run, diagnostic or output is addressed inside the checks fold.
        let check_detail = matches!(owner, EntryOwner::Exchange(exchange)
            if check_member(exchange, &block_id));
        if check_detail && let EntryOwner::Exchange(exchange) = owner {
            folds.insert(FoldId(format!("{exchange}:results:checks")));
            folds.extend(fold.cloned());
        }
        let Some(mut entry) = self.saved_target_entry(view, owner, &block_id, &folds)? else {
            return Ok(SavedTranscriptDetail::Missing { block_id });
        };
        let Some(heading) = entry
            .entry
            .block
            .iter()
            .position(|block| block.id == block_id)
        else {
            return Ok(SavedTranscriptDetail::Missing { block_id });
        };
        let selected = &entry.entry.block[heading];
        if let Some(fold) = fold
            && !selected
                .metadata
                .fold
                .iter()
                .any(|candidate| &candidate.id == fold)
        {
            return Ok(SavedTranscriptDetail::Missing { block_id });
        }
        let text = entry.text_body.get(&block_id);
        let Some(current) = (if let Some(body) = text.filter(|_| page.is_some()) {
            Some(text_version(body)?)
        } else {
            section_version(&self.connection, view.session_id, owner, &entry, heading)?
        }) else {
            return Ok(SavedTranscriptDetail::Missing { block_id });
        };
        if current != version {
            return Ok(SavedTranscriptDetail::Changed { block_id });
        }
        if check_detail || thought_child {
            // Reopen the requested row's ancestors while leaving sibling sections folded.
            let mut parent = selected
                .metadata
                .node
                .as_ref()
                .and_then(|node| node.parent.as_ref());
            for ancestor in entry.entry.block[..heading].iter().rev() {
                let Some(id) = parent else { break };
                if let Some(node) = &ancestor.metadata.node
                    && node.id == *id
                {
                    intent.insert(id.0.clone(), true);
                    parent = node.parent.as_ref();
                }
            }
        }

        // Materialize the addressed range. Its anchor and descendant IDs come from the shared
        // projection so the editor can replace the same scope after a later page.
        let mut continuation = None;
        if let Some(text) = text.filter(|_| page.is_some()) {
            let (offset, prefix) = page.context("saved body has no offset")?;
            if offset >= text.byte_end {
                return Ok(SavedTranscriptDetail::Missing { block_id });
            }
            let text = text.load_next(&self.connection, offset, prefix)?;
            crate::buffer::session::saved_text_page(
                &mut entry.entry.block[heading],
                &text,
                view.width,
            )?;
            if let Some(node) = &entry.entry.block[heading].metadata.node {
                intent.insert(node.id.0.clone(), true);
            }
            if text.has_more() {
                continuation = Some(text.text()?.to_owned());
            }
        } else if selected
            .metadata
            .fold
            .iter()
            .any(|fold| fold.end.block.0 == format!("{}:summary", block_id.0))
        {
            let (offset, prefix) = page.unwrap_or((0, ""));
            let Some(page) = display::body_page(
                &self.connection,
                &self.objects,
                view.session_id,
                &block_id,
                offset,
                sections::PAGE_BYTES,
            )?
            else {
                return Ok(SavedTranscriptDetail::Missing { block_id });
            };
            let next = page.next_offset;
            let mut bytes = prefix.as_bytes().to_vec();
            bytes.extend(page.bytes);
            let text = DocumentBodyPage::visible_text(&bytes, next.is_some())?;
            crate::buffer::session::saved_summary_page(
                &mut entry.entry.block,
                heading,
                text,
                next.is_some(),
                view.width,
            )?;
            intent.insert(block_id.0.clone(), true);
            if next.is_some() {
                continuation = Some(text.to_owned());
            }
        } else if let Some(fold) = fold
            && !fold.0.starts_with("history-tools:")
            && folds.insert(fold.clone())
        {
            let Some(expanded) = self.saved_target_entry(view, owner, &block_id, &folds)? else {
                return Ok(SavedTranscriptDetail::Missing { block_id });
            };
            entry = expanded;
        }

        self.load_commentary_steers(&mut entry, &block_id, view.width)?;
        // The detail reply contains only the selected block and the selected fold's visible rows.
        let target = entry_targets(
            &self.connection,
            view.session_id,
            &entry,
            Some((&block_id, &version)),
        )?;
        let mut block = sections::saved_detail(entry.entry, &intent)?.block;
        let Some(start) = block.iter().position(|block| block.id == block_id) else {
            return Ok(SavedTranscriptDetail::Missing { block_id });
        };
        let end = block[start]
            .metadata
            .fold
            .first()
            .and_then(|fold| block.iter().position(|block| block.id == fold.end.block))
            .unwrap_or(start);
        block = block.drain(start..=end.max(start)).collect();
        let mut target = target;
        retain_visible_targets(&block, &mut target);
        if let Some(prefix) = continuation {
            target.push(SavedTranscriptTarget {
                block_id: block_id.clone(),
                version,
                address: DetailAddress::Body {
                    owner: owner.clone(),
                    next_offset: prefix.len(),
                    prefix,
                    thought_child,
                },
            });
        }
        keep_available_sections(&mut block, &target, Some(&block_id));
        Ok(SavedTranscriptDetail::Ok {
            block_id,
            block,
            target,
        })
    }

    /// Read the steer previews visible inside this commentary only.
    fn load_commentary_steers(
        &self,
        entry: &mut ProjectedEntry,
        id: &BlockId,
        width: &WidthProfile,
    ) -> Result<()> {
        let mut blocks = entry.entry.block.iter_mut();
        let Some(heading) = blocks.find(|block| block.id == *id) else {
            return Ok(());
        };
        let Some(owner) = heading
            .metadata
            .node
            .as_ref()
            .filter(|node| node.kind == NodeKind::Thought)
        else {
            return Ok(());
        };
        let Some(fold) = heading
            .metadata
            .fold
            .iter()
            .find(|fold| fold.id == owner.id)
        else {
            return Ok(());
        };
        for child in blocks {
            if child
                .metadata
                .node
                .as_ref()
                .and_then(|node| node.parent.as_ref())
                == Some(&owner.id)
                && let Some(body) = entry.text_body.get_mut(&child.id)
            {
                *body = body.load_next(&self.connection, 0, "")?;
                crate::buffer::session::saved_text_page(child, body, width)?;
            }
            if child.id == fold.end.block {
                break;
            }
        }
        Ok(())
    }

    fn saved_target_entry(
        &self,
        view: display::DisplayView<'_>,
        owner: &EntryOwner,
        block_id: &BlockId,
        folds: &HashSet<FoldId>,
    ) -> Result<Option<ProjectedEntry>> {
        let connection = &self.connection;
        match owner {
            EntryOwner::Exchange(exchange) => {
                let Ok(exchange) = exchange.parse() else {
                    return Ok(None);
                };
                display::expanded_saved_exchange(
                    display::DisplayReader {
                        connection,
                        objects: &self.objects,
                        root: &self.data_root,
                    },
                    view,
                    exchange,
                    folds,
                    None,
                    Some(block_id),
                )
            }
            EntryOwner::Notice(id) => {
                let Ok(id) = id.parse() else { return Ok(None) };
                if block_id.0 != format!("notice:{id}") {
                    return Ok(None);
                }
                let Some(notice) = display::visible_notice(connection, view.session_id, id)? else {
                    return Ok(None);
                };
                if notice.exchange_id.is_some() {
                    return Ok(None);
                }
                let renderer = forge_transcript::transcript::TranscriptRenderer::new(view.width)?;
                display::render_notice(view.width, &renderer, view.session_id, None, &notice)
                    .map(Some)
            }
            EntryOwner::Compaction(id) => {
                let Ok(id) = id.parse() else { return Ok(None) };
                if block_id.0 != format!("compaction:{id}") {
                    return Ok(None);
                }
                if !persisted::standalone_compaction(connection, view.session_id, id)? {
                    return Ok(None);
                }
                let Some(compaction) =
                    activity::visible_local_compaction_by_id(connection, view.session_id, id)?
                else {
                    return Ok(None);
                };
                display::activity_render::render_compaction(view.width, None, id, &compaction)
            }
        }
    }
}

/// Identify nested check groups and command outputs assigned by the history display registry.
fn check_member(exchange: &str, block: &BlockId) -> bool {
    block
        .0
        .strip_prefix(exchange)
        .is_some_and(|suffix| suffix.starts_with(":results:category:"))
        || block.0.starts_with("display:history:")
}

fn entry_targets(
    connection: &Connection,
    session_id: &str,
    entry: &ProjectedEntry,
    expanded: Option<(&BlockId, &str)>,
) -> Result<Vec<SavedTranscriptTarget>> {
    let mut target = Vec::new();
    let mut thought_nodes = HashSet::new();
    for (index, block) in entry.entry.block.iter().enumerate() {
        let node = block.metadata.node.as_ref();
        let thought_child = node
            .and_then(|node| node.parent.as_ref())
            .is_some_and(|parent| thought_nodes.contains(parent));
        if let Some(node) = node
            && (thought_child || node.kind == NodeKind::Exchange)
        {
            thought_nodes.insert(&node.id);
        }
        if expanded.is_some_and(|(id, _)| id == &block.id) {
            continue;
        }
        let owner = if let Some(exchange) = &block.metadata.transcript_exchange {
            EntryOwner::Exchange(exchange.clone())
        } else if let Some(id) = block.id.0.strip_prefix("notice:") {
            EntryOwner::Notice(id.to_owned())
        } else if let Some(id) = block.id.0.strip_prefix("compaction:") {
            EntryOwner::Compaction(id.to_owned())
        } else {
            continue;
        };
        if let Some(body) = entry
            .text_body
            .get(&block.id)
            .filter(|body| body.byte_end > 0)
        {
            let prefix = if body.has_more() {
                body.text()?.to_owned()
            } else {
                String::new()
            };
            target.push(SavedTranscriptTarget {
                block_id: block.id.clone(),
                version: text_version(body)?,
                address: DetailAddress::Body {
                    owner,
                    next_offset: prefix.len(),
                    prefix,
                    thought_child,
                },
            });
        } else if let Some(fold) = block.metadata.fold.first() {
            // All nested results share their owning check artifacts' version.
            let version = match (&owner, expanded) {
                (EntryOwner::Exchange(exchange), Some((_, version)))
                    if check_member(exchange, &block.id) =>
                {
                    version.to_owned()
                }
                _ => {
                    let Some(version) =
                        section_version(connection, session_id, &owner, entry, index)?
                    else {
                        continue;
                    };
                    version
                }
            };
            target.push(SavedTranscriptTarget {
                block_id: block.id.clone(),
                version,
                address: DetailAddress::Section {
                    owner,
                    fold_id: fold.id.clone(),
                    thought_child,
                },
            });
        }
    }
    Ok(target)
}

fn section_version(
    connection: &Connection,
    session_id: &str,
    owner: &EntryOwner,
    entry: &ProjectedEntry,
    index: usize,
) -> Result<Option<String>> {
    let blocks = &entry.entry.block;
    let block = &blocks[index];
    let key = block.id.0.as_str();
    if block.metadata.fold.is_empty() {
        return Ok(None);
    }
    let exchange_id = match owner {
        EntryOwner::Exchange(exchange) => Some(exchange.parse::<i64>()?),
        EntryOwner::Notice(_) | EntryOwner::Compaction(_) => None,
    };
    if let Some(id) = key.strip_prefix("notice:").and_then(|id| id.parse().ok()) {
        let notice = match exchange_id {
            Some(exchange_id) => display::exchange_notice(connection, exchange_id, id)?,
            None => display::visible_notice(connection, session_id, id)?,
        };
        return notice.map(|notice| fingerprint(&notice)).transpose();
    }
    if let Some(id) = key
        .strip_prefix("compaction:")
        .and_then(|id| id.parse().ok())
    {
        let compaction = match exchange_id {
            Some(exchange_id) => display::exchange_compaction(connection, exchange_id, id)?,
            None => activity::visible_local_compaction_by_id(connection, session_id, id)?,
        };
        return compaction
            .map(|compaction| fingerprint(&compaction))
            .transpose();
    }
    let (EntryOwner::Exchange(exchange), Some(exchange_id)) = (owner, exchange_id) else {
        return Ok(None);
    };
    if let Some(group) = key
        .strip_prefix(exchange)
        .and_then(|key| key.strip_prefix(":activity-group:"))
    {
        let (kind, _) = group
            .split_once(':')
            .context("activity group identity has no first child")?;
        let end = blocks
            .iter()
            .position(|member| member.id == block.metadata.fold[0].end.block)
            .context("activity group end is missing from its projected entry")?;
        let members = &blocks[index + 1..=end];
        if matches!(kind, "skills" | "instructions") {
            let prefix = if kind == "skills" {
                "skill-read:"
            } else {
                "instruction-read:"
            };
            let ids = members
                .iter()
                .filter_map(|member| {
                    member
                        .id
                        .0
                        .strip_prefix(prefix)
                        .and_then(|id| id.parse::<i64>().ok())
                })
                .collect::<HashSet<_>>();
            let rows: Vec<_> = activity::exchange(connection, exchange_id)?
                .into_iter()
                .filter(|row| ids.contains(&row.id))
                .collect();
            return fingerprint(&rows).map(Some);
        }
        if matches!(kind, "spawned-agents" | "resumed-agents") {
            let ids = members
                .iter()
                .filter_map(|member| {
                    member
                        .id
                        .0
                        .strip_prefix(&format!("{exchange}:saved-agent-reference:"))
                        .and_then(|id| id.parse::<i64>().ok())
                })
                .collect::<HashSet<_>>();
            let source_session = persisted::source_session(connection, exchange_id)?;
            let references = forge_harness_storage::delegation::history::parent_references(
                connection,
                ExchangeOwner {
                    session_id: &source_session,
                    exchange_id: exchange,
                },
                false,
            )?;
            let rows: Vec<_> = references
                .into_iter()
                .filter(|reference| ids.contains(&reference.row_id))
                .map(|reference| {
                    (
                        reference.row_id,
                        reference.display_at_ms,
                        reference.name,
                        reference.provider,
                        reference.profile,
                        reference.model_id,
                        reference.service_tier,
                    )
                })
                .collect();
            return fingerprint(&rows).map(Some);
        }
    }
    if key.starts_with("history-tools:") {
        let end = &block.metadata.fold[0].end.block;
        let mut inherited_tools = None;
        let mut tools = Vec::new();
        for member in &blocks[index + 1..] {
            if let Some(id) = member
                .id
                .0
                .strip_prefix("display:indexed:")
                .and_then(|id| id.strip_suffix(":tool"))
                .and_then(|id| id.parse().ok())
            {
                let tool = match activity::visible_local_tool_by_id(connection, session_id, id)? {
                    Some(tool) => tool,
                    None => {
                        if inherited_tools.is_none() {
                            inherited_tools = Some(
                                activity::exchange(connection, exchange_id)?
                                    .into_iter()
                                    .filter_map(|row| match row.activity {
                                        activity::Activity::Tool(tool) => Some((row.id, tool)),
                                        _ => None,
                                    })
                                    .collect::<HashMap<_, _>>(),
                            );
                        }
                        let Some(tool) =
                            inherited_tools.as_mut().and_then(|tools| tools.remove(&id))
                        else {
                            return Ok(None);
                        };
                        tool
                    }
                };
                tools.push((id, tool));
            }
            if &member.id == end {
                break;
            }
        }
        return fingerprint(&tools).map(Some);
    }
    if key.strip_prefix(exchange) == Some(":results:checks") || check_member(exchange, &block.id) {
        let source_session_id = persisted::source_session(connection, exchange_id)?;
        let runs = check::runs_in_order(
            connection,
            ExchangeOwner {
                session_id: &source_session_id,
                exchange_id: exchange,
            },
        )?;
        return fingerprint(&runs).map(Some);
    }
    match key
        .strip_prefix(exchange)
        .and_then(|key| key.strip_prefix(':'))
    {
        Some("summary" | "initial") => {
            let activity = activity::exchange(connection, exchange_id)?;
            let mut questions = question::list(connection, &[exchange_id])?;
            questions.retain(|question| question.exchange_id == exchange_id);
            let mut notices = notice::current_for_exchanges(connection, &[exchange_id])?;
            notices.retain(|notice| {
                matches!(
                    notice.kind,
                    notice::NoticeKind::Status(notice::StatusNotice::ApprovalTimeout)
                )
            });
            return fingerprint(&(activity, questions, notices)).map(Some);
        }
        Some("agents") => {
            if let Some(version) = &entry.agent_summary_version {
                return Ok(Some(version.clone()));
            }
            return fingerprint(&display::saved_agents(connection, exchange_id)?).map(Some);
        }
        Some("start" | "origin" | "prompt") => {
            let source = persisted::opening_version(connection, exchange_id)?;
            let questions = question::list(connection, &[exchange_id])?;
            return fingerprint(&(source, questions)).map(Some);
        }
        Some(suffix) if suffix.starts_with("question-set:") => {
            let set_id = suffix.trim_start_matches("question-set:");
            let questions: Vec<_> = question::list(connection, &[exchange_id])?
                .into_iter()
                .filter(|question| question.question_set_id == set_id)
                .collect();
            let detail = questions
                .iter()
                .map(|question| question::detail_version(connection, question))
                .collect::<forge_harness_storage::Result<Vec<_>>>()?;
            return fingerprint(&(questions, detail)).map(Some);
        }
        _ => {}
    }
    Ok(None)
}

fn text_version(body: &super::DocumentTextBody) -> Result<String> {
    fingerprint(&(
        &body.stream_id,
        body.byte_end,
        body.role,
        &body.access_label,
    ))
}

fn fingerprint(value: &impl Serialize) -> Result<String> {
    Ok(forge_plan::digest_serialized(value)?)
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

impl super::DocumentTextBody {
    fn load_next(&self, connection: &Connection, offset: usize, prefix: &str) -> Result<Self> {
        let source = Body {
            stream_id: &self.stream_id,
            byte_end: Some(self.byte_end),
        };
        // The previous reply retained the prefix in the view. Fetch only the next range
        // and render with that prefix so Markdown can cross page boundaries.
        let mut bytes = prefix.as_bytes().to_vec();
        bytes.extend(
            source
                .read(connection, offset, sections::PAGE_BYTES)?
                .content,
        );
        Ok(Self {
            stream_id: self.stream_id.clone(),
            byte_end: self.byte_end,
            bytes: bytes.into(),
            role: self.role,
            access_label: self.access_label.clone(),
        })
    }
}
