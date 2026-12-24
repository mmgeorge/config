//! Load a saved transcript fold or text page and issue requests for its remaining details.

use std::collections::{HashMap, HashSet};

use forge_buffer::block::BufferBlock;
use forge_buffer::identity::{BlockId, FoldId};
use forge_buffer::node::{NodeDisplay, NodeKind};
use forge_buffer::width::WidthProfile;
use forge_history::objects::ObjectStore;
use forge_history::reader::HistoryReader;
use forge_history::timeline::version::SectionSource;
use serde::{Deserialize, Serialize};

use super::entry::{self, HistoryView};
use super::{SavedDetailRead, render_summary, render_text};
use crate::entry_document::TranscriptEntry;
use crate::error::{Context, Result};
use crate::render::RenderedEntry;
use crate::saved::{DocumentBodyPage, DocumentTextBody};
use crate::sections;
use crate::source_excerpt::ExcerptCache;

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum ExpansionKind {
    Section { fold_id: FoldId },
    Body { next_offset: usize, prefix: String },
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(tag = "kind", content = "id", rename_all = "snake_case")]
enum ExpansionSource {
    Exchange(String),
    Notice(String),
    Compaction(String),
}

/// Request a fold or text page from one revision of a saved transcript row.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct SavedExpansion {
    /// Row to expand.
    pub block_id: BlockId,
    version: String,
    #[serde(rename = "owner")]
    source: ExpansionSource,
    thought_child: bool,
    #[serde(flatten)]
    kind: ExpansionKind,
}

impl SavedExpansion {
    /// Validate the revision and read the requested fold or page in the caller's saved snapshot.
    pub fn load(
        self,
        reader: &HistoryReader<'_>,
        objects: &ObjectStore,
        view: HistoryView<'_>,
    ) -> Result<SavedDetailRead> {
        let Self { block_id, version, source, thought_child, kind } = self;
        let (fold, page) = match &kind {
            ExpansionKind::Section { fold_id } => (Some(fold_id), None),
            ExpansionKind::Body { next_offset, prefix } => {
                crate::error::ensure!(
                    prefix.len() == *next_offset,
                    "saved body offset differs from its prefix"
                );
                (None, Some((*next_offset, prefix.as_str())))
            }
        };
        let mut folds = HashSet::new();
        let mut intent = HashMap::new();
        if let Some(fold) = fold {
            intent.insert(fold.0.clone(), true);
        }
        let mut check_detail = false;
        if let ExpansionSource::Exchange(exchange) = &source {
            if thought_child {
                let thought = FoldId(format!("{exchange}:exchange"));
                intent.insert(thought.0.clone(), true);
                folds.insert(thought);
            }
            if check_member(exchange, &block_id) {
                check_detail = true;
                folds.insert(FoldId(format!("{exchange}:results:checks")));
                folds.extend(fold.cloned());
            }
            if block_id.0.starts_with(&format!("{exchange}:question-set:")) {
                let questions = FoldId(format!("{exchange}:questions"));
                intent.insert(questions.0.clone(), true);
                folds.insert(questions);
            }
        }
        let report = report_notice_id(&block_id);
        if let Some(notice) = report {
            folds.insert(FoldId(notice.to_owned()));
            folds.extend(fold.cloned());
        }
        let (mut entry, selected_exchange) = match &source {
            ExpansionSource::Exchange(id) => {
                let Ok(id) = id.parse() else {
                    return Ok(SavedDetailRead::Missing(block_id));
                };
                let Some(selected) = reader.exchange(view.session_id, id)? else {
                    return Ok(SavedDetailRead::Missing(block_id));
                };
                let entry = entry::exchange_with_folds(
                    reader, objects, view, &selected, &folds, None, Some(&block_id),
                )?;
                (entry, Some(selected))
            }
            _ => {
                let Some(entry) = standalone_entry(reader, view, &source, &block_id)? else {
                    return Ok(SavedDetailRead::Missing(block_id));
                };
                (entry, None)
            }
        };
        let Some(heading) = entry
            .entry
            .block
            .iter()
            .position(|block| block.id == block_id)
        else {
            return Ok(SavedDetailRead::Missing(block_id));
        };
        let selected = &entry.entry.block[heading];
        if let Some(fold) = fold
            && !selected
                .metadata
                .fold
                .iter()
                .any(|candidate| &candidate.id == fold)
        {
            return Ok(SavedDetailRead::Missing(block_id));
        }
        let text = entry.text_body.get(&block_id);
        let Some(current) = (if let Some(body) = text.filter(|_| page.is_some()) {
            Some(text_version(body)?)
        } else {
            section_version(reader, view.session_id, &source, &entry, heading)?
        }) else {
            return Ok(SavedDetailRead::Missing(block_id));
        };
        if current != version {
            return Ok(SavedDetailRead::Changed(block_id));
        }
        if check_detail || thought_child || report.is_some() {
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

        // Keep the heading and its descendant IDs stable when another page arrives.
        let mut continuation = None;
        if let (Some(text), Some((offset, prefix))) = (text, page) {
            if offset >= text.byte_end() {
                return Ok(SavedDetailRead::Missing(block_id));
            }
            let text = text.load_next(reader, offset, prefix)?;
            let previous = &entry.entry.block[heading];
            entry.entry.block[heading] = render_text(
                previous,
                &text,
                view.width,
                &ExcerptCache::default(),
                None,
            )?
            .block;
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
            let Some(page) = DocumentBodyPage::load(
                reader,
                objects,
                view.session_id,
                &block_id,
                offset,
                sections::PAGE_BYTES,
            )?
            else {
                return Ok(SavedDetailRead::Missing(block_id));
            };
            let next = page.next_offset;
            let mut bytes = prefix.as_bytes().to_vec();
            bytes.extend(page.bytes);
            let text = DocumentBodyPage::visible_text(&bytes, next.is_some())?;
            replace_summary(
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
            // The enclosing Thought already supplied the grouped rows.
            && !fold.0.starts_with("history-tools:")
            && !fold.0.contains(":activity-group:")
            && let Some(selected) = &selected_exchange
            && folds.insert(fold.clone())
        {
            entry = entry::exchange_with_folds(
                reader, objects, view, selected, &folds, None, Some(&block_id),
            )?;
        }

        load_commentary_steers(reader, &mut entry, &block_id, view.width)?;
        // The detail reply contains only the selected block and the selected fold's visible rows.
        let expansions = Self::for_entry(
            reader,
            view.session_id,
            &entry,
            Some((&block_id, &version)),
        )?;
        let continuation = continuation.map(|prefix| {
            Self::body(block_id.clone(), source, version, prefix, thought_child)
        });
        Ok(SavedDetailRead::Loaded {
            entry: entry.entry,
            block_id,
            intent,
            expansions,
            continuation,
        })
    }

    /// Get the byte offset and text prefix for the next body page.
    pub fn continuation(&self) -> Option<(usize, &str)> {
        match &self.kind {
            ExpansionKind::Body { next_offset, prefix } => Some((*next_offset, prefix)),
            ExpansionKind::Section { .. } => None,
        }
    }

    /// Build requests for the entry's expandable rows at their saved revisions.
    pub(super) fn for_entry(
        reader: &HistoryReader<'_>,
        session_id: &str,
        entry: &RenderedEntry,
        expanded: Option<(&BlockId, &str)>,
    ) -> Result<Vec<Self>> {
        let mut expansions = Vec::new();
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
            let Some(source) = expansion_source(block) else {
                continue;
            };
            if let Some(body) = entry
                .text_body
                .get(&block.id)
                .filter(|body| body.byte_end() > 0)
            {
                let prefix = if body.has_more() {
                    body.text()?.to_owned()
                } else {
                    String::new()
                };
                expansions.push(Self::body(
                    block.id.clone(),
                    source,
                    text_version(body)?,
                    prefix,
                    thought_child,
                ));
            } else if let Some(fold) = block.metadata.fold.first() {
                // Nested results share their owning artifact's version.
                let version = match (&source, expanded) {
                    (ExpansionSource::Exchange(exchange), Some((_, version)))
                        if check_member(exchange, &block.id) || report_notice_id(&block.id).is_some() =>
                    {
                        version.to_owned()
                    }
                    _ => {
                        let Some(version) =
                            section_version(reader, session_id, &source, entry, index)?
                        else {
                            continue;
                        };
                        version
                    }
                };
                expansions.push(Self::section(
                    block.id.clone(),
                    source,
                    version,
                    fold.id.clone(),
                    thought_child,
                ));
            }
        }
        Ok(expansions)
    }

    /// Reset a summarized body's offset and drop requests for fully displayed bodies.
    pub(super) fn update_display(&mut self, block: &BufferBlock) -> bool {
        let ExpansionKind::Body { next_offset, prefix } = &mut self.kind else {
            return true;
        };
        let summarized = block
            .metadata
            .node
            .as_ref()
            .is_some_and(|node| node.display != NodeDisplay::Full);
        if summarized {
            *next_offset = 0;
            prefix.clear();
        }
        summarized || *next_offset != 0
    }

    /// Address the next byte after the complete text prefix.
    fn body(
        block_id: BlockId,
        source: ExpansionSource,
        version: String,
        prefix: String,
        thought_child: bool,
    ) -> Self {
        Self {
            block_id,
            version,
            source,
            thought_child,
            kind: ExpansionKind::Body { next_offset: prefix.len(), prefix },
        }
    }

    /// Address an available saved fold.
    fn section(
        block_id: BlockId,
        source: ExpansionSource,
        version: String,
        fold_id: FoldId,
        thought_child: bool,
    ) -> Self {
        Self {
            block_id,
            version,
            source,
            thought_child,
            kind: ExpansionKind::Section { fold_id },
        }
    }
}

fn replace_summary(
    blocks: &mut [BufferBlock],
    heading: usize,
    text: &str,
    more: bool,
    width: &WidthProfile,
) -> Result<()> {
    let (head, tail) = blocks.split_at_mut(heading + 1);
    let heading = &mut head[heading];
    let body = tail.first_mut().context("saved summary body is missing")?;
    *body = render_summary(body, text, width, &ExcerptCache::default())?.block;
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

fn standalone_entry(
    reader: &HistoryReader<'_>,
    view: HistoryView<'_>,
    source: &ExpansionSource,
    block_id: &BlockId,
) -> Result<Option<RenderedEntry>> {
    match source {
        ExpansionSource::Notice(id) if block_id.0 == format!("notice:{id}") => {
            let Ok(id) = id.parse() else { return Ok(None) };
            let Some(notice) = reader.standalone_notice(view.session_id, id)? else {
                return Ok(None);
            };
            entry::render_notice(view.width, view.session_id, None, &notice).map(Some)
        }
        ExpansionSource::Compaction(id) if block_id.0 == format!("compaction:{id}") => {
            let Ok(id) = id.parse() else { return Ok(None) };
            let Some(compaction) = reader.standalone_compaction(view.session_id, id)? else {
                return Ok(None);
            };
            entry::render_compaction(view.width, None, id, &compaction)
        }
        _ => Ok(None),
    }
}

/// Read the steer previews visible inside this commentary only.
fn load_commentary_steers(
    reader: &HistoryReader<'_>,
    entry: &mut RenderedEntry,
    id: &BlockId,
    width: &WidthProfile,
) -> Result<()> {
    let mut blocks = entry.entry.block.iter_mut();
    let Some(heading) = blocks.find(|block| block.id == *id) else {
        return Ok(());
    };
    let Some(parent_node) = heading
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
        .find(|fold| fold.id == parent_node.id)
    else {
        return Ok(());
    };
    for child in blocks {
        if child
            .metadata
            .node
            .as_ref()
            .and_then(|node| node.parent.as_ref())
            == Some(&parent_node.id)
            && let Some(body) = entry.text_body.get_mut(&child.id)
        {
            *body = body.load_next(reader, 0, "")?;
            *child = render_text(
                child,
                body,
                width,
                &ExcerptCache::default(),
                None,
            )?
            .block;
        }
        if child.id == fold.end.block {
            break;
        }
    }
    Ok(())
}

fn expansion_source(block: &BufferBlock) -> Option<ExpansionSource> {
    if let Some(exchange) = &block.metadata.transcript_exchange {
        Some(ExpansionSource::Exchange(exchange.clone()))
    } else if let Some(id) = block.id.0.strip_prefix("notice:") {
        Some(ExpansionSource::Notice(id.to_owned()))
    } else {
        block.id.0.strip_prefix("compaction:").map(|id| ExpansionSource::Compaction(id.to_owned()))
    }
}

fn section_version(
    reader: &HistoryReader<'_>,
    session_id: &str,
    source: &ExpansionSource,
    entry: &RenderedEntry,
    index: usize,
) -> Result<Option<String>> {
    if entry.entry.block[index].metadata.fold.is_empty() {
        return Ok(None);
    }
    let exchange = match source {
        ExpansionSource::Exchange(id) => Some((id.as_str(), id.parse::<i64>()?)),
        ExpansionSource::Notice(_) | ExpansionSource::Compaction(_) => None,
    };
    let Some(source) = section_source(&entry.entry, index, exchange, &entry.agent_summary_version)?
    else {
        return Ok(None);
    };
    Ok(reader.section_version(session_id, source)?)
}

fn text_version(body: &DocumentTextBody) -> Result<String> {
    Ok(forge_plan::digest_serialized(&(
        body.stream_id(),
        body.byte_end(),
        body.role,
        &body.access_label,
    ))?)
}

/// Select the history facts that determine an addressed fold's version.
fn section_source<'a>(
    entry: &'a TranscriptEntry,
    index: usize,
    exchange: Option<(&'a str, i64)>,
    agent_revision: &'a Option<String>,
) -> Result<Option<SectionSource<'a>>> {
    let blocks = &entry.block;
    let block = &blocks[index];
    let Some(fold) = block.metadata.fold.first() else {
        return Ok(None);
    };
    let key = report_notice_id(&block.id).unwrap_or(&block.id.0);
    if let Some(id) = key.strip_prefix("notice:").and_then(|id| id.parse().ok()) {
        return Ok(Some(SectionSource::Notice { id, exchange: exchange.map(|(_, id)| id) }));
    }
    if let Some(id) = key.strip_prefix("compaction:").and_then(|id| id.parse().ok()) {
        return Ok(Some(SectionSource::Compaction { id, exchange: exchange.map(|(_, id)| id) }));
    }
    let Some((identity, exchange)) = exchange else {
        return Ok(None);
    };
    let suffix = key.strip_prefix(identity).and_then(|key| key.strip_prefix(':'));
    if let Some(group) = suffix.and_then(|suffix| suffix.strip_prefix("activity-group:")) {
        let (kind, _) = group.split_once(':').context("activity group identity has no first child")?;
        let end = blocks.iter().position(|member| member.id == fold.end.block)
            .context("activity group end is missing from its entry")?;
        let members = &blocks[index + 1..=end];
        if matches!(kind, "spawned-agents" | "interacted-agents") {
            return Ok(Some(SectionSource::Children {
                revision: agent_revision,
                members: members.iter().map(|member| member.id.0.as_str()).collect(),
            }));
        }
        if matches!(kind, "skills" | "instructions") {
            let prefix = if kind == "skills" { "skill-read:" } else { "instruction-read:" };
            let ids = members.iter()
                .filter_map(|member| member.id.0.strip_prefix(prefix)?.parse::<i64>().ok())
                .collect();
            return Ok(Some(SectionSource::Activity { exchange, ids }));
        }
    }
    if key.starts_with("history-tools:") {
        let mut ids = Vec::new();
        for member in &blocks[index + 1..] {
            if let Some(id) = member.id.0.strip_prefix("display:indexed:")
                .and_then(|id| id.strip_suffix(":tool"))
                .and_then(|id| id.parse().ok())
            {
                ids.push(id);
            }
            if member.id == fold.end.block {
                break;
            }
        }
        return Ok(Some(SectionSource::Tools { exchange, ids }));
    }
    if suffix == Some("results:checks") || check_member(identity, &block.id) {
        return Ok(Some(SectionSource::Checks { exchange, identity }));
    }
    Ok(match suffix {
        Some("summary" | "initial") => Some(SectionSource::Thought { exchange, agent_revision }),
        Some("agents") => Some(SectionSource::Agents(agent_revision)),
        Some("start" | "origin" | "prompt") => Some(SectionSource::Opening(exchange)),
        Some("questions") => Some(SectionSource::Questions(exchange)),
        Some(suffix) => suffix.strip_prefix("question-set:")
            .map(|id| SectionSource::QuestionSet { exchange, id }),
        None => None,
    })
}

/// Check whether an addressed block belongs to an expanded Checks section.
fn check_member(exchange: &str, block: &BlockId) -> bool {
    block.0.strip_prefix(exchange)
        .is_some_and(|suffix| suffix.starts_with(":results:category:"))
        || block.0.starts_with("display:history:")
}

/// Find the notice containing an implementation-report block.
fn report_notice_id(block: &BlockId) -> Option<&str> {
    block.0.split_once(":report:")
        .map(|(source, _)| source)
        .filter(|source| source.starts_with("notice:"))
}
