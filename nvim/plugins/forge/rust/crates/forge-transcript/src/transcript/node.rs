//! Expand local content directly and request only the missing part of a saved entry.
use std::collections::HashSet;

use forge_buffer::identity::{BlockId, FoldId};
use forge_buffer::node::NodeKind;
use forge_exchange::checks::LiveCheckRuns;
use forge_history::{objects::ObjectStore, reader::HistoryReader};

use crate::error::{Context, Result, ensure};
use crate::history::entry::{HistoryView, exchange_with_folds};
use crate::history::render_text;
use crate::identity::DisplayId;
use crate::nodes::{NodeAction, NodeRequest};
use crate::paging::{advance_suggestion, release_saved_summary, saved_prompt};
use crate::render::{RenderedEntry, RenderedMessage};
use crate::saved::{DocumentBodyPage, DocumentTextBody, DocumentTextRole};
use crate::sections::{PAGE_BYTES, SectionRequest};
use crate::tool_output::INITIAL_INLINE_BYTES;
use crate::{InlineOutputChange, Transcript};

/// The saved source needed by one fold change or request for more bytes.
#[derive(PartialEq)]
pub enum SavedNode {
    Fold {
        exchange: String,
        choices: HashSet<FoldId>,
    },
    Text(DocumentTextBody),
    Summary(usize),
}

/// A saved fold may also expose a deferred notice summary.
#[derive(Default)]
pub struct NodePage {
    fold: Option<(Box<RenderedEntry>, HashSet<FoldId>)>,
    text: Option<DocumentTextBody>,
    summary: Option<DocumentBodyPage>,
}

impl Transcript {
    /// Reject stale intent before requesting any saved content.
    pub fn admit_node(&self, request: &NodeRequest) -> Result<bool> {
        if !self.sections.admit(
            &request.view,
            request.sequence,
            &request.node,
            request.generation,
        )? {
            return Ok(false);
        }
        ensure!(
            (1..=8192).contains(&request.rows),
            "node row budget exceeds layout limits"
        );
        request.width.validate()?;
        Ok(true)
    }

    /// Capture just the fold or byte cursor that must remain current while reading.
    pub fn saved_node(&self, request: &NodeRequest) -> Option<SavedNode> {
        let history = self.scoped_saved_history()?;
        let node = &request.node;
        let (expanded, more) = request.intent();
        if !more && let Some(fold) = self.saved_fold(node, expanded) {
            return Some(fold);
        }
        if !expanded || (more && self.sections.expansion(node) == Some(false)) {
            return None;
        }
        if more
            && let Some(text) = history.text_body.get(&BlockId(node.clone()))
            && text.has_more()
        {
            return Some(SavedNode::Text(text.clone()));
        }
        self.summary_offset(node, more).map(SavedNode::Summary)
    }

    /// Install the selected source and update the visible sections in the same edit.
    pub fn apply_node(&mut self, request: NodeRequest, page: NodePage, now_ms: i64) -> Result<()> {
        let (expanded, more) = request.intent();
        if let Some((row, choices)) = page.fold {
            self.install_saved_entry(*row, choices)?;
        }
        if !expanded {
            self.update_saved_text(&request.node, None)?;
            release_saved_summary(self, &request.node)?;
        }
        self.expand_tool(&request.node, expanded, more, now_ms)?;
        let source_advanced = if let Some(text) = page.text {
            self.update_saved_text(&request.node, Some(text))?;
            true
        } else if let Some(summary) = page.summary {
            self.install_summary(&request.node, summary)?;
            true
        } else {
            more && self.sections.expansion(&request.node) != Some(false)
                && advance_suggestion(self, &request.node)?
        };
        self.sections.set_after_source_page(
            &mut self.transcript,
            SectionRequest {
                view: request.view,
                sequence: request.sequence,
                id: &request.node,
                expanded,
                more,
                page: Some((request.rows, request.width)),
            },
            source_advanced,
        )?;
        self.queue_section_refresh();
        Ok(())
    }

    fn expand_tool(&mut self, node: &str, expanded: bool, more: bool, now_ms: i64) -> Result<()> {
        let Some(call) = DisplayId::from_node(node) else {
            return Ok(());
        };
        if !self.sections.nodes.tool.contains_key(&call)
            || (!more && self.sections.expansion(node) == Some(expanded))
        {
            return Ok(());
        }
        let limit = if more {
            self.sections
                .nodes
                .tool_limit
                .get(node)
                .copied()
                .unwrap_or(INITIAL_INLINE_BYTES)
                .saturating_add(INITIAL_INLINE_BYTES)
        } else {
            INITIAL_INLINE_BYTES
        };
        self.render_inline_output(
            &call,
            InlineOutputChange::Expansion(expanded),
            limit,
            now_ms,
        )
    }

    fn saved_fold(&self, node: &str, expanded: bool) -> Option<SavedNode> {
        let history = self.history.as_ref()?;
        let exchange_id = self.sections.entry_for_node(node)?;
        if !history.entries.contains_key(exchange_id) {
            return None;
        }
        match self.sections.nodes.kind(node)? {
            // The outer exchange already loaded nested commentary and tool groups.
            NodeKind::Exchange => {}
            NodeKind::Group if saved_group(node, exchange_id) => {}
            _ => return None,
        }
        let fold = FoldId(node.to_owned());
        let mut choices = history
            .expanded
            .get(exchange_id)
            .cloned()
            .unwrap_or_default();
        let changed = if expanded {
            choices.insert(fold)
        } else {
            choices.remove(&fold)
        };
        changed.then(|| SavedNode::Fold {
            exchange: exchange_id.to_owned(),
            choices,
        })
    }

    fn update_saved_text(&mut self, node: &str, next: Option<DocumentTextBody>) -> Result<()> {
        let id = BlockId(node.to_owned());
        let Some(history) = self.history.as_mut() else {
            return Ok(());
        };
        let Some(source) = history.text_body.get_mut(&id) else {
            return Ok(());
        };
        if let Some(next) = next {
            *source = next;
        } else if !source.release_prefix() {
            return Ok(());
        }
        if source.role == DocumentTextRole::Response && source.has_more() {
            self.excerpts.retire_suggestion(&id);
        }
        let history = self
            .history
            .as_ref()
            .expect("authored body has saved history");
        let source = &history.text_body[&id];
        let previous = self
            .transcript
            .document
            .block(&id)
            .context("authored body is missing")?;
        let exchange_id = self
            .transcript
            .entry_for_block(&id)
            .context("authored body has no exchange")?;
        let local = history
            .entries
            .get(exchange_id)
            .and_then(Option::as_deref)
            .is_some_and(|session| self.transcript.session_id() == Some(session));
        let prompt = if local && source.role == DocumentTextRole::Response && !source.has_more() {
            saved_prompt(&history.text_body, exchange_id)?
        } else {
            None
        };
        let completed_opening = (local
            && !source.has_more()
            && source.role == DocumentTextRole::Prompt
            && id.0 == format!("{exchange_id}:prompt"))
        .then(|| exchange_id.to_owned());
        let rendered = render_text(previous, source, self.width(), &self.excerpts, prompt)?;
        self.replace_message(rendered.into(), None)?;
        if let Some(exchange_id) = completed_opening {
            self.refresh_saved_suggestion(&exchange_id)?;
        }
        Ok(())
    }

    fn refresh_saved_suggestion(&mut self, exchange_id: &str) -> Result<()> {
        use forge_markdown::suggestion::SUGGESTION_LANGUAGE;

        let history = self.history.as_ref().expect("saved opening has a history");
        let Some(prompt) = saved_prompt(&history.text_body, exchange_id)? else {
            return Ok(());
        };
        for block in self.transcript.source_entry(exchange_id)?.block {
            let Some(body) = history.text_body.get(&block.id) else {
                continue;
            };
            if body.role != DocumentTextRole::Response
                || body.has_more()
                || self.excerpts.has_suggestion(&block.id)
                || !body.text()?.contains(SUGGESTION_LANGUAGE)
            {
                continue;
            }
            let rendered: RenderedMessage =
                render_text(block, body, self.width(), &self.excerpts, Some(prompt))?.into();
            if rendered.suggestion_source.is_some() {
                self.replace_message(rendered, None)?;
                return Ok(());
            }
        }
        Ok(())
    }

    /// Get the next offset for a visible deferred summary, if the request can advance it.
    pub(crate) fn summary_offset(&self, node: &str, more: bool) -> Option<usize> {
        let history = self.scoped_saved_history()?;
        if !summary_heading(node) {
            return None;
        }
        self.transcript
            .document
            .block(&BlockId(format!("{node}:summary")))?;
        match history.body.get(node) {
            None => Some(0),
            Some(body) if more => body.next_offset,
            Some(_) => None,
        }
    }

    /// Append bytes to the current summary and keep its next cursor with the rendered text.
    pub(crate) fn install_summary(&mut self, node: &str, page: DocumentBodyPage) -> Result<()> {
        let history = self
            .scoped_saved_history()
            .context("saved history is not open")?;
        let bytes = history
            .body
            .get(node)
            .map_or_else(Vec::new, |body| body.bytes.clone());
        self.install_summary_page(node, bytes, page)
    }
}

impl NodeRequest {
    fn intent(&self) -> (bool, bool) {
        match self.action {
            NodeAction::SetExpansion { expanded } => (expanded, false),
            NodeAction::LoadMore => (true, true),
            NodeAction::RetryLoading => (true, false),
        }
    }
}

impl SavedNode {
    /// Read a fold and its visible body together in the caller's history snapshot.
    pub fn load(
        &self,
        reader: &HistoryReader<'_>,
        objects: &ObjectStore,
        view: HistoryView<'_>,
        request: &NodeRequest,
        checks: &LiveCheckRuns,
    ) -> Result<NodePage> {
        let mut page = NodePage::default();
        let offset = match self {
            Self::Fold { exchange, choices } => {
                let id = exchange.parse().context("invalid saved exchange ID")?;
                let Some(selected) = reader.exchange(view.session_id, id)? else {
                    return Ok(page);
                };
                let row =
                    exchange_with_folds(reader, objects, view, &selected, choices, Some(checks))?;
                let summary = request.intent().0
                    && summary_heading(&request.node)
                    && row.entry.block.iter().any(|block| {
                        block.id.0.strip_suffix(":summary") == Some(request.node.as_str())
                    });
                page.fold = Some((Box::new(row), choices.clone()));
                summary.then_some(0)
            }
            Self::Text(text) => {
                page.text = Some(text.load_more(reader)?);
                None
            }
            Self::Summary(offset) => Some(*offset),
        };
        if let Some(offset) = offset {
            page.summary = Some(
                DocumentBodyPage::load(
                    reader,
                    objects,
                    view.session_id,
                    &BlockId(request.node.clone()),
                    offset,
                    PAGE_BYTES,
                )?
                .context("retained summary is outside the visible transcript")?,
            );
        }
        Ok(page)
    }
}

fn summary_heading(node: &str) -> bool {
    node.starts_with("notice:")
        || node.starts_with("compaction:")
        || node.ends_with(":start")
        || node.ends_with(":origin")
        || node.ends_with(":prompt")
}

fn saved_group(node: &str, exchange_id: &str) -> bool {
    node.strip_suffix(":agents") == Some(exchange_id)
        || node.strip_suffix(":questions") == Some(exchange_id)
        || node.ends_with(":results:checks")
        || node
            .strip_prefix(exchange_id)
            .is_some_and(|suffix| suffix.starts_with(":question-set:"))
        || (exchange_id.parse::<i64>().is_ok()
            && node
                .strip_prefix("notice:")
                .is_some_and(|id| !id.contains(':')))
        || node.ends_with(":request")
}
