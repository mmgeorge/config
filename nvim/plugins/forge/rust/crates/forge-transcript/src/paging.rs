//! Keep saved rows, live action targets and loaded message prefixes in one document.
use std::collections::{HashMap, HashSet};

use crate::InlineOutputChange;
use crate::Transcript;
use crate::entry::EntryState;
use crate::entry_document::TranscriptChange;
use crate::error::{Context, Result, ensure};
use crate::history::entry::DocumentPage;
use crate::history::{
    SavedBodyPrefix, SavedHistory, render_summary, render_text, saved_response_window,
};
use crate::render::{RenderedEntry, RenderedMessage};
use crate::saved::{DocumentBodyPage, DocumentTextBody, DocumentTextRole};
use forge_buffer::identity::{BlockId, DocumentId, FoldId, TargetId};
use forge_exchange::agent::ChildHistoryKey;

impl Transcript {
    /// Replace the displayed summary and remember its prefix for the next page.
    pub fn install_summary_page(
        &mut self,
        identity: &str,
        mut bytes: Vec<u8>,
        page: DocumentBodyPage,
    ) -> Result<()> {
        let heading_id = BlockId(identity.to_owned());
        let summary_id = BlockId(format!("{identity}:summary"));
        let previous = self
            .transcript
            .document
            .block(&summary_id)
            .context("retained summary body is missing")?;
        bytes.extend_from_slice(&page.bytes);
        let text = DocumentBodyPage::visible_text(&bytes, page.next_offset.is_some())?;
        let width = self.width();
        let rendered = render_summary(previous, text, width, &self.excerpts)?;
        let mut heading = self
            .transcript
            .document
            .block(&heading_id)
            .context("retained summary heading is missing")?
            .clone();
        heading
            .metadata
            .node
            .as_mut()
            .context("retained summary heading has no node")?
            .more = page.next_offset.is_some();
        self.replace_message(rendered.into(), Some(heading))?;
        let history = self.history.as_mut().expect("saved history is open");
        history.body.insert(
            identity.to_owned(),
            SavedBodyPrefix {
                bytes: if page.next_offset.is_some() {
                    bytes
                } else {
                    Vec::new()
                },
                next_offset: page.next_offset,
            },
        );
        Ok(())
    }

    /// Get the loaded parent history when the transcript shows the parent.
    pub fn scoped_saved_history(&self) -> Option<&SavedHistory> {
        self.history
            .as_ref()
            .filter(|_| self.selected_child.is_none())
    }

    /// Extend the live response window with visible, saved exchanges in newest-first order.
    pub fn recent_response_window(&self, live: Vec<String>) -> Vec<String> {
        let Some(history) = self.history.as_ref() else {
            return live;
        };
        saved_response_window(
            live,
            self.transcript.entry_ids().rev().filter_map(|id| {
                if !history.entries.contains_key(id) {
                    return None;
                }
                self.entry
                    .get(id)?
                    .response_exchange
                    .map(|response| (id, response))
            }),
        )
    }

    /// Replace Main's saved rows while retaining live entries and expanded folds.
    pub fn refresh_history(&mut self, page: DocumentPage, recent: Vec<String>) -> Result<()> {
        let history = self.history.as_mut().context("saved history is not open")?;
        if self.selected_child.is_some() {
            // The child took over the buffer. Main's block resources no longer exist.
            history.entries.clear();
            history.body.clear();
            history.text_body.clear();
        } else {
            let current: HashSet<_> = page
                .entries
                .iter()
                .map(|row| row.entry.id.as_str())
                .collect();
            let removed: Vec<_> = history
                .entries
                .keys()
                .filter(|id| !current.contains(id.as_str()))
                .cloned()
                .collect();
            for id in removed {
                self.remove_saved_entry(&id)?;
            }
        }
        self.install_page(page, recent)
    }

    /// Install saved rows alongside existing entries and advance the cursor after the edit.
    pub fn install_page(&mut self, mut page: DocumentPage, recent: Vec<String>) -> Result<()> {
        self.history.as_ref().context("saved history is not open")?;
        let unsettled = page.settle_responses(recent);
        for row in page.entries {
            self.replace_saved_entry(row)?;
        }
        if self.selected_child.is_none() {
            self.queue_section_refresh();
        }
        self.unsettled_exchange = unsettled;
        self.history
            .as_mut()
            .expect("saved page has a history")
            .before = page.before;
        Ok(())
    }

    /// Replace a saved entry and record the exact folds loaded with it.
    pub fn install_saved_entry(
        &mut self,
        mut row: RenderedEntry,
        folds: HashSet<FoldId>,
    ) -> Result<()> {
        let id = row.entry.id.clone();
        let history = self.history.as_ref().context("saved history is not open")?;
        // An exchange newly entering saved history keeps its live response open.
        if history.entries.contains_key(&id) && !self.unsettled_exchange.contains(&id) {
            row.settle_responses();
        }
        self.replace_saved_entry(row)?;
        let history = self.history.as_mut().expect("saved entry has a history");
        if folds.is_empty() {
            history.expanded.remove(&id);
        } else {
            history.expanded.insert(id, folds);
        }
        Ok(())
    }

    pub fn replace_saved_entry(&mut self, mut rendered: RenderedEntry) -> Result<()> {
        let id = rendered.entry.id.clone();
        let replaces = self.transcript.entry_position(&id).is_some();
        let history = self.history.as_ref().context("saved history is not open")?;
        let settling = replaces && !history.entries.contains_key(&id);
        let mut previous_blocks = Vec::new();
        let mut unloaded_nodes = HashSet::new();
        if replaces {
            for block in self.transcript.source_entry(&id)?.block {
                previous_blocks.push(block.id.clone());
                if let Some(node) = &block.metadata.node {
                    unloaded_nodes.insert(node.id.clone());
                }
                unloaded_nodes.extend(block.metadata.fold.iter().map(|fold| fold.id.clone()));
            }
        }
        let local = rendered
            .source_session
            .as_deref()
            .is_some_and(|source| self.transcript.session_id() == Some(source));
        let width = self.width();
        for block in &mut rendered.entry.block {
            let Some(body) = rendered.text_body.get_mut(&block.id) else {
                continue;
            };
            let retained = history
                .text_body
                .get(&block.id)
                .is_some_and(|previous| body.retain_prefix(previous));
            let has_suggestion = self.excerpts.has_suggestion(&block.id);
            let rendered_suggestion = rendered.suggestion.contains_key(&block.id);
            if !retained
                && (!replaces
                    || body.role == DocumentTextRole::Prompt
                    || (rendered_suggestion && !has_suggestion))
            {
                continue;
            }
            let body = &rendered.text_body[&block.id];
            let prompt = if local
                && body.role == DocumentTextRole::Response
                && !body.has_more()
                && !has_suggestion
            {
                saved_prompt(&rendered.text_body, &id)?
            } else {
                None
            };
            let message: RenderedMessage =
                render_text(block, body, width, &self.excerpts, prompt)?.into();
            for target in &block.metadata.target {
                rendered.action.remove(&target.id);
            }
            rendered
                .syntax
                .remove(&TargetId(format!("{}:markdown-syntax", block.id.0)));
            rendered.action.extend(message.action);
            rendered.syntax.extend(message.syntax);
            if let Some(source) = message.suggestion_source {
                rendered.suggestion.insert(block.id.clone(), source);
            }
            *block = message.block;
        }
        self.diff.overlay(
            &self.transcript,
            self.width(),
            self.rendered_width(),
            &mut rendered.entry.block,
            rendered.action.keys(),
        )?;
        let mut retained_syntax = HashSet::new();
        for block in &mut rendered.entry.block {
            let target = TargetId(format!("{}:markdown-syntax", block.id.0));
            if let Some(syntax) = rendered.syntax.get(&target)
                && self.syntax.get(&target) == Some(syntax)
                && let Some(previous) = self.transcript.document.block(&block.id)
                && previous.text == block.text
                && previous
                    .metadata
                    .visible_decoration
                    .starts_with(&block.metadata.visible_decoration)
            {
                block.metadata.visible_decoration = previous.metadata.visible_decoration.clone();
                retained_syntax.insert(target);
            }
        }
        for block in &rendered.entry.block {
            if let Some(node) = &block.metadata.node {
                unloaded_nodes.remove(&node.id);
            }
            for fold in &block.metadata.fold {
                unloaded_nodes.remove(&fold.id);
            }
        }
        self.input_rows
            .retain_summary_inputs(&id, &rendered.entry.block);
        let entry = EntryState::take(&mut rendered);
        if !replaces {
            let index = self.transcript.insertion_index(|existing| {
                self.entry
                    .get(existing)
                    .and_then(|entry| entry.order)
                    .is_some_and(|order| Some(order) <= entry.order)
            });
            self.transcript
                .insert_history(index, vec![rendered.entry])?;
        } else {
            self.transcript.replace_entries(vec![rendered.entry])?;
        }
        for node in unloaded_nodes {
            if settling {
                self.sections.nodes.retire(&node.0);
            } else {
                self.sections.nodes.release_source(&node.0);
            }
        }
        if let Some(previous) = self.entry.insert(id.clone(), entry) {
            for target in previous.target {
                if !rendered.action.contains_key(&target) {
                    self.diff.retire(&target);
                }
                self.action.remove(&target);
                if !retained_syntax.contains(&target) {
                    self.highlight_state.remove(&target);
                }
            }
            for target in previous.syntax {
                self.syntax.remove(&target);
                if !retained_syntax.contains(&target) {
                    self.highlight_state.remove(&target);
                }
            }
            for call in previous.tool {
                if let Some(mut retained) = self.sections.nodes.tool.remove(&call)
                    && let Some(tool) = rendered.tool.get_mut(&call)
                    && retained.retain(tool)
                {
                    *tool = retained;
                }
            }
        }
        for tool in rendered.tool.values_mut() {
            tool.set_entry(&id);
        }
        let expanded_tools: Vec<_> = rendered
            .tool
            .keys()
            .filter_map(|&call| {
                let node = format!("{call}:tool");
                (self.sections.expansion(&node) == Some(true)).then(|| {
                    let limit = self
                        .sections
                        .nodes
                        .tool_limit
                        .get(&node)
                        .copied()
                        .unwrap_or(crate::tool_output::INITIAL_INLINE_BYTES);
                    (call, limit)
                })
            })
            .collect();
        self.action.extend(rendered.action);
        self.syntax.extend(rendered.syntax);
        self.excerpts.retain_suggestions(rendered.suggestion);
        self.sections.nodes.tool.extend(rendered.tool);
        let history = self.history.as_mut().context("saved history is not open")?;
        for block in previous_blocks {
            if !rendered.text_body.contains_key(&block) {
                self.excerpts.retire_suggestion(&block);
            }
            history.text_body.remove(&block);
            history.body.remove(&block.0);
        }
        if settling {
            self.display.retire_entry(&id);
        }
        history.entries.insert(id, rendered.source_session);
        history.text_body.extend(rendered.text_body);
        for (call, limit) in expanded_tools {
            self.render_inline_output(&call, InlineOutputChange::Expansion(true), limit, 0)?;
        }
        Ok(())
    }

    pub fn remove_saved_entry(&mut self, id: &str) -> Result<bool> {
        let Some(history) = self
            .history
            .as_mut()
            .filter(|history| history.entries.contains_key(id))
        else {
            return Ok(false);
        };
        let Some(index) = self.transcript.entry_position(id) else {
            return Ok(false);
        };
        for block in self.transcript.source_entry(id)?.block {
            self.excerpts.retire_suggestion(&block.id);
            history.text_body.remove(&block.id);
            history.body.remove(&block.id.0);
        }
        self.transcript.edit(vec![TranscriptChange::Remove {
            index,
            id: id.to_owned(),
        }])?;
        self.input_rows.retire_summary_inputs(id);
        history.entries.remove(id);
        history.expanded.remove(id);
        self.sections.retire_entry(id);
        if let Some(previous) = self.entry.remove(id) {
            for target in previous.target.into_iter().chain(previous.syntax) {
                self.diff.retire(&target);
                self.action.remove(&target);
                self.syntax.remove(&target);
                self.highlight_state.remove(&target);
            }
            for call in previous.tool {
                self.sections.nodes.tool.remove(&call);
            }
        }
        Ok(true)
    }

    pub fn shows_child(
        &self,
        parent_exchange_id: &forge_provider_api::ExchangeId,
        history_key: &ChildHistoryKey,
    ) -> bool {
        self.selected_child.as_ref().is_some_and(|child| {
            &child.key == history_key && &child.parent_id == parent_exchange_id
        })
    }

    pub fn document_mut<'presentation>(
        slot: &'presentation mut Option<Self>,
        document: &DocumentId,
    ) -> Result<&'presentation mut Self> {
        let open = slot.as_mut().context("transcript is not open")?;
        ensure!(
            open.id() == document,
            "transcript document identity changed"
        );
        Ok(open)
    }
}

/// Advance a reply's comparison without loading the surrounding exchange or consulting the worktree.
pub(crate) fn advance_suggestion(open: &mut Transcript, identity: &str) -> Result<bool> {
    let Some(id) = open.sections.nodes.anchor(identity).cloned() else {
        return Ok(false);
    };
    let Some(previous) = open.transcript.document.block(&id) else {
        return Ok(false);
    };
    let Some(section) = previous
        .metadata
        .section
        .iter()
        .find(|section| section.id.0 == identity && section.more && section.id.0 != id.0)
    else {
        return Ok(false);
    };
    if !open.excerpts.has_suggestion(&id) {
        return Ok(false);
    }
    let syntax = open
        .syntax
        .get(&TargetId(format!("{}:markdown-syntax", id.0)))
        .context("missing suggestion source")?;
    let message = syntax
        .message
        .as_deref()
        .context("missing suggestion reply")?;
    let prior = open.excerpts.advance_suggestion(&id, section.revision)?;
    let width = open.width();
    let result = crate::render::replace_message_block(
        previous,
        message,
        Some(syntax.role),
        syntax.indent,
        width,
        &open.excerpts,
    )
    .and_then(|rendered| open.replace_message(rendered, None));
    if let Err(error) = result {
        open.excerpts.restore_suggestion(&id, prior);
        return Err(error);
    }
    Ok(true)
}

/// Borrow the whole authored opening when the loaded body reaches its pinned extent.
pub(crate) fn saved_prompt<'a>(
    bodies: &'a HashMap<BlockId, DocumentTextBody>,
    exchange: &str,
) -> Result<Option<&'a str>> {
    bodies
        .get(&BlockId(format!("{exchange}:prompt")))
        .filter(|body| !body.has_more())
        .map(DocumentTextBody::text)
        .transpose()
}

pub(crate) fn release_saved_summary(open: &mut Transcript, identity: &str) -> Result<()> {
    let Some(history) = open.history.as_mut() else {
        return Ok(());
    };
    if history.body.remove(identity).is_none() {
        return Ok(());
    }
    let heading = open
        .transcript
        .document
        .block(&BlockId(identity.to_owned()))
        .context("retained summary heading is missing")?;
    let mut heading = heading.clone();
    heading
        .metadata
        .node
        .as_mut()
        .context("retained summary heading has no node")?
        .more = true;
    let body = open
        .transcript
        .document
        .block(&BlockId(format!("{identity}:summary")))
        .context("retained summary body is missing")?;
    let mut block = body.clone();
    block.text = Default::default();
    block.metadata.decoration.clear();
    block.metadata.target.clear();
    open.replace_message(
        crate::render::RenderedMessage {
            block,
            action: HashMap::new(),
            syntax: HashMap::new(),
            message_tail: None,
            suggestion_source: None,
        },
        Some(heading),
    )?;
    Ok(())
}
