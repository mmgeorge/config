use super::source_sequence::{SourceHandle, SourceOrder, SourcePosition};
use super::tool_duration::ToolDurationIndex;
use super::{Exchange, ExchangeInput, ExchangeNode, InputIntent};
use crate::error::{Context, Result, ensure};
use crate::turn::{MessageState, ToolCall, ToolStore, TurnItem};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::ops::Bound;
use std::sync::Arc;

mod tools;

/// Orders visible exchange content independently of provider execution boundaries.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum ExchangeEntry {
    Commentary { commentary: Commentary },
    Steering { id: String },
    Response { id: String },
    Event { id: String },
}

#[derive(Clone, Debug, Deserialize, Serialize)]
/// Owns activity records for one commentary without duplicating provider payloads.
pub struct Commentary {
    pub id: String,
    pub source: CommentarySource,
    pub tool: Vec<CommentaryTools>,
    /// Locate the latest group admitted for each turn without walking the commentary's history.
    #[serde(skip)]
    pub(super) tool_group_by_turn: HashMap<String, usize>,
    #[serde(default)]
    pub check: Vec<Arc<crate::checks::CheckRun>>,
}

impl PartialEq for Commentary {
    /// Compare published fields independently of cached state.
    fn eq(&self, other: &Self) -> bool {
        let Self {
            id,
            source,
            tool,
            tool_group_by_turn: _,
            check,
        } = self;
        *id == other.id && *source == other.source && *tool == other.tool && *check == other.check
    }
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum CommentarySource {
    Provider { turn_id: String, message_id: String },
    Initial { anchor: String },
}

#[derive(Clone, Debug, Deserialize, Serialize, PartialEq)]
pub struct CommentaryTools {
    pub turn_id: String,
    pub store: ToolStore,
}

/// Keep ordering separate from identity so inserting a row preserves unrelated tool handles.
#[derive(Clone, Debug, Default)]
pub struct EntryList {
    ordered: BTreeMap<EntryPosition, ExchangeEntry>,
    by_id: HashMap<String, EntryPosition>,
    next: usize,
}

pub(super) type EntryPosition = (Option<SourceOrder>, usize);

/// Locate an item in stable commentary, group, and admission order.
#[derive(Clone, Debug, Eq, Ord, PartialEq, PartialOrd)]
struct ToolPosition {
    entry: EntryPosition,
    group: usize,
    item: usize,
}

/// Order active calls by native start time, breaking ties in transcript order.
#[derive(Clone, Debug, Eq, Ord, PartialEq, PartialOrd)]
struct RunningToolPosition {
    started_at_ms: Option<i64>,
    position: ToolPosition,
}

/// Keep the original lifecycle of each tool whose execution was settled.
pub(super) struct ToolSettlement(Vec<(ToolPosition, crate::turn::ToolFinishUndo)>);

/// Track the entry allocator and cached response transition across provisional settlement.
#[derive(Debug)]
pub(super) struct MessageEntrySettlement {
    next: usize,
    has_final_assistant: bool,
}

impl RunningToolPosition {
    fn for_tool(position: &ToolPosition, tool: &ToolCall) -> Option<Self> {
        (tool.state() == crate::turn::ToolState::Running).then(|| Self {
            started_at_ms: tool.started_at_ms,
            position: position.clone(),
        })
    }
}

impl EntryList {
    /// Visit entries in transcript order.
    pub fn iter(&self) -> impl DoubleEndedIterator<Item = &ExchangeEntry> + ExactSizeIterator {
        self.ordered.values()
    }

    pub(super) fn insert(
        &mut self,
        anchor: Option<SourceOrder>,
        entry: ExchangeEntry,
    ) -> EntryPosition {
        let position = (anchor, self.next);
        self.next += 1;
        self.by_id.insert(entry.id().to_owned(), position.clone());
        self.ordered.insert(position.clone(), entry);
        position
    }

    fn remove(&mut self, position: &EntryPosition) {
        if let Some(entry) = self.ordered.remove(position) {
            self.by_id.remove(entry.id());
        }
    }
}

impl PartialEq for EntryList {
    /// Compare source order independently of the backing slots and lookup indexes.
    fn eq(&self, other: &Self) -> bool {
        self.iter().eq(other.iter())
    }
}

impl Serialize for EntryList {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.collect_seq(self.iter())
    }
}

impl<'de> Deserialize<'de> for EntryList {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let mut entries = Self::default();
        for entry in Vec::<ExchangeEntry>::deserialize(deserializer)? {
            entries.insert(None, entry);
        }
        Ok(entries)
    }
}

/// Index the source order and ownership of live exchange content.
#[derive(Clone, Debug, Default)]
pub struct ContentIndex {
    pub(super) approval_resolution: HashMap<String, usize>,
    pub(super) turn: HashMap<String, usize>,
    pub(super) compactions: BTreeSet<SourcePosition>,
    tools: HashMap<String, HashMap<String, ToolPosition>>,
    running_tools: BTreeSet<RunningToolPosition>,
    tool_duration: ToolDurationIndex,
    nodes: HashMap<String, SourceHandle>,
    pub(super) turn_nodes: HashMap<String, BTreeSet<SourcePosition>>,
    pub(super) input_positions: BTreeSet<SourcePosition>,
    pub(super) awaiting_input: BTreeSet<SourcePosition>,
    pub(super) input_by_submission:
        HashMap<forge_provider_api::SubmissionId, BTreeSet<SourcePosition>>,
    pub(super) restarted_inputs: HashMap<forge_provider_api::SubmissionId, BTreeSet<SourceHandle>>,
    pub(super) consumption_anchors: HashMap<
        forge_provider_api::SubmissionId,
        HashMap<forge_provider_api::InvocationScope, BTreeSet<SourcePosition>>,
    >,
    question_calls: BTreeSet<SourcePosition>,
    question_replies: BTreeSet<SourcePosition>,
    question_rows: BTreeSet<SourcePosition>,
    boundaries: BTreeSet<EntryPosition>,
    commentary: BTreeSet<EntryPosition>,
    check_positions: HashMap<String, EntryPosition>,
    responses: BTreeSet<SourcePosition>,
    selected_response: Option<SourcePosition>,
    response_start_turn: usize,
    has_final_assistant: bool,
    check_results: HashMap<String, BTreeSet<SourcePosition>>,
    layout_response_boundaries: BTreeSet<SourcePosition>,
    response_dependencies: HashMap<String, BTreeSet<SourcePosition>>,
}

impl ContentIndex {
    fn index_layout_response(
        &mut self,
        position: &SourcePosition,
        message: &crate::turn::Message,
        displayed: bool,
    ) {
        // Unclassified agent prose can still mark the first response boundary in the layout.
        let candidate = displayed
            && message.has_visible_text
            && matches!(
                message.display(),
                crate::turn::MessageDisplay::Response | crate::turn::MessageDisplay::Unclassified
            );
        if candidate {
            self.layout_response_boundaries.insert(position.clone());
        } else {
            self.layout_response_boundaries.remove(position);
        }
        for run in &message.pending_check_results {
            if candidate {
                if let Some(positions) = self.response_dependencies.get_mut(run) {
                    positions.insert(position.clone());
                } else {
                    self.response_dependencies
                        .insert(run.clone(), BTreeSet::from([position.clone()]));
                }
            } else {
                remove_placement(&mut self.response_dependencies, run, position);
            }
        }
    }

    fn index_turn_node(&mut self, position: &SourcePosition, node: &ExchangeNode) {
        if let ExchangeNode::TurnContent { turn_id, .. }
        | ExchangeNode::SkillRead { turn_id, .. }
        | ExchangeNode::InstructionRead { turn_id, .. }
        | ExchangeNode::AgentInteraction { turn_id, .. } = node
        {
            self.turn_nodes
                .entry(turn_id.clone())
                .or_default()
                .insert(position.clone());
        }
    }

    fn index_input(&mut self, position: &SourcePosition, prompt: &ExchangeInput) {
        self.input_positions.insert(position.clone());
        if prompt.is_awaiting_consumption() {
            self.awaiting_input.insert(position.clone());
        }
        if let Some(submission) = &prompt.submission_id {
            self.input_by_submission
                .entry(submission.clone())
                .or_default()
                .insert(position.clone());
        }
        if let Some(submission) = &prompt.restarted_submission {
            self.restarted_inputs
                .entry(submission.clone())
                .or_default()
                .insert(position.handle);
        }
    }

    fn index_consumption_anchor(
        &mut self,
        position: &SourcePosition,
        invocation: forge_provider_api::InvocationScope,
        submission: forge_provider_api::SubmissionId,
    ) {
        self.consumption_anchors
            .entry(submission)
            .or_default()
            .entry(invocation)
            .or_default()
            .insert(position.clone());
    }

    fn set_question_call(
        &mut self,
        nodes: &super::SourceSequence,
        turn_id: &str,
        item_id: &str,
        asks: bool,
    ) {
        if let Some(&handle) = self.nodes.get(&format!("{turn_id}:content:{item_id}")) {
            let position = nodes.position(handle);
            if asks {
                self.question_calls.insert(position);
            } else {
                self.question_calls.remove(&position);
            }
        }
    }

    fn index_node(&mut self, position: &SourcePosition, node: &ExchangeNode) {
        self.nodes.insert(node.id().to_owned(), position.handle);
        self.index_turn_node(position, node);
        if let ExchangeNode::ExchangeInput { prompt } = node {
            self.index_input(position, prompt);
        }
        if matches!(node, ExchangeNode::Compaction { .. }) {
            self.compactions.insert(position.clone());
        }
        if node.is_question_row() {
            self.question_rows.insert(position.clone());
        }
        if !node.question_replies().is_empty() {
            self.question_replies.insert(position.clone());
        }
        for run in node.complete_check_results() {
            self.check_results
                .entry(run.to_owned())
                .or_default()
                .insert(position.clone());
        }
    }

    fn unindex_input(
        &mut self,
        position: &SourcePosition,
        node: &ExchangeNode,
        prompt: &ExchangeInput,
    ) {
        self.input_positions.remove(position);
        self.awaiting_input.remove(position);
        self.question_replies.remove(position);
        if let Some(submission) = &prompt.submission_id {
            remove_placement(&mut self.input_by_submission, submission, position);
        }
        if let Some(submission) = &prompt.restarted_submission {
            remove_placement(&mut self.restarted_inputs, submission, &position.handle);
        }
        for run in node.complete_check_results() {
            remove_placement(&mut self.check_results, run, position);
        }
    }
}

fn remove_placement<Key, Lookup, Placement>(
    index: &mut HashMap<Key, BTreeSet<Placement>>,
    key: &Lookup,
    placement: &Placement,
) where
    Key: std::borrow::Borrow<Lookup> + Eq + std::hash::Hash,
    Lookup: Eq + std::hash::Hash + ?Sized,
    Placement: Ord,
{
    if let Some(positions) = index.get_mut(key) {
        positions.remove(placement);
        if positions.is_empty() {
            index.remove(key);
        }
    }
}

fn is_question_call(tool: &ToolCall) -> bool {
    !tool.failed
        && tool
            .title
            .split('(')
            .next()
            .unwrap_or_default()
            .trim()
            .ends_with("question_ask")
}

fn is_final_assistant(message: &crate::turn::Message) -> bool {
    message.kind() == crate::turn::MessageKind::Assistant
        && message.display() == crate::turn::MessageDisplay::Response
}

impl ExchangeEntry {
    pub fn anchor(&self) -> &str {
        match self {
            Self::Commentary {
                commentary:
                    Commentary {
                        source: CommentarySource::Initial { anchor },
                        ..
                    },
            } => anchor,
            _ => self.id(),
        }
    }

    pub fn id(&self) -> &str {
        match self {
            Self::Commentary { commentary } => &commentary.id,
            Self::Steering { id } | Self::Response { id } | Self::Event { id } => id,
        }
    }
}

pub use crate::ToolCounter;

impl Exchange {
    pub fn commentary_is_eligible(&self, commentary: &Commentary) -> bool {
        match &commentary.source {
            CommentarySource::Initial { .. } => true,
            CommentarySource::Provider {
                turn_id,
                message_id,
            } => self
                .turn_by_id(turn_id)
                .and_then(|turn| turn.message(message_id))
                .is_some_and(|message| {
                    message.role() == Some(forge_provider_api::AgentMessageRole::Commentary)
                        && message.has_visible_text
                }),
        }
    }

    /// Restore positions after loading history or changing the source order.
    pub fn index_content(&mut self) {
        self.content_index.approval_resolution = self
            .approval_resolution
            .iter()
            .enumerate()
            .filter(|(_, event)| !event.is_requested())
            .map(|(position, event)| (event.request_id().as_str().to_owned(), position))
            .collect();
        self.content_index.tools.clear();
        self.content_index.running_tools.clear();
        self.content_index.nodes.clear();
        self.content_index.responses.clear();
        self.content_index.has_final_assistant = self
            .turn
            .iter()
            .any(|turn| turn.messages().iter().any(is_final_assistant));
        self.content_index.check_results.clear();
        self.content_index.layout_response_boundaries.clear();
        self.content_index.response_dependencies.clear();
        self.content_index.turn_nodes.clear();
        self.content_index.input_positions.clear();
        self.content_index.awaiting_input.clear();
        self.content_index.input_by_submission.clear();
        self.content_index.restarted_inputs.clear();
        self.content_index.consumption_anchors.clear();
        self.content_index.question_calls.clear();
        self.content_index.question_replies.clear();
        self.content_index.question_rows.clear();
        self.content_index.compactions.clear();
        for (position, node) in self.node_list.placements() {
            if let Some((invocation, submission)) = self.consumption_anchor_submission(node) {
                let (invocation, submission) = (invocation.clone(), submission.clone());
                self.content_index
                    .index_consumption_anchor(&position, invocation, submission);
            }
            if let ExchangeNode::TurnContent {
                turn_id,
                item: TurnItem::Message { id },
                ..
            } = node
                && let Some(&turn_index) = self.content_index.turn.get(turn_id)
                && let Some(message) = self.turn[turn_index].message(id)
            {
                let displayed = self.displays_node(node);
                if turn_index >= self.content_index.response_start_turn
                    && super::thought::is_visible_response(message)
                {
                    self.content_index.responses.insert(position.clone());
                }
                self.content_index
                    .index_layout_response(&position, message, displayed);
            }
            self.content_index.index_node(&position, node);
        }
        self.refresh_selected_response();
        self.content_index.boundaries.clear();
        self.content_index.commentary.clear();
        self.content_index.check_positions.clear();
        for content in self.entry.ordered.values_mut() {
            if let ExchangeEntry::Commentary { commentary } = content {
                commentary.tool_group_by_turn.clear();
                commentary.tool_group_by_turn.extend(
                    commentary
                        .tool
                        .iter()
                        .enumerate()
                        .map(|(index, group)| (group.turn_id.clone(), index)),
                );
            }
        }
        for (entry, content) in &self.entry.ordered {
            if self.is_tool_boundary(content) {
                self.content_index.boundaries.insert(entry.clone());
            }
            if let ExchangeEntry::Commentary { commentary } = content {
                if self.commentary_is_eligible(commentary) {
                    self.content_index.commentary.insert(entry.clone());
                }
                for check in &commentary.check {
                    self.content_index
                        .check_positions
                        .insert(check.id.clone(), entry.clone());
                }
                for (group, tools) in commentary.tool.iter().enumerate() {
                    for (item, tool) in tools.store.iter().enumerate() {
                        if is_question_call(tool) {
                            self.content_index.set_question_call(
                                &self.node_list,
                                &tools.turn_id,
                                &tool.id,
                                true,
                            );
                        }
                        let position = ToolPosition {
                            entry: entry.clone(),
                            group,
                            item,
                        };
                        self.content_index
                            .tools
                            .entry(tools.turn_id.clone())
                            .or_default()
                            .insert(tool.id.clone(), position.clone());
                        self.content_index
                            .running_tools
                            .extend(RunningToolPosition::for_tool(&position, tool));
                    }
                }
            }
        }
    }

    fn is_tool_boundary(&self, entry: &ExchangeEntry) -> bool {
        match entry {
            ExchangeEntry::Steering { .. } | ExchangeEntry::Response { .. } => true,
            ExchangeEntry::Event { id } => {
                self.content_index.nodes.get(id).is_some_and(|&position| {
                    matches!(
                        self.node_list[position],
                        ExchangeNode::QuestionPresented { .. } | ExchangeNode::ExchangeInput { .. }
                    )
                })
            }
            ExchangeEntry::Commentary { commentary } => {
                self.commentary_is_eligible(commentary)
                    || matches!(&commentary.source, CommentarySource::Provider { turn_id, message_id }
                    if self.turn_by_id(turn_id)
                        .and_then(|turn| turn.message(message_id))
                        .is_some_and(|message| message.role() == Some(forge_provider_api::AgentMessageRole::Response)))
            }
        }
    }

    fn insert_entry(&mut self, order: Option<SourceOrder>, entry: ExchangeEntry) -> EntryPosition {
        let position = self.entry.insert(order, entry);
        self.index_entry_boundary(&position);
        position
    }

    fn index_entry_boundary(&mut self, position: &EntryPosition) {
        let entry = &self.entry.ordered[position];
        if self.is_tool_boundary(entry) {
            self.content_index.boundaries.insert(position.clone());
        } else {
            self.content_index.boundaries.remove(position);
        }
        if matches!(entry, ExchangeEntry::Commentary { commentary } if self.commentary_is_eligible(commentary))
        {
            self.content_index.commentary.insert(position.clone());
        } else {
            self.content_index.commentary.remove(position);
        }
    }

    /// Append a source node and establish its ordinary event or input row.
    pub fn append_content_node(&mut self, node: ExchangeNode) {
        let index = self.node_list.len();
        self.node_list.push(node);
        self.index_admitted_node(
            self.node_list
                .handle_at(index)
                .expect("newly admitted node"),
        );
    }

    /// Install saved message content without applying a provider observation.
    pub fn restore_saved_message(
        &mut self,
        turn_index: usize,
        message: crate::turn::Message,
    ) -> Result<()> {
        let turn = &mut self.turn[turn_index];
        let turn_id = turn.id().to_owned();
        let id = message.id().to_owned();
        turn.restore_message(message)?;
        self.append_content_node(ExchangeNode::TurnContent {
            id: format!("{turn_id}:content:{id}"),
            turn_id,
            item: TurnItem::Message { id: id.clone() },
        });
        self.refresh_message_entry(turn_index, &id);
        Ok(())
    }

    /// Install a saved tool and its committed activity under the owning turn.
    pub fn restore_saved_tool(
        &mut self,
        turn_index: usize,
        item: &forge_provider_api::ItemId,
        tool: crate::turn::ToolCall,
        execution: crate::turn::ToolExecution,
    ) -> Result<()> {
        let turn = &mut self.turn[turn_index];
        ensure!(
            turn.provider() == &execution.address && &execution.item_id == item,
            "saved tool changed its owning turn"
        );
        let prepared = ToolStore::from_saved(tool, execution)?;
        let turn_id = turn.id().to_owned();
        turn.install_tool_item(item.as_str());
        self.append_content_node(ExchangeNode::TurnContent {
            id: format!("{turn_id}:content:{item}"),
            turn_id: turn_id.clone(),
            item: TurnItem::Tool {
                id: item.to_string(),
            },
        });
        self.install_tool(&turn_id, item, prepared);
        Ok(())
    }

    fn index_admitted_node(&mut self, handle: SourceHandle) {
        let position = self.node_list.position(handle);
        let node = &self.node_list[handle];
        let entry = match node {
            ExchangeNode::TurnContent { .. } => None,
            ExchangeNode::ExchangeInput { prompt }
                if matches!(prompt.intent, InputIntent::User { .. }) =>
            {
                Some(ExchangeEntry::Steering {
                    id: node.id().to_owned(),
                })
            }
            _ => Some(ExchangeEntry::Event {
                id: node.id().to_owned(),
            }),
        };
        if let Some((invocation, submission)) = self.consumption_anchor_submission(node) {
            let (invocation, submission) = (invocation.clone(), submission.clone());
            self.content_index
                .index_consumption_anchor(&position, invocation, submission);
        }
        if let ExchangeNode::TurnContent {
            turn_id,
            item: TurnItem::Message { id },
            ..
        } = node
            && let Some(&turn_index) = self.content_index.turn.get(turn_id)
            && let Some(message) = self.turn[turn_index].message(id)
        {
            let displayed = self.displays_node(node);
            self.content_index
                .index_layout_response(&position, message, displayed);
        }
        self.content_index.index_node(&position, node);
        if node.complete_check_results().next().is_some() {
            self.refresh_selected_response();
        }
        if let Some(entry) = entry {
            self.insert_entry(Some(position.order), entry);
        }
    }

    /// Replace an early native echo with its admitted input, or insert before dispatched work.
    pub(super) fn place_admitted_input(
        &mut self,
        node: ExchangeNode,
        anchor: Option<SourceHandle>,
        before: Option<SourceHandle>,
    ) -> SourceHandle {
        let handle = if let Some(anchor) = anchor {
            let previous = &self.node_list[anchor];
            let position = self.node_list.position(anchor);
            if let Some((invocation, submission)) = self.consumption_anchor_submission(previous) {
                let (invocation, submission) = (invocation.clone(), submission.clone());
                if let Some(invocations) =
                    self.content_index.consumption_anchors.get_mut(&submission)
                {
                    remove_placement(invocations, &invocation, &position);
                    if invocations.is_empty() {
                        self.content_index.consumption_anchors.remove(&submission);
                    }
                }
            }
            if let ExchangeNode::TurnContent { turn_id, .. } = previous {
                remove_placement(&mut self.content_index.turn_nodes, turn_id, &position);
                self.content_index
                    .layout_response_boundaries
                    .remove(&position);
            }
            self.content_index.nodes.remove(previous.id());
            self.node_list[anchor] = node;
            if let Some(before) = before {
                self.node_list.move_before(anchor, before);
            }
            anchor
        } else {
            let index = before.map_or(self.node_list.len(), |handle| self.node_list.rank(handle));
            self.node_list.insert(index, node);
            self.node_list
                .handle_at(index)
                .expect("newly inserted input")
        };
        self.index_admitted_node(handle);
        handle
    }

    /// Move a consumed input and its entry to the tail of the retained order.
    pub(super) fn advance_consumed_input(&mut self, handle: SourceHandle) {
        let previous = self.node_list.position(handle);
        let node = &self.node_list[handle];
        let ExchangeNode::ExchangeInput { prompt } = node else {
            unreachable!("consumption indexes only input nodes");
        };
        self.content_index.unindex_input(&previous, node, prompt);
        let rank = self.node_list.rank(handle);
        self.node_list.move_to_tail(rank);
        let position = self.node_list.position(handle);
        let node = &self.node_list[handle];
        self.content_index.index_node(&position, node);
        if node.complete_check_results().next().is_some() {
            self.refresh_selected_response();
        }
        self.relocate_content_entry(position);
    }

    pub(super) fn restore_admission_input(
        &mut self,
        position: SourcePosition,
        rank: usize,
        consumption: super::InputConsumption,
        restarted_submission: Option<forge_provider_api::SubmissionId>,
        access_label: Option<String>,
    ) {
        let current = self.node_list.position(position.handle);
        let node = &self.node_list[position.handle];
        let ExchangeNode::ExchangeInput { prompt } = node else {
            unreachable!("staged input owner");
        };
        self.content_index.unindex_input(&current, node, prompt);
        let ExchangeNode::ExchangeInput { prompt } = &mut self.node_list[position.handle] else {
            unreachable!("staged input owner");
        };
        prompt.consumption = consumption;
        prompt.restarted_submission = restarted_submission;
        prompt.access_label = access_label;
        let handle = position.handle;
        if current.order != position.order {
            self.node_list.restore_placement(rank, position);
        }
        let position = self.node_list.position(handle);
        self.content_index
            .index_node(&position, &self.node_list[handle]);
        if self.node_list[handle]
            .complete_check_results()
            .next()
            .is_some()
        {
            self.refresh_selected_response();
        }
        self.relocate_content_entry(position);
    }

    /// Move an input or event entry without changing its identity or tie-breaker.
    fn relocate_content_entry(&mut self, position: SourcePosition) {
        let id = self.node_list[position.handle].id();
        let Some(key) = self.entry.by_id.get_mut(id) else {
            return;
        };
        if key.0.as_ref() == Some(&position.order) {
            return;
        }
        let entry = self
            .entry
            .ordered
            .remove(key)
            .expect("retained content entry");
        debug_assert!(matches!(
            &entry,
            ExchangeEntry::Steering { .. } | ExchangeEntry::Event { .. }
        ));
        self.content_index.boundaries.remove(key);
        key.0 = Some(position.order);
        let key = key.clone();
        self.entry.ordered.insert(key.clone(), entry);
        self.index_entry_boundary(&key);
    }

    /// Install prepared unsent steering rows for a queue transfer, rolling back on failure.
    pub fn commit_unsent_steering<E: From<crate::error::ExchangeError>>(
        &mut self,
        rows: Vec<ExchangeInput>,
        commit: impl FnOnce(&Exchange) -> crate::error::Result<(), E>,
    ) -> crate::error::Result<(), E> {
        self.commit_rows(
            |exchange| {
                for prompt in rows {
                    exchange.append_content_node(ExchangeNode::ExchangeInput { prompt });
                }
                Ok(())
            },
            commit,
        )
    }

    /// Append resolved question feedback for the duration of its task commit.
    pub fn commit_question_feedback<T, E: From<crate::error::ExchangeError>>(
        &mut self,
        text: String,
        question: super::QuestionInput,
        now_ms: i64,
        commit: impl FnOnce(&Exchange) -> crate::error::Result<T, E>,
    ) -> crate::error::Result<T, E> {
        self.commit_rows(
            |exchange| exchange.append_question_input(InputIntent::Answer, text, question, now_ms),
            commit,
        )
    }

    /// Stage the amendment while its task transaction captures the exchange boundary.
    pub fn commit_amendment<T, E: From<crate::error::ExchangeError>>(
        &mut self,
        change: crate::ArtifactChange,
        commit: impl FnOnce(&Exchange, &crate::ArtifactChange) -> crate::error::Result<T, E>,
    ) -> crate::error::Result<T, E> {
        ensure!(!self.has_content_node(&change.id), "duplicate execution artifact");
        self.commit_rows(
            |exchange| {
                exchange.append_content_node(ExchangeNode::ArtifactChange { change });
                Ok(())
            },
            |exchange| {
                let Some(ExchangeNode::ArtifactChange { change }) = exchange.node_list.last() else {
                    unreachable!("staged amendment")
                };
                commit(exchange, change)
            },
        )
    }

    /// Undo only the input or artifact rows appended by this transaction.
    fn commit_rows<T, E: From<crate::error::ExchangeError>>(
        &mut self,
        append: impl FnOnce(&mut Self) -> crate::error::Result<()>,
        commit: impl FnOnce(&Self) -> crate::error::Result<T, E>,
    ) -> crate::error::Result<T, E> {
        let start = self.node_list.len();
        let entry_next = self.entry.next;
        let result = append(self).map_err(E::from).and_then(|()| commit(self));
        if result.is_err() {
            while self.node_list.len() > start {
                let position = self.tail_placement();
                let row = self.node_list.pop().expect("staged row");
                let entry = self.entry.by_id[row.id()].clone();
                self.entry.remove(&entry);
                self.content_index.boundaries.remove(&entry);
                self.content_index.nodes.remove(row.id());
                if let ExchangeNode::ExchangeInput { prompt } = &row {
                    self.content_index.unindex_input(&position, &row, prompt);
                    if row.complete_check_results().next().is_some() {
                        self.refresh_selected_response();
                    }
                }
            }
            self.entry.next = entry_next;
        }
        result
    }

    /// Append a validated plan event at the source tail without rebuilding indexes.
    pub fn append_plan_event(
        &mut self,
        event: std::sync::Arc<forge_plan::ExchangePlanEvent>,
    ) {
        debug_assert_eq!(event.node_count, self.source_node_count());
        debug_assert!(!self.has_content_node(&event.id));
        let id = event.id.clone();
        self.node_list.push(ExchangeNode::PlanEvent { event });
        self.content_index
            .nodes
            .insert(id, self.tail_placement().handle);
    }

    /// Check an indexed node identity without walking the exchange.
    pub fn has_content_node(&self, id: &str) -> bool {
        self.content_node_handle(id).is_some()
    }

    pub fn content_node(&self, id: &str) -> Option<&ExchangeNode> {
        self.content_node_handle(id)
            .map(|handle| &self.node_list[handle])
    }

    pub(super) fn content_node_position(&self, id: &str) -> Option<usize> {
        self.content_node_handle(id)
            .map(|handle| self.node_list.rank(handle))
    }

    pub(super) fn content_node_handle(&self, id: &str) -> Option<SourceHandle> {
        self.content_index.nodes.get(id).copied()
    }

    fn tail_placement(&self) -> SourcePosition {
        let handle = self
            .node_list
            .handle_at(self.node_list.len() - 1)
            .expect("nonempty source");
        self.node_list.position(handle)
    }

    /// Count only the stored nodes external event owners address.
    pub fn source_node_count(&self) -> usize {
        self.node_list.source_count()
    }

    /// Resolve a durable source node without counting derived question rows.
    pub fn source_node(&self, position: usize) -> Option<&ExchangeNode> {
        self.node_list
            .source_handle_at(position)
            .map(|handle| &self.node_list[handle])
    }

    /// Count the stored nodes preceding a position in the full row list.
    pub fn source_boundary(&self, position: usize) -> usize {
        self.node_list.source_before(position)
    }

    pub fn question_row_positions(
        &self,
    ) -> impl ExactSizeIterator<Item = usize> + DoubleEndedIterator + '_ {
        self.content_index
            .question_rows
            .iter()
            .map(|position| self.node_list.rank(position.handle))
    }

    /// Update derived question rows after their identities and source boundaries have been checked.
    pub fn update_question_rows(
        &mut self,
        rows: impl Iterator<Item = ExchangeNode>,
        mut update: impl FnMut(&mut ExchangeNode, ExchangeNode),
    ) {
        for (position, row) in self.content_index.question_rows.iter().zip(rows) {
            update(&mut self.node_list[position.handle], row);
        }
    }

    /// Visit the source boundaries directly after the calls that produced question operations.
    pub fn question_call_boundaries(&self) -> impl Iterator<Item = usize> + '_ {
        self.content_index
            .question_calls
            .iter()
            .map(|position| self.source_boundary(self.node_list.rank(position.handle) + 1))
    }

    pub fn question_replies(&self) -> impl Iterator<Item = (&str, &str)> + '_ {
        let opening = match &self.opening {
            super::ExchangeOpening::User { content } => content.question_replies(),
            _ => &[],
        };
        opening
            .iter()
            .chain(
                self.content_index
                    .question_replies
                    .iter()
                    .flat_map(|position| self.node_list[position.handle].question_replies()),
            )
            .map(|response| {
                (
                    response.reply.question_id.as_str(),
                    response.reply.message_id.as_str(),
                )
            })
    }

    /// Get the selected response, falling back to a completed interim answer at close.
    pub fn response(&self) -> Option<(&ExchangeNode, &crate::turn::Message)> {
        if let Some(position) = &self.content_index.selected_response {
            let node = &self.node_list[position.handle];
            return Some((node, self.message_for_node(node)?));
        }
        self.interim_response_where(|_| true)
    }

    /// Restore the answer selected at close without replaying hidden check inputs.
    pub fn restore_selected_response(&mut self, turn_id: &str, message_id: &str) -> Result<()> {
        let id = format!("{turn_id}:content:{message_id}");
        let handle = self
            .content_node_handle(&id)
            .context("saved answer is missing")?;
        let position = self.node_list.position(handle);
        ensure!(
            self.content_index.responses.contains(&position)
                && self
                    .message_for_node(&self.node_list[handle])
                    .is_some_and(|message| message.state() == MessageState::Completed),
            "saved answer is not a completed response"
        );
        self.content_index.selected_response = Some(position);
        Ok(())
    }

    /// Choose an eligible response within a transcript subset when it excludes the selected node.
    pub fn response_where(
        &self,
        mut includes: impl FnMut(&ExchangeNode) -> bool,
    ) -> Option<(&ExchangeNode, &crate::turn::Message)> {
        let selected = self.response()?;
        if includes(selected.0) {
            return Some(selected);
        }
        self.content_index
            .responses
            .iter()
            .rev()
            .find_map(|position| {
                let node = &self.node_list[position.handle];
                if !includes(node) {
                    return None;
                }
                self.eligible_response(position)
                    .map(|message| (node, message))
            })
            .or_else(|| self.interim_response_where(includes))
    }

    /// Index of the first turn whose completed responses remain eligible for the exchange answer.
    pub fn response_start_turn(&self) -> usize {
        self.content_index.response_start_turn
    }

    /// Retire responses owned by turns through the replaced invocation.
    pub fn retire_responses_through(&mut self, turn_index: usize) {
        self.content_index.response_start_turn =
            self.content_index.response_start_turn.max(turn_index + 1);
        if self.content_index.response_start_turn >= self.turn.len() {
            self.content_index.selected_response = None;
            self.content_index.responses.clear();
        } else {
            self.refresh_selected_response();
        }
    }

    fn eligible_response(&self, position: &SourcePosition) -> Option<&crate::turn::Message> {
        let node = &self.node_list[position.handle];
        let ExchangeNode::TurnContent { turn_id, .. } = node else {
            return None;
        };
        if *self.content_index.turn.get(turn_id)? < self.content_index.response_start_turn {
            return None;
        }
        let message = self.message_for_node(node)?;
        (!self.awaits_check_result(node, message)).then_some(message)
    }

    fn interim_response_where(
        &self,
        mut includes: impl FnMut(&ExchangeNode) -> bool,
    ) -> Option<(&ExchangeNode, &crate::turn::Message)> {
        if !self.is_finished()
            || !matches!(
                self.state(),
                super::ExchangeState::Complete | super::ExchangeState::Failed
            )
        {
            return None;
        }
        self.content_index
            .responses
            .iter()
            .rev()
            .find_map(|position| {
                let node = &self.node_list[position.handle];
                let ExchangeNode::TurnContent { turn_id, .. } = node else {
                    return None;
                };
                if *self.content_index.turn.get(turn_id)? < self.content_index.response_start_turn
                    || !includes(node)
                {
                    return None;
                }
                let message = self.message_for_node(node)?;
                (message.state() == MessageState::Completed
                    && self.awaits_check_result(node, message))
                .then_some((node, message))
            })
    }

    fn refresh_selected_response(&mut self) {
        self.content_index.selected_response = self
            .content_index
            .responses
            .iter()
            .rev()
            .find(|position| self.eligible_response(position).is_some())
            .cloned();
    }

    fn refresh_response_candidate(&mut self, position: &SourcePosition, visible: bool) {
        if visible {
            self.content_index.responses.insert(position.clone());
            if self
                .content_index
                .selected_response
                .as_ref()
                .is_none_or(|current| position >= current)
                && self.eligible_response(position).is_some()
            {
                self.content_index.selected_response = Some(position.clone());
                return;
            }
        } else {
            self.content_index.responses.remove(position);
        }
        if self.content_index.selected_response.as_ref() == Some(position) {
            self.refresh_selected_response();
        }
    }

    pub fn message_for_node(&self, node: &ExchangeNode) -> Option<&crate::turn::Message> {
        let ExchangeNode::TurnContent {
            turn_id,
            item: TurnItem::Message { id },
            ..
        } = node
        else {
            return None;
        };
        self.turn_by_id(turn_id)?.message(id)
    }

    pub(super) fn check_result_precedes(&self, run: &str, node: &ExchangeNode) -> bool {
        self.content_index
            .check_results
            .get(run)
            .and_then(|positions| positions.first())
            .zip(self.content_node_handle(node.id()))
            .is_some_and(|(result, message)| result.order < self.node_list.position(message).order)
    }

    /// Find response candidates affected by this check result, in source order.
    /// The caller compares result placement with the candidate before selecting an answer.
    pub fn check_result_dependents(&self, result: &ExchangeNode) -> Vec<&ExchangeNode> {
        let positions: BTreeSet<_> = result
            .complete_check_results()
            .filter_map(|run| self.content_index.response_dependencies.get(run))
            .flatten()
            .collect();
        positions
            .into_iter()
            .map(|position| &self.node_list[position.handle])
            .collect()
    }

    /// Check whether inserting a hidden result may change earlier result or clarification layout.
    pub fn check_result_changes_previous_boundary(&self, result: &ExchangeNode) -> bool {
        let is_check_result = |node: &ExchangeNode| {
            matches!(
                node,
                ExchangeNode::ExchangeInput { prompt }
                    if matches!(&prompt.intent, InputIntent::User {
                        content: crate::input::UserInputContent::CheckResult { .. }
                    })
            )
        };
        let Some(handle) = self.content_node_handle(result.id()) else {
            return false;
        };
        if !is_check_result(result) {
            return false;
        }
        let position = self.node_list.position(handle);
        let inputs = &self.content_index.input_positions;
        let previous = inputs
            .range((Bound::Unbounded, Bound::Excluded(&position)))
            .next_back();
        // A check input ends clarification content even though the transcript hides its own row.
        let clarification_may_end = previous.is_some_and(|previous| {
            matches!(&self.node_list[previous.handle], ExchangeNode::ExchangeInput { prompt }
                    if prompt.intent == InputIntent::Clarification)
        }) && self
            .node_list
            .handle_at(self.node_list.rank(handle) + 1)
            .is_some_and(|next| {
                matches!(
                    self.node_list[next],
                    ExchangeNode::TurnContent { .. }
                        | ExchangeNode::TimelineEvent { .. }
                        | ExchangeNode::ArtifactChange { .. }
                        | ExchangeNode::SkillRead { .. }
                        | ExchangeNode::InstructionRead { .. }
                        | ExchangeNode::Compaction { .. }
                )
            });
        if clarification_may_end {
            return true;
        }
        // An existing next check keeps the preceding interval in the same continuation.
        if inputs
            .range((Bound::Excluded(&position), Bound::Unbounded))
            .next()
            .is_some_and(|next| is_check_result(&self.node_list[next.handle]))
        {
            return false;
        }
        self.content_index
            .layout_response_boundaries
            .range((Bound::Unbounded, Bound::Excluded(&position)))
            .next_back()
            .is_some_and(|candidate| previous.is_none_or(|previous| candidate > previous))
    }

    /// Rebuild entries against a replaced source sequence.
    pub fn reanchor_content(&mut self) {
        let positions: HashMap<_, _> = self
            .node_list
            .placements()
            .map(|(position, node)| (node.id(), position.order))
            .collect();
        self.entry.by_id.clear();
        for ((_, sequence), entry) in std::mem::take(&mut self.entry.ordered) {
            let order = positions.get(entry.anchor()).cloned();
            if order.is_some() || entry.anchor() == self.id {
                let position = (order, sequence);
                self.entry
                    .by_id
                    .insert(entry.id().to_owned(), position.clone());
                self.entry.ordered.insert(position, entry);
            }
        }
        self.index_content();
    }

    /// Refresh only the row of a message whose visibility or role changed.
    pub fn has_final_assistant(&self) -> bool {
        self.content_index.has_final_assistant
    }

    pub(super) fn refresh_message_entry(&mut self, turn_index: usize, message_id: &str) {
        self.refresh_message_entry_at(turn_index, message_id, None);
    }

    pub(super) fn message_entry_position(
        &self,
        turn_id: &str,
        message_id: &str,
    ) -> Option<EntryPosition> {
        self.entry
            .by_id
            .get(&format!("{turn_id}:content:{message_id}"))
            .cloned()
    }

    /// Restore a removed display entry at its original position before rebuilding the index.
    pub(super) fn refresh_message_entry_at(
        &mut self,
        turn_index: usize,
        message_id: &str,
        position: Option<EntryPosition>,
    ) {
        let turn = &self.turn[turn_index];
        let Some(message) = turn.message(message_id) else {
            return;
        };
        self.content_index.has_final_assistant |= is_final_assistant(message);
        let id = format!("{}:content:{message_id}", turn.id());
        let Some(handle) = self.content_node_handle(&id) else {
            return;
        };
        let source = self.node_list.position(handle);
        let displayed = self.displays_node(&self.node_list[handle]);
        let visible = turn_index >= self.content_index.response_start_turn
            && super::thought::is_visible_response(message);
        let role = message.has_visible_text.then(|| message.role()).flatten();
        self.content_index
            .index_layout_response(&source, message, displayed);
        self.refresh_response_candidate(&source, visible);
        let existing = self.entry.by_id.get(&id).cloned();
        if let Some(position) = &existing
            && matches!(&self.entry.ordered[position], ExchangeEntry::Commentary { commentary }
                if !commentary.tool.is_empty() || !commentary.check.is_empty())
        {
            self.index_entry_boundary(position);
            return;
        }
        let replacement = match role {
            Some(forge_provider_api::AgentMessageRole::Response) => ExchangeEntry::Response { id },
            Some(forge_provider_api::AgentMessageRole::Commentary) => ExchangeEntry::Commentary {
                commentary: Commentary {
                    id,
                    source: CommentarySource::Provider {
                        turn_id: self.turn[turn_index].id().to_owned(),
                        message_id: message_id.to_owned(),
                    },
                    tool: Vec::new(),
                    tool_group_by_turn: HashMap::new(),
                    check: Vec::new(),
                },
            },
            None => {
                if let Some(position) = existing {
                    self.entry.remove(&position);
                    self.content_index.boundaries.remove(&position);
                    self.content_index.commentary.remove(&position);
                }
                return;
            }
        };
        if let Some(position) = existing {
            self.entry.ordered.insert(position.clone(), replacement);
            self.index_entry_boundary(&position);
        } else if let Some(position) = position {
            self.entry
                .by_id
                .insert(replacement.id().to_owned(), position.clone());
            self.entry.ordered.insert(position.clone(), replacement);
            self.index_entry_boundary(&position);
        } else {
            self.insert_entry(Some(source.order), replacement);
        }
    }

    pub(super) fn message_entry_settlement(&self) -> MessageEntrySettlement {
        MessageEntrySettlement {
            next: self.entry.next,
            has_final_assistant: self.content_index.has_final_assistant,
        }
    }

    pub(super) fn restore_message_entry_settlement(&mut self, previous: MessageEntrySettlement) {
        self.entry.next = previous.next;
        self.content_index.has_final_assistant = previous.has_final_assistant;
    }

    pub(super) fn restore_message_source(
        &mut self,
        turn_index: usize,
        item: &forge_provider_api::ItemId,
        source_length: usize,
    ) {
        if self.node_list.len() > source_length {
            assert_eq!(self.node_list.len(), source_length + 1);
            let source = self.tail_placement();
            let node = &self.node_list[source.handle];
            let turn = &self.turn[turn_index];
            let message = turn.provider_message(item).expect("staged message");
            assert!(
                matches!(node, ExchangeNode::TurnContent { turn_id, item: TurnItem::Message { id }, .. }
                if turn_id == turn.id() && id == message.id())
            );
            if let Some((invocation, submission)) = self.consumption_anchor_submission(node) {
                let (invocation, submission) = (invocation.clone(), submission.clone());
                let anchors = self
                    .content_index
                    .consumption_anchors
                    .get_mut(&submission)
                    .expect("staged consumption anchor");
                remove_placement(anchors, &invocation, &source);
                if anchors.is_empty() {
                    self.content_index.consumption_anchors.remove(&submission);
                }
            }
            self.content_index
                .index_layout_response(&source, message, false);
            remove_placement(&mut self.content_index.turn_nodes, turn.id(), &source);
            self.content_index.nodes.remove(node.id());
            if let Some(position) = self.entry.by_id.get(node.id()).cloned() {
                self.entry.remove(&position);
                self.content_index.boundaries.remove(&position);
                self.content_index.commentary.remove(&position);
            }
            self.refresh_response_candidate(&source, false);
            self.node_list.pop();
        }
    }

    /// Integrates new timeline identities without changing existing tool ownership.
    pub fn reconcile_entries(&mut self) -> Result<()> {
        let legacy_checks: Vec<_> = self
            .node_list
            .iter()
            .filter_map(|node| match node {
                ExchangeNode::TimelineEvent { event } => match event.as_ref() {
                    crate::timeline::TimelineEvent::Check { run } => Some(Arc::clone(run)),
                    _ => None,
                },
                _ => None,
            })
            .collect();
        self.node_list.retain(|node| !matches!(node,
            ExchangeNode::TimelineEvent { event } if matches!(event.as_ref(), crate::timeline::TimelineEvent::Check { .. })));
        let positions: std::collections::HashMap<_, _> = self
            .node_list
            .iter()
            .enumerate()
            .map(|(position, node)| (node.id(), position))
            .collect();
        let messages: std::collections::HashMap<_, _> = self
            .turn
            .iter()
            .flat_map(|turn| {
                turn.messages()
                    .iter()
                    .map(move |message| ((turn.id(), message.id()), message))
            })
            .collect();
        let mut entries: Vec<_> = std::mem::take(&mut self.entry)
            .ordered
            .into_values()
            .collect();
        let previous_entry_count = entries.len();
        entries.retain(|entry| entry.anchor() == self.id || positions.contains_key(entry.anchor()));
        entries.retain_mut(|entry| {
            let Some(&position) = positions.get(entry.id()) else {
                return true;
            };
            let Some(ExchangeNode::TurnContent {
                turn_id,
                item: TurnItem::Message { id: message_id },
                ..
            }) = self.node_list.get(position)
            else {
                return true;
            };
            let message = messages
                .get(&(turn_id.as_str(), message_id.as_str()))
                .copied();
            let role = message.and_then(|message| message.role());
            if matches!(entry, ExchangeEntry::Commentary { commentary }
                if !commentary.tool.is_empty() || !commentary.check.is_empty())
            {
                return true;
            }
            if message.is_none_or(|message| message.text().trim().is_empty()) {
                return false;
            }
            match role {
                Some(forge_provider_api::AgentMessageRole::Commentary) => {
                    if !matches!(entry, ExchangeEntry::Commentary { .. }) {
                        *entry = ExchangeEntry::Commentary {
                            commentary: Commentary {
                                id: entry.id().to_owned(),
                                source: CommentarySource::Provider {
                                    turn_id: turn_id.clone(),
                                    message_id: message_id.clone(),
                                },
                                tool: Vec::new(),
                                tool_group_by_turn: HashMap::new(),
                                check: Vec::new(),
                            },
                        };
                    }
                    true
                }
                Some(forge_provider_api::AgentMessageRole::Response) => {
                    *entry = ExchangeEntry::Response {
                        id: entry.id().to_owned(),
                    };
                    true
                }
                _ => false,
            }
        });
        let removed_entry = entries.len() != previous_entry_count;
        let mut known: std::collections::HashSet<_> =
            entries.iter().map(|entry| entry.id().to_owned()).collect();
        for node in &self.node_list {
            if known.contains(node.id()) {
                continue;
            }
            let entry = match node {
                ExchangeNode::TurnContent {
                    id,
                    turn_id,
                    item: TurnItem::Message { id: message_id },
                } => {
                    let message = messages
                        .get(&(turn_id.as_str(), message_id.as_str()))
                        .context("entry references a missing provider message")?;
                    if message.text().trim().is_empty() {
                        continue;
                    }
                    if message.role() == Some(forge_provider_api::AgentMessageRole::Response) {
                        ExchangeEntry::Response { id: id.clone() }
                    } else if message.role()
                        == Some(forge_provider_api::AgentMessageRole::Commentary)
                    {
                        ExchangeEntry::Commentary {
                            commentary: Commentary {
                                id: id.clone(),
                                source: CommentarySource::Provider {
                                    turn_id: turn_id.clone(),
                                    message_id: message_id.clone(),
                                },
                                tool: Vec::new(),
                                tool_group_by_turn: HashMap::new(),
                                check: Vec::new(),
                            },
                        }
                    } else {
                        continue;
                    }
                }
                ExchangeNode::TurnContent { .. } => continue,
                ExchangeNode::ExchangeInput { prompt }
                    if matches!(prompt.intent, InputIntent::User { .. }) =>
                {
                    ExchangeEntry::Steering {
                        id: prompt.id.clone(),
                    }
                }
                _ => ExchangeEntry::Event {
                    id: node.id().to_owned(),
                },
            };
            known.insert(entry.id().to_owned());
            entries.push(entry);
        }
        for entry in entries {
            let order = positions
                .get(entry.anchor())
                .copied()
                .and_then(|rank| self.node_list.handle_at(rank))
                .map(|handle| self.node_list.position(handle).order);
            self.entry.insert(order, entry);
        }
        if removed_entry {
            self.rebuild_tool_counter();
        }
        self.index_content();
        for run in legacy_checks {
            self.record_check(run)?;
        }
        Ok(())
    }

    /// Enumerates completed check records through their persisted commentary owners.
    pub fn checks(&self) -> impl Iterator<Item = &crate::checks::CheckRun> {
        self.check_records().map(Arc::as_ref)
    }

    /// Share frozen check evidence when attaching it to an owned recovery result.
    pub fn check_records(&self) -> impl Iterator<Item = &Arc<crate::checks::CheckRun>> {
        self.entry
            .iter()
            .filter_map(|entry| match entry {
                ExchangeEntry::Commentary { commentary } => Some(&commentary.check),
                _ => None,
            })
            .flatten()
    }

    /// Attach a check to the commentary that was visible when it started.
    pub fn record_check(&mut self, run: impl Into<Arc<crate::checks::CheckRun>>) -> Result<bool> {
        let run = run.into();
        let node_count = run.placement.validate_exchange(self)?;
        if let Some(position) = self.content_index.check_positions.get(&run.id) {
            let Some(ExchangeEntry::Commentary { commentary }) =
                self.entry.ordered.get_mut(position)
            else {
                unreachable!("indexed check commentary");
            };
            let previous = commentary
                .check
                .iter_mut()
                .find(|check| check.id == run.id)
                .expect("indexed check");
            ensure!(previous.placement == run.placement, "check placement cannot change");
            if Arc::ptr_eq(previous, &run) || previous.as_ref() == run.as_ref() {
                return Ok(false);
            }
            *previous = run;
            return Ok(true);
        }
        let rank = node_count
            .checked_sub(1)
            .and_then(|index| self.node_list.source_handle_at(index))
            .map(|handle| self.node_list.position(handle).order);
        let position = self
            .content_index
            .commentary
            .range(..=(rank, usize::MAX))
            .next_back()
            .cloned();
        let position = position.unwrap_or_else(|| {
            self.insert_entry(
                None,
                ExchangeEntry::Commentary {
                    commentary: Commentary {
                        id: format!("{}:initial", self.id),
                        source: CommentarySource::Initial {
                            anchor: self.id.clone(),
                        },
                        tool: Vec::new(),
                        tool_group_by_turn: HashMap::new(),
                        check: Vec::new(),
                    },
                },
            )
        });
        let ExchangeEntry::Commentary { commentary } = self
            .entry
            .ordered
            .get_mut(&position)
            .expect("indexed check owner")
        else {
            unreachable!()
        };
        let insertion = commentary.check.partition_point(|left| {
            left.started_at_ms
                .cmp(&run.started_at_ms)
                .then_with(|| left.id.cmp(&run.id))
                .is_lt()
        });
        self.content_index.check_positions.insert(run.id.clone(), position);
        commentary.check.insert(insertion, run);
        Ok(true)
    }
}
