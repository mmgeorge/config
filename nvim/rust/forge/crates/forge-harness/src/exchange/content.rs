use super::source_sequence::{SourceHandle, SourceOrder, SourcePosition};
use super::tool_duration::{ToolDurationIndex, ToolInterval};
use super::{Exchange, ExchangeInput, ExchangeNode, InputIntent};
use crate::turn::{ToolCall, ToolStore, TurnItem};
use anyhow::{Context, Result, ensure};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::ops::{Bound, Range};
use std::sync::Arc;

/// Orders visible exchange content independently of provider execution boundaries.
#[derive(Debug, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum ExchangeEntry {
    Commentary { commentary: Commentary },
    Steering { id: String },
    Response { id: String },
    Event { id: String },
}

#[derive(Debug, Deserialize, Serialize)]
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

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum CommentarySource {
    Provider { turn_id: String, message_id: String },
    Initial { anchor: String },
}

#[derive(Debug, Deserialize, Serialize)]
pub struct CommentaryTools {
    pub turn_id: String,
    pub store: ToolStore,
}

/// Serialize check-bearing commentary. Source and tool order have separate history records.
pub(super) fn serialize_history_entries<S: serde::Serializer>(
    entries: &EntryList,
    serializer: S,
) -> Result<S::Ok, S::Error> {
    use serde::ser::SerializeSeq;
    #[derive(Serialize)]
    struct CommentaryOwner<'a> {
        id: &'a str,
        source: &'a CommentarySource,
        tool: [(); 0],
        check: &'a [Arc<crate::checks::CheckRun>],
    }
    #[derive(Serialize)]
    #[serde(tag = "kind", rename_all = "snake_case")]
    enum Record<'a> {
        Commentary { commentary: CommentaryOwner<'a> },
    }

    let mut sequence = serializer.serialize_seq(None)?;
    for entry in entries.iter() {
        if let ExchangeEntry::Commentary { commentary } = entry
            && !commentary.check.is_empty()
        {
            sequence.serialize_element(&Record::Commentary {
                commentary: CommentaryOwner {
                    id: &commentary.id,
                    source: &commentary.source,
                    tool: [],
                    check: &commentary.check,
                },
            })?;
        }
    }
    sequence.end()
}

/// Keep ordering separate from identity so inserting a row preserves unrelated tool handles.
#[derive(Debug, Default)]
pub(crate) struct EntryList {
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

/// Restore one staged tool and its occupancy when checklist persistence rejects the event.
pub(crate) struct ChecklistToolUndo {
    timing: super::metrics::ToolTimingPredecessor,
    edit: ChecklistToolUndoEdit,
}

enum ChecklistToolUndoEdit {
    Admission {
        entry_next: usize,
        owner: Option<(EntryPosition, usize)>,
    },
    Existing(crate::turn::ChecklistToolEventUndo),
    Metadata,
}

impl ToolSettlement {
    pub(super) fn is_empty(&self) -> bool {
        self.0.is_empty()
    }
}

/// Track the entry allocator and cached response transition across provisional settlement.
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
    pub(crate) fn iter(
        &self,
    ) -> impl DoubleEndedIterator<Item = &ExchangeEntry> + ExactSizeIterator {
        self.ordered.values()
    }

    /// Borrow initial and anchored rows without visiting entries outside the section.
    pub(super) fn in_source_range(
        &self,
        first: SourceOrder,
        last: SourceOrder,
    ) -> impl DoubleEndedIterator<Item = (&EntryPosition, &ExchangeEntry)> {
        self.ordered
            .range((Some(first), 0)..=(Some(last), usize::MAX))
    }

    pub(super) fn initial_entries(&self) -> impl Iterator<Item = (&EntryPosition, &ExchangeEntry)> {
        self.ordered.range(..=(None, usize::MAX))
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
#[derive(Debug, Default)]
pub(crate) struct ContentIndex {
    pub(super) approval_resolution: HashMap<String, usize>,
    pub(super) turn: HashMap<String, usize>,
    pub(super) follow_ups: BTreeSet<SourcePosition>,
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
    projected_questions: BTreeSet<SourcePosition>,
    boundaries: BTreeSet<EntryPosition>,
    commentary: BTreeSet<EntryPosition>,
    check_owner: HashMap<String, EntryPosition>,
    responses: BTreeSet<SourcePosition>,
    completed_responses: BTreeSet<SourcePosition>,
    completed_responses_by_turn: HashMap<String, BTreeSet<SourcePosition>>,
    pub(super) native_follow_ups: BTreeSet<SourcePosition>,
    has_final_assistant: bool,
    check_results: HashMap<String, BTreeSet<SourcePosition>>,
    layout_response_boundaries: BTreeSet<SourcePosition>,
    response_dependencies: HashMap<String, BTreeSet<SourcePosition>>,
}

impl ContentIndex {
    fn index_completed_response(&mut self, turn: &str, position: &SourcePosition, completed: bool) {
        if completed {
            self.completed_responses.insert(position.clone());
            if let Some(positions) = self.completed_responses_by_turn.get_mut(turn) {
                positions.insert(position.clone());
            } else {
                self.completed_responses_by_turn
                    .insert(turn.to_owned(), BTreeSet::from([position.clone()]));
            }
        } else if self.completed_responses.remove(position)
            && let Some(positions) = self.completed_responses_by_turn.get_mut(turn)
        {
            positions.remove(position);
        }
    }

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
                message.delivery(),
                crate::turn::MessageDelivery::Final | crate::turn::MessageDelivery::Unknown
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
        | ExchangeNode::InstructionRead { turn_id, .. } = node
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

    fn index_node(
        &mut self,
        position: &SourcePosition,
        node: &ExchangeNode,
        native_follow_up: bool,
    ) {
        self.nodes.insert(node.id().to_owned(), position.handle);
        self.index_turn_node(position, node);
        if let ExchangeNode::ExchangeInput { prompt } = node {
            self.index_input(position, prompt);
        }
        if native_follow_up {
            self.native_follow_ups.insert(position.clone());
        }
        if matches!(node, ExchangeNode::Compaction { .. }) {
            self.compactions.insert(position.clone());
        }
        if node.follow_up().is_some() {
            self.follow_ups.insert(position.clone());
        }
        if node.is_projected_question() {
            self.projected_questions.insert(position.clone());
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
        self.follow_ups.remove(position);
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
        && message.delivery() == crate::turn::MessageDelivery::Final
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

#[derive(Clone, Copy, Debug, Default)]
/// In-memory totals derived from commentary-owned tool state transitions.
pub struct ToolCounter {
    pub total: usize,
    pub completed: usize,
    pub running: usize,
    pub failed: usize,
    /// Calls a permission decision refused before they ran.
    pub denied: usize,
}

impl ToolCounter {
    pub(crate) fn contribution(tool: &ToolCall) -> Self {
        Self {
            total: 1,
            failed: usize::from(tool.failed),
            completed: usize::from(
                tool.state() == crate::turn::ToolState::Completed && !tool.failed,
            ),
            running: usize::from(tool.state() == crate::turn::ToolState::Running),
            denied: usize::from(tool.state() == crate::turn::ToolState::Denied),
        }
    }

    pub(crate) fn add(&mut self, contribution: Self) {
        self.total += contribution.total;
        self.failed += contribution.failed;
        self.completed += contribution.completed;
        self.running += contribution.running;
        self.denied += contribution.denied;
    }

    pub(crate) fn replace(&mut self, old: Self, new: Self) {
        self.total -= old.total;
        self.failed -= old.failed;
        self.completed -= old.completed;
        self.running -= old.running;
        self.denied -= old.denied;
        self.add(new);
    }
}

impl Exchange {
    /// Borrow each durable tool record under its admitted local turn.
    pub(crate) fn tool_history_records(
        &self,
    ) -> impl Iterator<Item = (&str, &ToolCall, &crate::turn::ToolExecution)> {
        self.entry
            .iter()
            .filter_map(|entry| match entry {
                ExchangeEntry::Commentary { commentary } => Some(&commentary.tool),
                ExchangeEntry::Steering { .. }
                | ExchangeEntry::Response { .. }
                | ExchangeEntry::Event { .. } => None,
            })
            .flatten()
            .flat_map(|group| {
                group
                    .store
                    .history_records()
                    .map(|(tool, execution)| (group.turn_id.as_str(), tool, execution))
            })
    }

    pub(crate) fn commentary_is_eligible(&self, commentary: &Commentary) -> bool {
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

    pub(crate) fn rebuild_tool_counter(&mut self) {
        self.content_index.running_tools.clear();
        self.content_index.tool_duration = ToolDurationIndex::default();
        let mut counter = ToolCounter::default();
        for (entry, content) in &self.entry.ordered {
            if let ExchangeEntry::Commentary { commentary } = content {
                for (group, tools) in commentary.tool.iter().enumerate() {
                    for (item, tool) in tools.store.iter().enumerate() {
                        counter.add(ToolCounter::contribution(tool));
                        self.content_index
                            .tool_duration
                            .replace(None, ToolInterval::of(tool));
                        self.content_index
                            .running_tools
                            .extend(RunningToolPosition::for_tool(
                                &ToolPosition {
                                    entry: entry.clone(),
                                    group,
                                    item,
                                },
                                tool,
                            ));
                    }
                }
            }
        }
        self.tool_counter = counter;
    }

    /// Restore positions after loading history or changing the source order.
    pub(crate) fn index_content(&mut self) {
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
        self.content_index.completed_responses.clear();
        self.content_index.completed_responses_by_turn.clear();
        self.content_index.native_follow_ups.clear();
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
        self.content_index.projected_questions.clear();
        self.content_index.follow_ups.clear();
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
                if super::thought::is_visible_response(message) {
                    let completed = message.state() == crate::turn::MessageState::Completed;
                    self.content_index.responses.insert(position.clone());
                    self.content_index
                        .index_completed_response(turn_id, &position, completed);
                }
                self.content_index
                    .index_layout_response(&position, message, displayed);
            }
            self.content_index.index_node(
                &position,
                node,
                self.follow_up_anchors.contains_key(node.id()),
            );
        }
        self.content_index.boundaries.clear();
        self.content_index.commentary.clear();
        self.content_index.check_owner.clear();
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
                        .check_owner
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

    fn tool_position(&self, turn_id: &str, tool_id: &str) -> Option<ToolPosition> {
        self.content_index.tools.get(turn_id)?.get(tool_id).cloned()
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
    pub(crate) fn append_content_node(&mut self, node: ExchangeNode) {
        let index = self.node_list.len();
        self.node_list.push(node);
        self.index_admitted_node(
            self.node_list
                .handle_at(index)
                .expect("newly admitted node"),
        );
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
        self.content_index.index_node(
            &position,
            node,
            self.follow_up_anchors.contains_key(node.id()),
        );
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
            self.follow_up_anchors.remove(previous.id());
            self.content_index.native_follow_ups.remove(&position);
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
        self.content_index.index_node(&position, node, false);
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
    pub(crate) fn commit_unsent_steering(
        &mut self,
        rows: Vec<ExchangeInput>,
        commit: impl FnOnce(&Exchange) -> anyhow::Result<()>,
    ) -> anyhow::Result<()> {
        self.commit_unjournaled_input_tail(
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
    pub(crate) fn commit_question_feedback<T>(
        &mut self,
        text: String,
        question: super::QuestionInput,
        now_ms: i64,
        commit: impl FnOnce(&Exchange) -> anyhow::Result<T>,
    ) -> anyhow::Result<T> {
        self.commit_unjournaled_input_tail(
            |exchange| exchange.append_question_input(InputIntent::Answer, text, question, now_ms),
            commit,
        )
    }

    fn commit_unjournaled_input_tail<T>(
        &mut self,
        append: impl FnOnce(&mut Self) -> anyhow::Result<()>,
        commit: impl FnOnce(&Self) -> anyhow::Result<T>,
    ) -> anyhow::Result<T> {
        let start = self.node_list.len();
        let entry_next = self.entry.next;
        let result = append(self).and_then(|()| commit(self));
        if result.is_err() {
            while self.node_list.len() > start {
                let position = self.tail_placement();
                let row = self.node_list.pop().expect("staged input");
                let entry = self.entry.by_id[row.id()].clone();
                self.entry.remove(&entry);
                self.content_index.boundaries.remove(&entry);
                self.content_index.nodes.remove(row.id());
                let ExchangeNode::ExchangeInput { prompt } = &row else {
                    unreachable!("staged input tail contains only inputs");
                };
                self.content_index.unindex_input(&position, &row, prompt);
            }
            self.entry.next = entry_next;
        }
        result
    }

    /// Hold a delegation at the tail while the child admission commits.
    pub(crate) fn commit_agent_task<T>(
        &mut self,
        task: &crate::agent::AgentTask,
        commit: impl FnOnce(&Exchange) -> anyhow::Result<T>,
    ) -> anyhow::Result<T> {
        let entry_next = self.entry.next;
        let appended = self.append_agent_task(task)?;
        let result = commit(self);
        if appended && result.is_err() {
            let position = self.tail_placement();
            let node = self.node_list.pop().expect("staged delegation");
            self.entry.remove(&self.entry.by_id[node.id()].clone());
            self.entry.next = entry_next;
            self.content_index.nodes.remove(node.id());
            self.content_index.native_follow_ups.remove(&position);
        }
        result
    }

    /// Stage execution artifacts and a final report while the task transaction borrows them.
    pub(crate) fn commit_execution_content<T>(
        &mut self,
        artifacts: Vec<ExchangeNode>,
        report: Option<ExchangeNode>,
        commit: impl FnOnce(&Exchange) -> anyhow::Result<T>,
    ) -> anyhow::Result<T> {
        let mut ids = BTreeSet::new();
        for artifact in &artifacts {
            ensure!(
                matches!(artifact, ExchangeNode::ArtifactChange { .. })
                    && ids.insert(artifact.id())
                    && !self.has_content_node(artifact.id()),
                "execution artifact has an invalid or duplicate identity"
            );
        }
        if let Some(report) = &report {
            ensure!(
                matches!(report, ExchangeNode::ImplementationReport { .. })
                    && !ids.contains(report.id()),
                "execution report has an invalid or duplicate identity"
            );
        }
        let previous_handle = report
            .as_ref()
            .and_then(|node| self.content_node_handle(node.id()));
        if let Some(handle) = previous_handle {
            ensure!(
                matches!(
                    self.node_list[handle],
                    ExchangeNode::ImplementationReport { .. }
                ),
                "execution report identity belongs to another content kind"
            );
        }

        let entry_next = self.entry.next;
        let staged_start = self.node_list.len();
        for artifact in artifacts {
            self.append_content_node(artifact);
        }
        // The newest report follows this turn's artifacts even when it replaces an older report.
        let previous = match (previous_handle, report) {
            (Some(handle), Some(report)) => {
                let rank = self.node_list.rank(handle);
                let position = self.node_list.position(handle);
                let prior = std::mem::replace(&mut self.node_list[handle], report);
                self.node_list.move_to_tail(rank);
                self.relocate_content_entry(self.node_list.position(handle));
                Some((rank, position, prior))
            }
            (None, Some(report)) => {
                self.append_content_node(report);
                None
            }
            (_, None) => None,
        };
        let result = commit(self);
        if result.is_err() {
            if let Some((rank, position, prior)) = previous {
                let handle = position.handle;
                self.node_list[handle] = prior;
                self.node_list.restore_placement(rank, position);
                self.relocate_content_entry(self.node_list.position(handle));
            }
            while self.node_list.len() > staged_start {
                let position = self.tail_placement();
                let node = self.node_list.pop().expect("staged execution content");
                self.entry.remove(&self.entry.by_id[node.id()].clone());
                self.content_index.nodes.remove(node.id());
                self.content_index.native_follow_ups.remove(&position);
            }
            self.entry.next = entry_next;
        }
        result
    }

    /// Keep a projected event at the end without rebuilding source or commentary indexes.
    pub(crate) fn append_projected_timeline_event(
        &mut self,
        event: std::sync::Arc<crate::timeline::TimelineEvent>,
    ) -> bool {
        if self.has_content_node(event.id()) {
            return false;
        }
        let id = event.id().to_owned();
        self.node_list.push(ExchangeNode::TimelineEvent { event });
        self.content_index
            .nodes
            .insert(id, self.tail_placement().handle);
        true
    }

    /// Append a validated plan event at the source tail without rebuilding indexes.
    pub(crate) fn append_projected_plan_event(
        &mut self,
        event: std::sync::Arc<crate::plan::ExchangePlanEvent>,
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
    pub(crate) fn has_content_node(&self, id: &str) -> bool {
        self.content_node_handle(id).is_some()
    }

    pub(crate) fn content_node(&self, id: &str) -> Option<&ExchangeNode> {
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
    pub(crate) fn source_node_count(&self) -> usize {
        self.node_list.source_count()
    }

    /// Resolve a durable source node without counting derived projection rows.
    pub(crate) fn source_node(&self, position: usize) -> Option<&ExchangeNode> {
        self.node_list
            .source_handle_at(position)
            .map(|handle| &self.node_list[handle])
    }

    /// Count the stored nodes preceding an absolute projected position.
    pub(crate) fn source_boundary(&self, position: usize) -> usize {
        self.node_list.source_before(position)
    }

    pub(crate) fn projected_question_positions(
        &self,
    ) -> impl ExactSizeIterator<Item = usize> + DoubleEndedIterator + '_ {
        self.content_index
            .projected_questions
            .iter()
            .map(|position| self.node_list.rank(position.handle))
    }

    /// Update projected payloads after their identities and source boundaries have been checked.
    pub(crate) fn update_projected_questions(
        &mut self,
        rows: impl Iterator<Item = ExchangeNode>,
        mut update: impl FnMut(&mut ExchangeNode, ExchangeNode),
    ) {
        for (position, row) in self.content_index.projected_questions.iter().zip(rows) {
            update(&mut self.node_list[position.handle], row);
        }
    }

    /// Visit the source boundaries directly after the calls that produced question operations.
    pub(crate) fn question_call_boundaries(&self) -> impl Iterator<Item = usize> + '_ {
        self.content_index
            .question_calls
            .iter()
            .map(|position| self.source_boundary(self.node_list.rank(position.handle) + 1))
    }

    pub(crate) fn question_replies(&self) -> impl Iterator<Item = (&str, &str)> + '_ {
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

    pub(super) fn last_response_node(&self) -> Option<&ExchangeNode> {
        self.content_index
            .responses
            .last()
            .map(|position| &self.node_list[position.handle])
    }

    /// Select the latest response candidate in the section that belongs to the caller's branch.
    pub(super) fn section_response_node(
        &self,
        section: Range<usize>,
        mut includes: impl FnMut(&ExchangeNode) -> bool,
    ) -> Option<&ExchangeNode> {
        if section.is_empty() {
            return None;
        }
        let start = self
            .node_list
            .position(self.node_list.handle_at(section.start)?);
        let end = self
            .node_list
            .handle_at(section.end)
            .map_or(Bound::Unbounded, |handle| {
                Bound::Excluded(self.node_list.position(handle))
            });
        self.content_index
            .responses
            .range((Bound::Included(start), end))
            .rev()
            .map(|position| &self.node_list[position.handle])
            .find(|node| includes(node))
    }

    pub(super) fn completed_response_before(
        &self,
        end: Option<&SourcePosition>,
        turn: Option<&str>,
    ) -> Option<&SourcePosition> {
        let responses = match turn {
            Some(turn) => self.content_index.completed_responses_by_turn.get(turn)?,
            None => &self.content_index.completed_responses,
        };
        match end {
            Some(end) => responses
                .range((std::ops::Bound::Unbounded, std::ops::Bound::Excluded(end)))
                .next_back(),
            None => responses.last(),
        }
    }

    pub(crate) fn message_for_node(&self, node: &ExchangeNode) -> Option<&crate::turn::Message> {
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

    /// Look up the first complete result in the section's source range before the message.
    pub(super) fn check_result_in_section(
        &self,
        run: &str,
        section: Range<usize>,
        node: &ExchangeNode,
    ) -> bool {
        let Some(results) = self.content_index.check_results.get(run) else {
            return false;
        };
        let Some(start) = self.node_list.handle_at(section.start) else {
            return false;
        };
        let end = self
            .content_node_position(node.id())
            .filter(|position| section.contains(position))
            .unwrap_or(section.end);
        results
            .range((
                Bound::Included(self.node_list.position(start)),
                Bound::Unbounded,
            ))
            .next()
            .is_some_and(|result| self.node_list.rank(result.handle) < end)
    }

    /// Report whether a complete result for this run has reached the exchange.
    pub(crate) fn has_complete_check_result(&self, run: &str) -> bool {
        self.content_index.check_results.contains_key(run)
    }

    /// Find response candidates affected by this delivery, in source order.
    /// The caller compares result placement with the candidate's section before selecting an answer.
    pub(crate) fn check_result_dependents(&self, delivery: &ExchangeNode) -> Vec<&ExchangeNode> {
        let positions: BTreeSet<_> = delivery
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
    pub(crate) fn check_delivery_changes_previous_boundary(&self, delivery: &ExchangeNode) -> bool {
        let is_check_delivery = |node: &ExchangeNode| {
            matches!(
                node,
                ExchangeNode::ExchangeInput { prompt }
                    if matches!(&prompt.intent, InputIntent::User {
                        content: crate::input::UserInputContent::CheckResult { .. }
                    })
            )
        };
        let Some(handle) = self.content_node_handle(delivery.id()) else {
            return false;
        };
        if !is_check_delivery(delivery) {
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
                        | ExchangeNode::AgentReference { .. }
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
            .is_some_and(|next| is_check_delivery(&self.node_list[next.handle]))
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
    pub(crate) fn reanchor_content(&mut self) {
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
    pub(crate) fn has_final_assistant(&self) -> bool {
        self.content_index.has_final_assistant
    }

    pub(super) fn refresh_message_entry(&mut self, turn_index: usize, message_id: &str) {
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
        let visible = super::thought::is_visible_response(message);
        let completed = visible && message.state() == crate::turn::MessageState::Completed;
        if visible {
            self.content_index.responses.insert(source.clone());
        } else {
            self.content_index.responses.remove(&source);
        }
        let role = message.has_visible_text.then(|| message.role()).flatten();
        self.content_index
            .index_completed_response(turn.id(), &source, completed);
        self.content_index
            .index_layout_response(&source, message, displayed);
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
                        turn_id: turn.id().to_owned(),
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

    /// Borrow the identified tool in its original turn without searching commentary groups.
    pub(crate) fn tool(
        &self,
        turn_id: &str,
        item: &forge_provider_api::ItemId,
    ) -> Option<&ToolCall> {
        self.tool_store(turn_id, item.as_str())?.get_item(item)
    }

    /// Resolve a rendered call's original execution evidence by its local turn and item.
    pub(crate) fn tool_execution(
        &self,
        turn_id: &str,
        item: &str,
    ) -> Option<&crate::turn::ToolExecution> {
        self.tool_store(turn_id, item)?.execution(item)
    }

    /// Borrow one durable tool record under its full provider address.
    pub(crate) fn tool_history_record(
        &self,
        address: &crate::turn::ToolAddress,
    ) -> Option<(&str, &ToolCall, &crate::turn::ToolExecution)> {
        let turn_id = self.turn_by_address(&address.turn)?.id();
        let item = &address.item_id;
        let store = self.tool_store(turn_id, item.as_str())?;
        Some((
            turn_id,
            store.get_item(item)?,
            store.execution(item.as_str())?,
        ))
    }

    /// Get a tool's original commentary owner and group position.
    pub(crate) fn tool_history_location(
        &self,
        turn_id: &str,
        item: &forge_provider_api::ItemId,
    ) -> Option<(&str, usize, usize)> {
        let position = self.tool_position(turn_id, item.as_str())?;
        Some((
            self.entry.ordered[&position.entry].id(),
            position.group,
            position.item,
        ))
    }

    /// Resolve the tool and its ordered commentary owner without cloning either.
    pub(super) fn tool_content(
        &self,
        turn_id: &str,
        item: &str,
    ) -> Option<(&EntryPosition, &ExchangeEntry, (usize, usize), &ToolCall)> {
        let position = self.content_index.tools.get(turn_id)?.get(item)?;
        let entry = self.entry.ordered.get(&position.entry)?;
        let ExchangeEntry::Commentary { commentary } = entry else {
            unreachable!("indexed tool commentary");
        };
        let tool = commentary.tool[position.group].store.get(item)?;
        Some((
            &position.entry,
            entry,
            (position.group, position.item),
            tool,
        ))
    }

    /// Resolve the previous call in this tool's admitted commentary store.
    pub(crate) fn tool_predecessor_in_group(
        &self,
        address: &crate::turn::ToolAddress,
    ) -> Option<crate::turn::ToolAddress> {
        let turn_id = self.turn_by_address(&address.turn)?.id();
        let item = address.item_id.as_str();
        let position = self.tool_position(turn_id, item)?.item.checked_sub(1)?;
        let previous = self.tool_store(turn_id, item)?.item_order().get(position)?;
        Some(crate::turn::ToolAddress {
            turn: address.turn.clone(),
            item_id: previous.clone(),
        })
    }

    fn tool_store(&self, turn_id: &str, tool_id: &str) -> Option<&crate::turn::ToolStore> {
        let ToolPosition { entry, group, .. } = self.tool_position(turn_id, tool_id)?;
        let ExchangeEntry::Commentary { commentary } = &self.entry.ordered[&entry] else {
            unreachable!("indexed tool commentary");
        };
        Some(&commentary.tool[group].store)
    }

    /// Apply committed output bytes to the presentation copy at the corresponding prefix.
    pub(crate) fn append_projected_tool_output(
        &mut self,
        turn_id: &str,
        item: &forge_provider_api::ItemId,
        offset: usize,
        text: &str,
    ) -> bool {
        let Some(ToolPosition { entry, group, .. }) = self.tool_position(turn_id, item.as_str())
        else {
            return false;
        };
        let ExchangeEntry::Commentary { commentary } = self
            .entry
            .ordered
            .get_mut(&entry)
            .expect("indexed tool owner")
        else {
            unreachable!("indexed tool commentary");
        };
        commentary.tool[group]
            .store
            .append_projected_output(item, offset, text)
    }

    /// Update the recorded item's projected output, preserving deferred history reads.
    pub(crate) fn replace_projected_tool_output(
        &mut self,
        call: &crate::turn::ToolAddress,
        output: &crate::turn::ToolOutputText,
    ) -> Result<bool> {
        let Some((turn, _, _)) = self.tool_history_record(call) else {
            return Ok(false);
        };
        if self.output_store.is_none() {
            let turn = turn.to_owned();
            self.tool_store_mut(&turn, call.item_id.as_str())?
                .replace_projected_output(&call.item_id, output);
        }
        Ok(true)
    }

    pub(crate) fn settle_tools(&mut self, now_ms: i64) {
        self.settle_running_tools(now_ms, |_, _| {});
    }

    /// Settle active tools under their terminal turns for a checkpoint write.
    pub(super) fn stage_tool_settlement(&mut self, now_ms: i64) -> ToolSettlement {
        let mut undo = Vec::new();
        self.settle_running_tools(now_ms, |position, previous| undo.push((position, previous)));
        ToolSettlement(undo)
    }

    /// Restore the tool states and their indexed activity after a failed write.
    pub(super) fn restore_tool_settlement(&mut self, undo: ToolSettlement) {
        for (position, previous) in undo.0.into_iter().rev() {
            self.update_settling_tool(&position, |store, item| {
                store.restore_finish(item, previous);
            });
        }
    }

    fn settle_running_tools(
        &mut self,
        now_ms: i64,
        mut retain: impl FnMut(ToolPosition, crate::turn::ToolFinishUndo),
    ) {
        let now = self.tool_instant(now_ms);
        let finishing: Vec<_> = self
            .content_index
            .running_tools
            .iter()
            .filter_map(|running| {
                let (turn_id, _, _) = self.running_tool_at(&running.position);
                match self.turn_by_id(turn_id)?.state() {
                    crate::turn::TurnState::Finished { outcome } => {
                        Some((running.position.clone(), outcome))
                    }
                    crate::turn::TurnState::Running => None,
                }
            })
            .collect();
        for (position, outcome) in finishing {
            if let Some(previous) = self.update_settling_tool(&position, |store, item| {
                store.stage_finish(item, outcome, now)
            }) {
                retain(position, previous);
            }
        }
    }

    /// Recover orphaned background tools without changing settled foreground execution.
    pub(crate) fn interrupt_detached_background_tools(&mut self, observed_at: i64) -> Result<bool> {
        let observed_at = self.tool_instant(observed_at);
        let mut changed = false;
        for entry in self.entry.ordered.values_mut() {
            if let ExchangeEntry::Commentary { commentary } = entry {
                for tools in &mut commentary.tool {
                    changed |= tools.store.interrupt_detached_background(observed_at)?;
                }
            }
        }
        if changed {
            self.rebuild_tool_counter();
        }
        Ok(changed)
    }

    /// Integrates new timeline identities without changing existing tool ownership.
    pub(crate) fn reconcile_entries(&mut self) -> Result<()> {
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
    pub(crate) fn check_records(&self) -> impl Iterator<Item = &Arc<crate::checks::CheckRun>> {
        self.entry
            .iter()
            .filter_map(|entry| match entry {
                ExchangeEntry::Commentary { commentary } => Some(&commentary.check),
                _ => None,
            })
            .flatten()
    }

    /// Attaches a check to the commentary present at admission, retaining replay identities.
    pub(crate) fn record_check(
        &mut self,
        run: impl Into<Arc<crate::checks::CheckRun>>,
    ) -> Result<bool> {
        let run = run.into();
        run.owner.validate_exchange(self)?;
        if let Some(position) = self.content_index.check_owner.get(&run.id) {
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
            ensure!(previous.owner == run.owner, "check ownership cannot change");
            if Arc::ptr_eq(previous, &run)
                || crate::codec::to_value(previous.as_ref())?
                    == crate::codec::to_value(run.as_ref())?
            {
                return Ok(false);
            }
            *previous = run;
            return Ok(true);
        }
        let crate::timeline::TimelineOwner::Exchange { node_count, .. } = run.owner.as_ref() else {
            unreachable!()
        };
        let rank = node_count
            .checked_sub(1)
            .and_then(|index| self.node_list.source_handle_at(index))
            .map(|handle| self.node_list.position(handle).order);
        let owner = self
            .content_index
            .commentary
            .range(..=(rank, usize::MAX))
            .next_back()
            .cloned();
        let owner = owner.unwrap_or_else(|| {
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
            .get_mut(&owner)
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
        self.content_index.check_owner.insert(run.id.clone(), owner);
        commentary.check.insert(insertion, run);
        Ok(true)
    }

    pub fn tools(&self) -> impl Iterator<Item = (&crate::turn::Turn, &ToolCall)> {
        self.entry
            .iter()
            .filter_map(|entry| match entry {
                ExchangeEntry::Commentary { commentary } => Some(commentary),
                _ => None,
            })
            .flat_map(|commentary| &commentary.tool)
            .flat_map(|tools| {
                let turn = self.turn_by_id(&tools.turn_id);
                tools
                    .store
                    .iter()
                    .filter_map(move |tool| turn.map(|turn| (turn, tool)))
            })
    }

    /// Return the occupied duration of the exchange's tools without revisiting past calls.
    pub(crate) fn tool_duration(&self, now_ms: i64) -> Option<u64> {
        self.tool_duration_index()
            .elapsed(self.tool_instant(now_ms))
    }

    pub(crate) fn tool_duration_index(&self) -> &ToolDurationIndex {
        &self.content_index.tool_duration
    }

    /// Visit only tools with a live execution record and retain their native address.
    pub(crate) fn running_tools(
        &self,
    ) -> impl Iterator<Item = (&crate::turn::Turn, &forge_provider_api::ItemId, &ToolCall)> {
        self.content_index
            .running_tools
            .iter()
            .filter_map(|running| {
                let (turn, item, tool) = self.running_tool_at(&running.position);
                Some((self.turn_by_id(turn)?, item, tool))
            })
    }

    /// Describe the newest running tool and the number of other calls still running.
    pub(crate) fn running_tool_label(&self) -> Option<String> {
        let running = self.content_index.running_tools.len();
        let (_, _, tool) = self.running_tool_at(&self.content_index.running_tools.last()?.position);
        let title = if tool.title.trim().is_empty() {
            &tool.kind
        } else {
            &tool.title
        };
        Some(if running == 1 {
            title.clone()
        } else {
            format!("{title} (+{})", running - 1)
        })
    }

    fn running_tool_at(
        &self,
        ToolPosition { entry, group, item }: &ToolPosition,
    ) -> (&str, &forge_provider_api::ItemId, &ToolCall) {
        let ExchangeEntry::Commentary { commentary } = &self.entry.ordered[entry] else {
            unreachable!("indexed tool commentary");
        };
        let tools = &commentary.tool[*group];
        let item = &tools.store.item_order()[*item];
        let tool = tools.store.get_item(item).expect("indexed running tool");
        (&tools.turn_id, item, tool)
    }

    pub(crate) fn attribute_tool(
        &mut self,
        turn_id: &str,
        tool_id: &forge_provider_api::ItemId,
        checklist_item_id: &str,
    ) -> Result<bool> {
        ensure!(self.turn.iter().any(|turn| turn.id() == turn_id && turn.state() == crate::turn::TurnState::Running),
            "completed turn rejects attribution changes");
        Ok(self
            .tool_store_mut(turn_id, tool_id.as_str())?
            .attribute(tool_id, checklist_item_id))
    }

    /// Restore the prior unset attribution after a structural checklist save was rejected.
    pub(crate) fn restore_tool_attribution(
        &mut self,
        turn_id: &str,
        item: &forge_provider_api::ItemId,
        target: &str,
    ) {
        self.tool_store_mut(turn_id, item.as_str())
            .expect("staged attribution owner")
            .restore_attribution(item, target);
    }

    pub fn tools_for_turn<'exchange>(
        &'exchange self,
        turn_id: &'exchange str,
    ) -> impl Iterator<Item = &'exchange ToolCall> {
        self.entry
            .iter()
            .filter_map(|entry| match entry {
                ExchangeEntry::Commentary { commentary } => Some(commentary),
                _ => None,
            })
            .flat_map(|commentary| &commentary.tool)
            .filter(move |tools| tools.turn_id == turn_id)
            .flat_map(|tools| tools.store.iter())
    }

    fn tool_store_mut(&mut self, turn_id: &str, tool_id: &str) -> Result<&mut ToolStore> {
        let ToolPosition { entry, group, .. } = self
            .tool_position(turn_id, tool_id)
            .context("tool has no owned commentary")?;
        let ExchangeEntry::Commentary { commentary } = self
            .entry
            .ordered
            .get_mut(&entry)
            .expect("indexed tool owner")
        else {
            unreachable!("indexed tool commentary");
        };
        Ok(&mut commentary.tool[group].store)
    }

    /// Install a validated tool at the newly admitted node's source position.
    pub(super) fn install_tool(
        &mut self,
        turn_id: &str,
        item: &forge_provider_api::ItemId,
        prepared: ToolStore,
    ) {
        let anchor = format!("{turn_id}:content:{item}");
        let order = self
            .node_list
            .position(self.content_index.nodes[&anchor])
            .order;
        let owner = self.tool_admission_owner().unwrap_or_else(|| {
            self.insert_entry(
                Some(order),
                ExchangeEntry::Commentary {
                    commentary: Commentary {
                        id: format!("{anchor}:initial"),
                        source: CommentarySource::Initial { anchor },
                        tool: Vec::new(),
                        tool_group_by_turn: HashMap::new(),
                        check: Vec::new(),
                    },
                },
            )
        });
        let contribution =
            ToolCounter::contribution(prepared.get_item(item).expect("prepared admission"));
        let ExchangeEntry::Commentary { commentary } =
            self.entry.ordered.get_mut(&owner).expect("tool commentary")
        else {
            unreachable!("tool owner is commentary");
        };
        let group = if let Some(&group) = commentary.tool_group_by_turn.get(turn_id) {
            commentary.tool[group].store.install(prepared);
            group
        } else {
            let group = commentary.tool.len();
            commentary
                .tool_group_by_turn
                .insert(turn_id.to_owned(), group);
            commentary.tool.push(CommentaryTools {
                turn_id: turn_id.to_owned(),
                store: prepared,
            });
            group
        };
        let store = &commentary.tool[group].store;
        let position = ToolPosition {
            entry: owner,
            group,
            item: store.item_order().len() - 1,
        };
        let tool = store.get_item(item).expect("admitted tool");
        if is_question_call(tool) {
            self.content_index
                .set_question_call(&self.node_list, turn_id, item.as_str(), true);
        }
        self.content_index
            .tools
            .entry(turn_id.to_owned())
            .or_default()
            .insert(item.as_str().to_owned(), position.clone());
        self.content_index
            .running_tools
            .extend(RunningToolPosition::for_tool(&position, tool));
        self.content_index
            .tool_duration
            .replace(None, ToolInterval::of(tool));
        self.tool_counter.add(contribution);
    }

    fn tool_admission_owner(&self) -> Option<EntryPosition> {
        self.content_index.boundaries.last().cloned().filter(|position| {
            matches!(&self.entry.ordered[position], ExchangeEntry::Commentary { commentary } if self.commentary_is_eligible(commentary))
        })
    }

    /// Stage only the records that an eligible first checklist attribution can change.
    pub(crate) fn stage_checklist_tool(
        &self,
        call: &crate::turn::ToolAddress,
        event: &forge_provider_api::ItemEvent,
    ) -> Option<ChecklistToolUndo> {
        use forge_provider_api::ItemEvent;
        let turn = self.turn_by_address(&call.turn)?;
        if turn.state() != crate::turn::TurnState::Running {
            return None;
        }
        let item = &call.item_id;
        let edit = match event {
            ItemEvent::Started(_)
                if super::tool_event(event)
                    && !turn.has_tool(item.as_str())
                    && turn.provider_message(item).is_none() =>
            {
                let owner = self.tool_admission_owner().map(|position| {
                    let ExchangeEntry::Commentary { commentary } = &self.entry.ordered[&position]
                    else {
                        unreachable!("indexed tool commentary")
                    };
                    (position, commentary.tool.len())
                });
                ChecklistToolUndoEdit::Admission {
                    entry_next: self.entry.next,
                    owner,
                }
            }
            ItemEvent::Tool { .. } => {
                let store = self.tool_store(turn.id(), item.as_str())?;
                if store.get_item(item)?.checklist_item_id.is_some() {
                    return None;
                }
                store.stage_checklist_event(item, event).map_or(
                    ChecklistToolUndoEdit::Metadata,
                    ChecklistToolUndoEdit::Existing,
                )
            }
            _ => return None,
        };
        let timing = self
            .metrics
            .tool_timing_predecessor(turn.id(), item.as_str());
        Some(ChecklistToolUndo { timing, edit })
    }

    /// Restore the exact staged tool mutation and its activity before error finalization.
    pub(crate) fn restore_checklist_tool(
        &mut self,
        call: &crate::turn::ToolAddress,
        undo: ChecklistToolUndo,
        metadata: Option<&super::ToolMetadataUpdate>,
    ) {
        let turn_id = self
            .turn_by_address(&call.turn)
            .expect("staged checklist owner")
            .id()
            .to_owned();
        match undo.edit {
            ChecklistToolUndoEdit::Admission { entry_next, owner } => {
                self.restore_checklist_tool_admission(call, &turn_id, entry_next, owner);
            }
            ChecklistToolUndoEdit::Existing(previous) => {
                let position = self
                    .tool_position(&turn_id, call.item_id.as_str())
                    .expect("staged checklist tool");
                self.update_settling_tool(&position, |store, item| {
                    store.restore_checklist_event(item, previous);
                });
            }
            ChecklistToolUndoEdit::Metadata => {
                self.restore_tool_metadata(metadata.expect("accepted checklist metadata"));
            }
        }
        self.metrics.restore_tool_timing(undo.timing);
    }

    fn restore_checklist_tool_admission(
        &mut self,
        call: &crate::turn::ToolAddress,
        turn_id: &str,
        entry_next: usize,
        owner: Option<(EntryPosition, usize)>,
    ) {
        let items = self
            .content_index
            .tools
            .get_mut(turn_id)
            .expect("admitted tool index");
        let position = items
            .remove(call.item_id.as_str())
            .expect("admitted tool position");
        if items.is_empty() {
            self.content_index.tools.remove(turn_id);
        }
        let ExchangeEntry::Commentary { commentary } = self
            .entry
            .ordered
            .get_mut(&position.entry)
            .expect("admitted tool commentary")
        else {
            unreachable!("indexed tool commentary")
        };
        let store = &mut commentary.tool[position.group].store;
        let tool = store.restore_tail_admission(&call.item_id);
        if let Some((entry, group_count)) = owner {
            assert_eq!(position.entry, entry);
            if position.group == group_count {
                assert!(store.item_order().is_empty());
                assert_eq!(position.group + 1, commentary.tool.len());
                assert_eq!(
                    commentary.tool_group_by_turn.remove(turn_id),
                    Some(position.group)
                );
                commentary.tool.pop();
            }
        } else {
            assert_eq!(position.entry.1, entry_next);
            self.entry.remove(&position.entry);
            self.content_index.boundaries.remove(&position.entry);
            self.content_index.commentary.remove(&position.entry);
            self.entry.next = entry_next;
        }
        if let Some(running) = RunningToolPosition::for_tool(&position, &tool) {
            self.content_index.running_tools.remove(&running);
        }
        self.content_index
            .tool_duration
            .replace(ToolInterval::of(&tool), None);
        self.tool_counter
            .replace(ToolCounter::contribution(&tool), ToolCounter::default());

        let anchor = format!("{turn_id}:content:{}", call.item_id);
        let handle = self
            .content_index
            .nodes
            .remove(&anchor)
            .expect("admitted tool source");
        let source = self.node_list.position(handle);
        self.content_index.question_calls.remove(&source);
        remove_placement(&mut self.content_index.turn_nodes, turn_id, &source);
        let tail = self.node_list.len() - 1;
        assert_eq!(self.node_list.handle_at(tail), Some(handle));
        self.node_list.remove(tail);
        self.turn_mut(&call.turn)
            .expect("admitted tool turn")
            .restore_tool_admission(call.item_id.as_str());
    }

    /// Identify the last tool-placement boundary at one durable source node.
    pub(crate) fn tool_boundary_at_source(&self, node_id: &str) -> Option<&'static str> {
        let handle = *self.content_index.nodes.get(node_id)?;
        let order = self.node_list.position(handle).order;
        let boundary = self
            .content_index
            .boundaries
            .range((Some(order.clone()), 0)..=(Some(order), usize::MAX))
            .next_back()?;
        match &self.entry.ordered[boundary] {
            ExchangeEntry::Commentary { commentary } if self.commentary_is_eligible(commentary) => {
                Some(match &commentary.source {
                    CommentarySource::Initial { .. } => "initial",
                    CommentarySource::Provider { .. } => "commentary",
                })
            }
            _ => Some("barrier"),
        }
    }

    /// Install one committed tool after the caller validates the source and item predecessors.
    pub(crate) fn project_tool_admission(
        &mut self,
        call: &crate::turn::ToolAddress,
        turn_id: &str,
        commentary_anchor: Option<&str>,
        prepared: ToolStore,
        elapsed_ms: u64,
    ) -> Result<bool> {
        use crate::turn::{ToolState, TurnState};
        let item = &call.item_id;
        let Some(turn) = self.turn_by_address(&call.turn) else {
            return Ok(false);
        };
        if turn.id() != turn_id
            || turn.state() != TurnState::Running
            || turn.has_tool(item.as_str())
            || turn.provider_message(item).is_some()
            || prepared.item_order() != std::slice::from_ref(item)
            || prepared.execution(item.as_str()).is_none_or(|execution| {
                execution.address != call.turn
                    || execution.item_id != *item
                    || execution.outcome.is_some()
            })
            || prepared.get_item(item).is_none_or(|tool| {
                tool.id != item.as_str()
                    || tool.state() != ToolState::Running
                    || tool.started_at_ms.is_some()
                    || tool.completed_at_ms.is_some()
                    || tool.output.len() != 0
            })
        {
            return Ok(false);
        }
        let owner = self.tool_admission_owner();
        let anchor = format!("{turn_id}:content:{item}");
        if owner
            .as_ref()
            .map(|position| self.entry.ordered[position].id())
            != commentary_anchor
            || self.content_index.nodes.contains_key(&anchor)
            || self.tool_position(turn_id, item.as_str()).is_some()
        {
            return Ok(false);
        }
        self.install_projected_tool(call, turn_id, anchor, prepared)?;
        self.refresh_tool_timing(turn_id, item, elapsed_ms);
        self.metrics.observe_elapsed(elapsed_ms);
        Ok(true)
    }

    fn install_projected_tool(
        &mut self,
        call: &crate::turn::ToolAddress,
        turn_id: &str,
        anchor: String,
        prepared: ToolStore,
    ) -> Result<()> {
        self.turn_mut(&call.turn)?
            .admit_tool(call.item_id.as_str())?;
        self.append_content_node(ExchangeNode::TurnContent {
            id: anchor,
            turn_id: turn_id.to_owned(),
            item: TurnItem::Tool {
                id: call.item_id.to_string(),
            },
        });
        self.install_tool(turn_id, &call.item_id, prepared);
        Ok(())
    }

    /// Copy the addressed transition into the existing presentation exchange.
    pub(crate) fn project_tool_lifecycle(
        &mut self,
        source: &Self,
        update: &super::ToolLifecycleUpdate,
    ) -> Result<bool> {
        use crate::turn::{ToolLifecycle, TurnState};
        let item = &update.call.item_id;
        let address = &update.call.turn;
        let defer_output = self.output_store.is_some();
        let Some(turn) = self.turn_by_address(address) else {
            return Ok(false);
        };
        let turn_id = turn.id().to_owned();
        let Some(ToolPosition { entry, group, .. }) = source.tool_position(&turn_id, item.as_str())
        else {
            return Ok(false);
        };
        let ExchangeEntry::Commentary { commentary } = &source.entry.ordered[&entry] else {
            unreachable!("indexed tool commentary");
        };
        let store = &commentary.tool[group].store;
        if matches!(update.lifecycle, ToolLifecycle::Admitted) {
            if turn.state() != TurnState::Running
                || turn.has_tool(item.as_str())
                || turn.provider_message(item).is_some()
            {
                return Ok(false);
            }
            let anchor = format!("{turn_id}:content:{item}");
            let owner_matches = self.tool_admission_owner().map_or_else(
                || commentary.id == format!("{anchor}:initial"),
                |owner| self.entry.ordered[&owner].id() == commentary.id,
            );
            if !owner_matches {
                return Ok(false);
            }
            let prepared = store.project_admission(item, defer_output);
            self.install_projected_tool(&update.call, &turn_id, anchor, prepared)?;
        } else {
            let Some(position) = self.tool_position(&turn_id, item.as_str()) else {
                return Ok(false);
            };
            if self.entry.ordered[&position.entry].id() != commentary.id {
                return Ok(false);
            }
            let target = self.tool_store_mut(&turn_id, item.as_str())?;
            let previous = target.get_item(item).expect("indexed tool");
            let previous_position = RunningToolPosition::for_tool(&position, previous);
            let previous_interval = ToolInterval::of(previous);
            let previous_asks = is_question_call(previous);
            let previous = ToolCounter::contribution(previous);
            target.project_lifecycle(item, update.lifecycle, store, defer_output);
            let next = target.get_item(item).expect("projected tool");
            let next_position = RunningToolPosition::for_tool(&position, next);
            let next_interval = ToolInterval::of(next);
            let next_asks = is_question_call(next);
            let next = ToolCounter::contribution(next);
            self.tool_counter.replace(previous, next);
            self.content_index
                .tool_duration
                .replace(previous_interval, next_interval);
            self.replace_running_tool(previous_position, next_position);
            if previous_asks != next_asks {
                self.content_index.set_question_call(
                    &self.node_list,
                    &turn_id,
                    item.as_str(),
                    next_asks,
                );
            }
        }
        self.refresh_tool_timing(&turn_id, item, update.elapsed_ms);
        self.metrics
            .observe_elapsed(source.metrics.observed_elapsed_ms);
        Ok(true)
    }

    pub(super) fn refresh_tool_timing(
        &mut self,
        turn_id: &str,
        item: &forge_provider_api::ItemId,
        elapsed_ms: u64,
    ) {
        use crate::turn::ToolState;
        let tool = self.tool(turn_id, item).expect("recorded tool");
        let running = tool.state() == ToolState::Running && tool.started_at_ms.is_some();
        if tool.state() != ToolState::Running && tool.started_at_ms.is_none() {
            self.metrics.timing_complete = false;
        }
        self.metrics.block(
            super::ExchangeMetrics::tool_blocker_id(turn_id, item.as_str()),
            running,
            elapsed_ms,
        );
    }

    /// Apply only the committed fields of an indexed tool's metadata.
    pub(crate) fn project_tool_metadata(
        &mut self,
        source: &Self,
        update: &super::ToolMetadataUpdate,
    ) -> bool {
        let Some((turn_id, projected, execution)) = self.tool_history_record(&update.call) else {
            return false;
        };
        let Some((source_turn, tool, evidence)) = source.tool_history_record(&update.call) else {
            return false;
        };
        let item = update.call.item_id.as_str();
        if turn_id != source_turn
            || !update.change.matches(projected, execution)
            || self.tool_history_location(turn_id, &update.call.item_id)
                != source.tool_history_location(source_turn, &update.call.item_id)
        {
            return false;
        }
        let position = self
            .tool_position(turn_id, item)
            .expect("indexed tool metadata");
        self.update_settling_tool(&position, |store, item| {
            store.project_metadata(item, &update.change, tool, evidence);
        });
        self.metrics.observe_elapsed(update.elapsed_ms);
        true
    }

    /// Restore only the metadata and derived tool indexes staged by a rejected write.
    pub(crate) fn restore_tool_metadata(&mut self, update: &super::ToolMetadataUpdate) {
        let turn = self
            .turn_by_address(&update.call.turn)
            .expect("staged tool metadata owner");
        let position = self
            .tool_position(turn.id(), update.call.item_id.as_str())
            .expect("staged tool metadata position");
        self.update_settling_tool(&position, |store, item| {
            store.restore_metadata(item, &update.change);
        });
        self.metrics.observed_elapsed_ms = update.previous_elapsed_ms;
    }

    /// Update the original projected tool from its committed metadata or completion record.
    pub(crate) fn project_background_tool(
        &mut self,
        record: super::CommittedBackgroundTool,
    ) -> Result<bool> {
        let super::CommittedBackgroundTool {
            call,
            tool,
            execution,
            elapsed_ms,
        } = record;
        let Some(turn) = self.turn_by_address(&call.turn) else {
            return Ok(false);
        };
        if turn.state() == crate::turn::TurnState::Running
            || !self.has_running_background_tool(&call.turn, &call.item_id)
        {
            return Ok(false);
        }
        let turn_id = turn.id().to_owned();
        let Some(position) = self.tool_position(&turn_id, call.item_id.as_str()) else {
            return Ok(false);
        };
        let defer_output = self.output_store.is_some();
        self.update_settling_tool(&position, |store, item| {
            store.project_record(item, tool, execution, defer_output);
        });
        self.refresh_tool_timing(&turn_id, &call.item_id, elapsed_ms);
        Ok(true)
    }

    /// Admit late native updates only for a positively certified background command.
    pub(crate) fn accepts_settled_tool_update(
        &self,
        address: &crate::provider::TurnAddress,
        item_id: &forge_provider_api::ItemId,
        event: &forge_provider_api::ItemEvent,
    ) -> bool {
        let Some(turn) = self.turn_by_address(address) else {
            return false;
        };
        let Some(store) = self.tool_store(turn.id(), item_id.as_str()) else {
            return false;
        };
        store.execution(item_id.as_str()).is_some_and(|execution| {
            execution.address == *address
                && store
                    .get_item(item_id)
                    .is_some_and(|tool| execution.accepts_event_after_turn(tool, event))
        })
    }

    /// Check the native lifetime of the addressed tool without inspecting another item.
    pub(crate) fn has_running_background_tool(
        &self,
        address: &crate::provider::TurnAddress,
        item_id: &forge_provider_api::ItemId,
    ) -> bool {
        self.turn_by_address(address).is_some_and(|turn| {
            let Some(ToolPosition { entry, group, .. }) =
                self.tool_position(turn.id(), item_id.as_str())
            else {
                return false;
            };
            let ExchangeEntry::Commentary { commentary } = &self.entry.ordered[&entry] else {
                unreachable!("indexed tool commentary");
            };
            commentary.tool[group]
                .store
                .accepts_background_completion(address, item_id)
        })
    }

    /// Apply a prepared observed tool transition to its retained commentary and timing owners.
    pub(crate) fn project_committed_observed_tool(
        &mut self,
        record: super::CommittedObservedTool,
    ) -> Result<bool> {
        let super::CommittedObservedTool {
            call,
            tool,
            execution,
            predecessor,
            prior_bytes,
            prior_digest,
            was_settled,
            replace_output,
            elapsed_ms,
            activity_elapsed_ms,
        } = record;
        let Some(turn) = self.turn_by_address(&call.turn) else {
            return Ok(false);
        };
        if (turn.state() != crate::turn::TurnState::Running) != was_settled {
            return Ok(false);
        }
        let Some((turn_id, current, current_execution)) = self.tool_history_record(&call) else {
            return Ok(false);
        };
        if current_execution.address != call.turn
            || current_execution.item_id != call.item_id
            || current.id != call.item_id.as_str()
            || execution.address != call.turn
            || execution.item_id != call.item_id
            || tool.id != call.item_id.as_str()
            || tool.kind != current.kind
            || tool.checklist_item_id != current.checklist_item_id
            || !predecessor.matches(current, current_execution)
            || current.output.len() != prior_bytes
            || current.output.digest() != prior_digest
            || (replace_output && !execution.has_output_snapshot())
        {
            return Ok(false);
        }
        let turn_id = turn_id.to_owned();
        let position = self
            .tool_position(&turn_id, call.item_id.as_str())
            .expect("validated tool owner");
        self.update_settling_tool(&position, |store, item| {
            store.project_record(item, tool, execution, !replace_output);
        });
        self.refresh_tool_timing(&turn_id, &call.item_id, activity_elapsed_ms);
        self.metrics.observe_elapsed(elapsed_ms);
        Ok(true)
    }

    pub(crate) fn record_tool_event(
        &mut self,
        turn_id: &str,
        address: &crate::provider::TurnAddress,
        item_id: &forge_provider_api::ItemId,
        event: &forge_provider_api::ItemEvent,
        now_ms: i64,
    ) -> Result<bool> {
        ensure!(
            self.turn_by_address(address)
                .is_some_and(|turn| turn.id() == turn_id
                    && (turn.state() == crate::turn::TurnState::Running
                        || self.accepts_settled_tool_update(address, item_id, event))),
            "completed turn rejects tool events"
        );
        let tool_id = item_id.as_str();
        let now = self.tool_instant(now_ms);
        if let Some(
            ref position @ ToolPosition {
                ref entry, group, ..
            },
        ) = self.tool_position(turn_id, tool_id)
        {
            let ExchangeEntry::Commentary { commentary } = self
                .entry
                .ordered
                .get_mut(entry)
                .expect("indexed tool owner")
            else {
                unreachable!("indexed tool commentary");
            };
            let store = &mut commentary.tool[group].store;
            if matches!(
                event,
                forge_provider_api::ItemEvent::Tool {
                    event: forge_provider_api::ToolItemEvent::Output(_),
                }
            ) {
                return Ok(store.record_item(address, item_id, event, now)?);
            }
            let previous = store.get_item(item_id).expect("indexed tool");
            let previous_position = RunningToolPosition::for_tool(&position, previous);
            let previous_interval = ToolInterval::of(previous);
            let previous_asks = is_question_call(previous);
            let previous = ToolCounter::contribution(previous);
            if !store.record_item(address, item_id, event, now)? {
                return Ok(false);
            }
            let current = store.get_item(item_id).expect("updated tool");
            let current_position = RunningToolPosition::for_tool(&position, current);
            let current_interval = ToolInterval::of(current);
            let current_asks = is_question_call(current);
            let current = ToolCounter::contribution(current);
            self.tool_counter.replace(previous, current);
            self.content_index
                .tool_duration
                .replace(previous_interval, current_interval);
            self.replace_running_tool(previous_position, current_position);
            if previous_asks != current_asks {
                self.content_index.set_question_call(
                    &self.node_list,
                    turn_id,
                    tool_id,
                    current_asks,
                );
            }
            return Ok(true);
        }
        anyhow::bail!("tool has no owned commentary")
    }

    pub(super) fn prepare_turn_tool_finishes(
        &self,
        turn_id: &str,
        outcome: crate::turn::TurnOutcome,
        now_ms: i64,
    ) -> Vec<crate::turn::ToolTurnFinish> {
        let now = self.tool_instant(now_ms);
        self.running_tools_for_turn(turn_id)
            .filter_map(|(tool, execution)| {
                crate::turn::ToolTurnFinish::prepare(tool, execution, outcome, now)
            })
            .collect()
    }

    pub(super) fn can_apply_turn_tool_finishes(
        &self,
        turn_id: &str,
        outcome: crate::turn::TurnOutcome,
        finishes: &[crate::turn::ToolTurnFinish],
    ) -> bool {
        let mut required = self
            .running_tools_for_turn(turn_id)
            .filter(|(tool, execution)| {
                crate::turn::ToolTurnFinish::is_required(tool, execution, outcome)
            });
        finishes.iter().all(|finish| {
            required
                .next()
                .is_some_and(|(tool, execution)| finish.can_apply(tool, execution))
        }) && required.next().is_none()
    }

    fn running_tools_for_turn<'a>(
        &'a self,
        turn_id: &'a str,
    ) -> impl Iterator<Item = (&'a ToolCall, &'a crate::turn::ToolExecution)> + 'a {
        self.content_index
            .running_tools
            .iter()
            .filter_map(move |running| {
                let (owner, item, tool) = self.running_tool_at(&running.position);
                (owner == turn_id).then(|| {
                    let store = self
                        .tool_store(owner, item.as_str())
                        .expect("indexed owner");
                    (
                        tool,
                        store.execution(item.as_str()).expect("indexed execution"),
                    )
                })
            })
    }

    pub(super) fn apply_turn_tool_finishes(
        &mut self,
        turn_id: &str,
        finishes: &[crate::turn::ToolTurnFinish],
    ) {
        for finish in finishes {
            let position = self
                .tool_position(turn_id, finish.call.item_id.as_str())
                .expect("prepared terminal tool owner");
            self.update_settling_tool(&position, |store, _| {
                store.apply_turn_finish(finish);
            });
        }
    }

    fn update_settling_tool<T>(
        &mut self,
        position: &ToolPosition,
        update: impl FnOnce(&mut ToolStore, &forge_provider_api::ItemId) -> T,
    ) -> T {
        let ToolPosition { entry, group, item } = position;
        let ExchangeEntry::Commentary { commentary } = self
            .entry
            .ordered
            .get_mut(entry)
            .expect("indexed tool owner")
        else {
            unreachable!("tool owner is commentary");
        };
        let tools = &mut commentary.tool[*group];
        let store = &mut tools.store;
        let item = store.item_order()[*item].clone();
        let previous = store.get_item(&item).expect("indexed tool");
        let previous_running = RunningToolPosition::for_tool(position, previous);
        let previous_interval = ToolInterval::of(previous);
        let previous_counter = ToolCounter::contribution(previous);
        let previous_asks = is_question_call(previous);
        let result = update(store, &item);
        let current = store.get_item(&item).expect("updated tool");
        let current_running = RunningToolPosition::for_tool(position, current);
        self.tool_counter
            .replace(previous_counter, ToolCounter::contribution(current));
        self.content_index
            .tool_duration
            .replace(previous_interval, ToolInterval::of(current));
        let current_asks = is_question_call(current);
        if previous_asks != current_asks {
            self.content_index.set_question_call(
                &self.node_list,
                &tools.turn_id,
                &current.id,
                current_asks,
            );
        }
        self.replace_running_tool(previous_running, current_running);
        result
    }

    fn replace_running_tool(
        &mut self,
        previous: Option<RunningToolPosition>,
        current: Option<RunningToolPosition>,
    ) {
        if previous != current {
            if let Some(previous) = previous {
                self.content_index.running_tools.remove(&previous);
            }
            self.content_index.running_tools.extend(current);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn check_result_dependents_follow_message_eligibility_and_source_order() -> Result<()> {
        use crate::provider::events::HarnessEvent;
        use crate::turn::test_support;
        use forge_provider_api::{
            AgentMessageRole, ItemEvent, MessageClassification, MessageItemEvent,
        };

        fn dependent_text<'exchange>(
            exchange: &'exchange Exchange,
            input: &str,
        ) -> Vec<&'exchange str> {
            let handle = exchange
                .content_node_handle(input)
                .expect("retained result delivery");
            exchange
                .check_result_dependents(&exchange.node_list[handle])
                .into_iter()
                .map(|node| {
                    exchange
                        .message_for_node(node)
                        .expect("dependent message")
                        .text()
                })
                .collect()
        }

        let mut exchange = crate::storage::test::running_exchange("check-dependencies");
        let address = test_support::address(&exchange, "native");
        exchange.start_turn(address.clone(), 30)?;
        for (item, role, text, runs) in [
            (
                "answer",
                Some(AgentMessageRole::Response),
                "Answer",
                vec!["build", "test"],
            ),
            ("unclassified", None, "Draft", vec!["build"]),
            (
                "unrelated",
                Some(AgentMessageRole::Response),
                "Other run",
                vec!["lint"],
            ),
            ("later", None, "Later answer", Vec::new()),
        ] {
            let HarnessEvent::Native { scope, event, .. } =
                test_support::message(&address, item, role, text)
            else {
                unreachable!()
            };
            exchange.observe_provider_evidence(
                &scope,
                &event,
                31,
                runs.into_iter().map(str::to_owned).collect(),
            )?;
        }
        let result = |run: &str, complete| forge_provider_api::forge::CheckResult {
            run_id: run.to_owned(),
            exchange_id: "check-dependencies".into(),
            state: forge_provider_api::forge::CheckResultState::Passed,
            complete,
            checks: Vec::new(),
        };
        let delivery_id = exchange
            .append_input(
                InputIntent::User {
                    content: crate::input::UserInputContent::CheckResult {
                        result: Box::new(result("build", true)),
                        additional_results: vec![result("test", true), result("lint", false)],
                    },
                },
                "Received check results".into(),
                32,
            )?
            .id
            .clone();
        assert_eq!(dependent_text(&exchange, &delivery_id), ["Answer", "Draft"]);
        assert!(
            exchange.check_delivery_changes_previous_boundary(
                &exchange.node_list[exchange
                    .content_node_handle(&delivery_id)
                    .expect("first delivery")]
            )
        );

        let classify = |item, role| {
            test_support::item_event(
                &address,
                item,
                ItemEvent::Message {
                    event: MessageItemEvent::Classified(MessageClassification::Known(role)),
                },
            )
        };
        exchange.observe_event(&classify("unclassified", AgentMessageRole::Commentary), 33)?;
        let HarnessEvent::Native { scope, event, .. } =
            classify("later", AgentMessageRole::Response)
        else {
            unreachable!()
        };
        exchange.observe_provider_evidence(&scope, &event, 34, vec!["test".into()])?;
        assert_eq!(
            dependent_text(&exchange, &delivery_id),
            ["Answer", "Later answer"]
        );

        exchange.observe_event(&test_support::message_completed(&address, "answer", ""), 35)?;
        assert_eq!(dependent_text(&exchange, &delivery_id), ["Later answer"]);
        let reopened: Exchange = serde_json::from_value(serde_json::to_value(&exchange)?)?;
        assert_eq!(dependent_text(&reopened, &delivery_id), ["Later answer"]);

        let next_delivery_id = exchange
            .append_input(
                InputIntent::User {
                    content: crate::input::UserInputContent::CheckResult {
                        result: Box::new(result("lint", true)),
                        additional_results: Vec::new(),
                    },
                },
                "Received more results".into(),
                36,
            )?
            .id
            .clone();
        for input in [delivery_id, next_delivery_id] {
            let handle = exchange
                .content_node_handle(&input)
                .expect("retained delivery");
            assert!(
                !exchange.check_delivery_changes_previous_boundary(&exchange.node_list[handle])
            );
        }
        Ok(())
    }

    #[test]
    fn commentary_tool_groups_retain_order_after_reload_and_admission_rollback() -> Result<()> {
        use crate::turn::test_support::{address, completed_event, item_event};
        use forge_provider_api::{
            InspectableArguments, ItemEvent, ItemId, ItemStart, ToolDescriptor,
        };

        let mut exchange = crate::storage::test::running_exchange("tool-groups");
        let first = address(&exchange, "first");
        exchange.resume(1)?;
        exchange.start_turn(first.clone(), 1)?;
        let tool = || {
            ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                name: "view".into(),
                title: "View".into(),
                semantics: Default::default(),
                arguments: InspectableArguments::new(serde_json::Value::Null),
            }))
        };
        assert!(exchange.observe_event(&item_event(&first, "one", tool()), 2)?);
        let mut exchange: Exchange = crate::codec::from_value(crate::codec::to_value(&exchange)?)?;
        assert!(exchange.observe_event(&item_event(&first, "two", tool()), 3)?);
        let first_id = exchange.turn_by_address(&first).unwrap().id().to_owned();
        let one = ItemId::new("one")?;
        let (commentary, group, position) =
            exchange.tool_history_location(&first_id, &one).unwrap();
        assert_eq!((group, position), (0, 0));
        let commentary = commentary.to_owned();
        assert_eq!(
            exchange.tool_history_location(&first_id, &ItemId::new("two")?),
            Some((commentary.as_str(), 0, 1))
        );
        let completed = completed_event(
            &first,
            crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            4,
        );
        assert!(exchange.observe_event(&completed, 4)?);

        let second = address(&exchange, "second");
        exchange.start_turn(second.clone(), 5)?;
        let second_id = exchange.turn_by_address(&second).unwrap().id().to_owned();
        let call = crate::turn::ToolAddress {
            turn: second.clone(),
            item_id: ItemId::new("three")?,
        };
        let undo = exchange
            .stage_checklist_tool(&call, &tool())
            .context("admission predecessor")?;
        assert!(exchange.observe_event(&item_event(&second, "three", tool()), 6)?);
        assert_eq!(
            exchange.tool_history_location(&second_id, &call.item_id),
            Some((commentary.as_str(), 1, 0))
        );
        exchange.restore_checklist_tool(&call, undo, None);
        assert!(
            exchange
                .tool_history_location(&second_id, &call.item_id)
                .is_none()
        );

        assert!(exchange.observe_event(&item_event(&second, "three", tool()), 7)?);
        assert!(exchange.observe_event(&item_event(&second, "four", tool()), 8)?);
        assert_eq!(
            exchange.tool_history_location(&second_id, &call.item_id),
            Some((commentary.as_str(), 1, 0))
        );
        assert_eq!(
            exchange.tool_history_location(&second_id, &ItemId::new("four")?),
            Some((commentary.as_str(), 1, 1))
        );
        Ok(())
    }

    #[test]
    fn failed_child_admission_removes_only_the_staged_delegation() -> Result<()> {
        let mut exchange = crate::storage::test::running_exchange("parent");
        let task = crate::agent::AgentTask {
            id: "child-task".into(),
            session_id: exchange.session_id.clone(),
            agent_id: "child-agent".into(),
            operation_id: "spawn".into(),
            ordinal: 1,
            source: crate::agent::AgentSource::Model,
            parent_exchange_id: exchange.id.clone(),
            message: "Inspect the source".into(),
            state: crate::exchange::ExchangeState::Queued,
            final_response: None,
            error: None,
            parent_reported: false,
            cancelled_by: None,
            created_at_ms: 3,
            last_activity_at_ms: None,
            completed_at_ms: None,
        };
        let prompt = exchange.prompt.as_ptr();
        let prior = crate::codec::to_value(&exchange)?;
        let order = exchange.source_node_count();
        let error = exchange
            .commit_agent_task::<()>(&task, |staged| {
                assert!(
                    matches!(staged.node_list.last(), Some(ExchangeNode::AgentReference { agent })
                if agent.child_exchange_id == task.id)
                );
                anyhow::bail!("child admission refused")
            })
            .unwrap_err();
        assert_eq!(error.to_string(), "child admission refused");
        assert_eq!(crate::codec::to_value(&exchange)?, prior);
        assert_eq!(exchange.source_node_count(), order);
        assert!(!exchange.has_content_node("parent:agent:child-agent:spawn"));
        exchange.commit_agent_task(&task, |_| Ok(()))?;
        assert_eq!(exchange.source_node_count(), order + 1);
        assert_eq!(exchange.prompt.as_ptr(), prompt);
        Ok(())
    }

    #[test]
    fn failed_execution_content_restores_report_position_and_entry() -> Result<()> {
        let mut exchange = crate::storage::test::running_exchange("execution");
        let report = |object_id: &str| ExchangeNode::ImplementationReport {
            id: "execution:implementation-report".into(),
            reference: crate::plan::implementation_report::ImplementationReportRef {
                object_id: object_id.into(),
                files: 0,
                helpers: 0,
                incomplete: false,
            },
            report: None,
        };
        let artifact = |id: &str| ExchangeNode::ArtifactChange {
            change: super::super::ArtifactChange {
                id: id.into(),
                path: "src.rs".into(),
                diff_text: "change".into(),
                created_at_ms: 1,
                revision_request: true,
                declaration: None,
            },
        };
        exchange.append_content_node(report("previous"));
        exchange.append_content_node(artifact("retained"));
        let report_id = "execution:implementation-report";
        let previous = serde_json::to_value(&exchange)?;
        let previous_report = exchange.entry.by_id[report_id].clone();
        let previous_artifact = exchange.entry.by_id["retained"].clone();
        let report_handle = exchange.content_node_handle(report_id).unwrap();
        let artifact_handle = exchange.content_node_handle("retained").unwrap();
        let report_placement = exchange.node_list.position(report_handle);
        let artifact_placement = exchange.node_list.position(artifact_handle);

        let error = exchange
            .commit_execution_content(
                vec![artifact("new")],
                Some(report("replacement")),
                |staged| -> Result<()> {
                    assert_eq!(staged.content_node_position("retained"), Some(0));
                    assert_eq!(staged.content_node_position("new"), Some(1));
                    assert_eq!(staged.content_node_position(report_id), Some(2));
                    assert_eq!(staged.content_node_handle(report_id), Some(report_handle));
                    assert_eq!(
                        staged.node_list.position(artifact_handle),
                        artifact_placement
                    );
                    assert_eq!(staged.entry.by_id[report_id].1, previous_report.1);
                    anyhow::bail!("execution commit refused")
                },
            )
            .unwrap_err();
        assert_eq!(error.to_string(), "execution commit refused");
        assert_eq!(serde_json::to_value(&exchange)?, previous);
        assert_eq!(exchange.entry.by_id[report_id], previous_report);
        assert_eq!(exchange.entry.by_id["retained"], previous_artifact);
        assert_eq!(exchange.node_list.position(report_handle), report_placement);
        assert_eq!(
            exchange.node_list.position(artifact_handle),
            artifact_placement
        );
        assert_eq!(exchange.content_node_position(report_id), Some(0));
        assert_eq!(exchange.content_node_position("new"), None);

        exchange.commit_execution_content(
            vec![artifact("new")],
            Some(report("replacement")),
            |_| Ok(()),
        )?;
        assert_eq!(exchange.content_node_position(report_id), Some(2));
        assert_eq!(exchange.content_node_handle(report_id), Some(report_handle));
        assert_eq!(
            exchange.node_list.position(artifact_handle),
            artifact_placement
        );
        assert!(matches!(
            exchange.node_list.last(),
            Some(ExchangeNode::ImplementationReport { reference, .. })
                if reference.object_id == "replacement"
        ));
        Ok(())
    }
}
