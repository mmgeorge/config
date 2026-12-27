use super::source_sequence::{SourceHandle, SourceOrder, SourcePosition};
use super::tool_duration::ToolDurationIndex;
use super::{ExchangeInput, ExchangeNode};
use crate::turn::{ToolCall, ToolStore};
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::sync::Arc;

/// Orders visible exchange content independently of provider execution boundaries.
#[derive(Clone, Debug, PartialEq)]
pub enum ExchangeEntry {
    Commentary { commentary: Commentary },
    Steering { id: String },
    Response { id: String },
    Event { id: String },
}

impl ExchangeEntry {
    pub(crate) fn anchor(&self) -> &str {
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

#[derive(Clone, Debug)]
/// Owns activity records for one commentary without duplicating provider payloads.
pub struct Commentary {
    pub(crate) id: String,
    pub(crate) source: CommentarySource,
    pub tool: Vec<CommentaryTools>,
    /// Locate the latest group admitted for each turn without walking the commentary's history.
    pub(super) tool_group_by_turn: HashMap<String, usize>,
    pub(crate) check: Vec<Arc<crate::checks::CheckRun>>,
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

#[derive(Clone, Debug, PartialEq)]
pub enum CommentarySource {
    Provider { turn_id: String, message_id: String },
    Initial { anchor: String },
}

#[derive(Clone, Debug, PartialEq)]
pub struct CommentaryTools {
    pub turn_id: String,
    pub store: ToolStore,
}

/// Keep ordering separate from identity so inserting a row preserves unrelated tool handles.
#[derive(Clone, Debug, Default)]
pub struct EntryList {
    pub(super) ordered: BTreeMap<EntryPosition, ExchangeEntry>,
    pub(super) by_id: HashMap<String, EntryPosition>,
    pub(super) next: usize,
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

    pub(super) fn remove(&mut self, position: &EntryPosition) {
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

pub(super) type EntryPosition = (Option<SourceOrder>, usize);

/// Locate an item in stable commentary, group, and admission order.
#[derive(Clone, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub(super) struct ToolPosition {
    pub(super) entry: EntryPosition,
    pub(super) group: usize,
    pub(super) item: usize,
}

/// Order active calls by native start time, breaking ties in transcript order.
#[derive(Clone, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub(super) struct RunningToolPosition {
    started_at_ms: Option<i64>,
    pub(super) position: ToolPosition,
}

impl RunningToolPosition {
    pub(super) fn for_tool(position: &ToolPosition, tool: &ToolCall) -> Option<Self> {
        (tool.state() == crate::turn::ToolState::Running).then(|| Self {
            started_at_ms: tool.started_at_ms,
            position: position.clone(),
        })
    }
}

/// Index the source order and ownership of live exchange content.
#[derive(Clone, Debug, Default)]
pub struct ContentIndex {
    pub(super) approval_resolution: HashMap<String, usize>,
    pub(super) turn: HashMap<String, usize>,
    pub(super) compactions: BTreeSet<SourcePosition>,
    pub(super) tools: HashMap<String, HashMap<String, ToolPosition>>,
    pub(super) running_tools: BTreeSet<RunningToolPosition>,
    pub(super) tool_duration: ToolDurationIndex,
    pub(super) nodes: HashMap<String, SourceHandle>,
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
    pub(super) question_calls: BTreeSet<SourcePosition>,
    pub(super) question_replies: BTreeSet<SourcePosition>,
    pub(super) question_rows: BTreeSet<SourcePosition>,
    pub(super) boundaries: BTreeSet<EntryPosition>,
    pub(super) commentary: BTreeSet<EntryPosition>,
    pub(super) check_positions: HashMap<String, EntryPosition>,
    pub(super) responses: BTreeSet<SourcePosition>,
    pub(super) selected_response: Option<SourcePosition>,
    pub(super) response_start_turn: usize,
    pub(super) has_final_assistant: bool,
    pub(super) check_results: HashMap<String, BTreeSet<SourcePosition>>,
    pub(super) layout_response_boundaries: BTreeSet<SourcePosition>,
    pub(super) response_dependencies: HashMap<String, BTreeSet<SourcePosition>>,
}

impl ContentIndex {
    pub(super) fn index_layout_response(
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

    pub(super) fn index_consumption_anchor(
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

    pub(super) fn set_question_call(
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

    pub(super) fn index_node(&mut self, position: &SourcePosition, node: &ExchangeNode) {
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
        if let Some(run) = node.check_result_run_id() {
            self.check_results
                .entry(run.to_owned())
                .or_default()
                .insert(position.clone());
        }
    }

    pub(super) fn unindex_input(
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
        if let Some(run) = node.check_result_run_id() {
            remove_placement(&mut self.check_results, run, position);
        }
    }
}

pub(super) fn remove_placement<Key, Lookup, Placement>(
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

pub(super) fn is_question_call(tool: &ToolCall) -> bool {
    !tool.failed
        && tool
            .title
            .split('(')
            .next()
            .unwrap_or_default()
            .trim()
            .ends_with("question_ask")
}

pub(super) fn is_final_assistant(message: &crate::turn::Message) -> bool {
    message.kind() == crate::turn::MessageKind::Assistant
        && message.display() == crate::turn::MessageDisplay::Response
}

pub use crate::ToolCounter;
