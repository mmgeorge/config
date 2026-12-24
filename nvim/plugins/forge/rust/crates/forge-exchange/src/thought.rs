use super::{CommentarySource, Exchange, ExchangeEntry, ExchangeNode};
use crate::error::{Context, Result};
use crate::turn::{
    Message, MessageState, ToolCall, ToolState, Turn, TurnItem, TurnOutcome, TurnState,
};
use std::collections::{HashMap, HashSet};

pub struct ThoughtCall<'source> {
    pub id: &'source str,
    pub turn: &'source Turn,
    pub tool: &'source ToolCall,
}

#[derive(Default)]
pub struct ThoughtGroup<'source> {
    pub call: Vec<ThoughtCall<'source>>,
    pub live: bool,
    /// The current commentary stays live even when all of its tools have completed.
    pub current: bool,
}

pub struct CommentaryView<'source> {
    pub id: String,
    /// Provider turn that starts this section, when it contains provider activity.
    pub turn: Option<&'source Turn>,
    pub message: Option<&'source Message>,
    /// Whether this section can display the exchange's pre-commentary heading.
    pub initial_heading: bool,
    pub tools: ThoughtGroup<'source>,
    pub writes: ThoughtGroup<'source>,
    pub checks: Vec<&'source crate::checks::CheckRun>,
}

impl CommentaryView<'_> {
    pub fn has_activity(&self) -> bool {
        !self.tools.call.is_empty() || !self.writes.call.is_empty() || !self.checks.is_empty()
    }

    fn continues_into(&self, activity: &Self) -> bool {
        !self.turn.zip(activity.turn).is_some_and(|(before, after)| {
            before.id() != after.id()
                && [before, after].iter().any(|turn| {
                    matches!(
                        turn.state(),
                        TurnState::Finished {
                            outcome: TurnOutcome::Interrupted
                        }
                    )
                })
        })
    }
}

pub enum EntryPart<'source> {
    Commentary(usize),
    Event(Vec<&'source ExchangeNode>),
}

pub struct ExchangeContentView<'source> {
    pub commentary: Vec<CommentaryView<'source>>,
    pub part: Vec<EntryPart<'source>>,
}

impl<'source> ExchangeContentView<'source> {
    /// Take checks through the first response turn for the exchange's results row.
    ///
    /// A commentary left with no text and no tool activity no longer has anything to draw, so
    /// its part leaves the view rather than drawing an empty placeholder.
    pub fn take_checks<'turn>(
        &mut self,
        result_turns: impl Iterator<Item = &'turn Turn>,
    ) -> Vec<&'source crate::checks::CheckRun> {
        let result_turn_ids: HashSet<_> = result_turns.map(Turn::id).collect();
        let mut checks = Vec::new();
        for commentary in &mut self.commentary {
            if commentary
                .turn
                .is_none_or(|turn| result_turn_ids.contains(turn.id()))
            {
                checks.append(&mut commentary.checks);
            }
        }
        let commentary = &self.commentary;
        self.part.retain(|part| match part {
            EntryPart::Commentary(index) => {
                let view = &commentary[*index];
                view.message.is_some() || view.has_activity()
            }
            EntryPart::Event(_) => true,
        });
        checks
    }

    fn merge_activity(&mut self, destination: usize, source: usize) {
        let source = &mut self.commentary[source];
        let tools = std::mem::take(&mut source.tools);
        let writes = std::mem::take(&mut source.writes);
        let checks = std::mem::take(&mut source.checks);
        let destination = &mut self.commentary[destination];
        destination.tools.live |= tools.live;
        destination.tools.current |= tools.current;
        destination.tools.call.extend(tools.call);
        destination.writes.live |= writes.live;
        destination.writes.current |= writes.current;
        destination.writes.call.extend(writes.call);
        destination.checks.extend(checks);
    }
}

impl Exchange {
    /// A delayed acknowledgement can place a result before a message that already streamed.
    pub fn awaits_check_result(&self, node: &ExchangeNode, message: &Message) -> bool {
        message
            .pending_check_results
            .iter()
            .any(|run| !self.check_result_precedes(run, node))
    }

    /// Identify the check continuation boundary for activity placement.
    pub fn response_continues_with_checks(&self, node: &ExchangeNode) -> bool {
        let Some(position) = self.content_node_position(node.id()) else {
            return false;
        };
        self.input_after(position).is_some_and(|prompt| {
            matches!(
                &prompt.intent,
                super::InputIntent::User {
                    content: crate::input::UserInputContent::CheckResult { .. }
                }
            )
        })
    }

    /// Borrow commentary and tools at their retained section-local positions.
    pub fn content<'source>(
        &'source self,
        nodes: &[&'source ExchangeNode],
        include_initial: bool,
    ) -> Result<ExchangeContentView<'source>> {
        let nodes = nodes
            .iter()
            .copied()
            .filter(|node| self.displays_node(node))
            .collect::<Vec<_>>();
        let nodes = nodes.as_slice();
        let visible: HashMap<_, _> = nodes
            .iter()
            .enumerate()
            .map(|(position, node)| (node.id(), position))
            .collect();
        let mut visible_tools = HashMap::<&str, Vec<((usize, usize), ThoughtCall<'source>)>>::new();
        let mut has_question = false;
        for node in self.node_list.iter() {
            match node {
                ExchangeNode::QuestionPresented { .. } => has_question = true,
                ExchangeNode::TurnContent {
                    turn_id,
                    item: TurnItem::Tool { id },
                    ..
                } => {
                    let Some((_, entry, order, tool)) = self.tool_content(turn_id, id) else {
                        continue;
                    };
                    if visible.contains_key(node.id()) {
                        let turn = self
                            .turn_by_id(turn_id)
                            .context("tool references a missing turn")?;
                        visible_tools.entry(entry.id()).or_default().push((
                            order,
                            ThoughtCall {
                                id: node.id(),
                                turn,
                                tool,
                            },
                        ));
                    }
                }
                _ => {}
            }
        }
        let active = self.entry.iter().rev()
            .find(|entry| match entry {
                ExchangeEntry::Commentary { commentary } => self.commentary_is_eligible(commentary)
                    || matches!(&commentary.source, CommentarySource::Provider { turn_id, message_id }
                        if self.turn_by_id(turn_id)
                            .and_then(|turn| turn.message(message_id))
                            .is_some_and(|message| message.role() == Some(forge_provider_api::AgentMessageRole::Response))),
                ExchangeEntry::Response { .. } => true,
                ExchangeEntry::Event { id } => self.content_node_position(id).is_some_and(|position| {
                    matches!(
                            &self.node_list[position],
                            ExchangeNode::QuestionPresented { .. }
                                | ExchangeNode::ExchangeInput { .. }
                        )
                }),
                ExchangeEntry::Steering { .. } => false,
            })
            .filter(|entry| matches!(entry, ExchangeEntry::Commentary { commentary }
                if self.commentary_is_eligible(commentary)))
            .map(ExchangeEntry::id);
        // A waiting, finalizing, or finished exchange runs nothing, so only a running turn
        // clock keeps the newest group open; otherwise its label would report stale running tools.
        // A stop pauses that clock as it begins collecting, yet it settles the exchange moments
        // later, so its rows change in place instead of folding the group a frame early.
        let executing = !self.is_finished()
            && (self.tool_clock().clock.started_at_ms().is_some() || self.collection.is_some());
        let mut content = ExchangeContentView {
            commentary: Vec::new(),
            part: Vec::new(),
        };
        let mut ordered = Vec::new();
        for entry in self.entry.iter() {
            let ExchangeEntry::Commentary { commentary } = entry else {
                continue;
            };
            let position = if entry.anchor() == self.id && include_initial {
                0
            } else if let Some(position) = visible.get(entry.anchor()) {
                *position
            } else {
                continue;
            };
            let (turn, message) = match &commentary.source {
                CommentarySource::Initial { .. } => (None, None),
                CommentarySource::Provider {
                    turn_id,
                    message_id,
                } => {
                    let turn = self
                        .turn_by_id(turn_id)
                        .context("commentary references a missing turn")?;
                    let message = turn
                        .message(message_id)
                        .context("commentary references a missing provider message")?;
                    let visible = message.role()
                        == Some(forge_provider_api::AgentMessageRole::Commentary)
                        && message.has_visible_text;
                    (Some(turn), visible.then_some(message))
                }
            };
            if message.is_none() && commentary.tool.is_empty() && commentary.check.is_empty() {
                continue;
            }
            let live = executing && active == Some(commentary.id.as_str());
            let mut view = CommentaryView {
                id: if matches!(commentary.source, CommentarySource::Provider { .. })
                    && message.is_none()
                {
                    format!("{}:activity", commentary.id)
                } else {
                    commentary.id.clone()
                },
                turn,
                message,
                initial_heading: false,
                checks: commentary
                    .check
                    .iter()
                    .map(std::sync::Arc::as_ref)
                    .collect(),
                tools: ThoughtGroup {
                    call: Vec::new(),
                    live,
                    current: live,
                },
                writes: ThoughtGroup {
                    call: Vec::new(),
                    live,
                    current: live,
                },
            };
            if let Some(mut calls) = visible_tools.remove(entry.id()) {
                calls.sort_unstable_by_key(|(order, _)| *order);
                for (_, call) in calls {
                    let ThoughtCall { turn, tool, .. } = call;
                    if tool.state() == ToolState::Completed && !tool.failed {
                        let title = tool.title.split('(').next().unwrap_or_default().trim();
                        if has_question && title.ends_with("question_ask") {
                            continue;
                        }
                    }
                    let group = if tool.kind == "file_change" {
                        &mut view.writes
                    } else {
                        &mut view.tools
                    };
                    group.live |= executing && tool.state() == ToolState::Running;
                    group.call.push(call);
                    view.turn.get_or_insert(turn);
                }
            }
            if view.message.is_none() && !view.has_activity() {
                continue;
            }
            let index = content.commentary.len();
            content.commentary.push(view);
            ordered.push((position, EntryPart::Commentary(index)));
        }
        for (position, node) in nodes.iter().enumerate() {
            if let ExchangeNode::TurnContent { item, .. } = node {
                match item {
                    TurnItem::Tool { .. } => continue,
                    TurnItem::Message { .. } => {
                        let message = self
                            .message_for_node(node)
                            .context("timeline references a missing provider message")?;
                        // The transcript category distinguishes private reasoning from displayed responses.
                        if !matches!(
                            message.display(),
                            crate::turn::MessageDisplay::Response
                                | crate::turn::MessageDisplay::Unclassified
                        ) || !message.has_visible_text
                        {
                            continue;
                        }
                    }
                }
            }
            ordered.push((position, EntryPart::Event(vec![*node])));
        }
        ordered.sort_by_key(|(position, _)| *position);
        // Group visible activity after filtering. Persisted ownership can end at a check input
        // whose row the reader never sees, including in exchanges saved before hidden check rows.
        let response = self.response().map(|(node, _)| node.id());
        let mut group_start: Option<usize> = None;
        let mut initial_heading_available = include_initial;
        for (_, part) in ordered {
            match &part {
                EntryPart::Commentary(index) => {
                    let view = &content.commentary[*index];
                    if view.message.is_some() {
                        initial_heading_available = false;
                    } else if let Some(previous) = group_start
                        && content.commentary[previous].continues_into(view)
                    {
                        content.merge_activity(previous, *index);
                        continue;
                    } else {
                        content.commentary[*index].initial_heading =
                            std::mem::take(&mut initial_heading_available);
                    }
                    group_start = Some(*index);
                }
                EntryPart::Event(nodes) => {
                    for node in nodes {
                        match node {
                            ExchangeNode::QuestionPresented { .. }
                            | ExchangeNode::ExchangeInput { .. } => {
                                group_start = None;
                            }
                            ExchangeNode::TurnContent {
                                item: TurnItem::Message { .. },
                                ..
                            } => {
                                initial_heading_available = false;
                                if response == Some(node.id()) {
                                    group_start = None;
                                }
                            }
                            _ => {}
                        }
                    }
                }
            }
            content.part.push(part);
        }
        Ok(content)
    }
}

/// Recognize the transcript's response candidate before applying result dependencies.
pub(super) fn is_visible_response(message: &Message) -> bool {
    message.role() == Some(forge_provider_api::AgentMessageRole::Response)
        && message.state() != MessageState::Interrupted
        && message.has_visible_text
}
