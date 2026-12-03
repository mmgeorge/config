use super::{CommentarySource, Exchange, ExchangeEntry, ExchangeNode};
use crate::turn::{
    Message, MessageState, ToolCall, ToolState, Turn, TurnItem, TurnOutcome, TurnState,
};
use anyhow::{Context, Result};
use std::collections::HashMap;

pub(crate) struct ThoughtCall<'source> {
    pub id: &'source str,
    pub turn: &'source Turn,
    pub tool: &'source ToolCall,
}

#[derive(Default)]
pub(crate) struct ThoughtGroup<'source> {
    pub call: Vec<ThoughtCall<'source>>,
    pub live: bool,
}

pub(crate) struct CommentaryView<'source> {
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

pub(crate) enum EntryPart<'source> {
    Commentary(usize),
    Event(Vec<&'source ExchangeNode>),
}

pub(crate) struct ExchangeContentView<'source> {
    pub commentary: Vec<CommentaryView<'source>>,
    pub part: Vec<EntryPart<'source>>,
}

impl<'source> ExchangeContentView<'source> {
    /// Take checks through the first response turn for the exchange's results row.
    ///
    /// A commentary left with no text and no tool activity no longer has anything to draw, so
    /// its part leaves the view rather than drawing an empty placeholder.
    pub fn take_checks(&mut self, result_turns: &[Turn]) -> Vec<&'source crate::checks::CheckRun> {
        let mut checks = Vec::new();
        for commentary in &mut self.commentary {
            if commentary
                .turn
                .is_none_or(|owner| result_turns.iter().any(|turn| turn.id() == owner.id()))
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

    fn merge_activity(&mut self, owner: usize, source: usize) {
        let source = &mut self.commentary[source];
        let tools = std::mem::take(&mut source.tools);
        let writes = std::mem::take(&mut source.writes);
        let checks = std::mem::take(&mut source.checks);
        let owner = &mut self.commentary[owner];
        owner.tools.live |= tools.live;
        owner.tools.call.extend(tools.call);
        owner.writes.live |= writes.live;
        owner.writes.call.extend(writes.call);
        owner.checks.extend(checks);
    }
}

impl Exchange {
    /// Select the latest visible answer by transcript order. Empty yields and interrupted drafts
    /// leave the previous answer in place.
    pub(crate) fn response(&self) -> Option<(&ExchangeNode, &Message)> {
        self.response_from(self.node_list.iter())
    }

    /// Select the response among the nodes owned by a conversation or question branch.
    pub(crate) fn response_from<'source>(
        &'source self,
        nodes: impl DoubleEndedIterator<Item = &'source ExchangeNode>,
    ) -> Option<(&'source ExchangeNode, &'source Message)> {
        nodes
            .rev()
            .find_map(|node| {
                let ExchangeNode::TurnContent {
                    turn_id,
                    item: TurnItem::Message { id },
                    ..
                } = node
                else {
                    return None;
                };
                let message = self
                    .turn
                    .iter()
                    .find(|turn| turn.id() == turn_id)?
                    .messages()
                    .iter()
                    .find(|message| message.id() == id)?;
                (message.role() == Some(forge_provider_api::AgentMessageRole::Response)
                    && message.state() != MessageState::Interrupted
                    && !message.text().trim().is_empty())
                .then_some((node, message))
            })
            .filter(|(node, message)| !self.awaits_check_result(node, message))
    }

    /// A delayed acknowledgement can place a result before a message that already streamed.
    pub(crate) fn awaits_check_result(&self, node: &ExchangeNode, message: &Message) -> bool {
        message.pending_check_results.iter().any(|run| {
            !self
                .node_list
                .iter()
                .take_while(|prior| prior.id() != node.id())
                .any(|prior| prior.reports_complete_check(run))
        })
    }

    /// Identify the check continuation boundary for activity placement and native follow-ups.
    pub(crate) fn response_continues_with_checks(&self, node: &ExchangeNode) -> bool {
        self.node_list
            .iter()
            .skip_while(|candidate| candidate.id() != node.id())
            .skip(1)
            .find_map(|candidate| match candidate {
                ExchangeNode::ExchangeInput { prompt } => Some(matches!(
                    &prompt.intent,
                    super::InputIntent::User {
                        content: crate::input::UserInputContent::CheckResult { .. }
                    }
                )),
                _ => None,
            })
            .unwrap_or(false)
    }

    /// Resolves visible references from persisted commentary ownership.
    /// Missing message, turn, or activity references fail instead of dropping content.
    pub(crate) fn content<'source>(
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
            .map(|(position, node)| (node.id(), (position, *node)))
            .collect();
        let active = self
            .entry
            .iter()
            .rev()
            .find(|entry| match entry {
                ExchangeEntry::Commentary { commentary } => self.commentary_is_eligible(commentary)
                    || matches!(&commentary.source, CommentarySource::Provider { turn_id, message_id }
                        if self.turn.iter().find(|turn| turn.id() == turn_id)
                            .and_then(|turn| turn.messages().iter().find(|message| message.id() == message_id))
                            .is_some_and(|message| message.role() == Some(forge_provider_api::AgentMessageRole::Response))),
                ExchangeEntry::Response { .. } => true,
                ExchangeEntry::Event { id } => self.node_list.iter().any(|node| {
                    node.id() == id
                        && matches!(
                            node,
                            ExchangeNode::QuestionPresented { .. }
                                | ExchangeNode::ExchangeInput { .. }
                        )
                }),
                ExchangeEntry::Steering { .. } => false,
            })
            .filter(|entry| matches!(entry, ExchangeEntry::Commentary { commentary }
                if self.commentary_is_eligible(commentary)))
            .map(ExchangeEntry::id);
        // A parked, finalizing, or finished exchange runs nothing, so only a running execution
        // clock keeps the newest group open; otherwise its label would report stale running tools.
        // A stop pauses that clock as it begins collecting, yet it settles the exchange moments
        // later, so its rows change in place instead of folding the group a frame early.
        let executing = !self.is_finished()
            && (self.execution_started_at_ms().is_some() || self.collection.is_some());
        let mut content = ExchangeContentView {
            commentary: Vec::new(),
            part: Vec::new(),
        };
        let mut ordered = Vec::new();
        for entry in &self.entry {
            let ExchangeEntry::Commentary { commentary } = entry else {
                continue;
            };
            let position = if entry.anchor() == self.id && include_initial {
                0
            } else if let Some((position, _)) = visible.get(entry.anchor()) {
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
                        .turn
                        .iter()
                        .find(|turn| turn.id() == turn_id)
                        .context("commentary references a missing turn")?;
                    let message = turn
                        .messages()
                        .iter()
                        .find(|message| message.id() == message_id)
                        .context("commentary references a missing provider message")?;
                    let visible = message.role()
                        == Some(forge_provider_api::AgentMessageRole::Commentary)
                        && !message.text().trim().is_empty();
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
                checks: commentary.check.iter().collect(),
                tools: ThoughtGroup {
                    call: Vec::new(),
                    live,
                },
                writes: ThoughtGroup {
                    call: Vec::new(),
                    live,
                },
            };
            for tools in &commentary.tool {
                let turn = self
                    .turn
                    .iter()
                    .find(|turn| turn.id() == tools.turn_id)
                    .context("commentary references a missing turn")?;
                for tool in tools.store.iter() {
                    let node = nodes.iter().find(|node| matches!(node, ExchangeNode::TurnContent {
                        turn_id, item: TurnItem::Tool { id }, .. } if turn_id == &tools.turn_id && id == &tool.id));
                    let Some(node) = node else { continue };
                    let hidden_question = tool
                        .title
                        .split('(')
                        .next()
                        .unwrap_or("")
                        .trim()
                        .ends_with("question_ask")
                        && self
                            .node_list
                            .iter()
                            .any(|node| matches!(node, ExchangeNode::QuestionPresented { .. }));
                    let hidden_agent = tool
                        .title
                        .split('(')
                        .next()
                        .unwrap_or("")
                        .trim()
                        .ends_with("agent_spawn")
                        && self.node_list.iter().any(|node| {
                            matches!(node, ExchangeNode::AgentReference { agent }
                            if agent.parent_turn_id.as_deref() == Some(turn.id()))
                        });
                    if tool.state() == ToolState::Completed
                        && !tool.failed
                        && (hidden_question || hidden_agent)
                    {
                        continue;
                    }
                    let group = if tool.kind == "file_change" {
                        &mut view.writes
                    } else {
                        &mut view.tools
                    };
                    group.live |= executing && tool.state() == ToolState::Running;
                    group.call.push(ThoughtCall {
                        id: node.id(),
                        turn,
                        tool,
                    });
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
            if let ExchangeNode::TurnContent { turn_id, item, .. } = node {
                match item {
                    TurnItem::Tool { .. } => continue,
                    TurnItem::Message { id } => {
                        let message = self
                            .turn
                            .iter()
                            .find(|turn| turn.id() == turn_id)
                            .and_then(|turn| {
                                turn.messages().iter().find(|message| message.id() == id)
                            })
                            .context("timeline references a missing provider message")?;
                        // Reasoning has no agent role, so delivery, not role, separates
                        // outer response content from private or commentary text.
                        if !matches!(
                            message.delivery(),
                            crate::turn::MessageDelivery::Final
                                | crate::turn::MessageDelivery::Unknown
                        ) || message.text().trim().is_empty()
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
        // whose row the reader never sees, including in exchanges saved before this projection.
        let response = self.response().map(|(node, _)| node.id());
        let mut owner: Option<usize> = None;
        let mut initial_heading_available = include_initial;
        for (_, part) in ordered {
            match &part {
                EntryPart::Commentary(index) => {
                    let view = &content.commentary[*index];
                    if view.message.is_some() {
                        initial_heading_available = false;
                    } else if let Some(previous) = owner
                        && content.commentary[previous].continues_into(view)
                    {
                        content.merge_activity(previous, *index);
                        continue;
                    } else {
                        content.commentary[*index].initial_heading =
                            std::mem::take(&mut initial_heading_available);
                    }
                    owner = Some(*index);
                }
                EntryPart::Event(nodes) => {
                    for node in nodes {
                        match node {
                            ExchangeNode::QuestionPresented { .. }
                            | ExchangeNode::ExchangeInput { .. } => {
                                owner = None;
                            }
                            ExchangeNode::TurnContent {
                                item: TurnItem::Message { .. },
                                ..
                            } => {
                                initial_heading_available = false;
                                if response == Some(node.id()) {
                                    owner = None;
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
