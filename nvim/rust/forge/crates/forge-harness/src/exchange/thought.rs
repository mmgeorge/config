use super::{CommentarySource, ConversationSection, Exchange, ExchangeEntry, ExchangeNode};
use crate::turn::{
    Message, MessageState, ToolCall, ToolState, Turn, TurnItem, TurnOutcome, TurnState,
};
use anyhow::{Context, Result};
use std::collections::{BTreeMap, HashMap, HashSet};

pub(crate) struct ThoughtCall<'source> {
    pub id: &'source str,
    pub turn: &'source Turn,
    pub tool: &'source ToolCall,
}

#[derive(Default)]
pub(crate) struct ThoughtGroup<'source> {
    pub call: Vec<ThoughtCall<'source>>,
    pub live: bool,
    /// The current commentary stays live even when all of its tools have completed.
    pub current: bool,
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
    pub fn take_checks<'turn>(
        &mut self,
        result_turns: impl Iterator<Item = &'turn Turn>,
    ) -> Vec<&'source crate::checks::CheckRun> {
        let result_turn_ids: HashSet<_> = result_turns.map(Turn::id).collect();
        let mut checks = Vec::new();
        for commentary in &mut self.commentary {
            if commentary
                .turn
                .is_none_or(|owner| result_turn_ids.contains(owner.id()))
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
        owner.tools.current |= tools.current;
        owner.tools.call.extend(tools.call);
        owner.writes.live |= writes.live;
        owner.writes.current |= writes.current;
        owner.writes.call.extend(writes.call);
        owner.checks.extend(checks);
    }
}

impl Exchange {
    /// Select the latest visible answer by transcript order. Empty yields and interrupted drafts
    /// leave the previous answer in place.
    pub(crate) fn response(&self) -> Option<(&ExchangeNode, &Message)> {
        let node = self.last_response_node()?;
        let message = self.message_for_node(node)?;
        (!self.awaits_check_result(node, message)).then_some((node, message))
    }

    /// A delayed acknowledgement can place a result before a message that already streamed.
    pub(crate) fn awaits_check_result(&self, node: &ExchangeNode, message: &Message) -> bool {
        message
            .pending_check_results
            .iter()
            .any(|run| !self.check_result_precedes(run, node))
    }

    /// Identify the check continuation boundary for activity placement and native follow-ups.
    pub(crate) fn response_continues_with_checks(&self, node: &ExchangeNode) -> bool {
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
}

impl<'source> ConversationSection<'source> {
    /// Select the latest response in this section when it has all of its result dependencies.
    pub(crate) fn response(&self) -> Option<(&'source ExchangeNode, &'source Message)> {
        if !self.is_split() {
            return self.exchange.response();
        }
        self.response_where(|_| true)
    }

    /// Choose among indexed response candidates that belong to the requested question branch.
    pub(crate) fn response_where(
        &self,
        includes: impl FnMut(&ExchangeNode) -> bool,
    ) -> Option<(&'source ExchangeNode, &'source Message)> {
        let node = self
            .exchange
            .section_response_node(self.range(), includes)?;
        let message = self.exchange.message_for_node(node)?;
        (!self.awaits_check_result(node, message)).then_some((node, message))
    }

    pub(crate) fn awaits_check_result(&self, node: &ExchangeNode, message: &Message) -> bool {
        if !self.is_split() {
            return self.exchange.awaits_check_result(node, message);
        }
        message.pending_check_results.iter().any(|run| {
            !self
                .exchange
                .check_result_in_section(run, self.range(), node)
        })
    }

    pub(crate) fn response_continues_with_checks(&self, node: &ExchangeNode) -> bool {
        if !self.is_split() {
            return self.exchange.response_continues_with_checks(node);
        }
        let Some(position) = self.exchange.content_node_position(node.id()) else {
            return false;
        };
        self.exchange.input_after(position).is_some_and(|prompt| {
            self.contains_node(&prompt.id)
                && matches!(
                    &prompt.intent,
                    super::InputIntent::User {
                        content: crate::input::UserInputContent::CheckResult { .. }
                    }
                )
        })
    }

    /// Borrow commentary and tools at their retained section-local positions.
    pub(crate) fn content(
        &self,
        nodes: &[&'source ExchangeNode],
        include_initial: bool,
    ) -> Result<ExchangeContentView<'source>> {
        let exchange = self.exchange;
        let nodes = nodes
            .iter()
            .copied()
            .filter(|node| exchange.displays_node(node))
            .collect::<Vec<_>>();
        let nodes = nodes.as_slice();
        let visible: HashMap<_, _> = nodes
            .iter()
            .enumerate()
            .map(|(position, node)| (node.id(), position))
            .collect();
        let mut visible_tools = HashMap::<&str, Vec<((usize, usize), ThoughtCall<'source>)>>::new();
        let mut inherited = BTreeMap::new();
        let mut has_question = false;
        let mut delegating_turns = HashSet::new();
        for node in self.nodes() {
            match node {
                ExchangeNode::QuestionPresented { .. } => has_question = true,
                ExchangeNode::AgentReference { agent } => {
                    delegating_turns.extend(agent.parent_turn_id.as_deref());
                }
                ExchangeNode::TurnContent {
                    turn_id,
                    item: TurnItem::Tool { id },
                    ..
                } => {
                    let Some((key, entry, order, tool)) = exchange.tool_content(turn_id, id) else {
                        continue;
                    };
                    if self.is_split()
                        && !self.contains_node(entry.anchor())
                        && !(self.is_first() && entry.anchor() == exchange.id)
                    {
                        inherited.insert(key, entry);
                    }
                    if visible.contains_key(node.id()) {
                        let turn = exchange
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
        let range = self.range();
        let entries = if self.is_split() {
            let mut entries = Vec::new();
            if self.is_first() {
                entries.extend(exchange.entry.initial_entries().filter_map(|(_, entry)| {
                    (entry.anchor() == exchange.id).then_some((entry, false))
                }));
            }
            entries.extend(inherited.into_values().map(|entry| (entry, true)));
            if let Some((first, last)) = exchange
                .node_list
                .handle_at(range.start)
                .zip(
                    range
                        .end
                        .checked_sub(1)
                        .and_then(|last| exchange.node_list.handle_at(last)),
                )
                .filter(|_| !range.is_empty())
            {
                entries.extend(
                    exchange
                        .entry
                        .in_source_range(
                            exchange.node_list.position(first).order,
                            exchange.node_list.position(last).order,
                        )
                        .map(|(_, entry)| (entry, false)),
                );
            }
            entries
        } else {
            exchange
                .entry
                .iter()
                .map(|entry| (entry, false))
                .collect::<Vec<_>>()
        };
        let active = entries.iter().copied()
            .rev()
            .find(|(entry, inherited)| match entry {
                ExchangeEntry::Commentary { commentary } => *inherited || exchange.commentary_is_eligible(commentary)
                    || matches!(&commentary.source, CommentarySource::Provider { turn_id, message_id }
                        if exchange.turn_by_id(turn_id)
                            .and_then(|turn| turn.message(message_id))
                            .is_some_and(|message| message.role() == Some(forge_provider_api::AgentMessageRole::Response))),
                ExchangeEntry::Response { .. } => true,
                ExchangeEntry::Event { id } => exchange.content_node_position(id).is_some_and(|position| {
                    matches!(
                            &exchange.node_list[position],
                            ExchangeNode::QuestionPresented { .. }
                                | ExchangeNode::ExchangeInput { .. }
                        )
                }),
                ExchangeEntry::Steering { .. } => false,
            })
            .filter(|(entry, inherited)| matches!(entry, ExchangeEntry::Commentary { commentary }
                if *inherited || exchange.commentary_is_eligible(commentary)))
            .map(|(entry, _)| entry.id());
        // A parked, finalizing, or finished exchange runs nothing, so only a running execution
        // clock keeps the newest group open; otherwise its label would report stale running tools.
        // A stop pauses that clock as it begins collecting, yet it settles the exchange moments
        // later, so its rows change in place instead of folding the group a frame early.
        let executing = !self.is_finished()
            && (self.tool_clock().clock.started_at_ms().is_some() || self.collection().is_some());
        let mut content = ExchangeContentView {
            commentary: Vec::new(),
            part: Vec::new(),
        };
        let mut ordered = Vec::new();
        for (entry, inherited) in entries {
            let ExchangeEntry::Commentary { commentary } = entry else {
                continue;
            };
            let position = if (inherited || entry.anchor() == exchange.id) && include_initial {
                0
            } else if let Some(position) = visible.get(entry.anchor()) {
                *position
            } else {
                continue;
            };
            let (turn, message) = match (&commentary.source, inherited) {
                (_, true) | (CommentarySource::Initial { .. }, false) => (None, None),
                (
                    CommentarySource::Provider {
                        turn_id,
                        message_id,
                    },
                    false,
                ) => {
                    let turn = exchange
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
                id: if inherited {
                    format!("{}:{}", self.id(), commentary.id)
                } else if matches!(commentary.source, CommentarySource::Provider { .. })
                    && message.is_none()
                {
                    format!("{}:activity", commentary.id)
                } else {
                    commentary.id.clone()
                },
                turn,
                message,
                initial_heading: false,
                checks: if inherited {
                    Vec::new()
                } else {
                    commentary
                        .check
                        .iter()
                        .map(std::sync::Arc::as_ref)
                        .collect()
                },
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
                        if (has_question && title.ends_with("question_ask"))
                            || (delegating_turns.contains(turn.id())
                                && title.ends_with("agent_spawn"))
                        {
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
                        let message = exchange
                            .message_for_node(node)
                            .context("timeline references a missing provider message")?;
                        // Reasoning has no agent role, so delivery, not role, separates
                        // outer response content from private or commentary text.
                        if !matches!(
                            message.delivery(),
                            crate::turn::MessageDelivery::Final
                                | crate::turn::MessageDelivery::Unknown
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

/// Recognize the transcript's response candidate before applying result dependencies.
pub(super) fn is_visible_response(message: &Message) -> bool {
    message.role() == Some(forge_provider_api::AgentMessageRole::Response)
        && message.state() != MessageState::Interrupted
        && message.has_visible_text
}
