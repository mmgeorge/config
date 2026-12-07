use std::{
    borrow::Cow,
    collections::{HashMap, HashSet},
    ops::Bound::{Excluded, Included, Unbounded},
};

use super::{
    Commentary, CommentarySource, CommentaryTools, Exchange, ExchangeClock, ExchangeEntry,
    ExchangeInput, ExchangeNode, ExchangeOpening, ExchangeOutcome, ExchangeQuestion,
    HistoryDisposition, InputIntent, ToolClock, source_sequence::SourcePosition,
};
use crate::turn::TurnItem;

/// Borrows one section's source range so callers can select it before materializing history.
#[derive(Clone, Copy)]
pub(crate) struct ConversationSection<'source> {
    pub(crate) exchange: &'source Exchange,
    pub(super) split: bool,
    end: usize,
    start: usize,
    opening: Option<(&'source ExchangeInput, i64)>,
    next_at_ms: Option<i64>,
}

impl Exchange {
    /// Identify execution records that project more than one conversation exchange.
    pub(crate) fn has_follow_up(&self) -> bool {
        !self.content_index.follow_ups.is_empty()
    }

    /// Select sections of a split conversation without copying their execution history.
    pub(crate) fn conversation_sections(
        &self,
    ) -> Option<impl DoubleEndedIterator<Item = ConversationSection<'_>> + '_> {
        let boundaries = &self.content_index.follow_ups;
        self.has_follow_up().then(|| {
            std::iter::once(None)
                .chain(boundaries.iter().map(Some))
                .map(move |opening| {
                    let next = match opening {
                        Some(opening) => boundaries.range((Excluded(opening), Unbounded)).next(),
                        None => boundaries.first(),
                    };
                    self.section_between(opening, next)
                })
        })
    }

    /// Get the section containing a retained content node between follow-up boundaries.
    pub(crate) fn conversation_section_for_node(
        &self,
        id: &str,
    ) -> Option<ConversationSection<'_>> {
        let handle = self.content_node_handle(id)?;
        if !self.has_follow_up() {
            return Some(ConversationSection::whole(self));
        }
        let position = self.node_list.position(handle);
        let boundaries = &self.content_index.follow_ups;
        let next = boundaries.range((Included(&position), Unbounded)).next();
        if next == Some(&position) {
            return None;
        }
        let opening = boundaries
            .range((Unbounded, Excluded(&position)))
            .next_back();
        Some(self.section_between(opening, next))
    }

    /// Get the stored execution record that owns this conversation section's tool output.
    pub(crate) fn execution_exchange_id(&self) -> &str {
        self.id
            .split_once(":follow-up:")
            .map_or(&self.id, |(owner, _)| owner)
    }

    fn section_between(
        &self,
        opening: Option<&SourcePosition>,
        next: Option<&SourcePosition>,
    ) -> ConversationSection<'_> {
        let rank = |position: &SourcePosition| self.node_list.rank(position.handle);
        let opening = opening.map(rank);
        let next = next.map(rank);
        ConversationSection {
            exchange: self,
            split: true,
            start: opening.map_or(0, |position| position + 1),
            end: next.unwrap_or(self.node_list.len()),
            opening: opening.and_then(|position| self.node_list[position].follow_up()),
            next_at_ms: next
                .and_then(|position| self.node_list[position].follow_up())
                .map(|(_, at)| at),
        }
    }
}

impl<'source> ConversationSection<'source> {
    /// Borrow all rows when transcript presentation has no follow-up boundary.
    pub(crate) fn whole(exchange: &'source Exchange) -> Self {
        Self {
            exchange,
            split: false,
            start: 0,
            end: exchange.node_list.len(),
            opening: None,
            next_at_ms: None,
        }
    }

    /// Visit this section's ordered source and projected nodes.
    pub(crate) fn nodes(&self) -> impl DoubleEndedIterator<Item = &'source ExchangeNode> {
        self.exchange.node_list.range(self.start..self.end)
    }

    pub(crate) fn is_split(&self) -> bool {
        self.split
    }

    pub(crate) fn is_first(&self) -> bool {
        self.opening.is_none()
    }

    pub(crate) fn is_last(&self) -> bool {
        self.next_at_ms.is_none()
    }

    pub(crate) fn state(&self) -> super::ExchangeState {
        if self.is_last() {
            self.exchange.state()
        } else {
            super::ExchangeState::Complete
        }
    }

    pub(crate) fn is_finished(&self) -> bool {
        !self.is_last() || self.exchange.is_finished()
    }

    pub(crate) fn input_id(&self) -> Option<&'source str> {
        self.opening
            .map(|(prompt, _)| prompt.id.as_str())
            .or(self.exchange.input_message_id.as_deref())
    }

    /// Borrow the opening prompt text stored for inspection.
    pub(crate) fn prompt(&self) -> &'source str {
        self.opening
            .map_or(self.exchange.prompt.as_str(), |(prompt, _)| {
                prompt.text.as_str()
            })
    }

    /// Get the canonical opening for the first section or the borrowed user follow-up.
    pub(crate) fn user_opening(&self) -> Option<&'source crate::input::UserInputContent> {
        if let Some((prompt, _)) = self.opening {
            let InputIntent::User { content } = &prompt.intent else {
                unreachable!("only a confirmed user input opens a follow-up");
            };
            Some(content)
        } else if let ExchangeOpening::User { content } = &self.exchange.opening {
            Some(content)
        } else {
            None
        }
    }

    pub(crate) fn created_at_ms(&self) -> i64 {
        self.opening
            .map_or(self.exchange.created_at_ms, |(_, at)| at)
    }

    pub(crate) fn collection(&self) -> Option<super::ExchangeCollection> {
        self.is_last().then_some(self.exchange.collection).flatten()
    }

    pub(crate) fn finalization_error(&self) -> Option<&'source str> {
        self.is_last()
            .then_some(self.exchange.finalization_error.as_deref())
            .flatten()
    }

    pub(crate) fn activity(&self) -> super::ExchangeActivity {
        use super::{ExchangeActivity, ExchangeState};
        if !self.split {
            return self.exchange.activity();
        }
        if self.state() != ExchangeState::Running {
            return ExchangeActivity::Settled;
        }
        if self.tool_clock().clock.started_at_ms().is_none() {
            if self.turns().last().is_some_and(|turn| {
                matches!(
                    turn.state(),
                    crate::turn::TurnState::Finished {
                        outcome: crate::turn::TurnOutcome::Interrupted,
                    }
                )
            }) {
                return ExchangeActivity::Paused;
            }
            if self.exchange.awaiting_input() || self.exchange.elicitation().is_some() {
                return ExchangeActivity::AwaitingInput;
            }
        }
        self.compaction_started_at_ms()
            .map_or(ExchangeActivity::Active, |started_at_ms| {
                ExchangeActivity::Compacting { started_at_ms }
            })
    }

    pub(crate) fn compactions(
        &self,
    ) -> impl DoubleEndedIterator<Item = &'source crate::provider::Compaction> {
        self.nodes().filter_map(|node| match node {
            ExchangeNode::Compaction { compaction, .. } => Some(compaction.as_ref()),
            _ => None,
        })
    }

    pub(crate) fn compaction_started_at_ms(&self) -> Option<i64> {
        if !self.split {
            return self.exchange.compaction_started_at_ms();
        }
        self.compactions().rev().find_map(|compaction| {
            (compaction.state == crate::provider::CompactionState::Running)
                .then(|| compaction.started_at_ms.unwrap_or(self.created_at_ms()))
        })
    }

    /// Resolve turns owned by this section in their original turn order.
    pub(crate) fn turns(&self) -> Vec<&'source crate::turn::Turn> {
        if !self.split {
            return self.exchange.turn.iter().collect();
        }
        let mut positions = std::collections::BTreeSet::new();
        for node in self.nodes() {
            if let ExchangeNode::TurnContent { turn_id, .. } = node
                && let Some(position) = self.exchange.content_index.turn.get(turn_id)
            {
                positions.insert(*position);
            }
        }
        positions
            .into_iter()
            .map(|position| &self.exchange.turn[position])
            .collect()
    }

    /// Resolve tools by admitted node without walking tools from other sections.
    pub(crate) fn tools(
        &self,
    ) -> impl Iterator<Item = (&'source crate::turn::Turn, &'source crate::turn::ToolCall)> {
        let exchange = self.exchange;
        self.nodes().filter_map(move |node| {
            let ExchangeNode::TurnContent {
                turn_id,
                item: TurnItem::Tool { id },
                ..
            } = node
            else {
                return None;
            };
            exchange
                .tool_content(turn_id, id)
                .map(|(_, _, _, tool)| (exchange.turn_by_id(turn_id).expect("indexed turn"), tool))
        })
    }

    /// Visit section tools in turn and commentary order as shown by history inspection.
    pub(crate) fn visit_tools_in_history_order(
        &self,
        mut visit: impl FnMut(
            &'source crate::turn::Turn,
            &'source crate::turn::ToolCall,
        ) -> anyhow::Result<()>,
    ) -> anyhow::Result<()> {
        let exchange = self.exchange;
        if !self.split {
            for turn in &exchange.turn {
                for tool in exchange.tools_for_turn(turn.id()) {
                    visit(turn, tool)?;
                }
            }
            return Ok(());
        }
        let mut tools = self
            .nodes()
            .filter_map(|node| {
                let ExchangeNode::TurnContent {
                    turn_id,
                    item: TurnItem::Tool { id },
                    ..
                } = node
                else {
                    return None;
                };
                let (entry_position, entry, item_position, tool) =
                    exchange.tool_content(turn_id, id)?;
                let turn = *exchange.content_index.turn.get(turn_id)?;
                // Materialized sections place inherited commentary before local anchors.
                let anchored_here = self.contains_node(entry.anchor());
                Some(((turn, anchored_here, entry_position, item_position), tool))
            })
            .collect::<Vec<_>>();
        tools.sort_unstable_by_key(|(position, _)| *position);
        for ((turn, _, _, _), tool) in tools {
            visit(&exchange.turn[turn], tool)?;
        }
        Ok(())
    }

    pub(super) fn range(&self) -> std::ops::Range<usize> {
        self.start..self.end
    }

    pub(super) fn contains_node(&self, id: &str) -> bool {
        self.exchange
            .content_node_position(id)
            .is_some_and(|position| self.range().contains(&position))
    }

    /// Resolve only committed host effects admitted in this section.
    pub(crate) fn host_file_changes(
        &self,
    ) -> impl Iterator<Item = &'source crate::tools::lsp::HostFileChange> + '_ {
        self.exchange.host_file_changes.iter().filter(|change| {
            if !self.split {
                return true;
            }
            let Some(item) = &change.native_item_id else {
                return self.is_first();
            };
            self.exchange
                .turn_by_invocation
                .get(&change.scope)
                .is_some_and(|&position| {
                    self.contains_tool(self.exchange.turn[position].id(), item.as_str())
                })
        })
    }

    /// Resolve only the timeouts whose native tool belongs to this section.
    pub(crate) fn tool_timeouts(
        &self,
    ) -> impl Iterator<Item = &'source crate::provider::tool_timeout::ToolTimeoutRecord> + '_ {
        self.exchange.tool_timeout.iter().filter(|record| {
            !self.split
                || self.tools().any(|(turn, tool)| {
                    tool.id == record.item_id.as_str()
                        && turn.provider().turn_id == record.turn_id
                        && turn.provider().thread_id == record.thread_id
                })
        })
    }

    pub(crate) fn starts_with_input(&self, input_id: &str) -> bool {
        self.opening
            .is_some_and(|(prompt, _)| prompt.id == input_id)
    }

    pub(crate) fn id(&self) -> Cow<'source, str> {
        self.opening.map_or_else(
            || Cow::Borrowed(self.exchange.id.as_str()),
            |(prompt, _)| Cow::Owned(format!("{}:follow-up:{}", self.exchange.id, prompt.id)),
        )
    }

    pub(crate) fn tool_clock(&self) -> ToolClock {
        let mut clock = self.opening.map_or(self.exchange.clock, |(_, at)| {
            let mut clock = ExchangeClock::Paused { elapsed_ms: 0 };
            clock.resume(at);
            if self.exchange.execution_started_at_ms().is_none() {
                clock.pause(self.exchange.completed_at_ms().unwrap_or(at));
            }
            clock
        });
        if let Some(at) = self.next_at_ms {
            clock.pause(at);
        }
        ToolClock {
            clock,
            running: self.next_at_ms.is_none()
                && self.exchange.state() == super::ExchangeState::Running,
            completed_at_ms: self.next_at_ms.or_else(|| self.exchange.completed_at_ms()),
        }
    }

    /// Test source admission rather than commentary ownership, which can cross a prompt boundary.
    pub(crate) fn contains_tool(&self, turn_id: &str, item_id: &str) -> bool {
        self.exchange
            .content_node_position(&format!("{turn_id}:content:{item_id}"))
            .is_some_and(|position| (self.start..self.end).contains(&position))
    }

    /// Materialize the selected read-only section, retaining the original turn and tool addresses.
    pub(crate) fn snapshot(&self) -> Exchange {
        let source = self.exchange;
        let id = self.id().into_owned();
        let (opening, prompt, input_message_id, created_at_ms) =
            if let Some((prompt, at)) = self.opening {
                let InputIntent::User { content } = &prompt.intent else {
                    unreachable!("only a confirmed user input opens a follow-up");
                };
                (
                    ExchangeOpening::User {
                        content: content.clone(),
                    },
                    prompt.text.clone(),
                    Some(prompt.id.clone()),
                    at,
                )
            } else {
                (
                    source.opening.clone(),
                    source.prompt.clone(),
                    source.input_message_id.clone(),
                    source.created_at_ms,
                )
            };
        let mut phase = source.phase.clone();
        let settled_before_follow_up = self.next_at_ms.is_some();
        if let Some(at) = self.next_at_ms {
            phase.complete(ExchangeOutcome::Complete, at);
            if source.disposition() != HistoryDisposition::Current {
                phase
                    .set_disposition(source.disposition())
                    .expect("section is finished");
            }
        }

        let mut node_positions = HashMap::with_capacity(self.end - self.start);
        let mut items: HashMap<&str, (HashSet<&str>, HashSet<&str>)> = HashMap::new();
        for (position, node) in source.node_list.range(self.start..self.end).enumerate() {
            node_positions.insert(
                node.id(),
                super::source_sequence::SourceOrder::initial(position),
            );
            if let ExchangeNode::TurnContent { turn_id, item, .. } = node {
                let (messages, tools) = items.entry(turn_id).or_default();
                match item {
                    TurnItem::Message { id } => {
                        messages.insert(id);
                    }
                    TurnItem::Tool { id } => {
                        tools.insert(id);
                    }
                }
            }
        }
        let turn = source
            .turn
            .iter()
            .filter_map(|turn| {
                let (messages, tools) = items.get(turn.id())?;
                Some(turn.history_section(messages, tools))
            })
            .collect();
        let mut entry = super::content::EntryList::default();
        for source_entry in source.entry.iter() {
            let position = node_positions.get(source_entry.anchor()).cloned();
            let anchor_here = position.is_some()
                || (self.opening.is_none() && source_entry.anchor() == source.id);
            if let ExchangeEntry::Commentary { commentary } = source_entry {
                let tool: Vec<_> = commentary
                    .tool
                    .iter()
                    .filter_map(|group| {
                        let (_, tools) = items.get(group.turn_id.as_str())?;
                        let store = group.store.history_section(tools);
                        store.iter().next()?;
                        Some(CommentaryTools {
                            turn_id: group.turn_id.clone(),
                            store,
                        })
                    })
                    .collect();
                if anchor_here {
                    entry.insert(
                        position,
                        ExchangeEntry::Commentary {
                            commentary: Commentary {
                                id: commentary.id.clone(),
                                source: commentary.source.clone(),
                                tool,
                                tool_group_by_turn: HashMap::new(),
                                check: commentary.check.clone(),
                            },
                        },
                    );
                } else if !tool.is_empty() {
                    // A late tool update follows its request across a split.
                    entry.insert(
                        None,
                        ExchangeEntry::Commentary {
                            commentary: Commentary {
                                id: format!("{id}:{}", commentary.id),
                                source: CommentarySource::Initial { anchor: id.clone() },
                                tool,
                                tool_group_by_turn: HashMap::new(),
                                check: Vec::new(),
                            },
                        },
                    );
                }
            } else if anchor_here {
                let owned = match source_entry {
                    ExchangeEntry::Steering { id } => ExchangeEntry::Steering { id: id.clone() },
                    ExchangeEntry::Response { id } => ExchangeEntry::Response { id: id.clone() },
                    ExchangeEntry::Event { id } => ExchangeEntry::Event { id: id.clone() },
                    ExchangeEntry::Commentary { .. } => unreachable!("commentary handled above"),
                };
                entry.insert(position, owned);
            }
        }
        let source_tools = items
            .iter()
            .flat_map(|(turn, (_, tools))| {
                source
                    .turn_by_id(turn)
                    .into_iter()
                    .flat_map(|turn| tools.iter().map(move |item| (turn, *item)))
            })
            .collect::<Vec<_>>();
        let archived_output = if source.archived_output.is_empty() {
            HashMap::new()
        } else {
            source_tools
                .iter()
                .filter_map(|(turn, tool)| {
                    let key = format!("{}:{tool}", turn.id());
                    source
                        .archived_output
                        .get(&key)
                        .map(|output| (key, output.clone()))
                })
                .collect()
        };
        let host_file_changes = source
            .host_file_changes
            .iter()
            .filter(|change| {
                let Some(item) = &change.native_item_id else {
                    return self.opening.is_none();
                };
                source_tools.iter().any(|(turn, tool)| {
                    *tool == item.as_str() && turn.provider().scope == change.scope
                })
            })
            .cloned()
            .collect();
        let approval_resolution = source
            .approval_resolution
            .iter()
            .filter(|approval| {
                use crate::provider::PermissionApprovalEvent::*;
                let scope = match approval {
                    Requested(value) => &value.scope,
                    Resolved(value) => &value.scope,
                    Cancelled(value) => &value.scope,
                };
                let crate::provider::ApprovalScope::Item {
                    turn_id, item_id, ..
                } = scope
                else {
                    return self.opening.is_none();
                };
                source_tools.iter().any(|(turn, tool)| {
                    *tool == item_id.as_str() && &turn.provider().turn_id == turn_id
                })
            })
            .cloned()
            .collect();
        let tool_timeout = source
            .tool_timeout
            .iter()
            .filter(|record| {
                source_tools.iter().any(|(turn, tool)| {
                    *tool == record.item_id.as_str()
                        && turn.provider().turn_id == record.turn_id
                        && turn.provider().thread_id == record.thread_id
                })
            })
            .cloned()
            .collect();

        let mut section = Exchange {
            opening,
            input_message_id,
            output_store: source.output_store.clone(),
            archived_output,
            provider_retry: if settled_before_follow_up {
                None
            } else {
                source.provider_retry.clone()
            },
            check_owner: source.check_owner.clone(),
            finalization_error: if settled_before_follow_up {
                None
            } else {
                source.finalization_error.clone()
            },
            collection: if settled_before_follow_up {
                None
            } else {
                source.collection
            },
            cancellation_requested: source.cancellation_requested,
            stop_unrecorded_provider_work: source.stop_unrecorded_provider_work,
            agent_id: source.agent_id.clone(),
            id,
            session_id: source.session_id.clone(),
            ordinal: source.ordinal,
            prompt,
            opening_access_label: self
                .opening
                .is_none()
                .then(|| source.opening_access_label.clone())
                .flatten(),
            approval_mode: source.approval_mode,
            phase,
            checkpoint_before: if self.opening.is_none() {
                source.checkpoint_before.clone()
            } else {
                None
            },
            checkpoint_after: None,
            attributed_diff_text: None,
            checkpoint_diff_text: None,
            attributed_matches_checkpoint: source.attributed_matches_checkpoint,
            provider_checkpoint_id: None,
            approval_resolution,
            tool_timeout,
            host_file_changes,
            check_setup: source.check_setup.clone(),
            created_at_ms,
            node_list: source
                .node_list
                .range(self.start..self.end)
                .cloned()
                .collect(),
            entry,
            tool_counter: Default::default(),
            content_index: Default::default(),
            turn,
            turn_by_invocation: HashMap::new(),
            question: if settled_before_follow_up {
                ExchangeQuestion::None
            } else {
                source.question.clone()
            },
            clock: self.tool_clock().clock,
            // Receipt boundaries do not yield per-section native accounting or diffs.
            metrics: Default::default(),
            comment: source.comment.clone(),
            checklist: if settled_before_follow_up {
                None
            } else {
                source.checklist.clone()
            },
            closed_input_consumption: source.closed_input_consumption.clone(),
            follow_up_anchors: source.follow_up_anchors.clone(),
        };
        section.index_turns();
        section.index_content();
        section.rebuild_tool_counter();
        section
    }
}
