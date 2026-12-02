use super::{
    CommentarySource, Exchange, ExchangeClock, ExchangeEntry, ExchangeNode, ExchangeOpening,
    ExchangeOutcome, InputIntent,
};
use crate::turn::TurnItem;
use std::collections::{HashMap, HashSet};

impl Exchange {
    /// Identify execution records that project more than one conversation exchange.
    pub(crate) fn has_follow_up(&self) -> bool {
        self.node_list.iter().any(|node| matches!(node, ExchangeNode::ExchangeInput { prompt } if prompt.follow_up_at_ms.is_some()))
    }

    /// Project the durable input boundaries without changing native turn or tool ownership.
    pub(crate) fn conversation_exchanges(&self) -> impl Iterator<Item = Exchange> + '_ {
        let boundaries: Vec<_> = self
            .node_list
            .iter()
            .enumerate()
            .filter_map(|(index, node)| match node {
                ExchangeNode::ExchangeInput { prompt } => {
                    prompt.follow_up_at_ms.map(|at| (index, prompt, at))
                }
                _ => None,
            })
            .collect();
        (0..=boundaries.len()).map(move |segment| {
            let mut view = self.clone();
            if boundaries.is_empty() {
                return view;
            }
            let opening = segment.checked_sub(1).map(|previous| boundaries[previous]);
            let next = boundaries.get(segment).copied();
            let start = opening.map_or(0, |(position, _, _)| position + 1);
            let end = next.map_or(self.node_list.len(), |(position, _, _)| position);
            view.node_list = self.node_list[start..end].to_vec();
            if let Some((_, prompt, at)) = opening {
                view.id = format!("{}:follow-up:{}", self.id, prompt.id);
                let InputIntent::User { content } = &prompt.intent else {
                    unreachable!("only a confirmed user input opens a follow-up");
                };
                view.opening = ExchangeOpening::User { content: content.clone() };
                view.prompt.clone_from(&prompt.text);
                view.input_message_id = Some(prompt.id.clone());
                view.checkpoint_before = None;
                view.created_at_ms = at;
                view.clock = ExchangeClock::Paused { elapsed_ms: 0 };
                view.clock.resume(at);
                if self.execution_started_at_ms().is_none() {
                    view.clock.pause(self.completed_at_ms().unwrap_or(at));
                }
            }
            if let Some((_, _, at)) = next {
                view.phase.complete(ExchangeOutcome::Complete, at);
                view.clock.pause(at);
                view.collection = None;
                view.provider_retry = None;
                view.question = super::ExchangeQuestion::None;
                if self.disposition() != super::HistoryDisposition::Current {
                    view.phase.set_disposition(self.disposition()).expect("segment is finished");
                }
            }
            // A receipt boundary does not by itself yield per-exchange accounting or diffs.
            view.metrics = Default::default();
            view.checkpoint_after = None;
            view.checkpoint_diff_text = None;
            view.attributed_diff_text = None;
            view.provider_checkpoint_id = None;
            view.host_file_changes.retain(|change| {
                let Some(item) = &change.native_item_id else {
                    return opening.is_none();
                };
                view.node_list.iter().any(|node| matches!(node, ExchangeNode::TurnContent {
                    turn_id, item: TurnItem::Tool { id }, ..
                } if id == item.as_str() && view.turn.iter().any(|turn| turn.id() == turn_id && turn.provider().scope == change.scope)))
            });
            view.approval_resolution.retain(|approval| {
                use crate::provider::PermissionApprovalEvent::*;
                let scope = match approval {
                    Requested(value) => &value.scope,
                    Resolved(value) => &value.scope,
                    Cancelled(value) => &value.scope,
                };
                let crate::provider::ApprovalScope::Item { turn_id, item_id, .. } = scope else {
                    return opening.is_none();
                };
                view.node_list.iter().any(|node| matches!(node, ExchangeNode::TurnContent {
                    turn_id: owner, item: TurnItem::Tool { id }, ..
                } if id == item_id.as_str() && view.turn.iter().any(|turn| turn.id() == owner && &turn.provider().turn_id == turn_id)))
            });
            view.finalization_error = next.is_none().then(|| self.finalization_error.clone()).flatten();
            if next.is_some() {
                view.checklist = None;
            }
            let node_ids: HashSet<_> = view.node_list.iter().map(ExchangeNode::id).collect();
            let mut items: HashMap<&str, (HashSet<&str>, HashSet<&str>)> = HashMap::new();
            for node in &view.node_list {
                if let ExchangeNode::TurnContent { turn_id, item, .. } = node {
                    let (messages, tools) = items.entry(turn_id).or_default();
                    match item {
                        TurnItem::Message { id } => { messages.insert(id); }
                        TurnItem::Tool { id } => { tools.insert(id); }
                    }

                }
            }
            view.entry.retain_mut(|entry| {
                let anchor_here = node_ids.contains(entry.anchor())
                    || (opening.is_none() && entry.anchor() == self.id);
                if let ExchangeEntry::Commentary { commentary } = entry {
                    for tools in &mut commentary.tool {
                        let turn_id = tools.turn_id.as_str();
                        tools.store.retain_history_items(|id| {
                            items.get(turn_id).is_some_and(|(_, tools)| tools.contains(id))
                        });
                    }
                    commentary.tool.retain(|tools| tools.store.iter().next().is_some());
                    if !anchor_here && !commentary.tool.is_empty() {
                        commentary.check.clear();
                        // A late tool update must follow the tool's request, not the current prompt.
                        commentary.id = format!("{}:{}", view.id, commentary.id);
                        commentary.source = CommentarySource::Initial { anchor: view.id.clone() };
                        return true;
                    }
                }
                anchor_here
            });
            view.turn.retain_mut(|turn| {
                let keep = items.get(turn.id());
                if let Some((messages, tools)) = keep {
                    turn.retain_history_items(|item| match item {
                        TurnItem::Message { id } => messages.contains(id.as_str()),
                        TurnItem::Tool { id } => tools.contains(id.as_str()),
                    });
                    return true;
                }
                false
            });
            view.tool_timeout.retain(|record| {
                view.turn.iter().any(|turn| turn.provider().turn_id == record.turn_id
                    && turn.provider().thread_id == record.thread_id
                    && turn.items().iter().any(|item| matches!(item, TurnItem::Tool { id }
                        if id == record.item_id.as_str())))
            });
            view.rebuild_tool_counter();
            view
        })
    }

    /// Get the stored execution record that owns this conversation section's tool output.
    pub(crate) fn execution_exchange_id(&self) -> &str {
        self.id
            .split_once(":follow-up:")
            .map_or(&self.id, |(owner, _)| owner)
    }
}
