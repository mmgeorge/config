use std::borrow::Cow;

use super::{Exchange, ExchangeNode, ExchangeOpening, ToolClock};
use crate::turn::TurnItem;

/// Borrow the display facts for one durable exchange.
#[derive(Clone, Copy)]
pub(crate) struct ConversationSection<'source> {
    pub(crate) exchange: &'source Exchange,
}

impl Exchange {
    /// Get the exchange display view when it owns the addressed content node.
    pub(crate) fn conversation_section_for_node(
        &self,
        id: &str,
    ) -> Option<ConversationSection<'_>> {
        self.has_content_node(id)
            .then(|| ConversationSection::whole(self))
    }
}

impl<'source> ConversationSection<'source> {
    /// Borrow the exchange as one history record.
    pub(crate) fn whole(exchange: &'source Exchange) -> Self {
        Self { exchange }
    }

    /// Visit the exchange's source and projected nodes in display order.
    pub(crate) fn nodes(&self) -> impl DoubleEndedIterator<Item = &'source ExchangeNode> {
        self.exchange.node_list.iter()
    }

    pub(crate) fn state(&self) -> super::ExchangeState {
        self.exchange.state()
    }

    pub(crate) fn is_finished(&self) -> bool {
        self.exchange.is_finished()
    }

    pub(crate) fn input_id(&self) -> Option<&'source str> {
        self.exchange.input_message_id.as_deref()
    }

    /// Borrow the opening prompt text stored for inspection.
    pub(crate) fn prompt(&self) -> &'source str {
        self.exchange.prompt.as_str()
    }

    /// Get the original opening when it contains an authored prompt.
    pub(crate) fn user_opening(&self) -> Option<&'source crate::input::UserInputContent> {
        if let ExchangeOpening::User { content } = &self.exchange.opening {
            Some(content)
        } else {
            None
        }
    }

    pub(crate) fn created_at_ms(&self) -> i64 {
        self.exchange.created_at_ms
    }

    pub(crate) fn collection(&self) -> Option<super::ExchangeCollection> {
        self.exchange.collection
    }

    pub(crate) fn finalization_error(&self) -> Option<&'source str> {
        self.exchange.finalization_error.as_deref()
    }

    pub(crate) fn activity(&self) -> super::ExchangeActivity {
        self.exchange.activity()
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
        self.exchange.compaction_started_at_ms()
    }

    /// Visit the exchange's admitted turns in request order.
    pub(crate) fn turns(&self) -> Vec<&'source crate::turn::Turn> {
        self.exchange.turn.iter().collect()
    }

    /// Visit tool rows in their admitted display order.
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

    /// Visit tools in turn and commentary order as shown by history inspection.
    pub(crate) fn visit_tools_in_history_order(
        &self,
        mut visit: impl FnMut(
            &'source crate::turn::Turn,
            &'source crate::turn::ToolCall,
        ) -> anyhow::Result<()>,
    ) -> anyhow::Result<()> {
        for turn in &self.exchange.turn {
            for tool in self.exchange.tools_for_turn(turn.id()) {
                visit(turn, tool)?;
            }
        }
        Ok(())
    }

    /// Visit committed host file effects owned by the exchange.
    pub(crate) fn host_file_changes(
        &self,
    ) -> impl Iterator<Item = &'source crate::tools::lsp::HostFileChange> + '_ {
        self.exchange.host_file_changes.iter()
    }

    /// Visit recorded timeout diagnostics owned by the exchange.
    pub(crate) fn tool_timeouts(
        &self,
    ) -> impl Iterator<Item = &'source crate::provider::tool_timeout::ToolTimeoutRecord> + '_ {
        self.exchange.tool_timeout.iter()
    }

    pub(crate) fn id(&self) -> Cow<'source, str> {
        Cow::Borrowed(&self.exchange.id)
    }

    pub(crate) fn tool_clock(&self) -> ToolClock {
        ToolClock {
            clock: self.exchange.clock,
            running: self.exchange.state() == super::ExchangeState::Running,
            completed_at_ms: self.exchange.completed_at_ms(),
        }
    }
}
