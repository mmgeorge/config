use std::borrow::Cow;

use super::{Exchange, ExchangeNode, ExchangeOpening, ToolClock};

/// Borrow the display facts for one durable exchange.
#[derive(Clone, Copy)]
pub struct ConversationSection<'source> {
    pub exchange: &'source Exchange,
}

impl Exchange {
    /// Get the exchange display view when it owns the addressed content node.
    pub fn conversation_section_for_node(&self, id: &str) -> Option<ConversationSection<'_>> {
        self.has_content_node(id)
            .then(|| ConversationSection::whole(self))
    }
}

impl<'source> ConversationSection<'source> {
    /// Borrow the exchange as one history record.
    pub fn whole(exchange: &'source Exchange) -> Self {
        Self { exchange }
    }

    /// Visit the exchange's source and projected nodes in display order.
    pub fn nodes(&self) -> impl DoubleEndedIterator<Item = &'source ExchangeNode> {
        self.exchange.node_list.iter()
    }

    pub fn state(&self) -> super::ExchangeState {
        self.exchange.state()
    }

    pub fn is_finished(&self) -> bool {
        self.exchange.is_finished()
    }

    pub fn input_id(&self) -> Option<&'source str> {
        self.exchange.input_message_id.as_deref()
    }

    /// Borrow the opening prompt text stored for inspection.
    pub fn prompt(&self) -> &'source str {
        self.exchange.prompt.as_str()
    }

    /// Get the original opening when it contains an authored prompt.
    pub fn user_opening(&self) -> Option<&'source crate::input::UserInputContent> {
        if let ExchangeOpening::User { content } = &self.exchange.opening {
            Some(content)
        } else {
            None
        }
    }

    pub fn collection(&self) -> Option<super::ExchangeCollection> {
        self.exchange.collection
    }

    pub fn finalization_error(&self) -> Option<&'source str> {
        self.exchange.finalization_error.as_deref()
    }

    pub fn activity(&self) -> super::ExchangeActivity {
        self.exchange.activity()
    }

    pub fn compactions(
        &self,
    ) -> impl DoubleEndedIterator<Item = &'source forge_provider_api::Compaction> {
        self.nodes().filter_map(|node| match node {
            ExchangeNode::Compaction { compaction, .. } => Some(compaction.as_ref()),
            _ => None,
        })
    }

    pub fn compaction_started_at_ms(&self) -> Option<i64> {
        self.exchange.compaction_started_at_ms()
    }

    /// Visit the exchange's admitted turns in request order.
    pub fn turns(&self) -> Vec<&'source crate::turn::Turn> {
        self.exchange.turn.iter().collect()
    }

    /// Visit committed host file effects owned by the exchange.
    pub fn host_file_changes(&self) -> impl Iterator<Item = &'source crate::HostFileChange> + '_ {
        self.exchange.host_file_changes.iter()
    }

    /// Visit recorded timeout diagnostics owned by the exchange.
    pub fn tool_timeouts(&self) -> impl Iterator<Item = &'source crate::ToolTimeoutRecord> + '_ {
        self.exchange.tool_timeout.iter()
    }

    pub fn id(&self) -> Cow<'source, str> {
        Cow::Borrowed(&self.exchange.id)
    }

    pub fn tool_clock(&self) -> ToolClock {
        ToolClock {
            clock: self.exchange.clock,
            running: self.exchange.state() == super::ExchangeState::Running,
            completed_at_ms: self.exchange.completed_at_ms(),
        }
    }
}
