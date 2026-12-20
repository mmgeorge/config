use super::{ConversationSection, Exchange, ExchangeState};

/// Borrows a saved comparison with both checkpoint identities present.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct CheckpointComparison<'exchange> {
    text: &'exchange str,
    pub session_id: &'exchange str,
    pub before: &'exchange str,
    pub after: &'exchange str,
}

impl<'exchange> CheckpointComparison<'exchange> {
    pub fn text(self) -> &'exchange str {
        self.text
    }
}

/// Classifies committed workspace evidence without reading the current workspace.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ExchangeChangeResult<'exchange> {
    /// The exchange ended before its initial workspace checkpoint was captured.
    NotStarted,
    /// A child's edits belong to the checkpoints of the exchange that delegated to it, so the
    /// child's own exchange records none. This holds for provider-native children and for
    /// managed children, which share the root's workspace and checkpoint settlement.
    Delegated,
    Pending {
        previous: Option<CheckpointComparison<'exchange>>,
    },
    Captured(CheckpointComparison<'exchange>),
    Unavailable {
        previous: Option<CheckpointComparison<'exchange>>,
        reason: &'exchange str,
    },
}

impl Exchange {
    /// Select saved evidence, retaining earlier captures while work is unsettled or failed.
    pub fn change_result(&self) -> ExchangeChangeResult<'_> {
        ConversationSection::whole(self).change_result()
    }
}

impl<'source> ConversationSection<'source> {
    /// Classify the saved comparison evidence owned by this section.
    pub fn change_result(&self) -> ExchangeChangeResult<'source> {
        let exchange = self.exchange;
        if exchange.opening == super::ExchangeOpening::NativeAgent {
            return ExchangeChangeResult::Delegated;
        }
        let before = exchange.checkpoint_before.as_deref();
        let after = exchange.checkpoint_after.as_deref();
        let previous = match (before, after, exchange.checkpoint_diff_text.as_deref()) {
            (Some(before), Some(after), Some(text)) => Some(CheckpointComparison {
                text,
                session_id: &exchange.session_id,
                before,
                after,
            }),
            _ => None,
        };
        // A failed exchange records its execution diagnostic in the close record.
        // Checkpoint evidence determines whether its edits are available.
        if self.state() != ExchangeState::Failed
            && let Some(reason) = self.finalization_error()
        {
            return ExchangeChangeResult::Unavailable { previous, reason };
        }
        if matches!(
            self.state(),
            ExchangeState::Queued | ExchangeState::Running | ExchangeState::Finalizing
        ) || self.tool_clock().completed_at_ms.is_none()
        {
            return ExchangeChangeResult::Pending { previous };
        }
        if self.state() == ExchangeState::Cancelled
            && before.is_none()
            && after.is_none()
            && self.turns().is_empty()
        {
            return ExchangeChangeResult::NotStarted;
        }
        match (previous, before, after) {
            (Some(comparison), _, _) => ExchangeChangeResult::Captured(comparison),
            (None, Some(_), None) => ExchangeChangeResult::Unavailable {
                previous: None,
                reason: "closing workspace checkpoint is missing",
            },
            (None, Some(_), Some(_)) => ExchangeChangeResult::Unavailable {
                previous: None,
                reason: "saved checkpoint comparison is missing",
            },
            // A managed child shares its root's workspace, and the delegating exchange captures
            // the checkpoints that cover the child's edits.
            // A managed child shares its root's workspace, and the delegating exchange captures
            // the checkpoints that cover the child's edits.
            (None, None, _)
                if exchange.agent_id
                    != forge_thread_identity::primary_agent_id(&exchange.session_id) =>
            {
                ExchangeChangeResult::Delegated
            }
            (None, None, _) => ExchangeChangeResult::Unavailable {
                previous: None,
                reason: "checkpoint identities are missing",
            },
        }
    }
}
