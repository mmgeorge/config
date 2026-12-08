use anyhow::Result;

use crate::exchange::ExchangeState;
use crate::turn::TurnState;

use super::SqliteStore;

/// Retain just the outcome and original owner of one unreported model delegation.
pub(crate) struct ContinuationTask {
    pub(crate) id: String,
    pub(crate) agent_id: String,
    pub(crate) state: ExchangeState,
    pub(crate) requires_authorization: bool,
}

/// Retain the managed exchange identity and its last native turn state.
pub(crate) struct ContinuationExchange {
    pub(crate) id: String,
    pub(crate) last_turn: Option<TurnState>,
}

impl SqliteStore {
    /// Read a candidate report's parent state without opening its exchange body.
    pub(crate) fn continuation_parent_state(
        &self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<Option<ExchangeState>> {
        return self.event_continuation_parent_state(session_id, exchange_id);
    }

    /// Read only unreported model delegates of this original exchange.
    pub(crate) fn continuation_tasks(
        &self,
        session_id: &str,
        exchange_id: &str,
    ) -> Result<Vec<ContinuationTask>> {
        return self.event_continuation_tasks(session_id, exchange_id);
    }

    /// Read the original managed child's last native turn state.
    pub(crate) fn managed_continuation_exchange(
        &self,
        session_id: &str,
        task: &ContinuationTask,
    ) -> Result<Option<ContinuationExchange>> {
        return self.event_managed_continuation_exchange(session_id, task);
    }
}
