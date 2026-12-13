//! Decide continuation from work retained by the current exchange owner.

use crate::error::Result;

use super::HarnessBroker;
use crate::exchange::Exchange;

impl HarnessBroker {
    /// Keep the exchange open until its background work and owed results settle.
    pub(crate) fn exchange_has_outstanding_deliverables(&self, exchange_id: &str) -> Result<bool> {
        outstanding_deliverables(
            &self.agent_coordinator,
            &self.check_runner,
            &self.pending,
            exchange_id,
        )
    }

    /// Hold automatic continuation when the last root turn requires a user decision.
    pub(super) fn requires_explicit_continuation(&self, exchange: &Exchange) -> Result<bool> {
        Ok(exchange
            .turn
            .last()
            .is_some_and(|turn| turn.requires_explicit_continuation()))
    }
}

/// Test closure readiness against the same background owners used to project the open exchange.
pub(super) fn outstanding_deliverables(
    children: &crate::agent::AgentCoordinator,
    checks: &crate::checks::CheckSupervisor,
    pending: &crate::storage::pending_messages::PendingInbox,
    exchange_id: &str,
) -> Result<bool> {
    if children.has_active_task(exchange_id)
        || !checks.pending_exchange_check_ids(exchange_id)?.is_empty()
    {
        return Ok(true);
    }
    for message in pending.snapshot() {
        if message.decode()?.deliverable_exchange() == Some(exchange_id) {
            return Ok(true);
        }
    }
    Ok(false)
}
