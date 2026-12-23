//! Serialize host settlement and revalidate only its original durable exchange.

use std::collections::HashSet;

use crate::error::Result;

use super::SessionState;
use crate::session::provider::{InvocationScope, TurnId};

/// Serialize host checkpoint/finalization work under its exact original invocation.
#[derive(Default)]
pub(super) struct HostSettlementFence {
    settling: HashSet<TurnId>,
    settled: std::sync::Arc<tokio::sync::Notify>,
}
impl HostSettlementFence {
    /// Mark an independently owned host prerequisite before releasing the session state lock.
    pub(super) fn begin_settlement(&mut self, scope: &InvocationScope) {
        self.settling.insert(scope.turn_id.clone());
    }
    /// Release the exact original host prerequisite and wake competing finalizers.
    pub(super) fn end_settlement(&mut self, scope: &InvocationScope) {
        self.settling.remove(&scope.turn_id);
        self.settled.notify_one();
    }
    /// Get the host-prerequisite completion notification.
    pub(super) fn settlement_notification(&self) -> std::sync::Arc<tokio::sync::Notify> {
        self.settled.clone()
    }
    /// Test whether this original invocation owns a pending host prerequisite.
    pub(super) fn is_settling(&self, scope: &InvocationScope) -> bool {
        self.settling.contains(&scope.turn_id)
    }
}

impl SessionState {
    /// Copy the addressed exchange from the owner projection after processing observations.
    pub(super) fn retained_settlement_exchange(
        &self,
        exchange_id: &str,
    ) -> Result<Option<crate::session::Exchange>> {
        Ok(self
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
            .resident_exchange(exchange_id)
            .cloned())
    }
}

pub(super) fn preserve_local_settlement(
    owner: &crate::session::Exchange,
    observed: &mut crate::session::Exchange,
) {
    if owner.state() == crate::session::ExchangeState::Finalizing
        && observed.state() == crate::session::ExchangeState::Running
    {
        observed.phase = owner.phase.clone();
    }
    if observed.checkpoint_before.is_none() {
        observed
            .checkpoint_before
            .clone_from(&owner.checkpoint_before);
        observed.check_owner.clone_from(&owner.check_owner);
    }
}
