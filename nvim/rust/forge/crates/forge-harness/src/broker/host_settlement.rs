//! Serialize host settlement and revalidate only its original durable exchange.

use std::collections::HashSet;

use crate::error::Result;

use super::HarnessBroker;
use crate::provider::{InvocationScope, TurnId};

/// Serialize host checkpoint/finalization work under its exact original invocation.
#[derive(Default)]
pub(super) struct HostSettlementFence {
    settling: HashSet<TurnId>,
    settled: std::sync::Arc<tokio::sync::Notify>,
}
impl HostSettlementFence {
    /// Mark an independently owned host prerequisite before releasing the broker lock.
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

impl HarnessBroker {
    /// Copy the addressed exchange from the owner projection after processing observations.
    pub(super) fn retained_settlement_exchange(
        &self,
        exchange_id: &str,
    ) -> Result<Option<crate::exchange::Exchange>> {
        Ok(self
            .presentation
            .lock()
            .map_err(|_| crate::error::HarnessError::Rejected(format!("session presentation lock poisoned")))?
            .resident_exchange(exchange_id)
            .cloned())
    }

    /// Apply accepted observations before revalidating an original host checkpoint.
    pub(super) async fn refresh_settlement(
        &mut self,
        interaction: &mut crate::exchange::Exchange,
        scope: &InvocationScope,
    ) -> Result<bool> {
        let outcome = interaction.finalization_outcome();
        let host_change_count = interaction.host_file_changes.len();
        for observation in self.observer.session_events().drain()? {
            let events = self.observe_session_event(observation)?;
            self.settlement_events.extend(events);
        }
        let Some(mut current) = self.retained_settlement_exchange(&interaction.id)? else {
            return Ok(false);
        };
        crate::error::ensure!(
            current
                .turn
                .last()
                .is_none_or(|turn| &turn.provider().scope == scope),
            "host settlement cannot collect a successor invocation"
        );
        preserve_local_settlement(interaction, &mut current);
        let changed = outcome != current.finalization_outcome()
            || host_change_count != current.host_file_changes.len();
        *interaction = current;
        Ok(changed)
    }
}

pub(super) fn preserve_local_settlement(
    owner: &crate::exchange::Exchange,
    observed: &mut crate::exchange::Exchange,
) {
    if owner.state() == crate::exchange::ExchangeState::Finalizing
        && observed.state() == crate::exchange::ExchangeState::Running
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
