//! Coordinate the final tool actions and checkpoints for each turn.

use std::collections::HashSet;
use std::sync::Arc;

use crate::error::{Context, Result};
use crate::session::provider::{InvocationScope, TurnId, threads::SettlementCell};

/// Hold a turn's tool actions until committed or explicitly discarded on failure.
#[derive(Default)]
pub(in crate::session) struct TurnSettlement {
    pending: Option<Arc<SettlementCell>>,
    settling: HashSet<TurnId>,
    settled: Arc<tokio::sync::Notify>,
}

impl TurnSettlement {
    pub(in crate::session) fn pending(&self) -> Option<&Arc<SettlementCell>> {
        self.pending.as_ref()
    }

    pub(super) fn begin(&mut self, actions: &Arc<SettlementCell>) {
        self.pending = Some(Arc::clone(actions));
    }

    /// Release a successful turn only after consuming its last action.
    pub(super) fn finish(&mut self, actions: &Arc<SettlementCell>) -> Result<()> {
        self.verify(actions)?;
        crate::error::ensure!(actions.is_empty()?, "host settlement ticket is still retained");
        self.pending = None;
        Ok(())
    }

    /// Release a failed turn even if a tool action could not be confirmed.
    /// A retained turn would block every later request in this session.
    pub(in crate::session) fn fail(&mut self, actions: &Arc<SettlementCell>) -> Result<()> {
        self.verify(actions)?;
        let unsettled = actions
            .seal_mutations(&[])
            .and_then(|()| actions.validate_mutations());
        let retired = actions.checkout().map(|mut checkout| {
            drop(checkout.take());
        });
        self.pending = None;
        crate::HarnessError::collect_failures([
            unsettled.context("failed foreground left a host effect unsettled"),
            retired.context("retire failed foreground settlement ticket"),
        ])
    }

    pub(super) fn owns(&self, actions: &Arc<SettlementCell>) -> bool {
        self.pending().is_some_and(|current| Arc::ptr_eq(current, actions))
    }

    fn verify(&self, actions: &Arc<SettlementCell>) -> Result<()> {
        crate::error::ensure!(self.owns(actions), "host settlement belongs to another transaction");
        Ok(())
    }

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
    pub(super) fn settlement_notification(&self) -> Arc<tokio::sync::Notify> {
        self.settled.clone()
    }

    /// Test whether this original invocation owns a pending host prerequisite.
    pub(super) fn is_settling(&self, scope: &InvocationScope) -> bool {
        self.settling.contains(&scope.turn_id)
    }
}
