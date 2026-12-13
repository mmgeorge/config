//! Retain committed host file changes independently of native item snapshots.
use serde::{Deserialize, Serialize};

/// Keep the live writer's lease until the durable transaction acknowledges its change.
pub trait FileChangeReservation: std::fmt::Debug + Send + Sync {
    fn recorded(&self) -> crate::error::Result<()>;
}

/// Attribute a committed host mutation to its original authenticated host callback.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct HostFileChange {
    /// Retain live writer exclusion through durable recording; restored records need no live lease.
    #[serde(skip)]
    pub reservation: Option<std::sync::Arc<dyn FileChangeReservation>>,
    /// Preserve the invocation that authorized and performed the mutation.
    pub scope: forge_provider_api::InvocationScope,
    /// Preserve host callback identity independently of any native item ID.
    pub call_id: forge_provider_api::control::ToolCallId,
    /// Attach a native item only after a positive adapter correlation exists.
    pub native_item_id: Option<forge_provider_api::ItemId>,
    /// Share the immutable file operations with the completion receipt and committed projection.
    pub changes: forge_provider_api::ProviderChangeSet,
}

impl HostFileChange {
    /// Identify the same callback heading in live and saved transcripts.
    pub fn heading_id(&self) -> crate::error::Result<String> {
        let call = serde_json::to_vec(&(&self.scope, &self.call_id))?;
        Ok(format!(
            "{}:host-file-changes:{}",
            self.scope.exchange_id,
            forge_plan::digest(&call)
        ))
    }

    /// Acknowledge durable physical-change storage without depending on a surviving caller.
    pub fn recorded(&self) -> crate::error::Result<()> {
        if let Some(reservation) = &self.reservation {
            reservation.recorded()?;
        }
        Ok(())
    }
}

impl PartialEq for HostFileChange {
    /// Compare recorded facts independently of transient reservation ownership.
    fn eq(&self, other: &Self) -> bool {
        let Self {
            reservation: _,
            scope,
            call_id,
            native_item_id,
            changes,
        } = self;
        let Self {
            reservation: _,
            scope: other_scope,
            call_id: other_call,
            native_item_id: other_item,
            changes: other_changes,
        } = other;
        scope == other_scope
            && call_id == other_call
            && native_item_id == other_item
            && changes == other_changes
    }
}
