//! Record the current session operation and its editor-visible activity.

use serde::Serialize;

/// Describe whether the session currently retains executable or cleanup work.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq, Serialize, serde::Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ActivityPhase {
    /// No command, provider request, or cleanup is running.
    #[default]
    Idle,
    /// The session is starting, running, or stopping work.
    Working,
    /// Unsettled work or unavailable storage prevents further execution.
    Unavailable,
}

/// Identify an ordered activity view within one runtime epoch.
#[derive(Clone, Debug, Default, Eq, PartialEq, Serialize, serde::Deserialize)]
pub struct ActivitySnapshot {
    pub(crate) revision: u64,
    pub phase: ActivityPhase,
    /// Exact session operation the editor can Stop, including before a native turn starts.
    #[serde(skip_serializing_if = "Option::is_none")]
    #[serde(rename = "foreground_id")]
    pub(crate) operation_id: Option<uuid::Uuid>,
    /// Most recent request, retained while idle so a delayed Stop cannot stop a successor.
    #[serde(skip_serializing_if = "Option::is_none")]
    #[serde(rename = "last_foreground_id")]
    pub(crate) last_operation_id: Option<uuid::Uuid>,
    /// Explain why execution is unavailable, including the original startup failure.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) unavailable_reason: Option<String>,
}

impl ActivitySnapshot {
    /// Advance only when the session activity changes.
    pub(crate) fn changed(
        &self,
        phase: ActivityPhase,
        operation_id: Option<uuid::Uuid>,
        reason: Option<&str>,
    ) -> Option<Self> {
        (self.phase != phase
            || self.operation_id != operation_id
            || self.unavailable_reason.as_deref() != reason)
            .then(|| Self {
                revision: self
                    .revision
                    .checked_add(1)
                    .expect("activity revision exhausted"),
                phase,
                operation_id,
                last_operation_id: operation_id.or(self.last_operation_id),
                unavailable_reason: reason.map(str::to_owned),
            })
    }
}
