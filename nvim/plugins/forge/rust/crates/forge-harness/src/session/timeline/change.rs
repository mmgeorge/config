use forge_protocol::{contract::SessionEventName, message::SessionEvent};
use serde::{Serialize, Serializer, ser::SerializeMap};

use super::StatusState;
use crate::session::phase::SessionPhase;

/// Session status accompanying a transcript revision.
#[derive(Clone, Debug)]
pub(crate) struct StatusChange {
    pub status: Box<SessionPhase>,
    pub active_check_run: Option<String>,
}

impl From<&StatusState> for StatusChange {
    fn from(state: &StatusState) -> Self {
        Self {
            status: Box::new(state.status.clone()),
            active_check_run: state
                .checks
                .as_ref()
                .and_then(crate::session::checks::CheckStatus::first_running)
                .map(|run| run.run_id.clone()),
        }
    }
}

/// The revision and status after applying transcript edits.
#[derive(Debug)]
pub struct TimelineChange {
    pub(crate) session_id: String,
    pub(super) changed: bool,
    pub(crate) revision: u64,
    pub(crate) status: Option<StatusChange>,
}

impl TimelineChange {
    /// Wake the editor only when this session's transcript or status changed.
    pub(crate) fn document_event(&self) -> serde_json::Result<Option<SessionEvent>> {
        if self.is_empty() {
            return Ok(None);
        }
        SessionEvent::new(
            self.session_id.clone(),
            SessionEventName::DocumentChanged,
            self,
        ).map(Some)
    }

    /// Wake the editor for an independent status document change at the same transcript revision.
    pub(crate) fn status_changed(session_id: String, revision: u64) -> Self {
        Self { session_id, revision, status: None, changed: true }
    }

    /// Skip unchanged transcript patches while keeping status changes.
    pub fn is_empty(&self) -> bool {
        !self.changed
    }

    /// Read the new session phase, if it changed.
    pub(crate) fn status(&self) -> Option<&SessionPhase> {
        self.status.as_ref().map(|change| change.status.as_ref())
    }

    /// Identify handoff boundaries that must reach the editor in order.
    pub(crate) fn is_handoff(&self) -> bool {
        self.status().is_some_and(SessionPhase::is_handoff)
    }
}

impl Serialize for TimelineChange {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let mut fields = serializer.serialize_map(None)?;
        fields.serialize_entry("session_id", &self.session_id)?;
        fields.serialize_entry("revision", &self.revision)?;
        if let Some(change) = &self.status {
            fields.serialize_entry("status", &change.status)?;
            fields.serialize_entry("checks_running", &change.active_check_run.is_some())?;
            // Send null to clear the previous run. Omit the field when status is unchanged.
            fields.serialize_entry("active_check_run", &change.active_check_run)?;
        }
        fields.end()
    }
}
