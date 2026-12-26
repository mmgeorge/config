use super::StatusState;
use crate::session::phase::SessionPhase;
use crate::session::updates::EditorUpdate;

/// Session status accompanying a transcript revision.
#[derive(Clone, Debug)]
pub(crate) struct StatusChange {
    pub(crate) status: Box<SessionPhase>,
    pub(crate) active_check_run: Option<String>,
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
#[derive(Clone, Debug)]
pub struct TimelineChange {
    pub(crate) session_id: String,
    pub(super) changed: bool,
    pub(crate) revision: u64,
    pub(crate) status: Option<StatusChange>,
}

impl TimelineChange {
    /// Get the editor update, or none when the transcript and status did not change.
    pub(crate) fn into_update(self) -> Option<EditorUpdate> {
        (!self.is_empty()).then_some(EditorUpdate::Document(self))
    }

    /// Wake the editor for an independent status document change at the same transcript revision.
    pub(crate) fn status_changed(session_id: String, revision: u64) -> Self {
        Self {
            session_id,
            revision,
            status: None,
            changed: true,
        }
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
