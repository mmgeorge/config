use forge_protocol::{contract::SessionEventName, message::SessionEvent};
use serde::Serialize;

use super::StatusState;
use crate::session::phase::{SessionPhase, WorkflowActivity};

/// Carries status changes separately from ordered transcript entry operations.
#[derive(Clone, Debug)]
pub(crate) struct StatusNotification {
    pub status: Box<SessionPhase>,
    pub active_check_run: Option<String>,
}

impl From<&StatusState> for StatusNotification {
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

/// The revision and status to publish after applying the transcript edits.
#[derive(Debug)]
pub struct TimelineChange {
    pub(crate) session_id: String,
    pub(super) changed: bool,
    pub(crate) revision: u64,
    pub(crate) status: Option<StatusNotification>,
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
            self.notification(),
        ).map(Some)
    }

    /// Describe the changed revision without copying exchange contents.
    pub fn notification(&self) -> Notification<'_> {
        Notification::new(&self.session_id, self.revision, self.status.as_ref())
    }

    /// Wake the editor for an independent status document change at the same transcript revision.
    pub(crate) fn status_changed(session_id: String, revision: u64) -> Self {
        Self { session_id, revision, status: None, changed: true }
    }

    /// Skip unchanged transcript patches while keeping status-only notifications.
    pub fn is_empty(&self) -> bool {
        !self.changed
    }

    /// Read the new session phase, if it changed.
    pub(crate) fn status(&self) -> Option<&SessionPhase> {
        self.status.as_ref().map(|change| change.status.as_ref())
    }

    /// Identify handoff boundaries that must reach the editor in order.
    pub(crate) fn is_handoff(&self) -> bool {
        matches!(
            self.status(),
            Some(SessionPhase::Working {
                activity: WorkflowActivity::HandingOff,
                ..
            })
        )
    }
}

/// Revision and optional status sent with a document change.
#[derive(Serialize)]
pub struct Notification<'a> {
    session_id: &'a str,
    revision: u64,
    #[serde(flatten)]
    activity: Option<Activity<'a>>,
}

impl<'a> Notification<'a> {
    fn new(session_id: &'a str, revision: u64, status: Option<&'a StatusNotification>) -> Self {
        let activity = status.map(|update| Activity {
            status: &update.status,
            checks_running: update.active_check_run.is_some(),
            active_check_run: update.active_check_run.as_deref(),
        });
        Self {
            session_id,
            revision,
            activity,
        }
    }
}

#[derive(Serialize)]
struct Activity<'a> {
    status: &'a SessionPhase,
    checks_running: bool,
    active_check_run: Option<&'a str>,
}
