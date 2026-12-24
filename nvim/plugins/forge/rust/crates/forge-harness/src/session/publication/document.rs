//! Batch refreshable document notifications until their transcript changes are materialized.

use std::{sync::Mutex, time::Duration};

use forge_protocol::{contract::SessionEventName, message::SessionEvent};
use serde::{Deserialize, Serialize};
use tokio::{sync::Notify, time::Instant};

use crate::session::{
    phase::{SessionPhase, WorkflowActivity},
    timeline::SessionTimeline,
};

use super::PublicationError;

pub(super) const DOCUMENT_WAKE: &str = "document_changed";
const UPDATE_WINDOW: Duration = Duration::from_millis(64);

/// Track wakes waiting for a transcript flush and wakes eligible for output.
#[derive(Default)]
pub(super) struct DocumentNotifications(Mutex<PendingNotifications>);

impl DocumentNotifications {
    /// Start the 64 ms window at the first pending change and keep that deadline when merging.
    pub(super) fn retain(&self, mut change: DocumentChange, epoch: uuid::Uuid) -> Result<(), PublicationError> {
        change.live_epoch = Some(epoch);
        let mut notifications = self.0.lock().map_err(|_| PublicationError::Unavailable)?;
        match &mut notifications.pending {
            Some(pending) => pending.change.overlay(change),
            None => {
                notifications.pending = Some(DocumentWake {
                    change,
                    deadline: Instant::now() + UPDATE_WINDOW,
                });
            }
        }
        Ok(())
    }

    /// Get the next transcript flush deadline, including any ordered handoff.
    pub(super) fn deadline(&self) -> Option<Instant> {
        let notifications = self.0.lock().ok()?;
        if notifications.handoff_needs_flush {
            return Some(Instant::now());
        }
        notifications.pending.as_ref().map(|wake| wake.deadline)
    }

    /// Bring a pending batch's flush deadline forward and wake the session loop.
    pub(super) fn expedite(&self, changed: &Notify) {
        if let Ok(mut notifications) = self.0.lock()
            && let Some(wake) = notifications.pending.as_mut()
        {
            wake.deadline = Instant::now();
            changed.notify_one();
        }
    }

    /// Materialize a due batch before allowing its wake to enter outbound transport.
    pub(super) fn flush(
        &self,
        timeline: &mut SessionTimeline,
        force: bool,
        changed: &Notify,
    ) -> crate::error::Result<()> {
        let mut notifications = self.0.lock().map_err(|_| PublicationError::Unavailable)?;
        if !force && !notifications.flush_due() {
            return Ok(());
        }
        let handoff = std::mem::take(&mut notifications.handoff_needs_flush);
        let pending = notifications.pending.take();
        let result = timeline.flush_document();
        let pending = pending.filter(|_| result.is_ok());
        if handoff || pending.is_some() {
            changed.notify_one();
        }
        if let Some(wake) = pending {
            match &mut notifications.ready {
                Some(ready) => ready.overlay(wake.change),
                None => notifications.ready = Some(wake.change),
            }
        }
        result
    }

    /// Require a flush before sending a handoff and discard wakes covered by its revision.
    pub(super) fn retain_handoff(&self, revision: u64) -> Result<(), PublicationError> {
        let mut notifications = self.0.lock().map_err(|_| PublicationError::Unavailable)?;
        notifications.handoff_needs_flush = true;
        if notifications.pending.as_ref().is_some_and(|wake| wake.change.revision <= revision) {
            notifications.pending = None;
        }
        if notifications.ready.as_ref().is_some_and(|change| change.revision <= revision) {
            notifications.ready = None;
        }
        Ok(())
    }

    /// Check whether the next ordered handoff still needs the transcript flushed.
    pub(super) fn handoff_needs_flush(&self) -> Result<bool, PublicationError> {
        self.0.lock()
            .map(|notifications| notifications.handoff_needs_flush)
            .map_err(|_| PublicationError::Unavailable)
    }

    /// Take the materialized wake after the caller has checked outbound order.
    pub(super) fn take_ready(&self, session: &str) -> Result<Option<SessionEvent>, PublicationError> {
        let ready = self.0.lock().map_err(|_| PublicationError::Unavailable)?.ready.take();
        ready
            .map(|change| SessionEvent::new(session.to_owned(), SessionEventName::DocumentChanged, change))
            .transpose()
            .map_err(PublicationError::from)
    }
}

/// Carry the newest document revision and the status from its newest status-bearing revision.
#[derive(Deserialize, Serialize)]
pub(super) struct DocumentChange {
    session_id: String,
    /// Document revision covered by this notification.
    pub(super) revision: u64,
    #[serde(skip_serializing_if = "Option::is_none")]
    status: Option<SessionPhase>,
    #[serde(skip_serializing_if = "Option::is_none")]
    status_revision: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    checks_running: Option<bool>,
    // Null clears an earlier check while omission preserves it.
    #[serde(
        default,
        deserialize_with = "active_check",
        skip_serializing_if = "Option::is_none"
    )]
    active_check_run: Option<Option<String>>,
    #[serde(rename = "_live_owner_epoch", skip_serializing_if = "Option::is_none")]
    live_epoch: Option<uuid::Uuid>,
}

impl DocumentChange {
    /// Keep the handoff visible before the next exchange changes the same document.
    pub(super) fn is_handoff(&self) -> bool {
        matches!(
            self.status,
            Some(SessionPhase::Working {
                activity: WorkflowActivity::HandingOff,
                ..
            })
        )
    }

    fn overlay(&mut self, later: Self) {
        let old_status = self.status_revision();
        let new_status = later.status_revision();
        self.revision = self.revision.max(later.revision);
        self.status_revision = old_status.max(new_status);
        self.live_epoch = later.live_epoch.or(self.live_epoch);
        if new_status >= old_status {
            self.status = later.status.or(self.status.take());
            self.checks_running = later.checks_running.or(self.checks_running);
            self.active_check_run = later.active_check_run.or(self.active_check_run.take());
        }
    }

    fn status_revision(&self) -> Option<u64> {
        self.status.as_ref().map(|_| self.status_revision.unwrap_or(self.revision))
    }
}

#[derive(Default)]
struct PendingNotifications {
    pending: Option<DocumentWake>,
    ready: Option<DocumentChange>,
    handoff_needs_flush: bool,
}

impl PendingNotifications {
    fn flush_due(&self) -> bool {
        self.handoff_needs_flush
            || self.pending.as_ref().is_some_and(|wake| wake.deadline <= Instant::now())
    }
}

struct DocumentWake {
    change: DocumentChange,
    deadline: Instant,
}

fn active_check<'de, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<Option<Option<String>>, D::Error> {
    Option::<String>::deserialize(input).map(Some)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn document_change_overlay_clears_active_check_and_stamps_owner_epoch()
    -> Result<(), PublicationError> {
        let notifications = DocumentNotifications::default();
        let mut timeline = SessionTimeline::new("session".into());
        let epoch = uuid::Uuid::new_v4();
        for (revision, check) in [(3, Some("check-1".into())), (4, None)] {
            notifications.retain(
                DocumentChange {
                    session_id: "session".into(),
                    revision,
                    status: Some(SessionPhase::Idle),
                    status_revision: None,
                    checks_running: Some(check.is_some()),
                    active_check_run: Some(check),
                    live_epoch: None,
                },
                epoch,
            )?;
        }
        notifications.flush(&mut timeline, true, &Notify::new()).unwrap();
        let delivered = notifications.take_ready("session")?.expect("ready wake");
        let change: DocumentChange = delivered.decode_payload()?;
        assert_eq!(change.revision, 4);
        assert_eq!(change.status_revision, Some(4));
        assert_eq!(change.checks_running, Some(false));
        assert_eq!(change.active_check_run, Some(None));
        assert_eq!(change.live_epoch, Some(epoch));
        Ok(())
    }
}
