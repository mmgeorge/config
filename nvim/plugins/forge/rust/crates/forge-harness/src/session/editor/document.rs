//! Batch document wakes until their transcript changes are available.

use std::{sync::Mutex, time::Duration};

use forge_protocol::{contract::SessionEventName, message::SessionEvent};
use serde::{Deserialize, Serialize};
use tokio::{sync::Notify, time::Instant};

use crate::session::{
    phase::SessionPhase,
    timeline::{SessionTimeline, TimelineChange},
};

use super::EditorError;

pub(super) const DOCUMENT_WAKE: &str = "document_changed";
const UPDATE_WINDOW: Duration = Duration::from_millis(64);

/// Track wakes waiting for a transcript flush and wakes eligible for output.
#[derive(Default)]
pub(super) struct DocumentUpdates(Mutex<PendingWakes>);

impl DocumentUpdates {
    /// Start the 64 ms window at the first pending change and keep that deadline when merging.
    pub(super) fn retain(&self, mut change: DocumentChange, epoch: uuid::Uuid) -> Result<(), EditorError> {
        change.live_epoch = Some(epoch);
        let mut wakes = self.0.lock().map_err(|_| EditorError::Unavailable)?;
        match &mut wakes.pending {
            Some(pending) => pending.change.overlay(change),
            None => {
                wakes.pending = Some(DocumentWake {
                    change,
                    deadline: Instant::now() + UPDATE_WINDOW,
                });
            }
        }
        Ok(())
    }

    /// Get the next transcript flush deadline, including any ordered handoff.
    pub(super) fn deadline(&self) -> Option<Instant> {
        let wakes = self.0.lock().ok()?;
        if wakes.handoff_needs_flush {
            return Some(Instant::now());
        }
        wakes.pending.as_ref().map(|wake| wake.deadline)
    }

    /// Bring a pending batch's flush deadline forward and wake the session loop.
    pub(super) fn expedite(&self, changed: &Notify) {
        if let Ok(mut wakes) = self.0.lock()
            && let Some(wake) = wakes.pending.as_mut()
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
        let mut wakes = self.0.lock().map_err(|_| EditorError::Unavailable)?;
        if !force && !wakes.flush_due() {
            return Ok(());
        }
        // Send a handoff even when rendering fails. It carries the committed session status
        // and prompts the editor to sync, where an invalid transcript reports that it must reopen.
        let handoff = std::mem::take(&mut wakes.handoff_needs_flush);
        let pending = wakes.pending.take();
        let result = timeline.flush_document();
        let pending = pending.filter(|_| result.is_ok());
        if handoff || pending.is_some() {
            changed.notify_one();
        }
        if let Some(wake) = pending {
            match &mut wakes.ready {
                Some(ready) => ready.overlay(wake.change),
                None => wakes.ready = Some(wake.change),
            }
        }
        result
    }

    /// Require a flush before sending a handoff and discard wakes covered by its revision.
    pub(super) fn retain_handoff(&self, revision: u64) -> Result<(), EditorError> {
        let mut wakes = self.0.lock().map_err(|_| EditorError::Unavailable)?;
        wakes.handoff_needs_flush = true;
        if wakes.pending.as_ref().is_some_and(|wake| wake.change.revision <= revision) {
            wakes.pending = None;
        }
        if wakes.ready.as_ref().is_some_and(|change| change.revision <= revision) {
            wakes.ready = None;
        }
        Ok(())
    }

    /// Check whether the next ordered handoff still needs the transcript flushed.
    pub(super) fn handoff_needs_flush(&self) -> Result<bool, EditorError> {
        self.0.lock()
            .map(|wakes| wakes.handoff_needs_flush)
            .map_err(|_| EditorError::Unavailable)
    }

    /// Take the materialized wake after the caller has checked outbound order.
    pub(super) fn take_ready(&self, session: &str) -> Result<Option<SessionEvent>, EditorError> {
        let ready = self.0.lock().map_err(|_| EditorError::Unavailable)?.ready.take();
        ready
            .map(|change| SessionEvent::new(session.to_owned(), SessionEventName::DocumentChanged, change))
            .transpose()
            .map_err(EditorError::from)
    }
}

/// Carry the newest document revision and the status from its newest status-bearing revision.
#[derive(Deserialize, Serialize)]
pub(super) struct DocumentChange {
    session_id: String,
    /// Newest transcript revision in this batch.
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

impl From<TimelineChange> for DocumentChange {
    fn from(change: TimelineChange) -> Self {
        let (status, active_check_run) = change.status
            .map(|status| (*status.status, status.active_check_run))
            .unzip();
        Self {
            session_id: change.session_id,
            revision: change.revision,
            status,
            status_revision: None,
            checks_running: active_check_run.as_ref().map(Option::is_some),
            active_check_run,
            live_epoch: None,
        }
    }
}

impl DocumentChange {
    pub(super) fn is_handoff(&self) -> bool {
        self.status.as_ref().is_some_and(SessionPhase::is_handoff)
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
struct PendingWakes {
    pending: Option<DocumentWake>,
    ready: Option<DocumentChange>,
    handoff_needs_flush: bool,
}

impl PendingWakes {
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
    use crate::session::{
        editor::{SessionEditor, tests::{ordered, read, update}},
        timeline::StatusState,
        updates::SessionUpdate,
    };
    use forge_protocol::outbound::channel;

    /// A later editor sync would hide a delayed flush or a stale running check.
    #[tokio::test(start_paused = true)]
    async fn document_wakes_merge_behind_sequenced_events() -> crate::error::Result<()> {
        let editor = SessionEditor::new("garden")?;
        let (sender, mut receiver) = channel();
        editor.attach(sender)?;
        let mut timeline = SessionTimeline::new("garden".into());
        let initial = DocumentChange {
            session_id: "garden".into(),
            revision: 1,
            status: Some(SessionPhase::Idle),
            status_revision: None,
            checks_running: Some(true),
            active_check_run: Some(Some("drainage".into())),
            live_epoch: None,
        };
        editor.send(SessionEvent::new("garden".into(), SessionEventName::DocumentChanged, &initial)?)?;
        let deadline = editor.document_deadline().expect("first wake schedules a flush");
        tokio::time::advance(Duration::from_millis(32)).await;
        let idle = timeline.reconcile(Vec::new(), Some(StatusState::idle("garden", false)))?;
        let revision = idle.revision;
        editor.send_update(SessionUpdate::DocumentChanged(idle))?;
        editor.send_update(SessionUpdate::DocumentChanged(TimelineChange::status_changed(
            "garden".into(), revision + 1,
        )))?;
        assert_eq!(editor.document_deadline(), Some(deadline));
        editor.send(update("soil tested")?)?;
        assert_eq!(read(&mut receiver)?, ordered(&editor, 1, update("soil tested")?)?);
        editor.flush_document(&mut timeline, false)?;
        editor.drive(true)?;
        assert!(receiver.try_recv().is_err());

        tokio::time::sleep_until(deadline).await;
        editor.flush_document(&mut timeline, false)?;
        editor.drive(true)?;
        let wake = read(&mut receiver)?;
        assert_eq!(wake.event, DOCUMENT_WAKE);
        let change: DocumentChange = wake.decode_payload()?;
        assert_eq!(change.revision, revision + 1);
        assert_eq!(change.status_revision, Some(revision));
        assert_eq!(change.checks_running, Some(false));
        assert_eq!(change.active_check_run, Some(None));
        assert_eq!(change.live_epoch, Some(editor.event_cursor().epoch));
        assert_eq!(editor.event_cursor().sequence, 1);
        assert_eq!(wake, SessionEvent::new("garden".into(), SessionEventName::DocumentChanged, change)?);
        Ok(())
    }
}
