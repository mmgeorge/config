//! Send committed session changes and apply the metadata that accompanies them.

use forge_protocol::{contract::SessionEventName, message::SessionEvent};
use tokio::sync::{Mutex, oneshot};

use crate::error::Result;
use crate::session::{
    ExchangeResult, Session, command::CommandId, command_queue::CommandQueue,
    services::SessionServices,
};

/// Send task changes even if the client that requested them disconnected.
pub(super) async fn send_task_state(
    live: &Mutex<Session>,
    services: &SessionServices,
    command: Option<&CommandId>,
    step: u64,
) {
    if let Err(error) = send_session_snapshot(live, services).await {
        tracing::warn!(step, command = command.map(CommandId::as_str), %error, "task state update failed");
    }
}

/// Send the committed session snapshot with any timeline patch it implies.
async fn send_session_snapshot(live: &Mutex<Session>, services: &SessionServices) -> Result<()> {
    let view = &services.view;
    let (snapshot, patch) = {
        let live = live.lock().await;
        let mut snapshot = live.live_snapshot()?;
        let patch = view
            .timeline
            .lock()
            .map_err(|_| {
                crate::error::HarnessError::Rejected(
                    "session timeline lock poisoned".to_owned(),
                )
            })?
            .refresh_task_notices(
                &view.session_cache,
                snapshot.status.clone(),
                snapshot.check_status.take(),
                snapshot.status_thoughts,
            )?;
        (snapshot, patch)
    };
    let mut events = vec![
        SessionEvent::new(
            view.session_id().to_owned(),
            SessionEventName::SessionChanged,
            crate::session::event::EventDetails::Session {
                snapshot: &snapshot,
            },
        )
        .expect("session event is serializable"),
    ];
    events.extend(patch.document_event()?);
    services.editor.send_batch(events)?;
    Ok(())
}

/// Refresh idle status after an input change and send the new status.
///
/// Between turns the status predicts the next queued turn as already `Working`. A change that
/// settles or withdraws that message without an exchange event, such as an input command or a
/// turn that failed before it started, leaves the prediction standing unless the status is
/// rendered again.
pub(super) fn refresh_idle_status(
    live: &mut Session,
    services: &SessionServices,
    session: &str,
    step: u64,
    source: &str,
) {
    let result = live
        .refresh_idle_status()
        .and_then(|events| {
            if !events.is_empty() {
                services.editor.send_batch(events)?;
            }
            Ok(())
        });
    if let Err(error) = result {
        tracing::warn!(session, step, source, %error, "idle status update failed");
    }
}

/// Record session activity for snapshots and notify the attached view.
pub(super) fn send_activity(
    phase: crate::session::ActivityPhase,
    operation_id: Option<uuid::Uuid>,
    reason: Option<&str>,
    services: &SessionServices,
) {
    let view = &services.view;
    let session = view.session_id();
    let activity = view
        .activity
        .read()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .changed(phase, operation_id, reason);
    let Some(activity) = activity else {
        return;
    };
    let event = SessionEvent::new(
        session.into(),
        SessionEventName::ActivityChanged,
        crate::session::event::EventDetails::Activity {
            runtime_epoch: view.runtime_epoch(),
            activity: &activity,
        },
    )
    .expect("session event is serializable");
    *view
        .activity
        .write()
        .unwrap_or_else(std::sync::PoisonError::into_inner) = activity;
    services.editor.refresh(event);
}

/// Flush transcript edits whose batching deadline has passed.
pub(super) fn flush_visual_batch(services: &SessionServices, session: &str, step: u64) {
    if !services
        .editor
        .document_deadline()
        .is_some_and(|deadline| deadline <= tokio::time::Instant::now())
    {
        return;
    }
    let result = services
        .view
        .timeline
        .lock()
        .map_err(|_| {
            crate::error::HarnessError::Rejected("session timeline lock poisoned".to_owned())
        })
        .and_then(|mut timeline| {
            services
                .editor
                .flush_document(&mut timeline, false)
        });
    if let Err(error) = result {
        tracing::warn!(session, step, %error, "document flush failed");
    }
}

/// Send the command events and input changes in the same batch.
pub(super) fn send_command_events<'a>(
    mut events: Vec<SessionEvent>,
    input: impl IntoIterator<Item = &'a crate::session::input::InputUpdate>,
    services: &SessionServices,
    step: u64,
    command: &CommandId,
) {
    let session = services.view.session_id();
    let result = (|| -> Result<()> {
        for input in input {
            events.push(services.editor.input_event(input)?);
        }
        services.editor.send_batch(events)?;
        Ok(())
    })();
    if let Err(error) = result {
        tracing::warn!(session, step, command = command.as_str(), %error, "command update failed");
    }
}

/// Apply committed input and provider metadata before sending the editor events.
pub(super) async fn send_updates(
    commands: &mut CommandQueue,
    updates: impl IntoIterator<Item = crate::session::updates::SessionUpdate>,
    services: &SessionServices,
    step: u64,
) {
    let session = services.view.session_id();
    for update in updates {
        if update.changes_input_readiness() {
            services.view.input.changed.notify_one();
        }
        if let crate::session::updates::SessionUpdate::Configuration { catalog, .. } = &update {
            services.provider.publish(catalog.as_ref().clone()).await;
        }
        if let Err(error) = services.editor.send_update(update) {
            tracing::error!(session, step, %error, "could not send required editor event");
            commands.retention_failed(session, step);
            services.provider_slot.close();
            return;
        }
    }
}

/// Give terminal events to the editor if the queued input already confirmed its send.
pub(super) fn send_input_result(
    reply: Option<oneshot::Sender<Result<ExchangeResult>>>,
    outcome: Result<ExchangeResult>,
    services: &SessionServices,
    step: u64,
) {
    let outcome = match reply {
        Some(reply) => match reply.send(outcome) {
            Ok(()) => return,
            Err(outcome) => outcome,
        },
        None => outcome,
    };
    if let Ok(result) = outcome
        && let Err(error) = services.editor.send_batch(result.event)
    {
        tracing::warn!(session = services.view.session_id(), step, %error, "failed to send final editor events");
    }
}
