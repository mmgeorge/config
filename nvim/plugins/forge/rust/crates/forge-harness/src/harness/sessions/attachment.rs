//! Attach one editor view to the live handle and its original provider startup.
use super::*;
use forge_buffer::{
    identity::{DocumentId, ViewId},
    width::WidthProfile,
};

#[derive(Deserialize)]
struct Attachment {
    editor_instance_id: String,
    request_id: String,
    document_id: DocumentId,
    view_id: ViewId,
    width: WidthProfile,
    #[serde(default)]
    viewport_rows: Option<usize>,
}

#[derive(serde::Serialize)]
struct Attached<Snapshot> {
    #[serde(flatten)]
    snapshot: Snapshot,
    attachment: Baseline,
}

#[derive(serde::Serialize)]
struct Baseline {
    request_id: String,
    #[serde(rename = "publication")]
    event_cursor: crate::protocol::input::EventCursor<uuid::Uuid>,
    input: crate::session::input::InputSnapshot,
    document: crate::session::timeline::OpenedTranscript,
    execution_ready: bool,
}

impl HarnessHost {
    /// Attach the first session after its handle has been registered.
    pub async fn attach_initial(
        &self,
        session: &str,
        response: Response,
        attachment: &Value,
        sink: &MessageSender,
    ) -> Result<()> {
        let registry = self.registry().await?;
        let handle = registry.open_session(session).await?;
        let mut snapshot = response
            .decode_result::<Value>()?
            .context("missing initial session")?;
        let event_cursor = serde_json::from_value(
            snapshot
                .as_object_mut()
                .and_then(|fields| fields.remove("opening_publication"))
                .context("missing session opening boundary")?,
        )?;
        handle
            .send_attached(response.id, event_cursor, snapshot, Some(attachment), sink)
            .await
    }
}

impl SessionHandle {
    /// Start the provider before rendering. The response and watcher share one startup attempt,
    /// including when that attempt fails while the transcript is being prepared.
    pub(super) async fn send_attached(
        self: &Arc<Self>,
        id: u64,
        event_cursor: crate::protocol::input::EventCursor<uuid::Uuid>,
        snapshot: impl serde::Serialize,
        attachment: Option<&Value>,
        sink: &MessageSender,
    ) -> Result<()> {
        let Some(raw) = attachment else {
            sink.send_response(Response::success(id, snapshot)?).await?;
            return Ok(());
        };
        let request = Attachment::deserialize(raw)?;
        ensure!(
            !request.editor_instance_id.is_empty() && !request.request_id.is_empty(),
            "attachment identity is empty"
        );
        self.attach_editor(sink)?;
        let mut outcome = self
            .provider_startup_outcome()
            .await
            .context("session closed during provider startup")?;
        let request_id = request.request_id.clone();
        // The cursor must precede the earliest snapshot read. A later cursor can
        // acknowledge events that neither the snapshot nor the editor saw.
        let mut baseline = self.open_attachment(request, event_cursor)?;
        let ready = matches!(*outcome.borrow(), Some(Ok(())));
        baseline.execution_ready = ready;
        let reply = Attached {
            snapshot,
            attachment: baseline,
        };
        sink.send_response(Response::success(id, reply)?).await?;
        if ready {
            return Ok(());
        }
        let session = self.services.view.session_id().to_owned();
        let runtime_epoch = self.services.view.runtime_epoch().to_owned();
        let sink = sink.for_events();
        // The startup watch closes with the session. Never reopen it on behalf of this view.
        tokio::spawn(async move {
            let result = match outcome.wait_for(Option::is_some).await {
                Ok(result) => result.clone(),
                Err(_) => return,
            };
            let Some(result) = result else { return };
            let payload = serde_json::json!({
                "runtime_epoch": runtime_epoch,
                "request_id": request_id,
                "execution_ready": result.is_ok(),
                "error": result.err().map(|error| error.to_string()),
            });
            if let Ok(event) = SessionEvent::new(
                session,
                forge_protocol::contract::SessionEventName::SessionReadiness,
                payload,
            ) {
                let _ = sink.send_event(event).await;
            }
        });
        Ok(())
    }

    fn open_attachment(
        &self,
        request: Attachment,
        event_cursor: crate::protocol::input::EventCursor<uuid::Uuid>,
    ) -> Result<Baseline> {
        let view = &self.services.view;
        let mut prepared = None;
        // Ordinary streaming is merged at installation. Only saved-history changes require
        // another read. Confirm the session is open before each attempt.
        loop {
            ensure!(
                !self.input_stopping.load(Ordering::Acquire),
                "session is closing"
            );
            let started = std::time::Instant::now();
            let mut timeline = view.timeline
                .lock()
                .map_err(|_| crate::HarnessError::Poisoned("session timeline lock poisoned"))?;
            let wait_ms = started.elapsed().as_secs_f64() * 1000.0;
            let held = std::time::Instant::now();
            if let Some(capture) = timeline.history_to_load(
                &request.width,
                request.viewport_rows,
                prepared.as_ref(),
            ) {
                drop(timeline);
                tracing::info!(
                    event_name = "startup.presentation_lock",
                    phase = "capture",
                    session_id = view.session_id(),
                    wait_ms,
                    hold_ms = held.elapsed().as_secs_f64() * 1000.0
                );
                let history = crate::history::ReadStore::current(&view.data_root)?;
                prepared = Some(capture.read(&history)?);
                continue;
            }
            let input = self.sync_pending_input(&mut timeline)?;
            let document = timeline.open_prepared_attachment(
                request.document_id,
                request.view_id,
                request.width,
                request.viewport_rows,
                prepared,
            )?;
            drop(timeline);
            tracing::info!(
                event_name = "startup.presentation_lock",
                phase = "install",
                session_id = view.session_id(),
                wait_ms,
                hold_ms = held.elapsed().as_secs_f64() * 1000.0
            );
            return Ok(Baseline {
                request_id: request.request_id,
                event_cursor,
                input,
                document,
                execution_ready: false,
            });
        }
    }

    /// Call under the document lock so a concurrent sync cannot overwrite newer queue state.
    pub(super) fn sync_pending_input(
        &self,
        timeline: &mut crate::session::timeline::SessionTimeline,
    ) -> Result<crate::session::input::InputSnapshot> {
        let admitted = self.sender.admitted_prompts()?;
        let input = self.services.view.input.snapshot()?;
        let route = self.automatic_prompt_status_route()?;
        let steering = self
            .parent_input
            .capture()
            .filter(crate::session::provider::SteeringTarget::is_open);
        let exchange = steering
            .as_ref()
            .and_then(|target| target.exchange())
            .cloned();
        timeline.replace_pending_input(admitted, &input, route, exchange)?;
        Ok(input)
    }
}
