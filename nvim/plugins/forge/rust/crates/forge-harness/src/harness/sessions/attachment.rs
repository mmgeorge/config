//! Attach one editor view to the live controller and its original provider startup.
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
    publication: crate::session::publication::LivePublication,
    input: crate::session::input::InputSnapshot,
    document: crate::session::presentation::session::PresentationOpen,
    execution_ready: bool,
}

impl HarnessHost {
    /// Attach the first session after its controller has been registered.
    pub async fn attach_initial(
        &self,
        session: &str,
        response: Response,
        attachment: &Value,
        sink: &MessageSender,
    ) -> Result<()> {
        let registry = self.registry().await?;
        let controller = registry.owner(session).await?;
        let mut snapshot = response
            .decode_result::<Value>()?
            .context("missing initial session")?;
        let publication = serde_json::from_value(
            snapshot
                .as_object_mut()
                .and_then(|fields| fields.remove("opening_publication"))
                .context("missing session opening boundary")?,
        )?;
        controller
            .send_attached(response.id, publication, snapshot, Some(attachment), sink)
            .await
    }
}

impl SessionControl {
    /// Start the provider before rendering. The response and watcher share one startup attempt,
    /// including when that attempt fails while the transcript is being prepared.
    pub(super) async fn send_attached(
        self: &Arc<Self>,
        id: u64,
        publication: crate::session::publication::LivePublication,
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
        let mut outcome = self
            .provider_startup_outcome(sink)
            .await
            .context("provider startup owner is closing")?;
        let request_id = request.request_id.clone();
        // The cursor must precede the earliest snapshot read. A later cursor can
        // acknowledge notifications that neither the snapshot nor the editor saw.
        let mut baseline = self.open_attachment(request, publication)?;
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
        let session = self.observer.session_id().to_owned();
        let runtime_epoch = self.observer.runtime_epoch().to_owned();
        let sink = sink.clone();
        // The watch closes with the owner. Never start another provider on behalf of this view.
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
        publication: crate::session::publication::LivePublication,
    ) -> Result<Baseline> {
        let mut prepared = None;
        // Ordinary streaming is merged at installation. Only saved-history changes require
        // another read. Check owner admission before each attempt.
        loop {
            ensure!(
                !self.input_stopping.load(Ordering::Acquire),
                "session owner is closing"
            );
            let started = std::time::Instant::now();
            let mut presentation = self
                .presentation
                .lock()
                .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?;
            let wait_ms = started.elapsed().as_secs_f64() * 1000.0;
            let held = std::time::Instant::now();
            if let Some(capture) = presentation.history_to_load(
                &request.width,
                request.viewport_rows,
                prepared.as_ref(),
            ) {
                drop(presentation);
                tracing::info!(
                    event_name = "startup.presentation_lock",
                    phase = "capture",
                    session_id = self.observer.session_id(),
                    wait_ms,
                    hold_ms = held.elapsed().as_secs_f64() * 1000.0
                );
                let history = crate::history::HistoryReader::current(&self.data_root)?;
                prepared = Some(capture.read(&history)?);
                continue;
            }
            let input = self.project_input(&mut presentation)?;
            let document = presentation.open_prepared_attachment(
                request.document_id,
                request.view_id,
                request.width,
                request.viewport_rows,
                prepared,
            )?;
            drop(presentation);
            tracing::info!(
                event_name = "startup.presentation_lock",
                phase = "install",
                session_id = self.observer.session_id(),
                wait_ms,
                hold_ms = held.elapsed().as_secs_f64() * 1000.0
            );
            return Ok(Baseline {
                request_id: request.request_id,
                publication,
                input,
                document,
                execution_ready: false,
            });
        }
    }

    /// Call under the document lock so a concurrent sync cannot overwrite newer queue state.
    pub(super) fn project_input(
        &self,
        presentation: &mut crate::session::presentation::session::SessionPresentation,
    ) -> Result<crate::session::input::InputSnapshot> {
        let admitted = self.executor.admitted_prompts()?;
        let input = self.input.snapshot()?;
        let route = self.automatic_prompt_status_route()?;
        let steering = self
            .parent_input
            .capture()
            .filter(crate::session::provider::SteeringTarget::is_open);
        let exchange = steering
            .as_ref()
            .and_then(|target| target.exchange())
            .cloned();
        presentation.replace_pending_input(admitted, &input, route, exchange)?;
        Ok(input)
    }
}
