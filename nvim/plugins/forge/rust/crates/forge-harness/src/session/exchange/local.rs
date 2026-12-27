//! Run an input directly for a test session without a server loop.

use super::*;

#[derive(serde::Serialize)]
struct ProviderErrorEvent {
    kind: &'static str,
    text: String,
}

pub(in crate::session) async fn run_interaction(
    session: &mut Session,
    input: ProviderInput,
    mode: PromptMode,
    admission: Option<ExchangeAdmission>,
) -> Result<Vec<EditorUpdate>> {
    let text = input.text();
    let result = run_local_prompt(session, text, mode, admission, input).await?;
    if mode == PromptMode::Chat && session.question_model.is_none() {
        crate::session::project_checks::advance_configured_plan_now(session, None)?;
    }
    Ok(result)
}

async fn run_local_prompt(
    session: &mut Session,
    text: String,
    mode: PromptMode,
    admission: Option<ExchangeAdmission>,
    input: ProviderInput,
) -> Result<Vec<EditorUpdate>> {
    let (sink, updates) = updates::channel();
    let input_request = super::start::tests::begin_local_turn(session, text, mode, admission, input, sink)?;
    let result = Box::pin(run_local_input(session, input_request, updates)).await?;
    match result.response {
        Ok(()) => Ok(result.events),
        Err(error) => {
            crate::error::bail!("local input request failed: {error:?}")
        }
    }
}

/// Drive provider jobs until the turn finishes or pauses.
pub(in crate::session) async fn run_local_input(
    session: &mut Session,
    mut request: InputRequest,
    updates: updates::SessionUpdateStream,
) -> Result<ExchangeResult> {
    use super::jobs::{ExchangeJobs, ExchangeProgress, ExchangeWake};
    let mut jobs = ExchangeJobs::new(updates, None);
    jobs.can_advance = true;
    let mut forwarded = Vec::new();
    if session.provider_events.current().is_closed() {
        let previous = session.provider_events.current();
        while !previous.ready_for_replacement()? {
            match crate::session::provider_events::drain_session_events(session) {
                Ok(events) => forwarded.extend(events),
                Err(error)
                    if matches!(
                        error.kind(),
                        crate::error::HarnessError::ProviderError(provider_error)
                            if matches!(provider_error.as_ref(), ProviderError::Execution(_))
                    ) =>
                {
                    forwarded.push(session.event(
                        forge_protocol::contract::SessionEventName::ProviderEvent,
                        ProviderErrorEvent {
                            kind: "error",
                            text: format!(
                                "Session event stream failed: {}",
                                error.display_message()
                            ),
                        },
                    )?);
                }
                Err(error) => return Err(error),
            }
        }
        let registry = session.provider_threads();
        let events = registry
            .replace(&crate::session::provider::SessionId::from(
                session.info.id.as_str(),
            ))
            .await?;
        session.provider_events.replace(events);
        session.view.session_cache.clear_configuration_uncertainty();
        crate::session::provider_events::clear_effective_capabilities(session)?;
    }
    loop {
        if !jobs.finished() {
            request.send_prompt();
        }
        jobs.start(true);
        let mut event = match jobs.next(Some(&mut request)).await {
            ExchangeWake::Update(update) => {
                if let Some(sink) = session.event_sink.clone() {
                    match sink.send_wait(*update).await {
                        Ok(()) => continue,
                        Err(error) => ExchangeEvent::JobFailed(error.into()),
                    }
                } else {
                    forwarded.push(update.editor_update(&session.info.id)?);
                    continue;
                }
            }
            ExchangeWake::Event(event) => *event,
        };
        event.send_events(|events| {
            forwarded.extend(events);
            Ok(())
        });
        let action = if jobs.finished() {
            ExchangeAction::Wait
        } else {
            session.update_input(&mut request, event)?
        };
        match jobs.schedule(action) {
            ExchangeProgress::Waiting => {}
            ExchangeProgress::Finished(mut result) => {
                forwarded.append(&mut result.events);
                result.events = forwarded;
                return Ok(*result);
            }
            ExchangeProgress::Failed(error, _) => return Err(error),
        }
    }
}
