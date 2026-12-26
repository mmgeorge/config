//! Run an input directly for a test session without a server loop.

use super::*;

#[derive(serde::Serialize)]
struct ProviderErrorEvent {
    kind: &'static str,
    text: String,
}

impl Session {
    pub(in crate::session) async fn run_interaction(
        &mut self,
        input: ProviderInput,
        mode: PromptMode,
        admission: Option<ExchangeAdmission>,
    ) -> Result<(CommandReply, Vec<EditorUpdate>)> {
        let text = input.text();
        let result = self.run_local_prompt(text, mode, admission, input).await?;
        if mode == PromptMode::Chat && self.question_model.is_none() {
            self.advance_configured_plan_now(None)?;
        }
        Ok(result)
    }

    async fn run_local_prompt(
        &mut self,
        text: String,
        mode: PromptMode,
        admission: Option<ExchangeAdmission>,
        input: ProviderInput,
    ) -> Result<(CommandReply, Vec<EditorUpdate>)> {
        let (sink, updates) = updates::channel();
        let input_request = self.begin_local_turn(text, mode, admission, input, sink)?;
        let result = Box::pin(self.run_local_input(input_request, updates)).await?;
        match result.response {
            Ok(reply) => Ok((reply, result.event)),
            Err(error) => {
                crate::error::bail!("local input request failed: {error:?}")
            }
        }
    }

    /// Drive provider jobs until the turn finishes or pauses.
    pub(crate) async fn run_local_input(
        &mut self,
        mut request: InputRequest,
        updates: updates::SessionUpdateStream,
    ) -> Result<ExchangeResult> {
        use super::jobs::{ExchangeJobs, ExchangeProgress, ExchangeWake};
        let mut jobs = ExchangeJobs::new(updates, None);
        let mut waiting = None;
        jobs.accepts_changes = true;
        let mut forwarded = Vec::new();
        if self.provider_events.current().is_closed() {
            let previous = self.provider_events.current();
            while !previous.ready_for_replacement()? {
                match self.drain_session_events() {
                    Ok(events) => forwarded.extend(events),
                    Err(error)
                        if matches!(
                            error.kind(),
                            crate::error::HarnessError::ProviderError(provider_error)
                                if matches!(provider_error.as_ref(), ProviderError::Execution(_))
                        ) =>
                    {
                        forwarded.push(self.event(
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
            let registry = self.provider_threads();
            let events = registry
                .replace(&crate::session::provider::SessionId::from(
                    self.info.id.as_str(),
                ))
                .await?;
            self.provider_events.replace(events);
            self.view.session_cache.clear_configuration_uncertainty();
            self.clear_effective_capabilities()?;
        }
        loop {
            if !jobs.finished() {
                request.send_prompt();
            }
            jobs.start(true);
            let mut event = match jobs.next(Some(&mut request)).await {
                ExchangeWake::Update(update) => {
                    if let Some(sink) = self.event_sink.clone() {
                        match sink.send_wait(*update).await {
                            Ok(()) => continue,
                            Err(error) => ExchangeEvent::JobFailed(error.into()),
                        }
                    } else {
                        forwarded.push(update.editor_update(&self.info.id)?);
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
                self.update_input(&mut request, &mut waiting, event)?
            };
            match jobs.schedule(action)? {
                ExchangeProgress::Waiting => {}
                ExchangeProgress::Finished(mut result) => {
                    forwarded.append(&mut result.event);
                    result.event = forwarded;
                    return Ok(*result);
                }
                ExchangeProgress::Failed(error, _) => return Err(error),
            }
        }
    }
}
