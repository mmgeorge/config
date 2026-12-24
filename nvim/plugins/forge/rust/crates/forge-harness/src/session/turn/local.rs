//! Drive the owned foreground lifecycle for result-oriented session state callers.

use super::*;

impl Session {
    pub(in crate::session) async fn run_local_turn(
        &mut self,
        text: String,
        mode: PromptMode,
        admission: Option<ExchangeAdmission>,
        input: ProviderInput,
    ) -> Result<(CommandReply, Vec<SessionEvent>)> {
        let (sink, updates) = updates::channel();
        let foreground = self.begin_local_turn(text, mode, admission, input, sink)?;
        let result = Box::pin(self.drive_local_foreground(foreground, updates)).await?;
        match result.response {
            Ok(reply) => Ok((reply, result.event)),
            Err(error) => {
                crate::error::bail!("local foreground dispatch failed: {error:?}")
            }
        }
    }

    /// Drive provider jobs until the turn finishes or pauses.
    pub(crate) async fn drive_local_foreground(
        &mut self,
        mut foreground: ForegroundTurn,
        mut updates: updates::SessionUpdateStream,
    ) -> Result<ForegroundResult> {
        let mut jobs: tokio::task::JoinSet<(bool, Result<ForegroundSignal>)> =
            tokio::task::JoinSet::new();
        let mut publications = std::collections::VecDeque::new();
        let mut publication_active = false;
        let mut drain = false;
        let mut forwarded = Vec::new();
        let mut update_open = true;
        let mut deferred_failure = None;
        if self.observer.session_events().is_closed() {
            let previous = self.observer.session_events();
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
                                    "Session observation failed: {}",
                                    error.display_message()
                                ),
                            },
                        )?);
                    }
                    Err(error) => return Err(error),
                }
            }
            let registry = self.provider_threads();
            let observer = registry
                .replace(&crate::session::provider::SessionId::from(self.info.id.as_str()))
                .await?;
            self.observer.replace_session_events(observer);
            self.observer.session_cache.clear_configuration_uncertainty();
            self.clear_effective_capabilities()?;
        }
        loop {
            // This standalone driver holds exclusive session state ownership; the previous
            // reducer step is its command/effect boundary, with no service command queue.
            foreground.authorize_submission();
            let (signal, completed_publication) = if let Some(error) = deferred_failure.take() {
                (ForegroundSignal::JobFailed(error), false)
            } else if drain && jobs.is_empty() && publications.is_empty() {
                drain = false;
                (ForegroundSignal::PublicationDrained, false)
            } else {
                tokio::select! {
                    biased;
                    update = updates.recv(), if update_open => {
                        match update? {
                            Some(update) => {
                                if let Some(sink) = self.event_sink.clone() {
                                    if let Err(error) = sink.send_wait(update).await {
                                        deferred_failure = Some(error.into());
                                    }
                                    continue;
                                }
                                forwarded.push(updates::encode_session_event(&self.info.id, &update)?);
                            }
                            None => update_open = false,
                        }
                        continue;
                    }
                    signal = foreground.next() => (signal.unwrap_or_else(ForegroundSignal::JobFailed), false),
                    result = jobs.join_next(), if !jobs.is_empty() => match result {
                        Some(Ok((publication, result))) => (result.unwrap_or_else(ForegroundSignal::JobFailed), publication),
                        Some(Err(error)) => (ForegroundSignal::JobFailed(crate::HarnessError::from(error).context("foreground effect task failed")), false),
                        None => (ForegroundSignal::JobFailed(crate::error::HarnessError::Rejected("foreground effect task disappeared".to_owned())), false),
                    }
                }
            };
            let signal = match signal {
                ForegroundSignal::Publish(kind, events) => {
                    forwarded.extend(events);
                    kind.published(Ok(()))
                }
                signal => signal,
            };
            let sink = foreground.publication_sink()?;
            let action = self.with_publication_sink(&sink, |live| match live
                .step_foreground(&mut foreground, signal)
            {
                Ok(action) => Ok(action),
                Err(error) => live.fail_turn(&mut foreground, error),
            })?;
            if completed_publication {
                publication_active = false;
                if let Some(job) = publications.pop_front() {
                    publication_active = true;
                    jobs.spawn(local_foreground_job(job, true));
                }
            }
            match action {
                ForegroundAction::Wait => {}
                ForegroundAction::WaitForPublicationDrain => drain = true,
                action @ (ForegroundAction::Run(_)
                | ForegroundAction::RunCleanup(_)) => {
                    let job = match action {
                        ForegroundAction::Run(job) => job,
                        ForegroundAction::RunCleanup(job) => {
                            drain = false;
                            job
                        }
                        _ => unreachable!(),
                    };
                    let publication = job.is_publication();
                    if publication && publication_active {
                        publications.push_back(job);
                    } else {
                        publication_active |= publication;
                        jobs.spawn(local_foreground_job(job, publication));
                    }
                }
                ForegroundAction::Finish => {
                    crate::error::ensure!(
                        jobs.is_empty() && publications.is_empty(),
                        "foreground effects remain pending"
                    );
                    let mut result = foreground.into_result()?;
                    forwarded.append(&mut result.event);
                    result.event = forwarded;
                    return Ok(result);
                }
                ForegroundAction::FinishFailure(error, _) => {
                    crate::error::ensure!(
                        jobs.is_empty() && publications.is_empty(),
                        "foreground failure still has pending effects"
                    );
                    return Err(error);
                }
            }
        }
    }
}

async fn local_foreground_job(
    job: ForegroundJob,
    publication: bool,
) -> (bool, Result<ForegroundSignal>) {
    (publication, job.run().await)
}
