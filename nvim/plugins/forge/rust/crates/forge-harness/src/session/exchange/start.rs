//! Open an exchange, send its first editor update and start the provider.

mod approval_timeout;
mod provider_prompt;
mod question;
mod queued_input;
mod resume;
mod task;

#[cfg(test)]
mod tests;

use super::*;
use crate::session::{input::InputKind, provider::submission::Submission};
pub(crate) use question::QuestionDiscussion;
pub(crate) use task::PlanningContext;

/// The exchange an input is opening, until its provider turn starts.
pub(crate) struct ExchangeDraft {
    text: String,
    /// Transfer the queued submission to the staged turn.
    pub(super) input_submission: Option<Arc<Submission>>,
    attachments: Vec<crate::attachment::InputAttachment>,
    check_scope_id: Option<crate::session::provider::ExchangeId>,
    /// Typed Harness input of a queued Harness message; `text` is then only its label.
    turn: Option<forge_provider_api::forge::TurnInput>,
    executor_model: Option<crate::settings::ValidatedModelSelection>,
    pub(super) closing_exchange: Option<Arc<Exchange>>,
    question_catalog: Option<Vec<crate::session::provider::ProviderModel>>,
    pub(super) prepared_prompt: Option<PreparedPrompt>,
    local_interaction: Option<(PromptMode, Option<ExchangeAdmission>, ProviderInput)>,
    /// A stop that arrived before the turn started.
    pub(super) stop: Option<RequestedStop>,
}

/// The state an opening step reads and changes.
pub(in crate::session) struct Opening<'a> {
    pub(super) input: &'a mut Input,
    pub(super) draft: &'a mut ExchangeDraft,
}

impl ExchangeDraft {
    pub(in crate::session) fn new(session: &Session, text: String) -> Result<Self> {
        session.require_restore_recovered()?;
        Ok(Self {
            text,
            input_submission: None,
            attachments: Vec::new(),
            check_scope_id: None,
            turn: None,
            executor_model: None,
            closing_exchange: None,
            question_catalog: None,
            prepared_prompt: None,
            local_interaction: None,
            stop: None,
        })
    }
}

impl SessionChanges {
    async fn open<T: Send + 'static>(
        &self,
        change: impl FnOnce(&mut Session, &mut Opening<'_>) -> Result<T> + Send + 'static,
    ) -> Result<T> {
        self.apply(move |session, request| change(session, &mut request.opening()?))
            .await
    }

    /// Save a captured checkpoint even if Stop arrived during the capture.
    async fn save_opening<T: Send + 'static>(
        &self,
        change: impl FnOnce(&mut Session, &mut Opening<'_>) -> Result<T> + Send + 'static,
    ) -> Result<T> {
        self.save(move |session, request| change(session, &mut request.opening()?))
            .await
    }
}

impl Opening<'_> {
    /// Check whether the caller already chose the exchange and provider input.
    fn is_staged(&self) -> bool {
        self.draft.prepared_prompt.is_some() || self.draft.local_interaction.is_some()
    }

    /// Decide whether question selection needs I/O.
    pub(crate) fn requires_question_catalog(&self, live: &Session) -> Result<bool> {
        if !self.is_question_message() && !live.view.questions.snapshot().required_pending() {
            return Ok(false);
        }
        Ok(live.read_question_model()?.model.is_some())
    }

    fn is_question_message(&self) -> bool {
        matches!(
            self.input.kind,
            InputKind::Question { .. } | InputKind::Clarification { .. }
        )
    }
}

/// Open an exchange for the input and leave its provider turn ready to send.
///
/// An input that needs no provider turn leaves its result on the request instead.
pub(super) async fn open_exchange(session: &SessionChanges) -> Result<()> {
    let skipped = session
        .open(|session, opening| session.skip_finished_check_setup(opening))
        .await?;
    if let Some(snapshot) = skipped {
        return reply_without_turn(session, Ok(snapshot)).await;
    }
    verify_models(session).await?;
    task::configure_task_entry(session).await?;

    let opening = match session
        .open(|session, opening| session.admit_input(opening))
        .await
    {
        // No turn ran. Return the refusal without restarting the provider.
        Err(error) if matches!(error.kind(), crate::HarnessError::PromptRejectedError(_)) => {
            return reply_without_turn(session, Err(error)).await;
        }
        opening => opening?,
    };
    session.send(opening).await?;
    close_earlier_exchanges(session).await?;
    send_opening_events(session).await?;

    session
        .open(|session, opening| session.start_prepared_exchange(opening))
        .await?;
    while let Some(capture) = session
        .open(|session, opening| session.opening_checkpoint(opening))
        .await?
    {
        let checkpoint = capture.run().await;
        session
            .save_opening(move |session, opening| {
                session.save_opening_checkpoint(opening, checkpoint)
            })
            .await?;
    }

    let opening = session
        .open(|session, opening| session.prepare_thread_opening(opening.draft))
        .await?;
    let thread = opening.run().await?;
    session
        .apply(move |session, request| session.start_turn(request, thread))
        .await
}

async fn verify_models(session: &SessionChanges) -> Result<()> {
    let catalog = session
        .open(|session, opening| session.unverified_model_catalog(opening))
        .await?;
    let Some(catalog) = catalog else {
        return Ok(());
    };
    let catalog = catalog.run().await?;
    session
        .open(move |session, opening| session.apply_model_catalog(opening, catalog))
        .await
}

/// Finish every exchange that an interruption or a failed checkpoint left open.
async fn close_earlier_exchanges(session: &SessionChanges) -> Result<()> {
    use pending_close::PendingClose;
    while let Some(step) = session
        .open(|session, opening| session.advance_earlier_close(opening))
        .await?
    {
        match step {
            PendingClose::Closed => {}
            PendingClose::Baseline(capture) => {
                let checkpoint = capture.finish().await;
                session
                    .save_opening(move |session, opening| {
                        let exchange = opening
                            .draft
                            .closing_exchange
                            .as_mut()
                            .context("closing exchange is missing")?;
                        session
                            .save_pending_baseline(exchange, checkpoint)
                            .or_else(|error| {
                                session.finish_earlier_step(opening, Err(error)).map(drop)
                            })
                    })
                    .await?;
            }
            PendingClose::Capture(capture) => {
                let checkpoint = capture.run().await;
                session
                    .save_opening(move |session, opening| {
                        let exchange = opening
                            .draft
                            .closing_exchange
                            .as_mut()
                            .context("closing exchange is missing")?;
                        let step = session.save_closing_checkpoint(
                            exchange,
                            checkpoint,
                            &mut opening.input.events,
                        );
                        session.finish_earlier_step(opening, step).map(drop)
                    })
                    .await?;
            }
        }
    }
    Ok(())
}

async fn send_opening_events(session: &SessionChanges) -> Result<()> {
    let events = session
        .apply(|_, request| Ok(std::mem::take(&mut request.input.events)))
        .await?;
    session.send(PendingUpdates::from_events(events)).await
}

async fn reply_without_turn(session: &SessionChanges, result: Result<CommandReply>) -> Result<()> {
    let (result, updates) = session
        .apply(move |session, _| Ok((result, session.finish_without_turn()?)))
        .await?;
    session.send(updates).await?;
    let response = result
        .map_err(|error| ProtocolError::new(error.request_failure_code(), error.display_message()));
    session
        .apply(move |_, request| {
            let event = std::mem::take(&mut request.input.events);
            request.ending = Some(InputEnding::Reply(Box::new(ExchangeResult {
                response,
                event,
            })));
            Ok(())
        })
        .await
}

/// A prompt whose exchange is saved and shown, ready to start its provider turn.
pub(crate) struct PreparedPrompt {
    pub(crate) exchange_id: forge_provider_api::ExchangeId,
    pub(crate) opens_exchange: bool,
    pub(crate) mode: PromptMode,
    pub(crate) input: ProviderInput,
    pub(crate) submission: Arc<crate::session::provider::submission::Submission>,
    resumed_user_steer: bool,
    thread: Option<Arc<crate::session::provider::threads::ThreadHandle>>,
    /// Keep task model settings on this invocation without changing session defaults.
    executor_model: Option<crate::settings::ValidatedModelSelection>,
    pub(crate) updates: Vec<SessionUpdate>,
}

impl Session {
    /// Capture validated queued input and its attachments for the next turn.
    pub(crate) fn begin_queued_turn(
        &mut self,
        message: crate::session::input::InputMessage,
        submission: Arc<crate::session::provider::submission::Submission>,
        attachments: Vec<crate::attachment::InputAttachment>,
        sink: updates::SessionUpdateSink,
        check_scope_id: Option<crate::session::provider::ExchangeId>,
    ) -> Result<InputRequest> {
        let turn = message.turn().cloned();
        let mut draft = ExchangeDraft::new(self, message.text)?;
        draft.turn = turn;
        draft.attachments = attachments;
        draft.input_submission = Some(submission);
        draft.check_scope_id = check_scope_id;
        Ok(InputRequest::new(Input::new(message.kind, sink), draft))
    }

    /// Preserve the mode, input and exchange selected by the local command.
    #[cfg(test)]
    pub(in crate::session) fn begin_local_turn(
        &mut self,
        text: String,
        mode: PromptMode,
        display: Option<ExchangeAdmission>,
        input: ProviderInput,
        sink: updates::SessionUpdateSink,
    ) -> Result<InputRequest> {
        let mut input_state = Input::new(Default::default(), sink);
        let mut draft = ExchangeDraft::new(self, text)?;
        draft.local_interaction = Some((mode, display, input));
        if matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion) {
            let task = self
                .tasks
                .current()?
                .context("planning requires an active task")?;
            input_state.planning = self.planning_context(&task, mode)?;
        }
        Ok(InputRequest::new(input_state, draft))
    }

    /// Skip the provider when a prompt only confirms that check setup is finished.
    fn skip_finished_check_setup(&mut self, opening: &Opening<'_>) -> Result<Option<CommandReply>> {
        if opening.is_staged()
            || !matches!(&opening.input.kind, InputKind::User)
            || !self.plan_is_configuring_checks()?
            || self.view.questions.snapshot().required_pending()
        {
            return Ok(None);
        }
        let snapshot = CommandReply::snapshot(self.snapshot()?);
        Ok(self.advance_configured_plan_now(None)?.then_some(snapshot))
    }

    /// Load the catalog when the session's or the question's model is still unverified.
    fn unverified_model_catalog(
        &mut self,
        opening: &Opening<'_>,
    ) -> Result<Option<InheritedModelCatalog>> {
        if opening.is_staged()
            || self.new_session_model_verified && !opening.requires_question_catalog(self)?
        {
            return Ok(None);
        }
        self.prepare_model_catalog().map(Some)
    }

    fn apply_model_catalog(
        &mut self,
        opening: &mut Opening<'_>,
        catalog: provider_settings::ModelCatalogResult,
    ) -> Result<()> {
        if let Some(event) =
            self.apply_inherited_model_settings(&catalog.inherited, catalog.models.as_deref())?
        {
            opening.input.events.push(event);
        }
        if opening.requires_question_catalog(self)? {
            opening.draft.question_catalog = Some(
                catalog
                    .models
                    .context("provider does not support model selection")?,
            );
        }
        Ok(())
    }

    /// Save the input's exchange and collect the updates that show it.
    fn admit_input(&mut self, opening: &mut Opening<'_>) -> Result<PendingUpdates> {
        if opening.draft.prepared_prompt.is_none() {
            opening.draft.prepared_prompt = Some(self.stage_input(opening)?);
        }
        let prepared = opening
            .draft
            .prepared_prompt
            .as_mut()
            .expect("prompt staged above");
        self.pending_updates(std::mem::take(&mut prepared.updates))
    }

    /// Release an input that ends without a provider turn.
    fn finish_without_turn(&mut self) -> Result<PendingUpdates> {
        let patch = self.reconcile_timeline()?;
        self.pending_updates(vec![SessionUpdate::DocumentChanged(patch)])
    }

    fn stage_input(&mut self, opening: &mut Opening<'_>) -> Result<PreparedPrompt> {
        let previous = std::mem::replace(
            &mut self.submitted_attachments,
            std::mem::take(&mut opening.draft.attachments),
        );
        let staged = if let Some((mode, display, input)) = opening.draft.local_interaction.take() {
            self.stage_turn(
                &opening.draft.text,
                mode,
                display
                    .as_ref()
                    .map_or(TurnTarget::Current, TurnTarget::Open),
                input,
                opening.draft.input_submission.take(),
            )
        } else {
            self.stage_queued_input(opening)
        };
        opening.draft.attachments = std::mem::replace(&mut self.submitted_attachments, previous);
        let mut staged = staged?;
        if !opening.draft.attachments.is_empty() {
            staged.input = staged
                .input
                .with_attachments(std::mem::take(&mut opening.draft.attachments));
        }
        staged.executor_model = opening.draft.executor_model.take();
        Ok(staged)
    }

    /// Advance the oldest unfinished exchange. Return `None` once none remains.
    fn advance_earlier_close(
        &mut self,
        opening: &mut Opening<'_>,
    ) -> Result<Option<pending_close::PendingClose>> {
        if opening.draft.closing_exchange.is_none() {
            opening.draft.closing_exchange = self.finalizing_exchange()?;
        }
        let Some(exchange) = opening.draft.closing_exchange.as_mut() else {
            return Ok(None);
        };
        let step = self.advance_pending_close(exchange, &mut opening.input.events);
        self.finish_earlier_step(opening, step).map(Some)
    }

    /// Record a failed close in history so a later prompt can retry it.
    fn finish_earlier_step(
        &mut self,
        opening: &mut Opening<'_>,
        step: Result<pending_close::PendingClose>,
    ) -> Result<pending_close::PendingClose> {
        match step {
            Ok(step) => {
                if matches!(step, pending_close::PendingClose::Closed) {
                    opening.draft.closing_exchange = None;
                }
                Ok(step)
            }
            Err(error) => {
                if let Some(mut earlier) = opening.draft.closing_exchange.take()
                    && let Err(cleanup) = self.record_close_error(&mut earlier, &error)
                {
                    return Err(error.with_secondary(
                        cleanup.context("could not record exchange close failure"),
                    ));
                }
                Err(error)
            }
        }
    }

    /// Bind one native submission to its exchange before provider setup starts.
    pub(in crate::session) fn stage_turn(
        &mut self,
        text: &str,
        mode: PromptMode,
        target: TurnTarget<'_>,
        input: ProviderInput,
        submission: Option<Arc<Submission>>,
    ) -> Result<PreparedPrompt> {
        let submission = match submission {
            Some(submission) => submission,
            None => self
                .submission_store
                .prepare(&self.provider_request(input.clone(), mode)?)?,
        };
        let opens_exchange = matches!(target, TurnTarget::Open(_));
        let (exchange, updates) = self.admit_exchange(text, mode, target, &input, &submission)?;
        Ok(PreparedPrompt {
            exchange_id: exchange.id.as_str().into(),
            opens_exchange,
            mode,
            input,
            submission,
            resumed_user_steer: false,
            thread: None,
            executor_model: None,
            updates,
        })
    }

    /// Open the exchange after the preceding exchange has finished.
    fn start_prepared_exchange(&mut self, opening: &mut Opening<'_>) -> Result<()> {
        if self
            .turn_cancellation
            .submission_flag()
            .load(Ordering::Acquire)
        {
            return Err(TurnCancelledError.into());
        }
        let staged = opening
            .draft
            .prepared_prompt
            .as_mut()
            .context("staged turn is missing")?;
        let opens_exchange = std::mem::take(&mut staged.opens_exchange);
        if !opens_exchange && self.waiting_exchange_id() == Some(staged.exchange_id.as_str()) {
            return Ok(());
        }
        let exchange = self
            .live_exchange(staged.exchange_id.as_str())?
            .context("the opened exchange is missing")?;
        if opens_exchange {
            return self.start_exchange(&exchange, self.clock.now_ms());
        }
        self.reopen_exchange(&exchange)
    }
}
