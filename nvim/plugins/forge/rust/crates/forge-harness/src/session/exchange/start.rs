//! Open an exchange, send its first editor update and start the provider.

pub(in crate::session) mod approval_timeout;
pub(super) mod provider_prompt;
pub(super) mod question;
mod queued_input;
pub(in crate::session) mod resume;
mod task;

#[cfg(test)]
pub(super) mod tests;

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
    #[cfg(test)]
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
        crate::session::rollback_job::require_restore_recovered(session)?;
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
            #[cfg(test)]
            local_interaction: None,
            stop: None,
        })
    }
}

impl Opening<'_> {
    /// Check whether the caller already chose the exchange and provider input.
    fn is_staged(&self) -> bool {
        #[cfg(test)]
        if self.draft.local_interaction.is_some() {
            return true;
        }
        self.draft.prepared_prompt.is_some()
    }

    /// Decide whether question selection needs I/O.
    pub(crate) fn requires_question_catalog(&self, live: &Session) -> Result<bool> {
        if !self.is_question_message() && !live.view.questions.snapshot().required_pending() {
            return Ok(false);
        }
        Ok(question::read_question_model(live)?.model.is_some())
    }

    fn is_question_message(&self) -> bool {
        matches!(
            self.input.kind,
            InputKind::Question { .. } | InputKind::Clarification { .. }
        )
    }
}

/// Resume opening with the result of a catalog, editor write, checkpoint or thread open.
pub(in crate::session) enum OpeningStep {
    Begin,
    Models(provider_settings::ModelCatalogResult),
    Executor(task::EntrySettings, Option<Vec<provider::ProviderModel>>),
    Approved(task::EntrySettings),
    Admitted,
    EarlierBaseline(Result<checkpoints::CheckpointRecord>),
    EarlierClose(Result<checkpoint_settlement::FinalCheckpointResult>),
    Presented,
    Checkpoint(opening_checkpoint::OpeningCheckpoint),
    Thread(Arc<provider::threads::ThreadHandle>),
    Skipped(Result<(), PromptFailure>),
}

impl OpeningStep {
    fn load(job: impl Future<Output = Result<Self>> + Send + 'static) -> ExchangeAction {
        ExchangeAction::Run(ExchangeJob::Open(Box::pin(job)))
    }

    fn publish(self, updates: PendingUpdates) -> ExchangeAction {
        ExchangeAction::publish(updates, ExchangeStep::Open(self))
    }
}

/// Open the exchange in input order. A captured checkpoint still belongs to a stopped opening.
pub(super) fn advance_opening(
    session: &mut Session,
    request: &mut InputRequest,
    step: OpeningStep,
) -> Result<ExchangeAction> {
    use OpeningStep::*;
    let ended = request.ended();
    let opening = &mut request.opening()?;
    match step {
        EarlierBaseline(result) => {
            let exchange = opening.draft.closing_exchange.as_mut().context("closing exchange is missing")?;
            if let Err(error) = super::pending_close::save_pending_baseline(session, exchange, result) {
                finish_earlier_step(session, opening, Err(error))?;
            }
        }
        EarlierClose(result) => {
            let exchange = opening.draft.closing_exchange.as_mut().context("closing exchange is missing")?;
            let step = super::pending_close::save_closing_checkpoint(session, exchange, result, &mut opening.input.events);
            finish_earlier_step(session, opening, step)?;
        }
        Checkpoint(result) => {
            super::opening_checkpoint::save_opening_checkpoint(session, opening, result)?;
            if !ended {
                return prepare_provider_turn(session, opening);
            }
        }
        _ if ended => return Ok(ExchangeAction::Wait),
        Begin => return prepare_opening(session, opening),
        Models(catalog) => {
            apply_model_catalog(session, opening, catalog)?;
            return task::configure_task_entry(session, opening);
        }
        Executor(entry, models) => return task::configure_executor(session, opening, entry, models),
        Approved(entry) => return task::admit_task_entry(session, opening, entry),
        Admitted => {}
        Presented => {
            start_prepared_exchange(session, opening)?;
            return prepare_provider_turn(session, opening);
        }
        Thread(thread) => {
            provider_prompt::start_turn(session, request, thread)?;
            return Ok(ExchangeAction::Wait);
        }
        Skipped(response) => return Ok(ExchangeAction::Finish(Box::new(ExchangeResult {
            response,
            events: std::mem::take(&mut opening.input.events),
        }))),
    }
    if ended {
        return Ok(ExchangeAction::Wait);
    }
    close_earlier_exchanges(session, opening)
}

fn prepare_opening(session: &mut Session, opening: &mut Opening<'_>) -> Result<ExchangeAction> {
    if skip_finished_check_setup(session, opening)? {
        return Ok(OpeningStep::Skipped(Ok(())).publish(finish_without_turn(session)?));
    }
    if let Some(catalog) = unverified_model_catalog(session, opening)? {
        return Ok(OpeningStep::load(async move {
            Ok(OpeningStep::Models(catalog.run().await?))
        }));
    }
    task::configure_task_entry(session, opening)
}

fn admit_prompt(session: &mut Session, opening: &mut Opening<'_>) -> Result<ExchangeAction> {
    match admit_input(session, opening) {
        Ok(updates) => Ok(OpeningStep::Admitted.publish(updates)),
        Err(error) if matches!(error.kind(), crate::HarnessError::PromptRejectedError(_)) => {
            let refusal = PromptFailure::Refused(error.display_message());
            Ok(OpeningStep::Skipped(Err(refusal)).publish(finish_without_turn(session)?))
        }
        Err(error) => Err(error),
    }
}

/// Finish each interrupted exchange before the prompt takes ownership of the workspace.
fn close_earlier_exchanges(session: &mut Session, opening: &mut Opening<'_>) -> Result<ExchangeAction> {
    use pending_close::PendingClose;
    while let Some(step) = advance_earlier_close(session, opening)? {
        match step {
            PendingClose::Closed => continue,
            PendingClose::Baseline(capture) => return Ok(OpeningStep::load(async move {
                Ok(OpeningStep::EarlierBaseline(capture.finish().await))
            })),
            PendingClose::Capture(capture) => return Ok(OpeningStep::load(async move {
                Ok(OpeningStep::EarlierClose(capture.run().await))
            })),
        }
    }
    let events = std::mem::take(&mut opening.input.events);
    if events.is_empty() {
        start_prepared_exchange(session, opening)?;
        return prepare_provider_turn(session, opening);
    }
    Ok(OpeningStep::Presented.publish(PendingUpdates::from_events(events)))
}

fn prepare_provider_turn(session: &mut Session, opening: &mut Opening<'_>) -> Result<ExchangeAction> {
    if let Some(capture) = super::opening_checkpoint::opening_checkpoint(session, opening)? {
        return Ok(OpeningStep::load(async move {
            Ok(OpeningStep::Checkpoint(capture.run().await))
        }));
    }
    let thread = provider_prompt::prepare_thread_opening(session, opening.draft)?;
    Ok(OpeningStep::load(async move {
        Ok(OpeningStep::Thread(thread.run().await?))
    }))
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

/// Capture validated queued input and its attachments for the next turn.
pub(in crate::session) fn begin_queued_turn(
    session: &mut Session,
    message: crate::session::input::InputMessage,
    submission: Arc<crate::session::provider::submission::Submission>,
    attachments: Vec<crate::attachment::InputAttachment>,
    sink: updates::SessionUpdateSink,
    check_scope_id: Option<crate::session::provider::ExchangeId>,
) -> Result<InputRequest> {
    let turn = message.turn().cloned();
    let mut draft = ExchangeDraft::new(session, message.text)?;
    draft.turn = turn;
    draft.attachments = attachments;
    draft.input_submission = Some(submission);
    draft.check_scope_id = check_scope_id;
    Ok(InputRequest::new(Input::new(message.kind, sink), draft))
}

/// Skip the provider when a prompt only confirms that check setup is finished.
fn skip_finished_check_setup(session: &mut Session, opening: &Opening<'_>) -> Result<bool> {
    if opening.is_staged()
        || !matches!(&opening.input.kind, InputKind::User)
        || !crate::session::project_checks::plan_is_configuring_checks(session)?
        || session.view.questions.snapshot().required_pending()
    {
        return Ok(false);
    }
    session.view.cache_metadata(super::timeline_updates::snapshot_metadata(session))?;
    crate::session::project_checks::advance_configured_plan_now(session, None)
}

/// Load the catalog when the session's or the question's model is still unverified.
fn unverified_model_catalog(
    session: &mut Session,
    opening: &Opening<'_>,
) -> Result<Option<InheritedModelCatalog>> {
    if opening.is_staged()
        || session.new_session_model_verified && !opening.requires_question_catalog(session)?
    {
        return Ok(None);
    }
    crate::session::provider_settings::prepare_model_catalog(session).map(Some)
}

fn apply_model_catalog(
    session: &mut Session,
    opening: &mut Opening<'_>,
    catalog: provider_settings::ModelCatalogResult,
) -> Result<()> {
    if let Some(event) =
        crate::session::provider_settings::apply_inherited_model_settings(session, &catalog.inherited, catalog.models.as_deref())?
    {
        opening.input.events.push(event);
    }
    if opening.requires_question_catalog(session)? {
        opening.draft.question_catalog = Some(
            catalog
                .models
                .context("provider does not support model selection")?,
        );
    }
    Ok(())
}

/// Save the input's exchange and collect the updates that show it.
fn admit_input(session: &mut Session, opening: &mut Opening<'_>) -> Result<PendingUpdates> {
    if opening.draft.prepared_prompt.is_none() {
        opening.draft.prepared_prompt = Some(stage_input(session, opening)?);
    }
    let prepared = opening
        .draft
        .prepared_prompt
        .as_mut()
        .expect("prompt staged above");
    crate::session::pending_updates::pending_updates(session, std::mem::take(&mut prepared.updates))
}

/// Release an input that ends without a provider turn.
fn finish_without_turn(session: &mut Session) -> Result<PendingUpdates> {
    let patch = super::timeline_updates::reconcile_timeline(session)?;
    crate::session::pending_updates::pending_updates(session, vec![SessionUpdate::DocumentChanged(patch)])
}

fn stage_input(session: &mut Session, opening: &mut Opening<'_>) -> Result<PreparedPrompt> {
    let previous = std::mem::replace(
        &mut session.submitted_attachments,
        std::mem::take(&mut opening.draft.attachments),
    );
    let staged = queued_input::stage_queued_input(session, opening);
    opening.draft.attachments = std::mem::replace(&mut session.submitted_attachments, previous);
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
    session: &mut Session,
    opening: &mut Opening<'_>,
) -> Result<Option<pending_close::PendingClose>> {
    if opening.draft.closing_exchange.is_none() {
        opening.draft.closing_exchange = super::open_exchange::finalizing_exchange(session)?;
    }
    let Some(exchange) = opening.draft.closing_exchange.as_mut() else {
        return Ok(None);
    };
    let step = super::pending_close::advance_pending_close(session, exchange, &mut opening.input.events);
    finish_earlier_step(session, opening, step).map(Some)
}

/// Record a failed close in history so a later prompt can retry it.
fn finish_earlier_step(
    session: &mut Session,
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
                && let Err(cleanup) = super::pending_close::record_close_error(session, &mut earlier, &error)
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
    session: &mut Session,
    text: &str,
    mode: PromptMode,
    target: TurnTarget<'_>,
    input: ProviderInput,
    submission: Option<Arc<Submission>>,
) -> Result<PreparedPrompt> {
    let submission = match submission {
        Some(submission) => submission,
        None => session
            .submission_store
            .prepare(&crate::session::provider_request::provider_request(session, input.clone(), mode)?)?,
    };
    let opens_exchange = matches!(target, TurnTarget::Open(_));
    let (exchange, updates) = super::turn_input::admit_exchange(session, text, mode, target, &input, &submission)?;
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
fn start_prepared_exchange(session: &mut Session, opening: &mut Opening<'_>) -> Result<()> {
    if session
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
    if !opens_exchange && super::open_exchange::waiting_exchange_id(session) == Some(staged.exchange_id.as_str()) {
        return Ok(());
    }
    let exchange = super::open_exchange::live_exchange(session, staged.exchange_id.as_str())?
        .context("the opened exchange is missing")?;
    if opens_exchange {
        return super::open_exchange::start_exchange(session, &exchange, session.clock.now_ms());
    }
    super::open_exchange::reopen_exchange(session, &exchange)
}
