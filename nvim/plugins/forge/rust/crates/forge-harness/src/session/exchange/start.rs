//! Open an exchange, send its first editor update and start the provider.

mod approval_timeout;
mod provider_prompt;
mod question;
mod queued_input;
mod resume;
mod task;

#[cfg(test)]
mod tests;

use crate::history::session_cache::RuntimeSnapshot;
use crate::session::{
    input::InputKind,
    provider::submission::Submission,
};
use crate::task::WorkflowSnapshot;
use super::*;
pub(crate) use question::QuestionDiscussion;
pub(crate) use task::PlanningContext;

/// Describe what the session is waiting for during turn startup.
pub(super) enum StartStep {
    Begin,
    Waiting,
    Catalog,
    TaskCatalog,
    SendingUpdates,
    OpeningCheckpoint,
    ClosingExchange,
    OpeningThread,
    SendingOpening,
    Prepared,
}

struct PendingStop {
    reason: StopReason,
    status: StopStatus,
}

#[derive(Clone, Copy, Eq, PartialEq)]
pub(super) enum StopStatus {
    Pending,
    Confirmed,
    Failed,
}

/// Keep the input and the snapshot needed to undo an interrupted start.
pub(crate) struct InputStart {
    pub(crate) sink: Option<updates::SessionUpdateSink>,
    pub(crate) submission: Option<PromptRollback>,
    /// Transfer the queued submission to the staged turn.
    pub(in crate::session) input_submission: Option<Arc<Submission>>,
    pub(crate) text: String,
    attachments: Vec<crate::attachment::InputAttachment>,
    pub(crate) kind: InputKind,
    check_scope_id: Option<crate::session::provider::ExchangeId>,
    /// Typed Harness input of a queued Harness message; `text` is then only its label.
    turn: Option<forge_provider_api::forge::TurnInput>,
    plan_snapshot: Option<CommandReply>,
    command_response: Option<Result<CommandReply, ProtocolError>>,
    opening_sent: bool,
    task_entry_settings: Option<(
        crate::task::TaskPermit,
        crate::task::ExecutionEntry,
    )>,
    task_model_selection: Option<crate::settings::ValidatedModelSelection>,
    executor_model: Option<crate::settings::ValidatedModelSelection>,
    pub(super) closing_exchange: Option<Arc<Exchange>>,
    pub(crate) question_catalog: Option<Vec<crate::session::provider::ProviderModel>>,
    pub(crate) question_discussion: Option<QuestionDiscussion>,
    /// Send answers received during a discussion of a saved exchange question.
    pub(super) resume_when_answered: bool,
    pub(crate) planning: Option<PlanningContext>,
    pub(crate) reset_check_setup: bool,
    pub(crate) events: Vec<SessionEvent>,
    pub(crate) failure: Option<super::failure::ExchangeFailure>,
    pub(crate) prepared_prompt: Option<PreparedPrompt>,
    local_interaction: Option<(PromptMode, Option<ExchangeAdmission>, ProviderInput)>,
    pub(crate) engine: Option<Arc<crate::session::provider::threads::ThreadHandle>>,
    phase: StartStep,
    stop: Option<PendingStop>,
}

impl InputStart {
    /// Capture a typed prompt and rollback authority before releasing the session state.
    pub(in crate::session) fn begin(
        session: &mut Session,
        text: String,
        kind: InputKind,
        sink: updates::SessionUpdateSink,
    ) -> Result<Box<Self>> {
        session.require_restore_recovered()?;
        let submission = session.capture_prompt_rollback()?;
        Ok(Box::new(Self {
            sink: Some(sink),
            submission: Some(submission),
            input_submission: None,
            text,
            attachments: Vec::new(),
            kind,
            check_scope_id: None,
            turn: None,
            plan_snapshot: None,
            command_response: None,
            opening_sent: false,
            task_entry_settings: None,
            task_model_selection: None,
            executor_model: None,
            closing_exchange: None,
            question_catalog: None,
            question_discussion: None,
            resume_when_answered: false,
            planning: None,
            reset_check_setup: false,
            events: Vec::new(),
            prepared_prompt: None,
            local_interaction: None,
            engine: None,
            failure: None,
            phase: StartStep::Begin,
            stop: None,
        }))
    }

    /// Request the next startup step once and wait for the session to advance it.
    pub(super) async fn next(&mut self) -> Result<ExchangeEvent> {
        if self.failure.is_some() || self.stop_requested() {
            return std::future::pending().await;
        }
        match self.phase {
            StartStep::Begin => {
                self.phase = StartStep::Waiting;
                Ok(ExchangeEvent::StartRequested)
            }
            StartStep::Prepared => {
                self.phase = StartStep::Waiting;
                Ok(ExchangeEvent::InputStaged)
            }
            StartStep::Waiting
            | StartStep::Catalog
            | StartStep::TaskCatalog
            | StartStep::SendingUpdates
            | StartStep::OpeningCheckpoint
            | StartStep::ClosingExchange
            | StartStep::OpeningThread
            | StartStep::SendingOpening => std::future::pending().await,
        }
    }

    pub(super) fn record_stop(
        &mut self,
        reason: StopReason,
        status: StopStatus,
    ) -> Result<()> {
        if let Some(stop) = &self.stop {
            crate::error::ensure!(stop.reason == reason, "turn stop reason changed");
        }
        self.stop = Some(PendingStop { reason, status });
        Ok(())
    }

    /// Keep a confirmed stop even if later cleanup fails.
    pub(super) fn fail_stop(&mut self) {
        if let Some(stop) = &mut self.stop
            && stop.status == StopStatus::Pending
        {
            stop.status = StopStatus::Failed;
        }
    }

    pub(super) fn stop_requested(&self) -> bool {
        self.stop.is_some()
    }

    pub(super) fn stop_status(&self) -> Option<StopStatus> {
        self.stop.as_ref().map(|stop| stop.status)
    }

    pub(super) fn pausing(&self) -> bool {
        self.stop.as_ref().is_some_and(|stop| stop.reason == StopReason::Pause)
    }

    /// Move the rollback record to the code that will finish this prompt.
    pub(crate) fn take_submission(&mut self) -> Result<PromptRollback> {
        self.submission
            .take()
            .context("the prompt rollback record was already taken")
    }

    /// Decide whether question selection needs I/O.
    pub(crate) fn requires_question_catalog(&self, live: &Session) -> Result<bool> {
        if !self.is_question_message() && !live.view.questions.snapshot().required_pending() {
            return Ok(false);
        }
        Ok(live.read_question_model()?.model.is_some())
    }

    fn is_question_message(&self) -> bool {
        matches!(self.kind, InputKind::Question { .. } | InputKind::Clarification { .. })
    }
}

/// Keep the exchange and its input ready to start a native turn.
pub(crate) struct PreparedPrompt {
    pub(crate) exchange: Arc<Exchange>,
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
        let mut start =
            InputStart::begin(self, message.text, message.kind, sink)?;
        start.turn = turn;
        start.attachments = attachments;
        start.input_submission = Some(submission);
        start.check_scope_id = check_scope_id;
        Ok(InputRequest::new(start))
    }

    /// Preserve the mode, input and exchange selected by the local command.
    pub(in crate::session) fn begin_local_turn(
        &mut self,
        text: String,
        mode: PromptMode,
        display: Option<ExchangeAdmission>,
        input: ProviderInput,
        sink: updates::SessionUpdateSink,
    ) -> Result<InputRequest> {
        let mut start =
            InputStart::begin(self, text, Default::default(), sink)?;
        start.local_interaction = Some((mode, display, input));
        if matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion) {
            let task = self
                .tasks
                .current()?
                .context("planning requires an active task")?;
            start.planning = self.planning_context(&task, mode)?;
        }
        start.phase = StartStep::Prepared;
        Ok(InputRequest::new(start))
    }

    /// Apply the current job result and decide what turn startup can do next.
    pub(super) fn advance_turn_start(
        &mut self,
        start: &mut InputStart,
        signal: ExchangeEvent,
    ) -> Result<ExchangeAction> {
        match signal {
            ExchangeEvent::StartRequested => {
                crate::error::ensure!(
                    matches!(start.phase, StartStep::Waiting),
                    "unexpected request to start the turn"
                );
                if start.prepared_prompt.is_some() {
                    start.phase = StartStep::Prepared;
                    return Ok(ExchangeAction::Wait);
                }
                if matches!(&start.kind, InputKind::User)
                    && self.plan_is_configuring_checks()?
                    && !self.view.questions.snapshot().required_pending()
                {
                    let snapshot = CommandReply::snapshot(self.snapshot()?);
                    if self.advance_configured_plan_now(None)? {
                        start.plan_snapshot = Some(snapshot);
                        start.phase = StartStep::Prepared;
                        return Ok(ExchangeAction::Wait);
                    }
                }
                if !self.new_session_model_verified && !self.info.background
                    || start.requires_question_catalog(self)?
                {
                    let job = self.prepare_model_catalog()?;
                    start.phase = StartStep::Catalog;
                    return Ok(ExchangeAction::Run(ExchangeJob::QuestionCatalog(
                        Box::new(job),
                    )));
                }
            }
            ExchangeEvent::QuestionCatalog(result)
                if matches!(start.phase, StartStep::TaskCatalog) =>
            {
                self.select_executor_model(start, result?.models)?;
            }
            ExchangeEvent::QuestionCatalog(result) => {
                crate::error::ensure!(
                    matches!(start.phase, StartStep::Catalog),
                    "unexpected question catalog"
                );
                let catalog = result?;
                if let Some(event) = self
                    .apply_inherited_model_settings(&catalog.inherited, catalog.models.as_deref())?
                {
                    start.events.push(event);
                }
                if start.requires_question_catalog(self)? {
                    start.question_catalog = Some(
                        catalog
                            .models
                            .context("provider does not support model selection")?,
                    );
                }
            }
            ExchangeEvent::StartupSent(result) => {
                result?;
                match start.phase {
                    StartStep::SendingUpdates => {}
                    StartStep::SendingOpening if start.command_response.is_some() => {
                        start.opening_sent = true;
                    }
                    _ => crate::error::bail!("unexpected startup update"),
                }
            }
            ExchangeEvent::PreviousBaselineReady(result) => {
                crate::error::ensure!(
                    matches!(start.phase, StartStep::ClosingExchange),
                    "unexpected baseline for the previous exchange"
                );
                let applied = self.save_pending_baseline(
                    start
                        .closing_exchange
                        .as_mut()
                        .context("closing exchange is missing")?,
                    result,
                );
                if let Err(error) = applied {
                    return Err(self.abort_previous_exchange(start, error));
                }
            }
            ExchangeEvent::PreviousCheckpointReady(result) => {
                crate::error::ensure!(
                    matches!(start.phase, StartStep::ClosingExchange),
                    "unexpected closing checkpoint for the previous exchange"
                );
                let outcome = self.save_closing_checkpoint(
                    start
                        .closing_exchange
                        .as_mut()
                        .context("closing exchange is missing")?,
                    result,
                    &mut start.events,
                );
                return match outcome {
                    Ok(action) => self.schedule_close(start, action),
                    Err(error) => Err(self.abort_previous_exchange(start, error)),
                };
            }
            ExchangeEvent::OpeningCheckpoint(result) => {
                crate::error::ensure!(
                    matches!(start.phase, StartStep::OpeningCheckpoint),
                    "unexpected opening checkpoint"
                );
                self.save_opening_checkpoint(start, *result)?;
            }
            ExchangeEvent::Streamed(events) => {
                crate::error::ensure!(
                    matches!(start.phase, StartStep::SendingOpening),
                    "unexpected opening update"
                );
                start.events.extend(events);
                start.opening_sent = true;
            }
            ExchangeEvent::ThreadOpened(result) => {
                crate::error::ensure!(
                    matches!(start.phase, StartStep::OpeningThread),
                    "unexpected provider thread"
                );
                let engine = result?;
                if start.failure.is_some() {
                    start.engine = Some(engine);
                    return Ok(ExchangeAction::Wait);
                }
                let staged = start
                    .prepared_prompt
                    .as_ref()
                    .context("staged turn is missing")?;
                let active = self
                    .exchange
                    .as_ref()
                    .context("active exchange is missing")?;
                crate::error::ensure!(
                    active.exchange_id.as_str() == staged.exchange.id,
                    "exchange changed while opening the provider thread"
                );
                if let Some(permit) = &active.task_permit {
                    permit.validate(self.tasks.current()?.as_ref())?;
                }
                start.engine = Some(engine);
            }
            signal => crate::error::bail!(
                "unexpected {} signal while starting the turn",
                signal.diagnostic_name()
            ),
        }
        start.phase = StartStep::Prepared;
        Ok(ExchangeAction::Wait)
    }

    /// Send the opening update before the provider can start the turn.
    pub(super) fn start_staged_turn(
        &mut self,
        input_request: &mut InputRequest,
    ) -> Result<ExchangeAction> {
        let start = &mut input_request.start;
        if start.stop_requested() || start.failure.is_some() {
            return Ok(ExchangeAction::Wait);
        }
        if let Some(snapshot) = start.plan_snapshot.take() {
            return self.send_command_response(start, Ok(snapshot));
        }
        if start.opening_sent
            && let Some(response) = start.command_response.take()
        {
            return Ok(ExchangeAction::Finish(Box::new(ExchangeResult {
                response,
                event: std::mem::take(&mut start.events),
            })));
        }
        if start.prepared_prompt.is_none() {
            if let Some(action) = self.prepare_task_entry(start)? {
                return Ok(action);
            }
            match self.stage_input(start) {
                Ok(staged) => start.prepared_prompt = Some(staged),
                Err(error) if matches!(error.kind(), crate::HarnessError::PromptRejectedError(_)) => {
                    // No turn ran. Return the refusal without restarting the provider.
                    return self.send_command_response(start, Err(error));
                }
                Err(error) => return Err(error),
            }
        }
        if !start.opening_sent {
            let staged = start.prepared_prompt.as_mut().expect("turn staged above");
            let updates = self.pending_updates(std::mem::take(&mut staged.updates))?;
            start.phase = StartStep::SendingOpening;
            return Ok(ExchangeAction::Run(ExchangeJob::Stream(updates)));
        }
        let Some(engine) = start.engine.clone() else {
            return self.begin_provider_turn(start);
        };
        input_request.stream = Some(Box::new(self.start_provider_turn(&mut start.prepared_prompt, engine)?));
        start.engine = None;
        Ok(ExchangeAction::Wait)
    }

    fn send_command_response(
        &mut self,
        start: &mut InputStart,
        mut result: Result<CommandReply>,
    ) -> Result<ExchangeAction> {
        let _submission = start.take_submission()?;
        if let Err(error) = self.refresh_input_schedule() {
            result = Err(error.context("refresh input deadline"));
        }
        let patch = self.reconcile_timeline()?;
        let updates = self.pending_updates(vec![SessionUpdate::DocumentChanged(patch)])?;
        start.command_response = Some(result.map_err(|error| {
            ProtocolError::new(error.request_failure_code(), error.display_message())
        }));
        start.phase = StartStep::SendingOpening;
        Ok(ExchangeAction::Run(ExchangeJob::SendStartup(updates)))
    }

    fn stage_input(&mut self, start: &mut InputStart) -> Result<PreparedPrompt> {
        // Staging may update a workflow artifact. Keep its old value for rollback.
        let before = start
            .submission
            .as_ref()
            .map(|_| self.view.session_cache.runtime())
            .transpose()?;
        let previous = std::mem::replace(
            &mut self.submitted_attachments,
            std::mem::take(&mut start.attachments),
        );
        let staged = if let Some((mode, display, input)) = start.local_interaction.take() {
            self.stage_turn(
                &start.text,
                mode,
                display.as_ref().map_or(TurnTarget::Current, TurnTarget::Open),
                input,
                start.input_submission.take(),
            )
        } else {
            self.stage_queued_input(start)
        };
        start.attachments = std::mem::replace(&mut self.submitted_attachments, previous);
        if let Some((submission, before)) = start.submission.as_mut().zip(before) {
            let after = self.view.session_cache.runtime()?;
            if !Arc::ptr_eq(&before, &after) {
                record_artifact_changes(submission, &before, &after);
            }
        }
        let mut staged = staged?;
        if !start.attachments.is_empty() {
            staged.input = staged.input.with_attachments(std::mem::take(&mut start.attachments));
        }
        staged.executor_model = start.executor_model.take();
        Ok(staged)
    }

    fn begin_provider_turn(&mut self, start: &mut InputStart) -> Result<ExchangeAction> {
        if start.closing_exchange.is_none() {
            start.closing_exchange = self.finalizing_exchange()?;
        }
        if let Some(exchange) = start.closing_exchange.as_mut() {
            return match self.advance_pending_close(exchange, &mut start.events) {
                Ok(action) => self.schedule_close(start, action),
                Err(error) => Err(self.abort_previous_exchange(start, error)),
            };
        }
        if !start.events.is_empty() {
            let events = std::mem::take(&mut start.events);
            start.phase = StartStep::SendingUpdates;
            return Ok(ExchangeAction::Run(ExchangeJob::SendStartup(PendingUpdates::from_events(events))));
        }
        self.start_prepared_exchange(start)?;
        if let Some(job) = self.opening_checkpoint(start)? {
            start.phase = StartStep::OpeningCheckpoint;
            return Ok(ExchangeAction::Run(ExchangeJob::CaptureCheckpoint(job)));
        }
        self.open_provider_thread(start)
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
            None => self.submission_store.prepare(
                &self.provider_request(input.clone(), mode)?,
                self.provider_runtime.provider.descriptor().kind.clone(),
            )?,
        };
        let opens_exchange = matches!(target, TurnTarget::Open(_));
        let (exchange, updates) = self.admit_exchange(text, mode, target, &input, &submission)?;
        Ok(PreparedPrompt {
            exchange,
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
    fn start_prepared_exchange(
        &mut self,
        start: &mut InputStart,
    ) -> Result<()> {
        if self
            .turn_cancellation
            .submission_flag()
            .load(Ordering::Acquire)
        {
            return Err(TurnCancelledError.into());
        }
        let staged = start
            .prepared_prompt
            .as_mut()
            .context("staged turn is missing")?;
        if staged.opens_exchange {
            self.start_exchange(&staged.exchange, self.clock.now_ms())?;
            staged.opens_exchange = false;
        } else if self
            .exchange
            .as_ref()
            .is_none_or(|active| active.exchange_id.as_str() != staged.exchange.id)
        {
            self.reopen_exchange(&staged.exchange)?;
        }
        Ok(())
    }

    fn abort_previous_exchange(
        &mut self,
        start: &mut InputStart,
        error: crate::error::HarnessError,
    ) -> crate::error::HarnessError {
        if let Some(mut prior) = start.closing_exchange.take()
            && let Err(cleanup) = self.record_close_error(&mut prior, &error)
        {
            return error.with_secondary(cleanup.context("could not record exchange close failure"));
        }
        error
    }

    fn schedule_close(
        &mut self,
        start: &mut InputStart,
        action: pending_close::PendingClose,
    ) -> Result<ExchangeAction> {
        use pending_close::PendingClose;
        let job = match action {
            PendingClose::Closed => {
                // Several exchanges can await finalization, such as an interrupted
                // exchange and a turn whose opening checkpoint failed. Leave
                // the check open so the next pass settles any remaining one before
                // `start_prepared_exchange` requires that none is pending.
                start.closing_exchange = None;
                start.phase = StartStep::Prepared;
                return Ok(ExchangeAction::Wait);
            }
            PendingClose::Baseline(job) => ExchangeJob::PreviousBaseline(job),
            PendingClose::Capture(job) => ExchangeJob::PreviousCheckpoint(job),
        };
        start.phase = StartStep::ClosingExchange;
        Ok(ExchangeAction::Run(job))
    }
}

fn record_artifact_changes(
    submission: &mut PromptRollback,
    before: &RuntimeSnapshot,
    after: &RuntimeSnapshot,
) {
    let selected_execution = |runtime: &RuntimeSnapshot| {
        runtime
            .active_task
            .as_ref()
            .and_then(|task| match &task.workflow {
                WorkflowSnapshot::Implement { execution } => Some(execution.record.clone()),
                WorkflowSnapshot::Goal { .. } | WorkflowSnapshot::Plan { .. } => None,
            })
            .into_iter()
            .collect()
    };
    submission.plan = PromptArtifactChange::capture(
        before.active_plan().cloned().into_iter().collect(),
        after.active_plan().cloned().into_iter().collect(),
        |plan| &plan.id,
    );
    submission.execution = PromptArtifactChange::capture(
        selected_execution(before),
        selected_execution(after),
        |execution| &execution.id,
    );
}
