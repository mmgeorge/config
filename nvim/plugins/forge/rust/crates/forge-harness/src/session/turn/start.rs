//! Stage the exchange, publish its opening, and release the turn to the provider.

mod approval_timeout;
mod provider_turn;
mod question;
mod queued_input;
mod task;

#[cfg(test)]
mod tests;

use crate::history::session_cache::RuntimeSnapshot;
use crate::session::{
    input::InputKind,
    provider::submission::Submission,
    tasks::WorkflowSnapshot,
};
use super::*;
pub(crate) use question::QuestionDiscussion;
pub(crate) use task::PlanningContext;

/// Describe what the session is waiting for during turn startup.
#[derive(Clone, Copy, Eq, PartialEq, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub(super) enum StartStep {
    Begin,
    Waiting,
    Catalog,
    TaskCatalog,
    PermissionPublishing,
    #[serde(rename = "admission_forwarding")]
    PublishingStart,
    OpeningCheckpoint,
    Prior,
    OpeningThread,
    Publishing,
    Prepared,
}

/// Distinguish an interaction question from a plan clarification.
pub(crate) enum ClarificationContext {
    Interaction,
    Plan { plan_id: String },
}

struct PendingStop {
    reason: ForegroundCollection,
    status: StopStatus,
}

#[derive(Clone, Copy, Eq, PartialEq)]
pub(super) enum StopStatus {
    Pending,
    Confirmed,
    Failed,
}

/// Keep the input and the snapshot needed to undo an interrupted start.
pub(crate) struct TurnStart {
    pub(crate) sink: Option<updates::SessionUpdateSink>,
    pub(crate) submission: Option<PromptControlSnapshot>,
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
    pub(crate) opening_published: bool,
    task_entry_settings: Option<(
        crate::session::tasks::TaskPermit,
        crate::session::tasks::ExecutionEntry,
    )>,
    task_model_selection: Option<crate::settings::ValidatedModelSelection>,
    executor_model: Option<crate::settings::ValidatedModelSelection>,
    pub(crate) prior_finalization: Option<prior_finalization::PriorFinalization>,
    prior_checked: bool,
    pub(crate) question_catalog: Option<Vec<crate::session::provider::ProviderModel>>,
    pub(crate) question_discussion: Option<QuestionDiscussion>,
    pub(crate) clarification: Option<ClarificationContext>,
    pub(crate) planning: Option<PlanningContext>,
    pub(crate) reset_check_setup: bool,
    pub(crate) events: Vec<SessionEvent>,
    pub(crate) failure: Option<super::failure::ForegroundFailure>,
    pub(crate) staged_turn: Option<StagedTurn>,
    local_interaction: Option<(PromptMode, Option<ExchangeAdmission>, ProviderInput)>,
    pub(crate) engine: Option<Arc<crate::session::provider::threads::ThreadHandle>>,
    phase: StartStep,
    stop: Option<PendingStop>,
}

impl TurnStart {
    /// Capture a typed prompt and rollback authority before releasing the session state.
    pub(in crate::session) fn begin(
        session: &mut Session,
        text: String,
        kind: InputKind,
        sink: updates::SessionUpdateSink,
    ) -> Result<Box<Self>> {
        session.require_restore_recovered()?;
        let submission = session.prompt_control_snapshot()?;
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
            opening_published: false,
            task_entry_settings: None,
            task_model_selection: None,
            executor_model: None,
            prior_finalization: None,
            prior_checked: false,
            question_catalog: None,
            question_discussion: None,
            clarification: None,
            planning: None,
            reset_check_setup: false,
            events: Vec::new(),
            staged_turn: None,
            local_interaction: None,
            engine: None,
            failure: None,
            phase: StartStep::Begin,
            stop: None,
        }))
    }

    /// Request the next startup step once and wait for the session to advance it.
    pub(super) async fn next(&mut self) -> Result<ForegroundSignal> {
        if self.failure.is_some() || self.stop_requested() {
            return std::future::pending().await;
        }
        match self.phase {
            StartStep::Begin => {
                self.phase = StartStep::Waiting;
                Ok(ForegroundSignal::StartRequested)
            }
            StartStep::Prepared => {
                self.phase = StartStep::Waiting;
                Ok(ForegroundSignal::InputStaged)
            }
            StartStep::Waiting
            | StartStep::Catalog
            | StartStep::TaskCatalog
            | StartStep::PermissionPublishing
            | StartStep::PublishingStart
            | StartStep::OpeningCheckpoint
            | StartStep::Prior
            | StartStep::OpeningThread
            | StartStep::Publishing => std::future::pending().await,
        }
    }

    pub(super) fn record_stop(
        &mut self,
        reason: ForegroundCollection,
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

    pub(super) fn restarting(&self) -> bool {
        self.stop.as_ref().is_some_and(|stop| stop.reason == ForegroundCollection::Restart)
    }

    /// Transfer rollback authority exactly once into the host finalization envelope.
    pub(crate) fn take_submission(&mut self) -> Result<PromptControlSnapshot> {
        self.submission
            .take()
            .context("prompt submission authority already transferred")
    }

    /// Decide whether question selection needs I/O.
    pub(crate) fn requires_question_catalog(&self, live: &Session) -> Result<bool> {
        if !self.is_question_message() && !live.observer.questions.snapshot().required_pending() {
            return Ok(false);
        }
        Ok(live.read_question_model()?.model.is_some())
    }

    fn is_question_message(&self) -> bool {
        matches!(self.kind, InputKind::Question { .. } | InputKind::Clarification { .. })
    }
}

/// Keep the exchange and its input ready to start a native turn.
pub(crate) struct StagedTurn {
    pub(crate) exchange: Arc<Exchange>,
    pub(crate) new_runtime: bool,
    pub(crate) mode: PromptMode,
    pub(crate) input: ProviderInput,
    pub(crate) submission: Arc<crate::session::provider::submission::Submission>,
    resumed_user_steer: bool,
    continuation_thread: Option<Arc<crate::session::provider::threads::ThreadHandle>>,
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
    ) -> Result<ForegroundTurn> {
        let turn = message.turn().cloned();
        let mut start =
            TurnStart::begin(self, message.text, message.kind, sink)?;
        start.turn = turn;
        start.attachments = attachments;
        start.input_submission = Some(submission);
        start.check_scope_id = check_scope_id;
        Ok(ForegroundTurn::Starting(start))
    }

    /// Preserve the mode, input and exchange selected by the local command.
    pub(in crate::session) fn begin_local_turn(
        &mut self,
        text: String,
        mode: PromptMode,
        display: Option<ExchangeAdmission>,
        input: ProviderInput,
        sink: updates::SessionUpdateSink,
    ) -> Result<ForegroundTurn> {
        let mut start =
            TurnStart::begin(self, text, Default::default(), sink)?;
        start.local_interaction = Some((mode, display, input));
        if matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion) {
            let task = self
                .tasks
                .current()?
                .context("planning requires an active task")?;
            start.planning = self.planning_context(&task, mode)?;
        }
        start.phase = StartStep::Prepared;
        Ok(ForegroundTurn::Starting(start))
    }

    /// Stage a continuation on the selected exchange and retain its provider thread.
    pub(crate) fn begin_continuation(
        &mut self,
        selected: &crate::session::provider::ExchangeId,
        text: String,
        steering: Option<&[crate::session::command::InputId]>,
        sink: updates::SessionUpdateSink,
    ) -> Result<Option<ForegroundTurn>> {
        let mut start =
            TurnStart::begin(self, text.clone(), Default::default(), sink)?;
        let provider_settings::SelectedContinuation::Staged {
            mut interaction,
            clarification,
            planning,
        } = self.prepare_selected_continuation(selected, text, steering)?
        else {
            return Ok(None);
        };
        let thread = self
            .provider_threads()
            .existing_thread(&crate::session::provider::SessionId::from(self.info.id.as_str()))?
            .context("selected continuation has no retained provider thread")?;
        interaction.continuation_thread = Some(thread);
        start.staged_turn = Some(*interaction);
        start.clarification = clarification;
        start.planning = planning;
        start.phase = StartStep::Prepared;
        Ok(Some(ForegroundTurn::Starting(start)))
    }

    /// Apply the current job result and decide what turn startup can do next.
    pub(crate) fn advance_turn_start(
        &mut self,
        start: &mut TurnStart,
        signal: ForegroundSignal,
    ) -> Result<ForegroundAction> {
        match signal {
            ForegroundSignal::StartRequested => {
                crate::error::ensure!(
                    matches!(start.phase, StartStep::Waiting),
                    "unexpected request to start the turn"
                );
                if start.staged_turn.is_some() {
                    start.phase = StartStep::Prepared;
                    return Ok(ForegroundAction::Wait);
                }
                if matches!(&start.kind, InputKind::User)
                    && self.plan_is_configuring_checks()?
                    && !self.observer.questions.snapshot().required_pending()
                {
                    let snapshot = CommandReply::snapshot(self.snapshot()?);
                    if self.advance_configured_plan_now(None)? {
                        start.plan_snapshot = Some(snapshot);
                        start.phase = StartStep::Prepared;
                        return Ok(ForegroundAction::Wait);
                    }
                }
                if !self.new_session_model_verified && !self.info.background
                    || start.requires_question_catalog(self)?
                {
                    let job = self.prepare_model_catalog()?;
                    start.phase = StartStep::Catalog;
                    return Ok(ForegroundAction::Run(ForegroundJob::QuestionCatalog(
                        Box::new(job),
                    )));
                }
            }
            ForegroundSignal::QuestionCatalog(result)
                if matches!(start.phase, StartStep::TaskCatalog) =>
            {
                self.select_executor_model(start, result?.models)?;
            }
            ForegroundSignal::QuestionCatalog(result) => {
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
            ForegroundSignal::Published(TurnPublication::Start, result) => {
                crate::error::ensure!(
                    matches!(start.phase, StartStep::PublishingStart),
                    "unexpected acknowledgment of opening events"
                );
                result?;
            }
            ForegroundSignal::Published(TurnPublication::Permission, result) => {
                crate::error::ensure!(
                    matches!(start.phase, StartStep::PermissionPublishing),
                    "unexpected permission publication"
                );
                result?;
            }
            ForegroundSignal::PreviousExchangeReady(result) => {
                crate::error::ensure!(
                    matches!(start.phase, StartStep::Prior),
                    "unexpected prior observation"
                );
                if let Err(error) = result {
                    return Err(self.abort_previous_exchange(start, error));
                }
            }
            ForegroundSignal::PriorInitialCompleted(result) => {
                crate::error::ensure!(
                    matches!(start.phase, StartStep::Prior),
                    "unexpected prior checkpoint"
                );
                let applied = self.apply_prior_initial(
                    start
                        .prior_finalization
                        .as_mut()
                        .context("prior finalization missing")?,
                    result,
                );
                if let Err(error) = applied {
                    return Err(self.abort_previous_exchange(start, error));
                }
            }
            ForegroundSignal::PriorFinalCompleted(result) => {
                crate::error::ensure!(
                    matches!(start.phase, StartStep::Prior),
                    "unexpected prior final capture"
                );
                let outcome = self.apply_prior_final(
                    start
                        .prior_finalization
                        .as_mut()
                        .context("prior finalization missing")?,
                    result,
                    &mut start.events,
                );
                return match outcome {
                    Ok(action) => self.schedule_prior_action(start, action),
                    Err(error) => Err(self.abort_previous_exchange(start, error)),
                };
            }
            ForegroundSignal::OpeningCheckpoint(result) => {
                crate::error::ensure!(
                    matches!(start.phase, StartStep::OpeningCheckpoint),
                    "unexpected opening checkpoint"
                );
                self.save_opening_checkpoint(start, *result)?;
            }
            ForegroundSignal::Published(TurnPublication::Command, result) => {
                crate::error::ensure!(
                    matches!(start.phase, StartStep::Publishing)
                        && start.command_response.is_some(),
                    "unexpected command publication"
                );
                result?;
                start.opening_published = true;
            }
            ForegroundSignal::Streamed(events) => {
                crate::error::ensure!(
                    matches!(start.phase, StartStep::Publishing),
                    "unexpected publication of the turn opening"
                );
                start.events.extend(events);
                start.opening_published = true;
            }
            ForegroundSignal::ThreadOpened(result) => {
                crate::error::ensure!(
                    matches!(start.phase, StartStep::OpeningThread),
                    "unexpected provider thread"
                );
                let engine = result?;
                if start.failure.is_some() {
                    start.engine = Some(engine);
                    return Ok(ForegroundAction::Wait);
                }
                let staged = start
                    .staged_turn
                    .as_ref()
                    .context("staged turn is missing")?;
                let runtime = self
                    .exchange_runtime
                    .as_ref()
                    .context("interaction runtime is missing")?;
                crate::error::ensure!(
                    runtime.exchange_id.as_str() == staged.exchange.id,
                    "exchange changed while opening the provider thread"
                );
                if let Some(permit) = &runtime.task_permit {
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
        Ok(ForegroundAction::Wait)
    }

    /// Advance from a staged input to an active turn after publishing its changes.
    pub(crate) fn start_staged_turn(
        &mut self,
        foreground: &mut ForegroundTurn,
    ) -> Result<ForegroundAction> {
        let ForegroundTurn::Starting(start) = foreground else {
            crate::error::bail!("foreground turn is no longer admitting input");
        };
        if start.stop_requested() || start.failure.is_some() {
            return Ok(ForegroundAction::Wait);
        }
        if let Some(snapshot) = start.plan_snapshot.take() {
            return self.publish_command_response(start, Ok(snapshot));
        }
        if start.opening_published
            && let Some(response) = start.command_response.take()
        {
            *foreground = ForegroundTurn::Done(ForegroundResult {
                response,
                event: std::mem::take(&mut start.events),
            });
            return Ok(ForegroundAction::Finish);
        }
        if start.staged_turn.is_none() {
            if let Some(action) = self.prepare_task_entry(start)? {
                return Ok(action);
            }
            match self.stage_input(start) {
                Ok(staged) => start.staged_turn = Some(staged),
                Err(error) if matches!(error.kind(), crate::HarnessError::PromptRejectedError(_)) => {
                    // No turn ran. Return the refusal without restarting the provider.
                    return self.publish_command_response(start, Err(error));
                }
                Err(error) => return Err(error),
            }
        }
        if !start.opening_published {
            let staged = start.staged_turn.as_mut().expect("turn staged above");
            let updates = self.pending_updates(std::mem::take(&mut staged.updates))?;
            start.phase = StartStep::Publishing;
            return Ok(ForegroundAction::Run(ForegroundJob::Stream(updates)));
        }
        let Some(engine) = start.engine.clone() else {
            return self.begin_provider_turn(start);
        };
        let transaction = self.start_provider_turn(&mut start.staged_turn, engine)?;
        start.engine.take();
        let ForegroundTurn::Starting(start) =
            std::mem::replace(foreground, ForegroundTurn::Transitioning)
        else {
            unreachable!();
        };
        *foreground = ForegroundTurn::Active {
            phase: TurnPhase::Running,
            transaction: Box::new(transaction),
            start,
        };
        Ok(ForegroundAction::Wait)
    }

    fn publish_command_response(
        &mut self,
        start: &mut TurnStart,
        mut result: Result<CommandReply>,
    ) -> Result<ForegroundAction> {
        let _submission = start.take_submission()?;
        if let Err(error) = self.refresh_input_schedule() {
            result = Err(error.context("publish input deadline"));
        }
        let patch = self.reconcile_timeline()?;
        let updates = self.pending_updates(vec![SessionUpdate::DocumentChanged(patch)])?;
        start.command_response = Some(result.map_err(|error| {
            ProtocolError::new(crate::session::request_failure_code(&error), error.display_message())
        }));
        start.phase = StartStep::Publishing;
        Ok(ForegroundAction::Run(ForegroundJob::Publish(TurnPublication::Command, updates)))
    }

    fn stage_input(&mut self, start: &mut TurnStart) -> Result<StagedTurn> {
        // Staging may update a workflow artifact. Keep its old value for rollback.
        let before = start
            .submission
            .as_ref()
            .map(|_| self.observer.session_cache.runtime())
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
            let after = self.observer.session_cache.runtime()?;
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

    fn begin_provider_turn(&mut self, start: &mut TurnStart) -> Result<ForegroundAction> {
        if !start.prior_checked {
            if start.prior_finalization.is_none() {
                start.prior_finalization = self.begin_prior_finalization()?;
            }
            if let Some(state) = start.prior_finalization.as_mut() {
                let action = self.advance_prior_finalization(state, &mut start.events);
                return match action {
                    Ok(action) => self.schedule_prior_action(start, action),
                    Err(error) => Err(self.abort_previous_exchange(start, error)),
                };
            }
            start.prior_checked = true;
        }
        if !start.events.is_empty() {
            let events = std::mem::take(&mut start.events);
            start.phase = StartStep::PublishingStart;
            return Ok(ForegroundAction::Run(ForegroundJob::PublishEvents(TurnPublication::Start, events)));
        }
        self.activate_staged_runtime(start)?;
        if let Some(job) = self.opening_checkpoint(start)? {
            start.phase = StartStep::OpeningCheckpoint;
            return Ok(ForegroundAction::Run(ForegroundJob::CaptureCheckpoint(job)));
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
    ) -> Result<StagedTurn> {
        let submission = match submission {
            Some(submission) => submission,
            None => self.submission_store.prepare(
                &self.provider_request(input.clone(), mode)?,
                self.provider_runtime.provider.descriptor().kind.clone(),
            )?,
        };
        let new_runtime = matches!(target, TurnTarget::Open(_));
        let (exchange, updates) = self.admit_exchange(text, mode, target, &input, &submission)?;
        Ok(StagedTurn {
            exchange,
            new_runtime,
            mode,
            input,
            submission,
            resumed_user_steer: false,
            continuation_thread: None,
            executor_model: None,
            updates,
        })
    }

    /// Start the owned exchange runtime after previous finalization has drained.
    fn activate_staged_runtime(
        &mut self,
        start: &mut TurnStart,
    ) -> Result<()> {
        crate::error::ensure!(
            self.finalizing_exchange()?.is_none(),
            "previous exchange finalization is still pending"
        );
        if self
            .turn_cancellation
            .submission_flag()
            .load(Ordering::Acquire)
        {
            return Err(TurnCancelledError.into());
        }
        let staged = start
            .staged_turn
            .as_mut()
            .context("staged turn is missing")?;
        if staged.new_runtime {
            self.begin_exchange_runtime(&staged.exchange, self.clock.now_ms())?;
            staged.new_runtime = false;
        } else if self
            .exchange_runtime
            .as_ref()
            .is_none_or(|runtime| runtime.exchange_id.as_str() != staged.exchange.id)
        {
            self.resume_exchange_runtime(&staged.exchange)?;
        }
        Ok(())
    }

    fn abort_previous_exchange(
        &mut self,
        start: &mut TurnStart,
        error: crate::error::HarnessError,
    ) -> crate::error::HarnessError {
        if let Some(mut prior) = start.prior_finalization.take()
            && let Err(cleanup) = self.abort_prior_finalization(&mut prior, &error)
        {
            return error.with_secondary(cleanup.context("prior finalization cleanup failed"));
        }
        error
    }

    fn schedule_prior_action(
        &mut self,
        start: &mut TurnStart,
        action: prior_finalization::PriorFinalizationAction,
    ) -> Result<ForegroundAction> {
        use prior_finalization::PriorFinalizationAction;
        let job = match action {
            PriorFinalizationAction::Ready => {
                // Several exchanges can await finalization, such as an interrupted
                // exchange and a turn whose opening checkpoint failed. Leave
                // the check open so the next pass settles any remaining one before
                // `activate_staged_runtime` requires that none is pending.
                start.prior_finalization = None;
                start.phase = StartStep::Prepared;
                return Ok(ForegroundAction::Wait);
            }
            PriorFinalizationAction::Wait(job) => ForegroundJob::WaitForPreviousExchange(job),
            PriorFinalizationAction::Initial(job) => ForegroundJob::PriorInitial(job),
            PriorFinalizationAction::Final(job) => ForegroundJob::PriorFinal(job),
        };
        start.phase = StartStep::Prior;
        Ok(ForegroundAction::Run(job))
    }
}

fn record_artifact_changes(
    submission: &mut PromptControlSnapshot,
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
