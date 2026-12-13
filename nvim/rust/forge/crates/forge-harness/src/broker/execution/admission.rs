//! Stage admission and rollback authority until the foreground owns all scoped resources.

use crate::broker::*;
use crate::storage::pending_messages::PendingSource;

/// Track the outstanding admission operation for foreground wait reports.
#[derive(Clone, Copy, Eq, PartialEq, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub(super) enum AdmissionPhase {
    Begin,
    Waiting,
    Catalog,
    TaskCatalog,
    PermissionPublishing,
    AdmissionForwarding,
    CompactStart,
    CompactRunning,
    CompactFinish,
    Workspace,
    Prior,
    ProviderPrepare,
    Publishing,
    Prepared,
}

/// Retain the clarification owner for post-turn continuation.
pub(crate) enum ClarificationContext {
    Interaction,
    Plan { plan_id: String },
}

#[derive(Clone, Copy)]
enum AdmissionCollection {
    Collecting(ForegroundCollection),
    Collected(ForegroundCollection),
    /// The owner's collection ended without proving the provider idle.
    Failed(ForegroundCollection),
}

/// Retain the original request and rollback authority while admission is staged.
pub(crate) struct ForegroundAdmission {
    pub(crate) request: Request,
    pub(crate) sink: Option<publication::SessionUpdateSink>,
    pub(crate) submission: Option<PromptSubmission>,
    /// Retain this admission's native receipt instead of borrowing the broker's next-input slot.
    pub(super) input_submission: Option<Arc<crate::provider::submission::Submission>>,
    pub(crate) text: String,
    attachments: Vec<crate::attachment::InputAttachment>,
    pub(crate) purpose: crate::input::InputPurpose,
    check_owner: Option<crate::provider::ExchangeId>,
    /// Typed Harness input of a queued Harness message; `text` is then only its label.
    turn: Option<forge_provider_api::forge::TurnInput>,
    pub(crate) command_result: Option<Result<(Value, Vec<SessionEvent>)>>,
    pub(crate) command_response: Option<DispatchResult>,
    pub(crate) command_delivery: Option<PendingProviderDelivery>,
    pub(crate) admission_published: bool,
    task_preparation: Option<(crate::task::TaskPermit, crate::task::ExecutionEntry)>,
    task_model_selection: Option<crate::settings::ValidatedModelSelection>,
    task_configuration: Option<TaskInvocationConfiguration>,
    task_compaction: Option<TaskCompaction>,
    task_compaction_job: Option<TaskCompactionJob>,
    task_compacted: bool,
    task_compaction_failure: Option<anyhow::Error>,
    pub(crate) workspace_prepared: bool,
    pub(crate) automatic_check_owner: Option<String>,
    pub(crate) completion_checks: Option<crate::checks::owner::AutomaticCheckRequest>,
    pub(crate) prior_finalization: Option<prior_finalization::PriorFinalization>,
    prior_checked: bool,
    pub(crate) question_catalog: Option<Vec<crate::provider::ProviderModel>>,
    pub(crate) question_discussion: Option<QuestionDiscussion>,
    pub(crate) clarification: Option<ClarificationContext>,
    pub(crate) planning: Option<PlanningContext>,
    pub(crate) reset_check_setup: bool,
    pub(crate) events: Vec<SessionEvent>,
    pub(crate) failure: Option<execution::failure::ForegroundFailure>,
    pub(crate) staged_interaction: Option<StagedInteraction>,
    local_interaction: Option<(PromptMode, Option<ExchangeAdmission>, ProviderInput)>,
    pub(crate) provider_prepared: bool,
    pub(crate) engine: Option<Arc<crate::provider::session_execution::SessionExecution>>,
    phase: AdmissionPhase,
    collection: Option<AdmissionCollection>,
}

impl ForegroundAdmission {
    /// Get the operation that currently holds the admission.
    pub(super) fn phase(&self) -> AdmissionPhase {
        self.phase
    }

    /// Attach resolved files to this request before admission begins.
    pub(super) fn set_attachments(
        &mut self,
        attachments: Vec<crate::attachment::InputAttachment>,
    ) -> Result<()> {
        anyhow::ensure!(
            matches!(self.phase, AdmissionPhase::Begin),
            "attachments arrived after admission began"
        );
        self.attachments = attachments;
        Ok(())
    }

    /// Yield an admission request once, then wait for the owner to advance it.
    pub(super) async fn next(&mut self) -> Result<ForegroundSignal> {
        if self.failure.is_some() || self.collection.is_some() {
            return std::future::pending().await;
        }
        match self.phase {
            AdmissionPhase::Begin => {
                self.phase = AdmissionPhase::Waiting;
                Ok(ForegroundSignal::AdmissionRequested)
            }
            AdmissionPhase::Prepared => {
                self.phase = AdmissionPhase::Waiting;
                Ok(ForegroundSignal::AdmissionPrepared)
            }
            AdmissionPhase::Waiting
            | AdmissionPhase::Catalog
            | AdmissionPhase::TaskCatalog
            | AdmissionPhase::PermissionPublishing
            | AdmissionPhase::AdmissionForwarding
            | AdmissionPhase::CompactStart
            | AdmissionPhase::CompactRunning
            | AdmissionPhase::CompactFinish
            | AdmissionPhase::Workspace
            | AdmissionPhase::Prior
            | AdmissionPhase::ProviderPrepare
            | AdmissionPhase::Publishing => std::future::pending().await,
        }
    }

    /// Retain the owner's collection start without starting independent native cleanup.
    pub(super) fn begin_owner_collection(
        &mut self,
        disposition: ForegroundCollection,
    ) -> Result<()> {
        self.record_owner_collection(AdmissionCollection::Collecting(disposition))
    }

    /// Record the owner's positive native collection evidence before settling this admission.
    pub(super) fn complete_owner_collection(
        &mut self,
        disposition: ForegroundCollection,
    ) -> Result<()> {
        self.record_owner_collection(AdmissionCollection::Collected(disposition))
    }

    fn record_owner_collection(&mut self, next: AdmissionCollection) -> Result<()> {
        let disposition = match &next {
            AdmissionCollection::Collecting(disposition)
            | AdmissionCollection::Collected(disposition)
            | AdmissionCollection::Failed(disposition) => disposition,
        };
        if let Some(
            AdmissionCollection::Collecting(prior)
            | AdmissionCollection::Collected(prior)
            | AdmissionCollection::Failed(prior),
        ) = &self.collection
        {
            anyhow::ensure!(prior == disposition, "admission collection owner changed");
        }
        self.collection = Some(next);
        Ok(())
    }

    /// Record that the owner's collection ended without proving the provider idle.
    ///
    /// Only a collection still in progress fails: positive evidence already recorded stands, and
    /// a turn the owner never collected has nothing to release.
    pub(super) fn fail_owner_collection(&mut self) {
        if let Some(AdmissionCollection::Collecting(disposition)) = self.collection {
            self.collection = Some(AdmissionCollection::Failed(disposition));
        }
    }

    /// Report whether the owner started collecting this admission, whatever the result.
    pub(super) fn owner_collection_requested(&self) -> bool {
        self.collection.is_some()
    }

    /// Report whether the owner's collection ended without proving the provider idle.
    ///
    /// Settlement must then treat the native turn's input as possibly consumed.
    pub(super) fn owner_collection_failed(&self) -> bool {
        matches!(self.collection, Some(AdmissionCollection::Failed(_)))
    }

    /// Report whether the owner still retains native collection work.
    pub(super) fn owner_collection_pending(&self) -> bool {
        matches!(self.collection, Some(AdmissionCollection::Collecting(_)))
    }

    /// Identify internal reconfiguration without presenting it as user cancellation.
    pub(super) fn owner_collection_restarts(&self) -> bool {
        matches!(
            self.collection,
            Some(
                AdmissionCollection::Collecting(ForegroundCollection::Restart)
                    | AdmissionCollection::Collected(ForegroundCollection::Restart)
                    | AdmissionCollection::Failed(ForegroundCollection::Restart)
            )
        )
    }

    /// Report positive collection evidence before skipping a duplicate native fence.
    pub(super) fn owner_collection_complete(&self) -> bool {
        matches!(self.collection, Some(AdmissionCollection::Collected(_)))
    }

    /// Transfer rollback authority exactly once into the host finalization envelope.
    pub(crate) fn take_submission(&mut self) -> Result<PromptSubmission> {
        self.submission
            .take()
            .context("prompt submission authority already transferred")
    }

    /// Decide whether question selection needs I/O.
    pub(crate) fn requires_question_catalog(&self, broker: &HarnessBroker) -> Result<bool> {
        if !matches!(
            self.purpose,
            crate::input::InputPurpose::Question { .. }
                | crate::input::InputPurpose::Clarification { .. }
        ) && !broker.questions.snapshot()?.required_pending()
        {
            return Ok(false);
        }
        let selection = crate::settings::SettingsStore::read_only(&broker.data_root)?
            .get(
                &broker.session.workspace,
                &broker.session.id,
                &broker.session.provider,
            )?
            .ask_model()?;
        Ok(selection.model.is_some())
    }
}

/// Own catalog I/O while the broker remains available to session observers.
pub(crate) struct QuestionModelCatalogJob {
    provider: Arc<Provider>,
    request: ProviderCatalogRequest,
}

impl QuestionModelCatalogJob {
    pub(crate) async fn run(self) -> Result<Vec<crate::provider::ProviderModel>> {
        let context = self.provider.query_context(&self.request).await?;
        self.provider.model_list(context).await.map_err(Into::into)
    }
}

/// Acquire the exact session execution owner without retaining broker state.
pub(crate) struct ProviderPrepareJob {
    cancellation: Arc<TurnCancellationSignal>,
    registry: Arc<crate::provider::session_execution::SessionExecutionRegistry>,
    owner: crate::provider::ThreadOwner,
}

impl ProviderPrepareJob {
    pub(crate) async fn run(
        self,
    ) -> Result<Arc<crate::provider::session_execution::SessionExecution>> {
        tokio::select! {
            biased;
            () = self.cancellation.cancelled() => Err(TurnCancelled.into()),
            engine = self.registry.owner(self.owner) => Ok(engine?),
        }
    }
}

/// Retain presentation context while a temporary question-model selection is active.
pub(crate) struct QuestionDiscussion {
    pub(crate) visible_text: String,
    previous_usage: Option<crate::session::ContextUsage>,
}

/// Preserve the task and document evidence used by planning postprocessing.
pub(crate) struct PlanningContext {
    pub(crate) plan_id: String,
    pub(crate) permit: crate::task::TaskPermit,
    pub(crate) before_version: u64,
    pub(crate) discussion: bool,
    /// True when the turn configures project checks before planning can start.
    pub(crate) configures_checks: bool,
}

/// Own the admitted exchange and its submission until provider setup is complete.
pub(crate) struct StagedInteraction {
    pub(crate) exchange: Exchange,
    pub(crate) new_runtime: bool,
    pub(crate) mode: PromptMode,
    pub(crate) input: ProviderInput,
    pub(crate) submission: Arc<crate::provider::submission::Submission>,
    resumed_user_steer: bool,
    prepared_execution: Option<Arc<crate::provider::session_execution::SessionExecution>>,
    task_configuration: Option<TaskInvocationConfiguration>,
    pub(crate) events: Vec<SessionEvent>,
    pub(crate) effects: Vec<AppliedProviderEvent>,
}

/// Keep the executor model on its selected invocation instead of persisted session defaults.
///
/// Approval is not part of this override: the accepted review answer becomes the session's
/// approval mode, so every later task invocation and the winbar observe the same policy.
struct TaskInvocationConfiguration {
    model: Option<crate::settings::ValidatedModelSelection>,
}

impl TaskInvocationConfiguration {
    /// Apply frozen task choices to one request while preserving saved session defaults.
    fn apply(&self, session: &HarnessSession, request: &mut ProviderRequest) {
        if let Some(selection) = self.model.as_ref() {
            let mut selected = session.clone();
            selection.apply(&mut selected);
            request.model = selected.model;
            request.effort = selected.effort;
            request.context_window = selected.context_window;
            request.service_tier = selected.service_tier;
        }
    }
}

/// Own tool scopes and task provenance captured for an admitted provider turn.
pub(crate) struct ForegroundProviderContext {
    pub(crate) request: ProviderRequest,
    pub(crate) repository_lease: crate::tools::repository::RepositoryToolLease,
    pub(crate) inspection_lease: crate::tools::session::InspectionLease,
    pub(crate) lsp_lease: crate::tools::lsp::LspLease,
    pub(crate) task_permit: Option<crate::task::TaskPermit>,
    pub(crate) execution_id: Option<String>,
    pub(crate) entry_id: Option<crate::task::TaskInputId>,
}

/// Retain the durable compaction record and task authority while native work runs.
pub(crate) struct TaskCompaction {
    permit: crate::task::TaskPermit,
    compaction: crate::provider::Compaction,
    record: SessionEventRecord,
}

pub(crate) struct TaskCompactionJob {
    provider: Arc<Provider>,
    request: crate::provider::ProviderCompactionRequest,
}

impl TaskCompactionJob {
    pub(crate) async fn run(
        self,
    ) -> Result<crate::provider::Compaction, crate::provider::ProviderError> {
        self.provider.thread_compact(self.request).await
    }
}

impl HarnessBroker {
    /// Capture an owner's validated queued input without leaving mutable next-input state behind.
    pub(crate) fn begin_queued_input_dispatch(
        &mut self,
        message: crate::input::InputMessage,
        submission: Arc<crate::provider::submission::Submission>,
        attachments: Vec<crate::attachment::InputAttachment>,
        sink: publication::SessionUpdateSink,
        check_owner: Option<crate::provider::ExchangeId>,
    ) -> Result<TurnTransaction> {
        let turn = message.turn().cloned();
        let previous_purpose = std::mem::replace(&mut self.input_purpose, message.purpose);
        let previous_submission = self.input_submission.take();
        let scoped = sink.clone();
        let result = self.with_publication_sink(&scoped, |broker| {
            broker.begin_foreground_dispatch_inner(
                Request {
                    id: 0,
                    method: "session.active.prompt.submit".into(),
                    params: json!({"text":message.text}),
                },
                sink,
                turn,
            )
        });
        self.input_purpose = previous_purpose;
        self.input_submission = previous_submission;
        let mut dispatch = result?;
        dispatch.set_attachments(attachments)?;
        let TurnTransaction::Admitting(admission) = &mut dispatch else {
            unreachable!("queued input begins at foreground admission")
        };
        admission.input_submission = Some(submission);
        admission.check_owner = check_owner;
        Ok(dispatch)
    }

    /// Preserve a local caller's explicit mode, input and exchange admission.
    pub(in crate::broker) fn begin_local_interaction_dispatch(
        &mut self,
        text: String,
        mode: PromptMode,
        display: Option<ExchangeAdmission>,
        input: ProviderInput,
        sink: publication::SessionUpdateSink,
    ) -> Result<TurnTransaction> {
        let request = Request {
            id: 0,
            method: "session.active.prompt.submit".into(),
            params: json!({"text":text}),
        };
        let mut request = request;
        if let Some((document, token)) = &self.prompt_admission {
            request.params["_prompt_admission"] = json!({"document":document,"token":token});
        }
        let mut dispatch = self.begin_foreground_dispatch(request, sink)?;
        let TurnTransaction::Admitting(admission) = &mut dispatch else {
            unreachable!()
        };
        admission.automatic_check_owner = display
            .as_ref()
            .and_then(|display| display.automatic_owner.clone());
        admission.local_interaction = Some((mode, display, input));
        if matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion) {
            let task = self
                .task_controller
                .current()?
                .context("planning requires an active task")?;
            admission.planning = self.planning_context(&task, mode)?;
        }
        admission.phase = AdmissionPhase::Prepared;
        Ok(dispatch)
    }

    /// Stage an owner-authorized selected continuation without deciding whether it should resume.
    pub(crate) fn begin_selected_continuation_dispatch(
        &mut self,
        selected: &crate::provider::ExchangeId,
        text: String,
        steering: Option<&[crate::exchange::command::InputId]>,
        sink: publication::SessionUpdateSink,
    ) -> Result<Option<TurnTransaction>> {
        anyhow::ensure!(
            self.prompt_admission.is_none(),
            "another prompt admission is active"
        );
        let previous_purpose = std::mem::take(&mut self.input_purpose);
        let previous_submission = self.input_submission.take();
        let result = (|| {
            let request = Request {
                id: 0,
                method: "session.active.prompt.submit".into(),
                params: json!({"text":text.clone()}),
            };
            let mut dispatch = self.begin_foreground_dispatch(request, sink)?;
            let resume = self.prepare_selected_continuation(selected, text, steering)?;
            let TurnTransaction::Admitting(admission) = &mut dispatch else {
                unreachable!()
            };
            match resume {
                configuration::SelectedContinuation::NoWork => Ok(None),
                configuration::SelectedContinuation::Staged {
                    mut interaction,
                    clarification,
                    planning,
                } => {
                    let owner = crate::provider::ThreadOwner::root(&self.session.id);
                    let engine = self
                        .execution_registry()
                        .existing_owner(&owner)?
                        .context("selected continuation has no retained execution owner")?;
                    interaction.prepared_execution = Some(engine);
                    admission.staged_interaction = Some(*interaction);
                    admission.clarification = clarification;
                    admission.planning = planning;
                    admission.phase = AdmissionPhase::Prepared;
                    Ok(Some(dispatch))
                }
            }
        })();
        self.input_purpose = previous_purpose;
        self.input_submission = previous_submission;
        result
    }

    /// Start the owned exchange runtime after previous finalization has drained.
    pub(crate) fn activate_staged_runtime(
        &mut self,
        admission: &mut ForegroundAdmission,
    ) -> Result<()> {
        anyhow::ensure!(
            self.owner_finalizing_exchange()?.is_none(),
            "previous exchange finalization is still pending"
        );
        if self
            .turn_cancellation
            .submission_flag()
            .load(Ordering::Acquire)
        {
            return Err(TurnCancelled.into());
        }
        let staged = admission
            .staged_interaction
            .as_mut()
            .context("interaction admission is missing")?;
        if staged.new_runtime {
            self.begin_exchange_runtime(&mut staged.exchange, self.clock.now_ms())?;
            staged.new_runtime = false;
        } else if self
            .exchange_runtime
            .as_ref()
            .is_none_or(|runtime| runtime.exchange_id != staged.exchange.id)
        {
            self.resume_exchange_runtime(&staged.exchange)?;
        }
        Ok(())
    }

    /// Schedule provider preparation only after prior exchange finalization and runtime setup.
    pub(crate) fn start_foreground_provider_prepare(
        &mut self,
        admission: &mut ForegroundAdmission,
    ) -> Result<ForegroundAction> {
        anyhow::ensure!(
            matches!(admission.phase, AdmissionPhase::Waiting),
            "provider preparation is not ready"
        );
        let staged = admission
            .staged_interaction
            .as_ref()
            .context("interaction admission is missing")?;
        anyhow::ensure!(
            self.owner_finalizing_exchange()?.is_none(),
            "previous exchange finalization is still pending"
        );
        let current = self.task_controller.current()?;
        let runtime = self
            .exchange_runtime
            .as_mut()
            .context("interaction runtime is missing")?;
        anyhow::ensure!(
            runtime.exchange_id == staged.exchange.id,
            "provider preparation crosses exchange ownership"
        );
        if let Some(permit) = &runtime.task_permit
            && let Err(error) = permit.validate(current.as_ref())
        {
            // The user replaced the task while this exchange ran, and a later turn of the same
            // exchange, such as a check result's, continues it. That turn carries no authority
            // over the new task, whose own entry runs once the exchange closes.
            if current
                .as_ref()
                .is_some_and(|task| &task.id != permit.task_id())
            {
                runtime.task_permit = None;
            } else {
                return Err(error);
            }
        }
        let job = self.prepare_provider_turn_job();
        admission.phase = AdmissionPhase::ProviderPrepare;
        Ok(ForegroundAction::Effect(ForegroundJob::ProviderPrepare(
            job,
        )))
    }

    /// Capture execution-owner acquisition after earlier exchange finalization is complete.
    pub(crate) fn prepare_provider_turn_job(&mut self) -> ProviderPrepareJob {
        let registry = self.execution_registry();
        ProviderPrepareJob {
            cancellation: self.turn_cancellation.capture(),
            registry,
            owner: crate::provider::ThreadOwner::root(&self.session.id),
        }
    }

    /// Allocate the native submission and apply the exchange's durable admission.
    pub(in crate::broker) fn stage_foreground_interaction(
        &mut self,
        text: &str,
        mode: PromptMode,
        admission: Option<&ExchangeAdmission>,
        input: ProviderInput,
    ) -> Result<StagedInteraction> {
        self.stage_selected_foreground_interaction(text, mode, admission, input, None)
    }

    /// Preserve an owner-captured continuation target through durable turn admission.
    pub(in crate::broker) fn stage_selected_foreground_interaction(
        &mut self,
        text: &str,
        mode: PromptMode,
        admission: Option<&ExchangeAdmission>,
        input: ProviderInput,
        selected: Option<&crate::provider::ExchangeId>,
    ) -> Result<StagedInteraction> {
        self.stage_foreground_with_decision(text, mode, admission, input, selected, None)
    }

    fn stage_foreground_with_decision(
        &mut self,
        text: &str,
        mode: PromptMode,
        admission: Option<&ExchangeAdmission>,
        input: ProviderInput,
        selected: Option<&crate::provider::ExchangeId>,
        answer: Option<&crate::question::QuestionRecord>,
    ) -> Result<StagedInteraction> {
        let submission = match self.input_submission.take() {
            Some(submission) => submission,
            None => self.submission_store.prepare(
                &self.provider_request(input.clone(), mode)?,
                self.provider.descriptor().kind.clone(),
            )?,
        };
        let user_opening = match admission {
            Some(admission)
                if matches!(
                    admission.opening,
                    crate::exchange::ExchangeOpening::User { .. }
                ) =>
            {
                let content = crate::question::input_content(
                    input.turn(),
                    text,
                    &self.questions.snapshot()?,
                )?;
                Some(crate::exchange::ExchangeOpening::User { content })
            }
            Some(_) | None => None,
        };
        let (exchange, new_runtime, events, effects) = self.stage_admit_interaction(
            text,
            mode,
            admission,
            user_opening,
            selected,
            &input,
            &submission,
            answer,
        )?;
        Ok(StagedInteraction {
            exchange,
            new_runtime,
            mode,
            input,
            submission,
            resumed_user_steer: false,
            prepared_execution: None,
            task_configuration: None,
            events,
            effects,
        })
    }

    /// Select question discussion against the current question and model settings.
    pub(crate) fn prepare_question_discussion(
        &mut self,
        admission: &ForegroundAdmission,
    ) -> Result<Option<QuestionDiscussion>> {
        let snapshot = self.questions.snapshot()?;
        if !matches!(
            admission.purpose,
            crate::input::InputPurpose::Question { .. }
                | crate::input::InputPurpose::Clarification { .. }
        ) && !snapshot.required_pending()
        {
            return Ok(None);
        }
        let selection = crate::settings::SettingsStore::read_only(&self.data_root)?
            .get(
                &self.session.workspace,
                &self.session.id,
                &self.session.provider,
            )?
            .ask_model()?;
        let catalog = match (&selection.model, &admission.question_catalog) {
            (Some(_), Some(catalog)) => catalog.as_slice(),
            (Some(_), None) => {
                anyhow::bail!("question model selection changed before catalog admission")
            }
            (None, _) => &[],
        };
        let selected = selection.resolve(&self.session, catalog)?;
        let visible_text = if let crate::input::InputPurpose::Question {
            question_id,
            message_kind,
            ..
        } = &admission.purpose
        {
            let question = snapshot
                .questions
                .iter()
                .find(|question| &question.id == question_id)
                .context("question discussion source is missing")?;
            let label = match message_kind {
                crate::question::QuestionMessageKind::Clarification => "Clarification",
                crate::question::QuestionMessageKind::Answer => "Answer",
                crate::question::QuestionMessageKind::Correction => "Correction",
                crate::question::QuestionMessageKind::Reply => "Reply",
            };
            format!("{label}: {}", question.content.header)
        } else {
            admission.text.clone()
        };
        let discussion = QuestionDiscussion {
            visible_text,
            previous_usage: self.session.context_usage.clone(),
        };
        self.question_model = Some(selected);
        self.question_discussion = true;
        Ok(Some(discussion))
    }

    /// Restore requested-model inheritance while leaving actual execution model unconfirmed.
    pub(crate) fn finish_question_discussion(
        &mut self,
        discussion: QuestionDiscussion,
    ) -> Result<()> {
        self.question_discussion = false;
        self.question_model = None;
        self.session.resolved_model = None;
        self.session.context_usage = discussion.previous_usage;
        self.save_session()
    }

    /// Apply one admission result under the broker lock and schedule owned I/O.
    pub(crate) fn step_foreground_admission(
        &mut self,
        admission: &mut ForegroundAdmission,
        signal: ForegroundSignal,
    ) -> Result<ForegroundAction> {
        match signal {
            ForegroundSignal::AdmissionRequested => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::Waiting),
                    "unexpected admission request"
                );
                if admission.staged_interaction.is_some() {
                    admission.phase = AdmissionPhase::Prepared;
                    return Ok(ForegroundAction::Wait);
                }
                if matches!(&admission.purpose, crate::input::InputPurpose::User)
                    && self.plan_is_configuring_checks()?
                    && !self.questions.snapshot()?.required_pending()
                {
                    let snapshot = serde_json::to_value(self.snapshot()?)?;
                    if self.advance_configured_plan_now(None)? {
                        admission.command_result = Some(Ok((snapshot, Vec::new())));
                        admission.phase = AdmissionPhase::Prepared;
                        return Ok(ForegroundAction::Wait);
                    }
                }
                if admission.requires_question_catalog(self)? {
                    let job = self.prepare_question_model_catalog()?;
                    admission.phase = AdmissionPhase::Catalog;
                    return Ok(ForegroundAction::Effect(ForegroundJob::QuestionCatalog(
                        Box::new(job),
                    )));
                }
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::QuestionCatalog(result)
                if matches!(admission.phase, AdmissionPhase::TaskCatalog) =>
            {
                let catalog = result?;
                let (permit, preparation) = admission
                    .task_preparation
                    .as_ref()
                    .context("task preparation is missing")?;
                permit.validate(self.task_controller.current()?.as_ref())?;
                admission.task_model_selection =
                    Some(crate::settings::ValidatedModelSelection::executor(
                        &preparation.executor,
                        self.session.service_tier,
                        &self.capability,
                        &catalog,
                    )?);
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::QuestionCatalog(result) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::Catalog),
                    "unexpected question catalog"
                );
                let catalog = result?;
                if admission.requires_question_catalog(self)? {
                    admission.question_catalog = Some(catalog);
                }
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::AdmissionEventsForwarded(result) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::AdmissionForwarding),
                    "unexpected admission event acknowledgment"
                );
                result?;
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::PermissionPublished(result) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::PermissionPublishing),
                    "unexpected permission publication"
                );
                admission.events.extend(result?);
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::PublicationDelivered(events)
                if matches!(
                    admission.phase,
                    AdmissionPhase::CompactStart | AdmissionPhase::CompactFinish
                ) =>
            {
                admission.events.extend(events);
                if admission.failure.is_some() {
                    return Ok(ForegroundAction::Wait);
                }
                if matches!(admission.phase, AdmissionPhase::CompactFinish) {
                    if let Some(error) = admission.task_compaction_failure.take() {
                        return Err(error);
                    }
                    admission.task_compacted = true;
                }
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::PriorObservationReady(result) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::Prior),
                    "unexpected prior observation"
                );
                if let Err(error) = result {
                    return Err(self.abort_admission_prior(admission, error));
                }
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::PriorInitialCompleted(result) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::Prior),
                    "unexpected prior checkpoint"
                );
                let applied = self.apply_prior_initial(
                    admission
                        .prior_finalization
                        .as_mut()
                        .context("prior finalization missing")?,
                    result,
                );
                if let Err(error) = applied {
                    return Err(self.abort_admission_prior(admission, error));
                }
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::PriorFinalCompleted(result) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::Prior),
                    "unexpected prior final capture"
                );
                let outcome = self.apply_prior_final(
                    admission
                        .prior_finalization
                        .as_mut()
                        .context("prior finalization missing")?,
                    result,
                    &mut admission.events,
                );
                match outcome {
                    Ok(action) => self.schedule_prior_action(admission, action),
                    Err(error) => Err(self.abort_admission_prior(admission, error)),
                }
            }
            ForegroundSignal::AdmissionWorkspaceCompleted(result) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::Workspace),
                    "unexpected workspace preparation result"
                );
                self.complete_foreground_workspace(admission, *result)?;
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::TaskCompacted(result) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::CompactRunning),
                    "unexpected task compaction result"
                );
                let state = admission
                    .task_compaction
                    .take()
                    .context("task compaction state is missing")?;
                let (delivery, failure) =
                    self.apply_task_compaction(state, *result, admission.failure.is_none())?;
                admission.task_compaction_failure = failure;
                admission.phase = AdmissionPhase::CompactFinish;
                Ok(ForegroundAction::Effect(ForegroundJob::Publication(
                    delivery,
                )))
            }
            ForegroundSignal::CommandEventsForwarded(result) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::Publishing),
                    "unexpected command event acknowledgment"
                );
                result?;
                let delivery = admission
                    .command_delivery
                    .take()
                    .context("command acceptance delivery is missing")?;
                Ok(ForegroundAction::Effect(ForegroundJob::CommandPublication(
                    delivery,
                )))
            }
            ForegroundSignal::CommandPublished(result) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::Publishing)
                        && admission.command_response.is_some(),
                    "unexpected command publication"
                );
                admission.events.extend(result?);
                admission.admission_published = true;
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::PublicationDelivered(events) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::Publishing),
                    "unexpected admission publication"
                );
                admission.events.extend(events);
                admission.admission_published = true;
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            ForegroundSignal::ProviderPrepared(result) => {
                anyhow::ensure!(
                    matches!(admission.phase, AdmissionPhase::ProviderPrepare),
                    "unexpected provider preparation"
                );
                let engine = result?;
                if admission.failure.is_some() {
                    admission.engine = Some(engine);
                    return Ok(ForegroundAction::Wait);
                }
                let staged = admission
                    .staged_interaction
                    .as_ref()
                    .context("interaction admission is missing")?;
                let runtime = self
                    .exchange_runtime
                    .as_ref()
                    .context("interaction runtime is missing")?;
                anyhow::ensure!(
                    runtime.exchange_id == staged.exchange.id,
                    "provider preparation owner changed"
                );
                if let Some(permit) = &runtime.task_permit {
                    permit.validate(self.task_controller.current()?.as_ref())?;
                }
                admission.provider_prepared = true;
                admission.engine = Some(engine);
                admission.phase = AdmissionPhase::Prepared;
                Ok(ForegroundAction::Wait)
            }
            signal => anyhow::bail!(
                "unexpected {} signal during foreground admission",
                signal.diagnostic_name()
            ),
        }
    }

    /// Capture the catalog request required by question-model selection.
    pub(crate) fn prepare_question_model_catalog(&self) -> Result<QuestionModelCatalogJob> {
        Ok(QuestionModelCatalogJob {
            provider: self.provider.clone(),
            request: self.provider_catalog_request()?,
        })
    }

    /// Capture prompt admission without retaining a broker borrow across external work.
    pub(crate) fn begin_foreground_dispatch(
        &mut self,
        request: Request,
        sink: publication::SessionUpdateSink,
    ) -> Result<TurnTransaction> {
        let scoped = sink.clone();
        self.with_publication_sink(&scoped, |broker| {
            broker.begin_foreground_dispatch_inner(request, sink, None)
        })
    }

    fn begin_foreground_dispatch_inner(
        &mut self,
        request: Request,
        sink: publication::SessionUpdateSink,
        turn: Option<forge_provider_api::forge::TurnInput>,
    ) -> Result<TurnTransaction> {
        anyhow::ensure!(
            RuntimeMethod::decode(&request.method)? == RuntimeMethod::SessionPromptSubmit,
            "foreground dispatch requires a prompt submission"
        );
        self.require_restore_recovered()?;
        let text = required_text(&request.params, "text")?;
        let submission = self.begin_prompt_submission(&request.params)?;
        let purpose = std::mem::take(&mut self.input_purpose);
        Ok(TurnTransaction::Admitting(Box::new(ForegroundAdmission {
            request,
            sink: Some(sink),
            submission: Some(submission),
            input_submission: self.input_submission.take(),
            text,
            attachments: Vec::new(),
            purpose,
            check_owner: None,
            turn,
            command_result: None,
            command_response: None,
            command_delivery: None,
            admission_published: false,
            task_preparation: None,
            task_model_selection: None,
            task_configuration: None,
            task_compaction: None,
            task_compaction_job: None,
            task_compacted: false,
            task_compaction_failure: None,
            workspace_prepared: false,
            prior_finalization: None,
            prior_checked: false,
            question_catalog: None,
            question_discussion: None,
            clarification: None,
            planning: None,
            reset_check_setup: false,
            automatic_check_owner: None,
            completion_checks: None,
            events: Vec::new(),
            staged_interaction: None,
            local_interaction: None,
            provider_prepared: false,
            engine: None,
            failure: None,
            phase: AdmissionPhase::Begin,
            collection: None,
        })))
    }
}

impl HarnessBroker {
    /// Capture provider-facing tools and their task authority before releasing the broker.
    pub(crate) fn prepare_foreground_provider_context(
        &mut self,
        staged: &StagedInteraction,
    ) -> Result<ForegroundProviderContext> {
        // A user message during plan review is a plan discussion; its rules are the kind's fixed
        // instructions, so the user's words reach the model unmodified. The plan task section
        // names the plan, so no active-plan line is needed.
        let input = self.plan_turn_input(staged.input.clone(), staged.mode)?;
        let mut request = self.provider_request(input, staged.mode)?;
        if let Some(configuration) = staged.task_configuration.as_ref() {
            configuration.apply(&self.session, &mut request);
        }
        request.submission = Some(staged.submission.clone());
        let owner = crate::provider::ThreadOwner::root(&self.session.id);
        if let Some(feedback) = self.permission_coordinator.take_timeout_feedback(&owner)? {
            request
                .input
                .push_notice(forge_provider_api::forge::Notice::PermissionTimeout {
                    feedback: feedback.feedback(),
                });
        }
        let policy = request
            .control_context
            .as_ref()
            .and_then(|context| context.permission_policy.clone())
            .context("foreground permission policy is missing")?;
        let (repository, repository_lease) = crate::tools::repository::RepositoryToolScope::open(
            self.session.id.clone(),
            staged.exchange.id.clone(),
            PathBuf::from(&self.session.workspace),
            policy.clone(),
            self.turn_cancellation.requested_flag(),
            Arc::clone(&self.repositories),
            Arc::clone(&self.diff),
        )?;
        let (harness, inspection_lease) = crate::tools::session::HarnessInspectionScope::open(
            self.session.clone(),
            self.data_root.clone(),
            self.permission_store
                .read()
                .map_err(|_| anyhow::anyhow!("permission store lock poisoned"))?
                .open()
                .0,
            policy.clone(),
            self.turn_cancellation.requested_flag(),
            self.trace.clone(),
        )?;
        let (lsp, lsp_lease) = self.lsp.scope(
            self.session.id.clone(),
            staged.exchange.id.clone(),
            self.data_root.clone(),
            PathBuf::from(&self.session.workspace),
            policy,
            self.turn_cancellation.subscribe(),
        );
        if let Some(context) = &mut request.control_context {
            context.lsp = Some(lsp);
            context.repository = Some(repository);
            context.harness = Some(harness);
            context.has_active_elicitation |= staged.exchange.elicitation().is_some();
        }
        let input_id = staged.submission.record()?.input_message_id;
        let task = self.task_controller.current()?.filter(|task| {
            (task.kind() != crate::task::TaskKind::Implement
                || staged.mode == PromptMode::ExecutePlan)
                && (task.entry_accepted()
                    || task
                        .entry
                        .as_ref()
                        .is_some_and(|entry| Some(entry.id.as_str()) == input_id.as_deref()))
        });
        let task_permit = task.as_ref().map(|task| task.permit());
        let execution_id = task.as_ref().and_then(|task| match &task.workflow {
            crate::task::WorkflowSnapshot::Implement { execution } => {
                Some(execution.record.id.clone())
            }
            _ => None,
        });
        let entry_id = task
            .as_ref()
            .and_then(|task| task.entry.as_ref())
            .map(|entry| entry.id.clone());
        self.trace.record(
            &self.session.id,
            "model.requested",
            serde_json::to_value(&request)?,
        );
        Ok(ForegroundProviderContext {
            request,
            repository_lease,
            inspection_lease,
            lsp_lease,
            task_permit,
            execution_id,
            entry_id,
        })
    }
}

impl HarnessBroker {
    /// Continue a detached required tool answer under its original exchange and task authority.
    fn prepare_required_question_continuation(
        &mut self,
        admission: &mut ForegroundAdmission,
    ) -> Result<Option<StagedInteraction>> {
        let crate::input::InputPurpose::Question {
            question_id,
            message_kind: crate::question::QuestionMessageKind::Answer,
            ..
        } = &admission.purpose
        else {
            return Ok(None);
        };
        let snapshot = self.questions.snapshot()?;
        let question = snapshot
            .questions
            .iter()
            .find(|question| &question.id == question_id)
            .context("required answer source is missing")?;
        if question.requirement != crate::question::QuestionRequirement::Required
            || question.delivery != crate::question::QuestionDelivery::ToolResult
        {
            return Ok(None);
        }
        // Validate the original owner before changing exchange or model state.
        let exchange = match self.owner_current_exchange()? {
            Some(exchange) => exchange,
            None => self
                .store
                .latest_exchange(&self.session.id)?
                .context("required answer lost its originating exchange")?,
        };
        anyhow::ensure!(
            exchange.id == question.exchange_id,
            "required answer cannot replace a newer exchange"
        );
        let task = self.task_controller.current()?;
        anyhow::ensure!(
            task.as_ref().map(|task| task.id.as_str()) == question.task_id.as_deref(),
            "required answer task authority changed"
        );
        anyhow::ensure!(
            task.as_ref().is_none_or(|task| task.entry_accepted()
                && matches!(
                    task.status(),
                    crate::task::TaskStatus::Running | crate::task::TaskStatus::Waiting
                )),
            "required answer task is no longer active"
        );

        let mode = match task.as_ref().map(|task| &task.workflow) {
            Some(crate::task::WorkflowSnapshot::Plan { plan })
                if plan.artifact.state == PlanState::ConfiguringChecks =>
            {
                self.check_setup = true;
                admission.reset_check_setup = true;
                PromptMode::Chat
            }
            Some(crate::task::WorkflowSnapshot::Plan { plan })
                if plan.artifact.state == PlanState::AwaitingReview =>
            {
                PromptMode::PlanDiscussion
            }
            Some(crate::task::WorkflowSnapshot::Plan { .. }) => PromptMode::Plan,
            Some(crate::task::WorkflowSnapshot::Implement { .. }) => PromptMode::ExecutePlan,
            Some(crate::task::WorkflowSnapshot::Goal { .. }) => PromptMode::GoalContinuation,
            None => PromptMode::Chat,
        };
        if let Some(task) = task.as_ref() {
            admission.planning = self.planning_context(task, mode)?;
        }

        let text = admission.text.clone();
        let input = match &admission.purpose {
            crate::input::InputPurpose::Question {
                reply,
                additional_replies,
                ..
            } => ProviderInput::question_replies(reply, additional_replies),
            _ => ProviderInput::from_user_text(text.clone()),
        };
        // Bind the authorization to the exact prepared answer under the open exchange.
        let staged = {
            let selected = crate::provider::ExchangeId::from(exchange.id);
            self.stage_foreground_with_decision(
                &text,
                mode,
                None,
                input,
                Some(&selected),
                Some(question),
            )
        }?;
        Ok(Some(staged))
    }

    /// Normalize a prompt into the same exchange mode and origin as legacy admission.
    fn normalize_foreground_interaction(
        &mut self,
        admission: &mut ForegroundAdmission,
    ) -> Result<StagedInteraction> {
        let text = admission.text.clone();
        if let Some(owner) = &admission.check_owner {
            let mode = self.task_prompt_mode()?;
            if let Some(task) = self.task_controller.current()? {
                admission.planning = self.planning_context(&task, mode)?;
            }
            let mut staged = self.stage_selected_foreground_interaction(
                &text,
                mode,
                None,
                ProviderInput::from_user_text(text.clone()),
                Some(owner),
            )?;
            staged.resumed_user_steer = true;
            return Ok(staged);
        }
        let status_diff = admission
            .turn
            .as_ref()
            .filter(|turn| {
                matches!(
                    turn.kind(),
                    forge_provider_api::forge::TurnKind::StatusDiff { .. }
                )
            })
            .cloned();
        if let crate::input::InputPurpose::CheckResult { exchange_id, .. }
        | crate::input::InputPurpose::ChildResults { exchange_id } = &admission.purpose
        {
            let target = crate::provider::ExchangeId::from(exchange_id.clone());
            let turn = admission
                .turn
                .clone()
                .context("result continuation lost its typed input")?;
            let mode = self.task_prompt_mode()?;
            if let Some(task) = self.task_controller.current()? {
                admission.planning = self.planning_context(&task, mode)?;
            }
            return self.stage_selected_foreground_interaction(
                &text,
                mode,
                None,
                ProviderInput::new(turn),
                Some(&target),
            );
        }
        if let Some(staged) = self.prepare_selected_clarification(admission)? {
            return Ok(staged);
        }
        if let Some(staged) = self.prepare_required_question_continuation(admission)? {
            return Ok(staged);
        }
        if let Some(discussion) = self.prepare_question_discussion(admission)? {
            let visible = discussion.visible_text.clone();
            admission.question_discussion = Some(discussion);
            let input = match &admission.purpose {
                crate::input::InputPurpose::Question {
                    reply,
                    additional_replies,
                    ..
                } => ProviderInput::question_replies(reply, additional_replies),
                _ => status_diff
                    .map_or_else(|| ProviderInput::from_user_text(text), ProviderInput::new),
            };
            return self.stage_foreground_interaction(
                &visible,
                PromptMode::Chat,
                Some(&ExchangeAdmission::chat(visible.clone())),
                input,
            );
        }
        if matches!(
            &admission.purpose,
            crate::input::InputPurpose::QuestionContinuation { .. }
                | crate::input::InputPurpose::ExplicitQuestionContinuation { .. }
        ) {
            anyhow::ensure!(
                self.task_controller.current()?.is_none(),
                "question continuation cannot replace an active task"
            );
            let input = admission.turn.clone().map_or_else(
                || ProviderInput::from_user_text(text.clone()),
                ProviderInput::new,
            );
            return self.stage_foreground_interaction(
                &text,
                PromptMode::Chat,
                Some(&ExchangeAdmission::chat(text.clone())),
                input,
            );
        }
        let task_input = match &admission.purpose {
            crate::input::InputPurpose::TaskEntry {
                revision, start, ..
            } => Some((
                revision,
                match start {
                    Some(start) => crate::exchange::ExchangeOpening::TaskStarted {
                        start: start.clone(),
                    },
                    None => {
                        crate::exchange::ExchangeOpening::task_continuation("The task was resumed")
                    }
                },
            )),
            crate::input::InputPurpose::TaskContinuation {
                revision, reason, ..
            } => Some((
                revision,
                crate::exchange::ExchangeOpening::task_continuation(reason.clone()),
            )),
            _ => None,
        };
        if let Some((revision, origin)) = task_input {
            let task = self
                .task_controller
                .current()?
                .context("task input was cleared before dispatch")?;
            anyhow::ensure!(
                &task.revision == revision,
                "task input was replaced before dispatch"
            );
            let task_entry = if matches!(
                &admission.purpose,
                crate::input::InputPurpose::TaskEntry { .. }
            ) {
                task.entry.as_ref()
            } else {
                None
            };
            // A review decision that starts its own exchange names the decision, not a resume.
            let origin = match (&origin, task_entry) {
                (crate::exchange::ExchangeOpening::TaskContinuation { .. }, Some(entry))
                    if matches!(
                        &admission.purpose,
                        crate::input::InputPurpose::TaskEntry { start: None, .. }
                    ) && PlanPrompt::is_review_decision(&entry.instruction) =>
                {
                    crate::exchange::ExchangeOpening::task_continuation(entry.instruction.label())
                }
                _ => origin,
            };
            let mut exchange_admission = ExchangeAdmission::chat(text.clone());
            exchange_admission.opening = origin;
            if task_entry.is_some_and(|entry| PlanPrompt::is_revision_request(&entry.instruction)) {
                let plan_id = match &task.workflow {
                    crate::task::WorkflowSnapshot::Plan { plan } => &plan.artifact.id,
                    crate::task::WorkflowSnapshot::Implement { execution } => {
                        &execution.record.plan_id
                    }
                    crate::task::WorkflowSnapshot::Goal { .. } => {
                        anyhow::bail!("revision entry requires a plan")
                    }
                };
                exchange_admission.plan_event_id = self
                    .store
                    .unanchored_revision_request(&self.session.id, plan_id)?;
            }
            let mode = match &task.workflow {
                crate::task::WorkflowSnapshot::Plan { plan }
                    if plan.artifact.state == PlanState::ConfiguringChecks =>
                {
                    self.check_setup = true;
                    admission.reset_check_setup = true;
                    PromptMode::Chat
                }
                crate::task::WorkflowSnapshot::Plan { plan }
                    if plan.artifact.state == PlanState::AwaitingReview =>
                {
                    PromptMode::PlanDiscussion
                }
                crate::task::WorkflowSnapshot::Plan { .. } => PromptMode::Plan,
                _ if task.kind() == crate::task::TaskKind::Implement => PromptMode::ExecutePlan,
                _ => PromptMode::GoalContinuation,
            };
            admission.planning = self.planning_context(&task, mode)?;
            // The queued message's text is only a label; the task holds the typed input.
            let typed = admission.turn.clone().or_else(|| match &admission.purpose {
                crate::input::InputPurpose::TaskEntry { .. } => {
                    task.entry.as_ref().map(|entry| entry.instruction.clone())
                }
                _ => task
                    .turn
                    .as_ref()
                    .and_then(|turn| turn.continuation.as_ref())
                    .and_then(|continuation| continuation.work.instruction().cloned()),
            });
            let input = typed.map_or_else(
                || ProviderInput::from_user_text(text.clone()),
                ProviderInput::new,
            );
            return self.stage_foreground_interaction(
                &text,
                mode,
                Some(&exchange_admission),
                input,
            );
        }
        anyhow::ensure!(
            matches!(&admission.purpose, crate::input::InputPurpose::User),
            "unsupported prompt purpose"
        );
        // A message during an Execute task is an execution discussion: the turn carries the
        // execute task section and plan tools whatever the execution's state, so the model
        // never reads "no task" while the editor shows the execution. Tools that change the
        // execution still refuse while it is paused, blocked, or waiting for its entry.
        if self
            .task_controller
            .current()?
            .is_some_and(|task| task.kind() == crate::task::TaskKind::Implement)
        {
            return self.stage_foreground_interaction(
                &text,
                PromptMode::ExecutePlan,
                Some(&ExchangeAdmission::chat(text.clone())),
                status_diff.map_or_else(|| ProviderInput::parse(&text), ProviderInput::new),
            );
        }
        // A task that is not running takes a typed prompt as conversation: a paused task, one
        // whose entry was not accepted, and a plan whose generation stopped at its limits. The
        // stopped plan once refused the prompt as a failed turn, which restarted the provider and
        // left the prompt failed in a paused queue; the model now reads it, and `/plan retry`
        // resumes planning with it in the conversation.
        if self.task_controller.current()?.is_some_and(|task| {
            task.status() == crate::task::TaskStatus::Paused
                || !task.entry_accepted()
                || matches!(&task.workflow, crate::task::WorkflowSnapshot::Plan { plan }
                    if plan.artifact.state == PlanState::Failed)
        }) {
            return self.stage_foreground_interaction(
                &text,
                PromptMode::Chat,
                Some(&ExchangeAdmission::chat(text.clone())),
                status_diff.map_or_else(|| ProviderInput::parse(&text), ProviderInput::new),
            );
        }
        let runtime = self.observer.admission.runtime()?;
        let active_plan = runtime.active_plan.as_deref();
        if active_plan.is_some_and(|plan| plan.state == PlanState::AwaitingInput)
            || self.questions.has_interaction()
        {
            return Err(crate::broker::PromptRefused(
                "question clarification requires an explicit source and question revision".into(),
            )
            .into());
        }
        if let Some(plan) = active_plan.filter(|plan| plan.state == PlanState::ConfiguringChecks) {
            let exchange_admission = ExchangeAdmission::chat(text.clone());
            self.check_setup = true;
            admission.reset_check_setup = true;
            let prompt = PlanPrompt::checks_setup(&plan.request);
            if let Some(task) = self.task_controller.current()? {
                admission.planning = self.planning_context(&task, PromptMode::Chat)?;
            }
            return self.stage_foreground_interaction(
                &prompt.label(),
                PromptMode::Chat,
                Some(&exchange_admission),
                ProviderInput::new(prompt),
            );
        }
        let mode = if self.current_task_is_plan()?
            && active_plan.is_some_and(|plan| {
                matches!(plan.state, PlanState::Generating | PlanState::Revising)
            }) {
            PromptMode::Plan
        } else if self.current_task_is_plan()?
            && active_plan.is_some_and(|plan| plan.state == PlanState::AwaitingReview)
        {
            PromptMode::PlanDiscussion
        } else {
            PromptMode::Chat
        };
        if mode == PromptMode::PlanDiscussion {
            let task = self
                .task_controller
                .current()?
                .context("planning requires an active task")?;
            admission.planning = self.planning_context(&task, mode)?;
        }
        // In Plan and plan-discussion modes the `<task kind="plan">` section names the plan, so
        // the user's message is sent as typed.
        let input = status_diff.map_or_else(|| ProviderInput::parse(&text), ProviderInput::new);
        self.stage_foreground_interaction(
            &text,
            mode,
            Some(&ExchangeAdmission::chat(text.clone())),
            input,
        )
    }
}

impl HarnessBroker {
    /// Advance admission only after each owned presentation and preparation has completed.
    pub(crate) fn admit_prepared_foreground(
        &mut self,
        dispatch: &mut TurnTransaction,
    ) -> Result<ForegroundAction> {
        let TurnTransaction::Admitting(admission) = dispatch else {
            anyhow::bail!("foreground admission has no owner");
        };
        if admission.collection.is_some() {
            return Ok(ForegroundAction::Wait);
        }
        if admission.command_result.is_some() {
            let action = self.prepare_foreground_command(admission)?;
            admission.phase = AdmissionPhase::Publishing;
            return Ok(action);
        }
        if admission.command_response.is_some() && admission.admission_published {
            let mut response = admission
                .command_response
                .take()
                .expect("response checked above");
            response.event.append(&mut admission.events);
            *dispatch = TurnTransaction::Done(response);
            return Ok(ForegroundAction::Finish);
        }
        if admission.staged_interaction.is_none() {
            if let Some(task) = self.task_controller.current()? {
                let input_id = self
                    .input_submission
                    .as_ref()
                    .map(|submission| submission.record())
                    .transpose()?
                    .and_then(|record| record.input_message_id);
                if let Some(preparation) = task
                    .entry
                    .as_ref()
                    // The admitted input names its task entry by purpose; the native receipt
                    // carries the same identity once the input queue has recorded it.
                    .filter(|entry| {
                        input_id.as_deref() == Some(entry.id.as_str())
                            || matches!(&admission.purpose,
                                crate::input::InputPurpose::TaskEntry { id, .. } if id == &entry.id)
                    })
                    .and_then(|entry| entry.execution.clone())
                {
                    let permit = task.permit();
                    if admission.task_preparation.is_none() {
                        admission.task_preparation = Some((permit.clone(), preparation.clone()));
                    }
                    let (captured, saved) = admission
                        .task_preparation
                        .as_ref()
                        .expect("preparation captured");
                    captured.validate(Some(&task))?;
                    anyhow::ensure!(saved == &preparation, "task execution preparation changed");
                    if preparation.executor.enabled && admission.task_model_selection.is_none() {
                        anyhow::ensure!(
                            self.capability.model_selection,
                            "current provider does not support model selection"
                        );
                        let job = self.prepare_question_model_catalog()?;
                        admission.phase = AdmissionPhase::TaskCatalog;
                        return Ok(ForegroundAction::Effect(ForegroundJob::QuestionCatalog(
                            Box::new(job),
                        )));
                    }
                    if preparation.compact && !admission.task_compacted {
                        if let Some(job) = admission.task_compaction_job.take() {
                            admission.phase = AdmissionPhase::CompactRunning;
                            return Ok(ForegroundAction::Effect(ForegroundJob::TaskCompaction(
                                Box::new(job),
                            )));
                        }
                        let (state, job, delivery) =
                            self.prepare_task_compaction(permit.clone())?;
                        admission.task_compaction = Some(state);
                        admission.task_compaction_job = Some(job);
                        admission.phase = AdmissionPhase::CompactStart;
                        return Ok(ForegroundAction::Effect(ForegroundJob::Publication(
                            delivery,
                        )));
                    }
                    // The review answer governs every invocation of the task, including
                    // continuations, Verify, and resumed phases, so it becomes the session's
                    // approval mode through the permission authority that `/allow` uses. A
                    // per-invocation override would revert after the entry turn and leave the
                    // winbar showing a mode that no longer applied.
                    if self.session.approval_mode != preparation.approval_mode {
                        let captured = self.prepare_permission_configuration(&json!({
                            "change": crate::task::PermissionChange::SetApproval {
                                mode: preparation.approval_mode,
                            },
                        }))?;
                        let result = self.commit_permission_configuration(captured)?;
                        admission.phase = AdmissionPhase::PermissionPublishing;
                        return Ok(ForegroundAction::Effect(
                            ForegroundJob::PermissionPublication(result.delivery),
                        ));
                    }
                    admission.task_configuration = Some(TaskInvocationConfiguration {
                        model: if preparation.executor.enabled {
                            Some(
                                admission
                                    .task_model_selection
                                    .take()
                                    .context("executor model selection is not prepared")?,
                            )
                        } else {
                            None
                        },
                    });
                    self.task_controller.apply(
                        &mut self.store,
                        &permit,
                        crate::task::TaskEvent::EntryPreparationFinished,
                        self.clock.now_ms(),
                    )?;
                    admission.task_preparation = None;
                }
            }
            // Admission may change the active workflow's artifacts before the native turn starts.
            let artifact_before = admission
                .submission
                .as_ref()
                .map(|_| self.observer.admission.runtime())
                .transpose()?;
            let previous = std::mem::replace(
                &mut self.submitted_attachments,
                admission.attachments.clone(),
            );
            let staged = if let Some((mode, display, input)) = admission.local_interaction.take() {
                self.stage_foreground_interaction(&admission.text, mode, display.as_ref(), input)
            } else {
                self.normalize_foreground_interaction(admission)
            };
            self.submitted_attachments = previous;
            if let Some((submission, before)) = admission.submission.as_mut().zip(artifact_before) {
                let after = self.observer.admission.runtime()?;
                if !Arc::ptr_eq(&before, &after) {
                    let selected_execution =
                        |runtime: &crate::storage::admission::RuntimeSnapshot| {
                            runtime
                                .active_task
                                .as_ref()
                                .and_then(|task| match &task.workflow {
                                    crate::task::WorkflowSnapshot::Implement { execution } => {
                                        Some(execution.record.clone())
                                    }
                                    crate::task::WorkflowSnapshot::Goal { .. }
                                    | crate::task::WorkflowSnapshot::Plan { .. } => None,
                                })
                                .into_iter()
                                .collect()
                        };
                    submission.snapshot.plan = crate::broker::PromptArtifactChange::capture(
                        before.active_plan.as_deref().cloned().into_iter().collect(),
                        after.active_plan.as_deref().cloned().into_iter().collect(),
                        |plan| &plan.id,
                    )?;
                    submission.snapshot.execution = crate::broker::PromptArtifactChange::capture(
                        selected_execution(&before),
                        selected_execution(&after),
                        |execution| &execution.id,
                    )?;
                }
            }
            let mut staged = match staged {
                // A refused prompt settles like a rejected command: no turn ran, so none fails
                // and the provider is not restarted, and the response carries the reason.
                Err(error) if error.is::<crate::broker::PromptRefused>() => {
                    admission.command_result = Some(Err(error));
                    let action = self.prepare_foreground_command(admission)?;
                    admission.phase = AdmissionPhase::Publishing;
                    return Ok(action);
                }
                staged => staged?,
            };
            if !admission.attachments.is_empty() {
                staged.input = staged.input.with_attachments(admission.attachments.clone());
            }
            staged.task_configuration = admission.task_configuration.take();
            admission.staged_interaction = Some(staged);
        }
        if !admission.admission_published {
            let staged = admission.staged_interaction.as_mut().expect("staged above");
            admission.events.append(&mut staged.events);
            let effects = std::mem::take(&mut staged.effects);
            let delivery =
                self.prepare_provider_delivery(AppliedProviderEvent::Effects(effects))?;
            admission.phase = AdmissionPhase::Publishing;
            return Ok(ForegroundAction::Effect(ForegroundJob::Publication(
                delivery,
            )));
        }
        if !admission.provider_prepared {
            if !admission.prior_checked {
                if admission.prior_finalization.is_none() {
                    admission.prior_finalization = self.begin_prior_finalization()?;
                }
                if let Some(state) = admission.prior_finalization.as_mut() {
                    let action = self.advance_prior_finalization(state, &mut admission.events);
                    return match action {
                        Ok(action) => self.schedule_prior_action(admission, action),
                        Err(error) => Err(self.abort_admission_prior(admission, error)),
                    };
                }
                admission.prior_checked = true;
            }
            if !admission.events.is_empty() {
                let events = std::mem::take(&mut admission.events);
                admission.phase = AdmissionPhase::AdmissionForwarding;
                return Ok(ForegroundAction::Effect(ForegroundJob::AdmissionEvents(
                    events,
                )));
            }
            self.activate_staged_runtime(admission)?;
            if !admission.workspace_prepared {
                if let Some(action) = self.prepare_foreground_workspace(admission)? {
                    admission.phase = AdmissionPhase::Workspace;
                    return Ok(action);
                }
                admission.workspace_prepared = true;
            }
            return self.start_foreground_provider_prepare(admission);
        }
        let engine = admission
            .engine
            .as_ref()
            .context("prepared provider engine is missing")?
            .clone();
        let transaction =
            self.construct_foreground_transaction(&mut admission.staged_interaction, engine)?;
        admission.engine.take();
        let TurnTransaction::Admitting(admission) =
            std::mem::replace(dispatch, TurnTransaction::Transitioning)
        else {
            unreachable!();
        };
        *dispatch = TurnTransaction::Running {
            transaction: Box::new(transaction),
            admission,
        };
        Ok(ForegroundAction::Wait)
    }
}

impl HarnessBroker {
    /// Persist the start of task-entry compaction and return its unlocked native job.
    pub(crate) fn prepare_task_compaction(
        &mut self,
        permit: crate::task::TaskPermit,
    ) -> Result<(TaskCompaction, TaskCompactionJob, PendingProviderDelivery)> {
        permit.validate(self.task_controller.current()?.as_ref())?;
        anyhow::ensure!(
            self.capability.native_compact,
            "current provider does not support context compaction"
        );
        let thread_id = self
            .session
            .provider_session_id
            .clone()
            .context("current session has no provider conversation to compact")?;
        let now = self.clock.now_ms();
        let compaction = crate::provider::Compaction {
            id: Uuid::new_v4().to_string(),
            thread_id,
            state: crate::provider::CompactionState::Running,
            manual: true,
            started_at_ms: Some(now),
            completed_at_ms: None,
            result: crate::provider::CompactionResult {
                context_tokens_before: self.session.context_usage.as_ref().map(|usage| usage.used),
                ..Default::default()
            },
        };
        let record = SessionEventRecord {
            id: format!("{}:compaction:{}", self.session.id, compaction.id),
            session_id: self.session.id.clone(),
            owner: crate::timeline::TimelineOwner::session(&self.session.id),
            created_at_ms: now,
            detail: SessionEventKind::Compaction {
                compaction: compaction.clone().into(),
            },
        };
        let request = crate::provider::ProviderCompactionRequest {
            id: compaction.id.clone(),
            request: self.provider_request(ProviderInput::from_user_text(""), PromptMode::Chat)?,
        };
        self.store.save_session_event(&record)?;
        let patch = self.reconcile_timeline()?;
        let delivery = self.prepare_provider_delivery(AppliedProviderEvent::Timeline(patch))?;
        Ok((
            TaskCompaction {
                permit,
                compaction,
                record,
            },
            TaskCompactionJob {
                provider: self.provider.clone(),
                request,
            },
            delivery,
        ))
    }

    /// Persist compaction result and fence task/session authority before applying native metadata.
    pub(crate) fn apply_task_compaction(
        &mut self,
        mut state: TaskCompaction,
        result: Result<crate::provider::Compaction, crate::provider::ProviderError>,
        allow_metadata: bool,
    ) -> Result<(PendingProviderDelivery, Option<anyhow::Error>)> {
        state.compaction.completed_at_ms = Some(self.clock.now_ms());
        let evidence = match result {
            Ok(evidence) => evidence,
            Err(error) => {
                state.compaction.state = crate::provider::CompactionState::Failed;
                state.compaction.result.error = Some(crate::provider::lifecycle_error::diagnostic(
                    forge_provider_api::ProviderOperation::ThreadCompact,
                    &error,
                ));
                state.record.detail = SessionEventKind::Compaction {
                    compaction: state.compaction.into(),
                };
                self.store.save_session_event(&state.record)?;
                let patch = self.reconcile_timeline()?;
                return Ok((
                    self.prepare_provider_delivery(AppliedProviderEvent::Timeline(patch))?,
                    Some(error.into()),
                ));
            }
        };
        let authority = state
            .permit
            .validate(self.task_controller.current()?.as_ref())
            .and_then(|()| {
                anyhow::ensure!(
                    self.session.provider_session_id.as_deref()
                        == Some(state.compaction.thread_id.as_str()),
                    "provider conversation changed during task compaction"
                );
                Ok(())
            });
        let settlement =
            crate::broker::compaction::apply_compaction_evidence(&mut state.compaction, evidence);
        state.record.detail = SessionEventKind::Compaction {
            compaction: state.compaction.clone().into(),
        };
        self.store.save_session_event(&state.record)?;
        let failure = authority
            .err()
            .or_else(|| settlement.err().map(anyhow::Error::from));
        if failure.is_some() || !allow_metadata {
            let patch = self.reconcile_timeline()?;
            return Ok((
                self.prepare_provider_delivery(AppliedProviderEvent::Timeline(patch))?,
                failure,
            ));
        }
        self.apply_compaction_context(&state.compaction)?;
        let snapshot = self.snapshot()?;
        let patch = self.reconcile_timeline()?;
        let delivery = self.prepare_provider_delivery(AppliedProviderEvent::Effects(vec![
            AppliedProviderEvent::Timeline(patch),
            AppliedProviderEvent::Update(SessionUpdate::ContextCompacted {
                snapshot: Box::new(snapshot),
            }),
        ]))?;
        Ok((delivery, None))
    }
}

impl HarnessBroker {
    fn abort_admission_prior(
        &mut self,
        admission: &mut ForegroundAdmission,
        error: anyhow::Error,
    ) -> anyhow::Error {
        if let Some(mut prior) = admission.prior_finalization.take()
            && let Err(cleanup) = self.abort_prior_finalization(&mut prior, &error)
        {
            return error.context(format!("prior finalization cleanup failed: {cleanup:#}"));
        }
        error
    }

    fn schedule_prior_action(
        &mut self,
        admission: &mut ForegroundAdmission,
        action: prior_finalization::PriorFinalizationAction,
    ) -> Result<ForegroundAction> {
        use prior_finalization::PriorFinalizationAction;
        let job = match action {
            PriorFinalizationAction::Ready => {
                // Several exchanges can await finalization, such as an interrupted
                // exchange and an admission whose baseline capture then failed. Leave
                // the check open so the next pass settles any remaining one before
                // `activate_staged_runtime` requires that none is pending.
                admission.prior_finalization = None;
                admission.phase = AdmissionPhase::Prepared;
                return Ok(ForegroundAction::Wait);
            }
            PriorFinalizationAction::Wait(job) => ForegroundJob::PriorObservation(job),
            PriorFinalizationAction::Initial(job) => ForegroundJob::PriorInitial(job),
            PriorFinalizationAction::Final(job) => ForegroundJob::PriorFinal(job),
        };
        admission.phase = AdmissionPhase::Prior;
        Ok(ForegroundAction::Effect(job))
    }
}

impl HarnessBroker {
    /// Capture planning postprocessing evidence for a planning, plan-discussion, or check-setup
    /// turn of a Plan task. Check setup runs in Chat mode, yet its completion must still advance
    /// the retained plan, so setup turns carry their starting configuration digest.
    pub(in crate::broker) fn planning_context(
        &self,
        task: &crate::task::Task,
        mode: PromptMode,
    ) -> Result<Option<PlanningContext>> {
        let crate::task::WorkflowSnapshot::Plan { plan } = &task.workflow else {
            return Ok(None);
        };
        let configures_checks = plan.artifact.state == PlanState::ConfiguringChecks;
        if !configures_checks && !matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion) {
            return Ok(None);
        }
        let plan_id = plan.artifact.id.clone();
        let before_version = self
            .plan_file
            .read_working_document(&self.session.id, &plan_id)?
            .version;
        Ok(Some(PlanningContext {
            plan_id,
            permit: task.permit(),
            before_version,
            discussion: plan.artifact.state == PlanState::AwaitingReview,
            configures_checks,
        }))
    }
}

impl HarnessBroker {
    /// Drop approval-timeout feedback that a normally completed exchange already answered.
    ///
    /// The provider receives an expiry as the tool's rejection inside the running turn. When
    /// that turn then completes normally, the model has already answered it, and a continuation
    /// would start a second exchange that repeats the answer. The exchange's own transcript keeps
    /// the timed-out request beside its tool row.
    pub(crate) fn discard_answered_timeout_feedback(
        &self,
        interaction: &crate::exchange::Exchange,
    ) -> Result<()> {
        if interaction.state() != crate::exchange::ExchangeState::Complete
            || !crate::task::latest_turn_completed_normally(interaction)
        {
            return Ok(());
        }
        let turns = interaction
            .turn
            .iter()
            .map(|turn| {
                (
                    turn.provider().thread_id.clone(),
                    turn.provider().turn_id.clone(),
                )
            })
            .collect::<Vec<_>>();
        self.permission_coordinator
            .discard_settled_timeout_feedback(
                &crate::provider::ThreadOwner::root(&self.session.id),
                &turns,
            )
    }

    /// Stage approval-timeout feedback without borrowing broker state across provider work.
    pub(crate) fn begin_approval_timeout_dispatch(
        &mut self,
        sink: publication::SessionUpdateSink,
    ) -> Result<(Option<TurnTransaction>, PendingProviderDelivery)> {
        let owner = crate::provider::ThreadOwner::root(&self.session.id);
        let feedback = self.permission_coordinator.take_timeout_feedback(&owner)?;
        let mut dispatch = None;
        if let Some(feedback) = feedback {
            // Normal settlement discards this feedback. When a different turn starts first,
            // that turn takes it, so automatic dispatch uses the latest executed exchange.
            let (display, completed_turn) = {
                let presentation = self
                    .presentation
                    .lock()
                    .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?;
                let exchange = presentation.latest_executed_root_exchange();
                (
                    feedback.display(exchange)?,
                    exchange
                        .filter(|exchange| {
                            exchange.is_finished() && feedback.belongs_to_exchange(exchange)
                        })
                        .map(|exchange| crate::task::TaskTurnId {
                            exchange_ordinal: exchange.ordinal,
                            turn_ordinal: exchange.turn.len(),
                        }),
                )
            };
            let feedback = feedback.feedback();
            if let Some(task) = self.task_controller.current()? {
                if let Some(source) = completed_turn
                    && matches!(
                        task.status(),
                        crate::task::TaskStatus::Running | crate::task::TaskStatus::Waiting
                    )
                {
                    self.task_controller.continuation_timeout_record(
                        &mut self.store,
                        &task.permit(),
                        &source,
                        feedback,
                        display,
                        self.clock.now_ms(),
                    )?;
                }
            } else {
                anyhow::ensure!(
                    self.prompt_admission.is_none(),
                    "another prompt admission is active"
                );
                let previous_purpose = std::mem::take(&mut self.input_purpose);
                let previous_submission = self.input_submission.take();
                let staged = (|| {
                    let request = Request {
                        id: 0,
                        method: "session.active.prompt.submit".into(),
                        params: json!({"text":feedback.clone()}),
                    };
                    let mut owned = self.begin_foreground_dispatch(request, sink.clone())?;
                    let mut admission = ExchangeAdmission::chat(display.clone());
                    admission.opening = crate::exchange::ExchangeOpening::task_continuation(
                        "An approval timed out",
                    );
                    let interaction = self.stage_foreground_interaction(
                        &display,
                        PromptMode::Chat,
                        Some(&admission),
                        ProviderInput::kind(
                            forge_provider_api::forge::TurnKind::PermissionTimeout {
                                feedback: feedback.clone(),
                            },
                        ),
                    )?;
                    let TurnTransaction::Admitting(state) = &mut owned else {
                        unreachable!()
                    };
                    state.staged_interaction = Some(interaction);
                    state.phase = AdmissionPhase::Prepared;
                    Ok::<_, anyhow::Error>(owned)
                })();
                self.input_purpose = previous_purpose;
                self.input_submission = previous_submission;
                dispatch = Some(staged?);
            }
        }
        self.refresh_input_schedule()?;
        let patch = self.reconcile_after_dispatch()?;
        let delivery = self.prepare_provider_delivery(AppliedProviderEvent::Timeline(patch))?;
        Ok((dispatch, delivery))
    }
}

impl HarnessBroker {
    /// Get the still-resident exchange whose provider turn is waiting for a continuation.
    pub(crate) fn waiting_exchange_id(&self) -> Option<&str> {
        self.exchange_runtime
            .as_ref()?
            .waiting
            .as_ref()
            .map(|exchange| exchange.id.as_str())
    }

    /// Start one prepared native submission with owned observation, tools, and task provenance.
    pub(crate) fn construct_foreground_transaction(
        &mut self,
        staged_interaction: &mut Option<StagedInteraction>,
        engine: Arc<crate::provider::session_execution::SessionExecution>,
    ) -> Result<ForegroundTransaction> {
        anyhow::ensure!(
            self.pending_host_settlement.is_none(),
            "prior host settlement is still pending"
        );
        let staged = staged_interaction
            .as_ref()
            .context("staged interaction is missing")?;
        let mode = staged.mode;
        let ForegroundProviderContext {
            mut request,
            repository_lease,
            inspection_lease,
            lsp_lease,
            task_permit,
            execution_id: dispatched_execution_id,
            entry_id,
        } = self.prepare_foreground_provider_context(staged)?;
        if let Some(prepared_execution) = staged.prepared_execution.as_ref() {
            anyhow::ensure!(
                Arc::ptr_eq(prepared_execution, &engine),
                "prepared continuation execution owner changed"
            );
        }
        let (live_host_sender, live_host_receiver) =
            crate::provider::LiveHostEffectSender::channel();
        if let Some(context) = request.control_context.as_mut() {
            context.live_host_effects = Some(live_host_sender);
        }
        let sent_input = staged.submission.record()?.input_message_id;
        if let Some(id) = &sent_input
            && self.pending.contains(id)
        {
            request.pending_message_ids.push(id.clone());
        }
        for id in request.input.turn().restarted_steering_ids() {
            if self.pending.contains(id)
                && !request.pending_message_ids.iter().any(|sent| sent == id)
            {
                request.pending_message_ids.push(id.to_owned());
            }
        }
        if staged.exchange.turn.is_empty() {
            self.include_pending_input(&mut request, sent_input.as_deref(), task_permit.as_ref())?;
        } else {
            let mut deliverables = Vec::new();
            for pending in self.pending.snapshot() {
                if request.pending_message_ids.contains(&pending.id)
                    || self.pending.awaits_tool_confirmation(&pending.id)
                    || !self.submission_store.pending_delivery_ready(
                        &self.session.id,
                        &pending.id,
                        None,
                    )?
                {
                    continue;
                }
                let payload = pending.decode()?;
                if payload.deliverable_exchange() == Some(staged.exchange.id.as_str()) {
                    let (input, _) = payload.into_input_and_source()?;
                    deliverables.push(input);
                    request.pending_message_ids.push(pending.id.clone());
                }
            }
            request.pending_inputs = deliverables.into();
        }
        let prompt_id = match (request.input.authored_prompt_id(), sent_input.as_deref()) {
            (Some(id), _) => Some(id),
            (None, Some(input_id)) => self.authored_prompt_id(input_id)?,
            (None, None) => None,
        };
        let scope = self.store.admit_provider_scope(
            &request,
            self.provider.descriptor().kind.as_str(),
            crate::provider::ExchangeId::from(staged.exchange.id.as_str()),
            prompt_id,
            self.clock.now_ms(),
        )?;

        // Every scoped callback must share the same owner-confirmed revision handle,
        // including scopes captured before the provider bridge clones this context.
        if let Some(context) = &mut request.control_context {
            context.bind_task_authority_progress();
        }
        // Acquire all fallible tool scopes before transferring the exchange runtime or dispatching.
        let (agent_scope, agent_lease) = crate::agent::AgentToolScope::new(
            scope.owner().clone(),
            staged.exchange.id.clone(),
            self.agent_coordinator.clone(),
        )?;
        agent_scope.bind_task_authority(
            request
                .control_context
                .as_ref()
                .and_then(crate::tools::TaskAuthority::capture),
        )?;
        if let Some(context) = &mut request.control_context {
            context.agent = Some(agent_scope);
        }
        let task_authority = request
            .control_context
            .as_ref()
            .and_then(crate::tools::TaskAuthority::capture);
        repository_lease.bind_authority(task_authority.clone())?;
        inspection_lease.bind_authority(task_authority.clone())?;
        lsp_lease.bind_authority(task_authority.clone())?;
        let (events, stream) = crate::provider::events::channel(scope.clone());
        // The session's own value, which its edits update; a change to the defaults reaches
        // only sessions created afterwards.
        let tool_timeout = self.session.tool_timeout;
        let watchdog = Arc::new(
            crate::provider::tool_timeout::ToolWatchdog::new(tool_timeout)?
                .for_turn_mode(staged.mode),
        );
        if let Some(context) = request.control_context.as_mut() {
            context.tool_watchdog = Some(watchdog.clone());
        }
        let session_events = self.observer.session_events();
        let inbox_claim = Some(session_events.claim_for_foreground());
        session_events.watch_tools(&scope, &watchdog)?;
        session_events.start_tool_monitor(
            scope.clone(),
            watchdog.clone(),
            self.provider.clone(),
        )?;
        let provider_event_sink = events.with_observer(session_events.clone());
        let (execution_sender, execution_receiver) = tokio::sync::mpsc::channel(1);
        let execution = self
            .current_execution()?
            .filter(|execution| execution.state == PlanExecutionState::Active);
        if request.mode == PromptMode::ExecutePlan
            && let (Some(context), Some(execution)) =
                (&mut request.control_context, execution.as_ref())
        {
            context.execution = Some(crate::plan::execution::ExecutionControlSender {
                task_controller: self.task_controller.clone(),
                task_permit: context
                    .task_permit
                    .clone()
                    .context("execution callback has no dispatched task permit")?,
                execution_id: execution.id.clone(),
                generation: execution.generation,
                sender: execution_sender,
            });
        }
        let (check_scope, check_lease) = crate::checks::CheckToolScope::open(
            self.check_runner.clone(),
            crate::checks::CheckAuthority {
                task_authority: task_authority.clone(),
                task_id: self.task_controller.current()?.map(|task| {
                    task.entry
                        .as_ref()
                        .map(|entry| entry.id.as_str())
                        .unwrap_or(task.revision.as_str())
                        .to_owned()
                }),
                shell: self.session.shell,
                mode: request.mode,
                permission: self.session.approval_mode,
                permissions: self.permission_coordinator.clone(),
                scope: scope.clone(),
                authorization_sink: provider_event_sink.clone(),
                // Check setup edits the project's checks in its own exchange; the session's
                // check editing setting stays as the user chose it.
                editing: if staged.exchange.check_setup.is_some() {
                    Arc::new(AtomicBool::new(true))
                } else {
                    self.observer.check_editing.clone()
                },
                operations: crate::checks::model_check_operations(
                    staged.exchange.check_setup.is_some(),
                    self.agent_coordinator.active_count(),
                ),
                agent: self.agent_coordinator.clone(),
                cancelled: self.turn_cancellation.subscribe(),
                sink: self.event_sink.clone(),
            },
        );
        if let Some(context) = &mut request.control_context {
            context.checks = Some(check_scope);
            if staged.exchange.check_setup.is_some() && request.mode == PromptMode::Chat {
                context.resolved_question_digest_set.clear();
                context.has_active_elicitation = staged.exchange.elicitation().is_some();
            }
        }

        // Install host settlement ownership before native callbacks can be dispatched.
        let submission = request
            .submission
            .as_ref()
            .context("prepared foreground has no input receipt")?;
        if staged.resumed_user_steer {
            // A steer sent between turns uses the same addressed acceptance as a
            // steer deferred by the previous invocation. Native start consumes it.
            submission.bind_steering_fallback(submission.record()?.attempt_id, scope.clone())?;
        }
        engine.reserve_invocation(scope.clone(), submission.clone())?;
        let active = self
            .parent_input
            .activate(Some(provider_event_sink.clone()))?;
        let settlement = Arc::new(crate::provider::session_execution::SettlementCell::default());
        let native = ForegroundWait::start(
            stream,
            ProviderSubmission {
                request: request.clone(),
                engine: engine.clone(),
                sink: provider_event_sink.clone(),
                trace: self.trace.clone(),
                store: self.submission_store.clone(),
                continuation: None,
                settlement: settlement.clone(),
                retry: Default::default(),
            }
            .run(),
            self.turn_cancellation.capture(),
            watchdog,
        )?;
        let mut state = self.begin_owned_foreground(
            staged_interaction,
            scope,
            request.pending_message_ids.clone().into(),
        )?;
        if let Some(runtime) = state.runtime.as_mut() {
            runtime.last_turn_input = Some((state.scope.clone(), request.input.clone()));
        }
        self.pending_host_settlement = Some(settlement.clone());
        // Prior-turn usage remains useful for display but cannot authorize maintenance
        // for a new submission until that submission reports fresh context usage.
        self.context_usage_fresh = false;
        let mut scan_interval = tokio::time::interval_at(
            tokio::time::Instant::now() + std::time::Duration::from_secs(5),
            std::time::Duration::from_secs(5),
        );
        scan_interval.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Skip);
        let mut agent_revision = self.agent_coordinator.subscribe();
        agent_revision.mark_changed();
        Ok(ForegroundTransaction {
            todos: None,
            live_host_receiver,
            live_host: None,
            state,
            request,
            mode,
            settlement,
            dispatched_task_permit: task_permit,
            dispatched_execution_id,
            dispatched_entry_id: entry_id,
            _repository_lease: repository_lease,
            _inspection_lease: inspection_lease,
            _lsp_lease: lsp_lease,
            native,
            native_open: true,
            collection: None,
            provider_event_sink,
            engine,
            steering: ProviderSteering {
                active,
                deferred: std::collections::VecDeque::new(),
                pending_deliveries: Arc::new(SteeringDeliveries::default()),
                refresh_readiness: false,
            },
            agent_revision,
            agent_foreground_claim: Some(self.agent_coordinator.claim_foreground()),
            question_changes: self.questions.changed.subscribe(),
            execution_receiver,
            pending_execution_phase: None,
            task_authority,
            agent_command_active: false,
            pending_agent_launch: std::collections::VecDeque::new(),
            pending_agent_reply: None,
            user_publication: None,
            session_events,
            delivery_sink: self.event_sink.clone(),
            scan_interval,
            execution_id: execution.as_ref().map(|execution| execution.id.clone()),
            question_enabled: !self.question_discussion,
            question_stop_pending: false,
            question_override: None,
            pending_native_ready: None,
            native_ready_parked: false,
            native_ready_awaits_children: false,
            collection_met_parked_result: false,
            retraction_boundary: None,
            withdrawn_input: None,
            scan_enabled: execution.is_some(),
            execution_open: true,
            _agent_lease: agent_lease,
            _check_lease: check_lease,
            pending_session_observations: std::collections::VecDeque::new(),
            inbox_claim,
            observation_publication_in_flight: false,
            finalization: None,
            failure_cleanup_active: false,
            failure_inbox_open: false,
            failure_child_collection: false,
            failure: None,
            failure_secondary: Vec::new(),
        })
    }

    /// Include the owner's earlier owed inputs in the opening of a new exchange.
    fn include_pending_input(
        &self,
        request: &mut ProviderRequest,
        opening_id: Option<&str>,
        permit: Option<&crate::task::TaskPermit>,
    ) -> Result<()> {
        let mut earlier = Vec::new();
        for pending in self.pending.snapshot() {
            if opening_id == Some(pending.id.as_str())
                || request.pending_message_ids.contains(&pending.id)
                || self.pending.awaits_tool_confirmation(&pending.id)
            {
                continue;
            }
            let payload = pending.decode()?;
            if matches!(
                &payload,
                crate::storage::pending_messages::PendingPayload::ManagedMessage(_)
            ) {
                continue;
            }
            let (input, source) = payload.into_input_and_source()?;
            // Only the replacement request carrying these exact steer IDs may send them.
            if matches!(source, PendingSource::Steering { .. }) {
                continue;
            }
            if let PendingSource::Question(question) = source {
                use crate::question::{ReplyContext, ReplyDisposition};
                let task = self.task_controller.current()?;
                let replies = match input.turn().kind() {
                    forge_provider_api::forge::TurnKind::QuestionResponse { response } => {
                        std::slice::from_ref(response)
                    }
                    forge_provider_api::forge::TurnKind::QuestionBatch { responses } => {
                        responses.as_slice()
                    }
                    _ => {
                        anyhow::bail!("pending question reply has a different provider input kind")
                    }
                };
                if self.questions.reply_disposition(
                    question.task_id.as_deref(),
                    replies.iter(),
                    ReplyContext::Opening {
                        task: task.as_ref(),
                        permit,
                    },
                )? != ReplyDisposition::IncludeWithTurn
                    || !self.submission_store.pending_delivery_ready(
                        &self.session.id,
                        &pending.id,
                        None,
                    )?
                {
                    continue;
                }
            }
            request.pending_message_ids.push(pending.id.clone());
            earlier.push(input);
        }
        request.pending_inputs = earlier.into();
        Ok(())
    }

    /// Read child results assigned to this resident exchange from its committed inbox.
    #[cfg(test)]
    pub(in crate::broker) fn pending_child_reports(
        &self,
        exchange_id: &str,
    ) -> Result<Vec<(String, ProviderInput)>> {
        let mut reports = Vec::new();
        for pending in self.pending.snapshot() {
            let payload = pending.decode()?;
            if matches!(
                &payload,
                crate::storage::pending_messages::PendingPayload::ManagedMessage(_)
            ) {
                continue;
            }
            let (input, source) = payload.into_input_and_source()?;
            if let PendingSource::ChildReport {
                assigning_exchange_id,
            } = source
                && assigning_exchange_id == exchange_id
            {
                reports.push((pending.id.clone(), input));
            }
        }
        Ok(reports)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::plan::WorkspaceDesign;
    use crate::session::SessionStore;

    /// Recover an admitted opening when its owner exits before requesting the native turn.
    #[tokio::test]
    async fn indexed_opening_before_turn_request_settles_at_restore() -> Result<()> {
        use crate::input::{
            InputAction, InputDraft, InputIntent, InputMessage, InputOperation, InputPurpose,
            InputRoute,
        };
        use crate::provider::submission::{SendAttemptState, SubmissionPolicy};

        let workspace = tempfile::tempdir()?;
        let data = tempfile::tempdir()?;
        let initialize = |client, session: Option<&str>| {
            serde_json::from_value(json!({
                "client_id": client, "workspace": workspace.path(), "data_root": data.path(),
                "session_id": session, "provider": {"kind":"mock", "command":[]},
                "model": "mock-model", "effort": "low",
            }))
        };
        let mut broker = HarnessBroker::initialize(
            forge_provider_fixtures::catalog(),
            initialize("first", None)?,
        )?;
        let session = broker.session.id.clone();
        let queue = broker.observer().input.clone();
        let input = crate::exchange::command::InputId::new("opening-input")?;
        let text = "Retain this interrupted opening";
        let admitted = queue.apply(InputOperation {
            id: "submit-opening".into(),
            control_revision: queue.snapshot()?.control_revision,
            after_control: None,
            action: InputAction::Submit {
                message: Box::new(InputMessage::queued(InputDraft {
                    id: input.as_str().into(),
                    text: text.into(),
                    purpose: InputPurpose::User,
                    attachments: Vec::new(),
                    config: None,
                    intent: InputIntent::Auto,
                })),
            },
        })?;
        let revision = admitted.upsert.first().context("admitted input")?.revision;
        let message = queue
            .claim(input.as_str(), revision, InputRoute::Turn)?
            .context("claimed input")?
            .message;
        let request = broker
            .input_submission_request(ProviderInput::from_message(&message), PromptMode::Chat)?;
        let submission = broker.submission_store.prepare_input_request(
            &request,
            broker.provider.descriptor().kind.clone(),
            SubmissionPolicy::Editable(input.clone()),
        )?;
        queue.delivery(
            input.as_str(),
            Some(crate::input::InputDelivery::Delivering),
            Some(submission.id().into()),
            None,
        )?;

        let (sink, _stream) = publication::channel();
        let mut dispatch = broker.begin_queued_input_dispatch(
            message,
            submission.clone(),
            Vec::new(),
            sink,
            None,
        )?;
        let requested = dispatch.next().await?;
        assert!(matches!(&requested, ForegroundSignal::AdmissionRequested));
        assert!(matches!(
            broker.step_foreground(&mut dispatch, requested)?,
            ForegroundAction::Wait
        ));
        let prepared = dispatch.next().await?;
        assert!(matches!(&prepared, ForegroundSignal::AdmissionPrepared));
        assert!(matches!(
            broker.step_foreground(&mut dispatch, prepared)?,
            ForegroundAction::Effect(ForegroundJob::Publication(_))
        ));
        let TurnTransaction::Admitting(admission) = &dispatch else {
            anyhow::bail!("opening must still own foreground admission");
        };
        let exchange = admission
            .staged_interaction
            .as_ref()
            .context("committed opening")?
            .exchange
            .id
            .clone();
        let connection = crate::storage::test::raw_connection(data.path())?;
        let turn_count = || -> Result<i64> {
            Ok(connection.query_row(
                "SELECT count(*) FROM turn JOIN exchange ON exchange.id = turn.exchange_id
                 WHERE exchange.session_id = ?1 AND exchange.id = ?2",
                (&session, &exchange),
                |row| row.get(0),
            )?)
        };
        assert_eq!(turn_count()?, 0);
        assert_eq!(submission.record()?.delivery, SendAttemptState::Prepared);
        let authored_text: String = connection.query_row(
            "SELECT prompt.authored_text FROM exchange JOIN prompt ON prompt.id = exchange.opening_prompt_id
             WHERE exchange.session_id = ?1 AND exchange.opening_input_id = ?2 AND exchange.id = ?3
               AND prompt.session_id = exchange.session_id AND exchange.closed_at_ms IS NULL",
            (&session, input.as_str(), &exchange),
            |row| row.get(0),
        )?;
        assert_eq!(authored_text, text);
        drop(dispatch);
        drop(queue);
        drop(broker);

        let recovered = HarnessBroker::initialize(
            forge_provider_fixtures::catalog(),
            initialize("replacement", Some(&session))?,
        )?;
        let exchanges = recovered.store.list_exchange(&session)?;
        let [opening] = exchanges.as_slice() else {
            anyhow::bail!("recovery must keep exactly one exchange for the opening");
        };
        assert_eq!(opening.id, exchange);
        assert_eq!(opening.prompt, text);
        assert_eq!(opening.state(), ExchangeState::Interrupted);
        let (cause, closed_at_ms, intent): (String, i64, Option<String>) = connection.query_row(
            "SELECT close_cause, closed_at_ms, close_intent_json FROM exchange
             WHERE session_id = ?1 AND id = ?2",
            (&session, &exchange),
            |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
        )?;
        assert_eq!(cause, "owner_lost");
        assert_eq!(opening.completed_at_ms(), Some(closed_at_ms));
        assert!(intent.is_none());
        assert_eq!(turn_count()?, 0);
        let queue = recovered.observer().input.snapshot()?;
        assert!(
            queue.messages.is_empty(),
            "the interrupted opening reentered the queue: {:?}",
            queue.messages
        );
        assert_eq!(submission.record()?.delivery, SendAttemptState::Prepared);
        Ok(())
    }

    /// Keep a queued follow-up behind the still-pending check result.
    #[test]
    fn pending_check_owns_the_next_user_prompt() -> Result<()> {
        use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};

        let workspace = crate::broker::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            crate::broker::test::planning_question_broker(workspace.path(), data.path(), false);
        broker.checkpoint = None;
        let mut original =
            crate::broker::test::completed_interaction("original", &broker.session.id, Vec::new());
        original.phase = crate::exchange::ExchangePhase::Running;
        original.resume(10)?;
        broker
            .store
            .save_allocated_exchange_opening(&mut original, None, None)?;
        let address = crate::storage::test::allocate_fixture_turn(&broker.store, &original, 20)?;
        let receipt = crate::codec::to_vec(&json!({
            "scope":address.scope, "call_id":"call", "request":crate::checks::RunRequest::default(),
            "run_id":"run", "state":"admitted"
        }))?;
        {
            let started = ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Started(TurnStarted::new(20)),
            };
            let start = crate::exchange::fixture::start(
                &mut original,
                &address.scope.clone().into(),
                &started,
            )?
            .context("check owner has no native start")?;
            assert!(
                broker
                    .store
                    .save_native_turn_start(&original, &start, &[])?
            );

            // Closing waits for check execution to settle. Its result has yet to reach the model.
            let run: crate::checks::CheckRun = serde_json::from_value(json!({
                "id":"run", "owner":{"kind":"exchange","session_id":original.session_id,
                    "exchange_id":original.id,"node_count":0},
                "revision":0, "shell":"system", "workspace":workspace.path(),
                "environment_digest":"fixture", "started_at_ms":25, "completed_at_ms":35,
                "state":"passed", "progress":crate::plan::execution::SemanticProgress::default(),
                "workspace_digest":{}, "commands":[]
            }))?;
            let messages = broker
                .store
                .event_check_write(&run, Some(&receipt))?
                .context("saved check has no exchange")?;
            assert_eq!(messages.len(), 1);
            for message in messages {
                broker.history_writer.publish_pending(message);
            }
            let terminal = forge_provider_api::TurnResult::new(
                crate::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
                40,
                None,
                Vec::new(),
                Vec::new(),
                None,
            )?;
            let completed =
                crate::provider::test_support::completed_turn(address.scope.clone(), terminal)?;
            let terminal = original
                .prepare_terminal_turn(&address, &completed, 40)?
                .context("check owner has no native completion")?;
            broker.store.save_terminal_turn(&original, &terminal, &[])?;
            original.apply_terminal_turn(&terminal);
            original.pause(41);
        }
        crate::broker::test::park_fixture_exchange(&mut broker, &original)?;
        let retained = broker
            .store
            .load_exchange(&original.id)?
            .context("original exchange")?;

        assert!(retained.is_waiting());
        assert_eq!(
            retained.state(),
            if true {
                ExchangeState::Running
            } else {
                ExchangeState::Complete
            }
        );
        assert_eq!(
            broker.check_runner.pending_exchange_checks(&retained)?,
            ["run"]
        );

        let (sink, _stream) = publication::channel();
        let TurnTransaction::Admitting(mut admission) = broker.begin_foreground_dispatch(
            Request {
                id: 1,
                method: "session.active.prompt.submit".into(),
                params: json!({"text":"follow up"}),
            },
            sink,
        )?
        else {
            unreachable!()
        };
        let staged = broker.normalize_foreground_interaction(&mut admission);
        {
            let Err(error) = staged else {
                anyhow::bail!("a new exchange cannot bypass an undelivered check result");
            };
            assert!(
                format!("{error:#}").contains("the current exchange is waiting for check results")
            );
            let latest = broker
                .store
                .latest_exchange(&original.session_id)?
                .context("current exchange")?;
            assert_eq!(latest.id, original.id);
            assert!(latest.is_waiting());
            Ok(())
        }
    }

    /// Resume the requesting exchange with its exact typed result.
    #[test]
    fn check_result_keeps_its_original_exchange_and_typed_input() -> Result<()> {
        let workspace = crate::broker::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            crate::broker::test::planning_question_broker(workspace.path(), data.path(), false);
        broker.checkpoint = None;
        let mut original =
            crate::broker::test::completed_interaction("original", &broker.session.id, Vec::new());
        {
            original.phase = crate::exchange::ExchangePhase::Running;
            original.pause(1);
            broker
                .store
                .save_allocated_exchange_opening(&mut original, None, None)?;
        }
        crate::broker::test::park_fixture_exchange(&mut broker, &original)?;
        let turn = forge_provider_api::forge::TurnInput::new(
            forge_provider_api::forge::TurnKind::CheckResult {
                result: forge_provider_api::forge::CheckResult {
                    run_id: "run".into(),
                    exchange_id: original.id.clone(),
                    state: forge_provider_api::forge::CheckResultState::Passed,
                    complete: true,
                    checks: Vec::new(),
                },
            },
        );
        broker.input_purpose = crate::input::InputPurpose::CheckResult {
            exchange_id: original.id.clone(),
            run_id: "run".into(),
        };
        let (sink, _stream) = publication::channel();
        let TurnTransaction::Admitting(mut admission) = broker.begin_foreground_dispatch(
            Request {
                id: 1,
                method: "session.active.prompt.submit".into(),
                params: json!({"text":turn.label()}),
            },
            sink,
        )?
        else {
            unreachable!()
        };
        admission.turn = Some(turn.clone());
        let staged = broker.normalize_foreground_interaction(&mut admission)?;
        assert_eq!(staged.exchange.id, original.id);
        assert_eq!(staged.exchange.prompt, original.prompt);
        assert_eq!(staged.input.turn(), &turn);
        assert!(!staged.new_runtime);
        let mut cancelled =
            crate::broker::test::completed_interaction("cancelled", &broker.session.id, Vec::new());
        cancelled.phase =
            crate::exchange::ExchangePhase::fixture(ExchangeState::Interrupted, Some(2), None);
        assert!(cancelled.continue_check_result(3).is_err());
        Ok(())
    }

    /// A user message during an Execute task carries the execution task section and plan tools,
    /// whether the execution runs, waits, or stopped, so the model never reads "no task" while
    /// the editor shows the execution.
    #[test]
    fn user_message_during_execution_is_an_execution_discussion() -> Result<()> {
        for state in ["active", "blocked", "paused"] {
            let workspace = crate::broker::test::repository();
            let data = tempfile::tempdir()?;
            let mut broker =
                crate::broker::test::planning_question_broker(workspace.path(), data.path(), false);
            broker.checkpoint = None;
            let mut document = crate::plan::test_fixture("accepted-plan", "Execute");
            let mut design = crate::plan::DeclarationDesign::open(workspace.path())?;
            design.document.objective = "Execute the reviewed plan".into();
            design.document.background = "The user approved the implementation".into();
            design.document.design = "Keep the implementation in its owner.".into();
            design.proposed_source.insert(
                "src/owner.rs".into(),
                "/// Own application state.\npub struct Owner;\n".into(),
            );
            design.parsed =
                crate::plan::DeclarationDesign::scratch(design.proposed_source.clone())?.parsed;
            document.design = Some(design);
            let mut plan = broker
                .plan_file
                .prepare_entry(
                    &broker.session.id,
                    "Execute accepted plan".into(),
                    Some(document),
                    1,
                )?
                .record;
            let (submitted, _, digest) = broker.plan_file.submit_document_revision(
                &broker.session.id,
                &plan.id,
                1,
                plan.document_version,
            )?;
            plan.document_version = submitted.version;
            plan.submitted_version = Some(submitted.version);
            plan.model_revision = 1;
            plan.accepted_revision = Some(1);
            plan.review_digest = Some(digest);
            plan.state = PlanState::Accepted;
            let acceptance = crate::plan::PlanLifecycleRecord {
                id: "accepted-fixture-revision".into(),
                plan_id: plan.id.clone(),
                session_id: broker.session.id.clone(),
                title: plan.title.clone(),
                anchor: None,
                kind: crate::plan::PlanLifecycleKind::Accepted,
                model_revision: plan.model_revision,
                user_revision: plan.user_revision,
                overall_comment: None,
                annotation: Vec::new(),
                question: None,
                answer: None,
                created_at_ms: 2,
            };
            let record: crate::plan::PlanExecutionRecord = serde_json::from_value(json!({
                "id":"execution", "session_id":broker.session.id, "plan_id":plan.id,
                "state":state, "phase":"resolve", "original_revision":1,"revision":1,
                "baseline_checkpoint":null,
                "generation":0, "lifecycle":[],"findings":[],
                "progress":crate::plan::execution::SemanticProgress::default(),
                "verification":[],"revision_history":[],"resume_after_review":false,
                "observed_source":{},"observed_document_version":0,"observed_check":[],
                "created_at_ms":1
            }))?;
            let previous = broker.task_controller.current()?;
            broker.task_controller.change_with_effects(
                &mut broker.store,
                previous.as_ref().map(|task| &task.revision),
                crate::task::TaskChange::Install(Box::new(crate::task::Task::execute(
                    "Execute accepted plan".into(),
                    record,
                    Default::default(),
                    1,
                )?)),
                crate::storage::TaskEffects {
                    plan: vec![plan],
                    lifecycle: vec![acceptance],
                    ..Default::default()
                },
                2,
            )?;
            let (sink, _stream) = publication::channel();
            let TurnTransaction::Admitting(mut admission) = broker.begin_foreground_dispatch(
                Request {
                    id: 1,
                    method: "session.active.prompt.submit".into(),
                    params: json!({"text":"Revert the draft edit"}),
                },
                sink,
            )?
            else {
                unreachable!()
            };
            let staged = broker.normalize_foreground_interaction(&mut admission)?;
            assert_eq!(
                staged.mode,
                PromptMode::ExecutePlan,
                "execution state {state}"
            );
        }
        Ok(())
    }

    /// A work request while a goal is paused receives the goal's status as context.
    #[test]
    fn user_message_during_a_paused_goal_names_the_paused_goal() -> Result<()> {
        let workspace = crate::broker::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            crate::broker::test::planning_question_broker(workspace.path(), data.path(), false);
        broker.checkpoint = None;
        let previous = broker.task_controller.current()?;
        let installed = broker
            .task_controller
            .change(
                &mut broker.store,
                previous.as_ref().map(|task| &task.revision),
                crate::task::TaskChange::Install(Box::new(crate::task::Task::goal(
                    "Ship the paused feature".into(),
                    Default::default(),
                    1,
                ))),
                2,
            )?
            .context("installed goal is missing")?;
        broker.task_controller.change(
            &mut broker.store,
            Some(&installed.revision),
            crate::task::TaskChange::Pause,
            3,
        )?;
        let (sink, _stream) = publication::channel();
        let TurnTransaction::Admitting(mut admission) = broker.begin_foreground_dispatch(
            Request {
                id: 1,
                method: "session.active.prompt.submit".into(),
                params: json!({"text":"Remove the obsolete migration inventory."}),
            },
            sink,
        )?
        else {
            unreachable!()
        };
        let staged = broker.normalize_foreground_interaction(&mut admission)?;
        assert_eq!(staged.mode, PromptMode::Chat);
        let request = broker.provider_request(staged.input, staged.mode)?;
        let sections = request.standing_sections(&[]);
        let rendered = forge_provider_api::forge::render(
            &forge_provider_api::forge::TurnContext {
                record: String::new(),
                permissions: None,
                aside: None,
                agent: None,
                task: sections.task.and_then(|task| task.pending(None)),
                handoff: None,
            },
            request.input.turn(),
            forge_provider_api::forge::ContextChannel::UserMessage,
        )
        .lead;
        assert!(
            rendered.contains(concat!(
                "<task kind=\"goal\" state=\"paused\">\n",
                "<objective>\nShip the paused feature\n</objective>\n",
                "</task>"
            )),
            "{rendered}"
        );
        Ok(())
    }

    /// The executor model affects one invocation and cannot replace ordinary or reloaded defaults.
    #[test]
    fn task_invocation_configuration_preserves_session_defaults_after_reload() -> Result<()> {
        let workspace = crate::broker::test::repository();
        let data = tempfile::tempdir()?;
        let mut broker =
            crate::broker::test::planning_question_broker(workspace.path(), data.path(), false);
        let before = broker.session.clone();
        let catalog = vec![crate::provider::ProviderModel {
            id: "task-executor".into(),
            label: None,
            reasoning: vec!["high".into()],
            service_tiers: vec![crate::provider::ServiceTier::Standard],
            default_reasoning: None,
            selected_reasoning: None,
            context_window: Vec::new(),
            default_context_window: None,
            selected_context_window: None,
            vision: false,
            description: None,
            is_default: true,
        }];
        let capability = crate::provider::ProviderCapability {
            model_selection: true,
            effort_selection: true,
            ..Default::default()
        };
        let model = crate::settings::ValidatedModelSelection::executor(
            &crate::session::PlanExecutor {
                enabled: true,
                model: Some("task-executor".into()),
                effort: Some("high".into()),
            },
            crate::provider::ServiceTier::Standard,
            &capability,
            &catalog,
        )?;
        let configuration = TaskInvocationConfiguration { model: Some(model) };
        let mut task = broker.provider_request(
            ProviderInput::from_user_text("task input"),
            PromptMode::Chat,
        )?;
        configuration.apply(&broker.session, &mut task);
        assert_eq!(task.model, "task-executor");
        assert_eq!(task.effort, "high");
        assert_eq!(task.approval_mode, before.approval_mode);
        let ordinary = broker.provider_request(
            ProviderInput::from_user_text("ordinary input"),
            PromptMode::Chat,
        )?;
        assert_eq!(ordinary.model, before.model);
        assert_eq!(ordinary.effort, before.effort);
        assert_eq!(ordinary.approval_mode, before.approval_mode);
        broker.save_session()?;
        let reloaded = broker
            .store
            .load_session(&before.id)?
            .context("saved session missing")?;
        assert_eq!(reloaded.model, before.model);
        assert_eq!(reloaded.resolved_model, before.resolved_model);
        assert_eq!(reloaded.effort, before.effort);
        assert_eq!(reloaded.approval_mode, before.approval_mode);
        assert_eq!(reloaded.service_tier, before.service_tier);
        assert_eq!(reloaded.context_window, before.context_window);
        Ok(())
    }
}
