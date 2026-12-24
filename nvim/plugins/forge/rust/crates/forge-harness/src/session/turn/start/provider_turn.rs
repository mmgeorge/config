//! Open the provider thread and start a turn with its scoped callbacks.

use std::path::PathBuf;
use std::sync::{Arc, atomic::AtomicBool};

use crate::error::{Context, Result};
use crate::history::pending_messages::{PendingMessage, PendingSource};
use crate::session::{
    Session,
    plan_execution::ExecutionControlSender,
    planning::PlanExecutionState,
    provider::{
        PromptMode, ProviderRequest, SessionId,
        submission::SubmissionRecord,
        threads::ThreadHandle,
    },
    tasks::TaskPermit,
};

use super::{StartStep, StagedTurn, TurnStart};
use super::super::{
    ForegroundAction, ForegroundJob, ProviderCall, ProviderSteering, ProviderSubmission,
    RunningTurn, PendingSteering, TurnTask,
};

/// Own tool scopes and task provenance captured for an admitted provider turn.
struct ProviderTurnRequest {
    request: ProviderRequest,
    repository_lease: crate::session::tools::repository::RepositoryToolLease,
    inspection_lease: crate::session::tools::session::InspectionLease,
    lsp_lease: crate::session::tools::lsp::LspLease,
    task: Option<TurnTask>,
    submission_record: Arc<SubmissionRecord>,
}

impl Session {
    /// Open the thread after the previous exchange closes and the new one has a baseline.
    pub(super) fn open_provider_thread(
        &mut self,
        start: &mut TurnStart,
    ) -> Result<ForegroundAction> {
        crate::error::ensure!(
            matches!(start.phase, StartStep::Waiting),
            "cannot open a provider thread before staging input"
        );
        let staged = start
            .staged_turn
            .as_ref()
            .context("staged turn is missing")?;
        crate::error::ensure!(
            self.finalizing_exchange()?.is_none(),
            "previous exchange finalization is still pending"
        );
        let current = self.tasks.current()?;
        let runtime = self
            .exchange_runtime
            .as_mut()
            .context("interaction runtime is missing")?;
        crate::error::ensure!(
            runtime.exchange_id.as_str() == staged.exchange.id,
            "provider thread belongs to a different exchange"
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
        start.phase = StartStep::OpeningThread;
        Ok(ForegroundAction::Run(ForegroundJob::OpenThread {
            registry: self.provider_threads(),
            cancellation: self.turn_cancellation.capture(),
            session_id: SessionId::from(self.info.id.as_str()),
        }))
    }

    /// Start one prepared native submission with owned observation, tools, and task provenance.
    pub(crate) fn start_provider_turn(
        &mut self,
        staged_turn: &mut Option<StagedTurn>,
        engine: Arc<ThreadHandle>,
    ) -> Result<RunningTurn> {
        crate::error::ensure!(
            self.turn_settlement.pending().is_none(),
            "prior host settlement is still pending"
        );
        let staged = staged_turn
            .as_ref()
            .context("staged interaction is missing")?;
        let mode = staged.mode;
        let ProviderTurnRequest {
            mut request,
            repository_lease,
            inspection_lease,
            lsp_lease,
            task,
            submission_record,
        } = self.provider_turn_request(staged)?;
        if let Some(thread) = staged.continuation_thread.as_ref() {
            crate::error::ensure!(
                Arc::ptr_eq(thread, &engine),
                "provider thread changed after preparing the continuation"
            );
        }
        let sent_input = submission_record.input_message_id.as_deref();
        self.collect_pending_turn_inputs(
            &mut request, staged, sent_input, task.as_ref().map(|task| &task.permit),
        )?;
        let prompt_id = match (request.input.prompt_id(), sent_input) {
            (Some(id), _) => Some(id),
            (None, Some(input_id)) => self.prompt_id(input_id)?,
            (None, None) => None,
        };
        let scope = self.store.record_provider_turn(
            &request,
            self.provider_runtime.provider.descriptor().kind.as_str(),
            crate::session::provider::ExchangeId::from(staged.exchange.id.as_str()),
            prompt_id,
            self.clock.now_ms(),
        )?;

        let context = request
            .control_context
            .as_mut()
            .context("foreground tool context is missing")?;
        let (callback_sender, callbacks) =
            crate::session::provider::CallbackRequest::channel();
        context.tool_callbacks = Some(callback_sender);
        let callback_permit = context.callback_permit();
        let (provider_event_sink, stream) = crate::session::provider::events::channel(scope.clone());
        let tool_admission =
            Arc::new(crate::session::provider::tool_admission::ToolAdmission::default());
        context.tool_admission = Some(tool_admission.clone());
        let session_events = self.observer.session_events();
        let event_claim = Some(session_events.claim_for_foreground());
        session_events.watch_tools(&scope, &tool_admission)?;

        let current_task = self.tasks.current()?;
        let execution = match &current_task {
            Some(task) => self.execution_record(task)?,
            None => None,
        }
        .filter(|record| record.state == PlanExecutionState::Active);
        let execution_receiver =
            if request.mode == PromptMode::ExecutePlan && let Some(execution) = execution {
                let (sender, receiver) = ExecutionControlSender::channel(
                    self.tasks.clone(),
                    context
                        .task_permit
                        .clone()
                        .context("execution callback has no dispatched task permit")?,
                    execution,
                );
                context.execution = Some(sender);
                Some(receiver)
            } else {
                None
            };
        let execution_id = execution.map(|record| record.id.clone());
        let (check_scope, check_lease) = crate::session::checks::CheckToolScope::open(
            self.observer.check_runner.clone(),
            crate::session::checks::CheckToolContext {
                callback_permit: callback_permit.clone(),
                task_id: current_task.as_ref().map(|task| {
                    task.entry
                        .as_ref()
                        .map(|entry| entry.id.as_str())
                        .unwrap_or(task.revision.as_str())
                        .to_owned()
                }),
                shell: self.info.shell,
                mode: request.mode,
                permission: self.info.approval_mode,
                permissions: self.observer.approvals.clone(),
                scope: scope.clone(),
                authorization_sink: provider_event_sink.clone(),
                // Check setup edits the project's checks in its own exchange; the session's
                // check editing setting stays as the user chose it.
                editing: if staged.exchange.check_setup.is_some() {
                    Arc::new(AtomicBool::new(true))
                } else {
                    self.observer.check_editing.clone()
                },
                check_setup_active: staged.exchange.check_setup.is_some(),
                cancelled: self.turn_cancellation.subscribe(),
                sink: self.event_sink.clone(),
            },
        );
        context.checks = Some(check_scope);

        // Install host settlement ownership before native callbacks can be dispatched.
        let submission = request
            .submission
            .as_ref()
            .context("prepared foreground has no input receipt")?;
        if staged.resumed_user_steer {
            // A steer sent between turns uses the same addressed acceptance as a
            // steer deferred by the previous invocation. Native start consumes it.
            submission.bind_steering_fallback(submission.record()?.attempt_id.clone(), scope.clone())?;
        }
        engine.reserve_invocation(scope.clone(), submission.clone())?;
        let active = self
            .parent_input
            .activate(Some(provider_event_sink.clone()))?;
        let settlement =
            Arc::new(crate::session::provider::threads::SettlementCell::default());
        let native = ProviderCall::new(
            stream,
            ProviderSubmission {
                request: request.clone(),
                engine: engine.clone(),
                sink: provider_event_sink.clone(),
                store: self.submission_store.clone(),
                continuation: None,
                settlement: settlement.clone(),
                retry: Default::default(),
            },
            self.turn_cancellation.capture(),
            tool_admission,
        );
        let mut context = self.begin_turn(
            staged_turn,
            scope,
            request.pending_message_ids.clone().into(),
            task,
        )?;
        if let Some(runtime) = context.runtime.as_mut() {
            runtime.last_turn_input = Some((context.scope.clone(), request.input.clone()));
        }
        self.turn_settlement.begin(&settlement);
        // Prior-turn usage remains useful for display but cannot authorize maintenance
        // for a new submission until that submission reports fresh context usage.
        let mut scan_interval = tokio::time::interval_at(
            tokio::time::Instant::now() + std::time::Duration::from_secs(5),
            std::time::Duration::from_secs(5),
        );
        scan_interval.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Skip);
        Ok(RunningTurn {
            todos: None,
            callbacks,
            callback: None,
            context,
            request,
            mode,
            settlement,
            _repository_lease: repository_lease,
            _inspection_lease: inspection_lease,
            _lsp_lease: lsp_lease,
            native,
            collection: None,
            provider_event_sink,
            engine,
            steering: ProviderSteering {
                active,
                deferred: std::collections::VecDeque::new(),
                pending: Arc::new(PendingSteering::default()),
                refresh_readiness: false,
            },
            question_changes: self.observer.questions.changed.subscribe(),
            execution_receiver,
            pending_execution_phase: None,
            callback_permit,
            user_publication: None,
            session_events,
            update_sink: self.event_sink.clone(),
            scan_interval,
            execution_id,
            question_enabled: !self.question_discussion,
            question_stop_pending: false,
            question_override: None,
            retraction_boundary: None,
            withdrawn_input: None,
            _check_lease: check_lease,
            pending_session_observations: std::collections::VecDeque::new(),
            event_claim,
            observation_publication_in_flight: false,
            finalization: None,
            failure_cleanup_active: false,
            draining_events: false,
            failure: None,
            failure_secondary: Vec::new(),
        })
    }

    /// Open all tool scopes with the same task revision before starting the provider.
    fn provider_turn_request(
        &mut self,
        staged: &StagedTurn,
    ) -> Result<ProviderTurnRequest> {
        // A user message during plan review is a plan discussion; its rules are the kind's fixed
        // instructions, so the user's words reach the model unmodified. The plan task section
        // names the plan, so no active-plan line is needed.
        let input = self.plan_turn_input(staged.input.clone(), staged.mode)?;
        let mut request = self.provider_request(input, staged.mode)?;
        if let Some(previous) = self.previous_workspace.take()
            && previous != self.info.workspace
        {
            request
                .input
                .push_notice(forge_provider_api::forge::Notice::WorkspaceChanged {
                    previous,
                    current: self.info.workspace.clone(),
                });
        }
        if let Some(selection) = staged.executor_model.as_ref() {
            let mut selected = self.info.clone();
            selection.apply(&mut selected);
            request.model = selected.model;
            request.effort = selected.effort;
            request.context_window = selected.context_window;
            request.service_tier = selected.service_tier;
        }
        request.submission = Some(staged.submission.clone());
        let root_thread = crate::session::provider::ThreadIdentity::root(&self.info.id);
        if let Some(feedback) = self.observer.approvals.take_timeout_feedback(&root_thread)? {
            request
                .input
                .push_notice(forge_provider_api::forge::Notice::PermissionTimeout {
                    feedback: feedback.feedback(),
                });
        }
        let context = request
            .control_context
            .as_mut()
            .context("foreground tool context is missing")?;
        let policy = context.permission_policy.clone()
            .context("foreground permission policy is missing")?;
        context.bind_callback_state();
        let callback_permit = context.callback_permit();
        let (repository, repository_lease) =
            crate::session::tools::repository::RepositoryToolScope::open(
                self.info.id.clone(),
                staged.exchange.id.clone(),
                PathBuf::from(&self.info.workspace),
                policy.clone(),
                self.turn_cancellation.requested_flag(),
                Arc::clone(&self.runtime.repositories),
                Arc::clone(&self.runtime.diff),
                callback_permit.clone(),
            )?;
        let submission_record = staged.submission.record()?;
        let input_id = submission_record.input_message_id.as_deref();
        let mut session = self.info.clone();
        session.active_task = self.tasks.current()?;
        let task = session
            .active_task
            .as_ref()
            .filter(|task| {
                (task.kind() != crate::session::tasks::TaskKind::Implement
                    || staged.mode == PromptMode::ExecutePlan)
                    && (task.entry_accepted()
                        || task
                            .entry
                            .as_ref()
                            .is_some_and(|entry| Some(entry.id.as_str()) == input_id))
            })
            .map(TurnTask::from);
        let (harness, inspection_lease) =
            crate::session::tools::session::HarnessInspectionScope::open(
                session,
                self.observer.data_root.clone(),
                self.runtime.permission_store
                    .read()
                    .map_err(|_| crate::HarnessError::Poisoned("permission store lock poisoned"))?
                    .open()
                    .0,
                policy.clone(),
                self.turn_cancellation.requested_flag(),
                Some(self.observer.timeline.clone()),
                self.runtime.trace.clone(),
                self.source_locations.clone(),
                callback_permit.clone(),
            )?;
        let (lsp, lsp_lease) = self.runtime.lsp.scope(
            self.info.id.clone(),
            staged.exchange.id.clone(),
            self.observer.data_root.clone(),
            PathBuf::from(&self.info.workspace),
            policy,
            self.turn_cancellation.subscribe(),
            callback_permit,
        );
        context.lsp = Some(lsp);
        context.repository = Some(repository);
        context.harness = Some(harness);
        Ok(ProviderTurnRequest {
            request,
            repository_lease,
            inspection_lease,
            lsp_lease,
            task,
            submission_record,
        })
    }

    /// Select prior inputs for a new exchange or result reports for an existing exchange.
    fn collect_pending_turn_inputs(
        &self,
        request: &mut ProviderRequest,
        staged: &StagedTurn,
        opening_id: Option<&str>,
        permit: Option<&TaskPermit>,
    ) -> Result<()> {
        let queue = &self.observer.input.pending;
        if let Some(id) = opening_id
            && queue.contains(id)
        {
            request.pending_message_ids.push(id.to_owned());
        }
        for id in request.input.turn().restarted_steering_ids() {
            if queue.contains(id)
                && !request.pending_message_ids.iter().any(|sent| sent == id)
            {
                request.pending_message_ids.push(id.to_owned());
            }
        }
        let opening = staged.exchange.turn.is_empty();
        let mut inputs = Vec::new();
        for pending in queue.snapshot() {
            if (opening && opening_id == Some(pending.id.as_str()))
                || request.pending_message_ids.contains(&pending.id)
                || queue.awaits_tool_confirmation(&pending.id)
            {
                continue;
            }
            let include = if opening {
                self.include_opening_input(&pending, permit)?
            } else {
                pending.result_exchange_id() == Some(staged.exchange.id.as_str())
                    && self.submission_store.can_send_pending(&self.info.id, &pending.id, None)?
            };
            if include {
                inputs.push(pending.input.clone());
                request.pending_message_ids.push(pending.id.clone());
            }
        }
        request.pending_inputs = inputs.into();
        Ok(())
    }

    fn include_opening_input(
        &self,
        pending: &PendingMessage,
        permit: Option<&TaskPermit>,
    ) -> Result<bool> {
        match &pending.source {
            // Send each input only when the session selects it.
            PendingSource::Steering { .. } | PendingSource::Clarification { .. } => Ok(false),
            PendingSource::Question(question) => {
                use crate::session::questions::{ReplyContext, ReplyDisposition};

                let task = self.tasks.current()?;
                let replies = pending.input.replies().context("pending input has no replies")?;
                let disposition = self.observer.questions.reply_disposition(
                    question.task_id.as_deref(),
                    replies.iter(),
                    ReplyContext::Opening {
                        task: task.as_ref(),
                        permit,
                    },
                )?;
                Ok(disposition == ReplyDisposition::IncludeWithTurn
                    && self.submission_store.can_send_pending(&self.info.id, &pending.id, None)?)
            }
            PendingSource::Input => Ok(true),
        }
    }
}
