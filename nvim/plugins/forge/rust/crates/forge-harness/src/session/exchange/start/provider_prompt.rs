//! Open the provider thread and prepare the prompt's tools and event streams.

use std::path::PathBuf;
use std::sync::{Arc, atomic::AtomicBool};

use crate::error::{Context, Result};
use crate::history::pending_messages::{PendingMessage, PendingSource};
use crate::plan::PlanExecutionState;
use crate::session::{
    Session,
    checks::{CheckToolContext, CheckToolLease, CheckToolScope},
    plan_execution::PlanToolSender,
    provider::{
        HarnessEventSink, PromptMode, ProviderRequest, ProviderPrompt, SessionId,
        submission::SubmissionRecord,
        threads::ThreadHandle,
    },
    tasks::TaskCallbackPermit,
};
use crate::task::{Task, TaskPermit};
use forge_history::exchange::start::TurnInput;
use forge_provider_api::{ExchangeId, InvocationScope};

use super::{InputStart, PreparedPrompt, StartStep};
use super::super::{
    ExchangeAction, ExchangeJob, PendingSteering, PromptState, PromptTask, ProviderSteering,
    ProviderStream,
};

impl Session {
    /// Open the thread after the previous exchange closes and the new one has a baseline.
    pub(super) fn open_provider_thread(
        &mut self,
        start: &mut InputStart,
    ) -> Result<ExchangeAction> {
        crate::error::ensure!(
            matches!(start.phase, StartStep::Waiting),
            "cannot open a provider thread before preparing input"
        );
        let prepared = start
            .prepared_prompt
            .as_ref()
            .context("prepared prompt is missing")?;
        crate::error::ensure!(
            self.finalizing_exchange()?.is_none(),
            "previous exchange finalization is still pending"
        );
        let current = self.tasks.current()?;
        let active = self
            .exchange
            .as_mut()
            .context("active exchange is missing")?;
        crate::error::ensure!(
            active.exchange_id.as_str() == prepared.exchange.id,
            "provider thread belongs to a different exchange"
        );
        if let Some(permit) = &active.task_permit
            && let Err(error) = permit.validate(current.as_ref())
        {
            // The user replaced the task while this exchange ran, and a later turn of the same
            // exchange, such as a check result's, continues it. That turn carries no authority
            // over the new task, whose own entry runs once the exchange closes.
            if current
                .as_ref()
                .is_some_and(|task| &task.id != permit.task_id())
            {
                active.task_permit = None;
            } else {
                return Err(error);
            }
        }
        start.phase = StartStep::OpeningThread;
        Ok(ExchangeAction::Run(ExchangeJob::OpenThread {
            registry: self.provider_threads(),
            cancellation: self.turn_cancellation.capture(),
            session_id: SessionId::from(self.info.id.as_str()),
        }))
    }

    /// Bind tools to the prompt's task and reserve the invocation before sending.
    pub(crate) fn start_provider_turn(
        &mut self,
        prepared_prompt: &mut Option<PreparedPrompt>,
        thread: Arc<ThreadHandle>,
    ) -> Result<ProviderStream> {
        let prepared = prepared_prompt
            .as_ref()
            .context("prepared prompt is missing")?;
        let mut prompt = self.initial_prompt(prepared)?;
        let tools = &mut prompt.tools;
        let policy = tools.permission_policy.clone()
            .context("request permission policy is missing")?;
        tools.bind_callback_state();
        let callback_permit = tools.callback_permit();
        let (repository, repository_lease) =
            crate::session::tools::repository::RepositoryToolScope::open(
                self.info.id.clone(),
                prepared.exchange.id.clone(),
                PathBuf::from(&self.info.workspace),
                policy.clone(),
                self.turn_cancellation.requested_flag(),
                Arc::clone(&self.runtime.repositories),
                Arc::clone(&self.runtime.diff),
                callback_permit.clone(),
            )?;
        let submission_record = prepared.submission.record()?;
        let input_id = submission_record.input_message_id.as_deref();
        let mut session = self.info.clone();
        session.active_task = self.tasks.current()?;
        let task = prompt_task(session.active_task.as_ref(), prepared.mode, input_id);
        let (harness, inspection_lease) =
            crate::session::tools::session::HarnessInspectionScope::open(
                session,
                self.view.data_root.clone(),
                self.runtime.permission_store
                    .read()
                    .map_err(|_| crate::HarnessError::Poisoned("permission store lock poisoned"))?
                    .open()
                    .0,
                policy.clone(),
                self.turn_cancellation.requested_flag(),
                Some(self.view.timeline.clone()),
                self.runtime.trace.clone(),
                self.source_locations.clone(),
                callback_permit.clone(),
            )?;
        let (lsp, lsp_lease) = self.runtime.lsp.scope(
            self.info.id.clone(),
            prepared.exchange.id.clone(),
            self.view.data_root.clone(),
            PathBuf::from(&self.info.workspace),
            policy,
            self.turn_cancellation.subscribe(),
            callback_permit,
        );
        tools.lsp = Some(lsp);
        tools.repository = Some(repository);
        tools.harness = Some(harness);
        if let Some(selected_thread) = prepared.thread.as_ref() {
            crate::error::ensure!(
                Arc::ptr_eq(selected_thread, &thread),
                "provider thread changed after preparing the prompt"
            );
        }
        let request = &mut prompt.request;
        self.attach_pending_inputs(
            request, prepared, input_id, task.as_ref().map(|task| &task.permit),
        )?;
        let scope = self.record_invocation(request, prepared, &submission_record)?;

        let tools = &mut prompt.tools;
        let (callback_sender, callbacks) =
            crate::session::provider::CallbackRequest::channel();
        tools.tool_callbacks = Some(callback_sender);
        let callback_permit = tools.callback_permit();
        let (provider_event_sink, stream) = crate::session::provider::events::channel(scope.clone());
        let tool_admission =
            Arc::new(crate::session::provider::tool_admission::ToolAdmission::default());
        tools.tool_admission = Some(tool_admission.clone());
        let session_events = self.provider_events.current();
        let event_claim = Some(session_events.claim_for_call());
        session_events.watch_tools(&scope, &tool_admission)?;

        let current_task = self.tasks.current()?;
        let execution = match &current_task {
            Some(task) => self.execution_record(task)?,
            None => None,
        }
        .filter(|record| record.state == PlanExecutionState::Active);
        let plan_tool_requests =
            if request.mode == PromptMode::ExecutePlan && let Some(execution) = execution {
                let (sender, receiver) = PlanToolSender::channel(
                    self.tasks.clone(),
                    tools
                        .task_permit
                        .clone()
                        .context("plan tools require a task permit")?,
                    execution,
                );
                tools.plan_tools = Some(sender);
                Some(receiver)
            } else {
                None
            };
        let execution_id = execution.map(|record| record.id.clone());
        let (check_scope, check_lease) = self.open_check_tools(
            request.mode,
            &scope,
            &provider_event_sink,
            current_task.as_ref(),
            prepared.exchange.check_setup.is_some(),
            callback_permit.clone(),
        );
        tools.checks = Some(check_scope);

        // Install host settlement ownership before native callbacks can be dispatched.
        let submission = request
            .submission
            .as_ref()
            .context("prepared request has no input receipt")?;
        if prepared.resumed_user_steer {
            // A steer sent between turns uses the same addressed acceptance as a
            // steer deferred by the previous invocation. Native start consumes it.
            submission.bind_steering_fallback(submission.record()?.attempt_id.clone(), scope.clone())?;
        }
        thread.reserve_invocation(scope.clone(), submission.clone())?;
        let active = self
            .parent_input
            .activate(Some(provider_event_sink.clone()))?;
        let settlement =
            Arc::new(crate::session::provider::threads::SettlementCell::default());
        let current = self.exchange.as_mut().context("no exchange for this prompt")?;
        crate::error::ensure!(
            scope.thread_id == crate::session::provider::ThreadIdentity::root(&self.info.id).thread_id()
                && scope.exchange_id == current.exchange_id,
            "provider prompt belongs to another exchange"
        );
        if let Some(permit) = &current.task_permit {
            permit.validate(self.tasks.current()?.as_ref())?;
        }
        let prepared = prepared_prompt.take().expect("prepared prompt validated above");
        current.begin_prompt(prepared.exchange, &scope, &prompt.request.input);
        let checkpoint = current.checkpoint.take();
        // Prior-turn usage remains useful for display but cannot authorize maintenance
        // for a new submission until that submission reports fresh context usage.
        let mut scan_interval = tokio::time::interval_at(
            tokio::time::Instant::now() + std::time::Duration::from_secs(5),
            std::time::Duration::from_secs(5),
        );
        scan_interval.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Skip);
        Ok(ProviderStream {
            todos: None,
            callbacks,
            callback: None,
            scope,
            task,
            timeline: self.view.timeline.clone(),
            submissions: self.submission_store.clone(),
            checkpoint,
            prompt,
            settlement,
            _repository_lease: repository_lease,
            _inspection_lease: inspection_lease,
            _lsp_lease: lsp_lease,
            events: stream,
            stream_open: true,
            cancellation: self.turn_cancellation.capture(),
            tool_admission,
            state: PromptState::pending(),
            collection: None,
            provider_event_sink,
            engine: thread,
            steering: ProviderSteering {
                active,
                deferred: std::collections::VecDeque::new(),
                pending: Arc::new(PendingSteering::default()),
                refresh_readiness: false,
            },
            question_changes: self.view.questions.changed.subscribe(),
            plan_tool_requests,
            pending_execution_phase: None,
            callback_permit,
            steering_sent: None,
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
            pending_events: std::collections::VecDeque::new(),
            event_claim,
            sending_events: false,
            finalization: None,
            draining_events: false,
            failure: None,
        })
    }

    /// Build the provider request and apply prompt-specific settings and notices.
    fn initial_prompt(&mut self, prepared: &PreparedPrompt) -> Result<ProviderPrompt> {
        // A user message during plan review is a plan discussion; its rules are the kind's fixed
        // instructions, so the user's words reach the model unmodified. The plan task section
        // names the plan, so no active-plan line is needed.
        let input = self.plan_turn_input(prepared.input.clone(), prepared.mode)?;
        let mut prompt = self.provider_prompt(input, prepared.mode)?;
        let request = &mut prompt.request;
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
        if let Some(selection) = prepared.executor_model.as_ref() {
            let mut selected = self.info.clone();
            selection.apply(&mut selected);
            request.model = selected.model;
            request.effort = selected.effort;
            request.context_window = selected.context_window;
            request.service_tier = selected.service_tier;
        }
        request.submission = Some(prepared.submission.clone());
        let root_thread = crate::session::provider::ThreadIdentity::root(&self.info.id);
        if let Some(feedback) = self.view.approvals.take_timeout_feedback(&root_thread)? {
            request
                .input
                .push_notice(forge_provider_api::forge::Notice::PermissionTimeout {
                    feedback: feedback.feedback(),
                });
        }
        Ok(prompt)
    }

    /// Allocate the invocation identity before enabling provider callbacks.
    fn record_invocation(
        &mut self,
        request: &ProviderRequest,
        prepared: &PreparedPrompt,
        submission: &SubmissionRecord,
    ) -> Result<InvocationScope> {
        let input_id = submission.input_message_id.as_deref();
        let prompt_id = match (request.input.prompt_id(), input_id) {
            (Some(id), _) => Some(id),
            (None, Some(input_id)) => self.prompt_id(input_id)?,
            (None, None) => None,
        };
        let thread_id = request.thread()?.thread_id();
        let exchange_id = ExchangeId::from(prepared.exchange.id.as_str());
        let turn_id = self.store.record_provider_turn(
            &exchange_id,
            self.provider_runtime.provider.descriptor().kind.as_str(),
            (!request.effort.is_empty()).then_some(request.effort.as_str()),
            self.clock.now_ms(),
            &TurnInput {
                prompt_id,
                input_id: submission.input_message_id.clone(),
                requested_service_tier: Some(request.service_tier),
            },
        )?;
        Ok(InvocationScope { thread_id, exchange_id, turn_id })
    }

    /// Open the check tools for the selected invocation and task.
    fn open_check_tools(
        &self,
        mode: PromptMode,
        scope: &InvocationScope,
        events: &HarnessEventSink,
        task: Option<&Task>,
        check_setup: bool,
        callback_permit: Option<TaskCallbackPermit>,
    ) -> (Arc<CheckToolScope>, CheckToolLease) {
        CheckToolScope::open(
            self.view.check_runner.clone(),
            CheckToolContext {
                callback_permit,
                task_id: task.map(|task| {
                    task.entry
                        .as_ref()
                        .map(|entry| entry.id.as_str())
                        .unwrap_or(task.revision.as_str())
                        .to_owned()
                }),
                shell: self.info.shell,
                mode,
                permission: self.info.approval_mode,
                permissions: self.view.approvals.clone(),
                scope: scope.clone(),
                authorization_sink: events.clone(),
                // Check setup edits the project's checks in its own exchange; the session's
                // check editing setting stays as the user chose it.
                editing: if check_setup {
                    Arc::new(AtomicBool::new(true))
                } else {
                    self.view.check_editing.clone()
                },
                check_setup_active: check_setup,
                cancelled: self.turn_cancellation.subscribe(),
                sink: self.event_sink.clone(),
            },
        )
    }

    /// Select prior inputs for a new exchange or result reports for an existing exchange.
    fn attach_pending_inputs(
        &self,
        request: &mut ProviderRequest,
        prepared: &PreparedPrompt,
        opening_id: Option<&str>,
        permit: Option<&TaskPermit>,
    ) -> Result<()> {
        let mut message_ids = Vec::new();
        let queue = &self.view.input.pending;
        if let Some(id) = opening_id
            && queue.contains(id)
        {
            message_ids.push(id.to_owned());
        }
        for id in request.input.turn().restarted_steering_ids() {
            if queue.contains(id)
                && !message_ids.iter().any(|sent| sent == id)
            {
                message_ids.push(id.to_owned());
            }
        }
        let opening = prepared.exchange.turn.is_empty();
        let mut inputs = Vec::new();
        for pending in queue.snapshot() {
            if (opening && opening_id == Some(pending.id.as_str()))
                || message_ids.contains(&pending.id)
                || queue.awaits_tool_confirmation(&pending.id)
            {
                continue;
            }
            let include = if opening {
                self.include_opening_input(&pending, permit)?
            } else {
                pending.result_exchange_id() == Some(prepared.exchange.id.as_str())
                    && self.submission_store.can_send_pending(&self.info.id, &pending.id, None)?
            };
            if include {
                inputs.push(pending.input.clone());
                message_ids.push(pending.id.clone());
            }
        }
        request.pending_inputs = inputs.into();
        request.pending_message_ids = message_ids.into();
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
                use crate::session::questions::{ReplyContext, ReplyAction};

                let task = self.tasks.current()?;
                let replies = pending.input.replies().context("pending input has no replies")?;
                let action = self.view.questions.reply_disposition(
                    question.task_id.as_deref(),
                    replies.iter(),
                    ReplyContext::Opening {
                        task: task.as_ref(),
                        permit,
                    },
                )?;
                Ok(action == ReplyAction::IncludeWithTurn
                    && self.submission_store.can_send_pending(&self.info.id, &pending.id, None)?)
            }
            PendingSource::Input => Ok(true),
        }
    }
}

/// Select the task whose accepted entry or current input authorizes this prompt.
fn prompt_task(task: Option<&Task>, mode: PromptMode, input_id: Option<&str>) -> Option<PromptTask> {
    task
        .filter(|task| {
            (task.kind() != crate::task::TaskKind::Implement
                || mode == PromptMode::ExecutePlan)
                && (task.entry_accepted()
                    || task
                        .entry
                        .as_ref()
                        .is_some_and(|entry| Some(entry.id.as_str()) == input_id))
        })
        .map(PromptTask::from)
}
