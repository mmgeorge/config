//! Open the provider thread and prepare the prompt's tools and event streams.

use std::path::PathBuf;
use std::sync::{Arc, atomic::AtomicBool};

use crate::error::{Context, Result};
use crate::history::pending_messages::{PendingMessage, PendingSource};
use crate::plan::PlanExecutionState;
use crate::session::{
    Exchange, Session, TurnCancellationSignal, TurnCancelledError,
    checks::{CheckToolContext, CheckToolLease, CheckToolScope},
    plan_execution::PlanToolSender,
    provider::{
        HarnessEventSink, PromptMode, ProviderPrompt, ProviderRequest, ProviderRuntime, SessionId,
        submission::SubmissionRecord, threads::ThreadHandle,
    },
    tasks::TaskCallbackPermit,
};
use crate::task::{Task, TaskPermit};
use forge_history::exchange::start::TurnInput;
use forge_provider_api::InvocationScope;

use super::super::{InputRequest, InputStage, RunningTurn, Turn, TurnEvents, TurnQuestions};
use super::{ExchangeDraft, PreparedPrompt};
use crate::session::plan_execution::{PromptTask, TurnPlan};
use crate::session::tool_callback::TurnTools;

/// Open the session's provider thread, or give up when the turn is cancelled.
pub(super) struct ThreadOpening {
    registry: Arc<ProviderRuntime>,
    session_id: SessionId,
    cancellation: Arc<TurnCancellationSignal>,
}

impl ThreadOpening {
    pub(super) async fn run(self) -> Result<Arc<ThreadHandle>> {
        tokio::select! {
            biased;
            () = self.cancellation.cancelled() => Err(TurnCancelledError.into()),
            thread = self.registry.open_thread(&self.session_id) => thread.map_err(Into::into),
        }
    }
}

impl Session {
    /// Open the thread after the previous exchange closes and the new one has a baseline.
    pub(super) fn prepare_thread_opening(
        &mut self,
        draft: &ExchangeDraft,
    ) -> Result<ThreadOpening> {
        let prepared = draft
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
            active.exchange_id == prepared.exchange_id,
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
        Ok(ThreadOpening {
            registry: self.provider_threads(),
            cancellation: self.turn_cancellation.capture(),
            session_id: SessionId::from(self.info.id.as_str()),
        })
    }

    /// Attach the opened thread if the exchange and its task are still the ones being opened.
    pub(super) fn start_turn(
        &mut self,
        request: &mut InputRequest,
        thread: Arc<ThreadHandle>,
    ) -> Result<()> {
        let InputStage::Opening(draft) = &mut request.stage else {
            crate::error::bail!("the input already started its turn");
        };
        let prepared = draft
            .prepared_prompt
            .as_ref()
            .context("prepared prompt is missing")?;
        let active = self
            .exchange
            .as_ref()
            .context("active exchange is missing")?;
        crate::error::ensure!(
            active.exchange_id == prepared.exchange_id,
            "exchange changed while opening the provider thread"
        );
        if let Some(permit) = &active.task_permit {
            permit.validate(self.tasks.current()?.as_ref())?;
        }
        let running = self.start_provider_turn(&mut draft.prepared_prompt, thread)?;
        request.stage = InputStage::Turn {
            running: Box::new(running),
            finished: None,
        };
        Ok(())
    }

    /// Bind tools to the prompt's task and reserve the invocation before sending.
    pub(crate) fn start_provider_turn(
        &mut self,
        prepared_prompt: &mut Option<PreparedPrompt>,
        thread: Arc<ThreadHandle>,
    ) -> Result<RunningTurn> {
        let prepared = prepared_prompt
            .as_ref()
            .context("prepared prompt is missing")?;
        let exchange = self
            .live_exchange(prepared.exchange_id.as_str())?
            .context("the opened exchange is missing")?;
        let mut prompt = self.initial_prompt(prepared)?;
        let tools = &mut prompt.tools;
        let policy = tools
            .permission_policy
            .clone()
            .context("request permission policy is missing")?;
        tools.bind_callback_state();
        let callback_permit = tools.callback_permit();
        let (repository, repository_lease) =
            crate::session::tools::repository::RepositoryToolScope::open(
                self.info.id.clone(),
                prepared.exchange_id.to_string(),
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
                self.runtime
                    .permission_store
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
            prepared.exchange_id.to_string(),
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
            request,
            prepared,
            &exchange,
            input_id,
            task.as_ref().map(|task| &task.permit),
        )?;
        let scope = self.record_invocation(request, prepared, &submission_record)?;

        let tools = &mut prompt.tools;
        let (callback_sender, callbacks) = crate::session::provider::CallbackRequest::channel();
        tools.tool_callbacks = Some(callback_sender);
        let callback_permit = tools.callback_permit();
        let (provider_event_sink, events) =
            crate::session::provider::events::channel(scope.clone());
        let tool_admission =
            Arc::new(crate::session::provider::tool_admission::ToolAdmission::default());
        tools.tool_admission = Some(tool_admission.clone());
        let session_events = self.provider_events.current();
        session_events.watch_tools(&scope, &tool_admission)?;

        let current_task = self.tasks.current()?;
        let implementing = match &current_task {
            Some(task) => self.execution_record(task)?,
            None => None,
        }
        .is_some_and(|record| record.state == PlanExecutionState::Active);
        let plan_tool_requests = if request.mode == PromptMode::ExecutePlan && implementing {
            let (sender, receiver) = PlanToolSender::channel(
                self.tasks.clone(),
                tools
                    .task_permit
                    .clone()
                    .context("plan tools require a task permit")?,
            );
            tools.plan_tools = Some(sender);
            Some(receiver)
        } else {
            None
        };
        let (check_scope, check_lease) = self.open_check_tools(
            request.mode,
            &scope,
            &provider_event_sink,
            current_task.as_ref(),
            exchange.check_setup,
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
            submission
                .bind_steering_fallback(submission.record()?.attempt_id.clone(), scope.clone())?;
        }
        let active = self
            .parent_input
            .activate(Some(provider_event_sink.clone()))?;
        let current = self
            .exchange
            .as_mut()
            .context("no exchange for this prompt")?;
        crate::error::ensure!(
            scope.thread_id
                == crate::session::provider::ThreadIdentity::root(&self.info.id).thread_id()
                && scope.exchange_id == current.exchange_id,
            "provider prompt belongs to another exchange"
        );
        if let Some(permit) = &current.task_permit {
            permit.validate(self.tasks.current()?.as_ref())?;
        }
        prepared_prompt.take();
        current.begin_prompt(exchange, &scope, &prompt.request.input);
        let checkpoint = current
            .checkpoint
            .as_ref()
            .map(|checkpoint| checkpoint.ready());
        Ok(RunningTurn {
            turn: Turn::new(
                scope,
                thread,
                prompt,
                self.submission_store.clone(),
                self.turn_cancellation.capture(),
                provider_event_sink,
                active,
                TurnEvents::new(events, session_events),
            ),
            tools: TurnTools::new(
                callbacks,
                callback_permit,
                tool_admission,
                check_lease,
                repository_lease,
                inspection_lease,
                lsp_lease,
            ),
            plan: TurnPlan::new(task, plan_tool_requests),
            questions: TurnQuestions::new(
                self.view.questions.changed.subscribe(),
                self.question_model.is_none(),
            ),
            todos: None,
            checkpoint,
            update_sink: self.event_sink.clone(),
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
        let exchange_id = prepared.exchange_id.clone();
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
        Ok(InvocationScope {
            thread_id,
            exchange_id,
            turn_id,
        })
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
            },
        )
    }

    /// Select prior inputs for a new exchange or result reports for an existing exchange.
    fn attach_pending_inputs(
        &self,
        request: &mut ProviderRequest,
        prepared: &PreparedPrompt,
        exchange: &Exchange,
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
            if queue.contains(id) && !message_ids.iter().any(|sent| sent == id) {
                message_ids.push(id.to_owned());
            }
        }
        let opening = exchange.turn.is_empty();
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
                pending.result_exchange_id() == Some(prepared.exchange_id.as_str())
                    && self
                        .submission_store
                        .can_send_pending(&self.info.id, &pending.id, None)?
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
                use crate::session::questions::{ReplyAction, ReplyContext};

                let task = self.tasks.current()?;
                let replies = pending
                    .input
                    .replies()
                    .context("pending input has no replies")?;
                let action = self.view.questions.reply_disposition(
                    question.task_id.as_deref(),
                    replies.iter(),
                    ReplyContext::Opening {
                        task: task.as_ref(),
                        permit,
                    },
                )?;
                Ok(action == ReplyAction::IncludeWithTurn
                    && self
                        .submission_store
                        .can_send_pending(&self.info.id, &pending.id, None)?)
            }
            PendingSource::Input => Ok(true),
        }
    }
}

/// Select the task whose accepted entry or current input authorizes this prompt.
fn prompt_task(
    task: Option<&Task>,
    mode: PromptMode,
    input_id: Option<&str>,
) -> Option<PromptTask> {
    task.filter(|task| {
        (task.kind() != crate::task::TaskKind::Implement || mode == PromptMode::ExecutePlan)
            && (task.entry_accepted()
                || task
                    .entry
                    .as_ref()
                    .is_some_and(|entry| Some(entry.id.as_str()) == input_id))
    })
    .map(PromptTask::from)
}
