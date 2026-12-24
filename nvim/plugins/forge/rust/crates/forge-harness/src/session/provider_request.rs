//! Build the provider request and its turn context from committed session settings.

use super::*;

impl Session {
    /// Capture queued input and committed configuration without borrowing an earlier foreground's context.
    /// Native admission seals any later task or question overrides into the same receipt.
    pub(crate) fn input_submission_request(
        &self,
        input: ProviderInput,
        mode: PromptMode,
    ) -> Result<ProviderRequest> {
        let input = if !self.info.background {
            input.with_open_questions(self.observer.questions.snapshot().prompt_questions())
        } else {
            input
        };
        Ok(ProviderRequest {
            send_tracker: forge_provider_api::submission::SendTracker::default(),
            harness_session_id: self.info.id.clone(),
            workspace: self.info.workspace.clone(),
            input,
            mode: if self.info.background {
                PromptMode::Background
            } else {
                mode
            },
            model: self.info.model.clone(),
            effort: self.info.effort.clone(),
            context_window: self.info.context_window.clone(),
            service_tier: self.info.service_tier,
            access: self.info.access.clone(),
            approval_mode: self.info.approval_mode,
            provider_session_id: self
                .info
                .provider_session_id
                .clone()
                .map(TryInto::try_into)
                .transpose()?,
            submission: None,
            pending_inputs: Default::default(),
            pending_message_ids: Vec::new(),
            control_context: None,
        })
    }

    /// Bind the current foreground's input decorations and tool context to an invocation snapshot.
    pub(crate) fn provider_request(
        &self,
        input: ProviderInput,
        mode: PromptMode,
    ) -> Result<ProviderRequest> {
        let mut request = self.input_submission_request(input, mode)?;
        if !self.submitted_attachments.is_empty() {
            request.input = request
                .input
                .with_attachments(self.submitted_attachments.clone());
        }
        request.access = self.foreground_access(request.access);
        request.control_context = Some(self.control_turn_context(request.mode)?);
        if let Some(authoring) = request
            .control_context
            .as_ref()
            .and_then(|context| context.plan_authoring.as_ref())
        {
            let directory = authoring.directory().to_string_lossy().into_owned();
            let baseline = authoring
                .readable_directory()
                .to_string_lossy()
                .into_owned();
            if mode != PromptMode::ExecutePlan {
                request.access.effective_write_roots = Some(Arc::new(vec![directory.clone()]));
            }
            let mut roots = vec![directory, baseline];
            if let Some(report) = authoring.report_directory() {
                roots.push(report.display().to_string());
            }
            request.access.effective_read_roots = Some(Arc::new(roots));
        }
        if let Some(selection) = &self.question_model {
            let model = selection
                .model
                .clone()
                .unwrap_or_else(|| self.info.model.clone());
            if model != request.model {
                request.context_window = None;
            }
            request.model = model;
            request.effort = selection.effort.clone().unwrap_or_else(|| "default".into());
            request.service_tier = selection.service_tier.unwrap_or_default();
        }
        Ok(request)
    }

    /// Apply the write restriction of question discussions to the foreground's selected access.
    pub(super) fn foreground_access(
        &self,
        mut access: crate::session::AccessPolicy,
    ) -> crate::session::AccessPolicy {
        if self.question_discussion {
            access.write_access = crate::session::WriteScope::Off;
            access.writable_directory.clear();
        }
        access
    }

    fn control_turn_context(
        &self,
        mode: PromptMode,
    ) -> Result<crate::session::tools::ControlTurnContext> {
        let permission_policy = self
            .runtime.permission_store
            .write()
            .map_err(|_| crate::HarnessError::Poisoned("permission store lock poisoned"))?
            .refreshed()?;
        let (generation, runtime) = self.tasks.callback_snapshot()?;
        let task = runtime.active_task.as_ref();
        if mode == PromptMode::Background {
            let mut context = crate::session::tools::ControlTurnContext::inactive(mode);
            context.tasks = Some(self.tasks.clone());
            context.permission_required = true;
            context.session_permissions = Some(self.observer.approvals.clone());
            context.permission_policy = Some(permission_policy);
            context.task_generation = Some(generation);
            context.task_permit = task.map(|task| task.permit());
            return Ok(context);
        }
        let plan = runtime.active_plan();
        let document = if let Some(plan) = plan {
            match self
                .observer.plan_file
                .read_working_document(&self.info.id, &plan.id)
            {
                Ok(document) => Some(document),
                // A working document is optional until the first draft is saved.
                Err(error) if matches!(error.kind(), crate::HarnessError::Io(io) if io.kind() == std::io::ErrorKind::NotFound) => {
                    None
                }
                Err(error) => return Err(error),
            }
        } else {
            None
        };
        let capture_width = document
            .as_ref()
            .and_then(|document| document.design.as_ref())
            .map(|design| design.line_width);
        // Only a chat continued from another provider whose own conversation has no started
        // turn receives its source's record; storage decides from saved turns.
        // Read through the shared read pool: live history forbids reads on the history writer.
        let handoff = if self.provider_fork {
            crate::history::ReadStore::current(&self.observer.data_root)?
                .load_continuation_handoff(&self.info.id)?
                .map(Arc::new)
        } else {
            None
        };
        Ok(crate::session::tools::ControlTurnContext {
            session_permissions: Some(self.observer.approvals.clone()),
            turn_updates: Default::default(),
            questions: Some(self.observer.questions.clone()),
            question_events: self.question_events.clone(),
            tool_callbacks: None,
            question_invocation: None,
            question_exchange_id: self
                .exchange_runtime
                .as_ref()
                .map(|runtime| runtime.exchange_id.as_str().to_owned()),
            question_discussion: self.question_discussion,
            report: None,
            tasks: Some(self.tasks.clone()),
            task_start: None,
            callback_state: None,
            task_permit: task.map(|task| task.permit()),
            task_generation: Some(generation),
            permission_policy: Some(permission_policy),
            permission_required: true,
            tool_admission: None,
            file_permissions: None,
            checks: None,
            submission_cancelled: Some(self.turn_cancellation.submission_flag()),
            checkpoint: self
                .exchange_runtime
                .as_ref()
                .and_then(|runtime| runtime.tool_gate.clone()),
            check_shell: self.info.shell,
            mode,
            plan_state: plan.map(|plan| plan.state),
            plan_document: document,
            plan_authoring: if mode == PromptMode::ExecutePlan && !self.question_discussion {
                match task.map(|task| &task.workflow) {
                    Some(crate::session::tasks::WorkflowSnapshot::Implement { execution }) => {
                        crate::error::ensure!(
                            execution.record.session_id == self.info.id,
                            "execution belongs to another session"
                        );
                        Some(self.amendment_scope(&execution.record)?)
                    }
                    _ => None,
                }
            } else if matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion)
                && !self.question_discussion
                && plan.is_some_and(|plan| {
                    plan.state != crate::session::planning::PlanState::ConfiguringChecks
                })
            {
                plan.map(|plan| {
                    crate::session::planning::PlanAuthoringScope::new(
                        self.observer.plan_file.clone(),
                        self.info.id.clone(),
                        plan.id.clone(),
                        self.info.access.write_access,
                        capture_width,
                    )
                })
            } else {
                None
            },
            // A paused task is named as paused in every turn; otherwise Plan, Execute, and Goal
            // turns carry their workflow material as the `<task>` section.
            task_instructions: if let Some(paused) = task.and_then(Self::paused_task_instructions) {
                Some(paused)
            } else {
                match mode {
                    PromptMode::Plan | PromptMode::PlanDiscussion => plan.map(|plan| {
                        crate::session::provider::TaskInstructions::Plan {
                            request: plan.request.clone(),
                        }
                    }),
                    PromptMode::ExecutePlan => self.execution_task_instructions(&runtime)?,
                    PromptMode::GoalContinuation => task
                        .filter(|task| task.kind() != crate::session::tasks::TaskKind::Plan)
                        .map(|task| {
                            crate::session::provider::TaskInstructions::Goal(
                                forge_provider_api::forge::GoalTask {
                                    objective: task.title().to_owned(),
                                },
                            )
                        }),
                    _ => None,
                }
            },

            workspace_root: Some(PathBuf::from(&self.info.workspace)),
            repository: None,
            repository_access: None,
            repository_process: None,
            harness: None,
            lsp: None,
            aside: crate::session::tools::AsideToolScope::open(
                &self.info,
                &self.runtime.origin_sessions,
            ),
            execution: None,
            handoff,
        })
    }
}
