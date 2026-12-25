//! Build provider requests using the session's current settings and task.

use super::*;
use super::provider::ProviderPrompt;
use super::tools::ToolContext;
use crate::history::session_cache::RuntimeSnapshot;
use crate::plan::{PlanAuthoringScope, PlanDocument};

impl Session {
    /// Capture queued input and committed configuration without borrowing an earlier request's context.
    /// Native admission seals any later task or question overrides into the same receipt.
    pub(crate) fn input_submission_request(
        &self,
        input: ProviderInput,
        mode: PromptMode,
    ) -> Result<ProviderRequest> {
        let input = if !self.info.background {
            input.with_open_questions(self.view.questions.snapshot().prompt_questions())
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
            pending_message_ids: Default::default(),
            check_shell: self.info.shell,
        })
    }

    /// Apply request attachments, access restrictions and model overrides.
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
        request.access = self.prompt_access(request.access);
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

    /// Apply the write restriction of question discussions to the request's selected access.
    pub(super) fn prompt_access(
        &self,
        mut access: crate::session::AccessPolicy,
    ) -> crate::session::AccessPolicy {
        if self.question_discussion {
            access.write_access = crate::session::WriteScope::Off;
            access.writable_directory.clear();
        }
        access
    }

    /// Capture permissions and tool access only for a turn that will run.
    pub(crate) fn provider_prompt(&self, input: ProviderInput, mode: PromptMode) -> Result<ProviderPrompt> {
        let mut request = self.provider_request(input, mode)?;
        let tools = self.tool_context(request.mode)?;
        if let Some(authoring) = &tools.plan_authoring {
            let directory = authoring.directory().to_string_lossy().into_owned();
            let baseline = authoring
                .readable_directory()
                .to_string_lossy()
                .into_owned();
            if request.mode != PromptMode::ExecutePlan {
                request.access.effective_write_roots = Some(Arc::new(vec![directory.clone()]));
            }
            let mut roots = vec![directory, baseline];
            if let Some(report) = authoring.report_directory() {
                roots.push(report.display().to_string());
            }
            request.access.effective_read_roots = Some(Arc::new(roots));
        }
        let handoff = if self.provider_fork && request.mode != PromptMode::Background {
            crate::history::ReadStore::current(&self.view.data_root)?
                .load_fork_handoff(&self.info.id)?
                .map(Arc::new)
        } else {
            None
        };
        Ok(ProviderPrompt { request, tools, handoff })
    }

    /// Refresh the task settings and keep the open turn's tool scopes and callback channel.
    pub(super) fn prompt_for_answers(
        &self,
        previous: &ProviderPrompt,
        input: ProviderInput,
        mode: PromptMode,
    ) -> Result<ProviderPrompt> {
        let mut prompt = self.provider_prompt(input, mode)?;
        let (current, old) = (&mut prompt.tools, &previous.tools);
        current.turn_updates = old.turn_updates.clone();
        current.tool_callbacks = old.tool_callbacks.clone();
        current.checkpoint = old.checkpoint.clone();
        current.tool_admission = old.tool_admission.clone();
        current.checks = old.checks.clone();
        current.repository = old.repository.clone();
        current.harness = old.harness.clone();
        current.lsp = old.lsp.clone();
        current.plan_tools = old.plan_tools.clone();

        let request = &mut prompt.request;
        request.provider_session_id = previous
            .request
            .provider_session_id
            .clone()
            .or(request.provider_session_id.take());
        Ok(prompt)
    }

    fn tool_context(&self, mode: PromptMode) -> Result<ToolContext> {
        let permission_policy = self
            .runtime.permission_store
            .write()
            .map_err(|_| crate::HarnessError::Poisoned("permission store lock poisoned"))?
            .refreshed()?;
        let (generation, runtime) = self.tasks.callback_snapshot()?;
        let task = runtime.active_task.as_ref();
        let tools = ToolContext {
            session_permissions: Some(self.view.approvals.clone()),
            permission_policy: Some(permission_policy),
            permission_required: true,
            tasks: Some(self.tasks.clone()),
            task_permit: task.map(|task| task.permit()),
            task_generation: Some(generation),
            ..ToolContext::inactive(mode)
        };
        if mode == PromptMode::Background {
            return Ok(tools);
        }
        let plan = runtime.active_plan();
        let document = self.read_plan_draft(plan)?;
        let authoring = self.plan_authoring(mode, &runtime, document.as_ref())?;
        let prompt_task = self.task_section(mode, &runtime, authoring.as_ref())?.map(Arc::new);
        let exchange = self.exchange.as_ref();
        Ok(ToolContext {
            questions: Some(self.view.questions.clone()),
            question_events: self.question_events.clone(),
            question_exchange_id: exchange.map(|exchange| exchange.exchange_id.clone()),
            question_discussion: self.question_discussion,
            submission_cancelled: Some(self.turn_cancellation.submission_flag()),
            checkpoint: exchange.and_then(|exchange| exchange.tool_gate.clone()),
            plan_state: plan.map(|plan| plan.state),
            plan_document: document,
            plan_authoring: authoring,
            prompt_task,
            workspace_root: Some(PathBuf::from(&self.info.workspace)),
            aside: crate::session::tools::AsideToolScope::open(
                &self.info,
                &self.runtime.origin_sessions,
            ),
            ..tools
        })
    }

    fn read_plan_draft(&self, plan: Option<&PlanRecord>) -> Result<Option<PlanDocument>> {
        let Some(plan) = plan else { return Ok(None) };
        match self.view.plan_file.read_working_document(&self.info.id, &plan.id) {
            Ok(document) => Ok(Some(document)),
            // The working file appears when the first draft is saved.
            Err(error) if matches!(error.kind(), crate::HarnessError::Io(io)
                if io.kind() == std::io::ErrorKind::NotFound) => Ok(None),
            Err(error) => Err(error),
        }
    }

    fn plan_authoring(
        &self,
        mode: PromptMode,
        runtime: &RuntimeSnapshot,
        document: Option<&PlanDocument>,
    ) -> Result<Option<PlanAuthoringScope>> {
        if self.question_discussion {
            return Ok(None);
        }
        if mode == PromptMode::ExecutePlan {
            let Some(crate::task::WorkflowSnapshot::Implement { execution }) =
                runtime.active_task.as_ref().map(|task| &task.workflow)
            else {
                return Ok(None);
            };
            crate::error::ensure!(
                execution.record.session_id == self.info.id,
                "execution belongs to another session"
            );
            return self.amendment_scope(&execution.record).map(Some);
        }
        if !matches!(mode, PromptMode::Plan | PromptMode::PlanDiscussion) {
            return Ok(None);
        }
        let plan = runtime.active_plan()
            .filter(|plan| plan.state != crate::plan::PlanState::ConfiguringChecks);
        Ok(plan.map(|plan| PlanAuthoringScope::new(
            self.view.plan_file.clone(),
            self.info.id.clone(),
            plan.id.clone(),
            self.info.access.write_access,
            document.and_then(|draft| draft.design.as_ref()).map(|design| design.line_width),
        )))
    }

    /// Keep paused tasks visible even when the new prompt is an ordinary chat message.
    fn task_section(
        &self,
        mode: PromptMode,
        runtime: &RuntimeSnapshot,
        authoring: Option<&PlanAuthoringScope>,
    ) -> Result<Option<forge_provider_api::forge::Task>> {
        use forge_provider_api::forge::{GoalTask, PlanTask, Task};

        let task = runtime.active_task.as_ref();
        if let Some(paused) = task.and_then(Self::paused_task) {
            return Ok(Some(Task::Paused(paused)));
        }
        Ok(match mode {
            PromptMode::Plan | PromptMode::PlanDiscussion => {
                authoring.zip(runtime.active_plan()).map(|(scope, plan)| {
                    Task::Plan(PlanTask {
                        plan_id: scope.plan_id().to_owned(),
                        directory: scope.directory().display().to_string(),
                        request: plan.request.clone(),
                        contract: crate::plan::PlanPrompt::planning_contract().to_owned(),
                    })
                })
            }
            PromptMode::ExecutePlan => self.execution_task(runtime)?.map(Task::Execute),
            PromptMode::Goal => task
                .filter(|task| task.kind() != crate::task::TaskKind::Plan)
                .map(|task| Task::Goal(GoalTask { objective: task.title().to_owned() })),
            _ => None,
        })
    }

    fn paused_task(
        task: &crate::task::Task,
    ) -> Option<forge_provider_api::forge::PausedTask> {
        use forge_provider_api::forge::{PausedTask, PausedTaskKind};
        if task.status() != crate::task::TaskStatus::Paused {
            return None;
        }
        let (kind, objective) = match &task.workflow {
            crate::task::WorkflowSnapshot::Goal { goal } => {
                (PausedTaskKind::Goal, goal.objective.clone())
            }
            crate::task::WorkflowSnapshot::Plan { plan } => {
                (PausedTaskKind::Plan, plan.artifact.request.clone())
            }
            crate::task::WorkflowSnapshot::Implement { execution } => {
                (PausedTaskKind::Execute, execution.title.clone())
            }
        };
        Some(PausedTask { kind, objective })
    }
}
