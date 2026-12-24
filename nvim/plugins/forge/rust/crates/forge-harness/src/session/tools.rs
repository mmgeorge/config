pub(crate) mod control_endpoint;
pub(crate) mod control_server;
mod error;
mod executor;
mod failure;
mod invocation;
pub(crate) mod mcp;

mod checks;
mod config;
mod goals;
pub(crate) mod lsp;
pub(crate) mod origin;
mod plan;
mod questions;
pub(crate) mod report;
pub mod repository;
pub(crate) mod session;

pub use error::{ToolError, ToolResult};
pub(crate) use executor::ControlToolExecutor;
pub(crate) use failure::control_tool_failure_text;
pub use forge_tools::ControlToolDefinition;
pub use forge_tools::questions::{
    plan_question_input_schema, question_answer_input_schema, question_withdraw_input_schema,
};
pub(crate) use invocation::ChildPublication;
pub use invocation::ControlToolInvocation;
pub(crate) use invocation::{validate_arguments, waits_for_answer};
pub use mcp::run_stdio;
pub(crate) use origin::AsideToolScope;

use crate::session::planning::{PlanDocument, PlanState};
use crate::session::provider::{PromptMode, TurnReport};
use std::path::PathBuf;
use std::sync::Arc;

/// Accepted plan and goal tool requests that the session must handle.
#[derive(Debug)]
enum ToolUpdate {
    PlanSubmission(crate::session::provider::PlanSubmitRequest),
    GoalTermination(crate::session::goals::GoalControl),
    GoalStatus,
}

/// Session state and tool authority captured for one provider turn.
#[derive(Clone)]
pub struct ControlTurnContext {
    pub(crate) turn_updates: Arc<crate::session::provider::TurnUpdates>,
    /// Session-owned questions visible through this invocation's control tools.
    pub(crate) questions: Option<Arc<crate::session::questions::SessionQuestions>>,
    /// Submit scoped question mutations without retaining the session owner through callbacks.
    pub(crate) question_events: Option<crate::session::QuestionEvents>,
    /// Record a tool's changes before acknowledging its native callback.
    pub(crate) tool_callbacks: Option<tokio::sync::mpsc::Sender<crate::session::provider::CallbackRequest>>,
    /// Retain registered native-child physical facts on its binding-owned observation channel.
    pub(crate) question_exchange_id: Option<String>,
    /// Authenticated provider invocation bound by the host control endpoint.
    pub(crate) question_invocation: Option<crate::session::provider::InvocationScope>,
    pub(crate) question_discussion: bool,
    pub(crate) tasks: Option<Arc<crate::session::tasks::SessionTasks>>,
    pub(crate) task_permit: Option<crate::session::tasks::TaskPermit>,
    pub(crate) callback_state: Option<Arc<crate::session::tasks::TaskCallbackState>>,
    pub(crate) task_generation: Option<u64>,
    /// Saved rules read when this turn's context was built, used only by host-tool scopes that
    /// filter the data they return, such as repository tools.
    pub(crate) permission_policy:
        Option<Arc<crate::session::approvals::matcher::CompiledPermissionDocument>>,
    pub(crate) permission_required: bool,
    /// Approval authority captured from the invoking session.
    pub(crate) session_permissions:
        Option<Arc<crate::session::provider::approval::Approvals>>,
    /// Observe root permission calls until the native item settles.
    pub(crate) tool_admission: Option<Arc<crate::session::provider::tool_admission::ToolAdmission>>,
    /// Authorize capture's source read and proposal write through the original invocation.
    pub(crate) file_permissions:
        Option<Arc<dyn forge_provider_api::permissions::ProviderPermissions>>,
    pub(crate) task_start: Option<crate::session::TaskStart>,
    pub(crate) submission_cancelled: Option<Arc<std::sync::atomic::AtomicBool>>,
    pub checkpoint: Option<crate::session::checkpoints::ToolGate>,
    pub(crate) checks: Option<Arc<crate::session::checks::CheckToolScope>>,
    pub mode: PromptMode,
    pub check_shell: crate::session::CheckShell,
    pub plan_state: Option<PlanState>,
    pub plan_document: Option<PlanDocument>,
    /// Limit filesystem authoring controls to the active planning directory.
    pub(crate) plan_authoring: Option<crate::session::planning::PlanAuthoringScope>,
    /// Plan, Execute, or Goal workflow material the provider prompt delivers as the task section.
    pub(crate) task_instructions: Option<crate::session::provider::TaskInstructions>,
    pub workspace_root: Option<PathBuf>,
    /// Borrow the authenticated owner's source access without serializing a capability to the model.
    pub(crate) repository_access: Option<crate::workspace_lock::RepositoryScope>,
    /// Retain the provider's registered process container through native collection.
    pub(crate) repository_process: Option<Arc<dyn forge_process::process::ProcessOwner>>,
    pub repository: Option<Arc<repository::RepositoryToolScope>>,
    pub(crate) harness: Option<Arc<session::HarnessInspectionScope>>,
    pub(crate) report: Option<Arc<report::Scope>>,
    pub(crate) lsp: Option<Arc<lsp::LspScope>>,
    /// Present only in an aside session: names its origin and carries messages there.
    pub(crate) aside: Option<Arc<origin::AsideToolScope>>,
    pub execution: Option<crate::session::plan_execution::ExecutionControlSender>,
    /// Present only for a continued chat whose conversation has not yet received its source
    /// chat's record; the prompt builder renders it as `<handoff>`.
    pub(crate) handoff: Option<Arc<forge_provider_api::forge::Handoff>>,
}

impl ControlTurnContext {
    /// Build an inert context for provider calls without session state.
    pub fn inactive(mode: PromptMode) -> Self {
        Self {
            turn_updates: Default::default(),
            questions: None,
            question_events: None,
            tool_callbacks: None,
            question_exchange_id: None,
            question_invocation: None,
            question_discussion: false,
            tasks: None,
            task_permit: None,
            callback_state: None,
            task_generation: None,
            permission_policy: None,
            permission_required: false,
            session_permissions: None,
            tool_admission: None,
            file_permissions: None,
            task_start: None,
            submission_cancelled: None,
            checkpoint: None,
            checks: None,
            mode,
            check_shell: Default::default(),
            plan_state: None,
            plan_document: None,
            plan_authoring: None,
            task_instructions: None,
            workspace_root: None,
            repository: None,
            repository_access: None,
            repository_process: None,
            harness: None,
            report: None,
            lsp: None,
            aside: None,
            execution: None,
            handoff: None,
        }
    }

    /// Get the authoring scope for an execution turn that can submit amendments.
    pub(crate) fn amendment(&self) -> Option<&crate::session::planning::PlanAuthoringScope> {
        if self.mode != PromptMode::ExecutePlan || self.question_discussion {
            return None;
        }
        self.execution.as_ref()?;
        self.plan_authoring.as_ref()
    }

    /// List tools available to an authenticated invocation.
    pub(crate) fn tool_definitions(&self, root: bool) -> Vec<forge_tools::ControlToolDefinition> {
        if self.mode == PromptMode::Background {
            return Vec::new();
        }
        let eligibility = forge_tools::Eligibility {
            root,
            discussion: self.question_discussion,
            plan_authoring: self.plan_authoring.is_some(),
            repository: self.repository.is_some(),
            aside: self.aside.is_some(),
            session: self.harness.as_ref().map(|scope| scope.enabled()),
            checks: self.checks.as_ref().map(|scope| scope.editing_enabled()),
            lsp: self.lsp.as_ref().is_some_and(|scope| scope.available()),
            lsp_mutations: lsp::allowed_mode(self.mode),
        };
        forge_tools::Catalog.available(eligibility, |name| self.allows_task_tool(name))
    }

    /// Capture the task and permit selected for this invocation.
    pub(crate) fn callback_permit(&self) -> Option<crate::session::tasks::TaskCallbackPermit> {
        Some(crate::session::tasks::TaskCallbackPermit::capture(
            self.tasks.clone()?,
            self.task_permit.clone(),
            self.callback_state.clone(),
            self.task_generation,
        ))
    }

    /// Install one shared revision handle before permission and tool contexts are cloned.
    pub(crate) fn bind_callback_state(&mut self) {
        if self.callback_state.is_none() {
            self.callback_state = self
                .task_permit
                .clone()
                .map(|permit| Arc::new(crate::session::tasks::TaskCallbackState::new(permit)));
        }
    }

    pub(crate) fn current_task_permit(
        &self,
    ) -> crate::error::Result<Option<crate::session::tasks::TaskPermit>> {
        self.callback_state
            .as_ref()
            .map(|progress| progress.permit())
            .transpose()
            .map(|permit| permit.or_else(|| self.task_permit.clone()))
    }

    #[cfg(test)]
    pub(crate) fn bind_test_tasks(
        &mut self,
        tasks: Arc<crate::session::tasks::SessionTasks>,
    ) {
        let (generation, runtime) = tasks.callback_snapshot().expect("test task snapshot");
        self.task_generation = Some(generation);
        self.task_permit = runtime.active_task.as_ref().map(|task| task.permit());
        self.tasks = Some(tasks);
        self.bind_callback_state();
    }

    fn allows_task_tool(&self, name: &str) -> bool {
        let goal = self.mode == PromptMode::GoalContinuation
            && matches!(
                self.task_instructions,
                Some(crate::session::provider::TaskInstructions::Goal(_))
            );
        match name {
            forge_tools::plan::STATUS => self.plan_authoring.is_some(),
            forge_tools::plan::CAPTURE | forge_tools::plan::SUBMIT => {
                self.amendment().is_some()
                    || (matches!(self.mode, PromptMode::Plan | PromptMode::PlanDiscussion)
                        && self.plan_authoring.is_some())
            }
            forge_tools::plan::COMPLETE => self.execution.is_some(),
            "goal_status" | "goal_blocked" => goal || self.execution.is_some(),
            "goal_complete" => goal,
            _ => false,
        }
    }
}

impl std::fmt::Debug for ControlTurnContext {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("ControlTurnContext")
            .field("mode", &self.mode)
            .field("plan_state", &self.plan_state)
            .field("plan_document", &self.plan_document)
            .field("workspace_root", &self.workspace_root)
            .field("repository_available", &self.repository.is_some())
            .finish()
    }
}

/// Provider reply text with any accepted request for the session.
#[derive(Debug)]
pub struct ControlToolResult {
    update: Option<ToolUpdate>,
    pub message: String,
}

impl ControlToolResult {
    /// Move the accepted request into the turn report and return the provider reply text.
    pub(crate) fn into_message(self, output: &mut TurnReport) -> String {
        match self.update {
            Some(ToolUpdate::PlanSubmission(submission)) => {
                output.plan_submit = Some(submission);
            }
            Some(ToolUpdate::GoalTermination(control)) => output.goal_control = Some(control),
            Some(ToolUpdate::GoalStatus) => output.evidence.tool_called = true,
            None => {}
        }
        self.message
    }

    /// Encode a structured reply once for the provider's text-only tool output.
    pub(crate) fn structured(reply: impl serde::Serialize) -> ToolResult<Self> {
        Ok(Self::text(crate::codec::to_string(&reply)?))
    }

    /// Reply to a tool call that needs no additional session action.
    fn text(message: impl Into<String>) -> Self {
        Self {
            update: None,
            message: message.into(),
        }
    }

    /// Pass the validated plan submission to the session.
    fn plan_submission(
        message: String,
        submission: crate::session::provider::PlanSubmitRequest,
    ) -> Self {
        Self {
            update: Some(ToolUpdate::PlanSubmission(submission)),
            message,
        }
    }

    /// Pass the goal's terminal request to the session.
    fn goal_termination(message: &str, control: crate::session::goals::GoalControl) -> Self {
        Self {
            update: Some(ToolUpdate::GoalTermination(control)),
            message: message.into(),
        }
    }

    /// Record that the provider called the goal status tool.
    fn goal_status() -> Self {
        Self {
            update: Some(ToolUpdate::GoalStatus),
            message: "Goal control accepted".into(),
        }
    }
}

/// Validate and run control tools for one provider turn.
struct ControlToolRuntime {
    lsp_mutations: Arc<lsp::MutationWork>,
    context: ControlTurnContext,
    terminal: bool,
    finished_plan: Option<(forge_tools::ToolRequest, String)>,
}

impl ControlToolRuntime {
    /// Build a runtime from the session state snapshot captured at turn start.
    fn new(context: ControlTurnContext) -> Self {
        Self {
            lsp_mutations: Arc::default(),
            context,
            terminal: false,
            finished_plan: None,
        }
    }

    /// Validate a control invocation and await session state persistence for execution controls.
    async fn invoke(&mut self, mut invocation: ControlToolInvocation) -> ToolResult<ControlToolResult> {
        self.ensure_submission_active()?;
        if waits_for_answer(
            invocation.request.name(),
            invocation.request.deserializer(),
            self.context.mode,
        ) {
            error::ensure!(
                self.context.questions.is_some(),
                "waiting questions require a session"
            );
        }
        if self.context.question_discussion {
            error::ensure!(
                forge_tools::allows_discussion_tool(invocation.request.name()),
                "question discussion cannot change task state or workspace content"
            );
        }
        if let Some(questions) = self.context.questions.as_ref()
            && questions.snapshot().required_pending()
            && !self.context.question_discussion
        {
            error::ensure!(
                matches!(
                    invocation.request.name(),
                    forge_tools::questions::REPLY
                        | forge_tools::questions::REVISE
                        | forge_tools::questions::WITHDRAW
                ),
                "required questions must be resolved before continuing task work"
            );
        }
        let question_tool = forge_tools::questions::is_tool(invocation.request.name());
        if question_tool && self.context.questions.is_some() {
            if let Some(callback_permit) = self.context.callback_permit() {
                callback_permit.admit_mutation()?;
            }
            validate_arguments(&invocation)?;
            return questions::execute(&self.context, invocation).await;
        }
        validate_arguments(&invocation)?;
        invocation.admit_turn_control(
            self.context.tasks.as_deref(),
            self.context.task_permit.as_ref(),
            self.context.mode,
        )?;
        if let Some(checkpoint) = &self.context.checkpoint {
            checkpoint.wait().await?;
        }
        if let Some(callback_permit) = self.context.callback_permit() {
            callback_permit.validate_scope()?;
        }
        self.ensure_submission_active()?;
        invocation.admit_turn_control(
            self.context.tasks.as_deref(),
            self.context.task_permit.as_ref(),
            self.context.mode,
        )?;
        // A retry can carry new adapter and task identities for the same callback payload.
        if let Some((completed, message)) = &self.finished_plan
            && completed == &invocation.request
        {
            return Ok(ControlToolResult::text(message.clone()));
        }
        let read_only = forge_tools::is_read_only(invocation.request.name());
        error::ensure!(
            !self.terminal || read_only,
            "this provider turn already requested a terminal transition; only inspection remains available"
        );
        if !read_only && let Some(callback_permit) = self.context.callback_permit() {
            callback_permit.admit_mutation()?;
        }
        match invocation.request.name() {
            name if repository::is_tool(name) => repository::execute(self, invocation).await,
            name if forge_tools::plan::is_tool(name) => {
                let cache = self
                    .context
                    .plan_authoring
                    .as_ref()
                    .map(|scope| scope.analysis());
                let work = plan::execute(self, invocation);
                match cache {
                    Some(cache) => cache.scope(work).await,
                    None => work.await,
                }
            }
            _ if question_tool => questions::execute(&self.context, invocation).await,
            name if goals::is_tool(name) => goals::execute(self, invocation),
            name if checks::is_tool(name) => checks::execute(self, invocation).await,
            name if lsp::is_tool(name) => lsp::execute(self, invocation).await,
            name if session::is_tool(name) => session::execute(self, invocation).await,
            name if origin::is_tool(name) => origin::execute(self, invocation).await,
            config::NAME => config::execute(self, invocation).await,
            forge_tools::report::CREATE => report::execute(self, invocation).await,
            name => error::bail!("unknown Harness control tool: {name}"),
        }
    }

    fn ensure_submission_active(&self) -> ToolResult<()> {
        if self
            .context
            .submission_cancelled
            .as_ref()
            .is_some_and(|cancelled| cancelled.load(std::sync::atomic::Ordering::Acquire))
        {
            return Err(crate::session::TurnCancelledError.into());
        }
        Ok(())
    }
}
