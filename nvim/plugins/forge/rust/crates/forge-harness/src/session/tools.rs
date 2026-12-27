mod error;
mod executor;
mod failure;
mod invocation;
pub(crate) use invocation::TaskReplacedError;
pub(crate) mod mcp;
pub(crate) mod mcp_endpoint;
pub(crate) mod mcp_server;

mod checks;
mod config;
mod goals;
pub mod lsp;
pub(crate) mod origin;
mod plan;
mod questions;
pub(crate) mod report;
pub(crate) mod repository;
pub mod session;

pub(crate) use error::ToolError;
pub(crate) use error::ToolResult;
pub(crate) use executor::ToolExecutor;
pub(crate) use failure::tool_failure_text;
pub use forge_tools::ToolDefinition;
pub(crate) use invocation::ChildToolTarget;
pub(crate) use invocation::ToolInvocation;
pub(crate) use invocation::validate_arguments;
pub(crate) use origin::AsideToolScope;

use crate::plan::{PlanDocument, PlanState};
use crate::session::provider::{PromptMode, TurnReport};
use error::ToolErrorContext;
use forge_provider_api::permissions::{
    PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget,
};
use std::path::PathBuf;
use std::sync::Arc;

/// Accepted plan and goal tool requests that the session must handle.
#[derive(Debug)]
enum ToolUpdate {
    PlanSubmission(crate::session::provider::PlanSubmitRequest),
    GoalTermination(crate::task::GoalRequest),
    GoalStatus,
}

/// Session state and tool authority captured for one provider turn.
#[derive(Clone)]
pub(crate) struct ToolContext {
    pub(crate) turn_updates: Arc<crate::session::provider::TurnUpdates>,
    /// Session-owned questions visible through this invocation's Forge tools.
    pub questions: Option<Arc<crate::session::questions::SessionQuestions>>,
    /// Submit scoped question mutations without retaining the session owner through callbacks.
    pub(crate) question_events: Option<crate::session::QuestionEvents>,
    /// Record a tool's changes before acknowledging its native callback.
    pub(crate) tool_callbacks:
        Option<tokio::sync::mpsc::Sender<crate::session::provider::CallbackRequest>>,
    /// Exchange that receives question tool changes.
    pub(crate) question_exchange_id: Option<forge_provider_api::ExchangeId>,
    /// Authenticated provider invocation bound by the MCP endpoint.
    pub(crate) invocation: Option<crate::session::provider::InvocationScope>,
    pub(crate) question_discussion: bool,
    pub(crate) tasks: Option<Arc<crate::session::tasks::SessionTasks>>,
    pub(crate) task_permit: Option<crate::task::TaskPermit>,
    pub(crate) callback_state: Option<Arc<crate::session::tasks::TaskCallbackState>>,
    pub(crate) task_generation: Option<u64>,
    /// Saved rules read when this turn's context was built, used only by host-tool scopes that
    /// filter the data they return, such as repository tools.
    pub(crate) permission_policy:
        Option<Arc<crate::session::approvals::matcher::CompiledPermissionDocument>>,
    /// Approval authority captured from the invoking session.
    pub(crate) session_permissions: Option<Arc<crate::session::provider::approval::Approvals>>,
    /// Observe root permission calls until the native item settles.
    pub(crate) tool_admission: Option<Arc<crate::session::provider::tool_admission::ToolAdmission>>,
    /// Authorize files read or written by Harness tools through the original invocation.
    pub(crate) file_permissions:
        Option<Arc<dyn forge_provider_api::permissions::ProviderPermissions>>,
    pub(crate) submission_cancelled: Option<Arc<std::sync::atomic::AtomicBool>>,
    pub(crate) checkpoint: Option<crate::session::checkpoints::ToolGate>,
    pub(crate) checks: Option<Arc<crate::session::checks::CheckToolScope>>,
    pub(crate) mode: PromptMode,
    pub(crate) plan_state: Option<PlanState>,
    pub(crate) plan_document: Option<PlanDocument>,
    /// Limit filesystem authoring to the active planning directory.
    pub(crate) plan_authoring: Option<crate::plan::PlanAuthoringScope>,
    /// Share the prompt's task, including any accepted design, across tool callbacks.
    pub(crate) prompt_task: Option<Arc<forge_provider_api::forge::Task>>,
    pub(crate) workspace_root: Option<PathBuf>,
    pub(crate) repository: Option<Arc<repository::RepositoryToolScope>>,
    pub(crate) harness: Option<Arc<session::HarnessInspectionScope>>,
    pub(crate) report: Option<Arc<report::Scope>>,
    pub(crate) lsp: Option<Arc<lsp::LspScope>>,
    /// Present only in an aside session: names its origin and carries messages there.
    pub(crate) aside: Option<Arc<origin::AsideToolScope>>,
    pub(crate) plan_tools: Option<crate::session::plan_execution::PlanToolSender>,
}

impl ToolContext {
    /// Build an inert context for provider calls without session state.
    pub(crate) fn inactive(mode: PromptMode) -> Self {
        Self {
            turn_updates: Default::default(),
            questions: None,
            question_events: None,
            tool_callbacks: None,
            question_exchange_id: None,
            invocation: None,
            question_discussion: false,
            tasks: None,
            task_permit: None,
            callback_state: None,
            task_generation: None,
            permission_policy: None,
            session_permissions: None,
            tool_admission: None,
            file_permissions: None,
            submission_cancelled: None,
            checkpoint: None,
            checks: None,
            mode,
            plan_state: None,
            plan_document: None,
            plan_authoring: None,
            prompt_task: None,
            workspace_root: None,
            repository: None,
            harness: None,
            report: None,
            lsp: None,
            aside: None,
            plan_tools: None,
        }
    }

    /// Get the authoring scope for an execution turn that can submit amendments.
    pub(crate) fn amendment(&self) -> Option<&crate::plan::PlanAuthoringScope> {
        if self.mode != PromptMode::ExecutePlan || self.question_discussion {
            return None;
        }
        self.plan_tools.as_ref()?;
        self.plan_authoring.as_ref()
    }

    /// List tools available to an authenticated invocation.
    pub(crate) fn tool_definitions(&self, root: bool) -> Vec<forge_tools::ToolDefinition> {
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

    /// Ask for access to the files a Harness tool reads or writes, exactly as for a provider edit.
    pub(crate) async fn authorize_files(
        &self,
        child: Option<&invocation::ChildToolTarget>,
        target_list: Vec<PermissionTarget>,
        reason: &str,
    ) -> ToolResult<()> {
        let permissions = self
            .file_permissions
            .as_ref()
            .context("file permission authority is unavailable")?;
        let scope = self
            .invocation
            .as_ref()
            .context("file access has no original invocation")?;
        let request = PermissionRequest {
            id: uuid::Uuid::new_v4().to_string(),
            provider: forge_provider_api::ProviderId::new("harness")
                .expect("static provider identity is valid"),
            subject: PermissionSubject::Unattached,
            reason: Some(reason.into()),
            target_list,
        };
        let response = match child {
            Some(child) => {
                permissions
                    .authorize_child_tool(scope, &child.address, request)
                    .await
            }
            None => permissions.authorize(scope, request).await,
        };
        match response {
            PermissionResponse::Allow => Ok(()),
            PermissionResponse::Deny { reason } => Err(ToolError::Rejected(
                reason.unwrap_or_else(|| "File access was denied".into()),
            )),
            PermissionResponse::Cancelled => Err(crate::session::TurnCancelledError.into()),
        }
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

    #[cfg(test)]
    pub(crate) fn bind_test_tasks(&mut self, tasks: Arc<crate::session::tasks::SessionTasks>) {
        let (generation, runtime) = tasks.callback_snapshot().expect("test task snapshot");
        self.task_generation = Some(generation);
        self.task_permit = runtime.active_task.as_ref().map(|task| task.permit());
        self.tasks = Some(tasks);
        self.bind_callback_state();
    }

    fn allows_task_tool(&self, name: &str) -> bool {
        let goal = self.mode == PromptMode::Goal
            && matches!(
                self.prompt_task.as_deref(),
                Some(forge_provider_api::forge::Task::Goal(_))
            );
        match name {
            forge_tools::plan::STATUS => self.plan_authoring.is_some(),
            forge_tools::plan::CAPTURE | forge_tools::plan::SUBMIT => {
                self.amendment().is_some()
                    || (matches!(self.mode, PromptMode::Plan | PromptMode::PlanDiscussion)
                        && self.plan_authoring.is_some())
            }
            forge_tools::plan::COMPLETE => self.plan_tools.is_some(),
            "goal_status" | "goal_blocked" => goal || self.plan_tools.is_some(),
            "goal_complete" => goal,
            _ => false,
        }
    }
}

impl std::fmt::Debug for ToolContext {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("ToolContext")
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
pub(crate) struct ToolOutput {
    update: Option<ToolUpdate>,
    pub(crate) message: String,
}

impl ToolOutput {
    /// Move the accepted request into the turn report and return the provider reply text.
    pub(crate) fn into_message(self, output: &mut TurnReport) -> String {
        match self.update {
            Some(ToolUpdate::PlanSubmission(submission)) => {
                output.plan_submit = Some(submission);
            }
            Some(ToolUpdate::GoalTermination(goal_request)) => {
                output.goal_request = Some(goal_request)
            }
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
    fn goal_termination(message: &str, goal_request: crate::task::GoalRequest) -> Self {
        Self {
            update: Some(ToolUpdate::GoalTermination(goal_request)),
            message: message.into(),
        }
    }

    /// Record that the provider called the goal status tool.
    fn goal_status() -> Self {
        Self {
            update: Some(ToolUpdate::GoalStatus),
            message: "Goal update accepted".into(),
        }
    }
}

/// Validate and run Forge tools for one provider turn.
struct ToolRuntime {
    lsp_mutations: Arc<lsp::MutationWork>,
    context: ToolContext,
    terminal: bool,
    finished_plan: Option<(forge_tools::ToolRequest, String)>,
}

impl ToolRuntime {
    /// Build a runtime from the session state snapshot captured at turn start.
    fn new(context: ToolContext) -> Self {
        Self {
            lsp_mutations: Arc::default(),
            context,
            terminal: false,
            finished_plan: None,
        }
    }

    /// Validate a tool call and await any required session updates.
    async fn invoke(&mut self, mut invocation: ToolInvocation) -> ToolResult<ToolOutput> {
        self.validate_tool_available(invocation.request.name())?;
        let question_tool = forge_tools::questions::is_tool(invocation.request.name());
        if question_tool && self.context.questions.is_some() {
            if let Some(callback_permit) = self.context.callback_permit() {
                callback_permit.admit_mutation()?;
            }
            validate_arguments(&invocation)?;
            return questions::change(&self.context, &invocation).await;
        }
        validate_arguments(&invocation)?;
        // A late call from the previous turn can reach a provider's shared tool endpoint before
        // this turn's checkpoint exists. Its file changes would then be missing from Edits.
        if let Some(checkpoint) = &self.context.checkpoint {
            checkpoint.wait().await?;
        }
        if let Some(callback_permit) = self.context.callback_permit() {
            callback_permit.validate_scope()?;
        }
        self.ensure_submission_active()?;
        invocation.validate_task_access(
            self.context.tasks.as_deref(),
            self.context.task_permit.as_ref(),
            self.context.mode,
        )?;
        // A retry can carry new adapter and task identities for the same callback payload.
        if let Some((completed, message)) = &self.finished_plan
            && completed == &invocation.request
        {
            return Ok(ToolOutput::text(message.clone()));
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
            _ if question_tool => questions::change(&self.context, &invocation).await,
            name if goals::is_tool(name) => goals::execute(self, invocation),
            name if checks::is_tool(name) => checks::execute(self, invocation).await,
            name if lsp::is_tool(name) => lsp::execute(self, invocation).await,
            name if session::is_tool(name) => session::execute(self, invocation).await,
            name if origin::is_tool(name) => origin::execute(self, invocation).await,
            config::NAME => config::execute(self, invocation).await,
            forge_tools::report::CREATE => report::execute(self, invocation).await,
            name => error::bail!("unknown Forge tool: {name}"),
        }
    }

    fn validate_tool_available(&self, name: &str) -> ToolResult<()> {
        self.ensure_submission_active()?;
        if self.context.question_discussion {
            error::ensure!(
                forge_tools::allows_discussion_tool(name),
                "question discussion cannot change task state or workspace content"
            );
        }
        if let Some(questions) = self.context.questions.as_ref()
            && questions.snapshot().required_pending()
            && !self.context.question_discussion
        {
            error::ensure!(
                matches!(
                    name,
                    forge_tools::questions::REPLY
                        | forge_tools::questions::REVISE
                        | forge_tools::questions::WITHDRAW
                ),
                "required questions must be resolved before continuing task work"
            );
        }
        Ok(())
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
