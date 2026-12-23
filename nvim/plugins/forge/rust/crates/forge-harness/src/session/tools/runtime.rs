use super::{ControlToolInvocation, apply_invocation};
use crate::session::planning::{PlanDocument, PlanState};
use crate::session::provider::{PromptMode, ProviderCompletion};
use crate::session::tools::ToolResult as Result;
use std::path::PathBuf;
use std::sync::Arc;

/// Carries the session state-owned control state visible to one provider turn.
#[derive(Clone)]
pub struct ControlTurnContext {
    pub(crate) provider_completion: Arc<crate::session::provider::CompletionSlot>,
    /// Session-owned questions visible through this invocation's control tools.
    pub(crate) questions: Option<Arc<crate::session::questions::QuestionController>>,
    /// Submit scoped question mutations without retaining the session owner through callbacks.
    pub(crate) question_events: Option<crate::session::QuestionEvents>,
    /// Commit live callback effects before acknowledging the native tool call.
    pub(crate) live_host_effects: Option<crate::session::provider::LiveHostEffectSender>,
    /// Retain registered native-child physical facts on its binding-owned observation channel.
    pub(crate) question_exchange_id: Option<String>,
    /// Authenticated provider invocation bound by the host control endpoint.
    pub(crate) question_invocation: Option<crate::session::provider::InvocationScope>,
    pub(crate) question_discussion: bool,
    pub(crate) task_controller: Option<Arc<crate::session::tasks::SessionTaskController>>,
    pub(crate) task_permit: Option<crate::session::tasks::TaskPermit>,
    pub(crate) task_authority_progress: Option<Arc<crate::session::tasks::TaskAuthorityProgress>>,
    pub(crate) task_generation: Option<u64>,
    /// Saved rules read when this turn's context was built, used only by host-tool scopes that
    /// filter the data they return, such as repository tools.
    pub(crate) permission_policy:
        Option<Arc<crate::session::approvals::matcher::CompiledPermissionDocument>>,
    pub(crate) permission_required: bool,
    /// Approval authority captured from the invoking session.
    pub(crate) session_permissions:
        Option<Arc<crate::session::provider::approval::PermissionCoordinator>>,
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
    pub repository: Option<Arc<super::repository::RepositoryToolScope>>,
    pub(crate) harness: Option<Arc<super::session::HarnessInspectionScope>>,
    pub(crate) report: Option<Arc<super::report::Scope>>,
    pub(crate) lsp: Option<Arc<super::lsp::LspScope>>,
    /// Present only in an aside session: names its origin and carries messages there.
    pub(crate) aside: Option<Arc<super::origin::AsideToolScope>>,
    pub execution: Option<crate::session::planning::execution::ExecutionControlSender>,
    /// Present only for a continued chat whose conversation has not yet received its source
    /// chat's record; the prompt builder renders it as `<handoff>`.
    pub(crate) handoff: Option<Arc<forge_provider_api::forge::Handoff>>,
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

pub(crate) struct ProviderExecutionPreview {
    pub revision: u64,
    pub outcome: std::result::Result<ProviderCompletion, crate::session::provider::ProviderError>,
    pub batches: Vec<crate::session::provider::HostEffectBatch>,
}

impl ControlTurnContext {
    /// Get the authoring scope for an execution turn that can submit amendments.
    pub(crate) fn amendment(&self) -> Option<&crate::session::planning::PlanAuthoringScope> {
        if self.mode != PromptMode::ExecutePlan || self.question_discussion {
            return None;
        }
        self.execution.as_ref()?;
        self.plan_authoring.as_ref()
    }

    fn allows_task_tool(&self, name: &str) -> bool {
        let goal = self.mode == PromptMode::GoalContinuation
            && matches!(
                self.task_instructions,
                Some(crate::session::provider::TaskInstructions::Goal(_))
            );
        match name {
            "plan_status" => self.plan_authoring.is_some(),
            "plan_capture_file" | "plan_submit" => {
                self.amendment().is_some()
                    || (matches!(self.mode, PromptMode::Plan | PromptMode::PlanDiscussion)
                        && self.plan_authoring.is_some())
            }
            "plan_complete" => self.execution.is_some(),
            "goal_status" | "goal_blocked" => goal || self.execution.is_some(),
            "goal_complete" => goal,
            _ => false,
        }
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
            lsp_mutations: super::lsp::allowed_mode(self.mode),
        };
        forge_tools::Catalog.available(eligibility, |name| self.allows_task_tool(name))
    }

    /// Capture the task controller and permit observed by this invocation.
    pub(crate) fn task_authority(&self) -> Option<crate::session::tasks::TaskAuthority> {
        Some(crate::session::tasks::TaskAuthority::capture(
            self.task_controller.clone()?,
            self.task_permit.clone(),
            self.task_authority_progress.clone(),
            self.task_generation,
        ))
    }

    /// Install one shared revision handle before permission and tool contexts are cloned.
    pub(crate) fn bind_task_authority_progress(&mut self) {
        if self.task_authority_progress.is_none() {
            self.task_authority_progress = self
                .task_permit
                .clone()
                .map(|permit| Arc::new(crate::session::tasks::TaskAuthorityProgress::new(permit)));
        }
    }

    pub(crate) fn current_task_permit(
        &self,
    ) -> crate::error::Result<Option<crate::session::tasks::TaskPermit>> {
        self.task_authority_progress
            .as_ref()
            .map(|progress| progress.permit())
            .transpose()
            .map(|permit| permit.or_else(|| self.task_permit.clone()))
    }

    #[cfg(test)]
    pub(crate) fn bind_test_task_controller(
        &mut self,
        controller: Arc<crate::session::tasks::SessionTaskController>,
    ) {
        let (generation, task) = controller.callback_snapshot().expect("test task snapshot");
        self.task_generation = Some(generation);
        self.task_permit = task.map(|task| task.permit());
        self.task_controller = Some(controller);
        self.bind_task_authority_progress();
    }
    /// Start a new provider observation while retaining this invocation's host authority.
    pub fn begin_provider_execution(
        &mut self,
    ) -> std::result::Result<(), crate::session::provider::ProviderError> {
        self.provider_completion.begin_attempt()
    }

    /// Preview the retained host effects without changing the native turn outcome.
    pub(crate) fn preview_provider_execution(
        &self,
        result: &forge_provider_api::TurnResult,
        native: &forge_provider_api::completion::ProviderCompletion,
        address: &forge_provider_api::TurnAddress,
    ) -> std::result::Result<ProviderExecutionPreview, crate::session::provider::ProviderError>
    {
        let preview = self.provider_completion.preview()?;
        let outcome = Self::merge_provider_execution(result, native, address, preview.completion);
        Ok(ProviderExecutionPreview {
            revision: preview.revision,
            outcome,
            batches: preview.batches,
        })
    }

    /// Consume effects only when the reviewed host revision remains current.
    pub(crate) fn commit_provider_execution(
        &self,
        revision: u64,
    ) -> std::result::Result<bool, crate::session::provider::ProviderError> {
        self.provider_completion.take_revision(revision)
    }

    /// Preserve native failure and explicit retry permission independently of host effects.
    fn merge_provider_execution(
        result: &forge_provider_api::TurnResult,
        native: &forge_provider_api::completion::ProviderCompletion,
        address: &forge_provider_api::TurnAddress,
        effects: Option<ProviderCompletion>,
    ) -> std::result::Result<ProviderCompletion, crate::session::provider::ProviderError> {
        use crate::session::provider::ProviderError;
        use forge_provider_api::turn::{RetryDecision, TurnOutcome};
        match result.outcome() {
            TurnOutcome::Completed { .. } | TurnOutcome::Unknown => {
                let mut output = effects.unwrap_or_default();
                output.merge_native(native.clone());
                output.native.provider_checkpoint_id =
                    result.checkpoint_id().map(|id| id.as_str().to_owned());
                Ok(output)
            }
            TurnOutcome::Interrupted => Err(ProviderError::Interrupted),
            TurnOutcome::Failed {
                retry: RetryDecision::NotAllowed,
                ..
            } => Err(result.failure_error().expect("failed turn has an error")),
            TurnOutcome::Failed {
                error,
                retry: RetryDecision::Allowed { .. },
            } => {
                let mut retained = effects.unwrap_or_default();
                retained.merge_native(native.clone());
                if !crate::session::provider::retry::replay_safe(&retained) {
                    return Err(result.failure_error().expect("failed turn has an error"));
                }
                let category =
                    if error.kind() == forge_provider_api::ProviderFailureKind::RateLimited {
                        forge_provider_api::retry::RetryCategory::RateLimited
                    } else if error.kind() == forge_provider_api::ProviderFailureKind::Transport {
                        forge_provider_api::retry::RetryCategory::TemporaryTransport
                    } else {
                        forge_provider_api::retry::RetryCategory::TemporaryCapacity
                    };
                Err(ProviderError::Retryable(Box::new(
                    forge_provider_api::retry::RetryableFailure::new(
                        address.clone(),
                        result,
                        category,
                    )?,
                )))
            }
        }
    }
    /// Build an inert context for provider calls without session state.
    pub fn inactive(mode: PromptMode) -> Self {
        Self {
            provider_completion: Default::default(),
            questions: None,
            question_events: None,
            live_host_effects: None,
            question_exchange_id: None,
            question_invocation: None,
            question_discussion: false,
            task_controller: None,
            task_permit: None,
            task_authority_progress: None,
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
}

/// Owns provider-visible control validation for one bounded provider turn.
pub struct ControlToolRuntime {
    pub(super) lsp_mutations: Arc<super::lsp::MutationWork>,
    pub(super) context: ControlTurnContext,
    pub(super) plan_document: Option<PlanDocument>,
    pub(super) terminal: bool,
    pub(super) completion: Option<(ControlToolInvocation, String)>,
}

/// Only successful tool operations can publish a turn effect. Keep host-captured
/// authority separate from the model's original invocation.
#[derive(Debug)]
pub(super) enum ControlEffect {
    PlanSubmission(crate::session::provider::PlanSubmitRequest),
    Goal(crate::session::goals::GoalControl),
    Progress,
}

#[derive(Debug)]
pub struct ControlToolResult {
    pub(super) effect: Option<ControlEffect>,
    pub message: String,
}

impl ControlToolResult {
    /// Apply the admitted effect without reinterpreting provider arguments.
    pub(crate) fn apply(&self, output: &mut ProviderCompletion) {
        match &self.effect {
            Some(ControlEffect::PlanSubmission(submission)) => {
                output.plan_submit = Some(submission.clone());
                output.structured_plan = true;
            }
            Some(ControlEffect::Goal(control)) => output.goal_control = Some(control.clone()),
            Some(ControlEffect::Progress) => output.evidence.tool_called = true,
            None => {}
        }
    }

    /// Encode a structured reply once for the provider's text-only tool output.
    pub(crate) fn structured(reply: impl serde::Serialize) -> super::ToolResult<Self> {
        Ok(Self {
            effect: None,
            message: crate::codec::to_string(&reply)?,
        })
    }
}

impl ControlToolRuntime {
    /// Build a runtime from the session state snapshot captured at turn start.
    pub fn new(context: ControlTurnContext) -> Self {
        Self {
            lsp_mutations: Arc::default(),
            plan_document: context.plan_document.clone(),
            context,
            terminal: false,
            completion: None,
        }
    }

    /// Validate a control invocation and await session state persistence for execution controls.
    pub async fn invoke(
        &mut self,
        mut invocation: ControlToolInvocation,
    ) -> Result<ControlToolResult> {
        self.ensure_submission_active()?;
        if self.context.plan_authoring.is_some() {
            crate::session::tools::error::ensure!(
                !matches!(invocation.request.name(), "plan_read" | "plan_edit"),
                "{}",
                forge_tools::toolsets::unavailable_reason(invocation.request.name())
            );
        }
        self.context.task_permit = self.context.current_task_permit()?;
        if let Some(authority) = self.context.task_authority() {
            authority.validate_scope()?;
        }
        if super::waits_for_answer(
            invocation.request.name(),
            invocation.request.deserializer(),
            self.context.mode,
        ) {
            crate::session::tools::error::ensure!(
                self.context.questions.is_some(),
                "waiting questions require the session question controller"
            );
        }
        if self.context.question_discussion {
            crate::session::tools::error::ensure!(
                forge_tools::allows_discussion_tool(invocation.request.name()),
                "question discussion cannot change task state or workspace content"
            );
        }
        if let Some(controller) = self.context.questions.as_ref()
            && controller.snapshot()?.required_pending()
            && !self.context.question_discussion
        {
            crate::session::tools::error::ensure!(
                matches!(
                    invocation.request.name(),
                    "question_reply" | "question_revise" | "question_withdraw"
                ),
                "required questions must be resolved before continuing task work"
            );
        }
        if super::questions::is_tool(invocation.request.name()) && self.context.questions.is_some()
        {
            if let Some(authority) = self.context.task_authority() {
                authority.admit_mutation()?;
            }
            super::validate_arguments(&invocation)?;
            return super::questions::execute(self, invocation, ProviderCompletion::default())
                .await;
        }
        let mut output = ProviderCompletion::default();
        apply_invocation(&invocation, &mut output)?;
        invocation.admit_turn_control(
            self.context.task_controller.as_deref(),
            self.context.task_permit.as_ref(),
            self.context.mode,
        )?;
        if let Some(checkpoint) = &self.context.checkpoint {
            checkpoint.wait().await?;
        }
        if let Some(authority) = self.context.task_authority() {
            authority.validate_scope()?;
        }
        self.ensure_submission_active()?;
        invocation.admit_turn_control(
            self.context.task_controller.as_deref(),
            self.context.task_permit.as_ref(),
            self.context.mode,
        )?;
        // A retry can carry new adapter and task identities for the same callback payload.
        if let Some((completed, message)) = &self.completion
            && completed.request == invocation.request
        {
            return Ok(ControlToolResult {
                effect: None,
                message: message.clone(),
            });
        }
        crate::session::tools::error::ensure!(
            !self.terminal || forge_tools::is_read_only(invocation.request.name()),
            "this provider turn already requested a terminal transition; only inspection remains available"
        );
        if !forge_tools::is_read_only(invocation.request.name())
            && let Some(authority) = self.context.task_authority()
        {
            authority.admit_mutation()?;
        }
        match invocation.request.name() {
            name if super::repository::is_tool(name) => {
                super::repository::execute(self, invocation).await
            }
            name if super::plan::is_tool(name) => {
                let cache = self
                    .context
                    .plan_authoring
                    .as_ref()
                    .map(|scope| scope.analysis());
                let work = super::plan::execute(self, invocation, output);
                match cache {
                    Some(cache) => cache.scope(work).await,
                    None => work.await,
                }
            }
            name if super::questions::is_tool(name) => {
                super::questions::execute(self, invocation, output).await
            }
            name if super::goals::is_tool(name) => {
                super::goals::execute(self, invocation, output).await
            }
            name if super::checks::is_tool(name) => super::checks::execute(self, invocation).await,
            name if super::lsp::is_tool(name) => super::lsp::execute(self, invocation).await,
            name if super::session::is_tool(name) => {
                super::session::execute(self, invocation).await
            }
            name if super::origin::is_tool(name) => {
                super::origin::execute(self, invocation, output).await
            }
            super::config::NAME => super::config::execute(self, invocation, output).await,
            forge_tools::report::CREATE => super::report::execute(self, invocation).await,
            name => crate::session::tools::error::bail!("unknown Harness control tool: {name}"),
        }
    }

    pub(super) fn ensure_submission_active(&self) -> Result<()> {
        if self
            .context
            .submission_cancelled
            .as_ref()
            .is_some_and(|cancelled| cancelled.load(std::sync::atomic::Ordering::Acquire))
        {
            return Err(crate::session::state::TurnCancelled.into());
        }
        Ok(())
    }

    /// Return the staged canonical document after accepted plan edits.
    pub fn plan_document(&self) -> Option<&PlanDocument> {
        self.plan_document.as_ref()
    }

    pub(super) fn require_editable_plan(&self) -> Result<()> {
        self.require_plan_mutation()?;
        crate::session::tools::error::ensure!(
            matches!(
                self.context.plan_state,
                Some(
                    PlanState::Accepted
                        | PlanState::Generating
                        | PlanState::Revising
                        | PlanState::AwaitingReview
                )
            ),
            "plan submission requires a draft or reviewable plan"
        );
        Ok(())
    }

    /// Admit an editable Plan draft or a running Implement task.
    pub(super) fn require_plan_mutation(&self) -> Result<()> {
        if self.context.mode == PromptMode::ExecutePlan {
            return self.require_running_execution();
        }
        self.require_readable_plan()
    }

    /// Admit execution controls only while the dispatched execution runs.
    ///
    /// An implementation discussion carries the Implement task even while it is paused,
    /// blocked, or waiting for its first turn; reads stay available, and this refusal names
    /// the state and the user's way out instead of a mode the model cannot see.
    pub(super) fn require_running_execution(&self) -> Result<()> {
        crate::session::tools::error::ensure!(
            self.context.mode == PromptMode::ExecutePlan,
            "plan controls require an active Implement task"
        );
        crate::session::tools::error::ensure!(
            self.context.execution.is_some(),
            "the Implement task is not running. Use /task resume to continue a paused or blocked task"
        );
        let awaiting_review = match &self.context.task_controller {
            Some(controller) => controller.current()?.is_some_and(|task| {
                matches!(
                    &task.workflow,
                    crate::session::tasks::WorkflowSnapshot::Implement { execution }
                        if execution.record.pending_revision_reason.is_some()
                )
            }),
            None => false,
        };
        crate::session::tools::error::ensure!(
            !awaiting_review,
            "review_pending: the submitted amendment awaits a decision"
        );
        Ok(())
    }

    pub(super) fn require_readable_plan(&self) -> Result<()> {
        if self.context.mode == PromptMode::ExecutePlan {
            crate::session::tools::error::ensure!(
                self.plan_document.is_some(),
                "the Implement task has no plan document to read"
            );
            return Ok(());
        }
        crate::session::tools::error::ensure!(
            matches!(
                self.context.mode,
                PromptMode::Plan | PromptMode::PlanDiscussion
            ),
            "plan controls require a Plan or Implement task; no plan is active in this turn"
        );
        crate::session::tools::error::ensure!(
            matches!(
                self.context.plan_state,
                Some(PlanState::Generating | PlanState::Revising | PlanState::AwaitingReview)
            ),
            "plan controls require an active draft or submitted plan"
        );
        Ok(())
    }

    pub(super) fn plan_version_message(&self, prefix: &str) -> String {
        format!(
            "{prefix}. Active canonical version is {}.",
            self.plan_document
                .as_ref()
                .map(|document| document.version)
                .unwrap_or_default()
        )
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::session::provider::ScopeOwner;

    #[test]
    fn provider_error_message_retry_requires_explicit_permission_and_safe_completed_effects() {
        use forge_provider_api::turn::{RetryDecision, TurnOutcome};
        let scope = crate::session::provider::InvocationScope::new(
            crate::session::provider::ThreadOwner::root("retry"),
            "exchange",
        );
        let address = forge_provider_api::TurnAddress {
            thread_id: scope.owner().thread_id(),
            turn_id: scope.turn_id().unwrap(),
            scope,
        };
        let failure = forge_provider_api::ProviderFailure::new(
            forge_provider_api::ProviderOperation::TurnStart,
            forge_provider_api::ProviderFailureKind::RateLimited,
        );
        for (retry, native_tool, host_edit, allowed) in [
            (RetryDecision::NotAllowed, false, false, false),
            (
                RetryDecision::Allowed { retry_after: None },
                false,
                false,
                true,
            ),
            (
                RetryDecision::Allowed { retry_after: None },
                true,
                false,
                false,
            ),
            (
                RetryDecision::Allowed { retry_after: None },
                false,
                true,
                false,
            ),
        ] {
            let result = forge_provider_api::TurnResult::new(
                TurnOutcome::Failed {
                    error: failure,
                    retry,
                },
                1,
                None,
                vec![],
                vec![],
                None,
            )
            .unwrap()
            .with_failure_message(Some("capacity detail".into()));
            let mut native = forge_provider_api::completion::ProviderCompletion::default();
            native.evidence.tool_called = native_tool;
            let mut effects = ProviderCompletion::default();
            effects.evidence.workspace_changed = host_edit;
            let outcome = ControlTurnContext::merge_provider_execution(
                &result,
                &native,
                &address,
                Some(effects),
            );
            assert_eq!(
                outcome.as_ref().unwrap_err().message(),
                Some("capacity detail")
            );
            assert_eq!(
                matches!(
                    outcome,
                    Err(crate::session::provider::ProviderError::Retryable(_))
                ),
                allowed
            );
        }
    }
}
