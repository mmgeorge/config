use crate::session::provider::ProviderCompletion;
use crate::session::tools::error::{ToolContext, ToolResult as Result};
use forge_provider_api::control::ToolCall;
use forge_tools::ToolRequest;
use serde::{Deserialize, Serialize};

/// Represents one provider callback into a Harness control tool.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ControlToolInvocation {
    /// Authenticated child identity for file permissions and edit publication.
    #[serde(skip)]
    pub(crate) child: Option<ChildPublication>,
    /// Authenticated adapter identity; untrusted argument decoding cannot populate it.
    #[serde(skip)]
    pub(crate) call_id: Option<forge_provider_api::control::ToolCallId>,
    #[serde(skip)]
    pub(crate) item_id: Option<forge_provider_api::ItemId>,
    #[serde(flatten)]
    pub request: ToolRequest,
    #[serde(skip)]
    pub(crate) task_permit: Option<crate::session::tasks::TaskPermit>,
}

#[derive(Clone)]
pub(crate) struct ChildPublication {
    pub address: forge_provider_api::TurnAddress,
    pub binding: forge_provider_api::BindingId,
    pub sink: crate::session::provider::HarnessEventSink,
}

impl std::fmt::Debug for ChildPublication {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("ChildPublication")
            .field("binding", &self.binding)
            .finish()
    }
}

impl From<ToolCall> for ControlToolInvocation {
    fn from(call: ToolCall) -> Self {
        Self {
            child: None,
            call_id: Some(call.id.clone()),
            item_id: call.item_id.clone(),
            request: call.into(),
            task_permit: None,
        }
    }
}

/// Both deadline selection and admission must recognize the same blocking invocation.
/// Planning always waits so a continuation cannot run before the user answers.
pub(crate) fn waits_for_answer<'de>(
    name: &str,
    arguments: impl serde::Deserializer<'de>,
    mode: crate::session::provider::PromptMode,
) -> bool {
    #[derive(Deserialize)]
    struct WaitPolicy {
        #[serde(default)]
        wait: bool,
    }
    name == "question_ask"
        && (mode == crate::session::provider::PromptMode::Plan
            || WaitPolicy::deserialize(arguments).is_ok_and(|policy| policy.wait))
}

/// Refuse a task-scoped tool whose task the user replaced while its turn was running.
///
/// A new task commits beside the running turn rather than stopping it, so the turn can still call
/// tools of the task it started with. The refusal is an ordinary tool answer that tells the model
/// what changed; it does not fail the turn.
#[derive(Debug, thiserror::Error)]
#[error(
    "the task changed to {current} while this turn was running, so this call for the replaced task was not applied. Finish your current step and end the turn; the new task starts in the next turn"
)]
pub(crate) struct TaskReplaced {
    current: String,
}

impl TaskReplaced {
    /// Refuse when the session's current task is no longer the one `captured` names.
    pub(crate) fn check(
        controller: &crate::session::tasks::SessionTaskController,
        captured: &crate::session::tasks::TaskPermit,
    ) -> crate::error::Result<()> {
        let Some(task) = controller.current()? else {
            return Ok(());
        };
        if &task.id == captured.task_id() {
            return Ok(());
        }
        let kind = match task.kind() {
            crate::session::tasks::TaskKind::Goal => "the goal",
            crate::session::tasks::TaskKind::Plan => "the plan",
            crate::session::tasks::TaskKind::Implement => "the implementation of",
        };
        Err(Self {
            current: format!("{kind} \"{}\"", task.title()),
        }
        .into())
    }
}

impl ControlToolInvocation {
    pub(crate) fn admit_task_control(
        &mut self,
        controller: Option<&crate::session::tasks::SessionTaskController>,
        turn_permit: Option<&crate::session::tasks::TaskPermit>,
    ) -> crate::error::Result<()> {
        if !matches!(
            self.request.name(),
            "goal_complete" | "goal_blocked" | "goal_status"
        ) {
            return Ok(());
        }
        let controller = crate::error::Context::context(
            controller,
            "goal control requires a session task controller",
        )?;
        let captured = crate::error::Context::context(
            turn_permit,
            "goal control has no admitted turn permit",
        )?;
        TaskReplaced::check(controller, captured)?;
        let current =
            controller.admit_dispatched_goal(captured, self.request.name() == "goal_complete")?;
        if self
            .task_permit
            .as_ref()
            .is_some_and(|permit| permit.revision() != current.revision())
        {
            return Err(crate::session::tasks::StaleTask.into());
        }
        self.task_permit = Some(current);
        Ok(())
    }

    /// Captures task authority before a turn-scoped control can wait for execution.
    pub(crate) fn admit_turn_control(
        &mut self,
        controller: Option<&crate::session::tasks::SessionTaskController>,
        turn_permit: Option<&crate::session::tasks::TaskPermit>,
        mode: crate::session::provider::PromptMode,
    ) -> crate::error::Result<()> {
        self.admit_task_control(controller, turn_permit)?;
        let Some(controller) = controller else {
            return Ok(());
        };
        let scoped = self.request.name().starts_with("plan_")
            || matches!(
                self.request.name(),
                "question_ask" | "question_reply" | "question_revise" | "question_withdraw"
            );
        let kind = match mode {
            crate::session::provider::PromptMode::Plan
            | crate::session::provider::PromptMode::PlanDiscussion
                if scoped =>
            {
                crate::session::tasks::TaskKind::Plan
            }
            crate::session::provider::PromptMode::ExecutePlan if scoped => {
                crate::session::tasks::TaskKind::Implement
            }
            _ => return Ok(()),
        };
        let captured = crate::error::Context::context(
            turn_permit,
            "task control has no admitted turn permit",
        )?;
        TaskReplaced::check(controller, captured)?;
        if kind == crate::session::tasks::TaskKind::Implement
            && self.request.name() == "plan_complete"
            && controller.current()?.is_some_and(|task| {
                &task.id == captured.task_id()
                    && matches!(&task.workflow, crate::session::tasks::WorkflowSnapshot::Implement { execution }
                        if execution.record.pending_revision_reason.is_some())
            })
        {
            crate::error::bail!("review_pending: the submitted amendment awaits a decision");
        }
        // Reads change nothing, so an execution discussion reads its plan while the execution
        // is paused or blocked; only the task identity and revision must still match.
        let current = if kind == crate::session::tasks::TaskKind::Implement
            && matches!(self.request.name(), "plan_read" | "plan_status")
        {
            captured.validate(controller.current()?.as_ref())?;
            captured.clone()
        } else {
            controller.admit_dispatched(kind, captured)?
        };
        if captured.revision() != current.revision() {
            return Err(crate::session::tasks::StaleTask.into());
        }
        if self
            .task_permit
            .as_ref()
            .is_some_and(|permit| permit.revision() != captured.revision())
        {
            return Err(crate::session::tasks::StaleTask.into());
        }
        self.task_permit = Some(captured.clone());
        Ok(())
    }
}

/// Apply one provider-neutral control invocation to the normalized turn result.
pub fn apply_invocation(
    invocation: &ControlToolInvocation,
    output: &mut ProviderCompletion,
) -> Result<()> {
    validate_arguments(invocation)?;
    match invocation.request.name() {
        name if super::repository::is_tool(name) => {}
        name if super::plan::is_tool(name) => super::plan::record(invocation, output)?,
        name if super::questions::is_tool(name) => super::questions::record(invocation, output)?,
        name if super::goals::is_tool(name) => super::goals::record(invocation, output)?,
        name if super::checks::is_tool(name) => {}
        name if super::lsp::is_tool(name) => {}
        name if super::session::is_tool(name) => {}
        name if super::origin::is_tool(name) => {}
        super::config::NAME | forge_tools::report::CREATE => {}
        name => crate::session::tools::error::bail!("unknown Harness control tool: {name}"),
    }
    Ok(())
}

/// Validate the advertised schema without applying legacy completion semantics.
pub(crate) fn validate_arguments(invocation: &ControlToolInvocation) -> Result<()> {
    invocation.request.validate().map_err(Into::into)
}

pub(in crate::session::tools) fn decode_arguments<T>(
    invocation: &ControlToolInvocation,
) -> Result<T>
where
    T: for<'de> Deserialize<'de>,
{
    invocation
        .request
        .decode()
        .with_context(|| format!("decode {} arguments", invocation.request.name()))
}
