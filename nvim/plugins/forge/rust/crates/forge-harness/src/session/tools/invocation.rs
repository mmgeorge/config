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
pub(crate) struct TaskReplacedError {
    current: String,
}

impl TaskReplacedError {
    /// Refuse when the session's current task is no longer the one `captured` names.
    pub(crate) fn check(
        tasks: &crate::session::tasks::SessionTasks,
        captured: &crate::session::tasks::TaskPermit,
    ) -> crate::error::Result<()> {
        Self::check_task(tasks.current()?.as_ref(), captured)
    }

    fn check_task(
        task: Option<&crate::session::tasks::Task>,
        captured: &crate::session::tasks::TaskPermit,
    ) -> crate::error::Result<()> {
        let Some(task) = task else {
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
    fn admit_goal_control(
        &mut self,
        tasks: Option<&crate::session::tasks::SessionTasks>,
        turn_permit: Option<&crate::session::tasks::TaskPermit>,
    ) -> crate::error::Result<()> {
        if !matches!(
            self.request.name(),
            "goal_complete" | "goal_blocked" | "goal_status"
        ) {
            return Ok(());
        }
        let tasks = crate::error::Context::context(
            tasks,
            "goal control requires an active session task",
        )?;
        let captured = crate::error::Context::context(
            turn_permit,
            "goal control has no admitted turn permit",
        )?;
        let task = tasks.current()?;
        TaskReplacedError::check_task(task.as_ref(), captured)?;
        let task = crate::error::Context::context(task.as_ref(), "session has no active task")?;
        captured.validate_goal_callback(task, self.request.name() == "goal_complete")?;
        self.record_task_permit(captured)
    }

    /// Captures task authority before a turn-scoped control can wait for execution.
    pub(crate) fn admit_turn_control(
        &mut self,
        tasks: Option<&crate::session::tasks::SessionTasks>,
        turn_permit: Option<&crate::session::tasks::TaskPermit>,
        mode: crate::session::provider::PromptMode,
    ) -> crate::error::Result<()> {
        self.admit_goal_control(tasks, turn_permit)?;
        let Some(tasks) = tasks else {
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
        let task = tasks.current()?;
        TaskReplacedError::check_task(task.as_ref(), captured)?;
        if kind == crate::session::tasks::TaskKind::Implement
            && self.request.name() == "plan_complete"
            && task.as_ref().is_some_and(|task| {
                &task.id == captured.task_id()
                    && matches!(&task.workflow, crate::session::tasks::WorkflowSnapshot::Implement { execution }
                        if execution.record.pending_revision_reason.is_some())
            })
        {
            crate::error::bail!("review_pending: the submitted amendment awaits a decision");
        }
        // Reads change nothing, so an execution discussion reads its plan while the execution
        // is paused or blocked; only the task identity and revision must still match.
        if kind == crate::session::tasks::TaskKind::Implement
            && self.request.name() == forge_tools::plan::STATUS
        {
            captured.validate(task.as_ref())?;
        } else {
            let task = crate::error::Context::context(task.as_ref(), "session has no active task")?;
            captured.validate_callback(task, kind)?;
        }
        self.record_task_permit(captured)
    }

    fn record_task_permit(
        &mut self,
        captured: &crate::session::tasks::TaskPermit,
    ) -> crate::error::Result<()> {
        if self
            .task_permit
            .as_ref()
            .is_some_and(|permit| permit.revision() != captured.revision())
        {
            return Err(crate::session::tasks::StaleTaskError.into());
        }
        self.task_permit = Some(captured.clone());
        Ok(())
    }
}

/// Validate the advertised tool schema.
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
