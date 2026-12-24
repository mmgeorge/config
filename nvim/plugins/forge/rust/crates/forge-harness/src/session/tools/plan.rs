mod submit;

use super::error::{self, ToolContext};
use super::invocation::decode_arguments;
use super::{
    ControlToolInvocation, ControlToolResult, ControlToolRuntime, ControlTurnContext, ToolError,
    ToolResult,
};
use crate::session::planning::PlanState;
use crate::session::provider::PromptMode;
use forge_provider_api::permissions::{
    PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget,
};
use forge_provider_api::{ProviderId, TurnAddress};
use forge_tools::plan::{CAPTURE, COMPLETE, Capture, STATUS, SUBMIT, Status};

/// Dispatch an accepted plan call to its owning tool.
pub(super) async fn execute(
    runtime: &mut ControlToolRuntime,
    invocation: ControlToolInvocation,
) -> ToolResult<ControlToolResult> {
    match invocation.request.name() {
        SUBMIT => submit::execute(runtime, invocation).await,
        COMPLETE => complete(runtime, invocation).await,
        STATUS => status(runtime, &invocation),
        CAPTURE => capture(runtime, &invocation).await,
        name => error::bail!("unknown plan tool: {name}"),
    }
}

/// Execute plan_complete within the current turn authority.
async fn complete(
    runtime: &mut ControlToolRuntime,
    invocation: ControlToolInvocation,
) -> ToolResult<ControlToolResult> {
    require_running_execution(&runtime.context)?;
    let execution = runtime
        .context
        .execution
        .as_ref()
        .context("plan completion requires an active Implement task")?;
    let path = runtime
        .context
        .plan_authoring
        .as_ref()
        .and_then(|scope| scope.report_directory())
        .context("the execution has no report directory")?
        .join("implementation.md");
    authorize(
        runtime,
        None,
        vec![PermissionTarget::Read {
            path: path.display().to_string(),
        }],
        "Read the implementation report",
    )
    .await?;
    let markdown = String::from_utf8(
        crate::session::planning::review_source::read_source(&path)
            .with_context(|| format!("Write the required report at {}", path.display()))?,
    )
    .map_err(crate::error::HarnessError::from)
    .context("implementation.md must be UTF-8")?;
    error::ensure!(!markdown.trim().is_empty(), "implementation.md is empty");
    let scope = runtime
        .context
        .question_invocation
        .as_ref()
        .context("plan completion requires an authenticated invocation")?;
    let response = execution
        .send(
            scope,
            crate::session::plan_execution::ExecutionOperation::Complete { markdown },
        )
        .await?;
    runtime.terminal = true;
    let message = format!(
        "Execution report received for revision {}. End this turn so Harness can finalize.",
        response.revision()
    );
    runtime.finished_plan = Some((invocation.request, message.clone()));
    Ok(ControlToolResult::text(message))
}

/// Execute plan_status within the current turn authority.
fn status(
    runtime: &ControlToolRuntime,
    invocation: &ControlToolInvocation,
) -> ToolResult<ControlToolResult> {
    let input: Status = decode_arguments(invocation)?;
    require_readable_plan(&runtime.context)?;
    let document = runtime
        .context
        .plan_document
        .as_ref()
        .context("plan status has no active canonical document")?;
    if input.plan_id != document.plan_id {
        return Err(ToolError::PlanIdMismatch {
            requested: input.plan_id,
            active: document.plan_id.clone(),
        });
    }
    let scope = runtime
        .context
        .plan_authoring
        .as_ref()
        .context("the task has no editable planning directory")?;
    Ok(ControlToolResult::text(scope.status()?))
}

/// Prepare the captured copy under the invocation's existing task and permission authority.
async fn capture(
    runtime: &mut ControlToolRuntime,
    invocation: &ControlToolInvocation,
) -> ToolResult<ControlToolResult> {
    require_editable_plan(&runtime.context)?;
    let input: Capture = decode_arguments(invocation)?;
    let path = input.path.as_str();
    let scope = runtime
        .context
        .plan_authoring
        .as_ref()
        .context("file capture requires an active filesystem planning task")?;
    authorize(
        runtime,
        invocation.child.as_ref().map(|child| &child.address),
        vec![
            PermissionTarget::Read {
                path: scope.source_path(path)?.to_string_lossy().into_owned(),
            },
            PermissionTarget::Write {
                path: scope
                    .directory()
                    .join("files")
                    .join(path)
                    .to_string_lossy()
                    .into_owned(),
            },
        ],
        "Capture source declarations into the planning directory",
    )
    .await?;
    let capture = scope.prepare_capture(path)?;
    let destination = if let Some(callback_permit) = runtime.context.callback_permit() {
        callback_permit.while_current(capture)?
    } else {
        capture()?
    };
    let state = if destination.try_exists()? {
        "proposal available; existing edits were preserved"
    } else {
        "planned deletion; the captured original was retained"
    };
    Ok(ControlToolResult::text(format!(
        "Proposal: {}\nRead-only original: {}\nState: {state}.",
        destination.display(),
        scope.baseline_path(path).display()
    )))
}

/// Authorize the files a planning tool reads or writes under the active invocation.
async fn authorize(
    runtime: &ControlToolRuntime,
    child: Option<&TurnAddress>,
    target_list: Vec<PermissionTarget>,
    reason: &str,
) -> ToolResult<()> {
    let Some(permissions) = &runtime.context.file_permissions else {
        error::ensure!(
            !runtime.context.permission_required,
            "capture file permission authority is unavailable"
        );
        return Ok(());
    };
    let invocation_scope = runtime
        .context
        .question_invocation
        .as_ref()
        .context("capture has no original invocation")?;
    let request = PermissionRequest {
        id: uuid::Uuid::new_v4().to_string(),
        provider: ProviderId::new("harness").expect("static provider identity is valid"),
        subject: PermissionSubject::Unattached,
        reason: Some(reason.into()),
        target_list,
    };
    let response = match child {
        Some(address) => {
            permissions
                .authorize_child_tool(invocation_scope, address, request)
                .await
        }
        None => permissions.authorize(invocation_scope, request).await,
    };
    match response {
        PermissionResponse::Allow => Ok(()),
        PermissionResponse::Deny { reason } => Err(ToolError::Rejected(
            reason.unwrap_or_else(|| "Capture file access was denied".into()),
        )),
        PermissionResponse::Cancelled => Err(crate::session::TurnCancelledError.into()),
    }
}

fn require_editable_plan(context: &ControlTurnContext) -> ToolResult<()> {
    if context.mode == PromptMode::ExecutePlan {
        require_running_execution(context)?;
    } else {
        require_readable_plan(context)?;
    }
    error::ensure!(
        matches!(
            context.plan_state,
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

/// Admit execution controls only while the dispatched execution runs.
///
/// An implementation discussion carries the Implement task even while it is paused,
/// blocked, or waiting for its first turn; reads stay available, and this refusal names
/// the state and the user's way out instead of a mode the model cannot see.
fn require_running_execution(context: &ControlTurnContext) -> ToolResult<()> {
    error::ensure!(
        context.mode == PromptMode::ExecutePlan,
        "plan controls require an active Implement task"
    );
    error::ensure!(
        context.execution.is_some(),
        "the Implement task is not running. Use /task resume to continue a paused or blocked task"
    );
    let awaiting_review = match &context.tasks {
        Some(tasks) => tasks.current()?.is_some_and(|task| {
            matches!(
                &task.workflow,
                crate::session::tasks::WorkflowSnapshot::Implement { execution }
                    if execution.record.pending_revision_reason.is_some()
            )
        }),
        None => false,
    };
    error::ensure!(
        !awaiting_review,
        "review_pending: the submitted amendment awaits a decision"
    );
    Ok(())
}

fn require_readable_plan(context: &ControlTurnContext) -> ToolResult<()> {
    if context.mode == PromptMode::ExecutePlan {
        error::ensure!(
            context.plan_document.is_some(),
            "the Implement task has no plan document to read"
        );
        return Ok(());
    }
    error::ensure!(
        matches!(
            context.mode,
            PromptMode::Plan | PromptMode::PlanDiscussion
        ),
        "plan controls require a Plan or Implement task; no plan is active in this turn"
    );
    error::ensure!(
        matches!(
            context.plan_state,
            Some(PlanState::Generating | PlanState::Revising | PlanState::AwaitingReview)
        ),
        "plan controls require an active draft or submitted plan"
    );
    Ok(())
}

fn plan_version_message(context: &ControlTurnContext, prefix: &str) -> String {
    format!(
        "{prefix}. Active canonical version is {}.",
        context
            .plan_document
            .as_ref()
            .map(|document| document.version)
            .unwrap_or_default()
    )
}
