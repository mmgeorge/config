mod submit;

use super::error::{self, ToolErrorContext};
use super::invocation::decode_arguments;
use super::{ToolContext, ToolError, ToolInvocation, ToolOutput, ToolResult, ToolRuntime};
use crate::plan::PlanState;
use crate::session::provider::PromptMode;
use forge_provider_api::permissions::PermissionTarget;
use forge_tools::plan::{CAPTURE, COMPLETE, Capture, STATUS, SUBMIT, Status};

/// Dispatch an accepted plan call to its owning tool.
pub(super) async fn execute(
    runtime: &mut ToolRuntime,
    invocation: ToolInvocation,
) -> ToolResult<ToolOutput> {
    match invocation.request.name() {
        SUBMIT => submit::execute(runtime, invocation).await,
        COMPLETE => complete(runtime, invocation).await,
        STATUS => status(runtime, &invocation),
        CAPTURE => capture(runtime, &invocation).await,
        name => error::bail!("unknown plan tool: {name}"),
    }
}

/// Execute plan_complete within the current turn authority.
async fn complete(runtime: &mut ToolRuntime, invocation: ToolInvocation) -> ToolResult<ToolOutput> {
    require_running_execution(&runtime.context)?;
    let plan_tools = runtime
        .context
        .plan_tools
        .as_ref()
        .context("plan completion requires an active Implement task")?;
    let path = runtime
        .context
        .plan_authoring
        .as_ref()
        .and_then(|scope| scope.report_directory())
        .context("the execution has no report directory")?
        .join("implementation.md");
    runtime
        .context
        .authorize_files(
            None,
            vec![PermissionTarget::Read {
                path: path.display().to_string(),
            }],
            "Read the implementation report",
        )
        .await?;
    let markdown = String::from_utf8(
        crate::plan::review_source::read_source(&path)
            .with_context(|| format!("Write the required report at {}", path.display()))?,
    )
    .map_err(crate::error::HarnessError::from)
    .context("implementation.md must be UTF-8")?;
    error::ensure!(!markdown.trim().is_empty(), "implementation.md is empty");
    let scope = runtime
        .context
        .invocation
        .as_ref()
        .context("plan completion requires an authenticated invocation")?;
    let response = plan_tools
        .send(
            scope,
            crate::session::plan_execution::PlanToolOperation::Complete { markdown },
        )
        .await?;
    runtime.terminal = true;
    let message = format!(
        "Execution report received for revision {}. End this turn so Harness can finalize.",
        response.revision()
    );
    runtime.finished_plan = Some((invocation.request, message.clone()));
    Ok(ToolOutput::text(message))
}

/// Execute plan_status within the current turn authority.
fn status(runtime: &ToolRuntime, invocation: &ToolInvocation) -> ToolResult<ToolOutput> {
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
    Ok(ToolOutput::text(scope.status()?))
}

/// Prepare the captured copy under the invocation's existing task and permission authority.
async fn capture(runtime: &mut ToolRuntime, invocation: &ToolInvocation) -> ToolResult<ToolOutput> {
    require_editable_plan(&runtime.context)?;
    let input: Capture = decode_arguments(invocation)?;
    let path = input.path.as_str();
    let scope = runtime
        .context
        .plan_authoring
        .as_ref()
        .context("file capture requires an active filesystem planning task")?;
    runtime
        .context
        .authorize_files(
            invocation.child.as_ref(),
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
    Ok(ToolOutput::text(format!(
        "Proposal: {}\nRead-only original: {}\nState: {state}.",
        destination.display(),
        scope.baseline_path(path).display()
    )))
}

fn require_editable_plan(context: &ToolContext) -> ToolResult<()> {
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

/// Admit plan tools while their Implement task is running.
///
/// An implementation discussion carries the Implement task even while it is paused,
/// blocked, or waiting for its first turn; reads stay available, and this refusal names
/// the state and the user's way out instead of a mode the model cannot see.
fn require_running_execution(context: &ToolContext) -> ToolResult<()> {
    error::ensure!(
        context.mode == PromptMode::ExecutePlan,
        "plan tools require an active Implement task"
    );
    error::ensure!(
        context.plan_tools.is_some(),
        "the Implement task is not running. Use /task resume to continue a paused or blocked task"
    );
    let awaiting_review = match &context.tasks {
        Some(tasks) => tasks.current()?.is_some_and(|task| {
            matches!(
                &task.workflow,
                crate::task::WorkflowSnapshot::Implement { execution }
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

fn require_readable_plan(context: &ToolContext) -> ToolResult<()> {
    if context.mode == PromptMode::ExecutePlan {
        error::ensure!(
            context.plan_document.is_some(),
            "the Implement task has no plan document to read"
        );
        return Ok(());
    }
    error::ensure!(
        matches!(context.mode, PromptMode::Plan | PromptMode::PlanDiscussion),
        "plan tools require a Plan or Implement task; no plan is active in this turn"
    );
    error::ensure!(
        matches!(
            context.plan_state,
            Some(PlanState::Generating | PlanState::Revising | PlanState::AwaitingReview)
        ),
        "plan tools require an active draft or submitted plan"
    );
    Ok(())
}
