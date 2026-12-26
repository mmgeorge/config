use super::require_editable_plan;
use crate::plan::PlanState;
use crate::plan::WorkspaceDesign;
use crate::plan::resolution_deadline::{LIMIT, ResolutionDeadline};
use crate::session::provider::PlanSubmitRequest;
use crate::session::tools::error::{self, ToolErrorContext};
use crate::session::tools::invocation::decode_arguments;
use crate::session::tools::{ToolInvocation, ToolOutput, ToolResult, ToolRuntime};
use forge_tools::plan::Submit;

/// Execute plan_submit within the current turn authority.
pub(super) async fn execute(
    runtime: &mut ToolRuntime,
    invocation: ToolInvocation,
) -> ToolResult<ToolOutput> {
    let submission = decode_arguments(&invocation)?;
    let deadline = ResolutionDeadline::new(LIMIT);
    submit(runtime, submission, deadline).await
}

async fn submit(
    runtime: &mut ToolRuntime,
    submission: Submit,
    deadline: ResolutionDeadline,
) -> ToolResult<ToolOutput> {
    require_editable_plan(&runtime.context)?;
    let authoring = runtime
        .context
        .plan_authoring
        .clone()
        .context("plan submission requires an active filesystem planning task")?;
    let capture = authoring.clone();
    let (original, mut document) = deadline.process(move || capture.snapshot()).await?;
    runtime.context.plan_document = Some(document.clone());
    error::ensure!(
        document.plan_id == submission.plan_id,
        "submitted plan id does not match the active plan"
    );
    let workspace = runtime
        .context
        .workspace_root
        .as_deref()
        .context("submission requires a workspace")?;
    if let Some(plan_tools) = &runtime.context.plan_tools {
        let reason = submission
            .reason
            .as_deref()
            .filter(|text| !text.trim().is_empty())
            .context("an amendment requires a nonblank reason")?;
        let design = document.design.clone();
        let validated = deadline
            .wait(design.validated_revision(workspace, authoring.settings_root()))
            .await?;
        document.design = validated.into_design();
        document.validate_for_submission()?;
        authoring.require_current(&document)?;
        // The immutable review lives independently of the editable amendment.
        document.design.authoring_fingerprint = None;
        let scope = runtime
            .context
            .invocation
            .as_ref()
            .context("amendment submission requires an authenticated invocation")?;
        let response = plan_tools
            .send(
                scope,
                crate::session::plan_execution::PlanToolOperation::Submit {
                    baseline: Box::new(original),
                    document: Box::new(document),
                    reason: reason.to_owned(),
                    resolution_remaining: deadline.remaining()?,
                },
            )
            .await?;
        let (revision, approved) = response
            .submission()
            .context("missing plan submission reply")?;
        let message = if approved {
            format!(
                "Submitted revision {}. Automatic acceptance recorded the decision. End this turn.",
                revision
            )
        } else {
            format!("Submitted revision {} for review. End this turn.", revision)
        };
        return Ok(ToolOutput::text(message));
    }
    let validation = deadline
        .wait(
            document
                .design
                .validated_with_preferences(workspace, Some(authoring.settings_root())),
        )
        .await;
    let validated = match validation {
        Ok(validated) => validated,
        Err(error) => {
            let crate::HarnessError::PlanError(plan) = error.kind() else {
                return Err(error.into());
            };
            let forge_plan::PlanError::SourceChangedError(stale) = plan.kind() else {
                return Err(error.into());
            };
            return refresh_baselines(runtime, authoring, document, stale.paths.clone(), deadline)
                .await;
        }
    };
    let warnings = grouped_warnings(validated.warnings());
    document.design = validated.into_design();
    document.validate_for_submission()?;
    let request = PlanSubmitRequest {
        reason: submission.reason,
        expected_version: original.version,
        document: Box::new(document.clone()),
        resolution_remaining: Some(deadline.remaining()?),
    };
    runtime.context.plan_document = Some(document);
    runtime.context.plan_state = Some(PlanState::AwaitingReview);
    Ok(ToolOutput::plan_submission(
        format!(
            "Submitted revision {} for review. End this turn.{}",
            runtime
                .context
                .tasks
                .as_ref()
                .and_then(|tasks| tasks.current().ok().flatten())
                .and_then(|task| match &task.workflow {
                    crate::task::WorkflowSnapshot::Plan { plan } =>
                        Some(plan.artifact.model_revision + 1),
                    _ => None,
                })
                .unwrap_or(1),
            if warnings.is_empty() {
                String::new()
            } else {
                format!("\n{}", warnings.join("\n"))
            }
        ),
        request,
    ))
}

/// Refresh stale baselines and return differences to the planner before publishing a revision.
async fn refresh_baselines(
    runtime: &ToolRuntime,
    authoring: crate::plan::PlanAuthoringScope,
    document: crate::plan::PlanDocument,
    paths: Vec<String>,
    deadline: ResolutionDeadline,
) -> ToolResult<ToolOutput> {
    let targets = paths
        .iter()
        .map(|path| {
            Ok(forge_provider_api::permissions::PermissionTarget::Read {
                path: authoring.source_path(path)?.to_string_lossy().into_owned(),
            })
        })
        .collect::<crate::error::Result<Vec<_>>>()?;
    let remaining = deadline.remaining()?;
    runtime
        .context
        .authorize_files(
            None,
            targets,
            "Show changed workspace sources in the plan submission",
        )
        .await?;
    let deadline = ResolutionDeadline::new(remaining);
    let scope = authoring.clone();
    let (document, changes) = deadline
        .process(move || -> crate::error::Result<_> {
            let changes = scope.baseline_changes(&document.design, &paths)?;
            Ok((document, changes))
        })
        .await?;
    let message = if changes.report.is_empty() {
        "The workspace changed again during submission and the captured sources now match. Call plan_submit again.".into()
    } else {
        let publish = || deadline.scope(|| authoring.baseline_refresh(&document, &changes));
        if let Some(callback_permit) = runtime.context.callback_permit() {
            callback_permit.while_current(publish)?;
        } else {
            publish()?;
        }
        format!(
            "Draft not submitted. Forge refreshed the following baselines.{}\nReview these changes against your proposals. Revise affected proposals if needed, then call plan_submit again. If the draft still expresses the intended changes, resubmit it as is.",
            changes.report
        )
    };
    Ok(ToolOutput::text(message))
}

/// Print one line per file and warning message, so a file with many unchecked dependency
/// references reports a count instead of one identical line per reference.
fn grouped_warnings(warnings: Vec<crate::plan::PlanViolation>) -> Vec<String> {
    let mut offsets = std::collections::HashMap::new();
    let mut groups = Vec::<(String, String, String, usize)>::new();
    for warning in warnings {
        let (file, position) = warning.path.split_once(':').unwrap_or((&warning.path, ""));
        let key = (file.to_owned(), warning.message);
        let offset = *offsets.entry(key).or_insert_with_key(|(file, message)| {
            groups.push((file.clone(), message.clone(), position.into(), 0));
            groups.len() - 1
        });
        groups[offset].3 += 1;
    }
    groups
        .into_iter()
        .map(|(file, message, position, count)| {
            if count == 1 {
                format!("{file}:{position}: warning: {message}")
            } else {
                format!("{file}: warning: {message} ({count} references)")
            }
        })
        .collect()
}
