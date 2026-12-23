use crate::session::planning::WorkspaceDesign;
use crate::session::planning::resolution_deadline::{LIMIT, ResolutionDeadline};
use crate::session::planning::{PlanState, render_plan, validate_workspace_references};
use crate::session::tools::error::ToolContext;
use crate::session::tools::runtime::ControlEffect;
use forge_tools::plan::Replay;
pub(super) use forge_tools::plan::SUBMIT as NAME;

/// Execute plan_submit within the current turn authority.
pub(super) async fn execute(
    runtime: &mut crate::session::tools::runtime::ControlToolRuntime,
    _invocation: crate::session::tools::ControlToolInvocation,
    output: crate::session::provider::ProviderCompletion,
) -> crate::session::tools::ToolResult<crate::session::tools::ControlToolResult> {
    let deadline = ResolutionDeadline::new(LIMIT);
    submit(runtime, output, deadline).await
}

async fn submit(
    runtime: &mut crate::session::tools::runtime::ControlToolRuntime,
    output: crate::session::provider::ProviderCompletion,
    deadline: ResolutionDeadline,
) -> crate::session::tools::ToolResult<crate::session::tools::ControlToolResult> {
    runtime.require_editable_plan()?;
    let submission = output
        .plan_submit
        .context("plan submit did not produce a submission")?;
    crate::session::tools::error::ensure!(
        submission.resolution_remaining.is_none(),
        "the plan resolution budget is owned by Harness"
    );
    crate::session::tools::error::ensure!(
        submission.authoring_snapshot.is_none(),
        "authoring snapshot identities are owned by Harness, not tool arguments"
    );
    if let Some(authoring) = runtime.context.plan_authoring.clone() {
        crate::session::tools::error::ensure!(
            submission.expected_version == 0,
            "Harness owns the submitted version"
        );
        let capture = authoring.clone();
        let (original, mut document) = deadline.process(move || capture.snapshot()).await?;
        runtime.plan_document = Some(document.clone());
        crate::session::tools::error::ensure!(
            document.plan_id == submission.plan_id,
            "submitted plan id does not match the active plan"
        );
        let workspace = runtime
            .context
            .workspace_root
            .as_deref()
            .context("submission requires a workspace")?;
        if let Some(execution) = &runtime.context.execution {
            let reason = submission
                .reason
                .as_deref()
                .filter(|text| !text.trim().is_empty())
                .context("an amendment requires a nonblank reason")?;
            let design = document
                .design
                .take()
                .context("amendment requires semantic structure")?;
            let validated = deadline
                .wait(design.validated_revision(
                    workspace,
                    &document.title,
                    authoring.settings_root(),
                ))
                .await?;
            document.design = Some(validated.into_design());
            document.validate_for_submission()?;
            authoring.snapshot_save(&document)?;
            if let Some(design) = &mut document.design {
                // The immutable review lives independently of the editable amendment.
                design.authoring_fingerprint = None;
            }
            let scope = runtime
                .context
                .question_invocation
                .as_ref()
                .context("amendment submission requires an authenticated invocation")?;
            let response = execution
                .send(
                    scope,
                    crate::session::planning::execution::ExecutionOperation::Submit {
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
            return Ok(crate::session::tools::ControlToolResult {
                effect: None,
                message,
            });
        }
        let validation = deadline
            .wait(
                document
                    .design
                    .as_ref()
                    .context("submission requires semantic structure")?
                    .validated_with_preferences(
                        workspace,
                        &document.title,
                        Some(authoring.settings_root()),
                    ),
            )
            .await;
        let validated = match validation {
            Ok(validated) => validated,
            Err(error) => {
                let crate::HarnessError::PlanError(plan) = error.kind() else {
                    return Err(error.into());
                };
                let forge_plan::PlanError::CapturedSourceChanged(stale) = plan.kind() else {
                    return Err(error.into());
                };
                return refresh_baselines(
                    runtime,
                    authoring,
                    document,
                    stale.paths.clone(),
                    deadline,
                )
                .await;
            }
        };
        let warnings = grouped_warnings(validated.warnings());
        document.design = Some(validated.into_design());
        document.validate_for_submission()?;
        let snapshot = authoring.snapshot_save(&document)?;
        let effect = submission_effect(submission, original.version, Some(snapshot), deadline)?;
        runtime.plan_document = Some(document);
        runtime.context.plan_state = Some(PlanState::AwaitingReview);
        return Ok(crate::session::tools::ControlToolResult {
            effect: Some(effect),
            message: format!(
                "Submitted revision {} for review. End this turn.{}",
                runtime
                    .context
                    .task_controller
                    .as_ref()
                    .and_then(|controller| controller.current().ok().flatten())
                    .and_then(|task| match &task.workflow {
                        crate::session::tasks::WorkflowSnapshot::Plan { plan } =>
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
        });
    }
    crate::session::tools::error::ensure!(
        runtime.context.execution.is_none(),
        "Implement has no authorized amendment directory"
    );
    let document = runtime
        .plan_document
        .as_ref()
        .context("plan submit has no active canonical document")?;
    crate::session::tools::error::ensure!(
        submission.plan_id == document.plan_id,
        "submitted plan id does not match the active plan"
    );
    // Harness owns the submitted version: the submission names the version this turn
    // validated, and the session state's compare-and-swap rejects a document that changed after it.
    if let Some(design) = &document.design {
        let workspace = runtime
            .context
            .workspace_root
            .as_deref()
            .context("design submission has no workspace root")?;
        let design = deadline
            .wait(
                design.validated_with_preferences(
                    workspace,
                    &document.title,
                    runtime
                        .context
                        .checks
                        .as_deref()
                        .map(crate::session::checks::CheckToolScope::settings_root),
                ),
            )
            .await?;
        let warnings = grouped_warnings(design.warnings());
        let mut submitted = document.clone();
        submitted.design = Some(design.into_design());
        submitted.validate_for_submission()?;
        let effect = submission_effect(submission, document.version, None, deadline)?;
        runtime.plan_document = Some(submitted);
        runtime.context.plan_state = Some(PlanState::AwaitingReview);
        let mut message = runtime.plan_version_message("Declaration design submitted for review");
        if !warnings.is_empty() {
            message.push_str(&format!(
                "\nSubmission warnings do not block review:\n{}",
                warnings.join("\n")
            ));
        }
        return Ok(crate::session::tools::ControlToolResult {
            effect: Some(effect),
            message,
        });
    }
    document.validate_for_submission()?;
    let workspace_root = runtime
        .context
        .workspace_root
        .as_deref()
        .context("plan submission has no workspace root")?;
    validate_workspace_references(document, workspace_root)?;
    render_plan(document)?;
    let effect = submission_effect(submission, document.version, None, deadline)?;
    runtime.plan_document = Some(document.clone());
    runtime.context.plan_state = Some(PlanState::AwaitingReview);
    Ok(crate::session::tools::ControlToolResult {
        effect: Some(effect),
        message: runtime.plan_version_message("Plan passed canonical submission validation"),
    })
}

fn submission_effect(
    mut submission: crate::session::provider::PlanSubmitRequest,
    version: u64,
    authoring_snapshot: Option<String>,
    deadline: ResolutionDeadline,
) -> crate::session::tools::ToolResult<ControlEffect> {
    submission.expected_version = version;
    submission.authoring_snapshot = authoring_snapshot;
    submission.resolution_remaining = Some(deadline.remaining()?);
    Ok(ControlEffect::PlanSubmission(submission))
}

/// Refresh stale baselines and return differences to the planner before publishing a revision.
async fn refresh_baselines(
    runtime: &crate::session::tools::runtime::ControlToolRuntime,
    authoring: crate::session::planning::PlanAuthoringScope,
    document: crate::session::planning::PlanDocument,
    paths: Vec<String>,
    deadline: ResolutionDeadline,
) -> crate::session::tools::ToolResult<crate::session::tools::ControlToolResult> {
    let targets = paths
        .iter()
        .map(|path| {
            Ok(forge_provider_api::permissions::PermissionTarget::Read {
                path: authoring.source_path(path)?.to_string_lossy().into_owned(),
            })
        })
        .collect::<crate::error::Result<Vec<_>>>()?;
    let remaining = deadline.remaining()?;
    super::capture::authorize(
        runtime,
        None,
        targets,
        "Show changed workspace sources in the plan submission",
    )
    .await?;
    let deadline = ResolutionDeadline::new(remaining);
    let scope = authoring.clone();
    let (document, changes) = deadline
        .process(move || -> crate::error::Result<_> {
            let design = document.design.as_ref().ok_or_else(|| {
                crate::error::HarnessError::Rejected("missing declaration design".to_owned())
            })?;
            let changes = scope.baseline_changes(design, &paths)?;
            Ok((document, changes))
        })
        .await?;
    let message = if changes.report.is_empty() {
        "The workspace changed again during submission and the captured sources now match. Call plan_submit again.".into()
    } else {
        let publish = || deadline.scope(|| authoring.baseline_refresh(&document, &changes));
        if let Some(authority) = runtime.context.task_authority() {
            authority.commit(publish)?;
        } else {
            publish()?;
        }
        format!(
            "Draft not submitted. Forge refreshed the following baselines.{}\nReview these changes against your proposals. Revise affected proposals if needed, then call plan_submit again. If the draft still expresses the intended changes, resubmit it as is.",
            changes.report
        )
    };
    Ok(crate::session::tools::ControlToolResult {
        effect: None,
        message,
    })
}

/// Print one line per file and warning message, so a file with many unchecked dependency
/// references reports a count instead of one identical line per reference.
fn grouped_warnings(warnings: Vec<crate::session::planning::PlanViolation>) -> Vec<String> {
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

/// Decode the tool's replayable completion fields.
pub(super) fn record(
    invocation: &crate::session::tools::ControlToolInvocation,
    output: &mut crate::session::provider::ProviderCompletion,
) -> crate::session::tools::ToolResult<()> {
    let input: Replay = crate::session::tools::invocation::decode_arguments(invocation)?;
    output.plan_submit = Some(crate::session::provider::PlanSubmitRequest {
        plan_id: input.submission.plan_id,
        reason: input.submission.reason,
        expected_version: input.expected_version.unwrap_or_default(),
        authoring_snapshot: input.authoring_snapshot,
        resolution_remaining: input.resolution_remaining,
    });
    output.structured_plan = true;
    Ok(())
}
