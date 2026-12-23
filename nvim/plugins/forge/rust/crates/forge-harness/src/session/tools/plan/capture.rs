use crate::session::tools::error::{ToolContext, ToolResult};
use crate::session::tools::runtime::ControlToolRuntime;
use crate::session::tools::{ControlToolInvocation, ControlToolResult};
pub(super) use forge_tools::plan::CAPTURE as NAME;

/// Prepare the captured copy under the invocation's existing task and permission authority.
pub(super) async fn execute(
    runtime: &mut ControlToolRuntime,
    invocation: ControlToolInvocation,
    _output: crate::session::provider::ProviderCompletion,
) -> ToolResult<ControlToolResult> {
    runtime.require_editable_plan()?;
    let input: forge_tools::plan::Capture =
        crate::session::tools::invocation::decode_arguments(&invocation)?;
    let path = input.path.as_str();
    let scope = runtime
        .context
        .plan_authoring
        .as_ref()
        .context("file capture requires an active filesystem planning task")?;
    use forge_provider_api::permissions::PermissionTarget;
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
    let destination = if let Some(authority) = runtime.context.task_authority() {
        authority.commit(capture)?
    } else {
        capture()?
    };
    let state = if destination.try_exists()? {
        "proposal available; existing edits were preserved"
    } else {
        "planned deletion; the captured original was retained"
    };
    Ok(ControlToolResult {
        effect: None,
        message: format!(
            "Proposal: {}\nRead-only original: {}\nState: {state}.",
            destination.display(),
            scope.baseline_path(path).display()
        ),
    })
}

/// Authorize the files a planning tool reads or writes under the active invocation.
pub(super) async fn authorize(
    runtime: &ControlToolRuntime,
    child: Option<&forge_provider_api::TurnAddress>,
    target_list: Vec<forge_provider_api::permissions::PermissionTarget>,
    reason: &str,
) -> ToolResult<()> {
    if let Some(permissions) = &runtime.context.file_permissions {
        use forge_provider_api::permissions::{PermissionRequest, PermissionResponse};
        let invocation_scope = runtime
            .context
            .question_invocation
            .as_ref()
            .context("capture has no original invocation")?;
        let request = PermissionRequest {
            id: uuid::Uuid::new_v4().to_string(),
            provider: forge_provider_api::ProviderId::new("harness")
                .expect("static provider identity is valid"),
            subject: forge_provider_api::permissions::PermissionSubject::Unattached,
            reason: Some(reason.into()),
            target_list,
        };
        let response = match child {
            Some(address) => {
                permissions
                    .authorize_observed_child(invocation_scope, address, request)
                    .await
            }
            None => permissions.authorize(invocation_scope, request).await,
        };
        match response {
            PermissionResponse::Allow => {}
            PermissionResponse::Deny { reason } => {
                return Err(crate::session::tools::ToolError::Rejected(
                    reason.unwrap_or_else(|| "Capture file access was denied".into()),
                ));
            }
            PermissionResponse::Cancelled => {
                return Err(crate::session::state::TurnCancelled.into());
            }
        }
    } else {
        crate::session::tools::error::ensure!(
            !runtime.context.permission_required,
            "capture file permission authority is unavailable"
        );
    }
    Ok(())
}
