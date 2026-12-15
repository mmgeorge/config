use super::error::{ToolContext, ToolError, ToolResult, ensure};
use super::runtime::ControlToolRuntime;
use super::{ControlToolInvocation, ControlToolResult, TaskAuthority};
use crate::provider::HarnessEventSink;
use crate::provider::approval::{ApprovalResolution, PermissionCoordinator};
use forge_provider_api::permissions::{PermissionRequest, PermissionSubject, PermissionTarget};
use forge_tools::report::{Create, Kind};
use std::fs;
use std::io::{self, Write};
use std::path::{Path, PathBuf};
use std::sync::Arc;

/// Bind report review to the originating invocation and the host's configured location.
pub(crate) struct Scope {
    data_root: PathBuf,
    permissions: Arc<PermissionCoordinator>,
    events: HarnessEventSink,
}

impl Scope {
    /// Capture the original event sink for the review and its cancellation.
    pub(crate) fn new(
        data_root: PathBuf,
        permissions: Arc<PermissionCoordinator>,
        events: HarnessEventSink,
    ) -> Self {
        Self {
            data_root,
            permissions,
            events,
        }
    }

    /// Honor write-off and saved denials before granting this one reviewed creation.
    fn validate_write(&self, path: &Path) -> ToolResult<()> {
        let invocation = self.events.scope().invocation();
        ensure!(
            !self.permissions.writes_disabled(invocation)?,
            "Filesystem writes are disabled. Use /write to enable them before filing a report."
        );
        let request = PermissionRequest {
            id: String::new(),
            provider: forge_provider_api::ProviderId::new("harness").expect("valid provider ID"),
            subject: PermissionSubject::Unattached,
            reason: None,
            target_list: vec![
                PermissionTarget::HostTool {
                    name: forge_tools::report::CREATE.into(),
                },
                PermissionTarget::Write {
                    path: path.to_string_lossy().into_owned(),
                },
            ],
        };
        let store = self.permissions.store();
        let mut store = store
            .write()
            .map_err(|_| ToolError::Rejected("Harness permission store is unavailable".into()))?;
        store.refresh()?;
        ensure!(
            !crate::provider::approval::protected_target(&request, &store)
                && store
                    .compiled()
                    .evaluate(&request)
                    .map_err(crate::HarnessError::from)?
                    .decision
                    != crate::permissions::document::PermissionDecision::Deny,
            "Harness permission policy rejects this report destination"
        );
        Ok(())
    }
}

/// Send a report for review and create exactly the approved file.
pub(super) async fn execute(
    runtime: &ControlToolRuntime,
    invocation: ControlToolInvocation,
) -> ToolResult<ControlToolResult> {
    let Create {
        kind,
        name,
        content,
    } = super::invocation::decode_arguments(&invocation)?;
    ensure!(!content.trim().is_empty(), "Report Markdown is empty");
    let stem = name
        .strip_suffix(".md")
        .context("Expected a Markdown filename")?;
    ensure!(!reserved_name(stem), "Choose a different report filename");
    let scope = runtime
        .context
        .report
        .as_ref()
        .context("Report review requires an interactive invocation")?;
    let root = crate::settings::SettingsStore::read_only(&scope.data_root)?
        .catalog_root()?
        .context("Forge configuration directory is unavailable")?;
    let category = match kind {
        Kind::Bug => "bug",
        Kind::Feat => "feat",
    };
    let relative = format!("reports/{category}/{name}");
    let path = root.join(&relative);
    scope.validate_write(&path)?;
    match fs::symlink_metadata(&path) {
        Err(error) if error.kind() == io::ErrorKind::NotFound => {}
        Err(error) => return Err(error.into()),
        Ok(_) => super::error::bail!(
            "A report already exists at {relative}. Choose a different filename."
        ),
    }
    let address = scope
        .events
        .scope()
        .invocation()
        .context("Report review has no active invocation")?;
    let decision = scope
        .permissions
        .review(
            format!("Submit Forge report · {relative}"),
            content.clone(),
            address.clone(),
            &scope.events,
        )
        .await?;
    if decision != ApprovalResolution::AllowOnce {
        let reason = match decision {
            ApprovalResolution::Cancel => "The review was closed or cancelled.",
            ApprovalResolution::DenyOnce => "The user rejected the draft.",
            ApprovalResolution::TimedOut => "The review timed out.",
            _ => "The draft was not approved.",
        };
        return Ok(ControlToolResult {
            effect: None,
            message: format!(
                "{reason} Nothing was saved. Wait for the user before proposing another draft."
            ),
        });
    }

    runtime.ensure_submission_active()?;
    scope.validate_write(&path)?;
    let draft = tokio::task::spawn_blocking(move || stage(&root, category, &content))
        .await
        .map_err(crate::HarnessError::from)?
        .with_context(|| format!("Prepare report {}", path.display()))?;
    let publish = || {
        runtime.ensure_submission_active()?;
        scope.validate_write(&path)?;
        draft
            .persist_noclobber(&path)
            .map_err(|failure| failure.error)
            .with_context(|| format!("Create report {}", path.display()))
    };
    if let Some(authority) = TaskAuthority::capture(&runtime.context) {
        authority.commit(|| Ok(publish()))??;
    } else {
        publish()?;
    }
    #[derive(serde::Serialize)]
    struct SavedReport<'path> {
        path: &'path Path,
    }
    ControlToolResult::structured(SavedReport { path: &path })
}

/// Reject Windows device names consistently across platforms.
fn reserved_name(stem: &str) -> bool {
    matches!(stem, "con" | "prn" | "aux" | "nul")
        || stem
            .strip_prefix("com")
            .or_else(|| stem.strip_prefix("lpt"))
            .is_some_and(|number| matches!(number.as_bytes(), [b'1'..=b'9']))
}

/// Stage the approved Markdown for atomic publication in its destination directory.
fn stage(root: &Path, category: &str, content: &str) -> io::Result<tempfile::NamedTempFile> {
    let root = dunce::canonicalize(root)?;
    let directory = create_directory(&root, "reports")?;
    let directory = create_directory(&directory, category)?;
    let mut draft = tempfile::NamedTempFile::new_in(directory)?;
    draft.write_all(content.as_bytes())?;
    draft.as_file().sync_all()?;
    Ok(draft)
}

/// Keep report directories inside the configured root, including on junction-capable filesystems.
fn create_directory(parent: &Path, name: &str) -> io::Result<PathBuf> {
    let directory = parent.join(name);
    match fs::create_dir(&directory) {
        Ok(()) => {}
        Err(error) if error.kind() == io::ErrorKind::AlreadyExists => {}
        Err(error) => return Err(error),
    }
    let metadata = fs::symlink_metadata(&directory)?;
    if !metadata.is_dir()
        || metadata.file_type().is_symlink()
        || dunce::canonicalize(&directory)? != directory
    {
        return Err(io::Error::new(
            io::ErrorKind::PermissionDenied,
            "Report directory must stay inside the Forge configuration directory",
        ));
    }
    Ok(directory)
}
