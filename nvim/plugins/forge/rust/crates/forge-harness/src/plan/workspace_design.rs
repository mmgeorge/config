use super::PlanSourceDrift;
use super::design::validate_relative_path;
use super::{DeclarationDesign, design::ValidatedDesign};
use crate::error::Result;
use crate::error::{Context, ensure};
use forge_plan::design::DesignSources;
use std::path::Path;

/// Validate captured designs against the effective workspace configuration on a read-only worker.
pub(crate) trait WorkspaceDesign: Sized {
    fn open(workspace: &Path) -> Result<Self>;
    fn open_draft(workspace: &Path) -> Result<Self>;
    fn check_workspace(&self, workspace: &Path) -> Result<()>;
    fn workspace_drift(&self, workspace: &Path) -> Result<PlanSourceDrift>;
    #[cfg(test)]
    async fn validated(&self, workspace: &Path, title: &str) -> Result<ValidatedDesign>;
    async fn validated_with_preferences(
        &self,
        workspace: &Path,
        title: &str,
        settings_root: Option<&Path>,
    ) -> Result<ValidatedDesign>;
    async fn validated_revision(
        self,
        workspace: &Path,
        title: &str,
        settings_root: &Path,
    ) -> Result<ValidatedDesign>;
}
impl WorkspaceDesign for DeclarationDesign {
    /// Start a filesystem draft with an empty overview for the planner to author.
    fn open_draft(workspace: &Path) -> Result<Self> {
        let mut design = Self::open(workspace)?;
        design
            .artifact_text
            .insert(super::PlanArtifact::Overview.path().into(), String::new());
        Ok(design)
    }

    /// Initialize plan settings without discovering or extracting workspace files.
    fn open(workspace: &Path) -> Result<Self> {
        let mut design = Self::default();
        match std::fs::read_to_string(workspace.join(".forge.json")) {
            Ok(config) => {
                #[derive(serde::Deserialize)]
                struct WorkspaceOptions {
                    #[serde(default, deserialize_with = "width")]
                    declaration_line_width: Option<usize>,
                }
                fn width<'de, D: serde::Deserializer<'de>>(
                    input: D,
                ) -> Result<Option<usize>, D::Error> {
                    <usize as serde::Deserialize>::deserialize(input)
                        .map(Some)
                        .map_err(|_| {
                            serde::de::Error::custom(
                                ".forge.json declaration_line_width must be an integer",
                            )
                        })
                }
                let options: WorkspaceOptions =
                    serde_json::from_str(&config).context("decode .forge.json")?;
                if let Some(width) = options.declaration_line_width {
                    design.line_width = width;
                }
            }
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
            Err(error) => return Err(error).context("read .forge.json"),
        }
        design.validate()?;
        Ok(design)
    }

    /// Reject submission against changed workspace sources or newly occupied destinations.
    fn check_workspace(&self, workspace: &Path) -> Result<()> {
        self.workspace_drift(workspace)?
            .require_fresh()
            .map_err(crate::HarnessError::from)
    }

    /// Inspect captures and destinations in the current workspace.
    fn workspace_drift(&self, workspace: &Path) -> Result<PlanSourceDrift> {
        self.baseline_drift("workspace", |path| {
            Ok(plan_workspace_source(workspace, path)?.map(String::into_bytes))
        })
    }

    /// Validate one submission using only captured declaration evidence.
    #[cfg(test)]
    async fn validated(&self, workspace: &Path, title: &str) -> Result<ValidatedDesign> {
        self.validated_with_preferences(workspace, title, None)
            .await
    }

    /// Validate a submission with the workspace's effective check catalog.
    async fn validated_with_preferences(
        &self,
        workspace: &Path,
        title: &str,
        settings_root: Option<&Path>,
    ) -> Result<ValidatedDesign> {
        resolve_submission(self.clone(), workspace, title, true, settings_root).await
    }
    /// Validate a new target without replacing the immutable pre-execution baseline.
    ///
    /// The authored artifacts are parsed here, the only path from their text into `document`,
    /// and their diagnostics join the declaration diagnostics in one rejection. Declarations
    /// keep the agent's layout; only presentation formats them. A proposed file whose structure
    /// does not parse reports its line together with the artifact problems, because reference
    /// rules need the complete structure.
    async fn validated_revision(
        self,
        workspace: &Path,
        title: &str,
        settings_root: &Path,
    ) -> Result<ValidatedDesign> {
        resolve_submission(self, workspace, title, false, Some(settings_root)).await
    }
}
/// Process one captured design, checking workspace identity for pre-execution submissions.
async fn resolve_submission(
    design: DeclarationDesign,
    workspace: &Path,
    title: &str,
    check_workspace: bool,
    settings_root: Option<&Path>,
) -> Result<ValidatedDesign> {
    let deadline = super::resolution_deadline::ResolutionDeadline::current();

    let root = workspace.to_owned();
    let settings_root = settings_root.map(Path::to_owned);
    let title = title.to_owned();
    let mut validated = deadline
        .process(move || -> Result<_> {
            if check_workspace {
                design.check_workspace(&root)?;
            }
            Ok(
                design.resolve_declarations(&root, &title, &PlanWorkspace(&root), || {
                    match settings_root.as_deref() {
                        Some(settings) => {
                            crate::checks::load_effective(&root, settings).map_err(|source| {
                                forge_plan::PlanError::CheckSettings(Box::new(source))
                            })
                        }
                        None => forge_checks::ConfigSnapshot::load(&root).map_err(Into::into),
                    }
                })?,
            )
        })
        .await?;
    let preview = deadline
        .wait(crate::checks::preview_plan(workspace, validated.design()))
        .await?;
    validated.install_preview(preview)?;
    deadline.remaining()?;
    Ok(validated)
}

pub(crate) struct PlanWorkspace<'root>(pub &'root Path);

impl DesignSources for PlanWorkspace<'_> {
    fn source(&self, path: &str) -> forge_plan::error::Result<Option<String>> {
        plan_workspace_source(self.0, path)
    }

    fn vacant(&self, path: &str) -> bool {
        std::fs::symlink_metadata(self.0.join(path))
            .is_err_and(|error| error.kind() == std::io::ErrorKind::NotFound)
    }
}
/// Read workspace source after validating its path and regular-file identity.
pub fn workspace_source(workspace: &Path, path: &str) -> Result<Option<String>> {
    validate_relative_path(path)?;
    let target = workspace.join(path);
    let metadata = match std::fs::symlink_metadata(&target) {
        Ok(metadata) => metadata,
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(None),
        Err(error) => return Err(error).with_context(|| format!("inspect {path}")),
    };
    ensure!(
        metadata.is_file() && !metadata.file_type().is_symlink(),
        "{path}: source is not a regular file"
    );
    ensure!(
        std::fs::canonicalize(&target)?.starts_with(std::fs::canonicalize(workspace)?),
        "{path}: source escapes workspace"
    );
    let source = std::fs::read_to_string(&target).with_context(|| format!("read {path}"))?;
    Ok(Some(source))
}

/// Read a design source using forge-plan's error type so its source chain survives resolution.
fn plan_workspace_source(
    workspace: &Path,
    path: &str,
) -> forge_plan::error::Result<Option<String>> {
    forge_plan::design::validate_relative_path(path)?;
    let target = workspace.join(path);
    let metadata = match std::fs::symlink_metadata(&target) {
        Ok(metadata) => metadata,
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(None),
        Err(error) => return Err(error.into()),
    };
    if !metadata.is_file() || metadata.file_type().is_symlink() {
        return Err(forge_plan::PlanError::Rejected(format!(
            "{path}: source is not a regular file"
        )));
    }
    if !std::fs::canonicalize(&target)?.starts_with(std::fs::canonicalize(workspace)?) {
        return Err(forge_plan::PlanError::Rejected(format!(
            "{path}: source escapes workspace"
        )));
    }
    Ok(Some(std::fs::read_to_string(target)?))
}

pub fn validate_workspace_references(
    document: &super::PlanDocument,
    workspace: &Path,
) -> Result<()> {
    forge_plan::validate_workspace_references(document, |path| {
        std::fs::read_to_string(workspace.join(path))
    })
    .map_err(crate::error::HarnessError::from)
}
