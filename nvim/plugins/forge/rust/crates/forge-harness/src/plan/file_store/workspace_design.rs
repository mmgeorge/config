use super::PlanSourceDrift;
use super::design::validate_relative_path;
use super::{DeclarationDesign, design::ValidatedDesign};
use crate::error::Result;
use crate::error::{Context, ensure};
use std::path::Path;

/// Validate captured designs against the effective workspace configuration on a read-only worker.
pub(crate) trait WorkspaceDesign: Sized {
    fn open(workspace: &Path) -> Result<Self>;
    fn open_draft(workspace: &Path) -> Result<Self>;
    fn check_workspace(&self, workspace: &Path) -> Result<()>;
    fn workspace_drift(&self, workspace: &Path) -> Result<PlanSourceDrift>;
    #[cfg(test)]
    async fn validated(&self, workspace: &Path) -> Result<ValidatedDesign>;
    async fn validated_with_preferences(
        &self,
        workspace: &Path,
        settings_root: Option<&Path>,
    ) -> Result<ValidatedDesign>;
    async fn validated_revision(
        self,
        workspace: &Path,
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
        let path = workspace.join(".forge/config.toml");
        if let Some(width) =
            forge_history::config_file::section::<Option<usize>>(&path, "declaration_line_width")?
        {
            design.line_width = width;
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
            Ok(workspace_source(workspace, path)?.map(String::into_bytes))
        })
    }

    /// Validate one submission using only captured declaration evidence.
    #[cfg(test)]
    async fn validated(&self, workspace: &Path) -> Result<ValidatedDesign> {
        self.validated_with_preferences(workspace, None).await
    }

    /// Validate a submission with the workspace's effective check catalog.
    async fn validated_with_preferences(
        &self,
        workspace: &Path,
        settings_root: Option<&Path>,
    ) -> Result<ValidatedDesign> {
        resolve_submission(self.clone(), workspace, true, settings_root).await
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
        settings_root: &Path,
    ) -> Result<ValidatedDesign> {
        resolve_submission(self, workspace, false, Some(settings_root)).await
    }
}
/// Process one captured design, checking workspace identity for pre-execution submissions.
async fn resolve_submission(
    design: DeclarationDesign,
    workspace: &Path,
    check_workspace: bool,
    settings_root: Option<&Path>,
) -> Result<ValidatedDesign> {
    let deadline = super::resolution_deadline::ResolutionDeadline::current();

    let root = workspace.to_owned();
    let settings_root = settings_root.map(Path::to_owned);
    let mut validated = deadline
        .process(move || -> Result<_> {
            if check_workspace {
                design.check_workspace(&root)?;
            }
            let load_checks = || match settings_root.as_deref() {
                Some(settings) => crate::settings::checks::load_effective(&root, settings)
                    .map_err(|source| forge_plan::PlanError::CheckSettings(Box::new(source))),
                None => forge_checks::ConfigSnapshot::load(&root).map_err(Into::into),
            };
            Ok(design.resolve_declarations(&root, load_checks)?)
        })
        .await?;
    let preview = crate::plan::checks::preview_plan(validated.design())?;
    validated.set_check_preview(preview)?;
    deadline.remaining()?;
    Ok(validated)
}

/// Read workspace source after validating its path and regular-file identity.
pub(crate) fn workspace_source(workspace: &Path, path: &str) -> Result<Option<String>> {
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn draft_width_uses_only_workspace_toml() -> Result<()> {
        let workspace = tempfile::tempdir()?;
        let root = workspace.path();
        std::fs::write(
            root.join(".forge.json"),
            r#"{"declaration_line_width":110}"#,
        )?;
        let draft = DeclarationDesign::open_draft(root)?;
        assert_eq!(draft.line_width, DeclarationDesign::default().line_width);

        std::fs::create_dir(root.join(".forge"))?;
        let config = root.join(".forge/config.toml");
        std::fs::write(
            &config,
            "declaration_line_width = 100\n[settings]\nlogging = 'warn'\n",
        )?;
        assert_eq!(DeclarationDesign::open_draft(root)?.line_width, 100);
        std::fs::write(config, "declaration_line_width = 'wide'")?;
        assert!(DeclarationDesign::open_draft(root).is_err());
        Ok(())
    }
}
