use super::request::SdkRequest;
use anyhow::{Context, Result, ensure};
use forge_provider_api::catalog::InstructionSource as CatalogSource;
use github_copilot_sdk::rpc::{InstructionSource, SessionUpdateOptionsParams};
use serde::Deserialize;
use std::collections::BTreeSet;
use std::io::ErrorKind;
use std::path::{Component, Path, PathBuf};

/// Additional instruction roots for Copilot discovery.
#[derive(Default)]
pub(super) struct CopilotConfig {
    instruction_directories: Option<Vec<PathBuf>>,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct WorkspaceConfig {
    providers: Providers,
}

#[derive(Default, Deserialize)]
#[serde(default)]
struct Providers {
    copilot: CopilotConfigSource,
}

#[derive(Default, Deserialize)]
#[serde(default, deny_unknown_fields)]
struct CopilotConfigSource {
    instructions: InstructionConfigSource,
}

#[derive(Default, Deserialize)]
#[serde(default, deny_unknown_fields)]
struct InstructionConfigSource {
    include: Option<Vec<PathBuf>>,
}

impl CopilotConfig {
    /// Load additional roots relative to the real config location.
    pub(super) async fn load(workspace: &Path) -> Result<Self> {
        let path = workspace.join(".forge/config.toml");
        let resolved = match tokio::fs::canonicalize(&path).await {
            Ok(path) => dunce::simplified(&path).to_path_buf(),
            Err(error) if error.kind() == ErrorKind::NotFound => return Ok(Self::default()),
            Err(error) => return Err(error).with_context(|| format!("resolve {}", path.display())),
        };
        let text = tokio::fs::read_to_string(&resolved)
            .await
            .with_context(|| format!("read {}", resolved.display()))?;
        let config: WorkspaceConfig =
            toml::from_str(&text).with_context(|| format!("parse {}", resolved.display()))?;
        let directory = resolved
            .parent()
            .context("workspace config has no parent")?;
        let instruction_directories = config
            .providers
            .copilot
            .instructions
            .include
            .map(|entries| {
                entries
                    .into_iter()
                    .map(|entry| {
                        let path = directory.join(entry);
                        let resolved = dunce::canonicalize(&path).with_context(|| {
                            format!("resolve Copilot instruction directory {}", path.display())
                        })?;
                        ensure!(
                            resolved.is_dir(),
                            "Copilot instruction include is not a directory: {}",
                            path.display()
                        );
                        Ok(resolved)
                    })
                    .collect::<Result<Vec<_>>>()
            })
            .transpose()?;
        Ok(Self {
            instruction_directories,
        })
    }

    /// Get the optional native directory override.
    pub(super) fn instruction_directories(&self) -> Option<&[PathBuf]> {
        self.instruction_directories.as_deref()
    }
}

/// Resolve native source paths without exposing instruction contents.
pub(super) fn catalog(workspace: &Path, sources: Vec<InstructionSource>) -> Vec<CatalogSource> {
    let workspace = dunce::canonicalize(workspace).unwrap_or_else(|_| workspace.to_owned());
    let mut rows: Vec<_> = sources
        .into_iter()
        .filter_map(|source| {
            if source.source_path.is_empty() {
                return None;
            }
            let path = Path::new(&source.source_path);
            let absolute = if path.is_absolute() {
                dunce::simplified(path).to_owned()
            } else if path
                .components()
                .all(|part| matches!(part, Component::Normal(_) | Component::CurDir))
            {
                workspace.join(path)
            } else {
                dunce::canonicalize(workspace.join(path)).ok()?
            };
            let absolute = dunce::canonicalize(&absolute).unwrap_or(absolute);
            let display = absolute.strip_prefix(&workspace).unwrap_or(&absolute);
            Some(CatalogSource {
                id: source.id,
                path: absolute.to_string_lossy().into_owned(),
                display_path: display.to_string_lossy().replace('\\', "/"),
                excluded: false,
            })
        })
        .collect();
    rows.sort_by(|left, right| left.display_path.cmp(&right.display_path));
    rows
}

/// Apply saved source paths before the binding can send a prompt.
pub(super) async fn apply_exclusions(
    workspace: &Path,
    session: &github_copilot_sdk::session::Session,
    excluded_paths: &BTreeSet<String>,
    resumed: bool,
) -> Result<BTreeSet<String>> {
    if excluded_paths.is_empty() && !resumed {
        return Ok(BTreeSet::new());
    }
    let rpc = session.rpc();
    let ids: BTreeSet<_> = if excluded_paths.is_empty() {
        BTreeSet::new()
    } else {
        let instructions = rpc.instructions();
        let sources = super::operation::wait(
            instructions
                .get_sources()
                .trace_request("session.instructions.getSources"),
        )
        .await?
        .context("list Copilot instruction sources for workspace exclusions")?;
        catalog(workspace, sources.sources)
            .into_iter()
            .filter(|row| excluded_paths.contains(&row.path))
            .map(|row| row.id)
            .collect()
    };
    super::operation::check()?;
    let options = rpc.options();
    let response = super::operation::wait(
        options
            .update(SessionUpdateOptionsParams {
                disabled_instruction_sources: Some(ids.iter().cloned().collect()),
                ..Default::default()
            })
            .trace_request("session.options.update"),
    )
    .await?
    .context("set Copilot workspace instruction exclusions")?;
    ensure!(
        response.success,
        "Copilot rejected workspace instruction exclusions"
    );
    Ok(ids)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Reject a file as an include root without treating it as an exclusion exception.
    #[tokio::test]
    async fn workspace_instruction_options_reject_file_includes() -> Result<()> {
        let workspace = tempfile::tempdir()?;
        let directory = workspace.path().join(".forge");
        std::fs::create_dir(&directory)?;
        std::fs::write(directory.join("rules.instructions.md"), "# Rules\n")?;
        std::fs::write(
            directory.join("config.toml"),
            "[providers.copilot.instructions]\ninclude = [\"rules.instructions.md\"]\n",
        )?;
        let result = CopilotConfig::load(workspace.path()).await;
        assert!(
            result
                .err()
                .is_some_and(|error| error.to_string().contains("is not a directory"))
        );
        Ok(())
    }
}
