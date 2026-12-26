use crate::error::{Context, Result, ensure};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use std::{
    collections::{BTreeMap, BTreeSet},
    io::ErrorKind,
    path::{Component, Path, PathBuf},
};

/// Workspace-relative path for check definitions.
pub const CHECK_CONFIG_PATH: &str = ".forge/checks.toml";

#[derive(Clone, Copy, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
/// Classifies check purpose independently of its runner or execution dependencies.
pub enum CheckCategory {
    Format,
    Lint,
    #[serde(rename = "typecheck")]
    TypeCheck,
    Test,
    Build,
    Custom,
}

impl CheckCategory {
    pub fn priority(self) -> u8 {
        match self {
            Self::TypeCheck => 0,
            Self::Test => 1,
            Self::Format => 2,
            Self::Lint => 3,
            Self::Build => 4,
            Self::Custom => 5,
        }
    }
}

#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
/// Captures exact configuration and managed helper identities used by a check run.
pub struct ConfigSnapshot {
    pub digest: String,
    /// Checks in the order the project lists them.
    pub definitions: Vec<super::explicit::Definition>,
    pub(crate) helper_digest: BTreeMap<String, String>,
}

impl ConfigSnapshot {
    /// Reads saved configuration without inventing defaults or requiring a Git repository.
    pub fn load(workspace: &Path) -> Result<Self> {
        let document = read_document(workspace)?;
        Self::from_definitions(workspace, &super::explicit::definitions(&document)?)
    }

    /// Filter selection without changing the authored configuration identity.
    pub fn exclude_checks(&mut self, ignored: &BTreeSet<String>) {
        self.definitions
            .retain(|definition| !ignored.contains(definition.name()));
    }

    /// Get the definition with this name.
    pub fn definition(&self, name: &str) -> Option<&super::explicit::Definition> {
        self.definitions
            .iter()
            .find(|definition| definition.name() == name)
    }

    /// Capture authored definitions and helper identities.
    pub fn from_definitions(
        workspace: &Path,
        definitions: &[super::explicit::Definition],
    ) -> Result<Self> {
        Self::capture(definitions, || {
            let mut helpers = BTreeMap::new();
            let directory = checks_directory(workspace)?;
            collect_helpers(&directory, &directory.join("checks"), &mut helpers)?;
            Ok(helpers)
        })
    }

    fn capture(
        definitions: &[super::explicit::Definition],
        read_helpers: impl FnOnce() -> Result<BTreeMap<String, String>>,
    ) -> Result<Self> {
        let helper_digest = read_helpers()?;
        Ok(Self {
            digest: digest_serialized(&(definitions, &helper_digest))?,
            definitions: definitions.to_vec(),
            helper_digest,
        })
    }
}

/// The editable document contains only check definitions. Its revision covers the entire source
/// so any concurrent edit invalidates an approval.
#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct CheckDocument {
    #[serde(skip)]
    pub source_revision: String,
    #[serde(skip_serializing_if = "SavedChecks::missing")]
    pub checks: SavedChecks,
}

#[derive(Clone, Debug, PartialEq, Serialize)]
#[serde(untagged)]
pub enum SavedChecks {
    List(Vec<super::explicit::Definition>),
    Missing,
    #[serde(skip)]
    Invalid(String),
}

impl SavedChecks {
    pub fn missing(&self) -> bool {
        matches!(self, Self::Missing)
    }

    pub fn entries(&self) -> Result<&[super::explicit::Definition]> {
        match self {
            Self::List(entries) => Ok(entries),
            Self::Missing => Ok(&[]),
            Self::Invalid(diagnostic) => crate::error::bail!("{diagnostic}"),
        }
    }

    fn decode(checks: toml::Value) -> Self {
        let toml::Value::Array(entries) = checks else {
            return Self::Invalid("checks must be a list".into());
        };
        let mut definitions = Vec::with_capacity(entries.len());
        for (index, entry) in entries.into_iter().enumerate() {
            let label = entry
                .get("name")
                .and_then(toml::Value::as_str)
                .map(str::to_owned);
            match entry.try_into() {
                Ok(definition) => definitions.push(definition),
                Err(error) => {
                    return Self::Invalid(format!("checks[{index}] ({label:?}): {error}"));
                }
            }
        }
        Self::List(definitions)
    }
}

/// Load the workspace's dedicated checks document.
pub fn read_document(workspace: &Path) -> Result<CheckDocument> {
    read_document_at(&checks_directory(workspace)?)
}

/// Load checks from a selected configuration directory.
pub fn read_document_at(directory: &Path) -> Result<CheckDocument> {
    let Some(bytes) = read_source(directory, "checks.toml")? else {
        return Ok(CheckDocument {
            // Keep the absence revision distinct from every valid TOML document.
            source_revision: digest(b"{}"),
            checks: SavedChecks::Missing,
        });
    };
    let mut table: toml::Table =
        toml::from_str(std::str::from_utf8(&bytes)?).context("invalid .forge/checks.toml")?;
    Ok(CheckDocument {
        source_revision: digest(&bytes),
        checks: table
            .remove("checks")
            .map_or(SavedChecks::Missing, SavedChecks::decode),
    })
}

/// Resolve the top-level `.forge` directory for reads without accepting links below it.
pub fn checks_directory(workspace: &Path) -> Result<PathBuf> {
    let directory = workspace.join(".forge");
    match std::fs::symlink_metadata(&directory) {
        Ok(metadata) if metadata.file_type().is_symlink() => {
            let target = directory
                .canonicalize()
                .context("resolve linked .forge directory")?;
            ensure!(
                std::fs::metadata(&target)?.is_dir(),
                "linked .forge must point to a directory"
            );
            Ok(target)
        }
        Ok(metadata) => {
            ensure!(metadata.is_dir(), ".forge must be a directory");
            Ok(directory)
        }
        Err(error) if error.kind() == ErrorKind::NotFound => Ok(directory),
        Err(error) => Err(error).context("inspect .forge directory"),
    }
}

/// Validate a managed helper name and resolve it beneath the selected configuration directory.
pub fn helper_destination(directory: &Path, name: &str) -> Result<PathBuf> {
    let relative = relative_path(name)?;
    ensure!(
        name.starts_with(".forge/checks/")
            && relative
                .extension()
                .is_some_and(|extension| extension == "nu"),
        "helpers must be Nushell files under .forge/checks/"
    );
    let destination = directory.join(relative.strip_prefix(".forge")?);
    reject_links(directory, &destination)?;
    Ok(destination)
}

fn read_source(workspace: &Path, relative: &str) -> Result<Option<Vec<u8>>> {
    let path = workspace.join(relative);
    reject_links(workspace, &path)?;
    let metadata = match std::fs::symlink_metadata(&path) {
        Ok(metadata) => metadata,
        Err(error) if error.kind() == ErrorKind::NotFound => return Ok(None),
        Err(error) => return Err(error).with_context(|| format!("inspect {relative}")),
    };
    ensure!(metadata.is_file(), "{relative} must be a regular file");
    let source = std::fs::read(&path).with_context(|| format!("read {relative}"))?;
    Ok(Some(source))
}

/// Rejects absolute and parent-relative paths before joining a project directory.
pub(crate) fn relative_path(path: &str) -> Result<PathBuf> {
    ensure!(
        !path.is_empty() && !path.contains(['\0', '\\', ':']),
        "path must use project-relative forward slashes"
    );
    let path = PathBuf::from(path);
    ensure!(
        !path.is_absolute()
            && path
                .components()
                .all(|part| matches!(part, Component::Normal(_) | Component::CurDir)),
        "path must stay within the project"
    );
    Ok(path)
}

fn collect_helpers(
    config_directory: &Path,
    directory: &Path,
    result: &mut BTreeMap<String, String>,
) -> Result<()> {
    reject_links(config_directory, directory)?;
    if !directory.exists() {
        return Ok(());
    }
    ensure!(
        !std::fs::symlink_metadata(directory)?
            .file_type()
            .is_symlink(),
        "checks helper directory cannot be a symlink"
    );
    for entry in std::fs::read_dir(directory)? {
        let entry = entry?;
        let kind = entry.file_type()?;
        ensure!(!kind.is_symlink(), "checks helpers cannot be symlinks");
        if kind.is_dir() {
            collect_helpers(config_directory, &entry.path(), result)?;
        } else if kind.is_file() {
            let source = std::fs::read(entry.path())?;
            result.insert(
                format!(
                    ".forge/{}",
                    entry
                        .path()
                        .strip_prefix(config_directory)?
                        .to_string_lossy()
                        .replace('\\', "/")
                ),
                digest(&source),
            );
        }
    }
    Ok(())
}

/// Rejects linked components before reading or publishing managed project configuration.
pub fn reject_links(workspace: &Path, destination: &Path) -> Result<()> {
    let relative = destination
        .strip_prefix(workspace)
        .context("configuration path escapes the project")?;
    let mut current = workspace.to_path_buf();
    for component in relative.components() {
        current.push(component);
        match std::fs::symlink_metadata(&current) {
            Ok(metadata) => ensure!(
                !metadata.file_type().is_symlink(),
                "managed checks paths cannot contain symlinks"
            ),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => break,
            Err(error) => return Err(error.into()),
        }
    }
    Ok(())
}

/// Hash the compact JSON representation directly to preserve existing identities.
fn digest_serialized(value: &impl serde::Serialize) -> serde_json::Result<String> {
    use sha2::{Digest, Sha256};
    let mut digest = Sha256::new();
    serde_json::to_writer(&mut digest, value)?;
    Ok(hex::encode(digest.finalize()))
}

fn digest(content: &[u8]) -> String {
    use sha2::{Digest, Sha256};
    hex::encode(Sha256::digest(content))
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
/// Record a command's execution state.
pub enum CheckState {
    Pending,
    Running,
    Passed,
    Failed,
    Blocked,
    Interrupted,
    Skipped,
    ConfigurationError,
    ExecutionError,
}
