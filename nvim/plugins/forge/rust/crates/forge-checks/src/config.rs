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

#[derive(Clone, Copy, Debug, Eq, JsonSchema, PartialEq, Serialize)]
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

impl<'de> Deserialize<'de> for CheckCategory {
    /// Decode the category without silently retaining the removed `check` spelling.
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let name = String::deserialize(deserializer)?;
        match name.as_str() {
            "typecheck" => Ok(Self::TypeCheck),
            "test" => Ok(Self::Test),
            "format" => Ok(Self::Format),
            "lint" => Ok(Self::Lint),
            "build" => Ok(Self::Build),
            "custom" => Ok(Self::Custom),
            "check" => Err(serde::de::Error::custom(
                "category `check` was renamed to `typecheck`; choose an adapter from check_definition_list, or use `custom` for a plain command",
            )),
            _ => Err(serde::de::Error::unknown_variant(
                &name,
                &["typecheck", "test", "format", "lint", "build", "custom"],
            )),
        }
    }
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

#[derive(Clone, Copy, Debug, Default, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
/// Selects project-wide or task-derived coverage without changing command text.
pub enum CheckScope {
    #[default]
    All,
    Paths,
    Tests,
}

impl<'de> Deserialize<'de> for CheckScope {
    /// Reject removed scope spellings without silently changing persisted selection policy.
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        match String::deserialize(deserializer)?.as_str() {
            "all" => Ok(Self::All),
            "paths" => Ok(Self::Paths),
            "tests" => Ok(Self::Tests),
            "changed_files" => Err(serde::de::Error::custom(
                "scope `changed_files` was removed; use `paths` for path/custom checks or `tests` for test adapters",
            )),
            "changed_cases" | "new_cases" => Err(serde::de::Error::custom(
                "planned-case scopes were removed; use `tests` and select Planned or Whole suite in plan review",
            )),
            value => Err(serde::de::Error::unknown_variant(
                value,
                &["all", "paths", "tests"],
            )),
        }
    }
}

impl CheckScope {
    /// Get whether a category accepts this default selection policy.
    pub fn supports(self, category: CheckCategory) -> bool {
        match self {
            Self::All => true,
            Self::Paths => category != CheckCategory::Test,
            Self::Tests => category == CheckCategory::Test,
        }
    }
}

#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
/// Supplies shell source or a direct executable with resolved argument bindings.
pub struct CheckOperation {
    /// Permit this custom command to change source before verification runs.
    pub prepare: bool,
    /// Shell source when args is absent, otherwise an executable name or path.
    pub command: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    /// Direct arguments. Bound values remain individual arguments, never shell source.
    pub args: Option<Vec<String>>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    /// Named arguments declared by this check, with no runner-specific semantics.
    pub inputs: Option<super::CheckInputMap>,
}

impl CheckOperation {
    /// Derive the custom command's source contract from its configured preparation policy.
    pub fn purpose(&self) -> super::CheckPurpose {
        if self.prepare {
            super::CheckPurpose::Prepare
        } else {
            super::CheckPurpose::Verify
        }
    }

    /// Renders the complete configured invocation for review and permission matching.
    pub fn display(&self) -> String {
        self.args.as_ref().map_or_else(
            || self.command.clone(),
            |args| super::invocation::display(&self.command, args),
        )
    }
}

#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
/// Defines one named suite and the selection contracts implemented by its commands.
pub struct CheckDefinition {
    pub id: String,
    pub name: String,
    pub category: CheckCategory,
    pub enabled: bool,
    #[serde(default = "automatic_default")]
    /// Selects this check automatically when its trigger matches.
    pub auto: bool,
    /// Functional area shown in check selection and review surfaces.
    pub area: String,
    /// Changes that automatically select this check, independent of its scope.
    pub trigger: super::CheckTrigger,
    #[serde(default)]
    pub scope: CheckScope,
    #[serde(default = "root_directory")]
    pub directory: String,
    pub runner: CheckRunner,
    #[serde(default)]
    pub depends_on: Vec<String>,
}

impl CheckDefinition {
    fn matches_preferences(&self, retained: &Self, overrides: &super::CheckOverrides) -> bool {
        let Self {
            id,
            name,
            category,
            enabled,
            auto,
            area,
            trigger,
            scope,
            directory,
            runner,
            depends_on,
        } = self;
        id == &retained.id
            && name == &retained.name
            && *category == retained.category
            && *enabled == retained.enabled
            && *overrides.auto.get(id).unwrap_or(auto) == retained.auto
            && area == &retained.area
            && trigger == &retained.trigger
            && *overrides.scopes.get(id).unwrap_or(scope) == retained.scope
            && directory == &retained.directory
            && runner == &retained.runner
            && depends_on == &retained.depends_on
    }
}

/// Keep command-only checks separate from structured category adapters.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum CheckRunner {
    Command(CheckOperation),
    Adapter(super::adapter::AdapterConfig),
}

impl CheckRunner {
    /// Get a command, if this check uses the command contract.
    pub fn command(&self) -> Option<&CheckOperation> {
        match self {
            Self::Command(command) => Some(command),
            Self::Adapter(_) => None,
        }
    }

    /// Get the configured invocation without resolving task-specific inputs.
    pub fn display(&self) -> String {
        match self {
            Self::Command(command) => command.display(),
            Self::Adapter(adapter) => adapter.display(),
        }
    }
}

fn root_directory() -> String {
    ".".into()
}

fn automatic_default() -> bool {
    true
}

/// Owns explicit project configuration, including an intentionally empty definition list.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq)]
#[serde(try_from = "BTreeMap<String, super::spec::Check>")]
#[schemars(with = "BTreeMap<String, super::spec::Check>")]
pub struct CheckConfig {
    pub version: u32,
    pub definitions: Vec<CheckDefinition>,
}

impl CheckConfig {
    /// Resolve a planned test's target to the test check it names.
    ///
    /// A target matches a test check's ID, or else its label, ignoring case, when exactly one
    /// check matches. The error explains the mismatch and lists every valid target.
    pub fn test_target(&self, target: &str) -> Result<&CheckDefinition, String> {
        let tests = || {
            self.definitions
                .iter()
                .filter(|definition| definition.category == super::CheckCategory::Test)
        };
        let by_id = tests()
            .filter(|definition| definition.id.eq_ignore_ascii_case(target))
            .collect::<Vec<_>>();
        let matches = if by_id.is_empty() {
            tests()
                .filter(|definition| definition.name.to_lowercase() == target.to_lowercase())
                .collect()
        } else {
            by_id
        };
        let valid = || {
            let listed = tests()
                .map(|definition| format!("`{}` ({})", definition.id, definition.name))
                .collect::<Vec<_>>();
            if listed.is_empty() {
                "no test check is configured".to_owned()
            } else {
                format!("valid targets are {}", listed.join(", "))
            }
        };
        match matches.as_slice() {
            [definition] => Ok(definition),
            [] => Err(format!(
                "the target names no configured test check; {}",
                valid()
            )),
            _ => Err(format!(
                "the target matches several test checks; name one by its ID; {}",
                valid()
            )),
        }
    }

    /// Reject unknown plan selections; execution admission applies live task enablement.
    pub fn validate_selection(&self, ids: &[String]) -> Result<()> {
        for id in ids {
            self.definitions
                .iter()
                .find(|definition| &definition.id == id)
                .with_context(|| format!("unknown planned check: {id}"))?;
        }
        Ok(())
    }

    /// Rejects unsupported scopes, duplicate identities, and missing or cyclic prerequisites.
    pub fn validate(&self) -> Result<()> {
        ensure!(
            self.version == 2,
            "unsupported checks configuration version"
        );
        let mut identities = BTreeSet::new();
        for definition in &self.definitions {
            ensure!(
                !definition.area.trim().is_empty() && !definition.area.contains(['\0', '\n', '\r']),
                "invalid check area"
            );
            definition.trigger.validate()?;
            ensure!(
                !definition.id.is_empty()
                    && definition
                        .id
                        .bytes()
                        .all(|byte| byte.is_ascii_alphanumeric()
                            || matches!(byte, b'-' | b'_' | b'.')),
                "invalid check id: {}",
                definition.id
            );
            ensure!(
                identities.insert(&definition.id),
                "duplicate check id: {}",
                definition.id
            );
            ensure!(!definition.name.trim().is_empty(), "invalid check name");
            relative_path(&definition.directory)?;
            if let Some(operation) = definition.runner.command() {
                ensure!(
                    !operation.command.trim().is_empty()
                        && !operation.command.contains(['\0', '\r', '\n']),
                    "invalid command for {}",
                    definition.id
                );
                super::invocation::validate(operation)?;
            }
            if let CheckRunner::Adapter(adapter) = &definition.runner {
                ensure!(
                    definition.category != CheckCategory::Custom,
                    "{}: category `custom` requires a plain command, not an adapter; use a contract category from check_definition_list",
                    definition.id
                );
                adapter.validate(definition.category).map_err(|error| {
                    let message = format!(
                        "{}: invalid adapter: {error}; see check_definition_list",
                        definition.id
                    );
                    crate::CheckError::from(error).context(message)
                })?;
            }
            ensure!(
                definition.scope.supports(definition.category),
                "{}: scope is incompatible with its check category",
                definition.id
            );
        }
        self.order()?;
        Ok(())
    }

    /// Orders the catalog by preparation, category priority, and explicit prerequisites.
    ///
    /// Check IDs break priority ties. Missing or cyclic prerequisites are errors.
    pub fn order(&self) -> Result<Vec<usize>> {
        self.order_preparing(
            &self
                .definitions
                .iter()
                .filter(|definition| {
                    definition
                        .runner
                        .command()
                        .is_some_and(|operation| operation.prepare)
                })
                .map(|definition| definition.id.clone())
                .collect(),
        )
    }

    /// Order this run's preparation commands and their prerequisites before unrelated verification.
    ///
    /// Include unselected catalog entries without promoting their preparation prerequisites.
    /// Explicit dependencies precede category priority. Missing or cyclic prerequisites are errors.
    pub fn order_preparing(&self, preparing: &BTreeSet<String>) -> Result<Vec<usize>> {
        // Promote preparation prerequisites so unrelated verification cannot precede source edits.
        let mut preparation: BTreeSet<_> = preparing.iter().map(String::as_str).collect();
        let mut pending: Vec<_> = preparation.iter().copied().collect();
        while let Some(id) = pending.pop() {
            let definition = self
                .definitions
                .iter()
                .find(|definition| definition.id == id)
                .with_context(|| format!("missing check prerequisite: {id}"))?;
            for dependency in &definition.depends_on {
                if preparation.insert(dependency.as_str()) {
                    pending.push(dependency.as_str());
                }
            }
        }
        let mut ordered = Vec::new();
        let mut completed = BTreeSet::new();
        // Apply category priority only after each check's prerequisites have been ordered.
        while ordered.len() < self.definitions.len() {
            let next = self
                .definitions
                .iter()
                .enumerate()
                .filter(|(_, definition)| {
                    !completed.contains(definition.id.as_str())
                        && definition
                            .depends_on
                            .iter()
                            .all(|id| completed.contains(id.as_str()))
                })
                .min_by_key(|(_, definition)| {
                    let category = definition.category.priority();
                    (
                        !preparation.contains(definition.id.as_str()),
                        category,
                        definition.id.as_str(),
                    )
                });
            let Some((index, definition)) = next else {
                crate::error::bail!("checks has missing or cyclic prerequisites");
            };
            completed.insert(definition.id.as_str());
            ordered.push(index);
        }
        Ok(ordered)
    }
}

#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
/// Captures exact configuration and managed helper identities used by a check run.
pub struct ConfigSnapshot {
    pub digest: String,
    pub config: CheckConfig,
    pub helper_digest: BTreeMap<String, String>,
    /// Current explicit definitions as authored, independent of the supervisor's projection.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub explicit: Option<Vec<super::explicit::Definition>>,
}

impl ConfigSnapshot {
    /// Compare a retained snapshot with the effective task selection preferences.
    pub fn matches_preferences(&self, retained: &Self, overrides: &super::CheckOverrides) -> bool {
        if overrides.auto.is_empty() && overrides.scopes.is_empty() {
            return self == retained;
        }
        let Self {
            digest,
            config:
                CheckConfig {
                    version,
                    definitions,
                },
            helper_digest,
            explicit,
        } = self;
        digest == &retained.digest
            && helper_digest == &retained.helper_digest
            && explicit == &retained.explicit
            && *version == retained.config.version
            && definitions.len() == retained.config.definitions.len()
            && definitions
                .iter()
                .zip(&retained.config.definitions)
                .all(|(definition, retained)| definition.matches_preferences(retained, overrides))
    }

    /// Reads saved configuration without inventing defaults or requiring a Git repository.
    pub fn load(workspace: &Path) -> Result<Self> {
        let document = read_document(workspace)?;
        Self::from_definitions(workspace, &super::explicit::definitions(&document)?)
    }

    /// Filter selection without changing the authored configuration identity.
    pub fn exclude_checks(&mut self, ignored: &BTreeSet<String>) {
        self.config
            .definitions
            .retain(|definition| !ignored.contains(&definition.id));
        if let Some(explicit) = &mut self.explicit {
            explicit.retain(|definition| !ignored.contains(definition.name()));
        }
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

    /// Build a catalog with no managed helper files and no workspace discovery.
    pub fn in_memory(definitions: &[super::explicit::Definition]) -> Result<Self> {
        // Individually validated definitions did not pass through the document loader.
        let mut names = BTreeSet::new();
        for definition in definitions {
            ensure!(
                names.insert(definition.name()),
                "duplicate check name: {}",
                definition.name()
            );
        }
        Self::capture(definitions, || Ok(BTreeMap::new()))
    }

    fn capture(
        definitions: &[super::explicit::Definition],
        read_helpers: impl FnOnce() -> Result<BTreeMap<String, String>>,
    ) -> Result<Self> {
        let explicit = definitions.to_vec();
        let mut definitions: Vec<_> = explicit
            .iter()
            .map(super::explicit::Definition::supervisor_definition)
            .collect::<Result<_>>()?;
        // The persisted supervisor catalog is keyed by name. Keep the authored list order in `explicit`.
        definitions.sort_by(|left, right| left.id.cmp(&right.id));
        let config = CheckConfig {
            version: 2,
            definitions,
        };
        let helper_digest = read_helpers()?;
        let digest = digest_serialized(&(&explicit, &helper_digest))?;
        Ok(Self {
            digest,
            config,
            helper_digest,
            explicit: Some(explicit),
        })
    }
}

/// The editable document contains only supported definitions. Its revision covers the source
/// before decoding drops obsolete fields, so a concurrent edit still invalidates an approval.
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
    Obsolete,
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
            Self::Obsolete => Err(super::explicit::OutdatedChecksFormat.into()),
            Self::Invalid(diagnostic) => crate::error::bail!("{diagnostic}"),
        }
    }

    fn decode(checks: &serde_json::value::RawValue) -> Self {
        #[derive(Deserialize)]
        struct Label {
            name: String,
        }
        let Ok(entries) = serde_json::from_str::<Vec<&serde_json::value::RawValue>>(checks.get())
        else {
            return if serde_json::from_str::<BTreeMap<String, serde::de::IgnoredAny>>(checks.get())
                .is_ok()
            {
                Self::Obsolete
            } else {
                Self::Invalid("checks must be a list".into())
            };
        };
        let mut definitions = Vec::with_capacity(entries.len());
        for (index, entry) in entries.into_iter().enumerate() {
            match serde_json::from_str(entry.get()) {
                Ok(definition) => definitions.push(definition),
                Err(error) => {
                    let label = serde_json::from_str::<Label>(entry.get())
                        .ok()
                        .map(|label| label.name);
                    return Self::Invalid(format!("checks[{index}] ({label:?}): {error}"));
                }
            }
        }
        Self::List(definitions)
    }
}

/// Borrow only the legacy checks section. Explicit null must fail validation like other non-lists.
#[derive(Default, Deserialize, Serialize)]
struct CheckSource<'a> {
    #[serde(
        borrow,
        default,
        deserialize_with = "present_checks",
        skip_serializing_if = "Option::is_none"
    )]
    checks: Option<&'a serde_json::value::RawValue>,
}

fn present_checks<'de, D: serde::Deserializer<'de>>(
    input: D,
) -> Result<Option<&'de serde_json::value::RawValue>, D::Error> {
    <&serde_json::value::RawValue>::deserialize(input).map(Some)
}

/// Load the dedicated checks document, or project just the legacy checks when it is absent.
///
/// Invalid or unreadable files fail instead of enabling a fallback.
pub fn read_document(workspace: &Path) -> Result<CheckDocument> {
    let directory = checks_directory(workspace)?;
    read_document_at(workspace, &directory)
}

/// Load checks from a selected configuration directory, falling back to workspace settings.
pub fn read_document_at(workspace: &Path, directory: &Path) -> Result<CheckDocument> {
    if let Some(bytes) = read_source(directory, "checks.toml")? {
        let table: toml::Table = toml::from_str(std::str::from_utf8(&bytes)?)
            .context("invalid .forge/checks.toml")?;
        // Keep the same per-definition validation and diagnostics for both formats.
        let encoded = serde_json::to_vec(&table)?;
        let source: CheckSource = serde_json::from_slice(&encoded)?;
        return Ok(CheckDocument {
            source_revision: digest(&bytes),
            checks: source.checks.map_or(SavedChecks::Missing, SavedChecks::decode),
        });
    }
    let dedicated = read_json_document(directory, "checks.json")
        .with_context(|| format!("load {CHECK_CONFIG_PATH}"))?;
    let legacy = if dedicated.is_none() {
        read_json_document(workspace, ".forge.json")?
    } else {
        None
    };
    let source = dedicated
        .as_deref()
        .or(legacy.as_deref())
        .map(serde_json::from_slice::<CheckSource>)
        .transpose()?
        .unwrap_or_default();
    let source_revision = match dedicated.as_ref() {
        Some(bytes) => digest(bytes),
        None => digest_serialized(&source)?,
    };
    Ok(CheckDocument {
        source_revision,
        checks: source
            .checks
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

/// Read a JSON object from a regular file, treating only a missing file as absent.
fn read_json_document(workspace: &Path, relative: &str) -> Result<Option<Vec<u8>>> {
    let Some(source) = read_source(workspace, relative)? else {
        return Ok(None);
    };
    serde_json::from_slice::<BTreeMap<String, serde::de::IgnoredAny>>(&source)
        .with_context(|| format!("invalid {relative}: must contain an object"))?;
    Ok(Some(source))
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
pub fn relative_path(path: &str) -> Result<PathBuf> {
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

/// Classify one admitted command as verification or source preparation.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum CheckPurpose {
    /// Certify unchanged inputs after successful execution.
    #[default]
    Verify,
    /// Permit source edits and retain the resulting inputs for later verification.
    Prepare,
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
/// Separates command completion from interruption and execution prerequisites.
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
    Stale,
    Stopped,
}

#[derive(Clone, Debug, Default, Deserialize, Eq, schemars::JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
/// Retains user-selected check states independently of the project configuration.
pub struct CheckOverrides {
    #[serde(default)]
    pub enabled: BTreeMap<String, bool>,
    #[serde(default)]
    /// Task-local automatic selection preferences.
    pub auto: BTreeMap<String, bool>,
    #[serde(default)]
    pub scopes: BTreeMap<String, super::CheckScope>,
}

/// Freeze the configuration and task settings used to admit one discovery operation.
#[derive(
    Clone, Debug, serde::Deserialize, Eq, schemars::JsonSchema, PartialEq, serde::Serialize,
)]
pub struct DiscoveryInputs {
    pub snapshot: ConfigSnapshot,
    pub task_id: Option<String>,
    pub overrides: super::CheckOverrides,
}
