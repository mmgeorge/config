use std::{
    collections::{BTreeMap, BTreeSet},
    path::{Path, PathBuf},
};

use anyhow::{Context, Result, ensure};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

use super::{CheckCategory, CheckOperation};

pub(super) mod execute;

pub use forge_protocol::checks::{CaseAddress, Invocation, Operation, Selector};

/// Identify supported selector shapes without requiring the caller to supply values.
#[derive(
    Clone, Copy, Debug, Deserialize, Eq, JsonSchema, Ord, PartialEq, PartialOrd, Serialize,
)]
#[serde(rename_all = "snake_case")]
pub enum SelectorType {
    All,
    File,
    Package,
    Case,
    Filter,
}

/// Own one check definition independently of the execution backend.
#[derive(Clone, Debug, Eq, JsonSchema, PartialEq, Serialize)]
#[schemars(with = "RawDefinition")]
pub struct Definition {
    name: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    serial_group: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    directory: Option<String>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    before: Vec<BeforeCommand>,
    #[serde(flatten)]
    backend: Backend,
}

/// Run literal argv in a workspace-relative directory before the selected backend.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
struct BeforeCommand {
    #[serde(skip_serializing_if = "Option::is_none")]
    directory: Option<String>,
    argv: Vec<String>,
}

#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(untagged, deny_unknown_fields)]
enum Backend {
    Command { command: Command },
    Builtin { builtin: Builtin },
}

#[derive(Clone, Debug, Deserialize, JsonSchema)]
#[serde(deny_unknown_fields)]
struct RawDefinition {
    name: String,
    /// Run one check at a time within this workspace group. Defaults to `cargo` for `rust-nextest`.
    serial_group: Option<String>,
    directory: Option<String>,
    #[serde(default)]
    before: Vec<BeforeCommand>,
    #[serde(rename = "ignore", default)]
    #[schemars(skip)]
    _legacy_ignore: Option<serde_json::Value>,
    command: Option<Command>,
    builtin: Option<Builtin>,
}

impl<'de> Deserialize<'de> for Definition {
    /// Decode a definition without discarding the selector error beneath its check name.
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        Self::try_from(RawDefinition::deserialize(deserializer)?)
            .map_err(|error| serde::de::Error::custom(format_args!("{error:#}")))
    }
}

/// Identify a builtin named in a saved check definition.
#[derive(Clone, Copy, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "kebab-case")]
pub(super) enum Builtin {
    RustNextest,
    Vitest,
}

impl Builtin {
    /// Get the builtins available in the saved check schema.
    pub(super) const ALL: [Self; 2] = [Self::RustNextest, Self::Vitest];

    /// Get the adapter configuration retained in check evidence.
    fn adapter_config(self) -> super::adapter::AdapterConfig {
        use super::adapter::{AdapterConfig, RustNextestOptions};
        match self {
            Self::RustNextest => AdapterConfig::RustNextest(RustNextestOptions {
                locked: true,
                ..RustNextestOptions::default()
            }),
            Self::Vitest => AdapterConfig::Vitest,
        }
    }
}

/// Define the operations appropriate to a command's category.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(tag = "type", rename_all = "snake_case", deny_unknown_fields)]
pub(super) enum Command {
    Format {
        check: Mappings,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        fix: Option<Mappings>,
    },
    Lint {
        check: Mappings,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        fix: Option<Mappings>,
    },
    Typecheck {
        check: Mappings,
    },
    Test {
        run: Mappings,
    },
    Build {
        run: Mappings,
    },
    Custom {
        run: Mappings,
    },
}

#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub(super) struct Mappings {
    select: Vec<Mapping>,
}

#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
struct Mapping {
    #[serde(rename = "type")]
    selector: SelectorType,
    /// Meaning of the filter string for this check, required for filter mappings.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    description: Option<String>,
    argv: Vec<String>,
}

/// Distinguish an unsupported historical configuration from a malformed new one.
#[derive(Debug, thiserror::Error)]
#[error(
    "checks_format_outdated: Recreate \"checks\" in .forge/checks.json as a list of command or builtin definitions."
)]
pub(super) struct OutdatedChecksFormat;

impl TryFrom<RawDefinition> for Definition {
    type Error = anyhow::Error;

    fn try_from(raw: RawDefinition) -> Result<Self> {
        let RawDefinition {
            name,
            serial_group,
            directory,
            before,
            _legacy_ignore: _,
            command,
            builtin,
        } = raw;
        nonblank(&name, "check name")?;
        if let Some(group) = &serial_group {
            nonblank(group, "serial group")?;
            ensure!(group.trim() == group, "serial group has surrounding whitespace");
        }
        if let Some(directory) = &directory {
            super::config::relative_path(directory)?;
        }
        for (index, step) in before.iter().enumerate() {
            step.validate()
                .with_context(|| format!("{name}: before step {}", index + 1))?;
        }
        let backend = match (command, builtin) {
            (Some(command), None) => {
                for (operation, mappings) in command.operations() {
                    mappings
                        .validate(command.category())
                        .with_context(|| format!("{name}: {operation:?}"))?;
                }
                Backend::Command { command }
            }
            (None, Some(builtin)) => Backend::Builtin { builtin },
            (Some(_), Some(_)) | (None, None) => {
                anyhow::bail!("{name}: declare exactly one of command or builtin");
            }
        };
        Ok(Self {
            name,
            serial_group,
            directory,
            before,
            backend,
        })
    }
}

impl BeforeCommand {
    /// Validate the executable and directory without resolving either at publication time.
    fn validate(&self) -> Result<()> {
        super::config::relative_path(self.directory.as_deref().unwrap_or("."))?;
        let program = self.argv.first().context("argv needs a fixed executable")?;
        nonblank(program, "executable")?;
        ensure!(
            self.argv.iter().all(|argument| !argument.contains('\0')),
            "argv contains NUL"
        );
        Ok(())
    }
}

/// Decode saved definitions without rewriting old or unsupported documents.
pub(super) fn definitions(document: &serde_json::Value) -> Result<Vec<Definition>> {
    let Some(value) = document.get("checks") else {
        return Ok(Vec::new());
    };
    if value.is_object() {
        return Err(OutdatedChecksFormat.into());
    }
    let entries = value.as_array().context("checks must be a list")?;
    let mut names = BTreeSet::new();
    entries
        .iter()
        .enumerate()
        .map(|(index, entry)| {
            let label = entry.get("name").and_then(serde_json::Value::as_str);
            let definition: Definition = serde_json::from_value(entry.clone())
                .with_context(|| format!("checks[{index}] ({label:?})"))?;
            ensure!(
                names.insert(definition.name.clone()),
                "duplicate check name: {}",
                definition.name
            );
            Ok(definition)
        })
        .collect()
}

/// Validate tool input and bind explicit scopes inside the approved repository.
pub(super) trait ScopeBinding {
    fn selector_type(&self) -> SelectorType;
    fn validate(&self) -> Result<()>;
    fn bindings(&self) -> BTreeMap<&'static str, Vec<&str>>;
    fn nextest_selection(
        &self,
    ) -> Result<super::adapter::TestSelection, super::adapter::AdapterError>;
}

impl ScopeBinding for Selector {
    /// Get the selector's scope independently of its argument values.
    fn selector_type(&self) -> SelectorType {
        match self {
            Self::All => SelectorType::All,
            Self::File { .. } => SelectorType::File,
            Self::Package { .. } => SelectorType::Package,
            Self::Case(_) => SelectorType::Case,
            Self::Filter { .. } => SelectorType::Filter,
        }
    }

    /// Validate caller values without inspecting tool-specific inventories.
    fn validate(&self) -> Result<()> {
        match self {
            Self::All => Ok(()),
            Self::File { path } => super::config::relative_path(path).map(drop),
            Self::Package { package } => nonblank(package, "package"),
            Self::Filter { filter } => nonblank(filter, "filter"),
            Self::Case(CaseAddress::Ids { ids }) => {
                ensure!(!ids.is_empty(), "case ids must not be empty");
                ids.iter().try_for_each(|id| nonblank(id, "case id"))
            }
            Self::Case(CaseAddress::InFile { path, name }) => {
                super::config::relative_path(path)?;
                nonblank(name, "case name")
            }
        }
    }

    fn bindings(&self) -> BTreeMap<&'static str, Vec<&str>> {
        match self {
            Self::All => BTreeMap::new(),
            Self::File { path } => BTreeMap::from([("{path}", vec![path.as_str()])]),
            Self::Package { package } => BTreeMap::from([("{package}", vec![package.as_str()])]),
            Self::Filter { filter } => BTreeMap::from([("{filter}", vec![filter.as_str()])]),
            Self::Case(CaseAddress::Ids { ids }) => {
                BTreeMap::from([("{ids}", ids.iter().map(String::as_str).collect())])
            }
            Self::Case(CaseAddress::InFile { path, name }) => BTreeMap::from([
                ("{path}", vec![path.as_str()]),
                ("{name}", vec![name.as_str()]),
            ]),
        }
    }

    /// Translate the admitted builtin scope without passing an impact selection to nextest.
    fn nextest_selection(
        &self,
    ) -> Result<super::adapter::TestSelection, super::adapter::AdapterError> {
        use super::adapter::{AdapterError, TestItemId, TestSelection};
        let id = match self {
            Self::All => return Ok(TestSelection::default()),
            Self::Package { package } => format!("package:{package}"),
            Self::Case(CaseAddress::Ids { ids }) => {
                let mut selected = Vec::new();
                for id in ids {
                    if id.split_once(' ').is_none_or(|(binary, case)| {
                        binary.is_empty() || case.is_empty() || case.ends_with("::")
                    }) || id.starts_with("package:")
                    {
                        return Err(AdapterError::Selection(
                            "nextest case requires an exact binary-and-case ID".into(),
                        ));
                    }
                    selected.push(TestItemId::try_from(id.clone())?);
                }
                return Ok(TestSelection {
                    ids: selected,
                    affected: Vec::new(),
                });
            }
            Self::Filter { .. } | Self::File { .. } | Self::Case(CaseAddress::InFile { .. }) => {
                return Err(AdapterError::Selection(
                    "nextest does not support this selector".into(),
                ));
            }
        };
        Ok(TestSelection {
            ids: vec![TestItemId::try_from(id)?],
            affected: Vec::new(),
        })
    }
}

impl Definition {
    /// Get the configured group or the builtin's default for scheduling and discovery.
    pub(super) fn serial_group(&self) -> Option<&str> {
        self.serial_group.as_deref().or(match self.builtin() {
            Some(Builtin::RustNextest) => Some("cargo"),
            Some(Builtin::Vitest) | None => None,
        })
    }

    /// Show the exact configured template without resolving paths or starting an executable.
    pub(super) fn template(&self, invocation: &Invocation) -> Result<String> {
        self.validate_invocation(invocation)?;
        match &self.backend {
            Backend::Command { command } => {
                let argv = &command.mapping(invocation)?.argv;
                Ok(super::invocation::display(&argv[0], &argv[1..]))
            }
            Backend::Builtin {
                builtin: Builtin::RustNextest,
            } => Ok("rust-nextest".into()),
            Backend::Builtin {
                builtin: Builtin::Vitest,
            } => Ok(super::adapter::VitestAdapter::COMMAND.into()),
        }
    }

    /// Get the check's configuration identity.
    pub fn name(&self) -> &str {
        &self.name
    }

    /// Get the configured working directory relative to the repository.
    pub(super) fn directory(&self) -> &str {
        self.directory.as_deref().unwrap_or(".")
    }

    /// Get the builtin selected by this definition, if any.
    pub(super) fn builtin(&self) -> Option<Builtin> {
        match &self.backend {
            Backend::Command { .. } => None,
            Backend::Builtin { builtin } => Some(*builtin),
        }
    }

    /// Get the category declared by the command or supplied by the builtin.
    pub(super) fn category(&self) -> CheckCategory {
        match &self.backend {
            Backend::Command { command } => command.category(),
            Backend::Builtin { .. } => CheckCategory::Test,
        }
    }

    /// Project the default operation into the supervisor's saved command metadata.
    pub(super) fn supervisor_definition(&self) -> Result<super::CheckDefinition> {
        let directory = self.directory().to_owned();
        let runner = match self.builtin() {
            Some(builtin) => super::CheckRunner::Adapter(builtin.adapter_config()),
            None => super::CheckRunner::Command(
                self.bind(
                    Path::new("."),
                    &Invocation {
                        check: self.name.clone(),
                        operation: self.default_operation(),
                        select: Selector::All,
                    },
                )?
                .context("command definition has no argv")?,
            ),
        };
        Ok(super::CheckDefinition {
            id: self.name.clone(),
            name: self.name.clone(),
            category: self.category(),
            enabled: true,
            auto: false,
            area: directory.clone(),
            trigger: super::CheckTrigger::AnyChange,
            scope: match &runner {
                super::CheckRunner::Command(_) => super::CheckScope::All,
                super::CheckRunner::Adapter(_) => super::CheckScope::Tests,
            },
            directory,
            runner,
            depends_on: Vec::new(),
        })
    }

    /// Get the operation assumed by a check that has no source-changing intent.
    pub(crate) fn default_operation(&self) -> Operation {
        match self.category() {
            CheckCategory::Format | CheckCategory::Lint | CheckCategory::TypeCheck => {
                Operation::Check
            }
            CheckCategory::Test | CheckCategory::Build | CheckCategory::Custom => Operation::Run,
        }
    }

    /// Validate a requested invocation without enumerating test cases or launching its command.
    pub(crate) fn validate_invocation(&self, invocation: &Invocation) -> Result<()> {
        ensure!(self.name == invocation.check, "check identity changed");
        invocation.select.validate()?;
        match &self.backend {
            Backend::Command { command } => {
                let mapping = command.mapping(invocation)?;
                let expected = invocation.select.bindings();
                ensure!(
                    mapping.placeholders() == expected.keys().copied().collect(),
                    "{}: this case selector must use the configured address fields",
                    self.name
                );
            }
            Backend::Builtin {
                builtin: Builtin::RustNextest,
            } => {
                ensure!(
                    invocation.operation == Operation::Run
                        && !matches!(
                            invocation.select,
                            Selector::File { .. } | Selector::Case(CaseAddress::InFile { .. })
                        ),
                    "{}: rust-nextest supports run.all, run.package, run.filter, and run.case by exact IDs",
                    self.name
                );
                if !matches!(invocation.select, Selector::Filter { .. }) {
                    invocation.select.nextest_selection()?;
                }
            }
            Backend::Builtin {
                builtin: Builtin::Vitest,
            } => {
                ensure!(invocation.operation == Operation::Run, "vitest requires run");
                match &invocation.select {
                    Selector::All | Selector::File { .. } => {}
                    Selector::Case(CaseAddress::Ids { ids }) => {
                        super::adapter::VitestAdapter::cases(ids)?;
                    }
                    _ => anyhow::bail!("vitest supports run.all, run.file and exact case IDs"),
                }
            }
        }
        Ok(())
    }

    /// Get the literal argv operation, or none for an admitted builtin invocation.
    pub(super) fn bind(
        &self,
        workspace: &Path,
        invocation: &Invocation,
    ) -> Result<Option<CheckOperation>> {
        self.validate_invocation(invocation)?;
        let Backend::Command { command } = &self.backend else {
            return Ok(None);
        };
        let mapping = command.mapping(invocation)?;
        let bindings = invocation.select.bindings();
        let mut args = Vec::new();
        for arg in &mapping.argv[1..] {
            match bindings.get(arg.as_str()) {
                Some(path) if arg == "{path}" => {
                    args.push(
                        confined(workspace, path[0], true)?
                            .to_string_lossy()
                            .into_owned(),
                    );
                }
                Some(values) => args.extend(values.iter().map(|value| (*value).to_owned())),
                None => args.push(arg.clone()),
            }
        }
        Ok(Some(CheckOperation {
            prepare: invocation.operation == Operation::Fix,
            command: mapping.argv[0].clone(),
            args: Some(args),
            inputs: None,
        }))
    }

    /// Get the supported operations and scopes without starting a process.
    pub(super) fn capabilities(&self) -> serde_json::Value {
        use serde_json::json;
        match &self.backend {
            Backend::Command { command } => serde_json::to_value(
                command
                    .operations()
                    .map(|(operation, mappings)| {
                        (operation, mappings.select.iter().map(|mapping| {
                        let mut info = json!({"type":mapping.selector,"fields":mapping.placeholders().into_iter()
                            .map(|field| field.trim_matches(['{', '}'])).collect::<Vec<_>>()});
                        if let Some(description) = &mapping.description {
                            info["description"] = json!(description);
                        }
                        info
                    }).collect::<Vec<_>>())
                    })
                    .collect::<BTreeMap<_, _>>(),
            )
            .expect("capability table is serializable"),
            Backend::Builtin {
                builtin: Builtin::RustNextest,
            } => json!({
                "run":[{"type":"all","fields":[]},{"type":"package","fields":["package"]},{"type":"case","fields":["ids"]},
                {"type":"filter","fields":["filter"],"description":"Match fully qualified Rust test names by case-sensitive literal substring across test binaries. Example: checks::owner::. Does not match file paths."}]
            }),
            Backend::Builtin {
                builtin: Builtin::Vitest,
            } => json!({"run":[{"type":"all","fields":[]},{"type":"file","fields":["path"]},{"type":"case","fields":["ids"]}]}),
        }
    }
}

impl Command {
    fn category(&self) -> CheckCategory {
        match self {
            Self::Format { .. } => CheckCategory::Format,
            Self::Lint { .. } => CheckCategory::Lint,
            Self::Typecheck { .. } => CheckCategory::TypeCheck,
            Self::Test { .. } => CheckCategory::Test,
            Self::Build { .. } => CheckCategory::Build,
            Self::Custom { .. } => CheckCategory::Custom,
        }
    }

    fn operations(&self) -> impl Iterator<Item = (Operation, &Mappings)> {
        match self {
            Self::Format { check, fix } | Self::Lint { check, fix } => [
                Some((Operation::Check, check)),
                fix.as_ref().map(|fix| (Operation::Fix, fix)),
            ],
            Self::Typecheck { check } => [Some((Operation::Check, check)), None],
            Self::Test { run } | Self::Build { run } | Self::Custom { run } => {
                [Some((Operation::Run, run)), None]
            }
        }
        .into_iter()
        .flatten()
    }

    fn mapping(&self, invocation: &Invocation) -> Result<&Mapping> {
        self.operations()
            .find(|(operation, _)| invocation.operation == *operation)
            .and_then(|(_, mappings)| {
                mappings
                    .select
                    .iter()
                    .find(|mapping| mapping.selector == invocation.select.selector_type())
            })
            .with_context(|| {
                format!(
                    "{} does not support {:?}.{:?}",
                    invocation.check,
                    invocation.operation,
                    invocation.select.selector_type()
                )
            })
    }
}

impl Mappings {
    fn validate(&self, category: CheckCategory) -> Result<()> {
        let mut selectors = BTreeSet::new();
        for mapping in &self.select {
            ensure!(
                selectors.insert(mapping.selector),
                "duplicate {:?} selector",
                mapping.selector
            );
            ensure!(
                category == CheckCategory::Test
                    || !matches!(mapping.selector, SelectorType::Case | SelectorType::Filter),
                "case and filter require a test command"
            );
            mapping.validate()?;
        }
        ensure!(
            selectors.contains(&SelectorType::All),
            "missing all selector"
        );
        if matches!(category, CheckCategory::Format | CheckCategory::Test) {
            ensure!(
                selectors.contains(&SelectorType::File),
                "missing file selector"
            );
        }
        Ok(())
    }
}

impl Mapping {
    fn placeholders(&self) -> BTreeSet<&str> {
        self.argv
            .iter()
            .skip(1)
            .map(String::as_str)
            .filter(|arg| arg.starts_with('{') && arg.ends_with('}'))
            .collect()
    }

    fn validate(&self) -> Result<()> {
        let program = self.argv.first().context("argv needs a fixed executable")?;
        nonblank(program, "executable")?;
        ensure!(
            !program.contains(['{', '}']),
            "executable cannot use bindings"
        );
        ensure!(
            self.argv.iter().all(|arg| !arg.contains('\0')),
            "argv contains NUL"
        );
        let placeholders = self.placeholders();
        let supported = match self.selector {
            SelectorType::All => placeholders.is_empty(),
            SelectorType::File => placeholders == BTreeSet::from(["{path}"]),
            SelectorType::Package => placeholders == BTreeSet::from(["{package}"]),
            SelectorType::Filter => {
                nonblank(
                    self.description
                        .as_deref()
                        .context("filter requires a description of what it matches")?,
                    "filter description",
                )?;
                placeholders == BTreeSet::from(["{filter}"])
            }
            SelectorType::Case => {
                ensure!(
                    !placeholders.contains("{id}"),
                    "the single-ID case binding {{id}} was replaced by {{ids}}. Update the command to accept one argv element per exact case ID"
                );
                placeholders == BTreeSet::from(["{ids}"])
                    || placeholders == BTreeSet::from(["{path}", "{name}"])
            }
        };
        ensure!(
            supported,
            "invalid or missing bindings for {:?}: {placeholders:?}",
            self.selector
        );
        Ok(())
    }
}

fn nonblank(value: &str, field: &str) -> Result<()> {
    ensure!(
        !value.trim().is_empty() && !value.contains(['\0', '\n', '\r']),
        "invalid {field}"
    );
    Ok(())
}

/// Resolve an existing scoped path and reject symlinks escaping the repository.
pub(super) fn confined(workspace: &Path, relative: &str, file: bool) -> Result<PathBuf> {
    let root = dunce::canonicalize(workspace)?;
    let target = root.join(super::config::relative_path(relative)?);
    let resolved = dunce::canonicalize(&target).with_context(|| format!("resolve {relative}"))?;
    ensure!(
        resolved.starts_with(&root),
        "{relative} escapes the workspace"
    );
    ensure!(
        if file {
            resolved.is_file()
        } else {
            resolved.is_dir()
        },
        "wrong path type: {relative}"
    );
    if file {
        ensure!(
            resolved == target,
            "file selection cannot traverse a symbolic link"
        );
    }
    Ok(resolved)
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    /// Preserve the ordered setup recipe and reject invalid executables and directories.
    #[test]
    fn before_commands_round_trip_and_validate() -> Result<()> {
        let document = json!({
            "name": "core-vitest",
            "directory": "packages/core",
            "builtin": "vitest",
            "before": [
                {"directory": ".", "argv": ["pnpm", "turbo", "run", "@arcgis/core#build-test-deps"]},
                {"argv": ["pnpm", "verify", "literal argument"]}
            ]
        });
        let definition: Definition = serde_json::from_value(document.clone())?;
        assert_eq!(serde_json::to_value(definition)?, document);

        for invalid in [
            json!({"argv": []}),
            json!({"directory": "../outside", "argv": ["pnpm"]}),
            json!({"argv": ["pnpm", "\0"]}),
        ] {
            let mut invalid_document = document.clone();
            invalid_document["before"][0] = invalid;
            let error = serde_json::from_value::<Definition>(invalid_document).unwrap_err();
            assert!(error.to_string().contains("core-vitest: before step 1"));
        }
        Ok(())
    }

    /// Resolve the builtin default without writing it into the saved definition.
    #[test]
    fn serial_group_round_trips_for_commands_and_builtins() -> Result<()> {
        for (mut value, default_group) in [
            (json!({"name":"tests", "builtin":"rust-nextest"}), Some("cargo")),
            (json!({"name":"tests", "builtin":"vitest"}), None),
            (
                json!({"name":"build", "command":{"type":"build", "run":{"select":[
                    {"type":"all","argv":["cargo","build"]}
                ]}}}),
                None,
            ),
        ] {
            let definition: Definition = serde_json::from_value(value.clone())?;
            assert_eq!(definition.serial_group(), default_group);
            assert_eq!(serde_json::to_value(definition)?, value);

            value["serial_group"] = json!("custom");
            let definition: Definition = serde_json::from_value(value.clone())?;
            assert_eq!(definition.serial_group(), Some("custom"));
            assert_eq!(serde_json::to_value(definition)?, value);
            value["serial_group"] = json!(" ");
            assert!(serde_json::from_value::<Definition>(value).is_err());
        }
        Ok(())
    }

    /// Advertise only selectors the Vitest builtin will admit.
    #[test]
    fn vitest_accepts_all_file_and_exact_case_runs() -> Result<()> {
        let definition: Definition = serde_json::from_value(json!({
            "name": "core-vitest",
            "directory": "packages/core",
            "builtin": "vitest"
        }))?;
        let mut request = Invocation {
            check: "core-vitest".into(),
            operation: Operation::Run,
            select: Selector::All,
        };
        assert!(definition.validate_invocation(&request).is_ok());
        request.select = Selector::File {
            path: "packages/core/two words.spec.ts".into(),
        };
        assert!(definition.validate_invocation(&request).is_ok());
        request.select = Selector::Filter {
            filter: "case name".into(),
        };
        assert!(definition.validate_invocation(&request).is_err());
        request.select = Selector::Case(CaseAddress::Ids {
            ids: vec!["case:one".into(), "case:two".into()],
        });
        assert!(definition.validate_invocation(&request).is_ok());
        assert_eq!(
            definition.capabilities()["run"],
            json!([
                {"type":"all", "fields":[]},
                {"type":"file", "fields":["path"]},
                {"type":"case", "fields":["ids"]}
            ])
        );
        Ok(())
    }

    #[test]
    fn rejects_old_maps_and_distinguishes_empty_lists() -> Result<()> {
        let error = definitions(&json!({"checks":{}})).unwrap_err();
        assert!(error.is::<OutdatedChecksFormat>());
        assert!(definitions(&json!({"checks":[]}))?.is_empty());
        assert!(definitions(&json!({}))?.is_empty());
        Ok(())
    }

    #[test]
    fn case_addresses_and_format_operations_do_not_widen() -> Result<()> {
        let both = json!({"check":"tests","operation":"run","select":{
            "type":"case","id":"case-id","path":"test.rs","name":"case"
        }});
        assert!(serde_json::from_value::<Invocation>(both).is_err());
        let exact: Invocation = serde_json::from_value(json!({
            "check":"tests","operation":"run",
            "select":{"type":"case","path":"test.rs","name":"case"}
        }))?;
        assert!(matches!(
            exact.select,
            Selector::Case(CaseAddress::InFile { .. })
        ));
        let missing_file = json!({"checks":[{"name":"format","command":{"type":"format","check":{
            "select":[{"type":"all","argv":["formatter","--check"]}]
        }}}]});
        assert!(
            format!("{:#}", definitions(&missing_file).unwrap_err())
                .contains("missing file selector")
        );
        let command = json!({"checks":[{"name":"format","command":{"type":"format","check":{
            "select":[{"type":"all","argv":["formatter","--check"]},
                      {"type":"file","argv":["formatter","--check","{path}"]}]
        }}}]});
        let definition = definitions(&command)?.pop().unwrap();
        assert!(
            definition
                .validate_invocation(&Invocation {
                    check: "format".into(),
                    operation: Operation::Fix,
                    select: Selector::All,
                })
                .is_err()
        );
        Ok(())
    }

    #[test]
    fn checks_capabilities_and_keeps_paths_as_one_argument() -> Result<()> {
        let root = tempfile::tempdir()?;
        std::fs::write(root.path().join("two words"), "")?;
        let config = definitions(
            &json!({"checks":[{"name":"tests","command":{"type":"test","run":{
                "select":[{"type":"all","argv":["tool"]},{"type":"file","argv":["tool","--","{path}"]}]
            }}}]}),
        )?;
        let definition = &config[0];
        let mut request = Invocation {
            check: "tests".into(),
            operation: Operation::Run,
            select: Selector::File {
                path: "two words".into(),
            },
        };
        let operation = definition.bind(root.path(), &request)?.unwrap();
        let args = operation.args.unwrap();
        assert_eq!(args[0], "--");
        assert_eq!(Path::new(&args[1]).file_name().unwrap(), "two words");
        request.select = Selector::Case(CaseAddress::Ids {
            ids: vec!["unknown".into()],
        });
        assert!(definition.bind(root.path(), &request).is_err());
        Ok(())
    }

    #[test]
    fn case_ids_and_check_specific_filters_bind_literal_arguments() -> Result<()> {
        let declaration = json!({"checks":[{"name":"tests","command":{"type":"test","run":{
            "select":[{"type":"all","argv":["tool"]},{"type":"file","argv":["tool","{path}"]},
                      {"type":"case","argv":["tool","{ids}"]},
                      {"type":"filter","argv":["tool","--filter","{filter}"],"description":"Match spec paths."}]
        }}}]});
        let definition = definitions(&declaration)?.pop().unwrap();
        let info = definition.capabilities();
        assert_eq!(info["run"][3]["description"], "Match spec paths.");
        let args = |select| -> Result<_> {
            let request =
                serde_json::from_value(json!({"check":"tests","operation":"run","select":select}))?;
            Ok(definition
                .bind(Path::new("."), &request)?
                .unwrap()
                .args
                .unwrap())
        };
        assert_eq!(
            args(json!({"type":"case","ids":["a test","b"]}))?,
            ["a test", "b"]
        );
        assert_eq!(
            args(json!({"type":"filter","filter":"some path"}))?,
            ["--filter", "some path"]
        );
        assert!(args(json!({"type":"case","ids":[]})).is_err());
        assert!(args(json!({"type":"filter","filter":"  "})).is_err());
        let mut missing = declaration;
        missing["checks"][0]["command"]["run"]["select"][3]
            .as_object_mut()
            .unwrap()
            .remove("description");
        assert!(definitions(&missing).is_err());
        Ok(())
    }
}
