use std::{
    collections::{BTreeMap, BTreeSet},
    path::{Path, PathBuf},
};

use crate::error::{Context, Result, ensure};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

use super::{
    CheckCategory, CheckOperation,
    adapter::{AdapterConfig, AdapterError, CargoOptions, CargoTarget, RustFormatOptions, RustNextestOptions},
};

pub use forge_protocol::checks::{CaseAddress, FileSelection, FilterSelection, Invocation, Operation, Selector};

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

/// Advertise the arguments that a selector accepts for one operation.
#[derive(Clone, Debug, Serialize)]
pub struct SelectorCapability<'a> {
    #[serde(rename = "type")]
    pub selector: SelectorType,
    pub fields: Vec<&'a str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub description: Option<&'a str>,
}

impl<'a> SelectorCapability<'a> {
    /// Describe literal test-name matching for both builtin test runners.
    fn test_filter(field: &'a str) -> Self {
        Self {
            selector: SelectorType::Filter,
            fields: vec![field],
            description: Some(
                "Match fully qualified test names by case-sensitive literal substring. Run the union once. Every filter must match an eligible test. Does not match file paths.",
            ),
        }
    }

    fn new(selector: SelectorType, fields: Vec<&'a str>) -> Self {
        Self {
            selector,
            fields,
            description: None,
        }
    }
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
    #[serde(skip_serializing_if = "Option::is_none")]
    cargo: Option<SavedCargoOptions>,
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
    /// Serialize a group through collection. Rust builds, checks, Clippy and nextest
    /// default to the Cargo target queue during compilation.
    serial_group: Option<String>,
    directory: Option<String>,
    #[serde(default)]
    before: Vec<BeforeCommand>,
    #[serde(rename = "ignore", default)]
    #[schemars(skip)]
    _legacy_ignore: Option<serde::de::IgnoredAny>,
    command: Option<Command>,
    builtin: Option<Builtin>,
    cargo: Option<SavedCargoOptions>,
}

/// Preserve omitted flags so the builtin and configured package can supply scope defaults.
#[derive(Clone, Debug, Default, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
struct SavedCargoOptions {
    #[serde(skip_serializing_if = "Option::is_none")]
    cargo_profile: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    locked: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    package: Option<String>,
    /// Fixed workspace member names, including for rust-format.
    #[serde(skip_serializing_if = "Option::is_none")]
    packages: Option<Vec<String>>,
    /// Workspace members to omit from Cargo compilation.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    exclude: Vec<String>,
    /// Target groups instead of bin or all_targets.
    #[serde(skip_serializing_if = "Option::is_none")]
    targets: Option<Vec<CargoTarget>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    bin: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    workspace: Option<bool>,
    #[serde(default)]
    all_targets: bool,
    #[serde(default)]
    deny_warnings: bool,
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
pub enum Builtin {
    RustBuild,
    RustCheck,
    RustClippy,
    RustFormat,
    RustNextest,
    Vitest,
}

impl Builtin {
    /// Get the builtins available in the saved check schema.
    pub const ALL: [Self; 6] = [
        Self::RustBuild,
        Self::RustCheck,
        Self::RustClippy,
        Self::RustFormat,
        Self::RustNextest,
        Self::Vitest,
    ];

    /// Get the adapter configuration retained in check evidence.
    fn adapter_config(self, saved: Option<SavedCargoOptions>) -> AdapterConfig {
        let saved = saved.unwrap_or_default();
        let options = |saved: SavedCargoOptions| {
            let defaults = CargoOptions::default();
            CargoOptions {
                cargo_profile: saved.cargo_profile.unwrap_or(defaults.cargo_profile),
                locked: saved.locked.unwrap_or(defaults.locked),
                workspace: saved
                    .workspace
                    .unwrap_or(self != Self::RustBuild && saved.package.is_none() && saved.packages.is_none()),
                package: saved.package,
                packages: saved.packages,
                exclude: saved.exclude,
                targets: saved.targets,
                bin: saved.bin,
                all_targets: saved.all_targets,
                deny_warnings: saved.deny_warnings,
            }
        };
        match self {
            Self::RustBuild => AdapterConfig::RustBuild(options(saved)),
            Self::RustCheck => AdapterConfig::RustCheck(options(saved)),
            Self::RustClippy => AdapterConfig::RustClippy(options(saved)),
            Self::RustFormat => AdapterConfig::RustFormat(RustFormatOptions::new(saved.packages)),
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
pub enum Command {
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
pub struct Mappings {
    pub select: Vec<Mapping>,
}

#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Mapping {
    #[serde(rename = "type")]
    pub selector: SelectorType,
    /// Meaning of the filter string for this check, required for filter mappings.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub description: Option<String>,
    pub argv: Vec<String>,
}

/// Distinguish an unsupported historical configuration from a malformed new one.
#[derive(Debug, thiserror::Error)]
#[error(
    "checks_format_outdated: Recreate \"checks\" in .forge/checks.json as a list of command or builtin definitions."
)]
pub struct OutdatedChecksFormat;

impl TryFrom<RawDefinition> for Definition {
    type Error = crate::CheckError;

    fn try_from(raw: RawDefinition) -> Result<Self> {
        let RawDefinition {
            name,
            serial_group,
            directory,
            before,
            _legacy_ignore: _,
            cargo,
            command,
            builtin,
        } = raw;
        nonblank(&name, "check name")?;
        if let Some(group) = &serial_group {
            nonblank(group, "serial group")?;
            ensure!(
                group.trim() == group,
                "serial group has surrounding whitespace"
            );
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
                crate::error::bail!("{name}: declare exactly one of command or builtin");
            }
        };
        ensure!(
            cargo.is_none()
                || matches!(
                    builtin,
                    Some(Builtin::RustBuild | Builtin::RustCheck | Builtin::RustClippy | Builtin::RustFormat)
                ),
            "{name}: cargo options require rust-build, rust-check, rust-clippy or rust-format"
        );
        if builtin == Some(Builtin::RustFormat) && let Some(options) = &cargo {
            ensure!(
                options.cargo_profile.is_none() && options.locked.is_none()
                    && options.workspace.is_none() && options.package.is_none()
                    && options.bin.is_none() && options.exclude.is_empty()
                    && options.targets.is_none() && !options.all_targets && !options.deny_warnings,
                "{name}: rust-format accepts only cargo.packages"
            );
        }
        let definition = Self {
            name,
            serial_group,
            directory,
            before,
            cargo,
            backend,
        };
        if definition.cargo.is_some() {
            definition
                .cargo_config(&Selector::All)
                .with_context(|| definition.name.clone())?;
        }
        Ok(definition)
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
pub fn definitions(document: &super::config::CheckDocument) -> Result<Vec<Definition>> {
    let entries = document.checks.entries()?;
    validate_definitions(entries)?;
    Ok(entries.to_vec())
}

pub fn validate_definitions(entries: &[Definition]) -> Result<()> {
    let mut names = BTreeSet::new();
    for definition in entries {
        ensure!(
            names.insert(definition.name()),
            "duplicate check name: {}",
            definition.name()
        );
    }
    Ok(())
}

/// Validate tool input and bind explicit scopes inside the approved repository.
pub trait ScopeBinding {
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
            Self::File(_) => SelectorType::File,
            Self::Package { .. } => SelectorType::Package,
            Self::Case(_) => SelectorType::Case,
            Self::Filter(_) => SelectorType::Filter,
        }
    }

    /// Validate caller values without inspecting tool-specific inventories.
    fn validate(&self) -> Result<()> {
        match self {
            Self::All => Ok(()),
            Self::File(files) => {
                ensure!(!files.values().is_empty(), "paths must not be empty");
                let mut seen = BTreeSet::new();
                for path in files.values() {
                    let relative = super::config::relative_path(path)?;
                    ensure!(seen.insert(relative), "duplicate path: {path}");
                }
                Ok(())
            }
            Self::Package { package } => nonblank(package, "package"),
            Self::Filter(filters) => {
                ensure!(!filters.values().is_empty(), "filters must not be empty");
                filters.values().iter().try_for_each(|value| nonblank(value, "filter"))
            }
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
            Self::File(FileSelection::Single { path }) => {
                BTreeMap::from([("{path}", vec![path.as_str()])])
            }
            Self::File(FileSelection::Multiple { paths }) => {
                BTreeMap::from([("{paths}", paths.iter().map(String::as_str).collect())])
            }
            Self::Package { package } => BTreeMap::from([("{package}", vec![package.as_str()])]),
            Self::Filter(FilterSelection::Single { filter }) => {
                BTreeMap::from([("{filter}", vec![filter.as_str()])])
            }
            Self::Filter(FilterSelection::Multiple { filters }) => {
                BTreeMap::from([("{filters}", filters.iter().map(String::as_str).collect())])
            }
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
            Self::Filter(_) | Self::File(_) | Self::Case(CaseAddress::InFile { .. }) => {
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
    /// A build command that accepts only the whole-workspace selector.
    pub fn build(name: impl Into<String>, argv: Vec<String>) -> Result<Self> {
        Self::for_command(
            name,
            Command::Build {
                run: Mappings {
                    select: vec![Mapping {
                        selector: SelectorType::All,
                        description: None,
                        argv,
                    }],
                },
            },
        )
    }

    /// Validate the selector contracts before publishing a named command.
    pub fn for_command(name: impl Into<String>, command: Command) -> Result<Self> {
        Self::try_from(RawDefinition {
            name: name.into(),
            serial_group: None,
            directory: None,
            before: Vec::new(),
            _legacy_ignore: None,
            builtin: None,
            cargo: None,
            command: Some(command),
        })
    }

    /// Create a builtin with the same defaults and validation as a project definition.
    pub fn for_builtin(name: impl Into<String>, builtin: Builtin) -> Result<Self> {
        Self::try_from(RawDefinition {
            name: name.into(),
            serial_group: None,
            directory: None,
            before: Vec::new(),
            _legacy_ignore: None,
            command: None,
            cargo: None,
            builtin: Some(builtin),
        })
    }

    /// Iterate over validated setup steps in authored order.
    pub fn before(&self) -> impl ExactSizeIterator<Item = (&[String], &str)> {
        self.before.iter().map(|step| {
            (
                step.argv.as_slice(),
                step.directory.as_deref().unwrap_or("."),
            )
        })
    }

    /// Get the configured group or the builtin's default for scheduling and discovery.
    pub fn serial_group(&self) -> Option<&str> {
        self.serial_group.as_deref().or(match self.builtin() {
            Some(Builtin::Vitest | Builtin::RustFormat) | None => None,
            Some(
                Builtin::RustBuild | Builtin::RustCheck | Builtin::RustClippy | Builtin::RustNextest,
            ) => Some("cargo"),
        })
    }

    /// Identify a nextest run whose default Cargo reservation ends after compilation.
    pub fn shares_test_workers(&self) -> bool {
        self.serial_group.is_none() && self.builtin() == Some(Builtin::RustNextest)
    }

    /// Show the exact configured template without resolving paths or starting an executable.
    pub fn template(&self, invocation: &Invocation) -> Result<String> {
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
            } => Ok(super::adapter::VITEST_COMMAND.into()),
            Backend::Builtin { .. } => {
                let config = self.cargo_config(&invocation.select)?;
                if let AdapterConfig::RustClippy(options) = &config {
                    return Ok(options.display("clippy", invocation.operation));
                }
                if let (AdapterConfig::RustFormat(_), Selector::File(files)) = (&config, &invocation.select) {
                    let mut args = vec!["--skip-children".into()];
                    args.extend_from_slice(files.values());
                    return Ok(super::invocation::display("rustfmt", &args));
                }
                Ok(config.display())
            }
        }
    }

    /// Get the check's configuration identity.
    pub fn name(&self) -> &str {
        &self.name
    }

    /// Get the configured working directory relative to the repository.
    pub fn directory(&self) -> &str {
        self.directory.as_deref().unwrap_or(".")
    }

    /// Get the builtin selected by this definition, if any.
    pub fn builtin(&self) -> Option<Builtin> {
        match &self.backend {
            Backend::Command { .. } => None,
            Backend::Builtin { builtin } => Some(*builtin),
        }
    }

    /// Get the category declared by the command or supplied by the builtin.
    pub fn category(&self) -> CheckCategory {
        match &self.backend {
            Backend::Command { command } => command.category(),
            Backend::Builtin { builtin } => match builtin {
                Builtin::RustBuild => CheckCategory::Build,
                Builtin::RustCheck => CheckCategory::TypeCheck,
                Builtin::RustClippy => CheckCategory::Lint,
                Builtin::RustFormat => CheckCategory::Format,
                Builtin::RustNextest | Builtin::Vitest => CheckCategory::Test,
            },
        }
    }

    /// Project the default operation into the supervisor's saved command metadata.
    pub fn supervisor_definition(&self) -> Result<super::CheckDefinition> {
        let directory = self.directory().to_owned();
        let runner = match self.builtin() {
            Some(builtin) => {
                super::CheckRunner::Adapter(builtin.adapter_config(self.cargo.clone()))
            }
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
                super::CheckRunner::Adapter(adapter) => adapter.scope(self.category()),
                super::CheckRunner::Command(_) => super::CheckScope::All,
            },
            directory,
            runner,
            depends_on: Vec::new(),
        })
    }

    /// Get the operation assumed by a check that has no source-changing intent.
    pub fn default_operation(&self) -> Operation {
        match self.category() {
            CheckCategory::Format | CheckCategory::Lint | CheckCategory::TypeCheck => {
                Operation::Check
            }
            CheckCategory::Test | CheckCategory::Build | CheckCategory::Custom => Operation::Run,
        }
    }

    /// Only an unrestricted workspace can be narrowed to an arbitrary package.
    fn accepts_package(&self) -> bool {
        let workspace_default = match self.builtin() {
            Some(Builtin::RustBuild) => false,
            Some(Builtin::RustCheck | Builtin::RustClippy) => true,
            _ => return false,
        };
        self.cargo.as_ref().map_or(workspace_default, |options| {
            options.workspace.unwrap_or(workspace_default)
                && options.package.is_none()
                && options.packages.is_none()
                && options.exclude.is_empty()
                && options.bin.is_none()
        })
    }

    /// Bind the selected package without widening a fixed target or retaining workspace mode.
    pub fn cargo_config(&self, select: &Selector) -> Result<AdapterConfig, AdapterError> {
        let Some(builtin @ (Builtin::RustBuild | Builtin::RustCheck | Builtin::RustClippy | Builtin::RustFormat)) =
            self.builtin()
        else {
            return Err(AdapterError::Unsupported("expected a Cargo builtin".into()));
        };
        let mut saved = self.cargo.clone().unwrap_or_default();
        match select {
            Selector::All => {}
            Selector::File(files) if builtin == Builtin::RustFormat
                && !files.values().is_empty()
                && files.values().iter().all(|path| path.ends_with(".rs")) => {}
            Selector::Package { package } if self.accepts_package() => {
                saved.workspace = Some(false);
                saved.package = Some(package.clone());
            }
            _ => {
                return Err(AdapterError::Unsupported(format!(
                    "{} does not support this selector",
                    self.name
                )));
            }
        }
        let config = builtin.adapter_config(Some(saved));
        config.validate(self.category())?;
        Ok(config)
    }

    /// Validate a requested invocation without enumerating test cases or launching its command.
    pub fn validate_invocation(&self, invocation: &Invocation) -> Result<()> {
        ensure!(self.name == invocation.check, "check identity changed");
        invocation.select.validate()?;
        match &self.backend {
            Backend::Command { command } => {
                let mapping = command.mapping(invocation)?;
                let expected = invocation.select.bindings();
                ensure!(
                    mapping.placeholders() == expected.keys().copied().collect(),
                    "{}: this selector must use the configured address fields",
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
                            Selector::File(_) | Selector::Case(CaseAddress::InFile { .. })
                        ),
                    "{}: rust-nextest supports run.all, run.package, run.filter, and run.case by exact IDs",
                    self.name
                );
                if !matches!(invocation.select, Selector::Filter(_)) {
                    invocation.select.nextest_selection()?;
                }
            }
            Backend::Builtin {
                builtin: Builtin::Vitest,
            } => {
                ensure!(
                    invocation.operation == Operation::Run,
                    "vitest requires run"
                );
                match &invocation.select {
                    Selector::All | Selector::File(_) | Selector::Filter(_) => {}
                    Selector::Case(CaseAddress::Ids { ids }) => {
                        super::adapter::vitest_cases(ids)?;
                    }
                    _ => {
                        crate::error::bail!("vitest supports run.all, run.file, run.filter and exact case IDs")
                    }
                }
            }
            Backend::Builtin { .. } => {
                ensure!(
                    self.capabilities().contains_key(&invocation.operation),
                    "{} does not support {:?}",
                    self.name,
                    invocation.operation
                );
                self.cargo_config(&invocation.select)?;
            }
        }
        Ok(())
    }

    /// Get the literal argv operation, or none for an admitted builtin invocation.
    pub fn bind(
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
    pub fn capabilities(&self) -> BTreeMap<Operation, Vec<SelectorCapability<'_>>> {
        use SelectorType::{All, Case, File, Package};
        let options = match &self.backend {
            Backend::Command { command } => {
                return command
                    .operations()
                    .map(|(operation, mappings)| {
                        let selectors = mappings
                            .select
                            .iter()
                            .map(|mapping| SelectorCapability {
                                selector: mapping.selector,
                                fields: mapping
                                    .placeholders()
                                    .into_iter()
                                    .map(|field| field.trim_matches(['{', '}']))
                                    .collect(),
                                description: mapping.description.as_deref(),
                            })
                            .collect();
                        (operation, selectors)
                    })
                    .collect();
            }
            Backend::Builtin {
                builtin: Builtin::RustFormat,
            } => vec![
                SelectorCapability::new(All, vec![]),
                SelectorCapability::new(File, vec!["path"]),
                SelectorCapability::new(File, vec!["paths"]),
            ],
            Backend::Builtin {
                builtin: Builtin::RustNextest,
            } => vec![
                SelectorCapability::new(All, vec![]),
                SelectorCapability::new(Package, vec!["package"]),
                SelectorCapability::new(Case, vec!["ids"]),
                SelectorCapability::test_filter("filter"),
                SelectorCapability::test_filter("filters"),
            ],
            Backend::Builtin {
                builtin: Builtin::Vitest,
            } => vec![
                SelectorCapability::new(All, vec![]),
                SelectorCapability::new(File, vec!["path"]),
                SelectorCapability::new(File, vec!["paths"]),
                SelectorCapability::new(Case, vec!["ids"]),
                SelectorCapability::test_filter("filter"),
                SelectorCapability::test_filter("filters"),
            ],
            Backend::Builtin { .. } => {
                let mut options = vec![SelectorCapability::new(All, vec![])];
                if self.accepts_package() {
                    options.push(SelectorCapability::new(Package, vec!["package"]));
                }
                options
            }
        };
        let mut operations = BTreeMap::new();
        if matches!(self.builtin(), Some(Builtin::RustClippy | Builtin::RustFormat)) {
            operations.insert(Operation::Fix, options.clone());
        }
        operations.insert(self.default_operation(), options);
        operations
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
pub fn confined(workspace: &Path, relative: &str, file: bool) -> Result<PathBuf> {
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
