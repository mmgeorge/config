//! Validate category contracts and selectors before admission.

use crate::{CheckCategory, targets::BuildArguments};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

/// Maximum time without an observation before a runner reports inactivity.
pub const INACTIVITY_LIMIT: std::time::Duration = std::time::Duration::from_secs(300);

/// Describe a rejected adapter request or event stream.
#[derive(Debug, thiserror::Error)]
pub enum AdapterError {
    /// An adapter cannot implement the requested operation.
    #[error("adapter operation is not supported: {0}")]
    Unsupported(String),
    /// An adapter violated its category contract.
    #[error("adapter protocol error: {0}")]
    Protocol(String),
    /// An adapter protocol error with its parser or validator cause retained.
    #[error("adapter protocol error: {message}: {source}")]
    ProtocolSource {
        message: String,
        #[source]
        source: Box<dyn std::error::Error + Send + Sync>,
    },
    /// An underlying library or worker failed while an adapter was processing a request.
    #[error("{context}: {source}")]
    Source {
        context: String,
        #[source]
        source: Box<dyn std::error::Error + Send + Sync>,
    },
    /// Preserve independent cleanup failure alongside the operation that required cleanup.
    #[error("{primary}; additional cleanup failure: {secondary}")]
    Combined {
        #[source]
        primary: Box<Self>,
        secondary: Box<Self>,
    },
    /// An authored test selection cannot be resolved unambiguously.
    #[error("test selection could not be resolved: {0}")]
    Selection(String),
    /// A test selection failed validation with its typed cause retained.
    #[error("test selection could not be resolved: {message}: {source}")]
    SelectionSource {
        message: String,
        #[source]
        source: Box<dyn std::error::Error + Send + Sync>,
    },
    /// An owned runner could not be launched.
    #[error("launch adapter process: {0}")]
    Launch(#[source] std::io::Error),
    /// A required executable could not start; preserve its cause and installation guidance.
    #[error("launch {tool}: {source}; install with `{install}`")]
    ToolLaunch {
        tool: &'static str,
        install: &'static str,
        #[source]
        source: std::io::Error,
    },
    /// A native invocation failed with retained diagnostic output.
    #[error("{command} failed (exit {code:?}):\n{stderr}")]
    Command {
        command: String,
        code: Option<i32>,
        stderr: String,
    },
    /// Structured output could not be retained in the command directory.
    #[error("retain adapter output: {0}")]
    Storage(#[source] std::io::Error),
    /// A running process failed during communication or collection.
    #[error("adapter process: {0}")]
    Process(#[source] std::io::Error),
    /// A supervised command exceeded the owner's absolute deadline.
    #[error("adapter command exceeded its execution deadline")]
    Timeout,
    /// No check output or progress arrived before the inactivity deadline.
    #[error(
        "critical timeout: check produced no output or progress for {seconds} seconds",
        seconds = INACTIVITY_LIMIT.as_secs()
    )]
    InactivityTimeout,
    /// The owner cancelled execution.
    #[error("adapter run cancelled")]
    Cancelled,
}

impl AdapterError {
    /// Retain an underlying source while adding stable operation context.
    pub fn source(
        context: impl Into<String>,
        source: impl std::error::Error + Send + Sync + 'static,
    ) -> Self {
        Self::Source {
            context: context.into(),
            source: Box::new(source),
        }
    }

    /// Retain a parser cause while preserving the protocol-error classification.
    pub fn protocol_source(
        message: impl Into<String>,
        source: impl std::error::Error + Send + Sync + 'static,
    ) -> Self {
        Self::ProtocolSource {
            message: message.into(),
            source: Box::new(source),
        }
    }

    /// Retain a selection validator failure while adding its operation context.
    pub fn selection_source(
        message: impl Into<String>,
        source: impl std::error::Error + Send + Sync + 'static,
    ) -> Self {
        Self::SelectionSource {
            message: message.into(),
            source: Box::new(source),
        }
    }

    /// Keep a cleanup failure available without replacing the operation failure.
    pub fn with_secondary(self, secondary: Self) -> Self {
        Self::Combined {
            primary: Box::new(self),
            secondary: Box::new(secondary),
        }
    }
}

/// Validate a literal executable and argument prefix before admitting an adapter.
fn validate_command(name: &str, command: &[String]) -> Result<(), AdapterError> {
    if command
        .first()
        .is_none_or(|program| program.trim().is_empty())
        || command.iter().any(|argument| argument.contains('\0'))
    {
        return Err(AdapterError::Protocol(format!(
            "{name} requires a nonempty executable and NUL-free arguments"
        )));
    }
    Ok(())
}

/// Identify an adapter-owned test item without exposing ID syntax to Harness.
#[derive(Clone, Debug, Deserialize, Eq, Hash, JsonSchema, Ord, PartialEq, PartialOrd)]
#[serde(try_from = "String")]
pub struct TestItemId(String);

impl TestItemId {
    /// Get the adapter's printable identifier for transport and display.
    pub fn as_str(&self) -> &str {
        &self.0
    }
}

impl TryFrom<String> for TestItemId {
    type Error = AdapterError;

    /// Validate identifiers at both construction and deserialization boundaries.
    fn try_from(value: String) -> Result<Self, Self::Error> {
        if value.is_empty() || value.len() > 1024 || value.chars().any(char::is_control) {
            return Err(AdapterError::Protocol(
                "test item ID must contain 1–1024 bytes without control characters".into(),
            ));
        }
        Ok(Self(value))
    }
}

impl From<TestItemId> for String {
    /// Transfer an identifier into its transport representation.
    fn from(value: TestItemId) -> Self {
        value.0
    }
}

impl Serialize for TestItemId {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_str(self.as_str())
    }
}
/// Select item subtrees and affected paths; empty lists explicitly select all.
#[derive(Clone, Debug, Default, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct TestSelection {
    #[serde(default)]
    pub ids: Vec<TestItemId>,
    #[serde(default)]
    pub affected: Vec<String>,
}

impl TestSelection {
    /// Determine whether the adapter request explicitly selects the whole suite.
    pub fn is_all(&self) -> bool {
        self.ids.is_empty() && self.affected.is_empty()
    }

    /// Validate paths before atomically sorting and deduplicating the selection.
    pub fn normalize(&mut self) -> Result<(), AdapterError> {
        for path in &self.affected {
            validate_path(path)?;
        }
        self.ids.sort();
        self.ids.dedup();
        self.affected.sort();
        self.affected.dedup();
        Ok(())
    }
}

/// Select paths for diagnostics and formatting; empty explicitly selects all.
#[derive(Clone, Debug, Default, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PathSelection {
    #[serde(default)]
    pub paths: Vec<String>,
}

impl PathSelection {
    /// Validate paths before atomically sorting and deduplicating the selection.
    pub fn normalize(&mut self) -> Result<(), AdapterError> {
        for path in &self.paths {
            validate_path(path)?;
        }
        self.paths.sort();
        self.paths.dedup();
        Ok(())
    }
}
/// Validate portable repository-relative paths at an adapter boundary.
pub fn validate_path(path: &str) -> Result<(), AdapterError> {
    if path.chars().any(char::is_control) {
        return Err(AdapterError::Protocol(
            "path contains control characters".into(),
        ));
    }
    crate::config::relative_path(path)
        .map(|_| ())
        .map_err(|error| AdapterError::Protocol(format!("invalid path {path:?}: {error}")))
}

/// Select one compiled-in adapter and its typed configuration.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum AdapterConfig {
    Script(ScriptAdapterConfig),
    RustBuild(CargoOptions),
    RustCheck(CargoOptions),
    RustClippy(CargoOptions),
    RustNextest(RustNextestOptions),
    RustFormat(RustFormatOptions),
    Vitest,
}

impl AdapterConfig {
    /// Live checks and reloaded plan snapshots must derive the same scope.
    pub(crate) fn scope(&self, category: CheckCategory) -> crate::CheckScope {
        use crate::CheckScope;
        match self {
            Self::RustBuild(_) | Self::RustCheck(_) | Self::RustClippy(_) => CheckScope::All,
            Self::RustNextest(_) | Self::Vitest => CheckScope::Tests,
            Self::Script(_) if category == CheckCategory::Test => CheckScope::Tests,
            Self::Script(_) | Self::RustFormat(_) => CheckScope::Paths,
        }
    }

    /// Reject unsupported categories and malformed options without allocating a runner.
    pub fn validate(&self, category: CheckCategory) -> Result<(), AdapterError> {
        match self {
            Self::RustBuild(options) => options.validate(category, CheckCategory::Build)?,
            Self::RustCheck(options) => options.validate(category, CheckCategory::TypeCheck)?,
            Self::RustClippy(options) => options.validate(category, CheckCategory::Lint)?,
            Self::RustNextest(options) => {
                if category != CheckCategory::Test {
                    return Err(AdapterError::Protocol(
                        "rust_nextest requires the test category".into(),
                    ));
                }
                options.build_arguments()?;
            }
            Self::Vitest if category != CheckCategory::Test => {
                return Err(AdapterError::Protocol(
                    "vitest requires the test category".into(),
                ));
            }
            Self::RustFormat(_) if category != CheckCategory::Format => {
                return Err(AdapterError::Protocol(
                    "rust_format requires the format category".into(),
                ));
            }
            Self::Script(options) => {
                options.validate()?;
                if category == CheckCategory::Custom {
                    return Err(AdapterError::Protocol(
                        "the script adapter does not implement this category".into(),
                    ));
                }
            }
            Self::RustFormat(_) | Self::Vitest => {}
        }
        Ok(())
    }

    /// Get the fixed invocation shown during admission and check review.
    pub fn display(&self) -> String {
        let command = match self {
            Self::RustBuild(options) => {
                return options.display("build", crate::explicit::Operation::Run);
            }
            Self::RustCheck(options) => {
                return options.display("check", crate::explicit::Operation::Check);
            }
            Self::RustClippy(options) => {
                return options.display("clippy", crate::explicit::Operation::Check);
            }
            Self::RustNextest(options) => match &options.nextest_command {
                Some(command) => command,
                None => return "cargo nextest".into(),
            },
            Self::Script(options) => &options.command,
            Self::RustFormat(_) => return "rustfmt (cargo fmt --all for full workspace)".into(),
            Self::Vitest => return VITEST_COMMAND.into(),
        };
        crate::invocation::display(&command[0], &command[1..])
    }
}

/// Resolved compilation settings retained with a Cargo invocation.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(default, deny_unknown_fields)]
pub struct CargoOptions {
    pub cargo_profile: String,
    pub locked: bool,
    pub package: Option<String>,
    pub bin: Option<String>,
    pub workspace: bool,
    pub all_targets: bool,
    pub deny_warnings: bool,
}

impl Default for CargoOptions {
    fn default() -> Self {
        Self {
            cargo_profile: dev(),
            locked: true,
            package: None,
            bin: None,
            workspace: false,
            all_targets: false,
            deny_warnings: false,
        }
    }
}

impl CargoOptions {
    /// Reject ambiguous targets and options that the selected operation would ignore.
    fn validate(
        &self,
        category: CheckCategory,
        expected: CheckCategory,
    ) -> Result<(), AdapterError> {
        if category != expected {
            return Err(AdapterError::Protocol(format!(
                "expected {expected:?} category"
            )));
        }
        if self.workspace && self.package.is_some() {
            return Err(AdapterError::Protocol(
                "choose either workspace or package".into(),
            ));
        }
        if self.bin.is_some() && self.all_targets {
            return Err(AdapterError::Protocol(
                "choose either bin or all_targets".into(),
            ));
        }
        if self.deny_warnings && category != CheckCategory::Lint {
            return Err(AdapterError::Protocol(
                "deny_warnings requires rust-clippy".into(),
            ));
        }
        for (field, value) in [
            ("cargo_profile", Some(&self.cargo_profile)),
            ("package", self.package.as_ref()),
            ("bin", self.bin.as_ref()),
        ] {
            if let Some(value) = value
                && (value.is_empty()
                    || value.starts_with('-')
                    || value.chars().any(|ch| {
                        ch.is_whitespace() || ch.is_control() || matches!(ch, '*' | '?' | '[' | ']')
                    }))
            {
                return Err(AdapterError::Protocol(format!("invalid Cargo {field}")));
            }
        }
        Ok(())
    }

    /// Get the selected scope and policy flags for execution and review.
    pub fn arguments(&self, operation: crate::explicit::Operation) -> Vec<String> {
        let mut args = vec!["--profile".into(), self.cargo_profile.clone()];
        if self.locked {
            args.push("--locked".into());
        }
        if self.workspace {
            args.push("--workspace".into());
        }
        if self.all_targets {
            args.push("--all-targets".into());
        }
        if let Some(package) = &self.package {
            args.extend(["--package".into(), package.clone()]);
        }
        if let Some(bin) = &self.bin {
            args.extend(["--bin".into(), bin.clone()]);
        }
        if operation == crate::explicit::Operation::Fix {
            args.extend([
                "--fix".into(),
                "--allow-staged".into(),
                "--allow-dirty".into(),
            ]);
        } else if self.deny_warnings {
            args.extend(["--".into(), "-D".into(), "warnings".into()]);
        }
        args
    }

    /// Show the selected Cargo scope without resolving a manifest or launching Cargo.
    pub(crate) fn display(&self, command: &str, operation: crate::explicit::Operation) -> String {
        let mut args = vec![command.into()];
        args.extend(self.arguments(operation));
        crate::invocation::display("cargo", &args)
    }
}

/// Configure the fixed command implementing the repository script protocol.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct ScriptAdapterConfig {
    /// Executable followed by fixed arguments, without shell interpolation.
    pub command: Vec<String>,
}

impl ScriptAdapterConfig {
    /// Check the executable and arguments before invoking a repository script.
    pub fn validate(&self) -> Result<(), AdapterError> {
        validate_command("script command", &self.command)
    }
}

/// Rust edition used for file-scoped rustfmt calls. Cargo selects editions for workspace runs.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
enum Edition {
    #[serde(rename = "2015")]
    Rust2015,
    #[serde(rename = "2018")]
    Rust2018,
    #[serde(rename = "2021")]
    Rust2021,
    #[default]
    #[serde(rename = "2024")]
    Rust2024,
}

impl RustFormatOptions {
    /// Get the edition passed to rustfmt.
    pub fn edition_argument(self) -> &'static str {
        match self.edition {
            Edition::Rust2015 => "2015",
            Edition::Rust2018 => "2018",
            Edition::Rust2021 => "2021",
            Edition::Rust2024 => "2024",
        }
    }
}

/// Configure the built-in Rust formatter.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(default, deny_unknown_fields)]
pub struct RustFormatOptions {
    /// Edition for file-scoped rustfmt runs, independent of Cargo workspace runs.
    edition: Edition,
}

/// Configure Cargo compilation and nextest's independently named execution profile.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct RustNextestOptions {
    /// Literal command prefix for Nextest operations. Defaults to `cargo nextest`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub nextest_command: Option<Vec<String>>,
    /// Cargo compilation profile, shared by exact listing and execution.
    #[serde(default = "dev")]
    pub cargo_profile: String,
    /// Nextest execution profile and its default-filter policy.
    #[serde(default = "default_profile")]
    pub nextest_profile: String,
    /// Refuse lockfile changes during metadata, listing, and execution.
    #[serde(default)]
    pub locked: bool,
    /// Individual Cargo feature names enabled for listing and execution.
    #[serde(default)]
    pub features: Vec<String>,
    /// Enable all Cargo features for listing and execution.
    #[serde(default)]
    pub all_features: bool,
    /// Extra build arguments; selection and event-format options are adapter-owned.
    #[serde(default)]
    pub cargo_args: Vec<String>,
}

impl Default for RustNextestOptions {
    /// Create default profiles without adding target or feature restrictions.
    fn default() -> Self {
        Self {
            nextest_command: None,
            cargo_profile: dev(),
            nextest_profile: default_profile(),
            locked: false,
            features: Vec::new(),
            all_features: false,
            cargo_args: Vec::new(),
        }
    }
}

impl RustNextestOptions {
    /// Validate the launcher, profiles, features and target selection before discovery.
    pub fn build_arguments(&self) -> Result<BuildArguments, AdapterError> {
        for profile in [&self.cargo_profile, &self.nextest_profile] {
            if profile.is_empty()
                || !profile
                    .bytes()
                    .all(|byte| byte.is_ascii_alphanumeric() || byte == b'_' || byte == b'-')
            {
                return Err(AdapterError::Protocol(
                    "nextest profile names must contain letters, digits, underscores, or hyphens"
                        .into(),
                ));
            }
        }
        if self.features.iter().any(|feature| {
            feature.is_empty()
                || feature
                    .chars()
                    .any(|ch| ch.is_control() || ch.is_whitespace() || ch == ',')
        }) {
            return Err(AdapterError::Protocol(
                "nextest features must be nonempty individual feature names".into(),
            ));
        }
        if let Some(command) = &self.nextest_command {
            validate_command("nextest_command", command)?;
        }
        BuildArguments::parse(&self.cargo_args)
    }
}
/// Get Cargo's default development profile.
fn dev() -> String {
    "dev".into()
}
/// Get nextest's default execution profile.
fn default_profile() -> String {
    "default".into()
}
/// Show the fixed CLI prefix without exposing per-run IPC arguments.
pub const VITEST_COMMAND: &str = "pnpm exec vitest run --browser.headless";

/// Only leaf IDs emitted by the Forge reporter can select exact tests.
pub fn vitest_cases(ids: &[String]) -> Result<TestSelection, AdapterError> {
    if ids.is_empty()
        || ids.iter().any(|id| {
            id.strip_prefix("case:")
                .is_none_or(|task| task.trim().is_empty())
        })
    {
        return Err(AdapterError::Selection(
            "expected exact Vitest case IDs".into(),
        ));
    }
    let mut selection = TestSelection {
        ids: ids
            .iter()
            .cloned()
            .map(TestItemId::try_from)
            .collect::<Result<_, _>>()?,
        affected: Vec::new(),
    };
    selection.normalize()?;
    Ok(selection)
}
