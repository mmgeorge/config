//! Validate category contracts and selectors before admission.

use crate::CheckCategory;
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

/// Maximum time without output or progress before a check reports inactivity.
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
    /// A command exceeded its execution deadline.
    #[error("adapter command exceeded its execution deadline")]
    Timeout,
    /// No check output or progress arrived before the inactivity deadline.
    #[error(
        "critical timeout: check produced no output or progress for {seconds} seconds",
        seconds = INACTIVITY_LIMIT.as_secs()
    )]
    InactivityTimeout,
    /// The check was cancelled.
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
/// Select test items by ID. An empty list selects all.
#[derive(Clone, Debug, Default, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct TestSelection {
    #[serde(default)]
    pub ids: Vec<TestItemId>,
}

impl TestSelection {
    /// Determine whether the adapter request explicitly selects the whole suite.
    pub fn is_all(&self) -> bool {
        self.ids.is_empty()
    }

    /// Sort and deduplicate the selected IDs.
    pub fn normalize(&mut self) {
        self.ids.sort();
        self.ids.dedup();
    }
}

/// Select paths for diagnostics and formatting; empty explicitly selects all.
#[derive(Clone, Debug, Default, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct PathSelection {
    #[serde(default)]
    pub paths: Vec<String>,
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

/// Configure one of the Cargo and rustfmt builtins.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum AdapterConfig {
    RustBuild(CargoOptions),
    RustCheck(CargoOptions),
    RustClippy(CargoOptions),
    RustFormat(RustFormatOptions),
}

impl AdapterConfig {
    /// Reject unsupported categories and malformed options without allocating a runner.
    pub fn validate(&self, category: CheckCategory) -> Result<(), AdapterError> {
        match self {
            Self::RustBuild(options) => options.validate(category, CheckCategory::Build)?,
            Self::RustCheck(options) => options.validate(category, CheckCategory::TypeCheck)?,
            Self::RustClippy(options) => options.validate(category, CheckCategory::Lint)?,
            Self::RustFormat(_) if category != CheckCategory::Format => {
                return Err(AdapterError::Protocol(
                    "rust_format requires the format category".into(),
                ));
            }
            Self::RustFormat(options) => validate_packages(options.packages.as_deref())?,
        }
        Ok(())
    }

    /// Get the fixed invocation shown during admission and check review.
    pub fn display(&self) -> String {
        match self {
            Self::RustBuild(options) => options.display("build", crate::explicit::Operation::Run),
            Self::RustCheck(options) => options.display("check", crate::explicit::Operation::Check),
            Self::RustClippy(options) => {
                options.display("clippy", crate::explicit::Operation::Check)
            }
            Self::RustFormat(options) => crate::invocation::display("cargo", &options.arguments()),
        }
    }
}

/// Select Cargo target groups independently of a named binary.
#[derive(Clone, Copy, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(rename_all = "lowercase")]
pub enum CargoTarget {
    Lib,
    Bins,
    Tests,
    Examples,
    Benches,
}

impl CargoTarget {
    fn flag(self) -> &'static str {
        match self {
            Self::Lib => "--lib",
            Self::Bins => "--bins",
            Self::Tests => "--tests",
            Self::Examples => "--examples",
            Self::Benches => "--benches",
        }
    }
}

/// Resolved compilation settings retained with a Cargo invocation.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(default, deny_unknown_fields)]
pub struct CargoOptions {
    pub cargo_profile: String,
    pub locked: bool,
    pub package: Option<String>,
    /// Exact package names for a fixed selection.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub packages: Option<Vec<String>>,
    /// Members omitted from workspace selection.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub exclude: Vec<String>,
    /// Target groups replacing Cargo's defaults.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub targets: Option<Vec<CargoTarget>>,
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
            packages: None,
            exclude: Vec::new(),
            targets: None,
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
        validate_packages(self.packages.as_deref())?;
        if !self.exclude.is_empty() {
            validate_packages(Some(&self.exclude))?;
            if !self.workspace {
                return Err(AdapterError::Protocol("exclude requires workspace".into()));
            }
        }
        if (self.workspace && self.package.is_some())
            || (self.packages.is_some() && (self.package.is_some() || self.workspace))
        {
            return Err(AdapterError::Protocol(
                "choose one of workspace, package or packages".into(),
            ));
        }
        if (self.bin.is_some() && self.all_targets)
            || self
                .targets
                .as_ref()
                .is_some_and(|targets| targets.is_empty() || self.bin.is_some() || self.all_targets)
        {
            return Err(AdapterError::Protocol(
                "choose one of bin, all_targets or a nonempty targets list".into(),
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
            for package in &self.exclude {
                args.extend(["--exclude".into(), package.clone()]);
            }
        }
        if let Some(targets) = &self.targets {
            args.extend(targets.iter().map(|target| target.flag().to_owned()));
        }
        if self.all_targets {
            args.push("--all-targets".into());
        }
        for package in self.package.iter().chain(self.packages.iter().flatten()) {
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
    pub fn display(&self, command: &str, operation: crate::explicit::Operation) -> String {
        let mut args = vec![command.into()];
        args.extend(self.arguments(operation));
        crate::invocation::display("cargo", &args)
    }
}

/// Configure the built-in Rust formatter.
#[derive(Clone, Debug, Default, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(default, deny_unknown_fields)]
pub struct RustFormatOptions {
    #[serde(skip_serializing_if = "Option::is_none")]
    packages: Option<Vec<String>>,
}

impl RustFormatOptions {
    /// Select the Cargo members that may own files in this run.
    pub(crate) fn new(packages: Option<Vec<String>>) -> Self {
        Self { packages }
    }

    /// Get the exact member names, or none for the full workspace.
    pub fn packages(&self) -> Option<&[String]> {
        self.packages.as_deref()
    }

    /// Get Cargo's formatter selection for an all-files invocation.
    pub fn arguments(&self) -> Vec<String> {
        let mut args = vec!["fmt".into()];
        if let Some(packages) = &self.packages {
            for package in packages {
                args.extend(["--package".into(), package.clone()]);
            }
        } else {
            args.push("--all".into());
        }
        args
    }
}

/// Reject empty selections and Cargo patterns that could widen the scope.
fn validate_packages(packages: Option<&[String]>) -> Result<(), AdapterError> {
    if let Some(packages) = packages
        && (packages.is_empty()
            || packages.iter().any(|name| {
                name.is_empty()
                    || name.starts_with('-')
                    || !name
                        .chars()
                        .all(|ch| ch.is_alphanumeric() || matches!(ch, '-' | '_'))
            }))
    {
        return Err(AdapterError::Protocol(
            "expected a nonempty list of exact Cargo package names".into(),
        ));
    }
    Ok(())
}

/// Get Cargo's default development profile.
fn dev() -> String {
    "dev".into()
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
    };
    selection.normalize();
    Ok(selection)
}
