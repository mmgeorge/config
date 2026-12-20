use super::{
    AdapterContext, AdapterError, BuildAdapter, FormatAdapter, LintAdapter, PathSelection, RunExit,
    RustFormatAdapter, RustFormatOptions, RustNextestAdapter, RustNextestOptions, ScriptAdapter,
    ScriptAdapterConfig, TestAdapter, TypeCheckAdapter, VitestAdapter,
    cargo::CargoAdapter,
    events::{DiagnosticCategory, DiagnosticSink},
};
use forge_checks::{
    CheckCategory,
    adapter::{AdapterConfig, CargoOptions},
};
use serde::Serialize;

/// Construct the executable contract after checking the configured category and options.
pub fn build(
    config: &AdapterConfig,
    category: CheckCategory,
) -> Result<CategoryAdapter, AdapterError> {
    config.validate(category)?;
    match config {
        AdapterConfig::RustBuild(options) => Ok(CategoryAdapter::Diagnostics(
            DiagnosticAdapter::Build(Box::new(CargoAdapter::Build(options.clone()))),
        )),
        AdapterConfig::RustCheck(options) => Ok(CategoryAdapter::Diagnostics(
            DiagnosticAdapter::TypeCheck(Box::new(CargoAdapter::Check(options.clone()))),
        )),
        AdapterConfig::RustClippy(options) => Ok(CategoryAdapter::Diagnostics(
            DiagnosticAdapter::Lint(Box::new(CargoAdapter::Clippy(options.clone()))),
        )),
        AdapterConfig::RustNextest(options) => Ok(CategoryAdapter::Test(Box::new(
            RustNextestAdapter::new(options.clone())?,
        ))),
        AdapterConfig::Vitest => Ok(CategoryAdapter::Test(Box::new(VitestAdapter))),
        AdapterConfig::RustFormat(options) => Ok(CategoryAdapter::Format(Box::new(
            RustFormatAdapter::new(options.clone()),
        ))),
        AdapterConfig::Script(options) => {
            let adapter = ScriptAdapter::new(options.clone())?;
            match category {
                CheckCategory::Test => Ok(CategoryAdapter::Test(Box::new(adapter))),
                CheckCategory::TypeCheck => Ok(CategoryAdapter::Diagnostics(
                    DiagnosticAdapter::TypeCheck(Box::new(adapter)),
                )),
                CheckCategory::Lint => Ok(CategoryAdapter::Diagnostics(DiagnosticAdapter::Lint(
                    Box::new(adapter),
                ))),
                CheckCategory::Build => Ok(CategoryAdapter::Diagnostics(DiagnosticAdapter::Build(
                    Box::new(adapter),
                ))),
                CheckCategory::Format => Ok(CategoryAdapter::Format(Box::new(adapter))),
                CheckCategory::Custom => unreachable!("validated script category"),
            }
        }
    }
}
/// Preserve the category contract at the supervisor dispatch boundary.
pub enum CategoryAdapter {
    Test(Box<dyn TestAdapter>),
    Diagnostics(DiagnosticAdapter),
    Format(Box<dyn FormatAdapter>),
}

/// Dispatch categories that share the diagnostic event contract.
pub enum DiagnosticAdapter {
    TypeCheck(Box<dyn TypeCheckAdapter>),
    Lint(Box<dyn LintAdapter>),
    Build(Box<dyn BuildAdapter>),
}

impl DiagnosticAdapter {
    /// Apply lint fixes while rejecting source changes in other diagnostic categories.
    pub async fn fix(
        &self,
        context: &AdapterContext<'_>,
        selection: &PathSelection,
        events: &mut DiagnosticSink,
    ) -> Result<RunExit, AdapterError> {
        match self {
            Self::Lint(adapter) => adapter.fix(context, selection, events).await,
            Self::TypeCheck(_) | Self::Build(_) => Err(AdapterError::Unsupported("fix".into())),
        }
    }
    /// Get the category needed to validate permitted events.
    pub fn category(&self) -> DiagnosticCategory {
        match self {
            Self::TypeCheck(_) => DiagnosticCategory::TypeCheck,
            Self::Lint(_) => DiagnosticCategory::Lint,
            Self::Build(_) => DiagnosticCategory::Build,
        }
    }

    /// Execute the read-only operation owned by the configured category.
    pub async fn run(
        &self,
        context: &AdapterContext<'_>,
        selection: &PathSelection,
        events: &mut DiagnosticSink,
    ) -> Result<RunExit, AdapterError> {
        match self {
            Self::TypeCheck(adapter) => adapter.typecheck(context, selection, events).await,
            Self::Lint(adapter) => adapter.lint(context, selection, events).await,
            Self::Build(adapter) => adapter.build(context, selection, events).await,
        }
    }
}

/// Describe one compiled-in adapter for configuration discovery.
#[derive(Clone, Debug, Serialize)]
pub struct AdapterCatalogEntry {
    pub kind: &'static str,
    pub categories: &'static [CheckCategory],
    pub summary: &'static str,
    pub use_when: &'static str,
    pub options: schemars::Schema,
}

/// Get the adapter catalog from the types compiled into this Harness build.
pub fn catalog() -> Vec<AdapterCatalogEntry> {
    vec![
        AdapterCatalogEntry {
            kind: "rust_build",
            categories: &[CheckCategory::Build],
            summary: "Builds Cargo targets and reports compiler diagnostics and artifacts.",
            use_when: "The project needs compiled Rust binaries or libraries.",
            options: schemars::schema_for!(CargoOptions),
        },
        AdapterCatalogEntry {
            kind: "rust_check",
            categories: &[CheckCategory::TypeCheck],
            summary: "Checks Cargo targets and reports compiler diagnostics.",
            use_when: "The project needs Rust type checking without linking.",
            options: schemars::schema_for!(CargoOptions),
        },
        AdapterCatalogEntry {
            kind: "rust_clippy",
            categories: &[CheckCategory::Lint],
            summary: "Runs Clippy and reports lint and compiler diagnostics.",
            use_when: "Check Rust code or apply Clippy fixes in a workspace or package.",
            options: schemars::schema_for!(CargoOptions),
        },
        AdapterCatalogEntry {
            kind: "rust_format",
            categories: &[CheckCategory::Format],
            summary: "Checks and applies Rust formatting for selected files or the Cargo workspace.",
            use_when: "Rustfmt is installed; file-scoped runs require nightly rustfmt for --skip-children.",
            options: schemars::schema_for!(RustFormatOptions),
        },
        AdapterCatalogEntry {
            kind: "rust_nextest",
            categories: &[CheckCategory::Test],
            summary: "Discovers and runs Rust tests with Cargo and nextest.",
            use_when: "Rust tests use cargo-nextest 0.9.151 or later with libtest-json-plus format 0.1 for static source discovery, exact compiled discovery, and structured per-case results.",
            options: schemars::schema_for!(RustNextestOptions),
        },
        AdapterCatalogEntry {
            kind: "vitest",
            categories: &[CheckCategory::Test],
            summary: "Runs the package's installed Vitest with live per-case progress.",
            use_when: "Vitest 5 is installed in a pnpm package with its test dependencies ready.",
            options: schemars::schema_for!(()),
        },
        AdapterCatalogEntry {
            kind: "script",
            categories: &[
                CheckCategory::TypeCheck,
                CheckCategory::Test,
                CheckCategory::Format,
                CheckCategory::Lint,
                CheckCategory::Build,
            ],
            summary: "Runs a repository command implementing check adapter protocol version 1.",
            use_when: "The repository supplies a script implementing the selected category's test, diagnostic, or format event protocol.",
            options: schemars::schema_for!(ScriptAdapterConfig),
        },
    ]
}
