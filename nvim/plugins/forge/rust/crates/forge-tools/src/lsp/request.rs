use serde::{Deserialize, Serialize};

/// Classify invalid LSP workspace selections.
#[derive(Debug, thiserror::Error)]
pub enum WorkspaceSelectionError {
    #[error("workspace path must be nonempty")]
    EmptyPath,
}

/// Classify malformed symbol and position targets.
#[derive(Debug, thiserror::Error)]
pub enum TargetError {
    #[error("symbol must be nonempty")]
    EmptySymbol,
    #[error("path must be nonempty")]
    EmptyPath,
    #[error("positions are one-based")]
    ZeroPosition,
    #[error("column requires line")]
    ColumnWithoutLine,
    #[error("line requires a file path")]
    LineWithoutPath,
    #[error("target requires a symbol or path, line, and column")]
    MissingTarget,
}

/// Report malformed query options for an LSP operation.
#[derive(Debug, thiserror::Error)]
pub enum QueryError {
    #[error("{0}")]
    Invalid(&'static str),
    #[error(transparent)]
    Target(#[from] TargetError),
}

macro_rules! ensure {
    ($condition:expr, $message:literal) => {
        if !$condition {
            return Err(QueryError::Invalid($message));
        }
    };
}

/// Supported project language families, independent of configured server names.
#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq, schemars::JsonSchema)]
#[serde(rename_all = "lowercase")]
enum WorkspaceLanguage {
    // Rust projects discovered through Cargo manifests.
    Rust,
    // TypeScript and JavaScript projects discovered through package manifests.
    Typescript,
    // Lua projects resolved through the enabled editor configuration.
    Lua,
}

/// Select one project directory and its language family.
#[derive(Clone, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(try_from = "WorkspaceSelectionWire")]
pub struct WorkspaceSelection {
    /// Project directory, relative to the repository until authorization.
    path: String,
    /// Language family used to select an enabled editor configuration.
    language: WorkspaceLanguage,
}

/// Decode selector fields before validating the project path.
#[derive(Deserialize, schemars::JsonSchema)]
#[serde(deny_unknown_fields)]
pub(super) struct WorkspaceSelectionWire {
    /// Project directory returned by lsp_workspace_list, relative to the session repository.
    #[schemars(length(min = 1))]
    path: String,
    /// Language key returned by lsp_workspace_list. TypeScript includes JavaScript.
    language: WorkspaceLanguage,
}

impl WorkspaceSelection {
    /// Get the selected project directory.
    pub fn path(&self) -> &str {
        &self.path
    }

    /// Replace the project directory after host authorization.
    pub fn path_replace(&mut self, path: String) -> Result<(), WorkspaceSelectionError> {
        if path.trim().is_empty() {
            return Err(WorkspaceSelectionError::EmptyPath);
        }
        self.path = path;
        Ok(())
    }
}

impl TryFrom<WorkspaceSelectionWire> for WorkspaceSelection {
    type Error = WorkspaceSelectionError;

    /// Reject empty project paths at every public decode boundary.
    fn try_from(value: WorkspaceSelectionWire) -> Result<Self, Self::Error> {
        let WorkspaceSelectionWire { path, language } = value;
        if path.trim().is_empty() {
            return Err(WorkspaceSelectionError::EmptyPath);
        }
        Ok(Self { path, language })
    }
}

#[derive(Clone, Copy, Debug, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum Operation {
    Overview,
    Symbols,
    SourceSymbols,
    WorkspaceList,
    Definition,
    Context,
    References,
    Calls,
    Paths,
    Diagnostics,
    Status,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(untagged, try_from = "TargetWire")]
pub enum Target {
    Symbol {
        symbol: String,
        #[serde(skip_serializing_if = "Option::is_none")]
        path: Option<String>,
    },
    Position {
        path: String,
        line: std::num::NonZeroU32,
        column: std::num::NonZeroU32,
        #[serde(skip_serializing_if = "Option::is_none")]
        symbol: Option<String>,
    },
    LineSymbol {
        path: String,
        line: std::num::NonZeroU32,
        symbol: String,
    },
}

/// Use a symbol, optionally scoped to a file, or a file/line/column occurrence. A file/line/symbol selects a unique spelling on that line.
#[derive(Clone, Debug, Deserialize, schemars::JsonSchema)]
#[serde(deny_unknown_fields)]
pub(super) struct TargetWire {
    #[serde(default)]
    #[schemars(with = "String", length(min = 1))]
    path: Option<String>,
    #[serde(default)]
    #[schemars(with = "String", length(min = 1))]
    symbol: Option<String>,
    #[serde(default)]
    #[schemars(with = "u32", range(min = 1))]
    line: Option<u32>,
    #[serde(default)]
    #[schemars(with = "u32", range(min = 1))]
    column: Option<u32>,
}

impl TryFrom<TargetWire> for Target {
    type Error = TargetError;

    fn try_from(target: TargetWire) -> Result<Self, Self::Error> {
        if target
            .symbol
            .as_ref()
            .is_some_and(|symbol| symbol.trim().is_empty())
        {
            return Err(TargetError::EmptySymbol);
        }
        if target.path.as_ref().is_some_and(String::is_empty) {
            return Err(TargetError::EmptyPath);
        }
        let position = |value| std::num::NonZeroU32::new(value).ok_or(TargetError::ZeroPosition);
        match (target.path, target.symbol, target.line, target.column) {
            (path, Some(symbol), None, None) => Ok(Self::Symbol { path, symbol }),
            (Some(path), symbol, Some(line), Some(column)) => Ok(Self::Position {
                path,
                symbol,
                line: position(line)?,
                column: position(column)?,
            }),
            (Some(path), Some(symbol), Some(line), None) => Ok(Self::LineSymbol {
                path,
                symbol,
                line: position(line)?,
            }),
            (_, _, None, Some(_)) => Err(TargetError::ColumnWithoutLine),
            (None, _, Some(_), _) => Err(TargetError::LineWithoutPath),
            _ => Err(TargetError::MissingTarget),
        }
    }
}

impl Target {
    /// Get the symbol name, absent when only a position selects it.
    pub fn symbol(&self) -> Option<&str> {
        match self {
            Self::Symbol { symbol, .. } | Self::LineSymbol { symbol, .. } => Some(symbol),
            Self::Position { symbol, .. } => symbol.as_deref(),
        }
    }

    pub fn path_mut(&mut self) -> Option<&mut String> {
        match self {
            Self::Symbol { path, .. } => path.as_mut(),
            Self::Position { path, .. } | Self::LineSymbol { path, .. } => Some(path),
        }
    }
}
#[derive(Clone, Debug, Serialize)]
pub struct Arguments {
    pub operation: Operation,
    #[serde(flatten)]
    pub input: Query,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Query {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub workspace: Option<WorkspaceSelection>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) symbol: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub from: Option<Target>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub to: Option<Target>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) max_depth: Option<u32>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) max_paths: Option<u32>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) max_requests: Option<u32>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub path: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) line: Option<u32>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) column: Option<u32>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) query: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) direction: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub kind: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) limit: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub offset: Option<u32>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub token_budget: Option<u32>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) depth: Option<u32>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) declaration_depth: Option<u32>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) visibility: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub scope: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) include_declaration: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) include: Option<Vec<String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) start_line: Option<u32>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(crate) severity: Option<String>,
}

impl Query {
    pub(crate) fn select(mut self, operation: Operation) -> Result<Arguments, QueryError> {
        self.validate(operation)?;
        if self.path.is_none()
            && matches!(operation, Operation::Overview | Operation::SourceSymbols)
        {
            self.path = Some(".".into());
        }
        Ok(Arguments {
            operation,
            input: self,
        })
    }

    fn validate(&self, operation: Operation) -> Result<(), QueryError> {
        let needs_workspace = !matches!(
            operation,
            Operation::Overview | Operation::SourceSymbols | Operation::WorkspaceList
        ) && !(operation == Operation::Context
            && self.path.is_some()
            && self.include.as_ref().is_none_or(Vec::is_empty));
        ensure!(
            !needs_workspace || self.workspace.is_some(),
            "workspace path and language are required"
        );
        ensure!(
            self.workspace.is_none()
                || !matches!(
                    operation,
                    Operation::Overview | Operation::SourceSymbols | Operation::WorkspaceList
                ),
            "source-only tools do not accept workspace selection"
        );
        ensure!(
            operation != Operation::Symbols || self.query.is_some(),
            "symbols requires query"
        );
        let position = matches!(
            operation,
            Operation::Definition | Operation::Context | Operation::References | Operation::Calls
        );
        if position {
            Target::try_from(TargetWire {
                path: self.path.clone(),
                symbol: self.symbol.clone(),
                line: self.line,
                column: self.column,
            })?;
        } else {
            ensure!(
                self.symbol.is_none() && self.line.is_none() && self.column.is_none(),
                "this tool does not accept a target"
            );
        }
        if operation == Operation::Paths {
            ensure!(self.from.is_some(), "paths requires from");
            ensure!(self.to.is_some(), "paths requires to");
            ensure!(
                self.path.is_none() && self.limit.is_none() && self.offset.is_none(),
                "paths uses endpoint targets without list pagination"
            );
            ensure!(
                self.max_depth.is_none_or(|value| (1..=8).contains(&value)),
                "max_depth must be 1-8"
            );
            ensure!(
                self.max_paths.is_none_or(|value| (1..=10).contains(&value)),
                "max_paths must be 1-10"
            );
            ensure!(
                self.max_requests
                    .is_none_or(|value| (2..=128).contains(&value)),
                "max_requests must be 2-128"
            );
        } else {
            ensure!(
                self.from.is_none()
                    && self.to.is_none()
                    && self.max_depth.is_none()
                    && self.max_paths.is_none()
                    && self.max_requests.is_none(),
                "path search options only apply to lsp_paths"
            );
        }
        ensure!(
            self.line.is_none_or(|value| value > 0) && self.column.is_none_or(|value| value > 0),
            "positions are one-based"
        );
        ensure!(
            self.path.as_ref().is_none_or(|value| !value.is_empty()),
            "path must be nonempty"
        );
        ensure!(
            self.query
                .as_ref()
                .is_none_or(|value| !value.trim().is_empty()),
            "query must be nonempty"
        );
        ensure!(
            self.query.is_none()
                || matches!(operation, Operation::Symbols | Operation::SourceSymbols),
            "query only applies to symbols"
        );
        ensure!(
            if operation == Operation::Calls {
                matches!(self.direction.as_deref(), Some("incoming" | "outgoing"))
            } else {
                self.direction.is_none()
            },
            "calls requires direction incoming or outgoing"
        );
        ensure!(
            self.kind.is_none()
                || operation == Operation::Definition
                    && matches!(
                        self.kind.as_deref(),
                        Some("definition" | "type" | "implementation")
                    ),
            "invalid definition kind"
        );
        ensure!(
            self.limit.is_none_or(|value| value > 0),
            "limit must be a positive integer"
        );
        ensure!(
            self.token_budget
                .is_none_or(|value| (1..=8000).contains(&value)),
            "token_budget must be 1-8000"
        );
        ensure!(
            self.depth.is_none_or(|value| value <= 8)
                && (self.depth.is_none()
                    || matches!(operation, Operation::Overview | Operation::SourceSymbols)),
            "depth must be 0-8 for directory tools"
        );
        ensure!(
            self.declaration_depth
                .is_none_or(|value| (1..=8).contains(&value))
                && (self.declaration_depth.is_none() || operation == Operation::Overview),
            "declaration_depth must be 1-8 for overview"
        );
        ensure!(
            self.visibility.is_none()
                || matches!(operation, Operation::Overview | Operation::SourceSymbols)
                    && matches!(
                        self.visibility.as_deref(),
                        Some("all" | "public" | "internal" | "private")
                    ),
            "invalid visibility filter"
        );
        ensure!(
            self.scope.is_none()
                || matches!(
                    operation,
                    Operation::Symbols
                        | Operation::References
                        | Operation::Calls
                        | Operation::Paths
                ) && matches!(self.scope.as_deref(), Some("workspace" | "all")),
            "invalid scope filter"
        );
        ensure!(
            self.include_declaration.is_none() || operation == Operation::References,
            "include_declaration only applies to references"
        );
        ensure!(
            self.include.as_ref().is_none_or(|values| values.len() <= 4
                && values.iter().all(|value| matches!(
                    value.as_str(),
                    "references" | "callers" | "callees" | "implementations"
                )))
                && (self.include.is_none() || operation == Operation::Context),
            "invalid context relationships"
        );
        ensure!(
            self.start_line.is_none_or(|value| value > 0)
                && (self.start_line.is_none() || operation == Operation::Context),
            "start_line only applies to context"
        );
        ensure!(
            self.severity.is_none()
                || operation == Operation::Diagnostics
                    && matches!(
                        self.severity.as_deref(),
                        Some("all" | "error" | "warning" | "information" | "hint")
                    ),
            "invalid diagnostics severity"
        );
        ensure!(
            !matches!(operation, Operation::Context | Operation::Status)
                || self.limit.is_none() && self.offset.is_none(),
            "this tool does not accept list pagination"
        );
        ensure!(
            operation != Operation::Status || self.token_budget.is_none(),
            "status has no content budget"
        );
        Ok(())
    }
}
