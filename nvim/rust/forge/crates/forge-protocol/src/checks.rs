//! Requested check scope and terminal process facts shared by Harness and provider notifications.

use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

/// Identify the operation independently of the files or cases it selects.
#[derive(
    Clone, Copy, Debug, Deserialize, Eq, JsonSchema, Ord, PartialEq, PartialOrd, Serialize,
)]
#[serde(rename_all = "snake_case")]
pub enum Operation {
    Check,
    Fix,
    Run,
}

/// Select one explicit scope without implying change-impact analysis.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(tag = "type", rename_all = "snake_case", deny_unknown_fields)]
pub enum Selector {
    All,
    File(FileSelection),
    Package {
        package: String,
    },
    /// Runner-specific search. Consult the saved check's filter description before use.
    Filter(FilterSelection),
    Case(CaseAddress),
}

impl Selector {
    /// Get the requested name filters in caller order.
    pub fn filters(&self) -> Option<&[String]> {
        match self {
            Self::Filter(selection) => Some(selection.values()),
            _ => None,
        }
    }

    /// Get the files named by a file selector.
    pub fn paths(&self) -> Option<&[String]> {
        match self {
            Self::File(selection) => Some(selection.values()),
            _ => None,
        }
    }
}

/// Specify one repository path or a list for checks advertising paths.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(untagged, deny_unknown_fields)]
pub enum FileSelection {
    Single { path: String },
    Multiple { paths: Vec<String> },
}

impl FileSelection {
    /// Borrow all requested paths without copying singular requests.
    pub fn values(&self) -> &[String] {
        match self {
            Self::Single { path } => std::slice::from_ref(path),
            Self::Multiple { paths } => paths,
        }
    }
}

/// Specify one filter or a list of alternatives for checks advertising filters.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(untagged, deny_unknown_fields)]
pub enum FilterSelection {
    Single { filter: String },
    Multiple { filters: Vec<String> },
}

impl FilterSelection {
    /// Borrow all requested filters without copying singular requests.
    pub fn values(&self) -> &[String] {
        match self {
            Self::Single { filter } => std::slice::from_ref(filter),
            Self::Multiple { filters } => filters,
        }
    }
}

/// Select exact cases by their IDs or a single named case within a file.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(untagged, deny_unknown_fields)]
pub enum CaseAddress {
    Ids { ids: Vec<String> },
    InFile { path: String, name: String },
}

/// Name the check, operation, and selector for one invocation.
#[derive(Clone, Debug, Deserialize, Eq, JsonSchema, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct Invocation {
    pub check: String,
    pub operation: Operation,
    pub select: Selector,
}

/// Describe how the process ended, independently of check policy and test results.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
pub enum ProcessOutcome {
    Exited { code: i32 },
    Terminated,
    LaunchFailed { message: String },
    TimedOut,
    Cancelled,
}
