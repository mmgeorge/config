use super::results::{
    Diagnostic, DiagnosticProgress, DiagnosticResult, FormatProgress, FormatResult, Severity,
    TestProgress, TestRunResult,
};
use serde::{Deserialize, Serialize};

/// Retain the structured outcome under the contract that produced it.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "category", rename_all = "snake_case")]
pub enum AdapterResult {
    Tests(TestRunResult),
    Diagnostics(DiagnosticResult),
    Format(FormatResult),
}

impl AdapterResult {
    /// Borrow findings in emission order regardless of the command category.
    pub fn diagnostics(&self) -> &[Diagnostic] {
        match self {
            Self::Tests(result) => &result.diagnostics,
            Self::Diagnostics(result) => &result.diagnostics,
            Self::Format(result) => &result.diagnostics,
        }
    }

    /// Borrow omission counts for the same findings exposed by diagnostics.
    pub fn truncated_diagnostics(&self) -> &std::collections::BTreeMap<Severity, usize> {
        match self {
            Self::Tests(result) => &result.truncated,
            Self::Diagnostics(result) => &result.truncated,
            Self::Format(result) => &result.truncated,
        }
    }

    /// Get test coverage when this command used the test contract.
    pub fn tests(&self) -> Option<&TestRunResult> {
        match self {
            Self::Tests(result) => Some(result),
            Self::Diagnostics(_) | Self::Format(_) => None,
        }
    }
}

/// Publish contract-specific progress without nullable category-dependent fields.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "category", rename_all = "snake_case")]
pub enum AdapterProgress {
    Tests(std::sync::Arc<TestProgress>),
    Diagnostics(DiagnosticProgress),
    Format(FormatProgress),
}
