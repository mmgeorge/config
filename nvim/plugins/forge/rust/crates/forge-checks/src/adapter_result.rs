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
            Self::Format(_) => &[],
        }
    }

    /// Count the findings dropped from `diagnostics` by severity.
    pub fn truncated_diagnostics(&self) -> impl Iterator<Item = (Severity, usize)> + '_ {
        let truncated = match self {
            Self::Tests(result) => Some(&result.truncated),
            Self::Diagnostics(result) => Some(&result.truncated),
            Self::Format(_) => None,
        };
        truncated
            .into_iter()
            .flatten()
            .map(|(severity, count)| (*severity, *count))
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
