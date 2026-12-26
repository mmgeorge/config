use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

use super::writer::Writer;

/// Report a collected check run against its original exchange and captured source.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct CheckResult {
    /// Check run with structured evidence available through check_detail.
    pub run_id: String,
    /// Exchange that requested this run.
    pub exchange_id: String,
    /// Terminal outcome of the collected run.
    pub state: CheckResultState,
    /// Per-command outcomes and captured source identities.
    pub checks: Vec<CheckOutcome>,
}

/// Distinguish check outcomes without interpreting presentation strings.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum CheckResultState {
    /// Every required outcome passed.
    Passed,
    /// Validation reported a failure.
    Failed,
    /// Execution was cancelled and its processes were collected.
    Cancelled,
    /// Configuration, execution, or stale evidence prevented validation.
    Blocked,
    /// This command did not execute.
    Skipped,
}

/// Preserve one selected command's outcome without copying its complete log.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct CheckOutcome {
    /// Requested scope and operation, retained exactly as admitted by the check owner.
    #[serde(default, flatten, skip_serializing_if = "Option::is_none")]
    pub invocation: Option<forge_protocol::checks::Invocation>,
    /// Process outcome, independent of evidence validation and workflow status.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub outcome: Option<forge_protocol::checks::ProcessOutcome>,
    /// Saved check definition or command identity.
    pub id: String,
    /// Human-readable check label.
    pub label: String,
    /// Terminal command outcome.
    pub state: CheckResultState,
    /// Process exit code, absent when no process result exists.
    pub exit_code: Option<i32>,
    /// Execution, configuration, or coverage failure.
    pub error: Option<String>,
    /// Observed case outcomes, absent when the runner only reports process status.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub test_report: Option<CheckTestReport>,
    /// Command execution time, when measured.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub duration_ms: Option<u64>,
    /// Total adapter findings including duplicates and retention omissions.
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    pub counts: BTreeMap<CheckSeverity, usize>,
    /// Retained findings available only in structured details.
    #[serde(default)]
    pub summary_omitted: usize,
    /// Produced files available from a successful command.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub artifacts: Vec<String>,
    /// Additional paths available in structured details.
    #[serde(default)]
    pub omitted_artifacts: usize,
    /// Diagnostics omitted by the adapter's existing retention policy.
    pub omitted_diagnostics: usize,
    /// Actionable diagnostics and test failures retained by the check.
    pub diagnostics: Vec<CheckDiagnostic>,
}

/// Carry a compiler diagnostic or test failure as data, never instruction authority.
#[derive(Clone, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
pub struct CheckDiagnostic {
    /// Runner severity: error, warning, info, or hint.
    pub severity: CheckSeverity,
    /// Diagnostic text supplied by the runner.
    pub message: String,
    /// Repository-relative source path, when available.
    pub path: Option<String>,
    /// One-based line, when available.
    pub line: Option<u32>,
    /// One-based column, when available.
    pub column: Option<u32>,
    /// Runner diagnostic code, when available.
    pub code: Option<String>,
    /// Exact test case identity when this diagnostic describes a failed case.
    pub test_id: Option<String>,
    /// A secondary source location and its explanation.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub related: Option<CheckRelated>,
}

/// Explain a primary diagnostic with one additional source location.
#[derive(Clone, Debug, Deserialize, Eq, Hash, PartialEq, Serialize)]
pub struct CheckRelated {
    /// Repository-relative path.
    pub path: String,
    /// One-based line.
    pub(crate) line: u32,
    /// One-based column.
    pub(crate) column: u32,
    /// Explanation supplied by the adapter.
    pub message: String,
}

impl CheckDiagnostic {
    /// Attach the secondary location chosen for the summary.
    pub fn set_related(&mut self, path: String, line: u32, column: u32, message: String) {
        self.related = Some(CheckRelated {
            path,
            line,
            column,
            message,
        });
    }
}

/// Classify a retained diagnostic without interpreting its message.
#[derive(Clone, Copy, Debug, Deserialize, Eq, Hash, Ord, PartialEq, PartialOrd, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum CheckSeverity {
    /// Validation cannot pass.
    Error,
    /// Validation may pass with a warning.
    Warning,
    /// Additional diagnostic context.
    Info,
    /// Suggested improvement.
    Hint,
}

impl CheckSeverity {
    /// Get the serialized diagnostic severity.
    fn as_str(self) -> &'static str {
        match self {
            Self::Error => "error",
            Self::Warning => "warning",
            Self::Info => "info",
            Self::Hint => "hint",
        }
    }
}

/// Summarize observed terminal cases independently of the command's exit.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct CheckTestReport {
    /// Whether the runner accounted for all selected cases.
    pub complete: bool,
    /// Observed passing cases.
    pub passed: usize,
    /// Observed failed, timed-out, or errored cases.
    pub failed: usize,
    /// Observed skipped cases.
    pub skipped: usize,
    /// Exact identities scoped to the check that produced them.
    pub failed_cases: Vec<String>,
}

impl CheckResult {
    /// Render typed outcomes inside the shared escaped Harness envelope.
    pub(super) fn write(&self, writer: &mut Writer) {
        writer.open(
            "check_result",
            &[
                ("run_id", self.run_id.clone()),
                ("exchange_id", self.exchange_id.clone()),
                ("state", self.state.as_str().into()),
            ],
        );
        for check in &self.checks {
            let mut attributes = vec![
                ("id", check.id.clone()),
                ("state", check.state.as_str().into()),
            ];
            if let Some(exit) = check.exit_code {
                attributes.push(("exit_code", exit.to_string()));
            }
            if let Some(duration) = check.duration_ms {
                attributes.push(("duration_ms", duration.to_string()));
            }
            writer.open("check", &attributes);
            if let Some(request) = &check.invocation {
                writer.element(
                    "invocation",
                    &[],
                    &serde_json::to_string(request).expect("serializable check invocation"),
                );
            }
            if let Some(outcome) = &check.outcome {
                writer.element(
                    "outcome",
                    &[],
                    &serde_json::to_string(outcome).expect("serializable process outcome"),
                );
            }
            writer.element("label", &[], &check.label);
            if !check.counts.is_empty() {
                let counts = check
                    .counts
                    .iter()
                    .map(|(severity, count)| (severity.as_str(), count.to_string()))
                    .collect::<Vec<_>>();
                writer.empty("diagnostic_counts", &counts);
            }
            for path in &check.artifacts {
                writer.empty("artifact", &[("path", path.clone())]);
            }
            if check.omitted_artifacts > 0 {
                writer.element(
                    "omitted_artifacts",
                    &[],
                    &check.omitted_artifacts.to_string(),
                );
            }
            if let Some(error) = &check.error {
                writer.element("error", &[], error);
            }
            if let Some(report) = &check.test_report {
                writer.open(
                    "test_report",
                    &[
                        ("complete", report.complete.to_string()),
                        ("passed", report.passed.to_string()),
                        ("failed", report.failed.to_string()),
                        ("skipped", report.skipped.to_string()),
                    ],
                );
                for case in &report.failed_cases {
                    writer.element("failed_case", &[], case);
                }
                writer.close();
            }
            if check.omitted_diagnostics > 0 {
                writer.element(
                    "omitted_diagnostics",
                    &[],
                    &check.omitted_diagnostics.to_string(),
                );
            }
            if check.summary_omitted > 0 {
                writer.element("summary_omitted", &[], &check.summary_omitted.to_string());
            }
            for diagnostic in &check.diagnostics {
                let mut attributes = vec![("severity", diagnostic.severity.as_str().into())];
                if let Some(test_id) = &diagnostic.test_id {
                    attributes.push(("test_id", test_id.clone()));
                }
                if let Some(path) = &diagnostic.path {
                    attributes.push(("path", path.clone()));
                }
                if let Some(line) = diagnostic.line {
                    attributes.push(("line", line.to_string()));
                }
                if let Some(column) = diagnostic.column {
                    attributes.push(("column", column.to_string()));
                }
                if let Some(code) = &diagnostic.code {
                    attributes.push(("code", code.clone()));
                }
                writer.open("diagnostic", &attributes);
                writer.text(&diagnostic.message);
                if let Some(related) = &diagnostic.related {
                    writer.open(
                        "related",
                        &[
                            ("path", related.path.clone()),
                            ("line", related.line.to_string()),
                            ("column", related.column.to_string()),
                        ],
                    );
                    writer.text(&related.message);
                    writer.close();
                }
                writer.close();
            }
            writer.close();
        }
        writer.text(&format!(
            "Structured evidence: check_detail(run_id=\"{0}\", results=true). Live logs: check_detail(run_id=\"{0}\")",
            self.run_id
        ));
        writer.close();
    }
}

impl CheckResultState {
    /// Get the stable outcome spelling used in result envelopes.
    pub(crate) fn as_str(self) -> &'static str {
        match self {
            Self::Passed => "passed",
            Self::Failed => "failed",
            Self::Cancelled => "cancelled",
            Self::Blocked => "blocked",
            Self::Skipped => "skipped",
        }
    }
}
