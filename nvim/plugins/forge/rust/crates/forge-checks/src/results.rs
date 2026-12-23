//! Share validated diagnostic locations, coverage and formatter outcomes with transcript readers.

use crate::{adapter::TestSelection, discovery::TestItem};
use std::sync::Arc;
use std::{collections::BTreeMap, num::NonZeroU32};

use serde::{Deserialize, Serialize};

use crate::{
    CheckState,
    adapter::{AdapterError, PathSelection, TestItemId},
};

/// Identify a diagnostic target independently of test item identities.
#[derive(Clone, Debug, Deserialize, Eq, Ord, PartialEq, PartialOrd, Serialize)]
#[serde(transparent)]
pub struct TargetId(TestItemId);

impl TargetId {
    /// Get the adapter-defined target name for display and transport.
    pub fn as_str(&self) -> &str {
        self.0.as_str()
    }
}

impl TryFrom<String> for TargetId {
    type Error = AdapterError;

    /// Validate the target identifier at its input boundary.
    fn try_from(value: String) -> Result<Self, Self::Error> {
        TestItemId::try_from(value).map(Self)
    }
}

/// Classify one completed target without inferring severity from its log.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum TargetStatus {
    Passed,
    Failed,
    Skipped,
}

/// Classify a diagnostic independently of the tool's process exit.
#[derive(Clone, Copy, Debug, Deserialize, Eq, Ord, PartialEq, PartialOrd, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Severity {
    Error,
    Warning,
    Info,
    Hint,
}

/// Locate a source point with one-based line and UTF-8 byte column values.
#[derive(Clone, Copy, Debug, Deserialize, Eq, Ord, PartialEq, PartialOrd, Serialize)]
pub struct SourcePosition {
    line: NonZeroU32,
    column: NonZeroU32,
}

impl SourcePosition {
    /// Validate a source position without accepting zero-based coordinates.
    pub fn new(line: u32, column: u32) -> Result<Self, AdapterError> {
        Ok(Self {
            line: NonZeroU32::new(line)
                .ok_or_else(|| AdapterError::Protocol("source line must be one-based".into()))?,
            column: NonZeroU32::new(column)
                .ok_or_else(|| AdapterError::Protocol("source column must be one-based".into()))?,
        })
    }

    /// Get the one-based source line.
    pub fn line(self) -> u32 {
        self.line.get()
    }

    /// Get the one-based UTF-8 byte column.
    pub fn column(self) -> u32 {
        self.column.get()
    }
}

/// Retain an ordered, end-exclusive source range or a single source point.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(try_from = "RawSourceRange")]
pub struct SourceRange {
    start: SourcePosition,
    end: Option<SourcePosition>,
}

#[derive(Deserialize)]
struct RawSourceRange {
    start: SourcePosition,
    #[serde(default)]
    end: Option<SourcePosition>,
}

impl SourceRange {
    /// Validate source ordering once, including ranges crossing lines.
    pub fn new(start: SourcePosition, end: Option<SourcePosition>) -> Result<Self, AdapterError> {
        if end.is_some_and(|end| end < start) {
            return Err(AdapterError::Protocol(
                "source range ends before it starts".into(),
            ));
        }
        Ok(Self { start, end })
    }

    /// Get the first included source position.
    pub fn start(self) -> SourcePosition {
        self.start
    }

    /// Get the exclusive end, when the diagnostic describes a range.
    pub fn end(self) -> Option<SourcePosition> {
        self.end
    }
}

impl TryFrom<RawSourceRange> for SourceRange {
    type Error = AdapterError;

    /// Apply range validation to loaded wire and history values.
    fn try_from(value: RawSourceRange) -> Result<Self, Self::Error> {
        Self::new(value.start, value.end)
    }
}

/// Record a tool-suggested source edit without applying it.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TextEdit {
    pub path: String,
    pub range: SourceRange,
    pub replacement: String,
}

/// Keep a named set of suggested edits as diagnostic data.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct SuggestedFix {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub applicability: Option<String>,
    pub message: String,
    pub edits: Vec<TextEdit>,
}

impl SuggestedFix {
    /// Budget each suggestion as a unit so a partial replacement cannot look like a deletion.
    pub fn retain_complete(fixes: &mut Vec<Self>, remaining: &mut usize) -> usize {
        let mut omitted = 0;
        fixes.retain(|fix| {
            let bytes = fix.message.len()
                + fix.applicability.as_ref().map_or(0, String::len)
                + fix
                    .edits
                    .iter()
                    .map(|edit| edit.replacement.len())
                    .sum::<usize>();
            if bytes > *remaining {
                omitted += bytes;
                false
            } else {
                *remaining -= bytes;
                true
            }
        });
        omitted
    }
}

/// Attach a secondary location or explanatory note to a single finding.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct RelatedInformation {
    pub message: String,
    #[serde(default)]
    pub path: Option<String>,
    #[serde(default)]
    pub range: Option<SourceRange>,
}

/// Preserve a tool diagnostic and its optional repository location.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct Diagnostic {
    pub severity: Severity,
    pub message: String,
    #[serde(default)]
    pub path: Option<String>,
    #[serde(default)]
    pub range: Option<SourceRange>,
    #[serde(default)]
    pub code: Option<String>,
    #[serde(default)]
    pub source: Option<String>,
    #[serde(default)]
    pub target: Option<TargetId>,
    #[serde(default)]
    pub rendered: Option<String>,
    #[serde(default)]
    pub fixes: Vec<SuggestedFix>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub related: Vec<RelatedInformation>,
}

fn has_errors(diagnostics: &[Diagnostic], truncated: &BTreeMap<Severity, usize>) -> bool {
    truncated
        .get(&Severity::Error)
        .is_some_and(|count| *count > 0)
        || diagnostics
            .iter()
            .any(|item| item.severity == Severity::Error)
}

/// Preserve target coverage even when execution ends before a terminal event.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TargetResult {
    pub id: TargetId,
    pub status: Option<TargetStatus>,
    pub duration_ms: Option<u64>,
}

/// Retain structured results, truncation counts, and the actual termination cause.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct DiagnosticResult {
    pub selection: PathSelection,
    pub widened: Option<String>,
    pub targets: Vec<TargetResult>,
    pub diagnostics: Vec<Diagnostic>,
    pub truncated: BTreeMap<Severity, usize>,
    pub truncated_bytes: u64,
    pub artifacts: Vec<(String, Option<String>)>,
    pub error: Option<String>,
    pub protocol_error: Option<String>,
    pub exit: Option<i32>,
    pub cancelled: bool,
    pub unsupported: bool,
}

impl DiagnosticResult {
    /// Map independent process, coverage, and severity failures to the existing check states.
    pub fn state(&self) -> CheckState {
        if self.cancelled {
            return CheckState::Interrupted;
        }
        if self.protocol_error.is_some() || self.unsupported {
            return CheckState::ConfigurationError;
        }
        if self.error.is_some()
            || self.exit.is_some_and(|code| code != 0)
            || self.targets.iter().any(|target| {
                target
                    .status
                    .is_none_or(|status| status == TargetStatus::Failed)
            })
            || has_errors(&self.diagnostics, &self.truncated)
        {
            return CheckState::Failed;
        }
        CheckState::Passed
    }
}

/// Distinguish read-only formatting verification from source mutation.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum FormatOperation {
    Check,
    Apply,
}

/// Describe one terminal file outcome under the selected formatting operation.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum FormatStatus {
    Formatted,
    Unformatted,
    Changed,
    Failed,
}

/// Preserve a declared file even when the formatter never reports its outcome.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct FormatFileResult {
    pub path: String,
    pub status: Option<FormatStatus>,
    pub message: Option<String>,
    pub diff: Option<String>,
}

/// Retain formatting coverage, bounded detail text, and independent failure causes.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct FormatResult {
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub diagnostics: Vec<Diagnostic>,
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    pub truncated: BTreeMap<Severity, usize>,
    pub operation: FormatOperation,
    pub selection: PathSelection,
    pub widened: Option<String>,
    pub files: Vec<FormatFileResult>,
    pub truncated_bytes: u64,
    pub error: Option<String>,
    pub protocol_error: Option<String>,
    pub exit: Option<i32>,
    pub cancelled: bool,
    pub unsupported: bool,
}

impl FormatResult {
    /// Require complete file coverage and successful process exit before passing.
    pub fn state(&self) -> CheckState {
        if self.cancelled {
            return CheckState::Interrupted;
        }
        if self.protocol_error.is_some() || self.unsupported {
            return CheckState::ConfigurationError;
        }
        if self.error.is_some()
            || self.exit.is_some_and(|code| code != 0)
            || has_errors(&self.diagnostics, &self.truncated)
            || self.files.iter().any(|file| match file.status {
                None | Some(FormatStatus::Failed) => true,
                Some(FormatStatus::Unformatted) => self.operation == FormatOperation::Check,
                Some(FormatStatus::Formatted | FormatStatus::Changed) => false,
            })
        {
            return CheckState::Failed;
        }
        CheckState::Passed
    }
}

/// Identify pre-run or execution work for live status.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum TestPhase {
    Build,
    Check,
    Discover,
    Run,
}

/// Classify a terminal test outcome without treating skipped cases as failures.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum CaseStatus {
    Passed,
    Failed,
    Skipped,
    TimedOut,
    Errored,
}

impl CaseStatus {
    /// Determine whether this terminal status prevents passing a check.
    pub fn is_failure(self) -> bool {
        match self {
            Self::Passed | Self::Skipped => false,
            Self::Failed | Self::TimedOut | Self::Errored => true,
        }
    }
}

/// Preserve an assertion failure and its optional repository source location.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TestFailure {
    pub message: String,
    #[serde(default)]
    pub path: Option<String>,
    #[serde(default)]
    pub line: Option<u32>,
}

/// Publish progress derived only from accepted events.
#[derive(Clone, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
pub struct TestProgress {
    #[serde(default)]
    pub errors: usize,
    #[serde(default)]
    pub warnings: usize,
    pub phase: Option<TestPhase>,
    /// Latest detail for the current phase, cleared when the phase changes.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub message: Option<String>,
    pub total: Option<usize>,
    pub finished: usize,
    pub failed: usize,
    pub running: Arc<[TestItemId]>,
}

/// Retain one planned case even when it never receives a terminal event.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct CaseResult {
    pub id: TestItemId,
    pub status: Option<CaseStatus>,
    pub duration_ms: Option<u64>,
    pub failures: Vec<TestFailure>,
    pub item: Option<TestItem>,
    #[serde(skip)]
    output: Option<forge_output::ToolOutputText>,
    pub output_truncated_bytes: u64,
}

/// Resident output may be attached or evicted without changing the recorded case result.
impl PartialEq for CaseResult {
    fn eq(&self, other: &Self) -> bool {
        self.id == other.id
            && self.status == other.status
            && self.duration_ms == other.duration_ms
            && self.failures == other.failures
            && self.item == other.item
            && self.output_truncated_bytes == other.output_truncated_bytes
    }
}

impl Eq for CaseResult {}

impl CaseResult {
    /// Borrow the transient output while this case remains resident.
    pub fn output(&self) -> Option<&forge_output::ToolOutputText> {
        self.output.as_ref()
    }

    /// Record a validated chunk of captured case output.
    pub fn append_output(&mut self, text: &str) {
        self.output
            .get_or_insert_with(Default::default)
            .push_str(text);
    }

    /// Restore the matched capture without copying bytes into serialized evidence.
    pub fn restore_output(&mut self, captured: Option<forge_output::ToolOutputText>) {
        self.output = captured;
    }
}

/// Preserve the result and failure causes of one adapter test run.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct TestRunResult {
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub diagnostics: Vec<Diagnostic>,
    #[serde(default, skip_serializing_if = "BTreeMap::is_empty")]
    pub truncated: BTreeMap<Severity, usize>,
    pub selection: TestSelection,
    /// Preserve the discovered hierarchy used to group cases without interpreting IDs.
    pub items: Vec<TestItem>,
    pub widened: Option<String>,
    pub cases: Vec<CaseResult>,
    pub not_found: Vec<TestItemId>,
    pub error: Option<String>,
    pub protocol_error: Option<String>,
    pub exit: Option<i32>,
    pub cancelled: bool,
    pub unsupported: bool,
    pub output_truncated_bytes: u64,
}

impl TestRunResult {
    /// Map validated coverage and process termination to the existing check state.
    pub fn state(&self) -> CheckState {
        if self.cancelled {
            return CheckState::Interrupted;
        }
        if self.protocol_error.is_some() || self.unsupported {
            return CheckState::ConfigurationError;
        }
        if self.error.is_some()
            || has_errors(&self.diagnostics, &self.truncated)
            || !self.not_found.is_empty()
            || self
                .cases
                .iter()
                .any(|case| case.status.is_none_or(CaseStatus::is_failure))
        {
            return CheckState::Failed;
        }
        if self.cases.is_empty() {
            return if self.selection.ids.is_empty() && !self.selection.affected.is_empty() {
                CheckState::Skipped
            } else {
                CheckState::Failed
            };
        }
        CheckState::Passed
    }
}

/// Create a result slot for a case that has not finished.
pub fn pending_case(id: TestItemId, item: Option<TestItem>) -> Result<CaseResult, AdapterError> {
    if item.as_ref().is_some_and(|item| !item.case) {
        return Err(AdapterError::Protocol(
            "planned case is marked as a group".into(),
        ));
    }
    Ok(CaseResult {
        id,
        status: None,
        duration_ms: None,
        failures: Vec::new(),
        item,
        output: None,
        output_truncated_bytes: 0,
    })
}

/// Publish observed diagnostic and target counts, without inventing a processed set.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct DiagnosticProgress {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub message: Option<String>,
    pub phase: Option<TestPhase>,
    pub targets_total: Option<usize>,
    pub targets_finished: usize,
    pub errors: usize,
    pub warnings: usize,
}

/// Count reported outcomes without claiming an unknown processed-file total.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct FormatProgress {
    #[serde(default)]
    pub errors: usize,
    #[serde(default)]
    pub warnings: usize,
    pub phase: Option<TestPhase>,
    pub total: Option<usize>,
    pub reported: usize,
    pub unformatted: usize,
}
