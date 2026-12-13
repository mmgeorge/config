mod common;
mod diagnostics;
mod format;
mod test;

pub use common::JsonLines;
pub use diagnostics::{DiagnosticCategory, DiagnosticEvent, DiagnosticSink};
pub use forge_checks::results::{
    CaseResult, CaseStatus, DiagnosticProgress, FormatProgress, TestFailure, TestPhase,
    TestProgress, TestRunResult,
};
pub use forge_checks::results::{
    Diagnostic, DiagnosticResult, FormatFileResult, FormatOperation, FormatResult, FormatStatus,
    RelatedInformation, Severity, SourcePosition, SourceRange, SuggestedFix, TargetId,
    TargetResult, TargetStatus, TextEdit,
};
pub use format::{FormatEvent, FormatSink};
pub use test::{TestEvent, TestEventSink};
