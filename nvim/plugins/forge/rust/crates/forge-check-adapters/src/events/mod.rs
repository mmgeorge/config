mod common;
mod diagnostics;
mod format;
mod test;

pub(crate) use {common::JsonLines, forge_checks::results::TestFailure};
pub use {
  diagnostics::DiagnosticSink,
  forge_checks::results::{
    CaseStatus, Diagnostic, DiagnosticProgress, DiagnosticResult, FormatOperation, FormatResult,
    FormatStatus, Severity, TestPhase, TestRunResult,
  },
  format::FormatSink,
  test::{TestEvent, TestEventSink},
};
