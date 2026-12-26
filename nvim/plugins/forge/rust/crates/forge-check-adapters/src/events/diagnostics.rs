use super::super::contract::{ITEM_LIMIT, validate_path};
use super::super::{AdapterError, RunExit};
use super::TestPhase;
use super::common::{record_failure, record_message, text_retain};
use forge_checks::results::{Diagnostic, DiagnosticProgress, DiagnosticResult, Severity};
use std::collections::BTreeMap;

const DIAGNOSTIC_LIMIT: usize = 5_000;
const TEXT_LIMIT: usize = 16 * 1024 * 1024;

/// Collect bounded findings and build outputs from one Cargo run.
#[derive(Default)]
pub struct DiagnosticSink {
    complete: bool,
    phase: Option<TestPhase>,
    message: Option<String>,
    findings: DiagnosticCollection,
    artifacts: Vec<(String, Option<String>)>,
    error: Option<String>,
    protocol_error: Option<String>,
    progress_sender: Option<tokio::sync::watch::Sender<DiagnosticProgress>>,
}

impl DiagnosticSink {
    /// Create an empty sink for one run.
    pub fn new() -> Self {
        Self::default()
    }

    /// Subscribe to progress without exposing mutable sink state.
    pub fn progress_subscribe(&mut self) -> tokio::sync::watch::Receiver<DiagnosticProgress> {
        let (sender, receiver) = tokio::sync::watch::channel(self.progress());
        self.progress_sender = Some(sender);
        receiver
    }

    /// Get exact counts, including diagnostics omitted from retained history.
    pub fn progress(&self) -> DiagnosticProgress {
        DiagnosticProgress {
            phase: self.phase,
            message: self.message.clone(),
            errors: self.findings.count(Severity::Error),
            warnings: self.findings.count(Severity::Warning),
        }
    }

    /// Show the current phase and the package it is working on.
    pub fn phase(&mut self, phase: TestPhase, message: Option<String>) {
        self.phase = Some(phase);
        self.message = message;
        self.publish();
    }

    /// Retain a finding after checking that its locations stay inside the repository.
    pub fn diagnostic(&mut self, diagnostic: Diagnostic) -> Result<(), AdapterError> {
        self.findings.accept(diagnostic)?;
        self.publish();
        Ok(())
    }

    /// Retain a repository-relative build output.
    pub fn artifact(&mut self, path: String, kind: &str) -> Result<(), AdapterError> {
        validate_path(&path)?;
        if self.artifacts.len() >= ITEM_LIMIT {
            return Err(AdapterError::Protocol(
                "build artifact limit exceeded".into(),
            ));
        }
        self.artifacts.push((path, Some(kind.into())));
        Ok(())
    }

    /// Record a run error that the tool did not report as a diagnostic.
    pub fn error(&mut self, message: String) {
        record_message(&mut self.error, message);
    }

    /// Mark the tool's output as fully read.
    pub fn complete(&mut self) {
        self.complete = true;
    }

    /// Retain a process or protocol failure without discarding earlier diagnostics.
    pub fn failure(&mut self, error: &AdapterError) {
        record_failure(&mut self.error, &mut self.protocol_error, error);
    }

    /// Compare the final record with the exit status independently of diagnostic severity.
    pub fn finish(mut self, exit: Option<RunExit>, cancelled: bool) -> DiagnosticResult {
        if !cancelled {
            if !self.complete && self.error.is_none() {
                self.protocol_error
                    .get_or_insert_with(|| "diagnostic stream is missing complete".into());
            }
            match exit {
                Some(RunExit {
                    success: false,
                    code,
                }) if self.error.is_none() && self.findings.count(Severity::Error) == 0 => {
                    self.error = Some(format!(
                        "the tool exited with status {code:?} without reporting an error"
                    ));
                }
                None if self.error.is_none() => {
                    self.error = Some("diagnostic process did not return an exit status".into());
                }
                Some(_) | None => {}
            }
        }
        DiagnosticResult {
            diagnostics: self.findings.diagnostics,
            truncated: self.findings.truncated,
            truncated_bytes: self.findings.truncated_bytes,
            artifacts: self.artifacts,
            error: self.error,
            protocol_error: self.protocol_error,
            exit: exit.and_then(|exit| exit.code),
            cancelled,
        }
    }

    fn publish(&self) {
        if let Some(sender) = &self.progress_sender {
            sender.send_replace(self.progress());
        }
    }
}

/// Count accepted findings independently from retained detail in every command category.
#[derive(Default)]
pub(super) struct DiagnosticCollection {
    pub(super) diagnostics: Vec<Diagnostic>,
    pub(super) truncated: BTreeMap<Severity, usize>,
    pub(super) truncated_bytes: u64,
    counts: BTreeMap<Severity, usize>,
    retained_bytes: usize,
}

impl DiagnosticCollection {
    pub(super) fn count(&self, severity: Severity) -> usize {
        self.counts.get(&severity).copied().unwrap_or_default()
    }

    pub(super) fn accept(&mut self, mut diagnostic: Diagnostic) -> Result<(), AdapterError> {
        diagnostic_validate(&diagnostic)?;
        *self.counts.entry(diagnostic.severity).or_default() += 1;
        if self.diagnostics.len() >= DIAGNOSTIC_LIMIT {
            *self.truncated.entry(diagnostic.severity).or_default() += 1;
            self.truncated_bytes += diagnostic_text_retain(&mut diagnostic, &mut 0);
        } else {
            let mut remaining = TEXT_LIMIT - self.retained_bytes;
            self.truncated_bytes += diagnostic_text_retain(&mut diagnostic, &mut remaining);
            self.retained_bytes = TEXT_LIMIT - remaining;
            self.diagnostics.push(diagnostic);
        }
        Ok(())
    }
}

/// Validate location ownership before truncation can remove diagnostic text.
fn diagnostic_validate(diagnostic: &Diagnostic) -> Result<(), AdapterError> {
    let primary = (&diagnostic.path, &diagnostic.range);
    let related = diagnostic
        .related
        .iter()
        .map(|note| (&note.path, &note.range));
    for (path, range) in std::iter::once(primary).chain(related) {
        if let Some(path) = path {
            validate_path(path)?;
        } else if range.is_some() {
            return Err(AdapterError::Protocol(
                "diagnostic range requires a repository path".into(),
            ));
        }
    }
    for fix in &diagnostic.fixes {
        for edit in &fix.edits {
            validate_path(&edit.path)?;
        }
    }
    Ok(())
}

/// Bound retained text on UTF-8 boundaries while retaining severity and location metadata.
fn diagnostic_text_retain(diagnostic: &mut Diagnostic, remaining: &mut usize) -> u64 {
    let mut omitted = text_retain(&mut diagnostic.message, remaining);
    for text in [
        &mut diagnostic.code,
        &mut diagnostic.source,
        &mut diagnostic.rendered,
    ]
    .into_iter()
    .flatten()
    {
        omitted += text_retain(text, remaining);
    }
    for note in &mut diagnostic.related {
        omitted += text_retain(&mut note.message, remaining);
    }
    omitted +=
        forge_checks::results::SuggestedFix::retain_complete(&mut diagnostic.fixes, remaining)
            as u64;
    omitted
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_checks::CheckState;

    fn diagnostic(severity: Severity, message: String) -> Diagnostic {
        Diagnostic {
            severity,
            message,
            path: None,
            range: None,
            code: None,
            source: None,
            rendered: None,
            fixes: vec![],
            related: vec![],
        }
    }

    /// Exercise the private text budget without allocating a full command log.
    #[test]
    fn grouped_edits_are_retained_only_when_every_replacement_fits() {
        use forge_checks::results::{
            RelatedInformation, SourcePosition, SourceRange, SuggestedFix, TextEdit,
        };

        let mut finding = diagnostic(Severity::Error, "move".into());
        finding.related.push(RelatedInformation {
            message: "note".into(),
            path: None,
            range: None,
        });
        let edit = TextEdit {
            path: "src/lib.rs".into(),
            range: SourceRange::new(SourcePosition::new(1, 1).unwrap(), None).unwrap(),
            replacement: "é".into(),
        };
        finding.fixes.push(SuggestedFix {
            message: "fix".into(),
            applicability: Some("maybe".into()),
            edits: vec![edit.clone(), edit],
        });

        let mut exact = finding.clone();
        let mut remaining = 20;
        assert_eq!(diagnostic_text_retain(&mut exact, &mut remaining), 0);
        assert_eq!(remaining, 0);
        assert_eq!(exact, finding);

        let mut remaining = 19;
        assert_eq!(diagnostic_text_retain(&mut finding, &mut remaining), 12);
        assert_eq!(remaining, 11);
        assert!(finding.fixes.is_empty());
    }

    /// Preserve exact severity counts and failure status after both retention limits.
    #[test]
    fn truncation_never_hides_error_diagnostics() {
        let mut sink = DiagnosticSink::new();
        for _ in 0..DIAGNOSTIC_LIMIT {
            sink.diagnostic(diagnostic(Severity::Warning, "warning".into()))
                .unwrap();
        }
        sink.diagnostic(diagnostic(Severity::Error, "hidden error".into()))
            .unwrap();
        assert_eq!(sink.progress().errors, 1);
        assert_eq!(sink.progress().warnings, DIAGNOSTIC_LIMIT);
        sink.complete();
        let run = sink.finish(
            Some(RunExit {
                code: Some(0),
                success: true,
            }),
            false,
        );
        assert_eq!(run.diagnostics.len(), DIAGNOSTIC_LIMIT);
        assert_eq!(run.truncated[&Severity::Error], 1);
        assert_eq!(run.state(), CheckState::Failed);

        let mut sink = DiagnosticSink::new();
        for _ in 0..3 {
            sink.diagnostic(diagnostic(Severity::Error, "é".repeat(3 * 1024 * 1024)))
                .unwrap();
        }
        sink.complete();
        let run = sink.finish(
            Some(RunExit {
                code: Some(0),
                success: true,
            }),
            false,
        );
        assert_eq!(
            run.diagnostics
                .iter()
                .map(|item| item.message.len())
                .sum::<usize>(),
            TEXT_LIMIT
        );
        assert_eq!(run.truncated_bytes, 2 * 1024 * 1024);
        assert_eq!(run.state(), CheckState::Failed);
    }
}
