use super::super::contract::{ITEM_LIMIT, validate_path};
use super::super::{AdapterError, PathSelection, RunExit};
use super::TestPhase;
use super::common::text_retain;
use forge_checks::results::{
    Diagnostic, DiagnosticProgress, DiagnosticResult, Severity, TargetId, TargetResult,
    TargetStatus,
};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet};

const DIAGNOSTIC_LIMIT: usize = 5_000;
const TEXT_LIMIT: usize = 16 * 1024 * 1024;

/// Restrict diagnostics to the categories that implement this contract.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum DiagnosticCategory {
    TypeCheck,
    Lint,
    Build,
}

/// Describe the typed event stream shared by typecheck, lint, and build.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "event", rename_all = "snake_case")]
pub enum DiagnosticEvent {
    Phase {
        name: TestPhase,
        #[serde(default)]
        message: Option<String>,
    },
    Plan {
        #[serde(default)]
        targets: Option<Vec<TargetId>>,
        #[serde(default)]
        widened: Option<String>,
    },
    TargetStarted {
        id: TargetId,
    },
    TargetFinished {
        id: TargetId,
        status: TargetStatus,
        #[serde(default)]
        duration_ms: Option<u64>,
    },
    Diagnostic(Diagnostic),
    Artifact {
        path: String,
        #[serde(default)]
        kind: Option<String>,
    },
    Output {
        text: String,
    },
    Error {
        message: String,
    },
    Complete,
    Unsupported,
    #[serde(other)]
    Unknown,
}

/// Validate diagnostic streams and retain bounded results while counting all severities.
pub struct DiagnosticSink {
    category: DiagnosticCategory,
    selection: PathSelection,
    targets: BTreeMap<TargetId, TargetResult>,
    started: BTreeSet<TargetId>,
    declared_targets: bool,
    plan_seen: bool,
    target_seen: bool,
    complete: bool,
    unsupported: bool,
    record_count: usize,
    phase: Option<TestPhase>,
    widened: Option<String>,
    message: Option<String>,
    findings: DiagnosticCollection,
    artifacts: Vec<(String, Option<String>)>,
    error: Option<String>,
    protocol_error: Option<String>,
    progress_sender: Option<tokio::sync::watch::Sender<DiagnosticProgress>>,
}

impl DiagnosticSink {
    /// Create a sink for one category and normalized repository path selection.
    pub fn new(
        category: DiagnosticCategory,
        mut selection: PathSelection,
    ) -> Result<Self, AdapterError> {
        selection.normalize()?;
        Ok(Self {
            category,
            selection,
            targets: BTreeMap::new(),
            started: BTreeSet::new(),
            declared_targets: false,
            plan_seen: false,
            target_seen: false,
            complete: false,
            unsupported: false,
            record_count: 0,
            phase: None,
            widened: None,
            message: None,
            findings: DiagnosticCollection::default(),
            artifacts: Vec::new(),
            error: None,
            protocol_error: None,
            progress_sender: None,
        })
    }

    /// Validate an event and latch failures before publishing resulting progress.
    pub fn accept(&mut self, event: DiagnosticEvent) -> Result<(), AdapterError> {
        let result = self.event_accept(event);
        if let Err(error) = &result {
            super::common::record_message(&mut self.protocol_error, error.to_string());
        }
        if let Some(sender) = &self.progress_sender {
            sender.send_replace(self.progress());
        }
        result
    }

    /// Decode a complete JSON record through the shared bounded transport parser.
    pub fn accept_line(&mut self, line: &str) -> Result<(), AdapterError> {
        match super::common::decode(line.as_bytes()) {
            Ok(event) => self.accept(event),
            Err(error) => {
                self.failure(&error);
                Err(error)
            }
        }
    }

    /// Subscribe to accepted progress without exposing mutable sink state.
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
            targets_total: self.declared_targets.then_some(self.targets.len()),
            targets_finished: self
                .targets
                .values()
                .filter(|target| target.status.is_some())
                .count(),
            errors: self.findings.count(Severity::Error),
            warnings: self.findings.count(Severity::Warning),
        }
    }

    /// Retain an owned process or protocol failure without discarding earlier diagnostics.
    pub fn failure(&mut self, error: &AdapterError) {
        match error {
            AdapterError::Protocol(message) => {
                super::common::record_message(&mut self.protocol_error, message.clone());
            }
            AdapterError::ProtocolSource { message, source } => {
                super::common::record_message(
                    &mut self.protocol_error,
                    format!("{message}: {source}"),
                );
            }
            AdapterError::Unsupported(_) => {
                let _ = self.accept(DiagnosticEvent::Unsupported);
            }
            AdapterError::Cancelled => {}
            AdapterError::Launch(_)
            | AdapterError::ToolLaunch { .. }
            | AdapterError::Command { .. }
            | AdapterError::Selection(_)
            | AdapterError::SelectionSource { .. }
            | AdapterError::Storage(_)
            | AdapterError::Process(_)
            | AdapterError::Source { .. }
            | AdapterError::Combined { .. }
            | AdapterError::InactivityTimeout
            | AdapterError::Timeout => {
                super::common::record_execution_failure(&mut self.error, error);
            }
        }
    }

    /// Reconcile completion and exit independently from diagnostic severity and target coverage.
    pub fn finish(mut self, exit: Option<RunExit>, cancelled: bool) -> DiagnosticResult {
        if !cancelled && !self.unsupported {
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
            selection: self.selection,
            widened: self.widened,
            targets: self.targets.into_values().collect(),
            diagnostics: self.findings.diagnostics,
            truncated: self.findings.truncated,
            truncated_bytes: self.findings.truncated_bytes,
            artifacts: self.artifacts,
            error: self.error,
            protocol_error: self.protocol_error,
            exit: exit.and_then(|exit| exit.code),
            cancelled,
            unsupported: self.unsupported,
        }
    }

    /// Enforce ordering and validate each record before retaining its effect.
    fn event_accept(&mut self, event: DiagnosticEvent) -> Result<(), AdapterError> {
        if self.complete || self.unsupported || self.protocol_error.is_some() {
            return Err(AdapterError::Protocol(
                "event received after terminal record or protocol failure".into(),
            ));
        }
        self.record_count += 1;
        match event {
            DiagnosticEvent::Unknown | DiagnosticEvent::Output { .. } => {}
            DiagnosticEvent::Phase { name, message } => {
                self.phase = Some(name);
                self.message = message;
            }
            DiagnosticEvent::Plan { targets, widened } => {
                if self.plan_seen || self.target_seen {
                    return Err(AdapterError::Protocol(
                        "duplicate or late diagnostic plan".into(),
                    ));
                }
                let mut declared = BTreeMap::new();
                if let Some(targets) = &targets {
                    if targets.len() > ITEM_LIMIT {
                        return Err(AdapterError::Protocol(
                            "diagnostic target limit exceeded".into(),
                        ));
                    }
                    for id in targets {
                        if declared
                            .insert(
                                id.clone(),
                                TargetResult {
                                    id: id.clone(),
                                    status: None,
                                    duration_ms: None,
                                },
                            )
                            .is_some()
                        {
                            return Err(AdapterError::Protocol(
                                "duplicate planned diagnostic target".into(),
                            ));
                        }
                    }
                }
                self.targets = declared;
                self.declared_targets = targets.is_some();
                self.plan_seen = true;
                self.widened = widened;
            }
            DiagnosticEvent::TargetStarted { id } => {
                let target = self.target_get(&id)?;
                if target.status.is_some() || !self.started.insert(id) {
                    return Err(AdapterError::Protocol(
                        "duplicate or late target start".into(),
                    ));
                }
                self.target_seen = true;
            }
            DiagnosticEvent::TargetFinished {
                id,
                status,
                duration_ms,
            } => {
                let target = self.target_get(&id)?;
                if target.status.is_some() {
                    return Err(AdapterError::Protocol("duplicate target finish".into()));
                }
                target.status = Some(status);
                target.duration_ms = duration_ms;
                self.target_seen = true;
            }
            DiagnosticEvent::Diagnostic(diagnostic) => {
                if self.declared_targets
                    && diagnostic
                        .target
                        .as_ref()
                        .is_some_and(|id| !self.targets.contains_key(id))
                {
                    return Err(AdapterError::Protocol(
                        "diagnostic references an unplanned target".into(),
                    ));
                }
                self.findings.accept(diagnostic)?;
            }
            DiagnosticEvent::Artifact { path, kind } => {
                if self.category != DiagnosticCategory::Build {
                    return Err(AdapterError::Protocol(
                        "artifacts require the build category".into(),
                    ));
                }
                validate_path(&path)?;
                if self.artifacts.len() >= ITEM_LIMIT {
                    return Err(AdapterError::Protocol(
                        "build artifact limit exceeded".into(),
                    ));
                }
                self.artifacts.push((path, kind));
            }
            DiagnosticEvent::Error { message } => {
                super::common::record_message(&mut self.error, message);
            }
            DiagnosticEvent::Complete => self.complete = true,
            DiagnosticEvent::Unsupported => {
                if self.record_count != 1 {
                    return Err(AdapterError::Protocol(
                        "unsupported must be the only event".into(),
                    ));
                }
                self.unsupported = true;
            }
        }
        Ok(())
    }

    /// Admit an observed target only when it agrees with a declared target set.
    fn target_get(&mut self, id: &TargetId) -> Result<&mut TargetResult, AdapterError> {
        if !self.targets.contains_key(id) {
            if self.declared_targets {
                return Err(AdapterError::Protocol(format!(
                    "unplanned diagnostic target: {}",
                    id.as_str()
                )));
            }
            if self.targets.len() >= ITEM_LIMIT {
                return Err(AdapterError::Protocol(
                    "diagnostic target limit exceeded".into(),
                ));
            }
            self.targets.insert(
                id.clone(),
                TargetResult {
                    id: id.clone(),
                    status: None,
                    duration_ms: None,
                },
            );
        }
        Ok(self
            .targets
            .get_mut(id)
            .expect("validated diagnostic target"))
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
            target: None,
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
        let mut sink =
            DiagnosticSink::new(DiagnosticCategory::Lint, PathSelection::default()).unwrap();
        for _ in 0..DIAGNOSTIC_LIMIT {
            sink.accept(DiagnosticEvent::Diagnostic(diagnostic(
                Severity::Warning,
                "warning".into(),
            )))
            .unwrap();
        }
        sink.accept(DiagnosticEvent::Diagnostic(diagnostic(
            Severity::Error,
            "hidden error".into(),
        )))
        .unwrap();
        assert_eq!(sink.progress().errors, 1);
        assert_eq!(sink.progress().warnings, DIAGNOSTIC_LIMIT);
        sink.accept(DiagnosticEvent::Complete).unwrap();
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

        let mut sink =
            DiagnosticSink::new(DiagnosticCategory::Lint, PathSelection::default()).unwrap();
        for _ in 0..3 {
            sink.accept(DiagnosticEvent::Diagnostic(diagnostic(
                Severity::Error,
                "é".repeat(3 * 1024 * 1024),
            )))
            .unwrap();
        }
        sink.accept(DiagnosticEvent::Complete).unwrap();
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
