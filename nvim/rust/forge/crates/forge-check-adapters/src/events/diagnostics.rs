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
    diagnostics: Vec<Diagnostic>,
    counts: BTreeMap<Severity, usize>,
    truncated: BTreeMap<Severity, usize>,
    retained_bytes: usize,
    truncated_bytes: u64,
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
            diagnostics: Vec::new(),
            counts: BTreeMap::new(),
            truncated: BTreeMap::new(),
            retained_bytes: 0,
            truncated_bytes: 0,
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
            self.protocol_error.get_or_insert_with(|| error.to_string());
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
            targets_total: self.declared_targets.then_some(self.targets.len()),
            targets_finished: self
                .targets
                .values()
                .filter(|target| target.status.is_some())
                .count(),
            errors: self
                .counts
                .get(&Severity::Error)
                .copied()
                .unwrap_or_default(),
            warnings: self
                .counts
                .get(&Severity::Warning)
                .copied()
                .unwrap_or_default(),
        }
    }

    /// Retain an owned process or protocol failure without discarding earlier diagnostics.
    pub fn failure(&mut self, error: &AdapterError) {
        match error {
            AdapterError::Protocol(message) => {
                self.protocol_error.get_or_insert_with(|| message.clone());
            }
            AdapterError::Unsupported(_) => {
                let _ = self.accept(DiagnosticEvent::Unsupported);
            }
            AdapterError::Cancelled => {}
            AdapterError::Launch(_)
            | AdapterError::ToolLaunch { .. }
            | AdapterError::Command { .. }
            | AdapterError::Selection(_)
            | AdapterError::Storage(_)
            | AdapterError::Process(_)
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
                }) if self.error.is_none()
                    && self
                        .counts
                        .get(&Severity::Error)
                        .copied()
                        .unwrap_or_default()
                        == 0 =>
                {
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
            diagnostics: self.diagnostics,
            truncated: self.truncated,
            truncated_bytes: self.truncated_bytes,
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
            DiagnosticEvent::Phase { name, .. } => self.phase = Some(name),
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
            DiagnosticEvent::Diagnostic(mut diagnostic) => {
                diagnostic_validate(&diagnostic)?;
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
                *self.counts.entry(diagnostic.severity).or_default() += 1;
                let keep = self.diagnostics.len() < DIAGNOSTIC_LIMIT;
                let mut remaining = if keep {
                    TEXT_LIMIT.saturating_sub(self.retained_bytes)
                } else {
                    0
                };
                let before = remaining;
                self.truncated_bytes += diagnostic_text_retain(&mut diagnostic, &mut remaining);
                self.retained_bytes += before - remaining;
                if keep {
                    self.diagnostics.push(diagnostic);
                } else {
                    *self.truncated.entry(diagnostic.severity).or_default() += 1;
                }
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
                self.error.get_or_insert(message);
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

/// Validate location ownership before truncation can remove diagnostic text.
fn diagnostic_validate(diagnostic: &Diagnostic) -> Result<(), AdapterError> {
    if let Some(path) = &diagnostic.path {
        validate_path(path)?;
    }
    if diagnostic.range.is_some() && diagnostic.path.is_none() {
        return Err(AdapterError::Protocol(
            "diagnostic range requires a repository path".into(),
        ));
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
    for fix in &mut diagnostic.fixes {
        omitted += text_retain(&mut fix.message, remaining);
        for edit in &mut fix.edits {
            omitted += text_retain(&mut edit.replacement, remaining);
        }
    }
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
        }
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
