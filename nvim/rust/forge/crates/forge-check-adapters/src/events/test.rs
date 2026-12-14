use super::super::contract::{ITEM_LIMIT, validate_path, validate_tree};
use super::super::{AdapterError, RunExit, TestItem, TestItemId, TestSelection};
use super::diagnostics::DiagnosticCollection;
#[cfg(test)]
use forge_checks::CheckState;
use forge_checks::results::{
    CaseResult, CaseStatus, Diagnostic, Severity, TestFailure, TestPhase, TestProgress,
    TestRunResult, pending_case,
};
use serde::{Deserialize, Serialize};
use std::{
    collections::{BTreeMap, BTreeSet},
    path::Path,
    sync::Arc,
};

const OUTPUT_LIMIT: usize = 16 * 1024 * 1024;
const CASE_OUTPUT_LIMIT: usize = 1024 * 1024;

/// Describe a test run event independently of its originating tool.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "event", rename_all = "snake_case")]
pub enum TestEvent {
    Phase {
        name: TestPhase,
        #[serde(default)]
        message: Option<String>,
    },
    Plan {
        cases: Vec<TestItemId>,
        #[serde(default)]
        widened: Option<String>,
        #[serde(default)]
        items: Vec<TestItem>,
    },
    /// Add a collected batch without publishing a final total.
    Collected {
        items: Vec<TestItem>,
    },
    /// Seal incremental collection before completing the run.
    CollectionFinished,
    Started {
        id: TestItemId,
    },
    Output {
        #[serde(default)]
        id: Option<TestItemId>,
        text: String,
    },
    Finished {
        id: TestItemId,
        status: CaseStatus,
        #[serde(default)]
        duration_ms: Option<u64>,
        #[serde(default)]
        failures: Vec<TestFailure>,
    },
    Diagnostic(Diagnostic),
    Error {
        message: String,
    },
    Complete,
    Unsupported,
    #[serde(other)]
    Unknown,
}

/// Validate the event lifecycle and retain bounded output for one test run.
pub struct TestEventSink {
    selection: TestSelection,
    cases: BTreeMap<TestItemId, CaseResult>,
    items: BTreeMap<TestItemId, TestItem>,
    running: BTreeSet<TestItemId>,
    plan: TestPlan,
    complete: bool,
    unsupported: bool,
    record_count: usize,
    findings: DiagnosticCollection,
    widened: Option<String>,
    progress: Arc<TestProgress>,
    error: Option<String>,
    protocol_error: Option<String>,
    retained_bytes: usize,
    case_bytes: BTreeMap<TestItemId, usize>,
    output_truncated_bytes: u64,
    progress_sender: Option<tokio::sync::watch::Sender<Arc<TestProgress>>>,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum TestPlan {
    Pending,
    Collecting,
    Sealed,
}

impl TestEventSink {
    /// Create a sink for an admitted selection and private command output directory.
    pub fn new(
        mut selection: TestSelection,
        _output_directory: &Path,
    ) -> Result<Self, AdapterError> {
        selection.normalize()?;
        Ok(Self {
            selection,
            cases: BTreeMap::new(),
            items: BTreeMap::new(),
            running: BTreeSet::new(),
            plan: TestPlan::Pending,
            complete: false,
            unsupported: false,
            record_count: 0,
            findings: DiagnosticCollection::default(),
            widened: None,
            progress: Arc::default(),
            error: None,
            protocol_error: None,
            retained_bytes: 0,
            case_bytes: BTreeMap::new(),
            output_truncated_bytes: 0,
            progress_sender: None,
        })
    }

    /// Accept a typed event, latching any protocol failure for final reconciliation.
    pub fn accept(&mut self, event: TestEvent) -> Result<(), AdapterError> {
        let result = self.event_accept(event);
        if let Err(error) = &result {
            super::common::record_message(&mut self.protocol_error, error.to_string());
        }
        if let Some(sender) = &self.progress_sender {
            // Output-only records still renew inactivity without replacing the progress snapshot.
            sender.send_replace(self.progress());
        }
        result
    }

    /// Subscribe to accepted progress without sharing mutable event state.
    pub fn progress_subscribe(&mut self) -> tokio::sync::watch::Receiver<Arc<TestProgress>> {
        let (sender, receiver) = tokio::sync::watch::channel(self.progress());
        self.progress_sender = Some(sender);
        receiver
    }

    /// Retain an adapter failure before reconciling its partial results.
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
            AdapterError::Cancelled => {}
            AdapterError::Unsupported(_) => {
                self.unsupported = true;
            }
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

    /// Decode one complete JSON object and accept its typed event.
    pub fn accept_line(&mut self, line: &str) -> Result<(), AdapterError> {
        match super::common::decode(line.as_bytes()) {
            Ok(event) => self.accept(event),
            Err(error) => {
                super::common::record_message(&mut self.protocol_error, error.to_string());
                Err(error)
            }
        }
    }

    /// Get live counts without inferring a plan from observed case output.
    pub fn progress(&self) -> Arc<TestProgress> {
        Arc::clone(&self.progress)
    }

    /// Reconcile completion, requested coverage, and process exit while retaining partial results.
    pub fn finish(mut self, exit: Option<RunExit>, cancelled: bool) -> TestRunResult {
        let covered = self.covered_items();
        let not_found = self
            .selection
            .ids
            .iter()
            .filter(|requested| !covered.contains(*requested))
            .cloned()
            .collect();
        if !cancelled && !self.unsupported {
            if self.error.is_none() && (self.plan != TestPlan::Sealed || !self.complete) {
                super::common::record_message(
                    &mut self.protocol_error,
                    "test stream is missing plan or complete",
                );
            }
            let failed = self
                .cases
                .values()
                .any(|case| case.status.is_none_or(CaseStatus::is_failure));
            match exit {
                Some(RunExit { success: true, .. }) if failed && self.error.is_none() => {
                    self.protocol_error.get_or_insert_with(|| {
                        "successful exit with failed or unfinished cases".into()
                    });
                }
                Some(RunExit {
                    success: false,
                    code,
                }) if self.error.is_none() => {
                    self.error = Some(format!("test process exited unsuccessfully ({code:?})"));
                }
                None if self.error.is_none() => {
                    self.error = Some("test process did not return an exit status".into());
                }
                Some(_) | None => {}
            }
        }
        TestRunResult {
            items: self.items.into_values().collect(),
            selection: self.selection,
            widened: self.widened,
            diagnostics: self.findings.diagnostics,
            truncated: self.findings.truncated,
            cases: self.cases.into_values().collect(),
            not_found,
            error: self.error,
            protocol_error: self.protocol_error,
            exit: exit.and_then(|exit| exit.code),
            cancelled,
            unsupported: self.unsupported,
            output_truncated_bytes: self.output_truncated_bytes + self.findings.truncated_bytes,
        }
    }

    /// Enforce ordering and validate an event before publishing any resulting progress.
    fn event_accept(&mut self, event: TestEvent) -> Result<(), AdapterError> {
        if self.complete || self.unsupported || self.protocol_error.is_some() {
            return Err(AdapterError::Protocol(
                "event received after terminal record or protocol failure".into(),
            ));
        }
        self.record_count += 1;
        match event {
            TestEvent::Unknown => Ok(()),
            TestEvent::Diagnostic(diagnostic) => {
                self.findings.accept(diagnostic)?;
                let progress = Arc::make_mut(&mut self.progress);
                progress.errors = self.findings.count(Severity::Error);
                progress.warnings = self.findings.count(Severity::Warning);
                Ok(())
            }
            TestEvent::Phase { name, message } => {
                if self.progress.phase != Some(name) || self.progress.message != message {
                    let progress = Arc::make_mut(&mut self.progress);
                    progress.phase = Some(name);
                    progress.message = message;
                }
                Ok(())
            }
            TestEvent::Plan {
                cases,
                widened,
                items,
            } => self.plan_accept(cases, widened, items),
            TestEvent::Collected { items } => self.collection_accept(items),
            TestEvent::CollectionFinished => {
                if self.plan == TestPlan::Sealed {
                    return Err(AdapterError::Protocol(
                        "test collection already sealed".into(),
                    ));
                }
                self.plan_seal();
                Ok(())
            }
            TestEvent::Started { id } => {
                self.case_get(&id)?;
                if self.cases[&id].status.is_some() || !self.running.insert(id) {
                    return Err(AdapterError::Protocol(
                        "duplicate or late case start".into(),
                    ));
                }
                Arc::make_mut(&mut self.progress).running = self.running.iter().cloned().collect();
                Ok(())
            }
            TestEvent::Output { id, text } => self.output_accept(id, text),
            TestEvent::Finished {
                id,
                status,
                duration_ms,
                failures,
            } => {
                self.case_get(&id)?;
                if self.cases[&id].status.is_some() {
                    return Err(AdapterError::Protocol("duplicate case result".into()));
                }
                for failure in &failures {
                    if let Some(path) = &failure.path {
                        validate_path(path)?;
                    }
                    if failure.line == Some(0) || (failure.line.is_some() && failure.path.is_none())
                    {
                        return Err(AdapterError::Protocol(
                            "invalid test failure location".into(),
                        ));
                    }
                }
                let failures = failures
                    .into_iter()
                    .map(|mut failure| {
                        let retained = self.text_retain(&failure.message, None);
                        failure.message.truncate(retained);
                        failure
                    })
                    .collect();
                let case = self.cases.get_mut(&id).expect("case was validated above");
                case.status = Some(status);
                case.duration_ms = duration_ms;
                case.failures = failures;
                let progress = Arc::make_mut(&mut self.progress);
                progress.finished += 1;
                progress.failed += usize::from(status.is_failure());
                if self.running.remove(&id) {
                    progress.running = self.running.iter().cloned().collect();
                }
                Ok(())
            }
            TestEvent::Error { message } => {
                super::common::record_message(&mut self.error, message);
                Ok(())
            }
            TestEvent::Complete => {
                if self.error.is_none()
                    && (self.plan != TestPlan::Sealed || self.progress.finished != self.cases.len())
                {
                    return Err(AdapterError::Protocol(
                        "completion before plan or terminal case results".into(),
                    ));
                }
                self.complete = true;
                Ok(())
            }
            TestEvent::Unsupported => {
                if self.record_count != 1 {
                    return Err(AdapterError::Protocol(
                        "unsupported must be the sole event".into(),
                    ));
                }
                self.unsupported = true;
                Ok(())
            }
        }
    }

    /// Validate a complete plan before replacing the sink's coverage state.
    fn plan_accept(
        &mut self,
        cases: Vec<TestItemId>,
        widened: Option<String>,
        items: Vec<TestItem>,
    ) -> Result<(), AdapterError> {
        if self.plan != TestPlan::Pending {
            return Err(AdapterError::Protocol("duplicate test plan".into()));
        }
        if cases.len() > ITEM_LIMIT {
            return Err(AdapterError::Protocol(
                "test plan exceeds 100000 cases".into(),
            ));
        }
        validate_tree(&items)?;
        let items: BTreeMap<_, _> = items
            .into_iter()
            .map(|item| (item.id.clone(), item))
            .collect();
        let mut results = BTreeMap::new();
        for id in cases {
            let item = items.get(&id).cloned();
            let result = pending_case(id.clone(), item)?;
            if results.insert(id, result).is_some() {
                return Err(AdapterError::Protocol("duplicate planned case".into()));
            }
        }
        self.cases = results;
        self.items = items;
        self.widened = widened;
        self.plan_seal();
        Ok(())
    }

    /// Register a self-contained batch before accepting its case updates.
    fn collection_accept(&mut self, items: Vec<TestItem>) -> Result<(), AdapterError> {
        if self.plan == TestPlan::Sealed {
            return Err(AdapterError::Protocol(
                "test collection already sealed".into(),
            ));
        }
        if self.items.len().saturating_add(items.len()) > ITEM_LIMIT {
            return Err(AdapterError::Protocol(
                "test tree exceeds 100000 items".into(),
            ));
        }
        validate_tree(&items)?;
        let mut results = Vec::new();
        for item in &items {
            if self.items.contains_key(&item.id) {
                return Err(AdapterError::Protocol(format!(
                    "duplicate collected item {}",
                    item.id.as_str()
                )));
            }
            if item.case {
                results.push(pending_case(item.id.clone(), Some(item.clone()))?);
            }
        }
        self.cases
            .extend(results.into_iter().map(|case| (case.id.clone(), case)));
        self.items
            .extend(items.into_iter().map(|item| (item.id.clone(), item)));
        self.plan = TestPlan::Collecting;
        Ok(())
    }

    /// Publish the final denominator after the adapter closes collection.
    fn plan_seal(&mut self) {
        self.plan = TestPlan::Sealed;
        Arc::make_mut(&mut self.progress).total = Some(self.cases.len());
    }

    /// Require a previously announced case for case-specific events.
    fn case_get(&self, id: &TestItemId) -> Result<(), AdapterError> {
        if !self.cases.contains_key(id) {
            return Err(AdapterError::Protocol(format!(
                "unplanned case {}",
                id.as_str()
            )));
        }
        Ok(())
    }

    /// Retain case output for the live viewer.
    fn output_accept(&mut self, id: Option<TestItemId>, text: String) -> Result<(), AdapterError> {
        let Some(id) = id else {
            return Ok(());
        };
        self.case_get(&id)?;
        let retained = self.text_retain(&text, Some(&id));
        if retained != 0 {
            let case = self.cases.get_mut(&id).expect("case is in the plan");
            case.append_output(&text[..retained]);
        }
        Ok(())
    }

    /// Bound retained UTF-8 text while counting every omitted byte.
    fn text_retain(&mut self, text: &str, id: Option<&TestItemId>) -> usize {
        let available = OUTPUT_LIMIT.saturating_sub(self.retained_bytes);
        let available = match id {
            Some(id) => available
                .min(CASE_OUTPUT_LIMIT.saturating_sub(*self.case_bytes.get(id).unwrap_or(&0))),
            None => available,
        };
        let mut retained = available.min(text.len());
        while !text.is_char_boundary(retained) {
            retained -= 1;
        }
        let omitted = u64::try_from(text.len() - retained).expect("text length fits u64");
        self.retained_bytes += retained;
        self.output_truncated_bytes += omitted;
        if let Some(id) = id {
            *self.case_bytes.entry(id.clone()).or_default() += retained;
            self.cases
                .get_mut(id)
                .expect("case is in the plan")
                .output_truncated_bytes += omitted;
        }
        retained
    }

    /// Collect covered ancestors once, without interpreting adapter ID syntax.
    fn covered_items(&self) -> BTreeSet<&TestItemId> {
        let mut covered = BTreeSet::new();
        for case in self.cases.keys() {
            let mut current = case;
            while covered.insert(current) {
                match self
                    .items
                    .get(current)
                    .and_then(|item| item.parent.as_ref())
                {
                    Some(parent) => current = parent,
                    None => break,
                }
            }
        }
        covered
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Deliver fixture JSON through the real decoder and lifecycle validator.
    fn events(sink: &mut TestEventSink, records: &[&str]) {
        for record in records {
            sink.accept_line(record).unwrap();
        }
    }

    #[test]
    fn output_is_bounded_on_utf8_boundaries_without_hiding_failure() {
        let directory = tempfile::tempdir().unwrap();
        let mut sink = TestEventSink::new(TestSelection::default(), directory.path()).unwrap();
        events(&mut sink, &[r#"{"event":"plan","cases":["../../unsafe"]}"#]);
        sink.accept(TestEvent::Output {
            id: Some(TestItemId::try_from("../../unsafe".to_owned()).unwrap()),
            text: "é".repeat(CASE_OUTPUT_LIMIT),
        })
        .unwrap();
        events(
            &mut sink,
            &[
                r#"{"event":"finished","id":"../../unsafe","status":"failed"}"#,
                r#"{"event":"complete"}"#,
            ],
        );
        let result = sink.finish(
            Some(RunExit {
                code: Some(1),
                success: false,
            }),
            false,
        );
        assert_eq!(result.state(), CheckState::Failed);
        let case = &result.cases[0];
        assert_eq!(
            case.output_truncated_bytes,
            u64::try_from(CASE_OUTPUT_LIMIT).unwrap()
        );
        assert_eq!(case.output().unwrap().len(), CASE_OUTPUT_LIMIT);
        assert_eq!(std::fs::read_dir(directory.path()).unwrap().count(), 0);
    }
}
