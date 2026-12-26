use super::{CheckState, LiveCheckOutput};
use serde::{Deserialize, Serialize};

#[derive(Clone, Debug, Deserialize, Serialize)]
/// Owns one exact accepted command and its durable output identities.
pub struct CommandCheck {
    pub id: String,
    pub command: String,
    pub context: CheckCommand,
    pub state: CheckState,
    pub started_at_ms: Option<i64>,
    pub completed_at_ms: Option<i64>,
    pub exit_code: Option<i32>,
    pub error: Option<String>,
    pub output_bytes: u64,
    #[serde(skip)]
    pub live_output: LiveCheckOutput,
    #[serde(skip)]
    pub preview: String,
    /// Validated structured outcome of the adapter's category contract.
    #[serde(
        default,
        deserialize_with = "restore_result",
        skip_serializing_if = "Option::is_none"
    )]
    pub result: Option<forge_checks::adapter_result::AdapterResult>,
    /// Accepted live progress from the adapter's category contract.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub adapter_progress: Option<forge_checks::adapter_result::AdapterProgress>,
}

/// Recheck saved location ownership before surfacing paths from a restored report.
fn restore_result<'de, D: serde::Deserializer<'de>>(
    deserializer: D,
) -> Result<Option<forge_checks::adapter_result::AdapterResult>, D::Error> {
    use forge_checks::{adapter::validate_path, adapter_result::AdapterResult};
    use serde::de::Error;

    let result = Option::<AdapterResult>::deserialize(deserializer)?;
    if let Some(report) = &result {
        for finding in report.diagnostics() {
            let primary = (&finding.path, &finding.range);
            let related = finding.related.iter().map(|note| (&note.path, &note.range));
            for (path, range) in std::iter::once(primary).chain(related) {
                if let Some(path) = path {
                    validate_path(path).map_err(D::Error::custom)?;
                } else if range.is_some() {
                    return Err(D::Error::custom(
                        "diagnostic range requires a repository path",
                    ));
                }
            }
            for edit in finding.fixes.iter().flat_map(|fix| &fix.edits) {
                validate_path(&edit.path).map_err(D::Error::custom)?;
            }
        }
        if let AdapterResult::Diagnostics(build) = report {
            for (path, _) in &build.artifacts {
                validate_path(path).map_err(D::Error::custom)?;
            }
        }
    }
    Ok(result)
}

/// Compare the retained command evidence independently of its live output and preview.
impl PartialEq for CommandCheck {
    fn eq(&self, other: &Self) -> bool {
        self.id == other.id
            && self.command == other.command
            && self.context == other.context
            && self.state == other.state
            && self.started_at_ms == other.started_at_ms
            && self.completed_at_ms == other.completed_at_ms
            && self.exit_code == other.exit_code
            && self.error == other.error
            && self.output_bytes == other.output_bytes
            && self.result == other.result
            && self.adapter_progress == other.adapter_progress
    }
}

impl Eq for CommandCheck {}

/// Look up captured output while the check supervisor still owns its record.
#[derive(Clone, Default)]
pub struct LiveCheckRuns(
    std::sync::Arc<std::sync::Mutex<std::collections::HashMap<String, std::sync::Weak<CheckRun>>>>,
);

impl LiveCheckRuns {
    pub fn remember(&self, run: &std::sync::Arc<CheckRun>) {
        self.0
            .lock()
            .expect("cached check lock poisoned")
            .insert(run.id.clone(), std::sync::Arc::downgrade(run));
    }

    pub fn attach_output(&self, run: &mut CheckRun) {
        let live = self
            .0
            .lock()
            .expect("cached check lock poisoned")
            .get(&run.id)
            .and_then(std::sync::Weak::upgrade);
        let Some(live) = live.filter(|live| live.placement == run.placement) else {
            return;
        };
        for (command, captured) in run.commands.iter_mut().zip(&live.commands) {
            if command.id != captured.id {
                continue;
            }
            command.live_output = captured.live_output.clone();
            if let (
                Some(forge_checks::adapter_result::AdapterResult::Tests(result)),
                Some(forge_checks::adapter_result::AdapterResult::Tests(captured)),
            ) = (&mut command.result, &captured.result)
            {
                for (case, captured) in result.cases.iter_mut().zip(&captured.cases) {
                    if case.id == captured.id {
                        case.restore_output(captured.output().cloned());
                    }
                }
            }
        }
    }
}

/// Say that a check command wrote nothing to `streams`, such as `standard error`.
///
/// Findings, check details, and repair turns use the same sentence, so the model reads an empty
/// log as a command that printed nothing rather than as output Harness failed to save.
pub fn printed_nothing(streams: &str) -> String {
    format!("The command printed nothing on {streams}.")
}

/// Describe a command's exit for findings, such as `exit status 1` or `no exit status`.
pub(crate) fn exit_status(exit_code: Option<i32>) -> String {
    exit_code.map_or_else(
        || "no exit status".to_owned(),
        |code| format!("exit status {code}"),
    )
}

impl CommandCheck {
    /// Preserve the command failure and expose located error diagnostics to plan repair.
    pub fn findings(&self) -> Vec<String> {
        if !matches!(
            self.state,
            CheckState::Failed
                | CheckState::Blocked
                | CheckState::ConfigurationError
                | CheckState::ExecutionError
        ) {
            return Vec::new();
        }
        let exit = exit_status(self.exit_code);
        // An empty saved output reads to the model as missing evidence, so a command that printed
        // nothing is described as such instead of pointing at its empty log.
        let output = if self.output_bytes == 0 {
            printed_nothing("standard output or standard error")
        } else {
            "Use check_detail to see the command output while the run is live.".into()
        };
        let mut summary = format!(
            "{}: {:?}, {exit}. {}\n{output}",
            self.command,
            self.state,
            self.error.as_deref().unwrap_or(""),
        );
        let mut located = Vec::new();
        if let Some(result) = &self.result {
            for diagnostic in result
                .diagnostics()
                .iter()
                .filter(|diagnostic| diagnostic.severity == forge_checks::results::Severity::Error)
            {
                let message = diagnostic
                    .code
                    .as_ref()
                    .filter(|code| !code.is_empty())
                    .map_or_else(
                        || diagnostic.message.clone(),
                        |code| format!("{} [{code}]", diagnostic.message),
                    );
                if let (Some(path), Some(range)) = (&diagnostic.path, diagnostic.range) {
                    located.push(format!(
                        "{path}:{}:{}: {message}",
                        range.start().line(),
                        range.start().column()
                    ));
                } else {
                    summary.push_str("\nError: ");
                    if let Some(path) = &diagnostic.path {
                        summary.push_str(path);
                        summary.push_str(": ");
                    }
                    summary.push_str(&message);
                }
            }
            let omitted = result
                .truncated_diagnostics()
                .find(|(severity, _)| *severity == forge_checks::results::Severity::Error)
                .map_or(0, |(_, count)| count);
            if omitted > 0 {
                summary.push_str(&format!(
                    "\n{omitted} additional error diagnostics omitted; inspect saved output."
                ));
            }
            if let forge_checks::adapter_result::AdapterResult::Diagnostics(report) = result
                && report.truncated_bytes > 0
            {
                summary.push_str(&format!(
                    "\n{} bytes of diagnostic text omitted; inspect saved output.",
                    report.truncated_bytes
                ));
            }
        }
        // A format adapter reports its outcome per file; its saved command output is often empty.
        if let Some(forge_checks::adapter_result::AdapterResult::Format(result)) = &self.result {
            use forge_checks::results::FormatStatus;
            for file in &result.files {
                let status = match file.status {
                    Some(FormatStatus::Unformatted) => "Unformatted",
                    None => "Not run",
                    Some(FormatStatus::Formatted | FormatStatus::Changed) => continue,
                };
                located.push(format!("{}: {status}", file.path));
            }
        }
        let mut findings = vec![summary];
        findings.extend(located);
        findings
    }

    /// Advance only running commands and preserve their recorded finish times.
    pub fn elapsed_ms(&self, now_ms: i64) -> Option<u64> {
        let started_at_ms = self.started_at_ms?;
        let completed_at_ms = self
            .completed_at_ms
            .or_else(|| (self.state == CheckState::Running).then_some(now_ms))?;
        Some(completed_at_ms.saturating_sub(started_at_ms).max(0) as u64)
    }
}

/// Retain a check run and its command results.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct CheckRun {
    pub id: String,
    /// Destination and source position captured before check execution begins.
    #[serde(rename = "owner")]
    pub placement: Box<crate::timeline::TimelinePlacement>,
    pub revision: u32,
    pub context: CheckRunContext,
    pub lifecycle: Vec<CheckEvent>,
    pub workspace: String,
    pub started_at_ms: i64,
    pub completed_at_ms: Option<i64>,
    pub state: CheckState,
    pub commands: Vec<CommandCheck>,
}

impl CheckRun {
    /// Collect check findings without converting warnings into repair work.
    pub fn findings(&self) -> Vec<String> {
        self.commands
            .iter()
            .flat_map(CommandCheck::findings)
            .collect()
    }

    /// Ends an interrupted run once, including cancellation before a command starts.
    pub fn interrupt(&mut self) {
        if self.state == CheckState::Interrupted {
            return;
        }
        self.state = CheckState::Interrupted;
        self.completed_at_ms = Some(super::now_ms());
        self.record(
            CheckEventKind::Interrupted,
            None,
            "Checks interrupted".into(),
        );
    }
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
/// Retains configured identity, requested coverage, and the handler's resolved coverage.
pub struct CheckCommand {
    /// Process outcome, absent while waiting or when no process outcome was established.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub outcome: Option<forge_protocol::checks::ProcessOutcome>,
    /// Frozen direct invocation executed without shell interpolation.
    pub invocation: Option<super::invocation::CheckInvocation>,
    pub definition_id: String,
    pub name: String,
    pub category: super::CheckCategory,
    pub directory: String,
    /// Operation and scope requested for this check.
    pub selection: super::explicit::Invocation,
}

impl CheckCommand {
    /// Includes this invocation's exact tests or its single selected file.
    pub fn label(&self) -> String {
        use super::explicit::{CaseAddress, Selector};
        let scope = match &self.selection.select {
            Selector::All => "all".into(),
            Selector::File(files) => format!("file {}", files.values().join(", ")),
            Selector::Package { package } => format!("package {package}"),
            Selector::Case(CaseAddress::Ids { ids }) => format!("case {}", ids.join(", ")),
            Selector::Filter(filters) => format!("filter {}", filters.values().join(", ")),
            Selector::Case(CaseAddress::InFile { path, name }) => {
                format!("case {name} in {path}")
            }
        };
        format!("{} · {scope}", self.name)
    }
}

/// Record the task that requested a run and the check definitions it used.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct CheckRunContext {
    pub task_id: Option<String>,
    pub snapshot: super::ConfigSnapshot,
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
/// Records lifecycle transitions once, independently of timer or output refreshes.
pub enum CheckEventKind {
    Started,
    CheckStarted,
    CheckFinished,
    ConfigurationError,
    ExecutionError,
    Interrupted,
    Finished,
    ConfigurationSaved,
}

#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
/// Anchors a check transition at a stable chronological timeline position.
pub struct CheckEvent {
    pub id: String,
    pub created_at_ms: i64,
    pub kind: CheckEventKind,
    pub(crate) check_id: Option<String>,
    pub text: String,
}

impl CheckRun {
    /// Appends a stable event only when execution changes state.
    pub fn record(&mut self, kind: CheckEventKind, check_id: Option<String>, text: String) {
        self.lifecycle.push(CheckEvent {
            id: format!("{}:event:{}", self.id, self.lifecycle.len()),
            created_at_ms: super::now_ms(),
            kind,
            check_id,
            text,
        });
    }

    /// Summarizes actual recorded results without labeling excluded checks as passed.
    pub fn summary(&self) -> String {
        let count = |state: CheckState| {
            self.commands
                .iter()
                .filter(|check| check.state == state)
                .count()
        };
        let mut summary = vec![format!("{} passed", count(CheckState::Passed))];
        let failed = count(CheckState::Failed);
        if failed > 0 {
            summary.push(format!("{failed} failed"));
        }
        for (state, label) in [
            (CheckState::Interrupted, "interrupted"),
            (CheckState::Blocked, "blocked"),
            (CheckState::ConfigurationError, "configuration errors"),
            (CheckState::ExecutionError, "execution errors"),
        ] {
            let total = count(state);
            if total > 0 {
                summary.push(format!("{total} {label}"));
            }
        }
        summary.join(" · ")
    }

    /// Get the recorded execution start, which can follow queue acceptance.
    pub fn execution_started_at_ms(&self) -> i64 {
        self.lifecycle
            .iter()
            .find(|event| matches!(event.kind, CheckEventKind::Started))
            .map_or(self.started_at_ms, |event| event.created_at_ms)
    }

    /// Counts recorded execution time while excluding paused intervals.
    pub fn duration_ms(&self) -> u64 {
        self.commands
            .iter()
            .filter_map(|check| check.elapsed_ms(super::now_ms()))
            .fold(0, u64::saturating_add)
    }
}
