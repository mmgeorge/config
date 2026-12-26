use forge_buffer::check_display::FILE_LABEL;
pub use forge_transcript::status::CheckCommandActivity;
use serde::Serialize;

use super::explicit::{CaseAddress, Selector};
use super::{CheckRun, CheckState, CommandCheck};

#[derive(Clone, Debug, Eq, PartialEq, Serialize)]
/// Progress of one check run with its command rows.
pub struct CheckActivity {
    /// Identity assigned to this run during preparation.
    pub run_id: String,
    /// Run time already elapsed when the run was suspended; zero while it advances.
    pub duration_ms: u64,
    /// Start of the run's execution interval, absent while an interrupted run is suspended.
    pub started_at_ms: Option<i64>,
    /// Checks whose commands all reached a terminal state, including skips and failures.
    pub completed_count: usize,
    /// Check definitions in this run.
    pub total_count: usize,
    /// Command states, timers, and latest output lines in execution order.
    pub command_list: Vec<CheckCommandActivity>,
}

impl CheckActivity {
    /// Capture live progress without changing the main workflow phase or reading output files.
    pub(crate) fn from_run(run: &CheckRun) -> Option<Self> {
        if run.state != CheckState::Running {
            return None;
        }
        let execution_started_at = run.execution_started_at_ms();
        // The run is one execution interval from its start: discovery, scans, and the gaps
        // between commands are check work, so the timer never restarts when a command starts.
        // An interrupted command suspends the run at its last recorded boundary.
        let (duration_ms, started_at_ms) = if run
            .commands
            .iter()
            .any(|command| command.state == CheckState::Interrupted)
        {
            let suspended_at_ms = run
                .commands
                .iter()
                .filter_map(|command| command.completed_at_ms.or(command.started_at_ms))
                .max()
                .unwrap_or(execution_started_at);
            (
                suspended_at_ms.saturating_sub(execution_started_at).max(0) as u64,
                None,
            )
        } else {
            (0, Some(execution_started_at))
        };
        let (completed_count, total_count, command_list) = command_activity(&run.commands);
        Some(Self {
            run_id: run.id.clone(),
            duration_ms,
            started_at_ms,
            completed_count,
            total_count,
            command_list,
        })
    }

    /// Display the frozen selection before an owner can start it.
    pub(crate) fn queued(run: &CheckRun) -> Self {
        let (_, total_count, mut command_list) = command_activity(&run.commands);
        for command in &mut command_list {
            command.state = CheckState::Pending;
            command.started_at_ms = None;
            command.completed_at_ms = None;
        }
        Self {
            run_id: run.id.clone(),
            duration_ms: 0,
            started_at_ms: None,
            completed_count: 0,
            total_count,
            command_list,
        }
    }
}

fn command_activity(commands: &[CommandCheck]) -> (usize, usize, Vec<CheckCommandActivity>) {
    let mut definitions = std::collections::BTreeMap::new();
    let command_list = commands
        .iter()
        .map(|command| {
            let context = &command.context;
            let completed = !matches!(command.state, CheckState::Pending | CheckState::Running);
            definitions
                .entry(context.definition_id.as_str())
                .and_modify(|finished| *finished &= completed)
                .or_insert(completed);
            CheckCommandActivity {
                title: match &context.selection.select {
                    Selector::File(files) => match files.values() {
                        [_] => format!("{} · {FILE_LABEL}", context.name),
                        paths => format!("{} · {} files", context.name, paths.len()),
                    },
                    Selector::Case(CaseAddress::Ids { ids }) => {
                        format!("{} · case · {}", context.name, ids.len())
                    }
                    Selector::Case(CaseAddress::InFile { .. }) => {
                        format!("{} · case · 1", context.name)
                    }
                    Selector::Filter(_) => context.name.clone(),
                    Selector::All | Selector::Package { .. } => context.label(),
                },
                filter: context
                    .selection
                    .select
                    .filters()
                    .map(|filters| filters.join(", ")),
                file: match context.selection.select.paths() {
                    Some([path]) => Some(path.clone()),
                    _ => None,
                },
                started_at_ms: command.started_at_ms,
                completed_at_ms: command.completed_at_ms,
                state: command.state,
                progress: command.adapter_progress.clone(),
                output_line: command
                    .error
                    .clone()
                    .or_else(|| super::output::latest_line(&command.preview)),
            }
        })
        .collect();
    (
        definitions.values().filter(|completed| **completed).count(),
        definitions.len(),
        command_list,
    )
}

/// Check rows visible for the session, in execution order followed by admission order.
#[derive(Clone, Debug, Eq, PartialEq, Serialize)]
pub struct CheckStatus {
    /// Active runs in start order.
    pub(crate) running: Vec<CheckActivity>,
    /// Requests waiting for admission in arrival order.
    pub(crate) queued: Vec<CheckActivity>,
}

impl CheckStatus {
    /// Read the oldest active run, the clock and identity exposed by existing session controls.
    pub(crate) fn first_running(&self) -> Option<&CheckActivity> {
        self.running.first()
    }

    /// Iterate selected command rows in their display order.
    pub(crate) fn commands(&self) -> impl Iterator<Item = &CheckCommandActivity> {
        self.running
            .iter()
            .chain(&self.queued)
            .flat_map(|run| &run.command_list)
    }

    /// Count finished and selected checks across the visible runs.
    pub(crate) fn counts(&self) -> (usize, usize) {
        self.running
            .iter()
            .chain(&self.queued)
            .fold((0, 0), |(finished, total), run| {
                (finished + run.completed_count, total + run.total_count)
            })
    }
}

impl From<CheckActivity> for CheckStatus {
    fn from(run: CheckActivity) -> Self {
        Self {
            running: vec![run],
            queued: Vec::new(),
        }
    }
}
