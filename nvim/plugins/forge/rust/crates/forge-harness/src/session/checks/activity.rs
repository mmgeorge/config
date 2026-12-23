use serde::Serialize;

use super::explicit::{CaseAddress, Selector};
use super::model::{CheckCommand, CommandCheck, PreparedCheckRun};
use super::{CheckRun, CheckState};
use crate::session::presentation::check_display::FILE_LABEL;

#[derive(Clone, Debug, Eq, PartialEq, Serialize)]
/// Progress of one check run with its selected command rows.
pub struct CheckActivity {
    /// Identity assigned to this run during preparation.
    pub run_id: String,
    /// Run time already elapsed when the run was suspended; zero while it advances.
    pub duration_ms: u64,
    /// Start of the run's execution interval, absent while an interrupted run is suspended.
    pub started_at_ms: Option<i64>,
    /// Selected checks whose commands all reached a terminal state, including skips and failures.
    pub completed_count: usize,
    /// Check definitions selected for this run, including required prerequisites.
    pub total_count: usize,
    /// Selected command states, timers, and latest output lines in execution order.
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
        let (completed_count, total_count, command_list) =
            command_activity(&run.commands, Option::as_ref);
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
    pub(crate) fn queued(run: &PreparedCheckRun) -> Self {
        let (_, total_count, mut command_list) = command_activity(&run.commands, Some);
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

    /// Advance the current execution interval while retaining accumulated work.
    pub(crate) fn elapsed_ms(&self, now_ms: i64) -> u64 {
        self.duration_ms.saturating_add(
            self.started_at_ms
                .map_or(0, |started| now_ms.saturating_sub(started).max(0) as u64),
        )
    }
}

fn command_activity<'command, Context: 'command>(
    commands: &'command [CommandCheck<Context>],
    context: impl Fn(&'command Context) -> Option<&'command CheckCommand>,
) -> (usize, usize, Vec<CheckCommandActivity>) {
    let mut selected = std::collections::BTreeMap::new();
    let command_list = commands
        .iter()
        .filter(|command| command.selected)
        .map(|command| {
            let context = context(&command.context);
            let id = context.map_or(command.id.as_str(), |context| {
                context.definition_id.as_str()
            });
            let completed = !matches!(command.state, CheckState::Pending | CheckState::Running);
            selected
                .entry(id)
                .and_modify(|finished| *finished &= completed)
                .or_insert(completed);
            CheckCommandActivity {
                title: context.map_or_else(
                    || {
                        crate::session::approvals::command::display_command(
                            &command.command,
                            crate::session::approvals::shell::CommandShell::default(),
                        )
                        .source
                    },
                    |context| match &context.selection {
                        super::CheckSelection::Tests { .. } => context.name.clone(),
                        super::CheckSelection::Explicit { invocation } => {
                            match &invocation.select {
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
                            }
                        }
                        _ => context.label(),
                    },
                ),
                filter: context.and_then(|context| {
                    let super::CheckSelection::Explicit { invocation } = &context.selection else {
                        return None;
                    };
                    invocation
                        .select
                        .filters()
                        .map(|filters| filters.join(", "))
                }),
                selection: context.and_then(|context| {
                    let super::CheckSelection::Tests { tests } = &context.selection else {
                        return None;
                    };
                    let count = tests.ids.len();
                    (count > 1).then(|| format!("{count} tests selected"))
                }),
                file: context.and_then(|context| {
                    if let super::CheckSelection::Explicit { invocation } = &context.selection
                        && let Some([path]) = invocation.select.paths()
                    {
                        Some(path.clone())
                    } else {
                        None
                    }
                }),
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
        selected.values().filter(|completed| **completed).count(),
        selected.len(),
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

    /// Preserve each run's last command during the handoff to its next command.
    pub(crate) fn retain_progress(&mut self, previous: &Self) {
        for run in &mut self.running {
            if (run.command_list.is_empty()
                || run
                    .command_list
                    .iter()
                    .any(|command| command.state == CheckState::Pending)
                    && !run
                        .command_list
                        .iter()
                        .any(|command| command.state == CheckState::Running))
                && let Some(previous) = previous
                    .running
                    .iter()
                    .find(|previous| previous.run_id == run.run_id)
            {
                run.clone_from(previous);
            }
        }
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

#[derive(Clone, Debug, Eq, PartialEq, Serialize)]
/// One selected command within the current check run.
pub struct CheckCommandActivity {
    /// Configured check name with a non-filter selector label, or normalized command text.
    pub title: String,
    /// Explicit filter selector, displayed separately so status can clip it first.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub filter: Option<String>,
    /// Count of explicitly selected items when several were requested.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub selection: Option<String>,
    /// Full path of an explicit file selector, for width-aware display.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub file: Option<String>,
    /// Command execution interval used by the status timer.
    pub started_at_ms: Option<i64>,
    /// Terminal execution boundary, which freezes the displayed duration.
    pub completed_at_ms: Option<i64>,
    /// Recorded lifecycle, including queued, completed, and unsuccessful commands.
    pub state: CheckState,
    /// Latest message with terminal escapes, diagnostic borders, and source excerpts removed.
    pub output_line: Option<String>,
    /// Structured progress from the active adapter contract.
    pub progress: Option<super::adapter::AdapterProgress>,
}

impl CheckCommandActivity {
    /// Return elapsed execution time when the command has started.
    pub(crate) fn elapsed_ms(&self, now_ms: i64) -> Option<u64> {
        self.started_at_ms.map(|started| {
            self.completed_at_ms
                .unwrap_or(now_ms)
                .saturating_sub(started)
                .max(0) as u64
        })
    }
}
