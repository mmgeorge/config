//! Retain width-independent check measurements for durable and live timeline entries.

use super::{CheckRun, CommandCheck};
use forge_checks::{CheckState, results::CaseStatus};
use std::collections::BTreeMap;

/// Keep the command and case results needed by a collapsed Checks heading.
#[derive(Debug, Eq, PartialEq, serde::Deserialize, serde::Serialize)]
pub struct CheckRunFacts {
    pub started_at_ms: i64,
    duration_ms: u64,
    running_since_ms: Vec<i64>,
    pub state: CheckState,
    pub commands: CheckCounts,
    pub unresolved: Option<String>,
    skipped: Option<String>,
    finding: Option<String>,
    selected_skip: bool,
}

#[derive(Debug, Default, Eq, PartialEq, serde::Deserialize, serde::Serialize)]
pub struct CheckCounts {
    pub count: usize,
    definitions: BTreeMap<String, CheckState>,
    cases: BTreeMap<String, BTreeMap<String, bool>>,
}

impl CheckRunFacts {
    /// Capture only the facts used by the Checks heading.
    pub fn capture(run: &CheckRun) -> Self {
        let unresolved = run
            .planned_tests
            .as_ref()
            .and_then(|planned| planned.resolution_findings().into_iter().next());
        let selected = || {
            run.commands
                .iter()
                .filter(|command| command.selected && command.state == CheckState::Skipped)
        };
        let commands = CheckCounts::capture(run.commands.iter());
        let skipped = selected().find_map(|command| command.error.clone());
        let finding = (commands.count == 0
            && unresolved.is_none()
            && skipped.is_none()
            && matches!(run.state, CheckState::Failed | CheckState::Blocked))
        .then(|| run.findings().into_iter().next())
        .flatten();
        let duration_ms = run
            .commands
            .iter()
            .filter(|command| command.completed_at_ms.is_some())
            .filter_map(|command| command.elapsed_ms(0))
            .fold(0, u64::saturating_add);
        let running_since_ms = run
            .commands
            .iter()
            .filter(|command| {
                command.state == CheckState::Running && command.completed_at_ms.is_none()
            })
            .filter_map(|command| command.started_at_ms)
            .collect();
        Self {
            started_at_ms: run.started_at_ms,
            duration_ms,
            running_since_ms,
            state: run.state,
            commands,
            unresolved,
            skipped,
            finding,
            selected_skip: selected().next().is_some(),
        }
    }

    /// Aggregate width-independent heading facts in admission order for storage.
    pub fn settled(runs: &[Self]) -> Option<CheckGroupFacts> {
        let latest = runs.last()?;
        let mut aggregate = CheckCounts::default();
        for run in runs {
            aggregate.merge(&run.commands);
        }
        let duration_ms = runs
            .iter()
            .map(|run| run.duration_ms)
            .fold(0, u64::saturating_add);
        let diagnostic = if aggregate.definitions.is_empty() {
            latest.diagnostic()
        } else {
            latest.unresolved.as_deref()
        }
        .map(str::to_owned);
        let (definitions, cases) = aggregate.totals();
        Some(CheckGroupFacts {
            state: latest.state,
            diagnostic,
            has_details: aggregate.count != 0 || latest.selected_skip,
            duration_ms,
            run_count: aggregate.count as u64,
            definitions,
            cases,
        })
    }

    /// Return the first blocker in display order for the admitted commands.
    pub fn diagnostic(&self) -> Option<&str> {
        self.unresolved
            .as_deref()
            .or(self.skipped.as_deref())
            .or(self.finding.as_deref())
    }
}

/// Store the measurements and disposition of a completed Checks group.
pub struct CheckGroupFacts {
    pub state: CheckState,
    pub diagnostic: Option<String>,
    pub has_details: bool,
    pub duration_ms: u64,
    pub run_count: u64,
    pub definitions: (u64, u64),
    pub cases: (u64, u64),
}

impl CheckCounts {
    pub fn capture<'check>(commands: impl Iterator<Item = &'check CommandCheck>) -> Self {
        let mut counts = Self::default();
        for command in commands {
            if matches!(command.state, CheckState::Pending | CheckState::Skipped) {
                continue;
            }
            let definition = command
                .context
                .as_ref()
                .map_or(command.command.as_str(), |context| {
                    context.definition_id.as_str()
                });
            counts
                .definitions
                .insert(definition.to_owned(), command.state);
            counts.count += 1;
            if let Some(result) = command
                .result
                .as_ref()
                .and_then(forge_checks::adapter_result::AdapterResult::tests)
            {
                for case in &result.cases {
                    if let Some(status) = case.status {
                        counts
                            .cases
                            .entry(definition.to_owned())
                            .or_default()
                            .insert(case.id.as_str().to_owned(), status == CaseStatus::Passed);
                    }
                }
            }
        }
        counts
    }

    fn merge(&mut self, other: &Self) {
        self.count += other.count;
        self.definitions.extend(other.definitions.clone());
        for (definition, cases) in &other.cases {
            self.cases
                .entry(definition.clone())
                .or_default()
                .extend(cases.clone());
        }
    }

    pub fn totals(&self) -> ((u64, u64), (u64, u64)) {
        let passed = self
            .definitions
            .values()
            .filter(|state| **state == CheckState::Passed)
            .count();
        let case_count: usize = self.cases.values().map(BTreeMap::len).sum();
        let cases_passed = self
            .cases
            .values()
            .flat_map(BTreeMap::values)
            .filter(|passed| **passed)
            .count();
        (
            (passed as u64, self.definitions.len() as u64),
            (cases_passed as u64, case_count as u64),
        )
    }
}
