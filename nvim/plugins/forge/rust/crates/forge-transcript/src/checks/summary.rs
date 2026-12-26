//! Prepare check labels and case rows from recorded results.
use super::{NO_AUTOMATIC_CHECKS, SettledCheckHeading, SummaryLabels, check_count_label};
use forge_checks::{
    CheckCategory, CheckState,
    adapter::TestItemId,
    results::{CaseResult, CaseStatus},
};
use forge_exchange::checks::{
    CheckRun, CommandCheck,
    heading::{CheckCounts, CheckRunHeading},
};

/// Format the same heading as a live Checks group from its saved runs in source order.
pub(crate) fn group(runs: &[CheckRunHeading]) -> Option<(String, bool)> {
    let group = CheckRunHeading::settled(runs)?;
    let heading = SettledCheckHeading {
        state: group.state,
        diagnostic: group.diagnostic.as_deref(),
        duration_ms: Some(group.duration_ms),
        run_count: group.run_count,
        definitions: group.definitions,
        cases: group.cases,
    };
    Some((heading.label(), group.has_details))
}

#[derive(Clone, Copy)]
pub(crate) enum LeafResult<'run> {
    Command,
    Case(&'run CaseResult),
    NotFound(&'run TestItemId),
}

#[derive(Clone)]
pub(crate) struct CheckLeaf<'run> {
    pub(crate) check: &'run CommandCheck,
    pub(crate) result: LeafResult<'run>,
    pub(crate) group: String,
    pub(crate) scope: String,
    pub(crate) name: Option<String>,
}

impl CheckLeaf<'_> {
    /// Distinguish opaque case identities even when their display names coincide.
    pub(crate) fn identity(&self) -> Option<&str> {
        match self.result {
            LeafResult::Case(case) => Some(case.id.as_str()),
            LeafResult::NotFound(id) => Some(id.as_str()),
            LeafResult::Command => self.name.as_deref(),
        }
    }
    pub(crate) fn state(&self) -> CheckState {
        match self.result {
            LeafResult::Command => self.check.state,
            LeafResult::Case(case) => match case.status {
                Some(CaseStatus::Passed) => CheckState::Passed,
                Some(CaseStatus::Skipped) => CheckState::Skipped,
                Some(CaseStatus::Failed | CaseStatus::TimedOut | CaseStatus::Errored) | None => {
                    CheckState::Failed
                }
            },
            LeafResult::NotFound(_) => CheckState::Failed,
        }
    }

    pub(crate) fn elapsed_ms(&self, now_ms: i64) -> Option<u64> {
        match self.result {
            LeafResult::Command => self.check.elapsed_ms(now_ms),
            LeafResult::Case(case) => case.duration_ms,
            LeafResult::NotFound(_) => None,
        }
    }

    /// Keep contract statuses visible rather than displaying every incomplete case as failed.
    pub(crate) fn status_label(&self) -> String {
        match self.result {
            LeafResult::Case(case) => match case.status {
                None => "Not run".into(),
                Some(CaseStatus::TimedOut) => "Timed out".into(),
                Some(status) => format!("{status:?}"),
            },
            LeafResult::NotFound(_) => "Not found".into(),
            LeafResult::Command => format!("{:?}", self.state()),
        }
    }
}

/// Keeps independent execution identities even when the same check and source repeat.
pub(crate) fn check_leaves(run: &CheckRun, category: CheckCategory) -> Vec<CheckLeaf<'_>> {
    let mut result = Vec::new();
    for check in &run.commands {
        if check.context.category != category || check.state == CheckState::Pending {
            continue;
        }
        if let Some(tests) = check
            .result
            .as_ref()
            .and_then(forge_checks::adapter_result::AdapterResult::tests)
        {
            for case in &tests.cases {
                result.push(CheckLeaf {
                    check,

                    result: LeafResult::Case(case),
                    group: format!("{}:checks", run.id),
                    scope: check.context.name.clone(),
                    name: Some(
                        case.item
                            .as_ref()
                            .map_or_else(|| case.id.as_str().to_owned(), |item| item.label.clone()),
                    ),
                });
            }
            for id in &tests.not_found {
                result.push(CheckLeaf {
                    check,

                    result: LeafResult::NotFound(id),
                    group: format!("{}:checks", run.id),
                    scope: check.context.name.clone(),
                    name: Some(id.as_str().to_owned()),
                });
            }
            if tests.cases.is_empty() && tests.not_found.is_empty() {
                result.push(CheckLeaf {
                    check,

                    result: LeafResult::Command,
                    group: format!("{}:checks", run.id),
                    scope: check.context.name.clone(),
                    name: None,
                });
            }
        } else {
            result.push(CheckLeaf {
                check,

                result: LeafResult::Command,
                group: format!("{}:checks", run.id),
                scope: check.context.name.clone(),
                name: None,
            });
        }
    }
    result
}

/// Summarize executed checks, or name why a failed run started none of them.
pub fn check_summary(run: &CheckRun) -> String {
    let run = CheckRunHeading::capture(run);

    if let Some(summary) = label(&run.commands, SummaryLabels::Latest) {
        return summary;
    }
    let state = match run.state {
        CheckState::Failed => "failed",
        CheckState::Blocked => "blocked",
        _ => return NO_AUTOMATIC_CHECKS.into(),
    };
    run.diagnostic()
        .map_or_else(|| state.to_owned(), |cause| format!("{state} · {cause}"))
}

/// Count each definition and test identity once while retaining every command execution.
///
/// Returns nothing when every command was pending or skipped.
pub(crate) fn summarize_checks<'check>(
    commands: impl Iterator<Item = &'check CommandCheck>,
    labels: SummaryLabels,
) -> Option<String> {
    label(&CheckCounts::capture(commands), labels)
}

fn label(counts: &CheckCounts, labels: SummaryLabels) -> Option<String> {
    let (definitions, cases) = counts.totals();
    if definitions.1 == 0 {
        return None;
    }
    Some(check_count_label(
        counts.count as u64,
        definitions,
        cases,
        labels,
    ))
}
