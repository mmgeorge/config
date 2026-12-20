//! Prepare check labels and case rows from recorded results.
use super::{NO_AUTOMATIC_CHECKS, SettledCheckHeading, SummaryLabels, check_count_label};
use forge_checks::{
    CheckCategory, CheckState,
    adapter::TestItemId,
    results::{CaseResult, CaseStatus},
};
use forge_exchange::checks::{
    CheckRun, CommandCheck,
    facts::{CheckCounts, CheckRunFacts},
};

/// Format the same heading as a live Checks group from its saved runs in source order.
pub fn group(runs: &[CheckRunFacts]) -> Option<(String, bool)> {
    let facts = CheckRunFacts::settled(runs)?;
    let heading = SettledCheckHeading {
        state: facts.state,
        diagnostic: facts.diagnostic.as_deref(),
        duration_ms: Some(facts.duration_ms),
        run_count: facts.run_count,
        definitions: facts.definitions,
        cases: facts.cases,
    };
    Some((heading.label(), facts.has_details))
}

#[derive(Clone, Copy)]
pub enum LeafResult<'run> {
    Command,
    Case(&'run CaseResult),
    NotFound(&'run TestItemId),
}

#[derive(Clone)]
pub struct CheckLeaf<'run> {
    pub check: &'run CommandCheck,
    pub result: LeafResult<'run>,
    pub group: String,
    pub scope: String,
    pub name: Option<String>,
}

impl CheckLeaf<'_> {
    /// Distinguish opaque case identities even when their display names coincide.
    pub fn identity(&self) -> Option<&str> {
        match self.result {
            LeafResult::Case(case) => Some(case.id.as_str()),
            LeafResult::NotFound(id) => Some(id.as_str()),
            LeafResult::Command => self.name.as_deref(),
        }
    }
    pub fn state(&self) -> CheckState {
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

    pub fn elapsed_ms(&self, now_ms: i64) -> Option<u64> {
        match self.result {
            LeafResult::Command => self.check.elapsed_ms(now_ms),
            LeafResult::Case(case) => case.duration_ms,
            LeafResult::NotFound(_) => None,
        }
    }

    /// Keep contract statuses visible rather than displaying every incomplete case as failed.
    pub fn status_label(&self) -> String {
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

/// Selects known file or target identities without assigning package-wide results to guessed files.
fn check_scope(check: &CommandCheck) -> (String, Option<String>) {
    use forge_checks::CheckSelection;
    let Some(context) = &check.context else {
        return (check.command.clone(), None);
    };
    let invocation = context.invocation.as_ref();
    if let Some(invocation) = invocation
        && invocation.files.len() == 1
    {
        return (invocation.files[0].replace('\\', "/"), None);
    }
    if let CheckSelection::Files { files } = &context.selection
        && files.len() == 1
    {
        return (files[0].replace('\\', "/"), None);
    }
    (context.name.clone(), None)
}

/// Keeps independent execution identities even when the same check and source repeat.
pub fn check_leaves(run: &CheckRun, category: CheckCategory) -> Vec<CheckLeaf<'_>> {
    let mut result = Vec::new();
    for check in &run.commands {
        if check
            .context
            .as_ref()
            .map_or(CheckCategory::TypeCheck, |context| context.category)
            != category
            || check.state == CheckState::Pending
            || check.state == CheckState::Skipped && !check.selected
        {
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
                    scope: check_scope(check).0,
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
                    scope: check_scope(check).0,
                    name: Some(id.as_str().to_owned()),
                });
            }
            if tests.cases.is_empty() && tests.not_found.is_empty() {
                result.push(CheckLeaf {
                    check,

                    result: LeafResult::Command,
                    group: format!("{}:checks", run.id),
                    scope: check_scope(check).0,
                    name: None,
                });
            }
        } else {
            let (scope, name) = check_scope(check);
            result.push(CheckLeaf {
                check,

                result: LeafResult::Command,
                group: format!("{}:checks", run.id),
                scope,
                name,
            });
        }
    }
    result
}

/// Summarize executed checks, or name why a failed run started none of them.
pub fn check_summary(run: &CheckRun) -> String {
    let facts = CheckRunFacts::capture(run);

    if let Some(summary) = label(&facts.commands, SummaryLabels::Latest) {
        return match &facts.unresolved {
            Some(cause) if facts.state == CheckState::Failed => {
                format!("failed · {cause} · {summary}")
            }
            _ => summary,
        };
    }
    let state = match facts.state {
        CheckState::Failed => "failed",
        CheckState::Blocked => "blocked",
        _ => return NO_AUTOMATIC_CHECKS.into(),
    };
    facts
        .diagnostic()
        .map_or_else(|| state.to_owned(), |cause| format!("{state} · {cause}"))
}

/// Count each definition and test identity once while retaining every command execution.
///
/// Returns nothing when every command was pending or skipped.
pub fn summarize_checks<'check>(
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
