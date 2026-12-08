use super::*;
use crate::buffer::duration::duration_label;
use crate::checks::adapter::{
    TestItem, TestItemId,
    events::{CaseResult, CaseStatus},
};
use crate::checks::{CheckCategory, CheckRun, CheckState, CommandCheck};

/// Keep the command and case results needed by a collapsed Checks heading.
#[derive(Debug, Eq, PartialEq, serde::Deserialize, serde::Serialize)]
pub(crate) struct CheckRunFacts {
    pub(crate) started_at_ms: i64,
    duration_ms: u64,
    running_since_ms: Vec<i64>,
    state: CheckState,
    commands: CheckCounts,
    unresolved: Option<String>,
    skipped: Option<String>,
    finding: Option<String>,
    selected_skip: bool,
}

#[derive(Debug, Default, Eq, PartialEq, serde::Deserialize, serde::Serialize)]
struct CheckCounts {
    count: usize,
    definitions: BTreeMap<String, CheckState>,
    cases: BTreeMap<String, BTreeMap<String, bool>>,
}

impl CheckRunFacts {
    /// Capture only the facts used by the Checks heading.
    pub(crate) fn capture(run: &CheckRun) -> Self {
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

    /// Apply the durable end of a recovered check to its last saved progress facts.
    pub(crate) fn interrupt(&mut self, completed_at_ms: i64) {
        self.state = CheckState::Interrupted;
        for started in self.running_since_ms.drain(..) {
            let elapsed =
                u64::try_from(completed_at_ms.saturating_sub(started)).unwrap_or_default();
            self.duration_ms = self.duration_ms.saturating_add(elapsed);
        }
    }

    /// Format the same heading as a live Checks group from its saved runs in source order.
    pub(crate) fn group(runs: &[Self]) -> Option<(String, bool)> {
        let facts = Self::settled(runs)?;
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

    /// Aggregate width-independent heading facts in admission order for storage.
    pub(crate) fn settled(runs: &[Self]) -> Option<CheckGroupFacts> {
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
            latest
                .unresolved
                .as_ref()
                .or(latest.skipped.as_ref())
                .or(latest.finding.as_ref())
        } else {
            latest.unresolved.as_ref()
        }
        .cloned();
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

    fn summary(&self, commands: &CheckCounts) -> String {
        if let Some(summary) = commands.label(SummaryLabels::Latest) {
            return match &self.unresolved {
                Some(cause) if self.state == CheckState::Failed => {
                    format!("failed · {cause} · {summary}")
                }
                _ => summary,
            };
        }
        let state = match self.state {
            CheckState::Failed => "failed",
            CheckState::Blocked => "blocked",
            _ => return NO_AUTOMATIC_CHECKS.into(),
        };
        let cause = self
            .unresolved
            .as_ref()
            .or(self.skipped.as_ref())
            .or(self.finding.as_ref());
        cause.map_or_else(|| state.to_owned(), |cause| format!("{state} · {cause}"))
    }
}

/// Store the measurements and disposition of a completed Checks group.
pub(crate) struct CheckGroupFacts {
    pub(crate) state: CheckState,
    pub(crate) diagnostic: Option<String>,
    pub(crate) has_details: bool,
    pub(crate) duration_ms: u64,
    pub(crate) run_count: u64,
    pub(crate) definitions: (u64, u64),
    pub(crate) cases: (u64, u64),
}

/// Measurements needed to render a settled Checks heading.
pub(crate) struct SettledCheckHeading<'summary> {
    /// Latest visible check state.
    pub(crate) state: CheckState,
    /// Explanation saved with the latest state.
    pub(crate) diagnostic: Option<&'summary str>,
    /// Total duration across the displayed runs when measured.
    pub(crate) duration_ms: Option<u64>,
    /// Number of command runs displayed.
    pub(crate) run_count: u64,
    /// Latest passing definition count followed by total definitions.
    pub(crate) definitions: (u64, u64),
    /// Latest passing case count followed by total cases.
    pub(crate) cases: (u64, u64),
}

impl SettledCheckHeading<'_> {
    /// Format the heading from stored counts with the live Checks labels.
    pub(crate) fn label(&self) -> String {
        let mut sections = vec!["Checks".into()];
        sections.extend(self.duration_ms.map(duration_label));
        let state = match self.state {
            CheckState::Failed => Some("failed"),
            CheckState::Blocked if self.definitions.1 == 0 => Some("blocked"),
            CheckState::Pending
            | CheckState::Running
            | CheckState::Passed
            | CheckState::Blocked
            | CheckState::Interrupted
            | CheckState::Skipped
            | CheckState::ConfigurationError
            | CheckState::ExecutionError
            | CheckState::Stale
            | CheckState::Stopped => None,
        };
        if let Some(state) = state.filter(|_| self.definitions.1 == 0 || self.diagnostic.is_some())
        {
            sections.push(self.diagnostic.map_or_else(
                || state.to_owned(),
                |diagnostic| format!("{state} · {diagnostic}"),
            ));
        }
        if self.definitions.1 > 0 {
            sections.push(check_count_label(
                self.run_count,
                self.definitions,
                self.cases,
                SummaryLabels::Latest,
            ));
        } else if state.is_none() {
            sections.push(NO_AUTOMATIC_CHECKS.into());
        }
        sections.join(" · ")
    }
}

#[derive(Clone, Copy)]
enum LeafResult<'run> {
    Command,
    Case(&'run CaseResult),
    NotFound(&'run TestItemId),
}

#[derive(Clone)]
struct CheckLeaf<'run> {
    check: &'run CommandCheck,
    run_id: &'run str,
    command_ordinal: usize,
    result: LeafResult<'run>,
    group: String,
    scope: String,
    name: Option<String>,
}

impl CheckLeaf<'_> {
    /// Distinguish opaque case identities even when their display names coincide.
    fn identity(&self) -> Option<&str> {
        match self.result {
            LeafResult::Case(case) => Some(case.id.as_str()),
            LeafResult::NotFound(id) => Some(id.as_str()),
            LeafResult::Command => self.name.as_deref(),
        }
    }
    fn state(&self) -> CheckState {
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

    fn elapsed_ms(&self, now_ms: i64) -> Option<u64> {
        match self.result {
            LeafResult::Command => self.check.elapsed_ms(now_ms),
            LeafResult::Case(case) => case.duration_ms,
            LeafResult::NotFound(_) => None,
        }
    }

    /// Keep contract statuses visible rather than displaying every incomplete case as failed.
    fn status_label(&self) -> String {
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
    use crate::checks::CheckSelection;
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
fn check_leaves(run: &CheckRun, category: CheckCategory) -> Vec<CheckLeaf<'_>> {
    let mut result = Vec::new();
    for (command_ordinal, check) in run.commands.iter().enumerate() {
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
            .and_then(crate::checks::adapter::AdapterResult::tests)
        {
            for case in &tests.cases {
                result.push(CheckLeaf {
                    check,
                    run_id: &run.id,
                    command_ordinal,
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
                    run_id: &run.id,
                    command_ordinal,
                    result: LeafResult::NotFound(id),
                    group: format!("{}:checks", run.id),
                    scope: check_scope(check).0,
                    name: Some(id.as_str().to_owned()),
                });
            }
            if tests.cases.is_empty() && tests.not_found.is_empty() {
                result.push(CheckLeaf {
                    check,
                    run_id: &run.id,
                    command_ordinal,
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
                run_id: &run.id,
                command_ordinal,
                result: LeafResult::Command,
                group: format!("{}:checks", run.id),
                scope,
                name,
            });
        }
    }
    result
}

fn category_key(category: CheckCategory) -> &'static str {
    match category {
        CheckCategory::Format => "format",
        CheckCategory::Lint => "lint",
        CheckCategory::TypeCheck => "typecheck",
        CheckCategory::Test => "test",
        CheckCategory::Build => "build",
        CheckCategory::Custom => "custom",
    }
}

fn category_label(category: CheckCategory) -> &'static str {
    match category {
        CheckCategory::Format => "Formatting",
        CheckCategory::Lint => "Lint",
        CheckCategory::TypeCheck => "Type checking",
        CheckCategory::Test => "Tests",
        CheckCategory::Build => "Builds",
        CheckCategory::Custom => "Custom",
    }
}

/// Summarize executed checks, or name why a failed run started none of them.
pub(super) fn check_summary(run: &CheckRun) -> String {
    let facts = CheckRunFacts::capture(run);
    facts.summary(&facts.commands)
}

/// Reads better than a vacuous `0/0 passed` for a run that executed no command.
const NO_AUTOMATIC_CHECKS: &str = "No automatic checks ran";

enum SummaryLabels {
    Compact,
    Latest,
}

/// Count each definition and test identity once while retaining every command execution.
///
/// Returns nothing when every command was pending or skipped.
fn summarize_checks<'check>(
    commands: impl Iterator<Item = &'check CommandCheck>,
    labels: SummaryLabels,
) -> Option<String> {
    CheckCounts::capture(commands).label(labels)
}

impl CheckCounts {
    fn capture<'check>(commands: impl Iterator<Item = &'check CommandCheck>) -> Self {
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
                .and_then(crate::checks::adapter::AdapterResult::tests)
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

    fn label(&self, labels: SummaryLabels) -> Option<String> {
        if self.definitions.is_empty() {
            return None;
        }
        let (definitions, cases) = self.totals();
        Some(check_count_label(
            self.count as u64,
            definitions,
            cases,
            labels,
        ))
    }

    fn totals(&self) -> ((u64, u64), (u64, u64)) {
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

fn check_count_label(
    runs: u64,
    (passed, definitions): (u64, u64),
    (cases_passed, cases): (u64, u64),
    labels: SummaryLabels,
) -> String {
    let qualifier = match labels {
        SummaryLabels::Compact => "passed",
        SummaryLabels::Latest => "checks passed",
    };
    let noun = if runs == 1 { "run" } else { "runs" };
    let mut summary = format!("{runs} {noun} · {passed}/{definitions} {qualifier}");
    if cases > 0 {
        summary.push_str(&format!(" · {cases_passed}/{cases} cases passed"));
    }
    summary
}

impl TimelineRenderer<'_> {
    pub(super) fn checks(
        &mut self,
        run: &crate::checks::CheckRun,
        separate: bool,
        summary: Option<&str>,
    ) -> Result<()> {
        ensure!(
            run.state != crate::checks::CheckState::Running,
            "active checks belong to session status"
        );
        if separate && self.leading_separator {
            self.literal(&format!("{}:separator", run.id), "", None)?;
        }
        let heading = if let Some(summary) = summary {
            summary.to_owned()
        } else if run.context.is_some() {
            if run.lifecycle.iter().any(|event| {
                matches!(
                    event.kind,
                    crate::checks::CheckEventKind::ConfigurationSaved
                )
            }) {
                run.lifecycle
                    .last()
                    .map(|event| event.text.clone())
                    .unwrap_or_else(|| "Check configuration saved".into())
            } else {
                format!(
                    "Checks · {} · {}",
                    duration_label(run.duration_ms()),
                    check_summary(run)
                )
            }
        } else {
            format!(
                "Checks · {} · {}",
                duration_label(run.duration_ms()),
                check_summary(run)
            )
        };
        self.literal(&format!("{}:checks", run.id), &heading, None)?;
        let checks = self.begin_section(2);
        if summary.is_none()
            && run
                .context
                .as_ref()
                .is_none_or(|context| context.trigger == "Plan execution")
        {
            self.literal(
                &format!("{}:declarations", run.id),
                &format!(
                    "Declarations · {}",
                    if run.progress.conforms() {
                        "match"
                    } else {
                        "differ"
                    }
                ),
                None,
            )?;
            let declarations = self.begin_section(2);
            for (index, finding) in run.progress.findings().iter().enumerate() {
                self.literal(&format!("{}:finding:{index}", run.id), finding, None)?;
            }
            for (index, change) in run.progress.declaration_changes.iter().enumerate() {
                self.diff(
                    &format!("{}:declaration:{index}", run.id),
                    &change.name,
                    &change.diff,
                    "",
                    Some((&change.path, &change.name)),
                    None,
                )?;
            }
            self.finish_section(declarations, &format!("{}:declarations", run.id), true);
        }
        for category in [
            CheckCategory::TypeCheck,
            CheckCategory::Test,
            CheckCategory::Format,
            CheckCategory::Lint,
            CheckCategory::Build,
            CheckCategory::Custom,
        ] {
            let leaves = check_leaves(run, category);
            if leaves.is_empty() {
                continue;
            }
            let category_id = format!("{}:category:{}", run.id, category_key(category));
            let duration = run
                .commands
                .iter()
                .filter(|check| {
                    check
                        .context
                        .as_ref()
                        .map_or(CheckCategory::TypeCheck, |context| context.category)
                        == category
                })
                .filter_map(|check| check.elapsed_ms(self.now_ms))
                .fold(0, u64::saturating_add);
            self.literal(
                &category_id,
                &format!(
                    "{} · {} · {}",
                    category_label(category),
                    duration_label(duration),
                    summarize_checks(
                        run.commands.iter().filter(|command| {
                            command
                                .context
                                .as_ref()
                                .map_or(CheckCategory::TypeCheck, |context| context.category)
                                == category
                        }),
                        if category == CheckCategory::Test {
                            SummaryLabels::Latest
                        } else {
                            SummaryLabels::Compact
                        },
                    )
                    // Only selected checks that never started reach this fallback.
                    .unwrap_or_else(|| "not started".into())
                ),
                None,
            )?;
            let section = self.begin_section(2);
            if category == CheckCategory::Build {
                self.build_runs(&leaves, &category_id)?;
                self.finish_section(section, &category_id, true);
                continue;
            }
            if category == CheckCategory::Test {
                self.test_runs(&leaves, &category_id)?;
                self.finish_section(section, &category_id, true);
                continue;
            }
            for command in &run.commands {
                if command
                    .context
                    .as_ref()
                    .is_some_and(|context| context.category == category)
                {
                    match &command.result {
                        Some(crate::checks::adapter::AdapterResult::Diagnostics(result)) => {
                            self.check_diagnostics(command, result, &category_id)?;
                        }
                        Some(crate::checks::adapter::AdapterResult::Format(result)) => {
                            self.check_format(command, result, &category_id)?;
                        }
                        Some(crate::checks::adapter::AdapterResult::Tests(_)) | None => {}
                    }
                }
            }
            {
                let group_id = &category_id;
                let mut scopes = BTreeMap::<String, Vec<CheckLeaf<'_>>>::new();
                for leaf in leaves {
                    scopes.entry(leaf.scope.clone()).or_default().push(leaf);
                }
                for (scope, leaves) in scopes {
                    let scope_id = format!("{group_id}:{}", crate::plan::digest(scope.as_bytes()));
                    if leaves.len() == 1 && leaves[0].name.is_none() {
                        self.check_leaf(&leaves[0], &scope)?;
                        continue;
                    }
                    let outcomes =
                        CheckRun::summarize_states(leaves.iter().map(CheckLeaf::state), None);
                    let elapsed = leaves.iter().try_fold(0_u64, |total, leaf| {
                        Some(total.saturating_add(leaf.elapsed_ms(self.now_ms)?))
                    });
                    let duration = elapsed
                        .map(|elapsed| format!(" · {}", duration_label(elapsed)))
                        .unwrap_or_default();
                    self.literal(&scope_id, &format!("{scope} · {outcomes}{duration}"), None)?;
                    let scope_section = self.begin_section(2);
                    let mut names = BTreeMap::<(String, String), Vec<&CheckLeaf<'_>>>::new();
                    for leaf in &leaves {
                        names
                            .entry((
                                leaf.name.clone().unwrap_or_default(),
                                leaf.identity().unwrap_or_default().to_owned(),
                            ))
                            .or_default()
                            .push(leaf);
                    }
                    for ((name, _), attempts) in names {
                        if attempts.len() == 1 {
                            let label = if name.is_empty() {
                                attempts[0]
                                    .check
                                    .context
                                    .as_ref()
                                    .map_or("Check", |context| context.name.as_str())
                            } else {
                                &name
                            };
                            self.check_leaf(attempts[0], label)?;
                        } else {
                            let named_section = if name.is_empty() {
                                None
                            } else {
                                let id =
                                    format!("{scope_id}:{}", crate::plan::digest(name.as_bytes()));
                                self.literal(&id, &name, None)?;
                                Some((self.begin_section(2), id))
                            };
                            for (index, leaf) in attempts.iter().enumerate() {
                                let label = format!("Run {}", index + 1);
                                self.check_leaf(leaf, &label)?;
                            }
                            if let Some((section, id)) = named_section {
                                self.finish_section(section, &id, false);
                            }
                        }
                    }
                    self.finish_section(scope_section, &scope_id, false);
                }
            }
            self.finish_section(section, &category_id, true);
        }
        self.finish_section(checks, &format!("{}:checks", run.id), true);
        Ok(())
    }

    /// Keep a build's log and parsed results under the execution that produced them.
    fn build_runs(&mut self, leaves: &[CheckLeaf<'_>], category_id: &str) -> Result<()> {
        use crate::checks::adapter::{AdapterResult, events::Severity};

        let show_scope = leaves.windows(2).any(|pair| {
            pair[0].scope != pair[1].scope
                || pair[0]
                    .check
                    .context
                    .as_ref()
                    .map(|context| &context.definition_id)
                    != pair[1]
                        .check
                        .context
                        .as_ref()
                        .map(|context| &context.definition_id)
        });
        for (index, leaf) in leaves.iter().enumerate() {
            let check = leaf.check;
            let id = format!(
                "{category_id}:run:{}",
                crate::plan::digest(check.id.as_bytes())
            );
            let mut title = format!("Run {}", index + 1);
            if show_scope {
                let name = check
                    .context
                    .as_ref()
                    .map_or(&check.command, |context| &context.name);
                title.push_str(&format!(" · {}", name.replace(['\r', '\n'], " ")));
                if leaf.scope != *name {
                    title.push_str(&format!(" · {}", leaf.scope.replace(['\r', '\n'], " ")));
                }
            }
            title.push_str(&format!(" · {}", leaf.status_label()));
            if let Some(elapsed) = leaf.elapsed_ms(self.now_ms) {
                title.push_str(&format!(" · {}", duration_label(elapsed)));
            }
            let diagnostics = match &check.result {
                Some(AdapterResult::Diagnostics(result)) => Some(result),
                _ => None,
            };
            if let Some(result) = diagnostics {
                for (severity, label) in
                    [(Severity::Error, "error"), (Severity::Warning, "warning")]
                {
                    let count = result
                        .diagnostics
                        .iter()
                        .filter(|item| item.severity == severity)
                        .count()
                        + result.truncated.get(&severity).copied().unwrap_or_default();
                    if count > 0 {
                        let plural = if count == 1 { "" } else { "s" };
                        title.push_str(&format!(" · {count} {label}{plural}"));
                    }
                }
            }
            self.literal(&id, &title, None)?;
            let section = self.begin_section(2);
            self.check_leaf(leaf, "Log")?;
            if let Some(result) = diagnostics {
                self.check_diagnostics(check, result, &id)?;
            }
            self.finish_section(section, &id, true);
        }
        Ok(())
    }

    fn test_runs(&mut self, leaves: &[CheckLeaf<'_>], category_id: &str) -> Result<()> {
        let mut run_number = 0;
        for attempts in leaves.chunk_by(|left, right| left.check.id == right.check.id) {
            let check = attempts[0].check;
            let id = format!(
                "{category_id}:run:{}",
                crate::plan::digest(check.id.as_bytes())
            );
            let name = check
                .context
                .as_ref()
                .map_or(&check.command, |context| &context.name);
            let log = CheckLeaf {
                check,
                run_id: attempts[0].run_id,
                command_ordinal: attempts[0].command_ordinal,
                result: LeafResult::Command,
                group: attempts[0].group.clone(),
                scope: attempts[0].scope.clone(),
                name: None,
            };
            let mut title = if check.state == CheckState::Skipped {
                "Not started".into()
            } else {
                run_number += 1;
                format!("Run {run_number}")
            };
            title.push_str(&format!(
                " · {} · {}",
                name.replace(['\r', '\n'], " "),
                log.status_label()
            ));
            if let Some(elapsed) = log.elapsed_ms(self.now_ms) {
                title.push_str(&format!(" · {}", duration_label(elapsed)));
            }
            let mut counts = [0; 5];
            let (passed, failed): (Vec<_>, Vec<_>) = attempts
                .iter()
                .filter_map(|leaf| {
                    let bucket = match leaf.result {
                        LeafResult::Command => return None,
                        LeafResult::Case(case) => match case.status {
                            Some(CaseStatus::Passed) => 0,
                            Some(
                                CaseStatus::Failed | CaseStatus::TimedOut | CaseStatus::Errored,
                            ) => 1,
                            Some(CaseStatus::Skipped) => 2,
                            None => 3,
                        },
                        LeafResult::NotFound(_) => 4,
                    };
                    counts[bucket] += 1;
                    Some(leaf.clone())
                })
                .partition(|leaf| matches!(leaf.state(), CheckState::Passed | CheckState::Skipped));
            if counts[..3].iter().sum::<usize>() == 0 {
                title.push_str(" · no cases reported");
            }
            for (count, label) in
                counts
                    .into_iter()
                    .zip(["passed", "failed", "skipped", "not run", "not found"])
            {
                if count > 0 {
                    title.push_str(&format!(" · {count} {label}"));
                }
            }
            self.literal(&id, &title, None)?;
            let section = self.begin_section(2);
            let runner_failure = check
                .result
                .as_ref()
                .and_then(crate::checks::adapter::AdapterResult::tests)
                .and_then(|result| result.protocol_error.as_deref().or(result.error.as_deref()))
                .or(check.error.as_deref());
            if let Some(failure) = runner_failure
                && !failed.iter().any(|leaf| {
                    matches!(leaf.result, LeafResult::Case(case)
                        if case.failures.iter().any(|item| item.message == failure))
                })
            {
                let label = if check.state == CheckState::Skipped {
                    "Reason"
                } else {
                    "Runner failure"
                };
                self.literal(
                    &format!("{id}:error"),
                    &format!("{label} · {failure}"),
                    None,
                )?;
            }
            for (cases, suffix, label, closed) in [
                (failed, "failed", "Failed and incomplete", false),
                (passed, "passed", "Passed and skipped", true),
            ] {
                if !cases.is_empty() {
                    let group = format!("{id}:{suffix}");
                    let noun = if cases.len() == 1 { "case" } else { "cases" };
                    self.literal(&group, &format!("{label} · {} {noun}", cases.len()), None)?;
                    let cases_section = self.begin_section(2);
                    self.check_test_tree(&cases, &group)?;
                    self.finish_section(cases_section, &group, closed);
                }
            }
            self.check_leaf(&log, "Log")?;
            self.finish_section(section, &id, true);
        }
        Ok(())
    }

    /// Render located diagnostics, incomplete targets, and build artifacts with their source actions.
    fn check_diagnostics(
        &mut self,
        command: &CommandCheck,
        result: &crate::checks::adapter::events::DiagnosticResult,
        parent: &str,
    ) -> Result<()> {
        use crate::checks::adapter::events::{Severity, TargetStatus};
        let prefix = format!(
            "{parent}:diagnostics:{}",
            crate::plan::digest(command.id.as_bytes())
        );
        let items: Vec<_> = result
            .diagnostics
            .iter()
            .filter_map(|diagnostic| {
                diagnostic.path.as_ref().map(|path| super::QuickfixItem {
                    path: path.clone(),
                    line: diagnostic.range.map(|range| {
                        usize::try_from(range.start().line()).expect("source line fits usize")
                    }),
                    column: diagnostic.range.map(|range| {
                        usize::try_from(range.start().column()).expect("source column fits usize")
                    }),
                    message: diagnostic.code.as_ref().map_or_else(
                        || diagnostic.message.clone(),
                        |code| format!("{} [{code}]", diagnostic.message),
                    ),
                    severity: diagnostic.severity,
                })
            })
            .collect();
        if !items.is_empty() {
            self.literal(
                &format!("{prefix}:quickfix"),
                &format!(
                    "Load diagnostics into quickfix · {} located diagnostics",
                    items.len()
                ),
                Some(TranscriptAction::Quickfix {
                    title: command
                        .context
                        .as_ref()
                        .map_or_else(|| command.command.clone(), |context| context.name.clone()),
                    items,
                }),
            )?;
        }
        for (severity, label, collapsed) in [
            (Severity::Error, "Errors", false),
            (Severity::Warning, "Warnings", false),
            (Severity::Info, "Information", true),
            (Severity::Hint, "Hints", true),
        ] {
            let mut files = BTreeMap::<
                Option<&str>,
                Vec<(usize, &crate::checks::adapter::events::Diagnostic)>,
            >::new();
            for (index, diagnostic) in result
                .diagnostics
                .iter()
                .enumerate()
                .filter(|(_, diagnostic)| diagnostic.severity == severity)
            {
                files
                    .entry(diagnostic.path.as_deref())
                    .or_default()
                    .push((index, diagnostic));
            }
            let omitted = result.truncated.get(&severity).copied().unwrap_or_default();
            if files.is_empty() && omitted == 0 {
                continue;
            }
            let id = format!("{prefix}:{severity:?}");
            let count = files.values().map(Vec::len).sum::<usize>() + omitted;
            self.literal(&id, &format!("{label} · {count}"), None)?;
            let section = self.begin_section(2);
            for (path, diagnostics) in files {
                let file_id = format!(
                    "{id}:file:{}",
                    crate::plan::digest(path.unwrap_or_default().as_bytes())
                );
                self.literal(&file_id, path.unwrap_or("No source location"), None)?;
                let file_section = self.begin_section(2);
                for (index, diagnostic) in diagnostics {
                    let location = diagnostic
                        .range
                        .map(|range| {
                            format!("{}:{}: ", range.start().line(), range.start().column())
                        })
                        .unwrap_or_default();
                    let code = diagnostic
                        .code
                        .as_ref()
                        .map(|code| format!(" [{code}]"))
                        .unwrap_or_default();
                    let action = path.map(|path| TranscriptAction::File {
                        path: path.to_owned(),
                        line: diagnostic.range.map_or(1, |range| {
                            usize::try_from(range.start().line()).expect("source line fits usize")
                        }),
                        column: diagnostic.range.map(|range| {
                            usize::try_from(range.start().column())
                                .expect("source column fits usize")
                        }),
                    });
                    self.literal(
                        &format!("{prefix}:message:{index}"),
                        &format!("{location}{}{code}", diagnostic.message),
                        action,
                    )?;
                }
                self.finish_section(file_section, &file_id, false);
            }
            if omitted > 0 {
                self.literal(
                    &format!("{id}:omitted"),
                    &format!("{omitted} additional diagnostics omitted"),
                    None,
                )?;
            }
            self.finish_section(section, &id, collapsed);
        }
        for (index, target) in result.targets.iter().enumerate().filter(|(_, target)| {
            target
                .status
                .is_none_or(|status| status == TargetStatus::Failed)
        }) {
            let status = if target.status.is_none() {
                "Not run"
            } else {
                "Failed"
            };
            self.literal(
                &format!("{prefix}:target:{index}"),
                &format!("{} · {status}", target.id.as_str()),
                None,
            )?;
        }
        if !result.artifacts.is_empty() {
            let id = format!("{prefix}:artifacts");
            self.literal(
                &id,
                &format!("Artifacts · {}", result.artifacts.len()),
                None,
            )?;
            let section = self.begin_section(2);
            for (index, (path, kind)) in result.artifacts.iter().enumerate() {
                let label = kind
                    .as_ref()
                    .map_or_else(|| path.clone(), |kind| format!("{path} · {kind}"));
                self.literal(
                    &format!("{id}:{index}"),
                    &label,
                    Some(TranscriptAction::File {
                        path: path.clone(),
                        line: 1,
                        column: None,
                    }),
                )?;
            }
            self.finish_section(section, &id, true);
        }
        if result.truncated_bytes > 0 {
            self.literal(
                &format!("{prefix}:truncated"),
                &format!(
                    "{} bytes of diagnostic text omitted",
                    result.truncated_bytes
                ),
                None,
            )?;
        }
        Ok(())
    }

    /// Render formatter outcomes without treating an unknown processed set as checked files.
    fn check_format(
        &mut self,
        command: &CommandCheck,
        result: &crate::checks::adapter::events::FormatResult,
        parent: &str,
    ) -> Result<()> {
        use crate::checks::adapter::events::FormatStatus;
        let prefix = format!(
            "{parent}:format:{}",
            crate::plan::digest(command.id.as_bytes())
        );
        for file in &result.files {
            let status = match file.status {
                None => "Not run",
                Some(FormatStatus::Formatted) => "Formatted",
                Some(FormatStatus::Unformatted) => "Unformatted",
                Some(FormatStatus::Changed) => "Changed",
                Some(FormatStatus::Failed) => "Failed",
            };
            let id = format!("{prefix}:{}", crate::plan::digest(file.path.as_bytes()));
            self.literal(
                &id,
                &format!("{} · {status}", file.path),
                Some(TranscriptAction::File {
                    path: file.path.clone(),
                    line: 1,
                    column: None,
                }),
            )?;
            if file.message.is_some() || file.diff.is_some() {
                let section = self.begin_section(2);
                if let Some(message) = &file.message {
                    self.literal(&format!("{id}:message"), message, None)?;
                }
                if let Some(diff) = &file.diff {
                    self.literal(&format!("{id}:diff"), diff, None)?;
                }
                self.finish_section(section, &id, true);
            }
        }
        if let Some(reason) = &result.widened {
            self.literal(&format!("{prefix}:widened"), reason, None)?;
        }
        if result.truncated_bytes > 0 {
            self.literal(
                &format!("{prefix}:truncated"),
                &format!("{} bytes of format detail omitted", result.truncated_bytes),
                None,
            )?;
        }
        Ok(())
    }

    /// Render retained adapter ancestry using command and item identities, without recursive calls.
    fn check_test_tree(&mut self, leaves: &[CheckLeaf<'_>], group: &str) -> Result<()> {
        let Some(first) = leaves.first() else {
            return Ok(());
        };
        let Some(tests) = first
            .check
            .result
            .as_ref()
            .and_then(crate::checks::adapter::AdapterResult::tests)
        else {
            return Ok(());
        };
        let items = tests
            .items
            .iter()
            .map(|item| (&item.id, item))
            .collect::<BTreeMap<_, _>>();
        let mut active = BTreeMap::<&TestItemId, &TestItem>::new();
        let mut cases = BTreeMap::<Option<&TestItemId>, Vec<&CheckLeaf<'_>>>::new();
        for leaf in leaves {
            let parent = match leaf.result {
                LeafResult::Case(case) => case.item.as_ref().and_then(|item| item.parent.as_ref()),
                LeafResult::NotFound(_) | LeafResult::Command => None,
            };
            cases
                .entry(parent.filter(|id| items.contains_key(id)))
                .or_default()
                .push(leaf);
            let mut next = parent;
            while let Some(item) = next.and_then(|id| items.get(id)).copied() {
                if active.insert(&item.id, item).is_some() {
                    break;
                }
                next = item.parent.as_ref();
            }
        }
        let mut children = BTreeMap::<Option<&TestItemId>, Vec<&TestItem>>::new();
        for item in active.values() {
            children
                .entry(item.parent.as_ref().filter(|id| active.contains_key(id)))
                .or_default()
                .push(item);
        }

        // Retained trees can be deeply nested; explicit enter/exit events avoid stack overflow.
        enum Visit<'a, 'run> {
            Children(Option<&'run TestItemId>),
            Group(&'run TestItem),
            Leaf(&'a CheckLeaf<'run>),
            End(Section, String),
        }
        let mut visits = vec![Visit::Children(None)];
        while let Some(visit) = visits.pop() {
            match visit {
                Visit::Children(parent) => {
                    if let Some(leaves) = cases.get(&parent) {
                        let mut ordered = leaves.clone();
                        ordered.sort_by_key(|leaf| leaf.identity());
                        visits.extend(ordered.into_iter().rev().map(Visit::Leaf));
                    }
                    if let Some(items) = children.get(&parent) {
                        visits.extend(items.iter().rev().map(|item| Visit::Group(item)));
                    }
                }
                Visit::Group(mut item) => {
                    let mut label = item.label.clone();
                    while !cases.contains_key(&Some(&item.id))
                        && let Some([child]) = children.get(&Some(&item.id)).map(Vec::as_slice)
                    {
                        item = child;
                        label.push('/');
                        label.push_str(&item.label);
                    }
                    let identity = serde_json::to_vec(&(&first.check.id, &item.id))?;
                    let id = format!("{group}:item:{}", crate::plan::digest(&identity));
                    self.literal(&id, &label, None)?;
                    let section = self.begin_section(2);
                    visits.push(Visit::End(section, id));
                    visits.push(Visit::Children(Some(&item.id)));
                }
                Visit::Leaf(leaf) => {
                    self.check_leaf(leaf, leaf.name.as_deref().unwrap_or("Test"))?;
                }
                Visit::End(section, id) => {
                    self.finish_section(section, &id, false);
                }
            }
        }
        Ok(())
    }

    /// Renders one execution with compact status and lazily expanded diagnostics.
    fn check_leaf(&mut self, leaf: &CheckLeaf<'_>, label: &str) -> Result<()> {
        let check = leaf.check;
        let call_id = match leaf.result {
            LeafResult::Case(case) => self.display.test_case(&check.id, &case.id),
            LeafResult::NotFound(id) => self.display.test_case(&check.id, id),
            LeafResult::Command => self.display.check(&check.id),
        };
        let state = leaf.state();
        let elapsed = leaf.elapsed_ms(self.now_ms);
        let failed = matches!(
            state,
            CheckState::Failed
                | CheckState::Blocked
                | CheckState::ConfigurationError
                | CheckState::ExecutionError
        );
        let command_log = matches!(leaf.result, LeafResult::Command)
            && check.context.as_ref().is_some_and(|context| {
                matches!(context.category, CheckCategory::Build | CheckCategory::Test)
            });
        let label = label.replace(['\r', '\n'], " ");
        let title = if command_log {
            label
        } else {
            format!("{label} · {}", leaf.status_label())
        };
        let heading = crate::turn::ToolCall::projection(
            call_id.to_string(),
            "check".into(),
            title.clone(),
            if failed {
                crate::turn::ToolState::Failed
            } else if check.completed_at_ms.is_some()
                || elapsed.is_some()
                || state == CheckState::Skipped
            {
                crate::turn::ToolState::Completed
            } else {
                crate::turn::ToolState::Running
            },
            elapsed.map(|_| 0),
            elapsed.map(|value| i64::try_from(value).unwrap_or(i64::MAX)),
        );
        let mut output = if let LeafResult::Case(case) = leaf.result {
            if let Some(path) = &case.output {
                match std::fs::metadata(path) {
                    Ok(metadata) => ToolOutputView::file(call_id, path.clone(), metadata.len()),
                    Err(error) => ToolOutputView::new(
                        call_id,
                        &format!("Case output unavailable ({}): {error}", path.display()),
                    ),
                }
            } else {
                ToolOutputView::new(call_id, "No case output was captured.")
            }
        } else if let LeafResult::NotFound(_) = leaf.result {
            ToolOutputView::new(call_id, "The requested item has no case in the run plan.")
        } else if state == CheckState::Skipped {
            ToolOutputView::new(
                call_id,
                check.error.as_deref().unwrap_or("The check did not start."),
            )
        } else {
            let (path, bytes) = check
                .structured_log
                .clone()
                .unwrap_or_else(|| (check.output.clone(), check.output_bytes));
            if let Some(root) = self.retained_check_root {
                ToolOutputView::saved_check_log(
                    call_id,
                    root,
                    leaf.run_id,
                    leaf.command_ordinal,
                    check.structured_log.is_some(),
                    &path,
                )
            } else {
                ToolOutputView::check_log(call_id, path, bytes)
            }
        };
        output.heading(&heading, crate::turn::ToolInstant::wall(self.now_ms));
        output.group = leaf.group.clone();
        let expanded = self.expansion.get(&format!("{call_id}:tool")).copied() == Some(true);
        let limit = self
            .tool_limit
            .get(&format!("{call_id}:tool"))
            .copied()
            .unwrap_or(super::super::tool::INITIAL_INLINE_BYTES);
        if expanded {
            output.load_prefix(limit)?;
        }
        let width = self.content_width();
        let renderer = TranscriptRenderer::new(width)?;
        let start = self.block.len();
        self.push(renderer.tool_header(
            BlockId(format!("{call_id}:tool")),
            TargetId(format!("{call_id}:tool")),
            crate::buffer::transcript::ToolHeading {
                shell: None,
                kind: "check",
                elapsed_ms: if command_log { None } else { elapsed },
                state: heading.state(),
                title: &title,
                expanded,
            },
        )?)?;
        self.action.insert(
            TargetId(format!("{call_id}:tool")),
            TranscriptAction::Tool { call_id },
        );
        if expanded {
            for chunk in 0..output.inline_prefix_chunks(limit)? {
                let block = renderer.tool_body(&call_id, &output, true, chunk)?;
                for target in &block.metadata.target {
                    self.action
                        .insert(target.id.clone(), TranscriptAction::Tool { call_id });
                }
                self.push(block)?;
            }
            self.push(renderer.tool_hidden(&call_id, &output, true)?)?;
        } else {
            for suffix in ["preview", "hidden"] {
                self.push(BufferBlock {
                    id: BlockId(format!("{call_id}:{suffix}")),
                    text: Default::default(),
                    metadata: Default::default(),
                })?;
            }
        }
        if let LeafResult::Case(case) = leaf.result {
            for (index, failure) in case.failures.iter().enumerate() {
                let location = failure
                    .path
                    .as_ref()
                    .map(|path| format!("{path}:{}: ", failure.line.unwrap_or(1)))
                    .unwrap_or_default();
                let action = failure.path.as_ref().map(|path| TranscriptAction::File {
                    path: path.clone(),
                    line: usize::try_from(failure.line.unwrap_or(1))
                        .expect("source line fits usize"),
                    column: None,
                });
                self.literal(
                    &format!("{call_id}:failure:{index}"),
                    &format!("{location}{}", failure.message),
                    action,
                )?;
            }
            if case.output_truncated_bytes > 0 {
                self.literal(
                    &format!("{call_id}:truncated"),
                    &format!(
                        "{} bytes of case output omitted",
                        case.output_truncated_bytes
                    ),
                    None,
                )?;
            }
        }
        if matches!(leaf.result, LeafResult::Command)
            && !check
                .context
                .as_ref()
                .is_some_and(|context| context.category == CheckCategory::Test)
            && let Some(error) = &check.error
        {
            self.literal(&format!("{call_id}:error"), error, None)?;
        }
        self.fold(start, &format!("{call_id}:tool"), true, NodeKind::Tool);
        if let Some(node) = &mut self.block[start].metadata.node {
            node.more = expanded
                && (output.has_unloaded_output()
                    || output.inline_prefix_chunks(limit)? < output.inline_chunks()?);
        }
        self.tool.insert(call_id, output);
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    /// Summaries distinguish latest definition outcomes, unique cases, and all executions.
    #[test]
    fn summaries_count_definitions_cases_and_runs_independently() -> Result<()> {
        let mut commands = Vec::new();
        for (index, definition, category, state, cases) in [
            (0, "typecheck", "typecheck", "passed", vec![]),
            (
                1,
                "tests",
                "test",
                "failed",
                vec![("first", "passed"), ("second", "failed")],
            ),
            (2, "format", "format", "passed", vec![]),
            (3, "lint", "lint", "passed", vec![]),
            (4, "build", "build", "failed", vec![]),
            (
                5,
                "tests",
                "test",
                "passed",
                vec![("second", "passed"), ("third", "passed")],
            ),
            (6, "build", "build", "passed", vec![]),
        ] {
            let result = (category == "test").then(|| {
                json!({
                    "category":"tests", "selection":{"ids":[],"affected":[]}, "items":[],
                    "cases":cases.into_iter().map(|(id, status)| json!({
                        "id":id,"status":status,"failures":[],"output_truncated_bytes":0
                    })).collect::<Vec<_>>(),
                    "not_found":[],"error":null,"protocol_error":null,"exit":0,
                    "cancelled":false,"unsupported":false,"output_truncated_bytes":0
                })
            });
            commands.push(json!({
                "id":format!("command-{index}"),"command":"fixture","state":state,
                "started_at_ms":index * 100,"completed_at_ms":(index + 1) * 100,
                "exit_code":0,"error":null,"stdout":"unused","stderr":"unused",
                "output":"unused","output_bytes":0,"preview":"","result":result,
                "context":{"purpose":"verify","definition_id":definition,"name":definition,
                    "area":".","reason":"selected","matched_files":[],"category":category,
                    "directory":".","selection":{"kind":"files","files":[format!("scope-{index}")]},
                    "resolved":null,"depends_on":[]}
            }));
        }
        let mut run: CheckRun = serde_json::from_value(json!({
            "id":"run","owner":{"kind":"session","session_id":"session"},"revision":0,
            "shell":"system","executable":null,"workspace":".","environment_digest":"test",
            "started_at_ms":0,"completed_at_ms":700,"state":"passed",
            "progress":crate::plan::execution::SemanticProgress::default(),
            "workspace_identity":null,"workspace_digest":{},"commands":commands
        }))?;
        assert_eq!(
            check_summary(&run),
            "7 runs · 5/5 checks passed · 3/3 cases passed"
        );
        let projected = project(
            &TimelineEntry::Checks {
                id: "run".into(),
                created_at_ms: 0,
                run: run.clone().into(),
            },
            &WidthProfile::default(),
            FIXTURE_NOW_MS,
            false,
            &HashMap::new(),
            &HashMap::new(),
            &mut crate::buffer::identity::DisplayRegistry::default(),
        )?;
        let text = projected
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n");
        assert!(
            text.contains("Checks · 700ms · 7 runs · 5/5 checks passed · 3/3 cases passed"),
            "{text}"
        );
        assert!(
            text.contains("Tests · 200ms · 2 runs · 1/1 checks passed · 3/3 cases passed"),
            "{text}"
        );
        assert!(
            text.contains("Builds · 200ms · 2 runs · 1/1 passed"),
            "{text}"
        );
        assert!(!text.contains("attempt"), "{text}");
        run.commands[5].state = CheckState::Failed;
        if let Some(crate::checks::adapter::AdapterResult::Tests(result)) =
            &mut run.commands[5].result
        {
            result.cases[0].status = Some(CaseStatus::Failed);
        }
        assert_eq!(
            check_summary(&run),
            "7 runs · 4/5 checks passed · 2/3 cases passed"
        );
        Ok(())
    }

    /// Record one Plan-execution run on an empty exchange and render the exchange's rows.
    fn exchange_rows(state: &str) -> Result<String> {
        let mut exchange: crate::exchange::Exchange = serde_json::from_value(json!({
            "id":"implement","session_id":"session","agent_id":"session:primary","ordinal":1,
            "prompt":"Implement","state":"complete","kind":"plan_execution",
            "created_at_ms":1,"completed_at_ms":2,"attributed_matches_checkpoint":true,
            "node_list":[]
        }))?;
        let command = |id: &str, selected: bool, error: &str| {
            json!({
                "id":id,"command":"fixture","state":"skipped","selected":selected,
                "started_at_ms":null,"completed_at_ms":null,"exit_code":null,"error":error,
                "stdout":"unused","stderr":"unused","output":"unused","output_bytes":0,
                "preview":"","result":null,
                "context":{"purpose":"verify","definition_id":id,"name":id,"area":".",
                    "reason":error,"matched_files":[],"category":id,"directory":".",
                    "selection":{"kind":"all"},"resolved":null,"depends_on":[]}
            })
        };
        let run: CheckRun = serde_json::from_value(json!({
            "id":"plan-run","owner":crate::timeline::TimelineOwner::exchange(&exchange),
            "revision":1,"shell":"system","executable":null,"workspace":".",
            "environment_digest":"test","started_at_ms":10,"completed_at_ms":20,"state":state,
            "progress":crate::plan::execution::SemanticProgress::default(),
            "workspace_identity":null,"workspace_digest":{},
            "commands":[
                command("lint", true, "Not started: planned test resolution has not completed"),
                command("build", false, "Automatic execution disabled"),
            ]
        }))?;
        exchange.record_check(run)?;
        Ok(
            crate::buffer::projection::tests::project_rows(&TimelineEntry::Exchange {
                id: exchange.id.clone(),
                created_at_ms: 1,
                exchange: exchange.into(),
                agent_by_id: HashMap::new(),
            })?
            .join("\n"),
        )
    }

    /// A completed execution shows one completion row, after the response of the turn whose
    /// checks completed it, although the passing run and the completion were both recorded
    /// after that response.
    #[test]
    fn plan_completion_is_one_row_after_the_response() -> Result<()> {
        use crate::turn::test_support;
        let mut exchange: crate::exchange::Exchange = serde_json::from_value(json!({
            "id":"implement","session_id":"session","agent_id":"session:primary","ordinal":1,
            "prompt":"Implement","state":"running","kind":"plan_execution","created_at_ms":0,
            "attributed_matches_checkpoint":false,"node_list":[]
        }))?;
        exchange.resume(0)?;
        let address = test_support::address(&exchange, "implement");
        exchange.start_turn(address.clone(), 0)?;
        let response = "Implemented the allocation.";
        exchange.observe_event(
            &test_support::message(
                &address,
                "response",
                Some(forge_provider_api::AgentMessageRole::Response),
                response,
            ),
            1,
        )?;
        exchange.observe_event(
            &test_support::message_completed(&address, "response", response),
            1,
        )?;
        exchange.observe_event(
            &test_support::completed_event(
                &address,
                crate::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                },
                2,
            ),
            2,
        )?;
        let run: CheckRun = serde_json::from_value(json!({
            "id":"plan-run","owner":crate::timeline::TimelineOwner::exchange(&exchange),
            "revision":1,"shell":"system","executable":null,"workspace":".",
            "environment_digest":"test","started_at_ms":3,"completed_at_ms":4,"state":"passed",
            "progress":crate::plan::execution::SemanticProgress::default(),
            "workspace_identity":null,"workspace_digest":{},"commands":[]
        }))?;
        exchange.record_check(run)?;
        exchange.node_list.push(serde_json::from_value(
            json!({"kind":"plan_event","event":{
                "id":"implement:complete","node_count":exchange.node_list.len(),
                "content":{"kind":"execution","event":{"kind":"completed","title":"Allocate money"}}
            }}),
        )?);
        exchange.finish(crate::exchange::ExchangeOutcome::Complete, 5)?;
        let rows = crate::buffer::projection::tests::project_rows(&TimelineEntry::Exchange {
            id: exchange.id.clone(),
            created_at_ms: 0,
            exchange: exchange.into(),
            agent_by_id: HashMap::new(),
        })?;
        let completion = rows
            .iter()
            .enumerate()
            .filter(|(_, row)| row.contains("Plan complete: Allocate money"))
            .map(|(index, _)| index)
            .collect::<Vec<_>>();
        let response = rows.iter().position(|row| row.contains(response));
        assert_eq!(completion.len(), 1, "{rows:#?}");
        assert!(
            response.is_some_and(|response| response < completion[0]),
            "{rows:#?}"
        );
        Ok(())
    }

    /// A failed run whose selected checks never started names its cause and lists those checks,
    /// leaving out checks that were never selected.
    #[test]
    fn exchange_results_report_a_failed_run_that_started_no_check() -> Result<()> {
        let text = exchange_rows("failed")?;
        assert!(!text.contains("No automatic checks ran"), "{text}");
        assert!(
            text.lines()
                .any(|row| row.contains("Checks · 0ms · failed · ")
                    && row.contains("planned test resolution has not completed")),
            "{text}"
        );
        assert!(text.contains("lint · Skipped"), "{text}");
        assert!(!text.contains("build"), "{text}");
        Ok(())
    }

    /// A planned test that is missing is the only cause the heading names: a present planned
    /// test without a result is not reported as "not run", whether or not any check executed.
    #[test]
    fn a_missing_planned_test_is_the_only_named_gate_failure() -> Result<()> {
        let command = |id: &str, category: &str, state: &str| {
            json!({
                "id":id,"command":"fixture","state":state,"selected":true,
                "started_at_ms":if state == "skipped" { json!(null) } else { json!(1) },
                "completed_at_ms":if state == "skipped" { json!(null) } else { json!(2) },
                "exit_code":null,"error":null,
                "stdout":"unused","stderr":"unused","output":"unused","output_bytes":0,
                "preview":"","result":null,
                "context":{"purpose":"verify","definition_id":id,"name":id,"area":".",
                    "reason":"selected","matched_files":[],"category":category,"directory":".",
                    "selection":{"kind":"all"},"resolved":null,"depends_on":[]}
            })
        };
        let run = |state: &str| -> Result<CheckRun> {
            let mut run: CheckRun = serde_json::from_value(json!({
                "id":"plan-run","owner":{"kind":"session","session_id":"session"},"revision":1,
                "shell":"system","executable":null,"workspace":".","environment_digest":"test",
                "started_at_ms":10,"completed_at_ms":20,"state":"failed",
                "progress":crate::plan::execution::SemanticProgress::default(),
                "workspace_identity":null,"workspace_digest":{},
                "commands":[command("typecheck", "typecheck", state), command("lint", "lint", state)]
            }))?;
            run.planned_tests = Some(crate::checks::PlannedTestExecution::resolved_fixture(&[
                "new_case",
                "reused_case",
            ]));
            Ok(run)
        };
        for state in ["skipped", "passed"] {
            let summary = check_summary(&run(state)?);
            assert!(summary.contains("planned test modified_case"), "{summary}");
            assert!(!summary.contains("not run"), "{summary}");
            assert!(!summary.contains("new_case"), "{summary}");
        }
        Ok(())
    }

    /// A gate failure leads the summary of a failed run whose every command passed, so the
    /// heading never opens with an unqualified "N/N passed".
    #[test]
    fn a_gate_failure_leads_a_summary_of_passing_commands() -> Result<()> {
        let mut run: CheckRun = serde_json::from_value(json!({
            "id":"plan-run","owner":{"kind":"session","session_id":"session"},"revision":1,
            "shell":"system","executable":null,"workspace":".","environment_digest":"test",
            "started_at_ms":10,"completed_at_ms":20,"state":"failed",
            "progress":crate::plan::execution::SemanticProgress::default(),
            "workspace_identity":null,"workspace_digest":{},
            "commands":[{
                "id":"typecheck","command":"fixture","state":"passed","selected":true,
                "started_at_ms":1,"completed_at_ms":2,"exit_code":0,"error":null,
                "stdout":"unused","stderr":"unused","output":"unused","output_bytes":0,
                "preview":"","result":null,
                "context":{"purpose":"verify","definition_id":"typecheck","name":"typecheck",
                    "area":".","reason":"selected","matched_files":[],"category":"typecheck",
                    "directory":".","selection":{"kind":"all"},"resolved":null,"depends_on":[]}
            }]
        }))?;
        run.planned_tests = Some(crate::checks::PlannedTestExecution::resolved_fixture(&[
            "new_case",
        ]));
        let summary = check_summary(&run);
        assert!(
            summary.starts_with("failed · planned test modified_case"),
            "{summary}"
        );
        assert!(summary.ends_with("1 run · 1/1 checks passed"), "{summary}");
        Ok(())
    }

    /// Render restored diagnostics with precise source links, severity groups, and artifacts.
    #[test]
    fn diagnostics_keep_source_actions_and_severity_after_restore() -> Result<()> {
        let mut fixture = json!({
            "id":"diagnostic-run","owner":{"kind":"session","session_id":"session"},"revision":0,
            "shell":"system","executable":null,"workspace":".","environment_digest":"test",
            "started_at_ms":1,"completed_at_ms":11,"state":"failed",
            "progress":crate::plan::execution::SemanticProgress::default(),"workspace_identity":null,"workspace_digest":{},
            "commands":[{"id":"compiler","command":"compiler","state":"failed","started_at_ms":1,"completed_at_ms":11,"exit_code":0,
                "error":null,"stdout":"unused","stderr":"unused","output":"unused","output_bytes":0,"preview":"",
                "context":{"purpose":"verify","definition_id":"compiler","name":"Compiler","area":".","reason":"selected","matched_files":[],"category":"build","directory":".","selection":{"kind":"all"},"resolved":null,"depends_on":[]},
                "result":{"category":"diagnostics","selection":{"paths":[]},"widened":null,
                    "targets":[{"id":"unfinished","status":null,"duration_ms":null}],
                    "diagnostics":[
                        {"severity":"warning","message":"unused value","path":"src/main.rs"},
                        {"severity":"error","message":"wrong type","path":"src/main.rs","range":{"start":{"line":7,"column":3}},"code":"E0001"},
                        {"severity":"info","message":"additional context"}],
                    "truncated":{"error":2},"truncated_bytes":9,"artifacts":[["target/program","binary"]],
                    "error":null,"protocol_error":null,"exit":0,"cancelled":false,"unsupported":false}}]
        });
        let mut retry = fixture["commands"][0].clone();
        retry["id"] = json!("compiler-retry");
        retry["state"] = json!("passed");
        retry["started_at_ms"] = json!(11);
        retry["completed_at_ms"] = json!(21);
        retry["result"]["diagnostics"] = json!([{"severity":"warning","message":"retry warning"}]);
        retry["result"]["truncated"] = json!({});
        retry["result"]["targets"] = json!([]);
        retry["result"]["artifacts"] = json!([]);
        fixture["commands"].as_array_mut().unwrap().push(retry);
        let run: CheckRun = serde_json::from_value(fixture)?;
        let projected = project(
            &TimelineEntry::Checks {
                id: run.id.clone(),
                created_at_ms: 1,
                run: run.into(),
            },
            &WidthProfile::default(),
            FIXTURE_NOW_MS,
            false,
            &HashMap::new(),
            &HashMap::new(),
            &mut crate::buffer::identity::DisplayRegistry::default(),
        )?;
        let text = projected
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n");
        for expected in [
            "Builds · 20ms · 2 runs · 1/1 passed",
            "Run 1 · Failed · 10ms · 3 errors · 1 warning",
            "Run 2 · Passed · 10ms · 1 warning",
            "Errors · 3",
            "Warnings · 1",
            "7:3: wrong type [E0001]",
            "unfinished · Not run",
            "target/program · binary",
            "2 additional diagnostics omitted",
            "9 bytes of diagnostic text omitted",
        ] {
            assert!(text.contains(expected), "{text}");
        }
        let blocks = &projected.entry.block;
        let index = |needle: &str| {
            blocks
                .iter()
                .position(|block| {
                    block
                        .text
                        .wire_rows()
                        .iter()
                        .any(|row| row.contains(needle))
                })
                .unwrap_or_else(|| panic!("missing {needle} in {text}"))
        };
        let build = index("Builds ·");
        let first = index("Run 1 ·");
        let second = index("Run 2 ·");
        assert_eq!(first, build + 1, "{text}");
        for (start, detail) in [(first, "wrong type"), (second, "retry warning")] {
            assert!(blocks[start + 1].text.wire_rows()[0].contains("Log"));
            assert_eq!(
                blocks[start + 1].metadata.node.as_ref().unwrap().kind,
                NodeKind::Tool
            );
            let fold = &blocks[start].metadata.fold[0];
            assert!(fold.closed);
            let end = blocks
                .iter()
                .position(|block| block.id == fold.end.block)
                .unwrap();
            assert!((start + 2..=end).contains(&index(detail)), "{text}");
            if start == first {
                assert!(end < second, "{text}");
            }
        }
        assert!(text.find("wrong type") < text.find("unused value"));
        assert!(projected.action.values().any(|action| matches!(action, TranscriptAction::File { path, line:7, column:Some(3) } if path == "src/main.rs")));
        let quickfix = projected
            .action
            .values()
            .find_map(|action| match action {
                TranscriptAction::Quickfix { items, .. } => Some(items),
                _ => None,
            })
            .expect("located diagnostics expose quickfix");
        assert_eq!(
            quickfix.len(),
            2,
            "unlocated diagnostics must not enter quickfix"
        );
        assert_eq!(quickfix[0].line, None);
        assert_eq!(quickfix[1].line, Some(7));
        assert_eq!(quickfix[1].column, Some(3));
        assert_eq!(quickfix[1].message, "wrong type [E0001]");
        assert_eq!(
            quickfix[1].severity,
            crate::checks::adapter::events::Severity::Error
        );
        assert!(text.contains("Load diagnostics into quickfix · 2 located diagnostics"));
        let info = projected
            .entry
            .block
            .iter()
            .find(|block| {
                block
                    .text
                    .wire_rows()
                    .iter()
                    .any(|row| row.contains("Information · 1"))
            })
            .unwrap();
        assert_eq!(
            info.metadata.node.as_ref().unwrap().default_display,
            NodeDisplay::Heading
        );
        Ok(())
    }

    /// Keep restored formatting failures, details, and file navigation visible.
    #[test]
    fn format_results_preserve_file_details_after_restore() -> Result<()> {
        let run: CheckRun = serde_json::from_value(json!({
            "id":"format-run","owner":{"kind":"session","session_id":"session"},"revision":0,
            "shell":"system","executable":null,"workspace":".","environment_digest":"test",
            "started_at_ms":1,"completed_at_ms":11,"state":"failed",
            "progress":crate::plan::execution::SemanticProgress::default(),"workspace_identity":null,"workspace_digest":{},
            "commands":[{"id":"formatter","command":"formatter","state":"failed","started_at_ms":1,"completed_at_ms":11,"exit_code":0,
                "error":null,"stdout":"unused","stderr":"unused","output":"unused","output_bytes":0,"preview":"",
                "context":{"purpose":"verify","definition_id":"formatter","name":"Formatter","area":".","reason":"selected","matched_files":[],"category":"format","directory":".","selection":{"kind":"all"},"resolved":null,"depends_on":[]},
                "result":{"category":"format","operation":"check","selection":{"paths":[]},"widened":"checked workspace",
                    "files":[{"path":"src/main.rs","status":"unformatted","message":"needs formatting","diff":"-old\n+new"},
                             {"path":"src/missing.rs","status":null,"message":null,"diff":null}],
                    "truncated_bytes":9,"error":null,"protocol_error":null,"exit":0,"cancelled":false,"unsupported":false}}]
        }))?;
        let projected = project(
            &TimelineEntry::Checks {
                id: run.id.clone(),
                created_at_ms: 1,
                run: run.into(),
            },
            &WidthProfile::default(),
            FIXTURE_NOW_MS,
            false,
            &HashMap::new(),
            &HashMap::new(),
            &mut crate::buffer::identity::DisplayRegistry::default(),
        )?;
        let text = projected
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n");
        for expected in [
            "src/main.rs · Unformatted",
            "src/missing.rs · Not run",
            "needs formatting",
            "-old",
            "+new",
            "checked workspace",
            "9 bytes of format detail omitted",
        ] {
            assert!(text.contains(expected), "{text}");
        }
        assert!(projected.action.values().any(|action| matches!(action, TranscriptAction::File { path, line:1, .. } if path == "src/main.rs")));
        Ok(())
    }

    /// Expand one capped log from the same file that activation opens.
    #[test]
    fn structured_stdout_renders_lazily_in_one_capped_log() -> Result<()> {
        use crate::checks::adapter::OutputFormat;

        let scratch = tempfile::tempdir()?;
        let log = scratch.path().join("command.log");
        let stdout = "{\"count\":2}\n";
        let combined = format!("runner stderr\n{stdout}");
        std::fs::write(&log, &combined)?;
        let preview_path = OutputFormat::Jsonl.preview_path(&log).unwrap();
        let run: CheckRun = serde_json::from_value(json!({
            "id":"run","owner":{"kind":"session","session_id":"session"},"revision":0,
            "shell":"system","executable":null,"workspace":".","environment_digest":"test",
            "started_at_ms":1,"completed_at_ms":11,"state":"passed",
            "progress":crate::plan::execution::SemanticProgress::default(),
            "workspace_identity":null,"workspace_digest":{},
            "commands":[{"id":"command","command":"test","state":"passed","started_at_ms":1,"completed_at_ms":11,
                "exit_code":0,"error":null,"stdout":"unused","stderr":"unused","output":log,"output_bytes":combined.len(),"preview":"",
                "context":{"purpose":"verify","definition_id":"tests","name":"Tests","area":".","reason":"selected","matched_files":[],"category":"test","directory":".","selection":{"kind":"all"},"resolved":null,"depends_on":[]}}]
        }))?;
        let mut entry = TimelineEntry::Checks {
            id: run.id.clone(),
            created_at_ms: 1,
            run: run.into(),
        };
        let mut registry = crate::buffer::identity::DisplayRegistry::default();
        let mut render = |entry: &TimelineEntry, expansion: &HashMap<String, bool>| {
            project(
                entry,
                &WidthProfile::default(),
                FIXTURE_NOW_MS,
                false,
                expansion,
                &HashMap::new(),
                &mut registry,
            )
        };
        let legacy = render(&entry, &HashMap::new())?;
        let (legacy_id, legacy_log) = legacy.tool.iter().next().context("missing legacy log")?;
        assert_eq!(legacy_log.check_log_path()?.as_deref(), Some(log.as_path()));
        let legacy_expanded = render(
            &entry,
            &HashMap::from([(format!("{legacy_id}:tool"), true)]),
        )?;
        let legacy_body = legacy_expanded
            .entry
            .block
            .iter()
            .find(|block| {
                block
                    .text
                    .wire_rows()
                    .iter()
                    .any(|row| row.contains("{\"count\":2}"))
            })
            .context("missing plain legacy output")?;
        assert!(
            legacy_body
                .metadata
                .decoration
                .iter()
                .all(|span| !span.capture.ends_with(".json"))
        );
        std::fs::write(&preview_path, stdout.repeat(110))?;
        let TimelineEntry::Checks { run, .. } = &mut entry else {
            unreachable!()
        };
        run.commands[0].structured_log = Some((
            preview_path.clone(),
            std::fs::metadata(&preview_path)?.len(),
        ));
        let collapsed = render(&entry, &HashMap::new())?;
        assert_eq!(collapsed.tool.len(), 1);
        assert_eq!(
            collapsed.tool.values().next().unwrap().check_log_path()?,
            Some(preview_path)
        );
        let mut expansion = HashMap::new();
        for id in collapsed.tool.keys() {
            expansion.insert(format!("{id}:tool"), true);
        }
        let expanded = render(&entry, &expansion)?;
        let text = expanded
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n");
        assert!(text.contains("\"count\": 2"), "{text}");
        assert!(!text.contains("runner stderr"));
        assert!(!text.contains("Stdout · JSONL"));
        assert!(!text.contains("{\"count\":2}"));
        let body = expanded
            .entry
            .block
            .iter()
            .find(|block| {
                block
                    .metadata
                    .decoration
                    .iter()
                    .any(|span| span.capture == "@number.json")
            })
            .context("missing JSON syntax highlighting")?;
        assert_eq!(body.text.row_count(), 100);
        assert!(body.metadata.target.iter().any(|target| {
            matches!(
                expanded.action.get(&target.id),
                Some(TranscriptAction::Tool { .. })
            )
        }));
        assert!(
            expanded
                .entry
                .block
                .iter()
                .all(|block| { block.metadata.node.as_ref().is_none_or(|node| !node.more) })
        );
        assert!(
            collapsed
                .tool
                .values()
                .all(|tool| tool.preview(true).unwrap().row.is_empty())
        );
        Ok(())
    }

    /// Render contract outcomes, source navigation, and per-case output with stable identities.
    #[test]
    fn adapter_cases_preserve_status_locations_output_and_identity() -> Result<()> {
        let scratch = tempfile::tempdir()?;
        let output = scratch.path().join("case.output");
        std::fs::write(&output, "case output only\n")?;
        let items = json!([
            {"id":"root#","label":"Suite"},
            {"id":"parent#","parent":"root#","label":"spec.lua"},
            {"id":"other-root#","label":"Suite"},
            {"id":"other-parent#","parent":"other-root#","label":"spec.lua"}
        ]);
        let cases = json!([
            {"id":"pass#","status":"passed","duration_ms":3,"failures":[],"item":{"id":"pass#","parent":"parent#","label":"works","case":true},"output":null,"output_truncated_bytes":0},
            {"id":"fail#","status":"failed","duration_ms":4,"failures":[{"message":"expected value","path":"spec.lua","line":17}],"item":{"id":"fail#","parent":"parent#","label":"breaks","case":true},"output":output,"output_truncated_bytes":2},
            {"id":"other-fail#","status":"failed","duration_ms":4,"failures":[],"item":{"id":"other-fail#","parent":"other-parent#","label":"other failure","case":true},"output":null,"output_truncated_bytes":0},
            {"id":"pending#","status":null,"duration_ms":null,"failures":[],"item":{"id":"pending#","parent":"parent#","label":"unfinished","case":true},"output":null,"output_truncated_bytes":0}
        ]);
        let mut run: CheckRun = serde_json::from_value(json!({
            "id":"run","owner":{"kind":"session","session_id":"session"},"revision":0,
            "shell":"system","executable":null,"workspace":".","environment_digest":"test",
            "started_at_ms":1,"completed_at_ms":11,"state":"failed",
            "progress":crate::plan::execution::SemanticProgress::default(),
            "workspace_identity":null,"workspace_digest":{},
            "commands":[{"id":"command","command":"test","state":"failed","started_at_ms":1,"completed_at_ms":11,
                "exit_code":1,"error":null,"stdout":"unused","stderr":"unused","output":"unused","output_bytes":0,"preview":"",
                "context":{"purpose":"verify","definition_id":"tests","name":"Tests","area":".","reason":"selected","matched_files":[],"category":"test","directory":".","selection":{"kind":"all"},"resolved":null,"depends_on":[]},
                "result":{"category":"tests","selection":{"ids":[],"affected":[]},"items":items,"widened":null,"cases":cases,"not_found":["missing#"],"error":null,"protocol_error":null,"exit":1,"cancelled":false,"unsupported":false,"output_truncated_bytes":2}}]
        }))?;
        let mut registry = crate::buffer::identity::DisplayRegistry::default();
        let render = |run: &CheckRun, registry: &mut crate::buffer::identity::DisplayRegistry| {
            project(
                &TimelineEntry::Checks {
                    id: "run".into(),
                    created_at_ms: 1,
                    run: run.clone().into(),
                },
                &WidthProfile::default(),
                FIXTURE_NOW_MS,
                false,
                &HashMap::new(),
                &HashMap::new(),
                registry,
            )
        };
        let mut projected = render(&run, &mut registry)?;
        let heading = projected
            .entry
            .block
            .iter()
            .find(|block| block.id.0 == "run:checks")
            .unwrap();
        assert!(heading.text.wire_rows()[0].contains("Checks · "));
        assert_eq!(
            heading.metadata.node.as_ref().unwrap().display,
            NodeDisplay::Heading
        );
        let text = projected
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n");
        let run_heading = projected
            .entry
            .block
            .iter()
            .find(|block| block.text.wire_rows()[0].starts_with("Run 1 · Tests"))
            .unwrap();
        assert_eq!(
            run_heading
                .text
                .wire_rows()
                .join(" ")
                .split_whitespace()
                .collect::<Vec<_>>()
                .join(" "),
            "Run 1 · Tests · Failed · 10ms · 1 passed · 2 failed · 1 not run · 1 not found"
        );
        for expected in [
            "Suite/spec.lua",
            "breaks · Failed",
            "unfinished · Not run",
            "missing# · Not found",
            "spec.lua:17: expected value",
            "2 bytes of case output omitted",
        ] {
            assert!(text.contains(expected), "{text}");
        }
        assert!(text.find("breaks · Failed") < text.find("Passed and skipped"));
        let successful = projected
            .entry
            .block
            .iter()
            .find(|block| block.id.0.ends_with(":passed"))
            .unwrap();
        assert_eq!(
            successful.metadata.node.as_ref().unwrap().default_display,
            NodeDisplay::Heading
        );
        assert!(projected.action.values().any(
            |action| matches!(action, TranscriptAction::File {path,line:17, ..} if path == "spec.lua")
        ));
        let failed = projected
            .entry
            .block
            .iter()
            .find(|block| {
                block
                    .text
                    .wire_rows()
                    .iter()
                    .any(|row| row.contains("breaks · Failed"))
            })
            .unwrap();
        let failed_id = failed.id.clone();
        let parent_id = failed
            .metadata
            .node
            .as_ref()
            .unwrap()
            .parent
            .as_ref()
            .unwrap()
            .clone();
        let parent = projected
            .entry
            .block
            .iter()
            .find(|block| block.id.0 == parent_id.0)
            .unwrap();
        assert!(
            parent
                .text
                .wire_rows()
                .iter()
                .any(|row| row.trim() == "Suite/spec.lua")
        );
        let root_id = parent
            .metadata
            .node
            .as_ref()
            .unwrap()
            .parent
            .as_ref()
            .unwrap();
        let root = projected
            .entry
            .block
            .iter()
            .find(|block| block.id.0 == root_id.0)
            .unwrap();
        assert!(
            root.text
                .wire_rows()
                .iter()
                .any(|row| row.trim() == "Failed and incomplete · 4 cases")
        );
        let other = projected
            .entry
            .block
            .iter()
            .find(|block| {
                block
                    .text
                    .wire_rows()
                    .iter()
                    .any(|row| row.contains("other failure · Failed"))
            })
            .unwrap();
        assert_ne!(
            other
                .metadata
                .node
                .as_ref()
                .unwrap()
                .parent
                .as_ref()
                .unwrap(),
            &parent_id
        );
        let TranscriptAction::Tool { call_id } = projected
            .action
            .get(&TargetId(failed_id.0.clone()))
            .unwrap()
        else {
            panic!("case output action missing")
        };
        let view = projected.tool.get_mut(call_id).unwrap();
        view.load_prefix(1024)?;
        assert_eq!(view.preview(true)?.row, ["case output only"]);
        let Some(crate::checks::adapter::AdapterResult::Tests(tests)) = &mut run.commands[0].result
        else {
            panic!("test results missing")
        };
        tests.cases.reverse();
        tests.items.reverse();
        // Exercise the same retained tree after a history serialization round trip.
        run = serde_json::from_slice(&serde_json::to_vec(&run)?)?;
        let reordered = render(&run, &mut registry)?;
        let row = reordered
            .entry
            .block
            .iter()
            .find(|block| {
                block
                    .text
                    .wire_rows()
                    .iter()
                    .any(|row| row.contains("breaks · Failed"))
            })
            .unwrap();
        assert_eq!(row.id, failed_id);
        assert_eq!(
            row.metadata.node.as_ref().unwrap().parent.as_ref(),
            Some(&parent_id)
        );
        std::fs::remove_file(output)?;
        let missing_output = render(&run, &mut registry)?;
        assert!(
            missing_output
                .tool
                .values()
                .any(|view| view.preview(true).is_ok_and(|preview| preview
                    .row
                    .iter()
                    .any(|row| row.contains("Case output unavailable"))))
        );
        let mut retry = run.commands[0].clone();
        retry.id = "runner-only".into();
        retry.result = None;
        retry.error = Some("runner could not start".into());
        run.commands.push(retry);
        assert!(check_summary(&run).starts_with("2 runs · "));
        assert!(check_summary(&run).contains("1/3 cases passed"));
        let retried = render(&run, &mut registry)?;
        let blocks = &retried.entry.block;
        let position = |needle: &str| {
            blocks
                .iter()
                .position(|block| {
                    block
                        .text
                        .wire_rows()
                        .iter()
                        .any(|row| row.contains(needle))
                })
                .unwrap_or_else(|| panic!("missing {needle}"))
        };
        let first = position("Run 1 · Tests");
        let second = position("Run 2 · Tests · Failed · 10ms · no cases reported");
        let first_end = &blocks[first].metadata.fold[0].end.block;
        let first_end = blocks
            .iter()
            .position(|block| &block.id == first_end)
            .unwrap();
        assert!(first < position("breaks · Failed") && first_end < second);
        assert_eq!(
            position("Runner failure · runner could not start"),
            second + 1
        );
        assert!(blocks[second + 2].text.wire_rows()[0].contains("Log"));
        Ok(())
    }

    #[test]
    fn categories_preserve_file_groups_repeated_runs_and_original_outcomes() -> Result<()> {
        let mut commands = Vec::new();
        for (index, category, file, state) in [
            (0, "format", "src/main.rs", "passed"),
            (1, "format", "src/main.rs", "failed"),
            (2, "test", "tests/ui.lua", "passed"),
            (3, "lint", "src/main.rs", "passed"),
            (4, "build", "game", "passed"),
        ] {
            commands.push(json!({
                "id":format!("run:{index}"), "command":"echo checked", "state":state,
                "started_at_ms":1,"completed_at_ms":1 + (index + 1) * 100,"exit_code":if state == "failed" {1} else {0},
                "error":null,"stdout":"unused","stderr":"unused","output":"unused","output_bytes":0,"preview":"",
                "context":{"purpose":"verify","definition_id":category,"name":format!("{category} check"),"area":".","reason":"selected",
                    "matched_files":[file],"category":category,"directory":".","selection":{"kind":"files","files":[file]},
                    "resolved":null,"depends_on":[]}
            }));
        }
        let run: CheckRun = serde_json::from_value(json!({
            "id":"run","owner":{"kind":"session","session_id":"session"},"revision":0,
            "shell":"system","executable":null,"workspace":".","environment_digest":"test",
            "started_at_ms":1,"completed_at_ms":11,"state":"failed",
            "progress":crate::plan::execution::SemanticProgress::default(),
            "workspace_identity":null,"workspace_digest":{},"commands":commands
        }))?;
        let projected = project(
            &TimelineEntry::Checks {
                id: "run".into(),

                created_at_ms: 1,
                run: (run.clone()).into(),
            },
            &WidthProfile::default(),
            crate::buffer::projection::FIXTURE_NOW_MS,
            false,
            &HashMap::new(),
            &HashMap::new(),
            &mut crate::buffer::identity::DisplayRegistry::default(),
        )?;
        let blocks = &projected.entry.block;
        let text = blocks
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .collect::<Vec<_>>()
            .join("\n");
        assert!(text.contains("5 runs · 3/4 checks passed"), "{text}");
        for category in ["Formatting", "Lint", "Tests", "Builds"] {
            assert!(text.contains(category));
        }
        assert!(text.contains("Run 1") && text.contains("Run 2"));
        assert!(
            text.contains("src/main.rs · 1 passed · 1 failed · 300ms"),
            "{text}"
        );
        assert!(text.contains("Run 1 · Passed · 100ms"), "{text}");
        assert!(text.contains("Run 2 · Failed · 200ms"), "{text}");
        assert!(
            text.contains("Formatting · 300ms · 2 runs · 0/1 passed"),
            "{text}"
        );
        assert!(
            text.contains("Tests · 300ms · 1 run · 1/1 checks passed"),
            "{text}"
        );
        assert!(!text.contains("format check"), "{text}");
        assert!(text.contains("Failed"));
        for category in ["format", "lint", "test", "build"] {
            let block = blocks
                .iter()
                .find(|block| block.id.0 == format!("run:category:{category}"))
                .unwrap();
            assert_eq!(
                block.metadata.node.as_ref().unwrap().default_display,
                NodeDisplay::Heading
            );
            assert_eq!(
                block.metadata.node.as_ref().unwrap().display,
                NodeDisplay::Heading
            );
            assert_eq!(
                block
                    .metadata
                    .node
                    .as_ref()
                    .unwrap()
                    .parent
                    .as_ref()
                    .unwrap()
                    .0,
                "run:checks"
            );
        }
        let mut retried = run.clone();
        for attempt in 2..5 {
            let mut command = run.commands[1].clone();
            command.id = format!("retry-{attempt}");
            command.state = if attempt == 4 {
                CheckState::Passed
            } else {
                CheckState::Failed
            };
            retried.commands.push(command);
        }
        let mut independent = run.commands[0].clone();
        independent.id = "independent".into();
        independent.context.as_mut().unwrap().definition_id = "other-format".into();
        retried.commands.push(independent);
        assert_eq!(check_summary(&retried), "9 runs · 5/5 checks passed");
        let mut regression = run.commands[1].clone();
        regression.id = "regression".into();
        retried.commands.push(regression.clone());
        assert_eq!(check_summary(&retried), "10 runs · 4/5 checks passed");
        regression.id = "excluded".into();
        regression.state = CheckState::Skipped;
        retried.commands.push(regression);
        assert_eq!(check_summary(&retried), "10 runs · 4/5 checks passed");

        let mut failed_run = run;
        failed_run.commands[0].state = CheckState::Failed;
        failed_run.commands[1].completed_at_ms = None;
        let failed_projection = project(
            &TimelineEntry::Checks {
                id: "run".into(),

                created_at_ms: 1,
                run: (failed_run).into(),
            },
            &WidthProfile::default(),
            crate::buffer::projection::FIXTURE_NOW_MS,
            false,
            &HashMap::new(),
            &HashMap::new(),
            &mut crate::buffer::identity::DisplayRegistry::default(),
        )?;
        let heading = failed_projection
            .entry
            .block
            .iter()
            .flat_map(|block| block.text.wire_rows())
            .find(|row| row.contains("src/main.rs · 0 passed · 2 failed"))
            .expect("failed file group omitted its outcome counts");
        assert_eq!(heading.trim(), "src/main.rs · 0 passed · 2 failed");
        Ok(())
    }

    /// Observe one provider turn that streams the given messages and then completes.
    fn observe_turn(
        exchange: &mut crate::exchange::Exchange,
        turn: &str,
        messages: &[(&str, forge_provider_api::AgentMessageRole, &str)],
        started_at_ms: i64,
        completed_at_ms: Option<i64>,
    ) -> Result<()> {
        use crate::turn::test_support;
        let address = test_support::address(exchange, turn);
        exchange.start_turn(address.clone(), started_at_ms)?;
        for (id, role, text) in messages {
            exchange.observe_event(
                &test_support::message(&address, *id, Some(*role), *text),
                started_at_ms,
            )?;
            exchange.observe_event(
                &test_support::message_completed(&address, id, text),
                started_at_ms,
            )?;
        }
        if let Some(completed_at_ms) = completed_at_ms {
            exchange.observe_event(
                &test_support::completed_event(
                    &address,
                    crate::turn::TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                    },
                    completed_at_ms,
                ),
                completed_at_ms,
            )?;
        }
        Ok(())
    }

    /// Record a passing check run anchored at the exchange's current source position.
    fn record_passing_check(
        exchange: &mut crate::exchange::Exchange,
        started_at_ms: i64,
    ) -> Result<()> {
        let run: CheckRun = serde_json::from_value(json!({
            "id":format!("run-{started_at_ms}"),
            "owner":crate::timeline::TimelineOwner::exchange(exchange),
            "revision":1,"shell":"system","executable":null,"workspace":".",
            "environment_digest":"test","started_at_ms":started_at_ms,
            "completed_at_ms":started_at_ms + 1,"state":"passed",
            "progress":crate::plan::execution::SemanticProgress::default(),
            "workspace_identity":null,"workspace_digest":{},"commands":[]
        }))?;
        exchange.record_check(run).map(drop)
    }

    fn rows_of(exchange: crate::exchange::Exchange) -> Result<Vec<String>> {
        crate::buffer::projection::tests::project_rows_expanded(&TimelineEntry::Exchange {
            id: exchange.id.clone(),
            created_at_ms: 0,
            exchange: exchange.into(),
            agent_by_id: HashMap::new(),
        })
    }

    fn check_headings(rows: &[String]) -> usize {
        rows.iter()
            .filter(|row| {
                row.trim_start_matches([' ', '▸', '▾'])
                    .starts_with("Checks · ")
            })
            .count()
    }

    /// A finished check run of a live turn is drawn once, at the exchange's level, even while
    /// the reader has the turn's Thought section open.
    ///
    /// The run was drawn inside the Thought by the commentary that owns it and again beneath the
    /// Thought as the exchange's results, so an expanded live turn showed two `Checks` rows.
    #[test]
    fn a_check_run_of_a_live_turn_is_drawn_once() -> Result<()> {
        use forge_provider_api::AgentMessageRole;
        let mut exchange: crate::exchange::Exchange = serde_json::from_value(json!({
            "id":"goal","session_id":"session","agent_id":"session:primary","ordinal":1,
            "prompt":"Continue","state":"running","created_at_ms":0,
            "attributed_matches_checkpoint":false,"node_list":[]
        }))?;
        exchange.resume(0)?;
        observe_turn(
            &mut exchange,
            "goal",
            &[(
                "commentary",
                AgentMessageRole::Commentary,
                "Checking the TypeScript types before running Vitest.",
            )],
            1,
            None,
        )?;
        record_passing_check(&mut exchange, 2)?;
        let rows = rows_of(exchange)?;
        assert_eq!(check_headings(&rows), 1, "{rows:#?}");
        Ok(())
    }
}
