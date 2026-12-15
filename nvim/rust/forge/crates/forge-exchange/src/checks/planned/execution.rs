//! Retain exact plan resolution and require a passing result for every required-present case.

use super::inventory::{InventoryResult, PlannedInventory};
use super::resolution::{Outcome, Resolution};
use crate::error::{Result, ensure};
use forge_checks::discovery::{DiscoverMode, TestItemId, TestSelection};
use forge_checks::results::CaseStatus;
use forge_plan::{PlanTestChange, PlanTestFile};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet};

/// Own a plan's authored inventory and the evidence produced by one admitted Check run.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(try_from = "RawExecution")]
pub struct PlannedTestExecution {
    requested: Vec<PlanTestFile>,
    test_scopes: BTreeMap<String, forge_plan::PlanTestScope>,
    inputs: Option<super::inputs::ResolutionInputs>,
    state: ResolutionState,
}

impl PlannedTestExecution {
    /// Create unresolved execution requirements from the validated authored inventory.
    pub fn new(
        requested: Vec<PlanTestFile>,
        test_scopes: BTreeMap<String, forge_plan::PlanTestScope>,
    ) -> Result<Self> {
        forge_plan::validate_plan_tests(&requested)?;
        ensure!(
            test_scopes.keys().all(|id| !id.is_empty()),
            "planned test scope has an empty check ID"
        );
        Ok(Self {
            requested,
            test_scopes,
            inputs: None,
            state: ResolutionState::Pending,
        })
    }

    /// Bind one immutable input before the attempt begins discovery.
    pub fn bind_inputs(&mut self, inputs: super::inputs::ResolutionInputs) -> Result<()> {
        ensure!(
            self.inputs.is_none(),
            "planned resolution inputs were already captured"
        );
        self.inputs = Some(inputs);
        Ok(())
    }

    /// Get the captured ownership and verification input when discovery has started.
    pub fn inputs(&self) -> Option<&super::inputs::ResolutionInputs> {
        self.inputs.as_ref()
    }

    /// Get the reviewer coverage choices retained with the authored inventory.
    pub fn test_scopes(&self) -> &BTreeMap<String, forge_plan::PlanTestScope> {
        &self.test_scopes
    }

    /// Validate the enclosing run without accessing mutable configuration or the filesystem.
    pub(in crate::checks) fn validate_context(
        &self,
        context: Option<&crate::checks::model::CheckRunContext>,
        owner: &crate::timeline::TimelineOwner,
        workspace: &str,
    ) -> Result<()> {
        if let Some(inputs) = &self.inputs {
            inputs.validate_context(
                context.ok_or_else(|| {
                    crate::error::rejected!("planned execution has no run context")
                })?,
                &self.test_scopes,
            )?;
            inputs.verification().validate_owner(owner, workspace)?;
        }
        Ok(())
    }

    /// Get the reviewer's coverage choice, defaulting to the required planned cases.
    pub fn scope(&self, check: &str) -> forge_plan::PlanTestScope {
        self.test_scopes.get(check).copied().unwrap_or_default()
    }

    /// Resolve all entries against one complete, exact cross-check inventory.
    pub fn resolve(
        &mut self,
        snapshot: String,
        inventories: &[PlannedInventory],
        config: &crate::checks::CheckConfig,
    ) {
        let entries =
            super::resolution::resolve(&self.requested, DiscoverMode::Exact, inventories, config)
                .into_iter()
                .map(|resolution| ResolvedTest {
                    resolution,
                    result: None,
                })
                .collect();
        self.state = ResolutionState::Resolved {
            snapshot,
            entries,
            inventories: inventories.to_vec(),
        };
    }

    /// Get whether any authored entry needs a discoverable owner or absence evidence.
    pub fn needs_discovery(&self) -> bool {
        !self.requested.is_empty()
    }

    /// Get the item selections without allowing an empty selection to mean the whole suite.
    pub fn selections(&self) -> BTreeMap<String, TestSelection> {
        let mut ids = BTreeMap::<String, Vec<TestItemId>>::new();
        for entry in self.entries() {
            if let Outcome::Resolved(candidate) = &entry.resolution.outcome {
                ids.entry(candidate.check.clone())
                    .or_default()
                    .push(candidate.id.clone());
            }
        }
        ids.into_iter()
            .map(|(check, mut ids)| {
                ids.sort();
                ids.dedup();
                (
                    check,
                    TestSelection {
                        ids,
                        affected: Vec::new(),
                    },
                )
            })
            .collect()
    }

    /// Name why no check of this run may start, or nothing when execution may proceed.
    ///
    /// Only an attempt without one complete resolution of its captured source blocks execution.
    /// A resolved attempt whose entries include missing or ambiguous tests still runs every
    /// check, selecting the planned tests that resolved, so the gate fails on the unresolved
    /// entries alone and the checks that do not depend on them report their own outcomes.
    pub fn execution_blocker(&self) -> Option<String> {
        match &self.state {
            ResolutionState::Pending => Some("planned test resolution has not completed".into()),
            ResolutionState::Invalidated { reason, .. } => Some(reason.clone()),
            ResolutionState::Resolved { .. } => None,
        }
    }

    /// Explain why planned tests could not be bound to discovered cases, omitting case outcomes.
    pub fn resolution_findings(&self) -> Vec<String> {
        match &self.state {
            ResolutionState::Pending => vec!["Planned test resolution has not completed".into()],
            ResolutionState::Invalidated { reason, .. } => vec![reason.clone()],
            ResolutionState::Resolved { entries, .. } => entries
                .iter()
                .filter(|entry| matches!(entry.resolution.outcome, Outcome::Problem(_)))
                .filter_map(|entry| entry.resolution.warning())
                .collect(),
        }
    }

    /// Invalidate the complete resolution when its source or configuration changes.
    pub fn invalidate(&mut self, reason: String) {
        let (entries, inventories) =
            match std::mem::replace(&mut self.state, ResolutionState::Pending) {
                ResolutionState::Pending => (Vec::new(), Vec::new()),
                ResolutionState::Resolved {
                    entries,
                    inventories,
                    ..
                }
                | ResolutionState::Invalidated {
                    entries,
                    inventories,
                    ..
                } => (entries, inventories),
            };
        self.state = ResolutionState::Invalidated {
            reason,
            entries,
            inventories,
        };
    }

    /// Retain each resolved case's own outcome rather than inferring it from its enclosing check.
    pub fn record_results<Context>(&mut self, commands: &[crate::checks::CommandCheck<Context>])
    where
        Context: Clone + Into<Option<crate::checks::model::CheckCommand>>,
    {
        let ResolutionState::Resolved { entries, .. } = &mut self.state else {
            return;
        };
        let observed = observed_results(commands);
        for entry in entries {
            let Outcome::Resolved(candidate) = &entry.resolution.outcome else {
                continue;
            };
            entry.result = observed
                .get(&(candidate.check.clone(), candidate.id.clone()))
                .cloned();
        }
    }

    /// Reject saved case outcomes that do not belong to this attempt's verification commands.
    pub(in crate::checks) fn validate_commands<Context>(
        &self,
        commands: &[crate::checks::CommandCheck<Context>],
    ) -> Result<()>
    where
        Context: Clone + Into<Option<crate::checks::model::CheckCommand>>,
    {
        let mut ids = BTreeSet::new();
        for command in commands {
            ensure!(
                !command.id.is_empty() && ids.insert(&command.id),
                "planned check run has an empty or duplicate command ID"
            );
            if let Some(forge_checks::adapter_result::AdapterResult::Tests(result)) =
                &command.result
            {
                let mut cases = BTreeSet::new();
                ensure!(
                    result.cases.iter().all(|case| cases.insert(&case.id)),
                    "planned verification command has duplicate case results"
                );
            }
        }
        let observed = observed_results(commands);
        for entry in self.entries() {
            let (Outcome::Resolved(candidate), Some(result)) =
                (&entry.resolution.outcome, &entry.result)
            else {
                continue;
            };
            ensure!(
                observed.get(&(candidate.check.clone(), candidate.id.clone())) == Some(result),
                "planned case {} / {} does not match its retained verification command {}",
                candidate.check,
                candidate.id.as_str(),
                result.command_id
            );
        }
        Ok(())
    }

    /// Require exact absence or a passing case at the recorded source snapshot.
    pub fn satisfied(&self) -> bool {
        matches!(&self.state, ResolutionState::Resolved { entries, .. } if entries.iter().all(|entry| {
            match entry.resolution.outcome {
                Outcome::Absent => true,
                Outcome::Resolved(_) => entry.status() == Some(CaseStatus::Passed),
                Outcome::Problem(_) => false,
            }
        }))
    }

    /// Explain unresolved, invalidated, skipped, unfinished, and failing plan obligations.
    pub fn findings(&self) -> Vec<String> {
        match &self.state {
            ResolutionState::Pending => vec!["Planned test resolution has not completed".into()],
            ResolutionState::Invalidated { reason, .. } => vec![reason.clone()],
            ResolutionState::Resolved { entries, .. } => entries
                .iter()
                .filter_map(|entry| {
                    let resolution = &entry.resolution;
                    match &resolution.outcome {
                        Outcome::Problem(_) => resolution.warning(),
                        Outcome::Absent => None,
                        Outcome::Resolved(candidate) => {
                            let status = match entry.status() {
                                Some(CaseStatus::Passed) => return None,
                                Some(CaseStatus::Skipped) | None => "not run",
                                Some(CaseStatus::Failed) => "failed",
                                Some(CaseStatus::TimedOut) => "timed out",
                                Some(CaseStatus::Errored) => "errored",
                            };
                            Some(format!(
                                "{}: planned test {} ({}, check {}) was {status}",
                                resolution.file,
                                resolution.name,
                                candidate.id.as_str(),
                                candidate.check
                            ))
                        }
                    }
                })
                .collect(),
        }
    }

    /// Get retained resolutions independently of validity for inspection and diagnostics.
    fn entries(&self) -> &[ResolvedTest] {
        match &self.state {
            ResolutionState::Pending => &[],
            ResolutionState::Resolved { entries, .. }
            | ResolutionState::Invalidated { entries, .. } => entries,
        }
    }

    /// Get the captured inventories that justify each retained resolution.
    fn inventories(&self) -> &[PlannedInventory] {
        match &self.state {
            ResolutionState::Pending => &[],
            ResolutionState::Resolved { inventories, .. }
            | ResolutionState::Invalidated { inventories, .. } => inventories,
        }
    }
}

/// Separate pending discovery from snapshot-bound evidence and explicitly invalidated evidence.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(tag = "state", rename_all = "snake_case")]
enum ResolutionState {
    Pending,
    Resolved {
        snapshot: String,
        entries: Vec<ResolvedTest>,
        inventories: Vec<PlannedInventory>,
    },
    Invalidated {
        reason: String,
        entries: Vec<ResolvedTest>,
        inventories: Vec<PlannedInventory>,
    },
}

/// Keep case results separate from absence outcomes, which never fabricate a case result.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
struct ResolvedTest {
    resolution: Resolution,
    result: Option<CaseResult>,
}

impl ResolvedTest {
    /// Get the observed status without losing its owning verification command.
    fn status(&self) -> Option<CaseStatus> {
        self.result.as_ref().map(|result| result.status)
    }
}

/// Identify the command in this attempt that reported a required case's terminal status.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
struct CaseResult {
    command_id: String,
    status: CaseStatus,
}

/// Validate restored execution evidence before allowing it to participate in a completion gate.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct RawExecution {
    requested: Vec<PlanTestFile>,
    test_scopes: BTreeMap<String, forge_plan::PlanTestScope>,
    inputs: Option<super::inputs::ResolutionInputs>,
    state: ResolutionState,
}

impl TryFrom<RawExecution> for PlannedTestExecution {
    type Error = crate::ExchangeError;

    /// Reject mismatched inventories and outcomes that claim impossible presence or absence.
    fn try_from(raw: RawExecution) -> Result<Self> {
        let RawExecution {
            requested,
            test_scopes,
            inputs,
            state,
        } = raw;
        let mut result = Self::new(requested, test_scopes)?;
        result.state = state;
        result.inputs = inputs;
        match &result.state {
            ResolutionState::Pending => return Ok(result),
            ResolutionState::Resolved { snapshot, .. } => {
                ensure!(!snapshot.is_empty(), "planned test snapshot is empty");
                result
                    .inputs
                    .as_ref()
                    .ok_or_else(|| {
                        crate::error::rejected!("planned resolution inputs are missing")
                    })?
                    .validate_snapshot(snapshot)?;
            }
            ResolutionState::Invalidated {
                reason,
                entries,
                inventories,
            } => {
                ensure!(
                    !reason.is_empty(),
                    "planned test invalidation reason is empty"
                );
                // A source change may invalidate an attempt before it produces any inventory.
                if entries.is_empty() && inventories.is_empty() {
                    return Ok(result);
                }
            }
        }
        let inputs = result
            .inputs
            .as_ref()
            .ok_or_else(|| crate::error::rejected!("planned resolution inputs are missing"))?;
        let expected_checks = if result.needs_discovery() {
            inputs.participants()
        } else {
            Vec::new()
        };
        ensure!(
            expected_checks
                .iter()
                .copied()
                .eq(result.inventories().iter().map(PlannedInventory::check)),
            "planned inventories differ from the captured participating checks"
        );
        let mut checks = BTreeSet::new();
        for inventory in result.inventories() {
            ensure!(
                checks.insert(inventory.check()),
                "duplicate planned inventory check"
            );
            if let InventoryResult::Available(discovery) = inventory.discovery() {
                ensure!(
                    discovery.mode() == DiscoverMode::Exact,
                    "retained planned inventory is not exact"
                );
            }
        }
        let resolutions = super::resolution::resolve(
            &result.requested,
            DiscoverMode::Exact,
            result.inventories(),
            inputs.config(),
        );
        ensure!(
            result
                .entries()
                .iter()
                .map(|entry| &entry.resolution)
                .eq(resolutions.iter()),
            "retained planned resolutions differ from captured inventories"
        );
        let expected = result
            .requested
            .iter()
            .flat_map(|file| file.cases.iter().map(move |case| (&file.file, case)));
        ensure!(
            result.entries().len() == expected.clone().count(),
            "planned resolution inventory does not match its authored tests"
        );
        let mut selected = BTreeSet::new();
        for (entry, (file, case)) in result.entries().iter().zip(expected) {
            let resolution = &entry.resolution;
            ensure!(
                &resolution.file == file
                    && resolution.name == case.name
                    && resolution.change == case.change,
                "planned resolution identity differs from its authored test"
            );
            match &resolution.outcome {
                Outcome::Resolved(candidate) => {
                    ensure!(
                        entry
                            .result
                            .as_ref()
                            .is_none_or(|result| !result.command_id.is_empty()),
                        "planned case result has an empty verification command ID"
                    );
                    ensure!(
                        case.change != PlanTestChange::Removed,
                        "removed test cannot resolve to an execution case"
                    );
                    ensure!(
                        !candidate.check.is_empty() && !candidate.name.is_empty(),
                        "planned case identity is empty"
                    );
                    ensure!(
                        case.target.as_deref().is_none_or(|target| inputs
                            .config()
                            .test_target(target)
                            .is_ok_and(|definition| definition.id == candidate.check)),
                        "a targeted case resolved outside its target check"
                    );
                    ensure!(
                        selected.insert((&candidate.check, &candidate.id)),
                        "multiple planned entries share one resolved case"
                    );
                }
                Outcome::Absent => ensure!(
                    case.change == PlanTestChange::Removed && entry.result.is_none(),
                    "only a removed test can have absence evidence"
                ),
                Outcome::Problem(_) => ensure!(
                    entry.result.is_none(),
                    "unresolved test cannot have a case result"
                ),
            }
        }
        Ok(result)
    }
}

/// Select the last reported case outcome from this attempt's own verification commands.
fn observed_results<Context>(
    commands: &[crate::checks::CommandCheck<Context>],
) -> BTreeMap<(String, TestItemId), CaseResult>
where
    Context: Clone + Into<Option<crate::checks::model::CheckCommand>>,
{
    let mut observed = BTreeMap::new();
    for command in commands {
        let Some(context) = command.context.clone().into() else {
            continue;
        };
        if !command.selected
            || command.reused_from.is_some()
            || command.started_at_ms.is_none()
            || matches!(
                command.state,
                crate::checks::CheckState::Pending
                    | crate::checks::CheckState::Running
                    | crate::checks::CheckState::Skipped
                    | crate::checks::CheckState::Blocked
            )
            || context.purpose != crate::checks::CheckPurpose::Verify
            || context.category != crate::checks::CheckCategory::Test
        {
            continue;
        }
        match &command.result {
            Some(forge_checks::adapter_result::AdapterResult::Tests(result)) => {
                for case in &result.cases {
                    if let Some(status) = case.status {
                        observed.insert(
                            (context.definition_id.clone(), case.id.clone()),
                            CaseResult {
                                command_id: command.id.clone(),
                                status,
                            },
                        );
                    }
                }
            }
            Some(
                forge_checks::adapter_result::AdapterResult::Diagnostics(_)
                | forge_checks::adapter_result::AdapterResult::Format(_),
            )
            | None => {}
        }
    }
    observed
}

#[cfg(any(test, feature = "test-fixtures"))]
impl PlannedTestExecution {
    /// Resolve the fixture's four authored `tests.rs` cases against an exact inventory of
    /// `tests` that discovered only the named cases, as a completed discovery would.
    pub fn resolved_fixture(discovered: &[&str]) -> Self {
        let mut execution = tests::execution(tests::requested(), Default::default()).unwrap();
        execution.resolve(
            "snapshot".into(),
            &[tests::inventory_of(discovered)],
            &crate::checks::CheckConfig {
                version: 2,
                definitions: Vec::new(),
            },
        );
        execution
    }
}

#[cfg(any(test, feature = "test-fixtures"))]
mod tests {
    use super::*;
    use forge_checks::discovery::{Discovery, TestItem};

    /// Bind fixture execution to a complete configuration and an empty, owned verification ledger.
    pub(super) fn execution(
        requested: Vec<PlanTestFile>,
        scopes: BTreeMap<String, forge_plan::PlanTestScope>,
    ) -> Result<PlannedTestExecution> {
        let (execution, _) = prepared_run(requested, scopes)?;
        Ok(execution)
    }

    /// Capture the same task and discovery settings for both the run and its planned tests.
    fn prepared_run(
        requested: Vec<PlanTestFile>,
        scopes: BTreeMap<String, forge_plan::PlanTestScope>,
    ) -> Result<(PlannedTestExecution, crate::checks::PreparedCheckRun)> {
        use forge_checks::*;
        let config = CheckConfig {
            version: 2,
            definitions: vec![CheckDefinition {
                id: "tests".into(),
                name: "tests".into(),
                category: CheckCategory::Test,
                enabled: true,
                auto: true,
                area: "tests".into(),
                trigger: CheckTrigger::AnyChange,
                scope: CheckScope::All,
                directory: ".".into(),
                runner: CheckRunner::Adapter(adapter::AdapterConfig::Script(
                    adapter::ScriptAdapterConfig {
                        command: vec!["unused".into()],
                    },
                )),
                depends_on: Vec::new(),
            }],
        };
        let helpers = BTreeMap::<String, String>::new();
        let snapshot = ConfigSnapshot {
            explicit: None,
            digest: forge_plan::digest_serialized(&(&config, &helpers))?,
            config,
            helper_digest: helpers,
        };
        let context = crate::checks::model::CheckRunContext {
            automatic: true,
            trigger: "Plan execution".into(),
            task_id: Some("task".into()),
            snapshot,
            overrides: Default::default(),
            task_overrides: Default::default(),
            changed_files: Vec::new(),
        };
        let mut execution = PlannedTestExecution::new(requested, scopes.clone())?;
        let discovery = DiscoveryInputs {
            snapshot: context.snapshot.clone(),
            task_id: context.task_id.clone(),
            overrides: context.task_overrides.clone(),
        };
        let workspace = std::env::temp_dir().canonicalize()?;
        let run = crate::checks::PreparedCheckRun {
            id: "snapshot".into(),
            owner: Box::new(crate::timeline::TimelineOwner::session("session")),
            revision: 0,
            context,
            lifecycle: Vec::new(),
            shell: Default::default(),
            executable: None,
            workspace: workspace.to_string_lossy().into_owned(),
            environment_digest: String::new(),
            started_at_ms: 1,
            completed_at_ms: None,
            cancelled_inputs: None,
            cancelled_run_id: None,
            state: CheckState::Running,
            progress: Default::default(),
            planned_tests: None,
            workspace_identity: Some("snapshot".into()),
            workspace_digest: Default::default(),
            commands: Vec::new(),
        };
        execution.bind_inputs(super::super::inputs::ResolutionInputs::capture(
            "session", &workspace, &run, discovery, scopes,
        )?)?;
        Ok((execution, run))
    }

    /// Build a validated authored inventory containing each coverage obligation.
    pub(super) fn requested() -> Vec<PlanTestFile> {
        vec![PlanTestFile {
            file: "tests.rs".into(),
            cases: [
                ("new_case", PlanTestChange::New, "new coverage"),
                (
                    "modified_case",
                    PlanTestChange::Modified,
                    "changed coverage",
                ),
                ("reused_case", PlanTestChange::Reused, "regression coverage"),
                ("removed_case", PlanTestChange::Removed, "obsolete coverage"),
            ]
            .into_iter()
            .map(
                |(name, change, description)| forge_plan::design::test_selection::PlanTestCase {
                    name: name.into(),
                    change,
                    description: description.into(),
                    target: None,
                },
            )
            .collect(),
        }]
    }

    /// Supply exact discovered cases with opaque identity and known source ownership.
    #[cfg(test)]
    fn inventory() -> PlannedInventory {
        inventory_of(&["new_case", "modified_case", "reused_case"])
    }

    /// Supply an exact inventory of `tests.rs` that discovered only the named cases.
    pub(super) fn inventory_of(discovered: &[&str]) -> PlannedInventory {
        PlannedInventory::new::<crate::ExchangeError>(
            "tests".into(),
            Ok(Discovery::new(
                discovered
                    .iter()
                    .copied()
                    .map(|name| TestItem {
                        id: name.to_string().try_into().unwrap(),
                        parent: None,
                        label: name.into(),
                        case: true,
                        name: Some(name.into()),
                        path: Some("tests.rs".into()),
                        line: Some(1),
                    })
                    .collect(),
                DiscoverMode::Exact,
            )
            .unwrap()),
        )
        .unwrap()
    }

    /// Build a passing check whose case statuses can still leave the plan unsatisfied.
    #[cfg(test)]
    fn command(
        status: Option<CaseStatus>,
    ) -> crate::checks::CommandCheck<crate::checks::model::CheckCommand> {
        use forge_checks::{
            adapter_result::AdapterResult,
            results::{TestRunResult, pending_case},
        };
        let cases = ["new_case", "modified_case", "reused_case"]
            .into_iter()
            .map(|id| {
                let mut case = pending_case(id.to_owned().try_into().unwrap(), None).unwrap();
                case.status = status;
                case.duration_ms = Some(0);
                case
            })
            .collect();
        crate::checks::CommandCheck {
            selected: true,
            evidence: None,
            reused_from: None,
            id: "run:0".into(),
            command: "tests".into(),
            context: crate::checks::model::CheckCommand {
                outcome: None,
                purpose: forge_checks::CheckPurpose::Verify,
                preparation: None,
                operation: None,
                invocation: None,
                definition_id: "tests".into(),
                name: "tests".into(),
                area: "tests".into(),
                reason: "planned".into(),
                matched_files: Vec::new(),
                category: forge_checks::CheckCategory::Test,
                directory: ".".into(),
                selection: forge_checks::CheckSelection::All,
                resolved: None,
                depends_on: Vec::new(),
            },
            state: forge_checks::CheckState::Passed,
            started_at_ms: Some(1),
            completed_at_ms: Some(2),
            exit_code: Some(0),
            error: None,
            output_bytes: 0,
            live_output: Default::default(),
            preview: String::new(),
            result: Some(AdapterResult::Tests(TestRunResult {
                diagnostics: Vec::new(),
                truncated: Default::default(),
                selection: Default::default(),
                items: Vec::new(),
                widened: None,
                cases,
                not_found: Vec::new(),
                error: None,
                protocol_error: None,
                exit: Some(0),
                cancelled: false,
                unsupported: false,
                output_truncated_bytes: 0,
            })),
            adapter_progress: None,
        }
    }

    /// Saved passes must reference this attempt's selected verification result for the same case.
    #[cfg(test)]
    fn saved_run(
        commands: Vec<crate::checks::CommandCheck<crate::checks::model::CheckCommand>>,
    ) -> crate::checks::CheckRun {
        let (mut execution, mut run) = prepared_run(requested(), Default::default()).unwrap();
        execution.resolve(
            "snapshot".into(),
            &[inventory()],
            &crate::checks::CheckConfig {
                version: 2,
                definitions: Vec::new(),
            },
        );
        execution.record_results(&commands);
        run.id = "run".into();
        run.completed_at_ms = Some(2);
        run.state = crate::checks::CheckState::Passed;
        run.planned_tests = Some(execution);
        run.commands = commands;
        run.into_record()
    }

    #[cfg(test)]
    fn retried_run() -> crate::checks::CheckRun {
        let first = command(Some(CaseStatus::Failed));
        let mut last = command(Some(CaseStatus::Passed));
        last.id = "run:1".into();
        saved_run(vec![first, last])
    }

    /// Reopen through the history decoder so both command and context checks run.
    #[cfg(test)]
    fn restore(run: &crate::checks::CheckRun) -> serde_json::Result<crate::checks::CheckRun> {
        serde_json::from_slice(&serde_json::to_vec(run)?)
    }

    /// Access the saved evidence to model corruption that the live reducer prevents.
    #[cfg(test)]
    fn resolved(
        execution: &mut PlannedTestExecution,
    ) -> (&mut Vec<ResolvedTest>, &mut Vec<PlannedInventory>) {
        let ResolutionState::Resolved {
            entries,
            inventories,
            ..
        } = &mut execution.state
        else {
            panic!("fixture has no resolved evidence")
        };
        (entries, inventories)
    }

    /// Require the final verification attempt to own every accepted pass.
    #[test]
    fn restored_run_rejects_detached_planned_results() {
        let source = retried_run();
        let restored = restore(&source).unwrap();
        assert_eq!(
            restored.status(),
            forge_plan::verification::VerificationStatus::Passed
        );
        let result = restored.planned_tests.as_ref().unwrap().entries()[0]
            .result
            .as_ref()
            .unwrap();
        assert_eq!(result.command_id, "run:1");
        for command_id in ["run:0", ""] {
            let mut invalid = source.clone();
            let (entries, _) = resolved(invalid.planned_tests.as_mut().unwrap());
            entries[0].result.as_mut().unwrap().command_id = command_id.into();
            assert!(restore(&invalid).is_err());
        }
        let mut changed = source.clone();
        let (entries, _) = resolved(changed.planned_tests.as_mut().unwrap());
        entries[0].result.as_mut().unwrap().status = CaseStatus::Failed;
        assert!(restore(&changed).is_err());
        let mut missing = source;
        missing.commands.pop();
        assert!(restore(&missing).is_err());
    }

    /// Reject stale, unselected, or unrelated attempts even if they report passing cases.
    #[test]
    fn restored_pass_requires_a_started_verification_command() {
        use forge_checks::{CheckCategory, CheckPurpose, CheckState};
        let source = retried_run();
        let reject = |edit: fn(&mut crate::checks::CommandCheck)| {
            let mut invalid = source.clone();
            edit(&mut invalid.commands[1]);
            assert!(restore(&invalid).is_err());
        };
        reject(|command| command.id = "different-command".into());
        reject(|command| command.id = "run:0".into());
        reject(|command| command.selected = false);
        reject(|command| command.state = CheckState::Skipped);
        reject(|command| command.state = CheckState::Pending);
        reject(|command| command.started_at_ms = None);
        reject(|command| command.context = None);
        reject(|command| command.context.as_mut().unwrap().purpose = CheckPurpose::Prepare);
        reject(|command| command.context.as_mut().unwrap().category = CheckCategory::Custom);
        reject(|command| command.context.as_mut().unwrap().definition_id = "other".into());
        reject(|command| command.reused_from = Some(("older-run".into(), "older-command".into())));
        reject(|command| command.result = None);
    }

    /// Prevent duplicated or substituted case results from satisfying the planned gate.
    #[test]
    fn restored_pass_requires_the_reported_case() {
        let source = retried_run();
        let reject = |edit: fn(&mut Vec<forge_checks::results::CaseResult>)| {
            let mut invalid = source.clone();
            let Some(forge_checks::adapter_result::AdapterResult::Tests(result)) =
                &mut invalid.commands[1].result
            else {
                panic!("fixture has no test result")
            };
            edit(&mut result.cases);
            assert!(restore(&invalid).is_err());
        };
        reject(|cases| cases[0].status = Some(CaseStatus::Skipped));
        reject(|cases| cases[0].id = "other-case".to_owned().try_into().unwrap());
        reject(|cases| cases.push(cases[0].clone()));
    }

    #[test]
    fn invalidated_and_unfinished_results_never_restore_a_passing_gate() {
        let mut invalidated = retried_run();
        invalidated
            .planned_tests
            .as_mut()
            .unwrap()
            .invalidate("source changed".into());
        assert_eq!(
            restore(&invalidated).unwrap().status(),
            forge_plan::verification::VerificationStatus::Failed
        );
        invalidated.commands[1].result = None;
        assert!(restore(&invalidated).is_err());

        let mut unfinished = retried_run();
        let (entries, _) = resolved(unfinished.planned_tests.as_mut().unwrap());
        entries[0].result = None;
        assert_eq!(
            restore(&unfinished).unwrap().status(),
            forge_plan::verification::VerificationStatus::Failed
        );
    }

    /// Reject evidence attributed to another task, owner or reviewer choice.
    #[test]
    fn restored_run_requires_complete_consistent_resolution_inputs() {
        let source = saved_run(vec![command(Some(CaseStatus::Passed))]);
        let reject = |edit: fn(&mut crate::checks::CheckRun)| {
            let mut invalid = source.clone();
            edit(&mut invalid);
            assert!(restore(&invalid).is_err());
        };
        reject(|run| run.planned_tests.as_mut().unwrap().inputs = None);
        reject(|run| run.context.as_mut().unwrap().task_id = Some("other-task".into()));
        reject(|run| {
            run.context.as_mut().unwrap().overrides = BTreeMap::from([("tests".into(), false)])
        });
        reject(|run| {
            run.context.as_mut().unwrap().task_overrides.enabled =
                BTreeMap::from([("tests".into(), false)])
        });
        reject(|run| {
            run.planned_tests.as_mut().unwrap().test_scopes =
                BTreeMap::from([("tests".into(), forge_plan::PlanTestScope::WholeSuite)])
        });
        reject(|run| *run.owner = crate::timeline::TimelineOwner::session("other-session"));
        reject(|run| run.workspace = "other-workspace".into());
        reject(|run| {
            let ResolutionState::Resolved { snapshot, .. } =
                &mut run.planned_tests.as_mut().unwrap().state
            else {
                panic!("expected resolved evidence")
            };
            *snapshot = "other-source".into();
        });
    }

    /// A passing enclosing check never substitutes for each planned case's passing result.
    #[test]
    fn planned_gate_requires_each_present_case_and_preserves_absence() {
        let mut execution = execution(requested(), Default::default()).unwrap();
        assert!(!execution.satisfied());
        execution.resolve(
            "snapshot".into(),
            &[inventory()],
            &crate::checks::CheckConfig {
                version: 2,
                definitions: Vec::new(),
            },
        );
        assert!(execution.execution_blocker().is_none());
        assert!(execution.resolution_findings().is_empty());
        assert_eq!(execution.selections()["tests"].ids.len(), 3);
        for status in [
            None,
            Some(CaseStatus::Skipped),
            Some(CaseStatus::Failed),
            Some(CaseStatus::TimedOut),
            Some(CaseStatus::Errored),
        ] {
            execution.record_results(&[command(status)]);
            assert!(!execution.satisfied(), "unexpected pass for {status:?}");
            assert_eq!(execution.findings().len(), 3);
        }
        execution.record_results(&[command(Some(CaseStatus::Passed))]);
        assert!(execution.satisfied());
        assert!(execution.findings().is_empty());

        execution.invalidate("source changed".into());
        assert!(!execution.satisfied());
        assert_eq!(execution.findings(), vec!["source changed"]);

        execution.invalidate("check configuration changed".into());
        assert_eq!(execution.findings(), vec!["check configuration changed"]);
    }

    /// A missing planned test fails the gate without stopping execution or selecting nothing:
    /// the present tests stay selected, and only the missing one is a resolution finding.
    #[test]
    fn a_missing_planned_test_keeps_execution_and_present_selections() {
        let mut execution = PlannedTestExecution::resolved_fixture(&["new_case", "reused_case"]);
        assert_eq!(execution.execution_blocker(), None);
        let findings = execution.resolution_findings();
        assert_eq!(findings.len(), 1, "{findings:?}");
        assert!(
            findings[0].contains("planned test modified_case"),
            "{findings:?}"
        );
        assert_eq!(
            execution.selections()["tests"]
                .ids
                .iter()
                .map(TestItemId::as_str)
                .collect::<Vec<_>>(),
            ["new_case", "reused_case"]
        );
        assert!(!execution.satisfied());
        execution.invalidate("source changed".into());
        assert_eq!(
            execution.execution_blocker().as_deref(),
            Some("source changed")
        );
        let pending = super::tests::execution(requested(), Default::default()).unwrap();
        assert!(pending.execution_blocker().is_some());
    }

    /// Preserve supplementary provenance and verify absence only from the retained exact inventory.
    #[test]
    fn supplementary_sources_survive_restore_without_adding_static_cases() {
        let mut discovered = inventory();
        let InventoryResult::Available(primary) = discovered.discovery() else {
            panic!("fixture has no exact inventory");
        };
        let mut items = primary.items().to_vec();
        items[0].path = None;
        items[0].line = None;
        discovered = PlannedInventory::new::<crate::ExchangeError>(
            "tests".into(),
            Ok(Discovery::new(items, DiscoverMode::Exact).unwrap()),
        )
        .unwrap();
        discovered.supplement::<crate::ExchangeError>(Ok(Discovery::new(
            vec![
                TestItem {
                    id: "new_case".to_owned().try_into().unwrap(),
                    parent: None,
                    label: "new_case".into(),
                    case: true,
                    name: Some("new_case".into()),
                    path: Some("tests.rs".into()),
                    line: Some(2),
                },
                TestItem {
                    id: "removed_case".to_owned().try_into().unwrap(),
                    parent: None,
                    label: "removed_case".into(),
                    case: true,
                    name: Some("removed_case".into()),
                    path: Some("tests.rs".into()),
                    line: Some(3),
                },
            ],
            DiscoverMode::Static,
        )
        .unwrap()));
        let mut execution = execution(requested(), Default::default()).unwrap();
        execution.resolve(
            "snapshot".into(),
            &[discovered],
            &crate::checks::CheckConfig {
                version: 2,
                definitions: Vec::new(),
            },
        );
        execution.record_results(&[command(Some(CaseStatus::Passed))]);
        let restored = validate_execution(execution.clone()).unwrap();
        assert!(restored.satisfied());
        let (entries, _) = resolved(&mut execution);
        let Outcome::Resolved(candidate) = &mut entries[0].resolution.outcome else {
            panic!("expected a resolved case")
        };
        candidate.source = super::super::inventory::SourceLocation::Static {
            path: "tests.rs".into(),
            line: Some(8),
        };
        assert!(validate_execution(execution).is_err());
    }

    /// Empty inventories need no tests, while removal requires a participating exact inventory.
    #[test]
    fn empty_and_removal_only_inventories_have_distinct_gates() {
        let mut empty = execution(Vec::new(), Default::default()).unwrap();
        empty.resolve(
            "snapshot".into(),
            &[],
            &crate::checks::CheckConfig {
                version: 2,
                definitions: Vec::new(),
            },
        );
        assert!(empty.satisfied());
        assert!(empty.selections().is_empty());
        let mut requested = requested();
        requested[0]
            .cases
            .retain(|case| case.change == PlanTestChange::Removed);
        let mut removed = execution(requested, Default::default()).unwrap();
        removed.resolve(
            "snapshot".into(),
            &[],
            &crate::checks::CheckConfig {
                version: 2,
                definitions: Vec::new(),
            },
        );
        assert!(!removed.satisfied());
        removed.resolve(
            "snapshot".into(),
            &[inventory()],
            &crate::checks::CheckConfig {
                version: 2,
                definitions: Vec::new(),
            },
        );
        assert!(removed.satisfied());
        assert!(removed.selections().is_empty());
    }

    /// Run the saved evidence validator on a typed record with altered discovery facts.
    #[cfg(test)]
    fn validate_execution(execution: PlannedTestExecution) -> Result<PlannedTestExecution> {
        let PlannedTestExecution {
            requested,
            test_scopes,
            inputs,
            state,
        } = execution;
        RawExecution {
            requested,
            test_scopes,
            inputs,
            state,
        }
        .try_into()
    }

    /// Reject changed identities, fabricated absence, missing entries and duplicate coverage.
    #[test]
    fn restored_resolution_validates_its_authored_inventory() {
        let mut pending = execution(requested(), Default::default()).unwrap();
        pending.invalidate("source changed before discovery".into());
        assert!(!validate_execution(pending).unwrap().satisfied());
        let source =
            PlannedTestExecution::resolved_fixture(&["new_case", "modified_case", "reused_case"]);
        let reject = |edit: fn(&mut Vec<ResolvedTest>)| {
            let mut invalid = source.clone();
            edit(resolved(&mut invalid).0);
            assert!(validate_execution(invalid).is_err());
        };
        reject(|entries| {
            entries.pop();
        });
        reject(|entries| entries[0].resolution.outcome = Outcome::Absent);
        reject(|entries| entries[1].resolution.outcome = entries[0].resolution.outcome.clone());
        reject(|entries| entries[0].resolution.name = "other".into());
        reject(|entries| {
            let Outcome::Resolved(candidate) = &mut entries[0].resolution.outcome else {
                panic!("expected a resolved case")
            };
            candidate.source = super::super::inventory::SourceLocation::Exact {
                path: "wrong.rs".into(),
                line: Some(1),
            };
        });
    }

    /// Only a complete, exact discovery may certify that a removed case is absent.
    #[test]
    fn restored_absence_requires_the_original_exact_discovery() {
        let source =
            PlannedTestExecution::resolved_fixture(&["new_case", "modified_case", "reused_case"]);
        let InventoryResult::Available(primary) = source.inventories()[0].discovery() else {
            panic!("expected a successful discovery")
        };
        let approximate = PlannedInventory::new::<crate::ExchangeError>(
            "tests".into(),
            Ok(Discovery::new(primary.items().to_vec(), DiscoverMode::Static).unwrap()),
        )
        .unwrap();
        for inventories in [
            Vec::new(),
            vec![inventory(), inventory()],
            vec![approximate],
            vec![inventory_of(&[
                "new_case",
                "modified_case",
                "reused_case",
                "removed_case",
            ])],
        ] {
            let mut invalid = source.clone();
            *resolved(&mut invalid).1 = inventories;
            assert!(validate_execution(invalid).is_err());
        }
    }

    /// Whole-suite choices survive restoration and cannot excuse a skipped planned case.
    #[test]
    fn whole_suite_preserves_planned_obligations_after_restore() {
        let scopes = BTreeMap::from([("tests".into(), forge_plan::PlanTestScope::WholeSuite)]);
        let mut execution = execution(requested(), scopes.clone()).unwrap();
        assert_eq!(
            execution.scope("tests"),
            forge_plan::PlanTestScope::WholeSuite
        );
        assert_eq!(execution.scope("other"), forge_plan::PlanTestScope::Planned);
        execution.resolve(
            "snapshot".into(),
            &[inventory()],
            &crate::checks::CheckConfig {
                version: 2,
                definitions: Vec::new(),
            },
        );
        execution.record_results(&[command(Some(CaseStatus::Skipped))]);
        assert!(!execution.satisfied());
        execution.record_results(&[command(Some(CaseStatus::Passed))]);
        assert!(execution.satisfied());
        let restored: PlannedTestExecution = validate_execution(execution).unwrap();
        assert_eq!(restored.test_scopes(), &scopes);
        assert!(restored.satisfied());
    }
}
