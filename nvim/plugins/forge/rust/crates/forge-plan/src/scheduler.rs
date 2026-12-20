use super::document::{PlanDocument, PlanSubtask, PlanTask, ProgramEntityChange};
use serde::{Deserialize, Serialize};
use std::collections::HashSet;

/// Defines the execution state of one complete plan task.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanTaskState {
    #[default]
    Pending,
    Active,
    Complete,
    Blocked,
}

#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanTaskOutcome {
    Complete,
    Blocked,
}

impl From<PlanTaskOutcome> for PlanTaskState {
    fn from(outcome: PlanTaskOutcome) -> Self {
        match outcome {
            PlanTaskOutcome::Complete => Self::Complete,
            PlanTaskOutcome::Blocked => Self::Blocked,
        }
    }
}

/// Defines the reported outcome of one plan-linked test case.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum PlanTestStatus {
    Passed,
    Failed,
    Skipped,
    NotRun,
}

/// Represents one test result attached to task completion evidence.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
pub struct PlanTestResult {
    pub test_subtask_path: Option<String>,
    pub status: PlanTestStatus,
    pub command: Option<String>,
    pub detail: Option<String>,
}

/// Tracks granular evidence while one complete task remains the scheduling unit.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct PlanTaskExecution {
    pub task_id: String,
    pub stage_id: String,
    pub plan_version: u64,
    pub definition: PlanTask,
    pub entity_changes: Vec<ProgramEntityChange>,
    pub task_path: String,
    pub state: PlanTaskState,
    #[serde(default)]
    pub started_at_ms: Option<i64>,
    #[serde(default)]
    pub completed_at_ms: Option<i64>,
    #[serde(default)]
    pub completed_subtask_paths: Vec<String>,
    #[serde(default)]
    pub completed_entity_paths: Vec<String>,
    #[serde(default)]
    pub test_results: Vec<PlanTestResult>,
    #[serde(default)]
    pub changed_paths: Vec<String>,
    pub summary: Option<String>,
    pub blocking_reason: Option<String>,
}

/// Carries completion or blocking evidence for one whole scheduled task.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct PlanTaskReport {
    pub execution_id: String,
    pub task_id: String,
    pub plan_version: u64,
    pub task_path: String,
    pub state: PlanTaskOutcome,
    #[serde(default)]
    pub completed_subtask_paths: Vec<String>,
    #[serde(default)]
    pub completed_entity_paths: Vec<String>,
    #[serde(default)]
    pub test_results: Vec<PlanTestResult>,
    #[serde(default)]
    pub changed_paths: Vec<String>,
    pub summary: Option<String>,
    pub blocking_reason: Option<String>,
}

/// Owns ordered task selection without promoting subtasks into goals.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub struct PlanScheduler {
    pub plan_id: String,
    pub plan_version: u64,
    pub task: Vec<PlanTaskExecution>,
}

impl PlanScheduler {
    /// Build pending execution state in canonical task order.
    pub fn activate(document: &PlanDocument) -> Self {
        Self {
            plan_id: document.plan_id.clone(),
            plan_version: document.version,
            task: document
                .task_entries()
                .map(|entry| PlanTaskExecution {
                    task_id: entry.task().id.clone(),
                    stage_id: entry.stage().id.clone(),
                    plan_version: document.version,
                    definition: entry.task().clone(),
                    entity_changes: document
                        .entity_changes
                        .iter()
                        .filter(|entity| {
                            entry
                                .task()
                                .files
                                .iter()
                                .flat_map(|file| &file.subtasks)
                                .flat_map(PlanSubtask::owned_entities)
                                .any(|name| name == &entity.name)
                        })
                        .cloned()
                        .collect(),
                    task_path: entry.path().to_owned(),
                    state: PlanTaskState::Pending,
                    started_at_ms: None,
                    completed_at_ms: None,
                    completed_subtask_paths: Vec::new(),
                    completed_entity_paths: Vec::new(),
                    test_results: Vec::new(),
                    changed_paths: Vec::new(),
                    summary: None,
                    blocking_reason: None,
                })
                .collect(),
        }
    }

    /// Select the next incomplete task and activate its complete subtree.
    pub fn next_task<'a>(
        &mut self,
        document: &'a PlanDocument,
        now_ms: i64,
    ) -> Option<&'a PlanTask> {
        if self
            .task
            .iter()
            .any(|task| matches!(task.state, PlanTaskState::Active | PlanTaskState::Blocked))
        {
            return None;
        }
        let (task_index, execution) = self
            .task
            .iter_mut()
            .enumerate()
            .find(|(_, task)| task.state == PlanTaskState::Pending)?;
        execution.state = PlanTaskState::Active;
        execution.started_at_ms = Some(now_ms);
        document.tasks().nth(task_index)
    }

    /// Adopt validated remaining work without reassigning persisted completion.
    pub fn reconcile(&mut self, document: &PlanDocument) -> crate::error::Result<()> {
        document.validate_for_submission()?;
        crate::error::ensure!(
            self.plan_id == document.plan_id,
            "cannot reconcile a different plan"
        );
        let mut updated = Self::activate(document);
        for stage in &document.stages {
            let previous = self
                .task
                .iter()
                .filter(|task| task.stage_id == stage.id)
                .collect::<Vec<_>>();
            if !previous.is_empty()
                && previous
                    .iter()
                    .all(|task| task.state == PlanTaskState::Complete)
            {
                crate::error::ensure!(
                    stage.tasks.len() == previous.len(),
                    "cannot add work to a completed stage"
                );
            }
        }
        for (ordinal, prior) in self.task.iter().enumerate() {
            let next = updated
                .task
                .iter_mut()
                .find(|task| task.task_id == prior.task_id);
            if prior.state == PlanTaskState::Complete {
                let next = next.ok_or_else(|| {
                    crate::error::rejected!("cannot remove completed task {}", prior.task_id)
                })?;
                crate::error::ensure!(
                    next.definition == prior.definition
                        && next.entity_changes == prior.entity_changes
                        && next.task_path == prior.task_path
                        && next.stage_id == prior.stage_id,
                    "cannot redefine or move completed task {}",
                    prior.task_id
                );
                crate::error::ensure!(
                    document
                        .tasks()
                        .nth(ordinal)
                        .is_some_and(|task| task.id == prior.task_id),
                    "cannot insert unfinished work before completed tasks"
                );
                *next = prior.clone();
            } else if let Some(next) = next {
                let path = next.task_path.clone();
                if matches!(prior.state, PlanTaskState::Active | PlanTaskState::Blocked) {
                    crate::error::ensure!(path == prior.task_path, "cannot move the active task");
                }
                if next.definition == prior.definition
                    && next.entity_changes == prior.entity_changes
                    && path == prior.task_path
                {
                    *next = prior.clone();
                    next.plan_version = document.version;
                } else if matches!(prior.state, PlanTaskState::Active | PlanTaskState::Blocked) {
                    next.state = prior.state;
                    next.started_at_ms = prior.started_at_ms;
                }
            } else {
                crate::error::ensure!(
                    prior.state == PlanTaskState::Pending,
                    "cannot remove the active task"
                );
            }
        }
        *self = updated;
        Ok(())
    }

    /// Reactivate the blocked task while retaining its accumulated execution evidence.
    pub fn resume_blocked_task(&mut self) {
        if self
            .task
            .iter()
            .any(|task| task.state == PlanTaskState::Active)
        {
            return;
        }
        let Some(task) = self
            .task
            .iter_mut()
            .find(|task| task.state == PlanTaskState::Blocked)
        else {
            return;
        };
        task.state = PlanTaskState::Active;
        task.completed_at_ms = None;
        task.blocking_reason = None;
    }

    /// Return whether every required task completed successfully.
    pub fn is_complete(&self) -> bool {
        !self.task.is_empty()
            && self
                .task
                .iter()
                .all(|task| task.state == PlanTaskState::Complete)
    }

    /// Apply evidence to the active task and activate the next complete task subtree.
    pub fn apply_report<'a>(
        &mut self,
        document: &'a PlanDocument,
        report: PlanTaskReport,
        now_ms: i64,
    ) -> crate::error::Result<Option<&'a PlanTask>> {
        crate::error::ensure!(
            self.plan_id == document.plan_id && self.plan_version == document.version,
            "scheduler does not target this plan revision"
        );
        crate::error::ensure!(
            report.plan_version == document.version,
            "task report plan version is stale"
        );
        let task_index = self
            .task
            .iter()
            .position(|task| task.task_id == report.task_id)
            .ok_or_else(|| crate::error::rejected!("canonical task id is invalid"))?;
        let planned_task = document
            .task_entries()
            .find(|entry| entry.path() == report.task_path)
            .ok_or_else(|| crate::error::rejected!("canonical task not found"))?;
        crate::error::ensure!(
            planned_task.task().id == report.task_id,
            "task id and path disagree"
        );
        validate_task_evidence(document, &planned_task, &report)?;
        let task = self
            .task
            .get_mut(task_index)
            .ok_or_else(|| crate::error::rejected!("scheduled task not found"))?;
        crate::error::ensure!(
            task.task_path == report.task_path,
            "task report path does not identify the scheduled task"
        );
        crate::error::ensure!(task.state == PlanTaskState::Active, "task is not active");
        task.state = report.state.into();
        task.completed_at_ms = Some(now_ms);
        task.completed_subtask_paths = report.completed_subtask_paths;
        task.completed_entity_paths = report.completed_entity_paths;
        task.test_results = report.test_results;
        task.changed_paths = report.changed_paths;
        task.summary = report.summary;
        task.blocking_reason = report.blocking_reason;
        if task.state == PlanTaskState::Blocked {
            return Ok(None);
        }
        Ok(self.next_task(document, now_ms))
    }
}

fn validate_task_evidence(
    document: &PlanDocument,
    entry: &super::document::PlanTaskEntry<'_>,
    report: &PlanTaskReport,
) -> crate::error::Result<()> {
    let task = entry.task();
    let planned_subtask_path = task
        .files
        .iter()
        .enumerate()
        .flat_map(|(file_index, file)| {
            file.subtasks
                .iter()
                .enumerate()
                .map(move |(subtask_index, _)| {
                    format!(
                        "{}/files/{file_index}/subtasks/{subtask_index}",
                        entry.path()
                    )
                })
        })
        .collect::<HashSet<_>>();
    let entity_index_by_name = document
        .entity_changes
        .iter()
        .enumerate()
        .map(|(entity_index, entity)| (entity.name.as_str(), entity_index))
        .collect::<std::collections::HashMap<_, _>>();
    let planned_entity_path = task
        .files
        .iter()
        .flat_map(|file| &file.subtasks)
        .flat_map(PlanSubtask::owned_entities)
        .filter_map(|entity_name| entity_index_by_name.get(entity_name.as_str()).copied())
        .map(entity_pointer)
        .collect::<HashSet<_>>();
    let planned_path = task
        .files
        .iter()
        .flat_map(|file| {
            file.change
                .source_path()
                .into_iter()
                .chain(std::iter::once(file.change.path()))
        })
        .collect::<HashSet<_>>();
    let planned_test_subtask_path = task
        .files
        .iter()
        .enumerate()
        .flat_map(|(file_index, file)| {
            file.subtasks
                .iter()
                .enumerate()
                .filter(|(_, subtask)| subtask.test().is_some())
                .map(move |(subtask_index, _)| {
                    format!(
                        "{}/files/{file_index}/subtasks/{subtask_index}",
                        entry.path()
                    )
                })
        })
        .collect::<HashSet<_>>();

    crate::error::ensure!(
        report
            .completed_subtask_paths
            .iter()
            .all(|path| planned_subtask_path.contains(path)),
        "task report contains an unknown subtask"
    );
    crate::error::ensure!(
        report
            .completed_entity_paths
            .iter()
            .all(|path| planned_entity_path.contains(path)),
        "task report contains an unknown entity"
    );
    crate::error::ensure!(
        report
            .changed_paths
            .iter()
            .all(|path| planned_path.contains(path.as_str())),
        "task report contains a path outside the active task"
    );
    crate::error::ensure!(
        report.test_results.iter().all(|result| {
            result
                .test_subtask_path
                .as_deref()
                .is_none_or(|path| planned_test_subtask_path.contains(path))
        }),
        "task report contains a test outside the active task"
    );
    if report.state == PlanTaskOutcome::Complete {
        let completed_subtask_path = report
            .completed_subtask_paths
            .iter()
            .map(String::as_str)
            .collect::<HashSet<_>>();
        let completed_entity_path = report
            .completed_entity_paths
            .iter()
            .map(String::as_str)
            .collect::<HashSet<_>>();
        crate::error::ensure!(
            planned_subtask_path
                .iter()
                .map(String::as_str)
                .collect::<HashSet<_>>()
                == completed_subtask_path,
            "complete task report must account for every subtask"
        );
        crate::error::ensure!(
            planned_entity_path
                .iter()
                .map(String::as_str)
                .collect::<HashSet<_>>()
                == completed_entity_path,
            "complete task report must account for every entity"
        );
    }
    Ok(())
}

fn entity_pointer(entity_index: usize) -> String {
    format!("/entity_changes/{entity_index}")
}
