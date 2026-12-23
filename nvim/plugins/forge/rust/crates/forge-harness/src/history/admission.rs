//! Committed admission state shared by every storage handle in one host.
//!
//! Bind once while opening a session. Admission reads this projection without SQLite I/O.
//! Writers publish after committing and before returning. Publication failure invalidates the
//! projection, so input never proceeds using a silently stale task or question state.
//! The same commit boundary owns active task, plan status, execution status, and configuration
//! state. Rendering and dispatch read these values without reopening storage. Historical content
//! remains in SQLite and is loaded only by explicit history queries.

use std::{
    collections::HashMap,
    error::Error,
    fmt,
    path::{Path, PathBuf},
    sync::{Arc, Mutex, OnceLock, Weak},
};

use crate::error::Result;

use serde::Deserialize;

use super::SqliteStore;
use crate::session::ExchangeState;

#[derive(Clone, Debug, Deserialize, PartialEq, Eq)]
pub(crate) struct AdmissionSession {
    pub id: String,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Eq)]
pub(crate) struct AdmissionTask {
    pub id: String,
    pub status: crate::session::tasks::TaskStatus,
}

#[derive(Clone, Debug, Deserialize, PartialEq, Eq)]
pub(crate) struct AdmissionSnapshot {
    pub session: AdmissionSession,
    pub task_revision: Option<crate::session::tasks::TaskRevision>,
    pub task: Option<AdmissionTask>,
    pub has_elicitation: bool,
}

struct PublishedAdmission {
    snapshot: std::result::Result<Arc<AdmissionSnapshot>, Arc<crate::HarnessError>>,
    exchange: HashMap<String, bool>,
    runtime: Arc<RuntimeSnapshot>,
    task_generation: u64,
    plan_artifact_changes: HashMap<String, Option<crate::session::planning::ArtifactSummary>>,
    task_notices: ResidentTaskNotices,
    retired_task_notices: std::collections::BTreeSet<i64>,
    completed_task_source: Option<crate::session::tasks::TaskTurnId>,
}

#[derive(Debug)]
struct SharedAdmissionFailure(Arc<crate::HarnessError>);

impl fmt::Display for SharedAdmissionFailure {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str("published session admission snapshot is unavailable")
    }
}

impl Error for SharedAdmissionFailure {
    fn source(&self) -> Option<&(dyn Error + 'static)> {
        Some(self.0.as_ref())
    }
}

fn snapshot_failure(error: Arc<crate::HarnessError>) -> crate::HarnessError {
    crate::HarnessError::Context {
        message: "session admission unavailable".into(),
        source: Box::new(crate::HarnessError::StorageError(Box::new(
            forge_history::StorageError::Owner(Box::new(SharedAdmissionFailure(error))),
        ))),
    }
}

#[derive(Default)]
struct ResidentTaskNotices {
    exchange: HashMap<String, HashMap<String, forge_exchange::timeline::SessionEventRecord>>,
    standalone: HashMap<String, forge_exchange::timeline::SessionEventRecord>,
    terminal_owner: HashMap<String, String>,
}

impl ResidentTaskNotices {
    fn insert(&mut self, event: forge_exchange::timeline::SessionEventRecord) {
        if let Some(exchange) = event.owner.exchange_id() {
            if event
                .id
                .strip_prefix(&event.session_id)
                .is_some_and(|suffix| suffix.starts_with(":terminal:"))
            {
                self.terminal_owner
                    .insert(event.id.clone(), exchange.to_owned());
            }
            self.exchange
                .entry(exchange.to_owned())
                .or_default()
                .insert(event.id.clone(), event);
        } else if matches!(
            &event.detail, forge_exchange::timeline::SessionEventKind::TaskFinished { outcome }
                if matches!(outcome.state, crate::session::tasks::TaskOutcomeState::Cancelled),
        ) {
            self.standalone.insert(event.id.clone(), event);
        }
    }

    fn close_exchange(&mut self, exchange: &str) {
        if let Some(notices) = self.exchange.remove(exchange) {
            for id in notices.keys() {
                self.terminal_owner.remove(id);
            }
        }
    }
}

#[derive(Clone, Debug, Default)]
/// Active lifecycle values published atomically with admission, excluding historical output.
pub(crate) struct RuntimeSnapshot {
    pub active_task: Option<crate::session::tasks::Task>,
    pub plan: Option<crate::session::state_machine::PlanStatus>,
    pub active_plan: Option<Arc<crate::session::planning::PlanRecord>>,
    pub(crate) plan_lifecycle: ResidentPlanLifecycle,
    pub(super) task_payload: Option<Arc<str>>,
}

/// Retain the current planning inputs that originate in committed notices.
#[derive(Clone, Debug, Default)]
pub(crate) struct ResidentPlanLifecycle {
    pub(crate) revision_request: Option<Arc<crate::session::planning::PlanLifecycleRecord>>,
    pub(crate) question_withdrawal: Option<Arc<crate::session::planning::PlanLifecycleRecord>>,
}

impl ResidentPlanLifecycle {
    fn retain(&mut self, plan: &crate::session::planning::PlanRecord) {
        let owns = |record: &Arc<crate::session::planning::PlanLifecycleRecord>| {
            record.plan_id == plan.id && record.model_revision == plan.model_revision
        };
        self.revision_request = self
            .revision_request
            .take()
            .filter(|record| owns(record) && record.user_revision == plan.user_revision);
        self.question_withdrawal = self.question_withdrawal.take().filter(owns);
    }

    /// Apply one committed input fact to the current model revision.
    fn commit(
        &mut self,
        plan: &crate::session::planning::PlanRecord,
        record: &crate::session::planning::PlanLifecycleRecord,
    ) {
        use crate::session::planning::PlanLifecycleKind;
        if record.plan_id != plan.id || record.model_revision != plan.model_revision {
            return;
        }
        match record.kind {
            PlanLifecycleKind::ChangesRequested if record.user_revision == plan.user_revision => {
                self.revision_request = Some(Arc::new(record.clone()));
            }
            PlanLifecycleKind::QuestionWithdrawn => {
                self.question_withdrawal = Some(Arc::new(record.clone()));
            }
            PlanLifecycleKind::ChangesRequested
            | PlanLifecycleKind::QuestionAsked
            | PlanLifecycleKind::QuestionAnswered
            | PlanLifecycleKind::Created
            | PlanLifecycleKind::RevisionCreated
            | PlanLifecycleKind::Accepted
            | PlanLifecycleKind::Cancelled
            | PlanLifecycleKind::RevisionStopped => {}
        }
    }
}

/// Read capability for a committed session projection. It cannot mutate session state.
pub(crate) struct SessionAdmission {
    task_mutation: Mutex<()>,
    configuration_lane: Arc<tokio::sync::Mutex<()>>,
    configuration_uncertain: std::sync::atomic::AtomicBool,
    state: Mutex<PublishedAdmission>,
    pub changed: Arc<tokio::sync::Notify>,
}

/// Publish the active plan and all plan facts changed by the same task commit.
pub(super) struct TaskPlanPublication<'a> {
    pub(super) active: Option<Arc<crate::session::planning::PlanRecord>>,
    pub(super) committed: &'a [crate::session::planning::PlanRecord],
    pub(super) lifecycle: &'a [crate::session::planning::PlanLifecycleRecord],
}

impl SessionAdmission {
    /// Replace live workflow state after its guarded history transaction commits.
    pub(super) fn publish_task(
        &self,
        active_task: Option<crate::session::tasks::Task>,
        plans: TaskPlanPublication<'_>,
        task_payload: Option<String>,
        notices: &[forge_exchange::timeline::SessionEventRecord],
        terminal: Option<super::terminal::TerminalNoticeChange>,
    ) -> Result<()> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("admission state lock poisoned"))?;
        let current = state
            .snapshot
            .as_ref()
            .map_err(|error| snapshot_failure(Arc::clone(error)))?;
        let mut snapshot = current.as_ref().clone();
        if state.runtime.active_task.as_ref().map(|task| &task.id)
            != active_task.as_ref().map(|task| &task.id)
        {
            let Some(generation) = state.task_generation.checked_add(1) else {
                let failure = Arc::new(crate::HarnessError::Rejected(
                    "task callback generation exhausted".into(),
                ));
                state.snapshot = Err(failure.clone());
                self.changed.notify_one();
                return Err(snapshot_failure(failure));
            };
            state.task_generation = generation;
        }
        snapshot.task_revision = active_task.as_ref().map(|task| task.revision.clone());
        snapshot.task = active_task.as_ref().map(|task| AdmissionTask {
            id: task.revision.as_str().into(),
            status: task.status(),
        });
        snapshot.has_elicitation = plan_waits_for_input(active_task.as_ref())
            || state.exchange.values().any(|waiting| *waiting);
        let plan_lifecycle =
            plans
                .active
                .as_deref()
                .map_or_else(ResidentPlanLifecycle::default, |plan| {
                    let mut facts = state.runtime.plan_lifecycle.clone();
                    facts.retain(plan);
                    for record in plans.lifecycle {
                        facts.commit(plan, record);
                    }
                    facts
                });
        state.runtime = Arc::new(RuntimeSnapshot {
            active_task,
            plan: plans.active.as_deref().map(Into::into),
            active_plan: plans.active,
            plan_lifecycle,
            task_payload: task_payload.map(Arc::from),
        });
        for plan in plans.committed {
            let visible = !plan.working_path.is_empty()
                && !matches!(
                    plan.state,
                    crate::session::planning::PlanState::Cancelled
                        | crate::session::planning::PlanState::Rejected
                );
            state
                .plan_artifact_changes
                .insert(plan.id.clone(), visible.then(|| plan.into()));
        }
        if state
            .runtime
            .active_task
            .as_ref()
            .and_then(|task| task.turn.as_ref())
            .map(|turn| &turn.id)
            != state.completed_task_source.as_ref()
        {
            state.completed_task_source = None;
        }
        for event in notices {
            state.insert_task_notice(event.clone());
        }
        if let Some(terminal) = terminal {
            state.apply_terminal_disposition(&snapshot.session.id, &terminal.id, terminal.detail);
        }
        state.snapshot = Ok(Arc::new(snapshot));
        self.changed.notify_one();
        Ok(())
    }

    /// Apply committed task plan changes to the artifact summaries loaded by this owner.
    pub(crate) fn project_plan_artifacts(
        &self,
        artifacts: &mut Vec<crate::session::planning::ArtifactSummary>,
    ) -> Result<()> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("admission state lock poisoned"))?;
        let changes = &state.plan_artifact_changes;
        if !changes.is_empty() {
            artifacts.retain(|artifact| !changes.contains_key(&artifact.id));
            artifacts.extend(changes.values().filter_map(|artifact| artifact.clone()));
            artifacts.sort_by(|left, right| {
                (left.created_at_ms, &left.id).cmp(&(right.created_at_ms, &right.id))
            });
        }
        Ok(())
    }

    /// Publish a lifecycle fact that committed independently of a task mutation.
    pub(super) fn publish_plan_lifecycle(
        &self,
        record: &crate::session::planning::PlanLifecycleRecord,
    ) -> Result<()> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("admission state lock poisoned"))?;
        let runtime = Arc::make_mut(&mut state.runtime);
        if let Some(plan) = runtime.active_plan.as_deref() {
            runtime.plan_lifecycle.commit(plan, record);
        }
        Ok(())
    }

    /// Check whether the owning exchange has committed the selected turn's close.
    pub(crate) fn task_source_complete(
        &self,
        turn: &crate::session::tasks::TaskTurnId,
    ) -> Result<bool> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("admission state lock poisoned"))?;
        Ok(state.completed_task_source.as_ref() == Some(turn))
    }

    /// Read task notice changes acknowledged by this owner and addressed to visible exchanges.
    pub(crate) fn task_notices(
        &self,
        exchange_ids: &std::collections::HashSet<&str>,
    ) -> Result<Vec<forge_exchange::timeline::SessionEventRecord>> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("admission state lock poisoned"))?;
        let mut notices = exchange_ids
            .iter()
            .filter_map(|id| state.task_notices.exchange.get(*id))
            .flat_map(|rows| rows.values())
            .chain(state.task_notices.standalone.values())
            .cloned()
            .collect::<Vec<_>>();
        notices.sort_by(|a, b| (a.created_at_ms, &a.id).cmp(&(b.created_at_ms, &b.id)));
        Ok(notices)
    }

    /// Project acknowledged notices onto one resident exchange being rendered.
    pub(crate) fn project_task_notices(
        &self,
        exchange: &mut crate::session::Exchange,
    ) -> Result<()> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("admission state lock poisoned"))?;
        let Some(records) = state.task_notices.exchange.get(&exchange.id) else {
            return Ok(());
        };
        let events = records
            .values()
            .cloned()
            .map(|event| {
                Arc::new(crate::session::updates::TimelineEvent::Session {
                    event: Box::new(event),
                })
            })
            .collect::<Vec<_>>();
        drop(state);
        crate::session::updates::ownership::insert_session_events(exchange, events)
    }

    /// Release task notices after the closed exchange reaches the owner presentation.
    pub(crate) fn acknowledge_task_notice_projection(&self, exchange_id: &str) -> Result<()> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("admission state lock poisoned"))?;
        state.task_notices.close_exchange(exchange_id);
        Ok(())
    }

    /// Publish standalone notice retirements acknowledged by the history writer.
    pub(crate) fn retire_task_notices(&self, retired: Vec<(i64, String)>) -> Result<()> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("admission state lock poisoned"))?;
        for (row, item) in retired {
            state.task_notices.standalone.remove(&item);
            state.retired_task_notices.insert(row);
        }
        Ok(())
    }

    /// Get saved display addresses to retire without reopening the history reader.
    pub(crate) fn retired_task_notices(&self) -> Result<Vec<String>> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("admission state lock poisoned"))?;
        Ok(state
            .retired_task_notices
            .iter()
            .map(|id| format!("notice:{id}"))
            .collect())
    }

    /// Remove waiting gates cleared by a committed task transition.
    pub(super) fn retire_task_question_gates(
        &self,
        retired: &std::collections::BTreeSet<String>,
    ) -> Result<()> {
        if retired.is_empty() {
            return Ok(());
        }
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("admission state lock poisoned"))?;
        for id in retired {
            if let Some(waiting) = state.exchange.get_mut(id) {
                *waiting = false;
            }
        }
        Ok(())
    }

    /// Share one configuration write lane among all controllers of this session.
    pub(crate) fn configuration_lane(&self) -> Arc<tokio::sync::Mutex<()>> {
        self.configuration_lane.clone()
    }

    /// Block configuration writes until the old provider generation is explicitly replaced.
    pub(crate) fn mark_configuration_uncertain(&self) {
        self.configuration_uncertain
            .store(true, std::sync::atomic::Ordering::Release);
        self.changed.notify_one();
    }

    pub(crate) fn ensure_configuration_certain(&self) -> Result<()> {
        if self
            .configuration_uncertain
            .load(std::sync::atomic::Ordering::Acquire)
        {
            return Err(crate::session::provider::ProviderError::MutationUnconfirmed.into());
        }
        Ok(())
    }

    pub(crate) fn configuration_is_uncertain(&self) -> bool {
        self.configuration_uncertain
            .load(std::sync::atomic::Ordering::Acquire)
    }

    /// Call only after provider reset and owner generation replacement have completed.
    pub(crate) fn reset_configuration_generation(&self) -> Result<()> {
        self.configuration_uncertain
            .store(false, std::sync::atomic::Ordering::Release);
        self.changed.notify_one();
        Ok(())
    }

    /// Serialize task authority changes with their dependent filesystem commits.
    ///
    /// Acquire this gate before SQLite write admission and retain it through publication.
    /// The closure must be synchronous and must not enter another task mutation.
    pub(crate) fn with_task_mutation<Output>(
        &self,
        commit: impl FnOnce() -> Result<Output>,
    ) -> Result<Output> {
        // Lock order is task mutation, SQLite transaction, then published admission state.
        let _guard = self
            .task_mutation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("task mutation gate poisoned"))?;
        commit()
    }

    pub(crate) fn runtime(&self) -> Result<Arc<RuntimeSnapshot>> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("admission state lock poisoned"))?;
        state
            .snapshot
            .as_ref()
            .map_err(|error| snapshot_failure(Arc::clone(error)))?;
        Ok(state.runtime.clone())
    }

    /// Capture task identity and its monotonic replacement generation under the mutation gate.
    pub(crate) fn callback_snapshot(&self) -> Result<(u64, Option<crate::session::tasks::Task>)> {
        self.with_task_mutation(|| {
            let state = self
                .state
                .lock()
                .map_err(|_| crate::HarnessError::Poisoned("admission state lock poisoned"))?;
            state
                .snapshot
                .as_ref()
                .map_err(|error| snapshot_failure(Arc::clone(error)))?;
            Ok((state.task_generation, state.runtime.active_task.clone()))
        })
    }

    /// Validate captured authority and run only a short synchronous mutation.
    pub(crate) fn with_callback_authority<T>(
        &self,
        generation: u64,
        permit: Option<&crate::session::tasks::TaskPermit>,
        commit: impl FnOnce() -> Result<T>,
    ) -> Result<T> {
        self.with_task_mutation(|| {
            {
                let state = self
                    .state
                    .lock()
                    .map_err(|_| crate::HarnessError::Poisoned("admission state lock poisoned"))?;
                state
                    .snapshot
                    .as_ref()
                    .map_err(|error| snapshot_failure(Arc::clone(error)))?;
                if state.task_generation != generation {
                    return Err(crate::session::tasks::StaleTask.into());
                }
                match permit {
                    Some(permit) => permit.validate(state.runtime.active_task.as_ref())?,
                    None if state.runtime.active_task.is_some() => {
                        return Err(crate::session::tasks::StaleTask.into());
                    }
                    None => {}
                }
            }
            commit()
        })
    }
    pub(crate) fn snapshot(&self) -> Result<Arc<AdmissionSnapshot>> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("admission state lock poisoned"))?;
        state
            .snapshot
            .as_ref()
            .cloned()
            .map_err(|error| snapshot_failure(Arc::clone(error)))
    }

    pub(crate) fn owns_exchange(&self, id: &str) -> Result<bool> {
        Ok(self
            .state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("admission state lock poisoned"))?
            .exchange
            .contains_key(id))
    }

    /// Check whether any queued or active exchange remains after excluding the supplied ID.
    pub(crate) fn has_open_exchange(&self, excluded: Option<&str>) -> Result<bool> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("admission state lock poisoned"))?;
        Ok(state
            .exchange
            .keys()
            .any(|owned| excluded != Some(owned.as_str())))
    }

    pub(super) fn open_exchange_ids(&self) -> Result<Vec<String>> {
        Ok(self
            .state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("admission state lock poisoned"))?
            .exchange
            .keys()
            .cloned()
            .collect())
    }
}

impl PublishedAdmission {
    fn insert_task_notice(&mut self, event: forge_exchange::timeline::SessionEventRecord) {
        if event
            .owner
            .exchange_id()
            .is_none_or(|id| self.exchange.contains_key(id))
        {
            self.task_notices.insert(event);
        }
    }

    fn apply_terminal_disposition(
        &mut self,
        session_id: &str,
        id: &str,
        detail: Option<forge_exchange::timeline::SessionEventKind>,
    ) {
        let item = format!("{session_id}:terminal:{id}");
        let Some(owner) = self.task_notices.terminal_owner.get(&item) else {
            return;
        };
        let Some(notices) = self.task_notices.exchange.get_mut(owner) else {
            return;
        };
        if let Some(detail) = detail {
            if let Some(event) = notices.get_mut(&item) {
                event.detail = detail;
            }
        } else {
            notices.remove(&item);
            self.task_notices.terminal_owner.remove(&item);
        }
    }
}

fn plan_waits_for_input(task: Option<&crate::session::tasks::Task>) -> bool {
    task.is_some_and(|task| matches!(&task.workflow, crate::session::tasks::WorkflowSnapshot::Plan { plan }
        if !plan.paused && (plan.artifact.elicitation.is_some()
            || plan.artifact.review_questions().is_some_and(|questions| questions.has_pending_decisions()))
    ))
}

/// One registry per canonical database directory, shared across independent connections.
pub(super) struct AdmissionRegistry {
    session: Mutex<HashMap<String, Weak<SessionAdmission>>>,
}

pub(super) fn registry(root: &Path) -> Result<Arc<AdmissionRegistry>> {
    static REGISTRY: OnceLock<Mutex<HashMap<PathBuf, Weak<AdmissionRegistry>>>> = OnceLock::new();
    let root = std::fs::canonicalize(root)?;
    let mut registry = REGISTRY
        .get_or_init(Default::default)
        .lock()
        .map_err(|_| crate::HarnessError::Poisoned("admission registry lock poisoned"))?;
    registry.retain(|_, entry| entry.strong_count() > 0);
    if let Some(existing) = registry.get(&root).and_then(Weak::upgrade) {
        return Ok(existing);
    }
    let created = Arc::new(AdmissionRegistry {
        session: Mutex::new(HashMap::new()),
    });
    registry.insert(root, Arc::downgrade(&created));
    Ok(created)
}

impl AdmissionRegistry {
    fn bind(&self, store: Option<&SqliteStore>, session_id: &str) -> Result<Arc<SessionAdmission>> {
        let mut session = self
            .session
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("admission registry lock poisoned"))?;
        session.retain(|_, entry| entry.strong_count() > 0);
        if let Some(existing) = session.get(session_id).and_then(Weak::upgrade) {
            return Ok(existing);
        }
        let (snapshot, runtime, completed_task_source) = if let Some(store) = store {
            store.read_snapshot(|| {
                let mut runtime = store.read_runtime(session_id)?;
                if let Some(task) = &mut runtime.active_task {
                    super::task::pause_detached_task(task)?;
                }
                let snapshot = admission_snapshot(session_id, &runtime, false);
                let completed_task_source = match runtime
                    .active_task
                    .as_ref()
                    .and_then(|task| task.turn.as_ref())
                {
                    Some(turn)
                        if store.read_continuation_source_complete(session_id, &turn.id)? =>
                    {
                        Some(turn.id.clone())
                    }
                    _ => None,
                };
                Ok((snapshot, runtime, completed_task_source))
            })?
        } else {
            let runtime = RuntimeSnapshot::default();
            (
                admission_snapshot(session_id, &runtime, false),
                runtime,
                None,
            )
        };
        let created = Arc::new(SessionAdmission {
            task_mutation: Mutex::new(()),
            configuration_lane: Arc::new(tokio::sync::Mutex::new(())),
            configuration_uncertain: std::sync::atomic::AtomicBool::new(false),
            state: Mutex::new(PublishedAdmission {
                snapshot: Ok(Arc::new(snapshot)),
                exchange: HashMap::new(),
                runtime: Arc::new(runtime),
                task_generation: 0,
                plan_artifact_changes: HashMap::new(),
                task_notices: ResidentTaskNotices::default(),
                retired_task_notices: std::collections::BTreeSet::new(),
                completed_task_source,
            }),
            changed: Arc::new(tokio::sync::Notify::new()),
        });
        session.insert(session_id.to_owned(), Arc::downgrade(&created));
        Ok(created)
    }

    fn publish(
        &self,
        store: &SqliteStore,
        session_id: &str,
        membership: Option<(&str, Option<bool>)>,
        refresh_membership: bool,
    ) -> Result<()> {
        let Some(session) = self.resident(session_id)? else {
            return Ok(());
        };
        let mut current = session
            .state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("admission state lock poisoned"))?;
        if !refresh_membership
            && current.snapshot.is_ok()
            && membership.is_some_and(|(id, waiting)| current.exchange.get(id).copied() == waiting)
        {
            return Ok(());
        }
        let observed = store.read_snapshot(|| {
            let mut runtime = store.read_runtime(session_id)?;
            if runtime.task_payload == current.runtime.task_payload {
                runtime.active_task = current.runtime.active_task.clone();
            }
            let membership = match membership {
                Some((id, Some(false)))
                    if !forge_history::exchange::active(&store.connection, session_id, id)? =>
                {
                    Some((id, None))
                }
                _ => membership,
            };
            let retired = if refresh_membership {
                store.retired_admission_exchanges(session_id, &current.exchange)?
            } else {
                Vec::new()
            };
            Ok((runtime, retired, membership))
        });
        match observed {
            Ok((runtime, retired, membership)) => {
                let previous_id = current
                    .runtime
                    .active_task
                    .as_ref()
                    .map(|task| task.id.clone());
                let next_id = runtime.active_task.as_ref().map(|task| task.id.clone());
                if previous_id != next_id {
                    let Some(generation) = current.task_generation.checked_add(1) else {
                        let failure = Arc::new(crate::HarnessError::Rejected(
                            "task callback generation exhausted".into(),
                        ));
                        current.snapshot = Err(failure.clone());
                        session.changed.notify_one();
                        return Err(snapshot_failure(failure));
                    };
                    current.task_generation = generation;
                }
                for id in retired {
                    current.exchange.remove(&id);
                }
                if let Some((id, waiting)) = membership {
                    if let Some(waiting) = waiting {
                        current.exchange.insert(id.to_owned(), waiting);
                    } else {
                        current.exchange.remove(id);
                    }
                }
                let snapshot = admission_snapshot(
                    session_id,
                    &runtime,
                    current.exchange.values().any(|waiting| *waiting),
                );
                current.runtime = Arc::new(runtime);
                let changed = current
                    .snapshot
                    .as_ref()
                    .map_or(true, |previous| previous.as_ref() != &snapshot);
                if changed {
                    current.snapshot = Ok(Arc::new(snapshot));
                }
                if changed {
                    session.changed.notify_one();
                }
                Ok(())
            }
            Err(error) => {
                let failure = Arc::new(error.context("publish committed session admission state"));
                current.snapshot = Err(failure.clone());
                session.changed.notify_one();
                Err(snapshot_failure(failure))
            }
        }
    }

    fn resident(&self, session_id: &str) -> Result<Option<Arc<SessionAdmission>>> {
        Ok(self
            .session
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("admission registry lock poisoned"))?
            .get(session_id)
            .and_then(Weak::upgrade))
    }
}

impl SqliteStore {
    /// Publish a notice admitted by a committed workflow or terminal request.
    pub(super) fn publish_task_notice(
        &self,
        event: forge_exchange::timeline::SessionEventRecord,
    ) -> Result<()> {
        let admission = self.session_admission(&event.session_id)?;
        let mut state = admission
            .state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("admission state lock poisoned"))?;
        state.insert_task_notice(event);
        Ok(())
    }

    /// Publish a terminal request and its prepared notice after committing both.
    pub(super) fn publish_terminal_request(
        &self,
        session_id: &str,
        event: Option<forge_exchange::timeline::SessionEventRecord>,
    ) -> Result<()> {
        let admission = self.session_admission(session_id)?;
        let mut state = admission
            .state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("admission state lock poisoned"))?;
        if let Some(event) = event {
            state.insert_task_notice(event);
        }
        Ok(())
    }

    /// Publish the committed disposition of a previously admitted terminal request.
    pub(super) fn publish_terminal_disposition(
        &self,
        session_id: &str,
        id: &str,
        detail: Option<forge_exchange::timeline::SessionEventKind>,
    ) -> Result<()> {
        let admission = self.session_admission(session_id)?;
        let mut state = admission
            .state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("admission state lock poisoned"))?;
        state.apply_terminal_disposition(session_id, id, detail);
        Ok(())
    }

    /// Publish committed exchange membership using the resident owner state.
    pub(super) fn publish_resident_exchange_membership(
        &self,
        exchange: &crate::session::Exchange,
    ) -> Result<()> {
        let Some(admission) = self.resident_admission(&exchange.session_id)? else {
            return Ok(());
        };
        let mut state = admission
            .state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("admission state lock poisoned"))?;
        if exchange.is_finished()
            && let Some(turn) = state
                .runtime
                .active_task
                .as_ref()
                .and_then(|task| task.turn.as_ref())
            && turn.id.exchange_ordinal == exchange.ordinal
        {
            state.completed_task_source = (exchange.state() == ExchangeState::Complete
                && turn.id.turn_ordinal == exchange.turn.len())
            .then(|| turn.id.clone());
        }
        let waiting = (!exchange.is_finished()).then(|| exchange.awaiting_input());
        let previous = match waiting {
            Some(waiting) => state.exchange.insert(exchange.id.clone(), waiting),
            None => state.exchange.remove(&exchange.id),
        };
        if previous != waiting {
            let plan_wait = plan_waits_for_input(state.runtime.active_task.as_ref());
            let has_elicitation = plan_wait || state.exchange.values().any(|waiting| *waiting);
            if let Ok(snapshot) = &mut state.snapshot {
                Arc::make_mut(snapshot).has_elicitation = has_elicitation;
            }
            admission.changed.notify_one();
        }
        Ok(())
    }

    fn read_runtime(&self, session_id: &str) -> Result<RuntimeSnapshot> {
        let task_payload = Self::event_task_payload(&self.connection, session_id)?;
        let active_task: Option<crate::session::tasks::Task> = task_payload
            .as_deref()
            .map(crate::codec::from_str)
            .transpose()?;
        let active_plan = match active_task.as_ref().map(|task| &task.workflow) {
            Some(crate::session::tasks::WorkflowSnapshot::Plan { plan }) => {
                Some(plan.artifact.clone())
            }
            Some(crate::session::tasks::WorkflowSnapshot::Implement { execution }) => {
                self.load_plan(&execution.record.plan_id)?
            }
            _ => None,
        }
        .map(Arc::new);
        let plan = active_plan.as_deref().map(Into::into);
        let plan_lifecycle = active_plan
            .as_deref()
            .map(|plan| self.event_plan_input_lifecycle(plan))
            .transpose()?
            .unwrap_or_default();
        Ok(RuntimeSnapshot {
            active_task,
            plan,
            active_plan,
            plan_lifecycle,
            task_payload: task_payload.map(Arc::from),
        })
    }
    pub(crate) fn session_admission(&self, session_id: &str) -> Result<Arc<SessionAdmission>> {
        self.admission.bind(Some(self), session_id)
    }

    pub(crate) fn new_session_admission(&self, session_id: &str) -> Result<Arc<SessionAdmission>> {
        self.admission.bind(None, session_id)
    }

    pub(in crate::history) fn resident_admission(
        &self,
        session_id: &str,
    ) -> Result<Option<Arc<SessionAdmission>>> {
        self.admission.resident(session_id)
    }

    /// Complete a relevant write by publishing its committed projection to the runtime owner.
    /// Call only after the transaction commits. The returned error leaves admission blocked.
    pub(super) fn publish_admission(&self, session_id: &str) -> Result<()> {
        self.admission.publish(self, session_id, None, false)
    }

    pub(super) fn publish_admission_exchange(
        &self,
        session_id: &str,
        id: &str,
        waiting: Option<bool>,
    ) -> Result<()> {
        self.admission
            .publish(self, session_id, Some((id, waiting)), false)
    }

    pub(super) fn refresh_admission_membership(&self, session_id: &str) -> Result<()> {
        self.admission.publish(self, session_id, None, true)
    }

    fn retired_admission_exchanges(
        &self,
        session_id: &str,
        exchange: &HashMap<String, bool>,
    ) -> Result<Vec<String>> {
        let mut retired = Vec::new();
        for id in exchange.keys() {
            if !forge_history::exchange::active(&self.connection, session_id, id)? {
                retired.push(id.clone());
            }
        }
        Ok(retired)
    }
}

fn admission_snapshot(
    session_id: &str,
    runtime: &RuntimeSnapshot,
    exchange_wait: bool,
) -> AdmissionSnapshot {
    let active = runtime.active_task.as_ref();
    AdmissionSnapshot {
        session: AdmissionSession {
            id: session_id.to_owned(),
        },
        task_revision: active.map(|task| task.revision.clone()),
        task: active.map(|task| AdmissionTask {
            id: task.revision.as_str().into(),
            status: task.status(),
        }),
        has_elicitation: plan_waits_for_input(active) || exchange_wait,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::error::Context;

    #[test]
    fn replacement_admission_excludes_abandoned_exchange_rows() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut exchange = crate::history::test::running_exchange("abandoned");
        let session = crate::history::test::session(&exchange.session_id, ".");
        {
            let mut owner = SqliteStore::open(root.path())?;
            owner.save_session(&session)?;
            owner.lock_session(&session.id, "owner")?;
            let admission = owner.session_admission(&session.id)?;
            owner.save_allocated_exchange_opening(&mut exchange, None, None)?;
            assert!(admission.owns_exchange(&exchange.id)?);
        }
        let mut replacement = SqliteStore::open(root.path())?;
        replacement.lock_session(&session.id, "replacement")?;
        let admission = replacement.session_admission(&session.id)?;
        assert!(!admission.has_open_exchange(None)?);
        assert!(
            replacement
                .exchange_id_in_state(&session.id, ExchangeState::Running)?
                .is_none()
        );
        assert_eq!(
            replacement
                .load_exchange(&exchange.id)?
                .context("abandoned exchange disappeared")?
                .state(),
            ExchangeState::Running,
        );
        let mut next = crate::history::test::running_exchange("current");
        replacement.save_allocated_exchange_opening(&mut next, None, None)?;
        replacement.refresh_admission_membership(&session.id)?;
        assert!(!admission.owns_exchange(&exchange.id)?);
        assert!(admission.owns_exchange(&next.id)?);
        Ok(())
    }

    #[test]
    fn cached_admission_failure_keeps_its_original_harness_error() {
        let source = Arc::new(crate::HarnessError::Json(
            serde_json::from_str::<u32>("\"invalid\"").unwrap_err(),
        ));
        let error = snapshot_failure(source.clone());

        assert!(
            error
                .chain()
                .filter_map(|cause| cause.downcast_ref::<crate::HarnessError>())
                .any(|cause| std::ptr::eq(cause, source.as_ref()))
        );
        assert!(crate::history::distinct_cause_message(&error).contains("invalid type"));
    }
}
