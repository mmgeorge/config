//! Committed session state shared by every storage handle in one host.
//!
//! Bind once while opening a session. Read session state without SQLite I/O.
//! Writers publish after committing and before returning. Publication failure invalidates the
//! cache, so input never proceeds using a silently stale task or question state.
//! The same commit boundary owns active task, plan status, execution status, and configuration
//! state. Rendering and dispatch read these values without reopening storage. Historical content
//! remains in SQLite and is loaded only by explicit history queries.

use std::{
    collections::{BTreeSet, HashMap},
    error::Error,
    fmt,
    path::{Path, PathBuf},
    sync::{Arc, Mutex, OnceLock, Weak},
};

use crate::error::Result;

use super::{HistoryStore, question_cache::QuestionCache};
use crate::session::{
    ExchangeState,
    planning::PlanRecord,
    tasks::{Task, WorkflowSnapshot},
};

struct CachedSession {
    has_elicitation: bool,
    publication_error: Option<Arc<crate::HarnessError>>,
    exchange: HashMap<String, bool>,
    runtime: Arc<RuntimeSnapshot>,
    task_generation: u64,
    plan_artifact_changes: HashMap<String, Option<crate::session::planning::ArtifactSummary>>,
    task_notices: TaskNotices,
    completed_task_source: Option<crate::session::tasks::TaskTurnId>,
}

#[derive(Debug)]
struct SessionCacheError(Arc<crate::HarnessError>);

impl fmt::Display for SessionCacheError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str("cached session state is unavailable")
    }
}

impl Error for SessionCacheError {
    fn source(&self) -> Option<&(dyn Error + 'static)> {
        Some(self.0.as_ref())
    }
}

fn snapshot_failure(error: Arc<crate::HarnessError>) -> crate::HarnessError {
    crate::HarnessError::External(Box::new(SessionCacheError(error)))
        .context("session cache unavailable")
}

/// Task notices keyed by item identity within one exchange.
pub(crate) type TaskNoticeGroup = HashMap<String, forge_exchange::timeline::SessionEventRecord>;

/// Capture the selected notices and retirements from one committed session state.
pub(crate) struct TaskNoticeSnapshot {
    /// Exchange notices grouped by their original owner.
    pub(crate) by_exchange: HashMap<String, TaskNoticeGroup>,
    /// Cancelled tasks with no owning exchange.
    pub(crate) standalone: Vec<forge_exchange::timeline::SessionEventRecord>,
    /// Committed retirements shared by all readers of this session.
    pub(crate) retired: Arc<BTreeSet<i64>>,
}

#[derive(Default)]
struct TaskNotices {
    exchange: HashMap<String, TaskNoticeGroup>,
    standalone: HashMap<String, forge_exchange::timeline::SessionEventRecord>,
    terminal_exchange: HashMap<String, String>,
    retired: Arc<BTreeSet<i64>>,
}

impl TaskNotices {
    fn insert(&mut self, event: forge_exchange::timeline::SessionEventRecord) {
        if let Some(exchange) = event.placement.exchange_id() {
            if event
                .id
                .strip_prefix(&event.session_id)
                .is_some_and(|suffix| suffix.starts_with(":terminal:"))
            {
                self.terminal_exchange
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
                self.terminal_exchange.remove(id);
            }
        }
    }
}

/// Task, plan and configuration values read together without loading historical output.
#[derive(Clone, Debug, Default)]
pub(crate) struct RuntimeSnapshot {
    pub active_task: Option<crate::session::tasks::Task>,
    execution_plan: Option<Arc<PlanRecord>>,
    pub(crate) plan_lifecycle: PlanNotices,
    pub(super) task_payload: Option<Arc<str>>,
}

impl RuntimeSnapshot {
    /// Borrow the draft carried by the task or the plan retained for execution.
    pub(crate) fn active_plan(&self) -> Option<&PlanRecord> {
        plan_for_task(self.active_task.as_ref(), self.execution_plan.as_deref())
    }

    /// Reuse the accepted plan when execution keeps using the same artifact.
    pub(super) fn retain_execution_plan(&self, id: &str) -> Option<Arc<PlanRecord>> {
        if let Some(plan) = self.execution_plan.as_ref().filter(|plan| plan.id == id) {
            return Some(Arc::clone(plan));
        }
        self.active_plan()
            .filter(|plan| plan.id == id)
            .map(|plan| Arc::new(plan.clone()))
    }
}

/// Retain the current planning inputs that originate in committed notices.
#[derive(Clone, Debug, Default)]
pub(crate) struct PlanNotices {
    pub(crate) revision_request: Option<Arc<crate::session::planning::PlanLifecycleRecord>>,
    pub(crate) question_withdrawal: Option<Arc<crate::session::planning::PlanLifecycleRecord>>,
}

impl PlanNotices {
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
    fn record(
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

/// Share the latest committed task, question and exchange state across storage handles.
pub(crate) struct SessionCache {
    session_id: String,
    task_mutation: Mutex<()>,
    configuration_lane: Arc<tokio::sync::Mutex<()>>,
    configuration_uncertain: std::sync::atomic::AtomicBool,
    state: Mutex<CachedSession>,
    pub changed: Arc<tokio::sync::Notify>,
}

/// Publish the active plan and all plan facts changed by the same task commit.
pub(super) struct TaskPlanPublication<'a> {
    pub(super) execution_plan: Option<Arc<PlanRecord>>,
    pub(super) committed: &'a [crate::session::planning::PlanRecord],
    pub(super) lifecycle: &'a [crate::session::planning::PlanLifecycleRecord],
}

impl SessionCache {
    /// Replace live workflow state after its guarded history transaction commits.
    pub(super) fn publish_task(
        &self,
        active_task: Option<crate::session::tasks::Task>,
        plans: TaskPlanPublication<'_>,
        task_payload: Option<String>,
        notices: &[forge_exchange::timeline::SessionEventRecord],
        terminal: Option<super::terminal::TerminalNoticeChange>,
    ) -> Result<()> {
        let mut state = self.lock()?;
        state.ensure_available()?;
        self.advance_task_generation(&mut state, active_task.as_ref())?;
        let plan = plan_for_task(active_task.as_ref(), plans.execution_plan.as_deref());
        let plan_lifecycle = plan.map_or_else(PlanNotices::default, |plan| {
            let mut facts = state.runtime.plan_lifecycle.clone();
            facts.retain(plan);
            for record in plans.lifecycle {
                facts.record(plan, record);
            }
            facts
        });
        state.runtime = Arc::new(RuntimeSnapshot {
            active_task,
            execution_plan: plans.execution_plan,
            plan_lifecycle,
            task_payload: task_payload.map(Arc::from),
        });
        for plan in plans.committed {
            state
                .plan_artifact_changes
                .insert(plan.id.clone(), plan.artifact_summary());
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
            state.apply_terminal_disposition(&self.session_id, &terminal.id, terminal.detail);
        }
        state.refresh_elicitation();
        self.changed.notify_one();
        Ok(())
    }

    /// Apply committed task plan changes to the artifact summaries loaded by this owner.
    pub(crate) fn include_plan_artifacts(
        &self,
        artifacts: &mut Vec<crate::session::planning::ArtifactSummary>,
    ) -> Result<()> {
        let state = self.lock()?;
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
        let mut state = self.lock()?;
        let runtime = Arc::make_mut(&mut state.runtime);
        if let Some(plan) =
            plan_for_task(runtime.active_task.as_ref(), runtime.execution_plan.as_deref())
        {
            runtime.plan_lifecycle.record(plan, record);
        }
        Ok(())
    }

    /// Check whether the owning exchange has committed the selected turn's close.
    pub(crate) fn task_source_complete(
        &self,
        turn: &crate::session::tasks::TaskTurnId,
    ) -> Result<bool> {
        Ok(self.lock()?.completed_task_source.as_ref() == Some(turn))
    }

    /// Capture the notices for selected exchanges and any standalone task cancellations.
    pub(crate) fn task_notices<'a>(
        &self,
        exchange_ids: impl IntoIterator<Item = &'a str>,
    ) -> Result<TaskNoticeSnapshot> {
        let state = self.lock()?;
        let notices = &state.task_notices;
        let by_exchange = exchange_ids
            .into_iter()
            .filter_map(|id| notices.exchange.get(id).map(|group| (id.to_owned(), group.clone())))
            .collect();
        Ok(TaskNoticeSnapshot {
            by_exchange,
            standalone: notices.standalone.values().cloned().collect(),
            retired: Arc::clone(&notices.retired),
        })
    }

    /// Read the committed notices that belong to one live exchange.
    pub(crate) fn exchange_task_notices(
        &self,
        exchange_id: &str,
    ) -> Result<Vec<forge_exchange::timeline::SessionEventRecord>> {
        let state = self.lock()?;
        Ok(state.task_notices.exchange.get(exchange_id)
            .into_iter().flat_map(|group| group.values()).cloned().collect())
    }

    /// Release task notices after the timeline has published the closed exchange.
    pub(crate) fn release_task_notices(&self, exchange_id: &str) -> Result<()> {
        let mut state = self.lock()?;
        state.task_notices.close_exchange(exchange_id);
        Ok(())
    }

    /// Publish standalone notice retirements acknowledged by the history writer.
    pub(crate) fn retire_task_notices(&self, retired: Vec<(i64, String)>) -> Result<()> {
        let mut state = self.lock()?;
        for (row, item) in retired {
            state.task_notices.standalone.remove(&item);
            if !state.task_notices.retired.contains(&row) {
                Arc::make_mut(&mut state.task_notices.retired).insert(row);
            }
        }
        Ok(())
    }

    /// Remove waiting gates cleared by a committed task transition.
    pub(super) fn retire_task_question_gates(
        &self,
        retired: &std::collections::BTreeSet<String>,
    ) -> Result<()> {
        if retired.is_empty() {
            return Ok(());
        }
        let mut state = self.lock()?;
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

    /// Reject configuration writes while the previous provider's outcome is uncertain.
    pub(crate) fn ensure_configuration_certain(&self) -> Result<()> {
        if self.configuration_is_uncertain() {
            return Err(crate::session::provider::ProviderError::MutationUnconfirmed.into());
        }
        Ok(())
    }

    pub(crate) fn configuration_is_uncertain(&self) -> bool {
        self.configuration_uncertain
            .load(std::sync::atomic::Ordering::Acquire)
    }

    /// Allow configuration writes again after replacing the provider.
    pub(crate) fn clear_configuration_uncertainty(&self) {
        self.configuration_uncertain
            .store(false, std::sync::atomic::Ordering::Release);
        self.changed.notify_one();
    }

    /// Serialize task authority changes with their dependent filesystem commits.
    ///
    /// Hold this lock from before the SQLite write until the cache reflects the change.
    /// The closure must be synchronous and must not enter another task mutation.
    pub(crate) fn with_task_mutation<Output>(
        &self,
        commit: impl FnOnce() -> Result<Output>,
    ) -> Result<Output> {
        // Lock order is task mutation, SQLite transaction, then published session state.
        let _guard = self
            .task_mutation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("task mutation gate poisoned"))?;
        commit()
    }

    pub(crate) fn session_id(&self) -> &str {
        &self.session_id
    }

    /// Get the current committed task and plan state.
    pub(crate) fn runtime(&self) -> Result<Arc<RuntimeSnapshot>> {
        let state = self.lock()?;
        state.ensure_available()?;
        Ok(Arc::clone(&state.runtime))
    }

    /// Capture task and plan state with the callback generation under the mutation gate.
    pub(crate) fn callback_snapshot(&self) -> Result<(u64, Arc<RuntimeSnapshot>)> {
        self.with_task_mutation(|| {
            let state = self.lock()?;
            state.ensure_available()?;
            Ok((state.task_generation, Arc::clone(&state.runtime)))
        })
    }

    /// Validate captured authority and run only a short synchronous mutation.
    pub(crate) fn with_task_callback<T>(
        &self,
        generation: u64,
        permit: Option<&crate::session::tasks::TaskPermit>,
        commit: impl FnOnce() -> Result<T>,
    ) -> Result<T> {
        self.with_task_mutation(|| {
            {
                let state = self.lock()?;
                state.ensure_available()?;
                if state.task_generation != generation {
                    return Err(crate::session::tasks::StaleTaskError.into());
                }
                match permit {
                    Some(permit) => permit.validate(state.runtime.active_task.as_ref())?,
                    None if state.runtime.active_task.is_some() => {
                        return Err(crate::session::tasks::StaleTaskError.into());
                    }
                    None => {}
                }
            }
            commit()
        })
    }
    /// Get whether an active task or exchange awaits user input.
    pub(crate) fn has_elicitation(&self) -> Result<bool> {
        let state = self.lock()?;
        state.ensure_available()?;
        Ok(state.has_elicitation)
    }

    pub(crate) fn owns_exchange(&self, id: &str) -> Result<bool> {
        Ok(self.lock()?.exchange.contains_key(id))
    }

    /// Check whether any queued or active exchange remains after excluding the supplied ID.
    pub(crate) fn has_open_exchange(&self, excluded: Option<&str>) -> Result<bool> {
        let state = self.lock()?;
        Ok(state
            .exchange
            .keys()
            .any(|owned| excluded != Some(owned.as_str())))
    }

    pub(super) fn open_exchange_ids(&self) -> Result<Vec<String>> {
        Ok(self.lock()?.exchange.keys().cloned().collect())
    }

    fn lock(&self) -> Result<std::sync::MutexGuard<'_, CachedSession>> {
        self.state
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session state lock poisoned"))
    }

    fn replace_runtime(
        &self,
        state: &mut CachedSession,
        mut runtime: RuntimeSnapshot,
    ) -> Result<bool> {
        if runtime.task_payload == state.runtime.task_payload {
            runtime.active_task = state.runtime.active_task.clone();
        }
        self.advance_task_generation(state, runtime.active_task.as_ref())?;
        let task_changed = state
            .runtime
            .active_task
            .as_ref()
            .map(|task| (&task.revision, task.status()))
            != runtime.active_task.as_ref().map(|task| (&task.revision, task.status()));
        state.runtime = Arc::new(runtime);
        Ok(task_changed)
    }

    fn advance_task_generation(
        &self,
        state: &mut CachedSession,
        next: Option<&Task>,
    ) -> Result<()> {
        if state.runtime.active_task.as_ref().map(|task| &task.id)
            == next.map(|task| &task.id)
        {
            return Ok(());
        }
        let Some(generation) = state.task_generation.checked_add(1) else {
            return Err(self.record_publication_error(
                state,
                crate::HarnessError::Rejected("task callback generation exhausted".into()),
            ));
        };
        state.task_generation = generation;
        Ok(())
    }

    fn record_publication_error(
        &self,
        state: &mut CachedSession,
        error: crate::HarnessError,
    ) -> crate::HarnessError {
        let error = Arc::new(error);
        state.publication_error = Some(Arc::clone(&error));
        self.changed.notify_one();
        snapshot_failure(error)
    }
}

impl CachedSession {
    fn ensure_available(&self) -> Result<()> {
        match &self.publication_error {
            Some(error) => Err(snapshot_failure(Arc::clone(error))),
            None => Ok(()),
        }
    }

    fn refresh_elicitation(&mut self) {
        self.has_elicitation = self.exchange.values().any(|waiting| *waiting)
            || plan_waits_for_input(self.runtime.active_task.as_ref());
    }

    fn insert_task_notice(&mut self, event: forge_exchange::timeline::SessionEventRecord) {
        if event
            .placement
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
        let Some(exchange_id) = self.task_notices.terminal_exchange.get(&item) else {
            return;
        };
        let Some(notices) = self.task_notices.exchange.get_mut(exchange_id) else {
            return;
        };
        if let Some(detail) = detail {
            if let Some(event) = notices.get_mut(&item) {
                event.detail = detail;
            }
        } else {
            notices.remove(&item);
            self.task_notices.terminal_exchange.remove(&item);
        }
    }
}

fn plan_for_task<'a>(
    task: Option<&'a Task>,
    execution_plan: Option<&'a PlanRecord>,
) -> Option<&'a PlanRecord> {
    match &task?.workflow {
        WorkflowSnapshot::Plan { plan } => Some(&plan.artifact),
        WorkflowSnapshot::Implement { .. } => execution_plan,
        WorkflowSnapshot::Goal { .. } => None,
    }
}

fn plan_waits_for_input(task: Option<&Task>) -> bool {
    task.is_some_and(|task| matches!(&task.workflow, crate::session::tasks::WorkflowSnapshot::Plan { plan }
        if !plan.paused && (plan.artifact.elicitation.is_some()
            || plan.artifact.review_questions().is_some_and(|questions| questions.has_pending_decisions()))
    ))
}

/// Locate live session state from any connection to the same state directory.
#[derive(Default)]
pub(crate) struct SessionCacheRegistry {
    sessions: Mutex<HashMap<String, LiveSession>>,
}

#[derive(Default)]
struct LiveSession {
    cache: Weak<SessionCache>,
    questions: Weak<QuestionCache>,
}

/// Share the registry for a single state directory.
pub(crate) fn registry(root: &Path) -> Result<Arc<SessionCacheRegistry>> {
    static REGISTRY: OnceLock<Mutex<HashMap<PathBuf, Weak<SessionCacheRegistry>>>> = OnceLock::new();
    let root = std::fs::canonicalize(root)?;
    let mut registry = REGISTRY
        .get_or_init(Default::default)
        .lock()
        .map_err(|_| crate::HarnessError::Poisoned("session cache registry lock poisoned"))?;
    registry.retain(|_, entry| entry.strong_count() > 0);
    if let Some(existing) = registry.get(&root).and_then(Weak::upgrade) {
        return Ok(existing);
    }
    let created = Arc::new(SessionCacheRegistry::default());
    registry.insert(root, Arc::downgrade(&created));
    Ok(created)
}

impl SessionCacheRegistry {
    /// Find the same committed questions the live session reads.
    pub(crate) fn question_cache(&self, session_id: &str) -> Result<Option<Arc<QuestionCache>>> {
        Ok(self
            .lock()?
            .get(session_id)
            .and_then(|session| session.questions.upgrade()))
    }

    /// Register questions while the caller holds the history writer's lease.
    pub(crate) fn register_questions(
        &self,
        session_id: &str,
        questions: &Arc<QuestionCache>,
    ) -> Result<()> {
        let mut sessions = self.lock()?;
        Self::remove_closed_sessions(&mut sessions);
        sessions.entry(session_id.to_owned()).or_default().questions = Arc::downgrade(questions);
        Ok(())
    }

    fn bind(&self, store: Option<&HistoryStore>, session_id: &str) -> Result<Arc<SessionCache>> {
        let mut sessions = self.lock()?;
        Self::remove_closed_sessions(&mut sessions);
        if let Some(existing) = sessions
            .get(session_id)
            .and_then(|session| session.cache.upgrade())
        {
            return Ok(existing);
        }
        let (runtime, completed_task_source) = if let Some(store) = store {
            store.read_snapshot(|| {
                let mut runtime = store.read_runtime(session_id)?;
                if let Some(task) = &mut runtime.active_task {
                    task.pause_detached()?;
                }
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
                Ok((runtime, completed_task_source))
            })?
        } else {
            (RuntimeSnapshot::default(), None)
        };
        let created = Arc::new(SessionCache {
            session_id: session_id.to_owned(),
            task_mutation: Mutex::new(()),
            configuration_lane: Arc::new(tokio::sync::Mutex::new(())),
            configuration_uncertain: std::sync::atomic::AtomicBool::new(false),
            state: Mutex::new(CachedSession {
                has_elicitation: plan_waits_for_input(runtime.active_task.as_ref()),
                publication_error: None,
                exchange: HashMap::new(),
                runtime: Arc::new(runtime),
                task_generation: 0,
                plan_artifact_changes: HashMap::new(),
                task_notices: TaskNotices::default(),
                completed_task_source,
            }),
            changed: Arc::new(tokio::sync::Notify::new()),
        });
        sessions.entry(session_id.to_owned()).or_default().cache = Arc::downgrade(&created);
        Ok(created)
    }

    fn publish(
        &self,
        store: &HistoryStore,
        session_id: &str,
        question: Option<(&str, bool)>,
        refresh_membership: bool,
    ) -> Result<()> {
        let Some(session) = self.find_session_cache(session_id)? else {
            return Ok(());
        };
        let mut current = session.lock()?;
        // A question changes only its exchange's gate. Recover a latched error from a full snapshot.
        let reload_runtime = question.is_none() || current.publication_error.is_some();
        if !reload_runtime
            && question.is_some_and(|(id, waiting)| current.exchange.get(id) == Some(&waiting))
        {
            return Ok(());
        }
        let read = || {
            let runtime = reload_runtime
                .then(|| store.read_runtime(session_id))
                .transpose()?;
            let membership = match question {
                Some((id, false))
                    if !forge_history::exchange::active(&store.connection, session_id, id)? =>
                {
                    Some((id, None))
                }
                _ => question.map(|(id, waiting)| (id, Some(waiting))),
            };
            let retired = if refresh_membership {
                store.removed_exchanges(session_id, &current.exchange)?
            } else {
                Vec::new()
            };
            Ok((runtime, retired, membership))
        };
        let snapshot = if reload_runtime {
            store.read_snapshot(read)
        } else {
            read()
        };
        match snapshot {
            Ok((runtime, retired, membership)) => {
                let task_changed = match runtime {
                    Some(runtime) => session.replace_runtime(&mut current, runtime)?,
                    None => false,
                };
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
                let was_waiting = current.has_elicitation;
                current.refresh_elicitation();
                let recovered = current.publication_error.take().is_some();
                if recovered || task_changed || current.has_elicitation != was_waiting {
                    session.changed.notify_one();
                }
                Ok(())
            }
            Err(error) => Err(session.record_publication_error(
                &mut current,
                error.context("refresh session cache after commit"),
            )),
        }
    }

    fn find_session_cache(&self, session_id: &str) -> Result<Option<Arc<SessionCache>>> {
        Ok(self
            .lock()?
            .get(session_id)
            .and_then(|session| session.cache.upgrade()))
    }

    fn lock(&self) -> Result<std::sync::MutexGuard<'_, HashMap<String, LiveSession>>> {
        self.sessions
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session cache registry lock poisoned"))
    }

    fn remove_closed_sessions(sessions: &mut HashMap<String, LiveSession>) {
        sessions.retain(|_, session| {
            session.cache.strong_count() > 0 || session.questions.strong_count() > 0
        });
    }
}

impl HistoryStore {
    /// Publish a notice admitted by a committed workflow or terminal request.
    pub(super) fn publish_task_notice(
        &self,
        event: forge_exchange::timeline::SessionEventRecord,
    ) -> Result<()> {
        let cache = self.session_cache(&event.session_id)?;
        cache.lock()?.insert_task_notice(event);
        Ok(())
    }

    /// Publish the committed disposition of a previously admitted terminal request.
    pub(super) fn publish_terminal_disposition(
        &self,
        session_id: &str,
        id: &str,
        detail: Option<forge_exchange::timeline::SessionEventKind>,
    ) -> Result<()> {
        let cache = self.session_cache(session_id)?;
        cache.lock()?.apply_terminal_disposition(session_id, id, detail);
        Ok(())
    }

    /// Publish committed exchange membership to the live session.
    pub(crate) fn publish_exchange_membership(
        &self,
        exchange: &crate::session::Exchange,
    ) -> Result<()> {
        let Some(cache) = self.existing_session_cache(&exchange.session_id)? else {
            return Ok(());
        };
        let mut state = cache.lock()?;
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
            if state.publication_error.is_none() {
                state.refresh_elicitation();
            }
            cache.changed.notify_one();
        }
        Ok(())
    }

    fn read_runtime(&self, session_id: &str) -> Result<RuntimeSnapshot> {
        let task_payload = Self::read_task_payload(&self.connection, session_id)?;
        let active_task: Option<crate::session::tasks::Task> = task_payload
            .as_deref()
            .map(crate::codec::from_str)
            .transpose()?;
        let execution_plan = match active_task.as_ref().map(|task| &task.workflow) {
            Some(WorkflowSnapshot::Implement { execution }) => {
                self.load_plan(&execution.record.plan_id)?.map(Arc::new)
            }
            Some(WorkflowSnapshot::Plan { .. } | WorkflowSnapshot::Goal { .. }) | None => None,
        };
        let active_plan = plan_for_task(active_task.as_ref(), execution_plan.as_deref());
        let plan_lifecycle = active_plan
            .map(|plan| self.load_plan_input_notices(plan))
            .transpose()?
            .unwrap_or_default();
        Ok(RuntimeSnapshot {
            active_task,
            execution_plan,
            plan_lifecycle,
            task_payload: task_payload.map(Arc::from),
        })
    }
    pub(crate) fn session_cache(&self, session_id: &str) -> Result<Arc<SessionCache>> {
        self.session_caches.bind(Some(self), session_id)
    }

    pub(crate) fn new_session_cache(&self, session_id: &str) -> Result<Arc<SessionCache>> {
        self.session_caches.bind(None, session_id)
    }

    pub(in crate::history) fn existing_session_cache(
        &self,
        session_id: &str,
    ) -> Result<Option<Arc<SessionCache>>> {
        self.session_caches.find_session_cache(session_id)
    }

    /// Publish committed session state to the live session.
    /// Call after the transaction commits. An error blocks reads until the next successful refresh.
    pub(super) fn refresh_session_cache(&self, session_id: &str) -> Result<()> {
        self.session_caches.publish(self, session_id, None, false)
    }

    /// Publish a committed interaction question without refreshing task state.
    pub(super) fn publish_interaction_question(
        &self,
        session_id: &str,
        id: &str,
        waiting: bool,
    ) -> Result<()> {
        self.session_caches
            .publish(self, session_id, Some((id, waiting)), false)
    }

    pub(super) fn refresh_cached_exchanges(&self, session_id: &str) -> Result<()> {
        self.session_caches.publish(self, session_id, None, true)
    }

    fn removed_exchanges(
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::error::Context;
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    // Read the cache after saving the question. The write itself may read the owning task ID,
    // so an end-to-end SQL prohibition cannot isolate a reload during publication.
    #[test]
    fn interaction_question_gate_updates_without_reloading_task() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut store = HistoryStore::open(root.path())?;
        let exchange = crate::history::test::running_exchange("1");
        let session = crate::history::test::session(&exchange.session_id, ".");
        store.save_session(&session)?;
        let cache = store.session_cache(&session.id)?;
        store.save_exchange_opening(&exchange)?;

        store.connection.flush_prepared_statement_cache();
        store
            .connection
            .authorizer(Some(|context: AuthContext<'_>| match context.action {
                AuthAction::Read {
                    table_name: "session",
                    column_name: "task",
                    ..
                } => Authorization::Deny,
                _ => Authorization::Allow,
            }))?;
        assert!(!cache.has_elicitation()?);
        store.publish_interaction_question(&session.id, &exchange.id, true)?;
        assert!(cache.has_elicitation()?);
        store.publish_interaction_question(&session.id, &exchange.id, false)?;
        assert!(!cache.has_elicitation()?);
        assert!(cache.owns_exchange(&exchange.id)?);
        Ok(())
    }

    #[test]
    fn session_cache_excludes_abandoned_exchange_rows() -> Result<()> {
        let root = tempfile::tempdir()?;
        let mut exchange = crate::history::test::running_exchange("abandoned");
        let session = crate::history::test::session(&exchange.session_id, ".");
        {
            let mut store = HistoryStore::open(root.path())?;
            store.save_session(&session)?;
            store.lock_session(&session.id, "owner")?;
            let cache = store.session_cache(&session.id)?;
            store.save_allocated_exchange_opening(&mut exchange, None, None)?;
            assert!(cache.owns_exchange(&exchange.id)?);
        }
        let mut replacement = HistoryStore::open(root.path())?;
        replacement.lock_session(&session.id, "replacement")?;
        let cache = replacement.session_cache(&session.id)?;
        assert!(!cache.has_open_exchange(None)?);
        assert_eq!(
            replacement
                .load_exchange(&exchange.id)?
                .context("abandoned exchange disappeared")?
                .state(),
            ExchangeState::Running,
        );
        let mut next = crate::history::test::running_exchange("current");
        replacement.save_allocated_exchange_opening(&mut next, None, None)?;
        replacement.refresh_cached_exchanges(&session.id)?;
        assert!(!cache.owns_exchange(&exchange.id)?);
        assert!(cache.owns_exchange(&next.id)?);
        Ok(())
    }

    #[test]
    fn cache_failure_keeps_its_original_harness_error() {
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
        assert!(format!("{error:#}").contains("invalid type"));
    }
}
