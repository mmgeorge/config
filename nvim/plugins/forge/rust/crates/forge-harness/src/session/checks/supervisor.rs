use super::explicit::ScopeBinding;
use super::model::{CheckCommand, CheckEventKind, CheckRunContext, PreparedCheckRun};
use super::publication::CheckNotification;
use super::{CheckRun, CheckSelection, CheckState, CommandCheck, ConfigSnapshot, RunRequest};
use crate::error::{Context, Result, ensure};
use crate::session::ShellCommand;
use crate::{
    session::SessionPublications,
    session::presentation::session::SessionPresentation,
    session::state::publication::{SessionUpdate, SessionUpdateSink},
};
use forge_process::check::{CheckChild, CheckCollection};
use std::{
    borrow::Cow,
    collections::{BTreeMap, BTreeSet},
    path::{Path, PathBuf},
    sync::{
        Arc, Mutex, OnceLock,
        atomic::{AtomicBool, Ordering},
    },
};
use tokio::io::AsyncReadExt;

const CHECK_HISTORY_VERSION: u32 = crate::history::state::VERSION;

#[derive(serde::Serialize)]
struct SavedRecord<'a> {
    version: u32,
    run: &'a CheckRun,
}

/// Binds check history to one session, workspace, and storage location.
pub struct CheckSupervisorContext {
    /// Execute workspace-defined commands under this session's cancellation scope.
    pub executor: Arc<dyn super::CheckCommandExecutor>,
    pub session_id: String,
    pub data_root: PathBuf,
    pub workspace: PathBuf,
    pub root: PathBuf,
}

#[derive(Clone, Copy)]
struct CheckExecutionContext<'target> {
    ticket: Option<&'target super::serial_group::Ticket>,
    sink: Option<&'target SessionUpdateSink>,
    deadline: Option<CheckDeadline>,
    planned_inputs: Option<&'target super::discovery::DiscoveryInputs>,
    processes: CheckProcessResources<'target>,
}

/// Keep reservation authority and cleanup evidence shared by a check's launchers.
#[derive(Clone, Copy)]
pub(super) struct CheckProcessResources<'target> {
    pub(super) owner: &'target Arc<dyn forge_process::process::ProcessOwner>,
    pub(super) collection: &'target CheckCollection,
}

/// Bound a planned run from admission through its final source validation.
#[derive(Clone, Copy)]
pub(crate) struct CheckDeadline {
    at: tokio::time::Instant,
    timeout: std::time::Duration,
}

impl CheckDeadline {
    /// Create an absolute budget that subprocesses cannot renew.
    fn new(timeout: std::time::Duration) -> Self {
        Self {
            at: tokio::time::Instant::now() + timeout,
            timeout,
        }
    }

    /// Get the shared expiration for discovery and adapter processes.
    pub(super) fn instant(self) -> tokio::time::Instant {
        self.at
    }

    /// Reject further work or successful completion after the captured budget expires.
    pub(crate) fn check(self) -> Result<()> {
        if tokio::time::Instant::now() >= self.at {
            return Err(super::failure::CheckFailure::classified(
                CheckState::Failed,
                CommandTimeout(self.timeout),
            ));
        }
        Ok(())
    }
}

/// Owns project check admission, durable run history, and process cancellation for one session.
pub struct CheckSupervisor {
    executor: Arc<dyn super::CheckCommandExecutor>,
    pub(crate) session_id: String,
    pub(crate) data_root: PathBuf,
    pub(crate) workspace: PathBuf,
    pub(crate) root: PathBuf,
    presentation: Arc<Mutex<SessionPresentation>>,
    state: Mutex<CheckStateStore>,
    delivery_inbox: OnceLock<Arc<crate::history::pending_messages::PendingInbox>>,

    notification: OnceLock<CheckNotification>,
    owner: OnceLock<CheckOwner>,
    changed: tokio::sync::Notify,
}

struct CheckOwner {
    sender: super::owner::CheckOwnerSender,
    publications: Arc<SessionPublications>,
}

/// Check state and its matching presentation revision captured under one lock.
pub(crate) struct CheckSnapshot {
    /// Complete retained run history in start order.
    pub history: Vec<CheckRun>,
    /// Running and queued checks captured together for live presentation.
    pub status: Option<super::CheckStatus>,
    /// Presentation revision corresponding to this check state.
    pub revision: u64,
}

#[derive(Default)]
struct CheckStateStore {
    records: BTreeMap<String, Arc<CheckRun>>,
    active: BTreeMap<String, ActiveCheck>,
    queued: Vec<super::CheckActivity>,
    task: BTreeMap<String, tokio::task::JoinHandle<()>>,
    notified: std::collections::BTreeSet<String>,
    stopped_runs: BTreeSet<String>,
    stopped_exchanges: BTreeSet<String>,
    owed_checks: BTreeMap<String, Vec<String>>,
}

struct ActiveCheck {
    cancellation: Arc<CheckCancellation>,
    tool_admitted: bool,
    _uncollected: Option<UncollectedCheck>,
}

struct UncollectedCheck {
    _workspace: super::reservation::CheckReservation,
    _ticket: Option<super::serial_group::Ticket>,
    _parent_permit: Option<crate::session::receipts::ExecutionPermit>,
}

impl CheckStateStore {
    fn check_status(&self) -> Option<super::CheckStatus> {
        let mut active: Vec<_> = self
            .active
            .iter()
            .filter(|(_, active)| !active.cancellation.is_retired())
            .filter_map(|(id, _)| self.records.get(id).map(Arc::as_ref))
            .collect();
        active.sort_unstable_by(|left, right| {
            (left.started_at_ms, &left.id).cmp(&(right.started_at_ms, &right.id))
        });
        let running: Vec<_> = active
            .into_iter()
            .filter_map(super::CheckActivity::from_run)
            .collect();
        // Admission may publish progress before the owner publishes its shorter queue.
        let queued: Vec<_> = self
            .queued
            .iter()
            .filter(|run| {
                self.records
                    .get(&run.run_id)
                    .is_none_or(|record| record.state == CheckState::Pending)
            })
            .cloned()
            .collect();
        (!running.is_empty() || !queued.is_empty())
            .then_some(super::CheckStatus { running, queued })
    }

    fn record(&mut self, run: Arc<CheckRun>) {
        self.records.insert(run.id.clone(), run);
    }
}

struct AdmittedCheckRun {
    run: PreparedCheckRun,
    initial: Arc<CheckRun>,
    tool_admitted: bool,
    cancellation: Arc<CheckCancellation>,
    deadline: Option<CheckDeadline>,
    planned_inputs: Option<super::discovery::DiscoveryInputs>,
    _parent_permit: Option<crate::session::receipts::ExecutionPermit>,
    _workspace: super::reservation::CheckReservation,
}

#[derive(Default)]
pub(super) struct CheckCancellation {
    requested: Arc<AtomicBool>,
    retired: AtomicBool,
    replacement: OnceLock<Option<String>>,
    changed: tokio::sync::Notify,
}

impl CheckCancellation {
    /// Claim cancellation only before collection fixes the terminal outcome.
    pub(super) fn supersede(&self, replacement: &str) -> bool {
        if self.requested.load(Ordering::Acquire)
            || self.replacement.set(Some(replacement.to_owned())).is_err()
        {
            return false;
        }
        self.cancel();
        true
    }

    /// Close the replacement window before publishing any findings for the command.
    fn finish_execution(&self) -> Option<&str> {
        self.replacement.get_or_init(|| None).as_deref()
    }

    /// Include the replacement in both the timeline and the original caller's result.
    fn collect(&self, mut run: CheckRun) -> CheckRun {
        let Some(replacement) = self.finish_execution() else {
            return run;
        };
        let reason =
            format!("Cancelled because a newer identical check was requested ({replacement})");
        run.state = CheckState::Interrupted;
        for command in run.commands.iter_mut().filter(|command| command.selected) {
            command.state = CheckState::Interrupted;
            command.error = Some(reason.clone());
        }
        if let Some(event) = run.lifecycle.last_mut()
            && matches!(event.kind, CheckEventKind::Interrupted)
        {
            event.text = reason;
        } else {
            run.record(CheckEventKind::Interrupted, None, reason);
        }
        run
    }

    fn retire(&self) {
        self.retired.store(true, Ordering::Release);
        self.cancel();
    }

    fn is_retired(&self) -> bool {
        self.retired.load(Ordering::Acquire)
    }

    fn cancel(&self) {
        self.requested.store(true, Ordering::Release);
        self.changed.notify_waiters();
    }

    pub(super) async fn wait(&self, external: Option<tokio::sync::watch::Receiver<bool>>) {
        let local = async {
            loop {
                let changed = self.changed.notified();
                tokio::pin!(changed);
                changed.as_mut().enable();
                if self.requested.load(Ordering::Acquire) {
                    return;
                }
                changed.await;
            }
        };
        let external = async {
            if let Some(mut cancelled) = external
                && cancelled.wait_for(|cancelled| *cancelled).await.is_ok()
            {
                return;
            }
            std::future::pending::<()>().await;
        };
        tokio::select! { _ = local => {}, _ = external => {} }
    }
}

struct CheckProcess {
    worker: tokio::task::JoinHandle<Result<(std::process::ExitStatus, bool)>>,
    stop: Option<tokio::sync::oneshot::Sender<()>>,
    collected: bool,
}

/// Stop a check run when its captured execution deadline expires.
#[derive(Debug)]
pub struct CommandTimeout(std::time::Duration);

impl std::fmt::Display for CommandTimeout {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            formatter,
            "Check execution exceeded its {} second timeout; check execution stopped",
            self.0.as_secs()
        )
    }
}

impl std::error::Error for CommandTimeout {}

impl CheckProcess {
    async fn wait(&mut self) -> Result<(std::process::ExitStatus, bool)> {
        let result = (&mut self.worker)
            .await
            .context("check process supervisor failed");
        self.collected = true;
        result?
    }

    async fn stop(&mut self) -> Result<()> {
        if let Some(stop) = self.stop.take() {
            let _ = stop.send(());
        }
        if !self.collected {
            self.wait().await?;
        }
        Ok(())
    }
}

impl Drop for CheckProcess {
    fn drop(&mut self) {
        if let Some(stop) = self.stop.take() {
            let _ = stop.send(());
        }
    }
}

/// Captures task authority and concrete selectors before command admission.
#[derive(Clone)]
pub(crate) struct CheckAdmission {
    pub owner: crate::session::updates::TimelineOwner,
    pub request: RunRequest,
    pub overrides: BTreeMap<String, bool>,
    /// Task settings before any reviewer exclusions are merged into enabled selections.
    pub task_overrides: super::CheckOverrides,
    /// Changed paths that select automatic checks and default path scopes.
    pub inventory: super::ChangeInventory,
    pub shell: crate::session::CheckShell,
    pub trigger: String,
    pub task_id: Option<String>,
    pub revision: u32,
}

impl CheckSupervisor {
    pub(crate) fn session_owner(&self) -> crate::session::updates::TimelineOwner {
        crate::session::updates::TimelineOwner::session(&self.session_id)
    }

    pub(crate) fn executor(
        &self,
        exchange_id: &str,
    ) -> Result<crate::session::updates::TimelineOwner> {
        crate::history::writer::HistoryWriter::lease_for(&self.data_root)?
            .capture_timeline_owner(&self.session_id, exchange_id)
    }

    /// Authorize the check destination and report whether its exchange is resident.
    pub(super) fn validate_owner(
        &self,
        owner: &crate::session::updates::TimelineOwner,
    ) -> Result<bool> {
        ensure!(
            owner.session_id() == self.session_id,
            "check ownership crosses sessions"
        );
        let resident = self
            .presentation
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check presentation lock poisoned"))?
            .validate_live_check_owner(owner)?;
        if resident {
            return Ok(true);
        }
        crate::history::writer::HistoryWriter::lease_for(&self.data_root)?
            .validate_timeline_owner(owner)?;
        Ok(false)
    }

    /// Open check history after the session owner has settled detached exchange work.
    pub fn open(
        scope: CheckSupervisorContext,
        presentation: Arc<Mutex<SessionPresentation>>,
    ) -> Result<Arc<Self>> {
        let CheckSupervisorContext {
            executor,
            session_id,
            data_root,
            workspace,
            root,
        } = scope;
        std::fs::create_dir_all(&root)?;
        let mut state = CheckStateStore::default();
        let (history, stopped) = Self::retained_history(&data_root, &root, &session_id)?;
        state.stopped_runs.extend(stopped);
        for mut run in history {
            ensure!(
                run.owner.session_id() == session_id,
                "saved check ownership crosses sessions"
            );
            let path = root.join(&run.id).join("record.json");
            if run.completed_at_ms.is_none() && run.owner.exchange_id().is_none() {
                run.state = CheckState::Interrupted;
                for check in &mut run.commands {
                    if check.state == CheckState::Running {
                        check.state = CheckState::Interrupted;
                    }
                }
                run.record(
                    CheckEventKind::Interrupted,
                    None,
                    "Checks interrupted: previous process detached".into(),
                );
                run.completed_at_ms = Some(now_ms());
                write_record(&path, &run)?;
            }
            state.record(Arc::new(run));
        }
        Ok(Arc::new(Self {
            executor,
            session_id,
            data_root,
            workspace,
            root,
            presentation,
            state: Mutex::new(state),
            delivery_inbox: OnceLock::new(),
            notification: OnceLock::new(),
            owner: OnceLock::new(),
            changed: Default::default(),
        }))
    }

    /// Reads saved history for session previews without mutating another live runner's state.
    ///
    /// A record that cannot be read or decoded, such as one torn by a crash, is skipped. One
    /// damaged run must not block resume, preview, or fork of the whole
    /// session, and the skipped file is left in place for inspection.
    pub(crate) fn saved_history(root: &Path) -> Result<Vec<CheckRun>> {
        if !root.exists() {
            return Ok(Vec::new());
        }
        let mut records = Vec::new();
        for directory in std::fs::read_dir(root)? {
            let directory = directory?;
            if !directory.file_type()?.is_dir() {
                continue;
            }
            let path = directory.path().join("record.json");
            if !path.exists() {
                continue;
            }
            match saved_record(&path, &directory.file_name().to_string_lossy()) {
                Ok(Some(run)) => records.push(run),
                Ok(None) => {}
                Err(_) => continue,
            }
        }
        records.sort_by_key(|run| run.started_at_ms);
        Ok(records)
    }

    /// Read check history from the backend that owns the session.
    fn retained_history(
        data_root: &Path,
        root: &Path,
        session_id: &str,
    ) -> Result<(Vec<CheckRun>, Vec<String>)> {
        if !crate::history::state::database(data_root).exists() {
            return Ok((Self::saved_history(root)?, Vec::new()));
        }
        let store = crate::history::HistoryReader::current(data_root)?;
        Ok((
            Self::history_for_store(&store, root, session_id)?,
            store.retired_event_check_results(session_id)?,
        ))
    }

    /// Read check history through the same validated backend as the session view.
    pub(crate) fn history_for_store(
        store: &crate::history::SqliteStore,
        root: &Path,
        session_id: &str,
    ) -> Result<Vec<CheckRun>> {
        let Some(mut runs) = store.event_check_history(session_id)? else {
            return Self::saved_history(root);
        };
        runs.extend(
            Self::saved_history(root)?
                .into_iter()
                .filter(|run| run.owner.exchange_id().is_none()),
        );
        runs.sort_by_key(|run| run.started_at_ms);
        Ok(runs)
    }

    /// Lists persisted runs chronologically, including settled results from earlier hosts.
    pub fn history(&self) -> Result<Vec<CheckRun>> {
        let mut records: Vec<_> = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?
            .records
            .values()
            .map(|run| run.as_ref().clone())
            .collect();
        records.sort_by_key(|run| run.started_at_ms);
        Ok(records)
    }

    /// Check whether setup recorded a configuration since the given source boundary.
    pub(crate) fn has_configuration_evidence(
        &self,
        after_ms: i64,
        digest: Option<&str>,
    ) -> Result<bool> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        Ok(state.records.values().any(|run| {
            digest.is_none_or(|digest| {
                run.context
                    .as_ref()
                    .is_some_and(|context| context.snapshot.digest == digest)
            }) && run.lifecycle.iter().any(|event| {
                matches!(event.kind, CheckEventKind::ConfigurationSaved)
                    && event.created_at_ms >= after_ms
            })
        }))
    }

    /// Get one active run for callers that gate work on the session being idle.
    pub(crate) fn active(&self) -> Result<Option<String>> {
        Ok(self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?
            .active
            .keys()
            .next()
            .cloned())
    }

    /// Reads admission and its current record under one state lock.
    pub(crate) fn snapshot(&self) -> Result<CheckSnapshot> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        let mut history: Vec<_> = state
            .records
            .values()
            .map(|run| run.as_ref().clone())
            .collect();
        history.sort_by_key(|run| run.started_at_ms);
        let revision = self
            .presentation
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check presentation lock poisoned"))?
            .revision();
        Ok(CheckSnapshot {
            history,
            status: state.check_status(),
            revision,
        })
    }

    /// Reads one owned run, waiting for an update or completion within one fixed deadline.
    pub async fn status(
        &self,
        id: &str,
        wait_ms: u64,
        wait_for_completion: bool,
    ) -> Result<CheckRun> {
        let read = || {
            self.state
                .lock()
                .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?
                .records
                .get(id)
                .cloned()
                .context("unknown check run")
        };
        let maximum_wait = if wait_for_completion { 60000 } else { 30000 };
        let deadline = tokio::time::Instant::now()
            + std::time::Duration::from_millis(wait_ms.min(maximum_wait));
        loop {
            let waiting = self.changed.notified();
            tokio::pin!(waiting);
            waiting.as_mut().enable();
            let run = read()?;
            if !matches!(run.state, CheckState::Pending | CheckState::Running) || wait_ms == 0 {
                return Ok(run.as_ref().clone());
            }
            if tokio::time::timeout_at(deadline, waiting).await.is_err() || !wait_for_completion {
                return read().map(|run| run.as_ref().clone());
            }
        }
    }

    /// Read a run for `check_detail`: this session's run when it owns one, otherwise a saved run
    /// of another live session in the same workspace.
    ///
    /// The fallback is read-only and returns only settled, saved state, so an agent can read the
    /// run a handoff or an earlier session cited but can never wait on, cancel, or watch it.
    pub(crate) async fn detail_run(&self, id: &str) -> Result<CheckRun> {
        if let Ok(owned) = self.status(id, 0, false).await {
            return Ok(owned);
        }
        let workspace = self.workspace.display().to_string();
        let store = crate::history::HistoryReader::current(&self.data_root)?;
        store
            .event_check_run(id, &workspace)?
            .filter(|run| run.owner.session_id() == self.session_id || run.workspace == workspace)
            .with_context(|| format!("unknown check run {id}"))
    }

    pub(super) fn active_summaries(&self) -> Result<super::response::ActiveRuns> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        let runs: Vec<_> = state
            .records
            .values()
            .filter(|run| matches!(run.state, CheckState::Pending | CheckState::Running))
            .map(|run| super::response::summary(run))
            .collect();
        Ok(super::response::ActiveRuns { runs })
    }

    pub(super) async fn status_summary(
        &self,
        id: &str,
        wait_ms: u64,
    ) -> Result<super::response::Summary> {
        let deadline =
            tokio::time::Instant::now() + std::time::Duration::from_millis(wait_ms.min(60_000));
        loop {
            let waiting = self.changed.notified();
            tokio::pin!(waiting);
            waiting.as_mut().enable();
            let (summary, running) = {
                let state = self.state.lock().map_err(|_| {
                    crate::error::HarnessError::Poisoned("check state lock poisoned")
                })?;
                let run = state.records.get(id).context("unknown check run")?;
                (
                    super::response::summary(run),
                    matches!(run.state, CheckState::Pending | CheckState::Running),
                )
            };
            if !running || wait_ms == 0 {
                return Ok(summary);
            }
            if tokio::time::timeout_at(deadline, waiting).await.is_err() {
                return self.status_summary_now(id);
            }
        }
    }

    fn status_summary_now(&self, id: &str) -> Result<super::response::Summary> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        let run = state.records.get(id).context("unknown check run")?;
        Ok(super::response::summary(run))
    }

    /// Requests cancellation without releasing process ownership before collection finishes.
    pub fn cancel(&self, id: &str) -> Result<()> {
        ensure!(self.cancel_if_active(id)?, "check run is not active");
        Ok(())
    }

    /// Cancel only the named run if it has been admitted and has not already finished.
    pub(crate) fn cancel_if_active(&self, id: &str) -> Result<bool> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        let Some(active) = state.active.get(id) else {
            return Ok(false);
        };
        active.cancellation.cancel();
        Ok(true)
    }

    /// Commit Stop before retiring the addressed check work or allowing another check write.
    pub(crate) fn commit_exchange_stop(
        &self,
        exchange_id: &str,
        inbox: &crate::history::pending_messages::PendingInbox,
        commit: impl FnOnce() -> Result<()>,
    ) -> Result<()> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        let pending = inbox.pending_check_results(exchange_id);
        commit()?;
        let CheckStateStore {
            active,
            records,
            stopped_runs,
            stopped_exchanges,
            queued,
            ..
        } = &mut *state;
        stopped_exchanges.insert(exchange_id.to_owned());
        stopped_runs.extend(pending.into_iter().map(|(_, run_id)| run_id));
        for (id, active) in active {
            if !records
                .get(id)
                .is_some_and(|run| run.owner.exchange_id() == Some(exchange_id))
            {
                continue;
            }
            active.cancellation.retire();
            if active.tool_admitted {
                stopped_runs.insert(id.clone());
            }
        }
        queued.retain(|activity| !stopped_runs.contains(&activity.run_id));
        Ok(())
    }

    /// List check results unavailable after a user Stop.
    pub(super) fn retired_runs(&self) -> Result<Vec<String>> {
        Ok(self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?
            .stopped_runs
            .iter()
            .cloned()
            .collect())
    }

    /// Get the original check obligations for an exchange from its running work and inbox.
    pub(crate) fn pending_exchange_check_ids(&self, exchange_id: &str) -> Result<Vec<String>> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        let CheckStateStore {
            active,
            owed_checks,
            ..
        } = &mut *state;
        let mut result = Vec::new();
        if let Some(run_ids) = owed_checks.get_mut(exchange_id) {
            run_ids.retain(|id| active.contains_key(id));
            result.extend(
                run_ids
                    .iter()
                    .filter(|id| {
                        active
                            .get(*id)
                            .is_some_and(|check| !check.cancellation.is_retired())
                    })
                    .cloned(),
            );
            if run_ids.is_empty() {
                owed_checks.remove(exchange_id);
            }
        }
        if let Some(inbox) = self.delivery_inbox.get() {
            let active_ids: BTreeSet<_> = result.iter().cloned().collect();
            result.extend(
                inbox
                    .pending_complete_check_ids(exchange_id)
                    .into_iter()
                    .filter(|id| !active_ids.contains(id)),
            );
        }
        Ok(result)
    }

    /// Get whether no check the exchange still owes is running uncancelled.
    ///
    /// A task change collects the running turn and cancels its checks, then parks the exchange
    /// for the next admission to close. Those runs still name that exchange until their results
    /// are delivered, which would make the admission wait on results the closing exchange can
    /// never receive, whether a run ended cancelled or finished before its cancellation landed.
    /// A run still executing without a cancellation request keeps its claim.
    pub(crate) fn exchange_owes_only_retired_checks(&self, exchange_id: &str) -> Result<bool> {
        let owed = self.pending_exchange_check_ids(exchange_id)?;
        let state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        Ok(owed.iter().all(|id| {
            state
                .active
                .get(id)
                .is_none_or(|active| active.cancellation.requested.load(Ordering::Acquire))
        }))
    }

    /// Cancel all currently owned workers and capture the IDs to wait for during Stop.
    pub(crate) fn cancel_active_for_collection(&self) -> Result<Vec<String>> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        for active in state.active.values() {
            active.cancellation.cancel();
        }
        Ok(state.active.keys().cloned().collect())
    }

    /// Request collection of the selected run, accepting natural completion under the same lock.
    /// A different active run never inherits cancellation intended for this identity.
    pub(crate) fn cancel_for_collection(&self, id: &str) -> Result<()> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        let run = state.records.get(id).context("unknown check run")?;
        if !matches!(run.state, CheckState::Pending | CheckState::Running) {
            return Ok(());
        }
        let active = state
            .active
            .get(id)
            .context("running check lost process ownership")?;
        active.cancellation.cancel();
        Ok(())
    }

    /// Confirm the supervisor settled the named run and removed its process claim.
    pub(super) fn run_collected(&self, id: &str) -> bool {
        self.state.lock().is_ok_and(|state| {
            !state.active.contains_key(id)
                && state
                    .records
                    .get(id)
                    .is_some_and(|run| run.completed_at_ms.is_some())
        })
    }

    /// Builds exact commands from saved definitions and task selectors before acquiring execution ownership.
    pub(crate) fn prepare(
        &self,
        snapshot: ConfigSnapshot,
        admission: CheckAdmission,
    ) -> Result<PreparedCheckRun> {
        self.prepare_selection(&self.workspace, snapshot, admission, true)
    }

    /// Admit only plan selections and their declared dependencies, even for an empty plan.
    pub(crate) fn prepare_plan(
        &self,
        snapshot: ConfigSnapshot,
        admission: CheckAdmission,
    ) -> Result<PreparedCheckRun> {
        self.prepare_selection(&self.workspace, snapshot, admission, false)
    }

    /// Freeze selections and relative paths against their execution workspace.
    pub(super) fn prepare_selection(
        &self,
        workspace: &Path,
        snapshot: ConfigSnapshot,
        admission: CheckAdmission,
        automatic: bool,
    ) -> Result<PreparedCheckRun> {
        let CheckAdmission {
            owner,
            request,
            overrides,
            task_overrides,
            inventory,
            shell,
            trigger,
            task_id,
            revision,
        } = admission;
        ensure!(
            owner.session_id() == self.session_id,
            "check ownership crosses sessions"
        );
        if request.purpose == super::CheckPurpose::Prepare {
            ensure!(
                !request.ids.is_empty(),
                "apply requires explicitly named checks"
            );
            ensure!(
                request.include.is_empty(),
                "apply requires explicitly named checks without automatic inclusions"
            );
            for id in &request.ids {
                let definition = snapshot
                    .config
                    .definitions
                    .iter()
                    .find(|definition| &definition.id == id)
                    .with_context(|| format!("Unknown check: {id}"))?;
                ensure!(
                    matches!(
                        definition.category,
                        super::CheckCategory::Format | super::CheckCategory::Lint
                    ),
                    "{id} cannot apply fixes; only format and lint checks support fixes"
                );
            }
        }
        let id = uuid::Uuid::new_v4().to_string();
        let mut run = CheckRun {
            id: id.clone(),
            owner: Box::new(owner),
            revision,
            context: CheckRunContext {
                automatic: false,
                trigger,
                task_id,
                snapshot,
                overrides,
                task_overrides,
                changed_files: inventory.files().to_vec(),
            },
            lifecycle: Vec::new(),
            shell,
            executable: shell.executable().ok(),
            workspace: workspace.to_string_lossy().into_owned(),
            environment_digest: forge_plan::digest_serialized(
                &std::env::vars_os()
                    .map(|(key, value)| {
                        (
                            key.to_string_lossy().into_owned(),
                            value.to_string_lossy().into_owned(),
                        )
                    })
                    .collect::<BTreeMap<_, _>>(),
            )?,
            started_at_ms: now_ms(),
            completed_at_ms: None,
            cancelled_inputs: None,
            cancelled_run_id: None,
            state: CheckState::Running,
            progress: Default::default(),
            planned_tests: None,
            workspace_identity: None,
            workspace_digest: BTreeMap::new(),
            commands: Vec::new(),
        };
        let mut effective = Cow::Borrowed(&run.context.snapshot.config);
        let overrides = &run.context.overrides;
        if effective.definitions.iter().any(|definition| {
            overrides
                .get(&definition.id)
                .is_some_and(|enabled| *enabled != definition.enabled)
        }) {
            for definition in &mut effective.to_mut().definitions {
                if let Some(enabled) = overrides.get(&definition.id) {
                    definition.enabled = *enabled;
                }
            }
        }
        let applicability =
            super::applicability::resolve_selection(&request, &effective, &inventory, automatic)?;
        let requested: std::collections::BTreeSet<_> = applicability
            .iter()
            .filter(|item| item.selected)
            .map(|item| item.id.clone())
            .collect();
        let effective_request = RunRequest::Selected(super::SelectedChecks {
            ids: requested.iter().cloned().collect(),
            ..(*request).clone()
        });
        let selections = if requested.is_empty() {
            BTreeMap::new()
        } else if request.is_all() {
            requested
                .iter()
                .map(|id| (id.clone(), CheckSelection::All))
                .collect()
        } else {
            effective_request.selections(&effective, &inventory)?
        };
        let purposes: BTreeMap<_, _> = effective
            .definitions
            .iter()
            .map(|definition| {
                let purpose = if request.purpose == super::CheckPurpose::Prepare
                    && request.ids.contains(&definition.id)
                {
                    super::CheckPurpose::Prepare
                } else {
                    definition
                        .runner
                        .command()
                        .map_or(super::CheckPurpose::Verify, super::CheckOperation::purpose)
                };
                (definition.id.clone(), purpose)
            })
            .collect();
        let preparing = requested
            .iter()
            .filter(|id| purposes[*id] == super::CheckPurpose::Prepare)
            .cloned()
            .collect();
        for index in effective.order_preparing(&preparing)? {
            let definition = &effective.definitions[index];
            let applicability = &applicability[index];
            ensure!(
                definition.enabled
                    || request.ids.is_empty()
                    || (!request.ids.contains(&definition.id)
                        && !request.include.contains(&definition.id)),
                "{} is disabled; re-enable it in /checks",
                definition.id
            );
            let selection = selections.get(&definition.id).cloned().unwrap_or_default();
            let empty_default = !request.is_all()
                && !request.selections.contains_key(&definition.id)
                && selection.default_empty();
            let explicit_operation = if let CheckSelection::Explicit { invocation } = &selection {
                let explicit = run
                    .context
                    .snapshot
                    .explicit
                    .as_ref()
                    .and_then(|definitions| {
                        definitions.iter().find(|item| item.name() == definition.id)
                    })
                    .context("explicit check definition is missing")?;
                super::explicit::confined(workspace, explicit.directory(), false)?;
                explicit.bind(workspace, invocation)?
            } else {
                None
            };
            let operation = explicit_operation
                .as_ref()
                .or_else(|| definition.runner.command());
            let (state, error) = if !definition.enabled {
                (CheckState::Skipped, Some("Disabled for this task".into()))
            } else if !applicability.selected {
                (CheckState::Skipped, Some(applicability.reason.clone()))
            } else if selection.empty() && request.selections.contains_key(&definition.id) {
                (
                    CheckState::ConfigurationError,
                    Some(
                        "Explicit check selection is empty. Supply concrete declared inputs."
                            .into(),
                    ),
                )
            } else if empty_default && inventory == super::ChangeInventory::Unavailable {
                (CheckState::ConfigurationError, Some("Task change inventory is unavailable. Supply declared inputs or explicitly select full context.".into()))
            } else if inventory == super::ChangeInventory::Pending {
                // The initial scan replaces this attempt before any command starts.
                (CheckState::Pending, None)
            } else if empty_default {
                (CheckState::Skipped, Some("No matching task changes".into()))
            } else if operation.is_none()
                && matches!(definition.runner, super::CheckRunner::Command(_))
            {
                (
                    CheckState::ConfigurationError,
                    Some("Requested scope is unsupported. Enable /checks edit on and request a correction in chat.".into()),
                )
            } else {
                (CheckState::Pending, None)
            };
            let position = run.commands.len();
            run.commands.push(CommandCheck {
                selected: applicability.selected,
                evidence: None,
                reused_from: None,
                id: format!("{id}:{position}"),
                command: definition.runner.display(),
                context: CheckCommand {
                    outcome: None,
                    purpose: purposes[&definition.id],
                    preparation: None,
                    operation: operation.cloned(),
                    invocation: None,
                    definition_id: definition.id.clone(),
                    name: definition.name.clone(),
                    area: definition.area.clone(),
                    reason: applicability.reason.clone(),
                    matched_files: applicability.matched_files.clone(),
                    category: definition.category,
                    directory: definition.directory.clone(),
                    selection,
                    resolved: None,
                    depends_on: definition.depends_on.clone(),
                },
                state,
                started_at_ms: None,
                completed_at_ms: None,
                exit_code: None,
                error,
                output_bytes: 0,
                live_output: super::LiveCheckOutput::default(),
                preview: String::new(),
                result: None,
                adapter_progress: None,
            });
        }
        run.record(
            CheckEventKind::Started,
            None,
            format!("Checks started · {} selected", requested.len()),
        );
        if request.purpose == super::CheckPurpose::Prepare {
            ensure!(
                run.commands.iter().all(|command| !command.selected
                    || request.ids.contains(&command.context.definition_id)
                    || command.context.purpose == super::CheckPurpose::Verify),
                "apply cannot launch a source-changing prerequisite"
            );
            for command in &run.commands {
                ensure!(
                    !command.selected || command.state != CheckState::ConfigurationError,
                    "{}: {}",
                    command.context.definition_id,
                    command
                        .error
                        .as_deref()
                        .unwrap_or("invalid apply selection")
                );
            }
        }
        Ok(run)
    }

    /// Preserve an admitted plan attempt's identity while resolving its scanned selection.
    pub(crate) fn continue_attempt(
        &self,
        previous: &CheckRun,
        mut prepared: PreparedCheckRun,
    ) -> Result<PreparedCheckRun> {
        let context = previous
            .context
            .as_ref()
            .context("admitted check context is missing")?;
        ensure!(
            previous.state == CheckState::Running
                && (previous.planned_tests.is_some() || context.snapshot.explicit.is_some())
                && previous
                    .commands
                    .iter()
                    .all(|command| command.started_at_ms.is_none())
                && previous.owner == prepared.owner
                && previous.revision == prepared.revision
                && context.task_id == prepared.context.task_id
                && context.snapshot == prepared.context.snapshot
                && context.overrides == prepared.context.overrides
                && context.task_overrides == prepared.context.task_overrides
                && previous.workspace == prepared.workspace
                && previous.shell == prepared.shell,
            "initial scan cannot replace an admitted check attempt"
        );
        prepared.id = previous.id.clone();
        prepared.started_at_ms = previous.started_at_ms;
        prepared.lifecycle = previous.lifecycle.clone();
        for (position, command) in prepared.commands.iter_mut().enumerate() {
            command.id = format!("{}:{position}", prepared.id);
        }
        Ok(prepared)
    }

    /// Capture the configured budget before a plan's first scan begins.
    pub(crate) fn plan_deadline(&self) -> Result<CheckDeadline> {
        self.execution_timeout().map(CheckDeadline::new)
    }

    /// Freezes declared inputs before review, authorization, or process admission.
    pub(crate) async fn resolve(&self, mut run: PreparedCheckRun) -> Result<PreparedCheckRun> {
        let mut commands = Vec::new();
        for mut check in std::mem::take(&mut run.commands) {
            let context = check.context.clone();
            if check.state != CheckState::Pending || context.invocation.is_some() {
                commands.push((check, context));
                continue;
            }
            let Some(operation) = &context.operation else {
                commands.push((check, context));
                continue;
            };
            match super::invocation::resolve(
                Path::new(&run.workspace),
                &context.directory,
                operation,
                &context.selection,
                &context.matched_files,
            ) {
                Ok(invocations) => {
                    ensure!(
                        !invocations.is_empty(),
                        "nonempty check selection resolved to no commands"
                    );
                    for invocation in invocations {
                        let mut expanded = check.clone();
                        if operation.args.is_some() {
                            expanded.command = invocation.display();
                        }
                        let mut context = context.clone();
                        if !invocation.files.is_empty()
                            && matches!(context.selection, CheckSelection::Files { .. })
                        {
                            context.matched_files = invocation.files.clone();
                            context.reason = format!("Changed: {}", invocation.files.join(", "));
                        }
                        context.invocation = Some(invocation);
                        commands.push((expanded, context));
                    }
                }
                Err(error) => {
                    let error = crate::HarnessError::from(error);
                    check.state = super::failure::classify(&error, CheckState::ConfigurationError);
                    check.error = Some(format!("{error:#}"));
                    commands.push((check, context));
                }
            }
        }
        for (position, (check, _)) in commands.iter_mut().enumerate() {
            check.id = format!("{}:{position}", run.id);
        }
        run.commands = commands
            .into_iter()
            .map(|(mut check, context)| {
                check.context = context;
                check
            })
            .collect();
        Ok(run)
    }

    /// Runs the same serial dependency-aware lifecycle for automatic gates and on-demand requests.
    pub(crate) async fn run(
        self: &Arc<Self>,
        run: PreparedCheckRun,
        sink: Option<SessionUpdateSink>,
        external_cancelled: Option<tokio::sync::watch::Receiver<bool>>,
        deadline: Option<CheckDeadline>,
    ) -> Result<CheckRun> {
        let (_, completed) = self
            .launch(run, sink, external_cancelled, None, deadline)
            .await?;
        completed
            .await
            .context("check worker did not report completion")?
    }

    /// Retain an accepted tool check before its workspace reservation can be acquired.
    pub(super) fn queue_tool(
        &self,
        run: &PreparedCheckRun,
        receipt: &[u8],
    ) -> Result<Arc<CheckCancellation>> {
        let resident = self.validate_owner(&run.owner)?;
        let mut pending = run.clone().into_record();
        pending.state = CheckState::Pending;
        pending
            .lifecycle
            .retain(|event| !matches!(event.kind, CheckEventKind::Started));
        let path = self.root.join(&run.id).join("record.json");
        std::fs::create_dir_all(path.parent().context("check record has no directory")?)?;
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        ensure!(!state.records.contains_key(&run.id), "duplicate check run");
        ensure!(
            run.owner
                .exchange_id()
                .is_none_or(|id| !state.stopped_exchanges.contains(id)),
            "check owner was stopped before admission"
        );
        if resident {
            crate::history::writer::HistoryWriter::lease_for(&self.data_root)?
                .admit_live_check(&pending, Some(receipt))?;
        } else if !persist_event_record(
            &self.data_root,
            &pending,
            Some(receipt),
            self.delivery_inbox.get().map(AsRef::as_ref),
        )? {
            write_record(&path, &pending)?;
        }
        if let Some(exchange_id) = pending.owner.exchange_id() {
            state
                .owed_checks
                .entry(exchange_id.to_owned())
                .or_default()
                .push(pending.id.clone());
        }
        state.record(Arc::new(pending));
        let cancellation = Arc::default();
        state.active.insert(
            run.id.clone(),
            ActiveCheck {
                cancellation: Arc::clone(&cancellation),
                tool_admitted: true,
                _uncollected: None,
            },
        );
        drop(state);
        self.changed.notify_waiters();
        Ok(cancellation)
    }

    /// Get whether an owned queued run must settle without launching.
    pub(super) fn queued_cancelled(&self, id: &str) -> bool {
        self.state
            .lock()
            .expect("check state lock poisoned")
            .active
            .get(id)
            .is_none_or(|active| active.cancellation.requested.load(Ordering::Acquire))
    }

    /// Persist and publish a queued check's outcome when it cannot start.
    pub(super) fn finish_queued(
        &self,
        run: PreparedCheckRun,
        sink: Option<&SessionUpdateSink>,
        error: Option<crate::error::HarnessError>,
    ) -> Result<()> {
        let mut run = run.into_record();
        run.state = if error.is_some() {
            CheckState::ExecutionError
        } else {
            CheckState::Interrupted
        };
        let completed_at = now_ms();
        run.completed_at_ms = Some(completed_at);
        let mut failure = error;
        let (kind, message) = match failure.as_ref() {
            Some(error) => (
                CheckEventKind::ExecutionError,
                format!("Check could not start: {error:#}"),
            ),
            None => (
                CheckEventKind::Interrupted,
                "Checks cancelled while queued".into(),
            ),
        };
        for command in &mut run.commands {
            if command.state == CheckState::Pending {
                command.state = run.state;
                command.completed_at_ms = Some(completed_at);
                command.error = Some(message.clone());
            }
        }
        run.lifecycle
            .retain(|event| !matches!(event.kind, CheckEventKind::Started));
        run.record(kind, None, message);
        let cancellation = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))
            .and_then(|state| {
                state
                    .active
                    .get(&run.id)
                    .map(|active| Arc::clone(&active.cancellation))
                    .context("queued check lost ownership before collection")
            });
        let cancellation = match cancellation {
            Ok(cancellation) => cancellation,
            Err(error) => {
                return Err(match failure {
                    Some(primary) => primary.with_secondary(error),
                    None => error,
                });
            }
        };
        let mut run = cancellation.collect(run);
        let saved = self.persist_collected_run(
            &self.root.join(&run.id).join("record.json"),
            &run,
            &cancellation,
            true,
        );
        if let Err(error) = &saved {
            run.state = CheckState::ExecutionError;
            run.record(
                CheckEventKind::ExecutionError,
                None,
                format!("Check history could not be saved: {error:#}"),
            );
        }
        if let Err(error) = saved {
            failure = Some(match failure {
                Some(primary) => primary.with_secondary(error),
                None => error,
            });
        }
        if let Err(error) = self.update(&Arc::new(run), sink) {
            failure = Some(match failure {
                Some(primary) => primary.with_secondary(error),
                None => error,
            });
        }
        match failure {
            Some(error) => Err(error),
            None => Ok(()),
        }
    }

    fn admit(
        &self,
        mut run: PreparedCheckRun,
        admission: Option<crate::session::receipts::ExecutionPermit>,
        deadline: Option<CheckDeadline>,
    ) -> Result<AdmittedCheckRun> {
        let resident = self.validate_owner(&run.owner)?;
        let deadline = match deadline {
            Some(deadline) => {
                ensure!(
                    run.planned_tests.is_some() || run.context.snapshot.explicit.is_some(),
                    "a captured deadline requires a planned check attempt"
                );
                deadline.check()?;
                Some(deadline)
            }
            None => run
                .planned_tests
                .as_ref()
                .map(|_| self.plan_deadline())
                .transpose()?,
        };
        let planned_inputs = run
            .planned_tests
            .as_ref()
            .map(|_| super::discovery::for_run(self, &run))
            .transpose()?;
        let purpose = if run.commands.iter().any(|command| {
            command.selected && command.context.purpose == super::CheckPurpose::Prepare
        }) {
            super::CheckPurpose::Prepare
        } else {
            super::CheckPurpose::Verify
        };
        let target = Path::new(&run.workspace);
        if target != self.workspace {
            ensure!(
                dunce::canonicalize(target)? == target,
                "check workspace changed before admission"
            );
        }
        let workspace =
            super::reservation::CheckReservation::acquire(&self.data_root, target, purpose)?;
        if purpose == super::CheckPurpose::Prepare {
            super::discovery::for_run(self, &run)?;
        } else if run.context.snapshot.explicit.is_some() {
            ensure!(
                super::load_effective(target, &self.data_root)? == run.context.snapshot,
                "check configuration changed before admission"
            );
        }
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        ensure!(
            run.owner
                .exchange_id()
                .is_none_or(|id| !state.stopped_exchanges.contains(id)),
            "check owner was stopped before admission"
        );
        let queued = state
            .records
            .get(&run.id)
            .is_some_and(|run| run.state == CheckState::Pending);
        ensure!(
            !state.active.contains_key(&run.id) || queued,
            "check run is already active: {}",
            run.id
        );
        ensure!(
            !state.task.contains_key(&run.id),
            "previous check run is still saving"
        );
        let cancelled = if queued {
            let active = state
                .active
                .get(&run.id)
                .context("queued check lost ownership")?;
            ensure!(
                !active.cancellation.is_retired(),
                "queued check was retired before launch"
            );
            if let Some(started) = run
                .lifecycle
                .iter_mut()
                .find(|event| matches!(event.kind, CheckEventKind::Started))
            {
                started.created_at_ms = now_ms();
            }
            Arc::clone(&active.cancellation)
        } else {
            Arc::default()
        };
        let initial = Arc::new(run.clone().into_record());
        if resident {
            let mut store = crate::history::writer::HistoryWriter::lease_for(&self.data_root)?;
            if queued {
                store.start_live_check(&initial)?;
            } else {
                store.admit_live_check(&initial, None)?;
            }
        } else {
            persist_event_record(
                &self.data_root,
                &initial,
                None,
                self.delivery_inbox.get().map(AsRef::as_ref),
            )?;
        }
        state.record(Arc::clone(&initial));
        state.active.insert(
            run.id.clone(),
            ActiveCheck {
                cancellation: Arc::clone(&cancelled),
                tool_admitted: queued,
                _uncollected: None,
            },
        );
        Ok(AdmittedCheckRun {
            run,
            initial,
            tool_admitted: queued,
            cancellation: cancelled,
            deadline,
            planned_inputs,
            _parent_permit: admission,
            _workspace: workspace,
        })
    }

    async fn run_admitted(
        self: &Arc<Self>,
        admitted: AdmittedCheckRun,
        ticket: Option<super::serial_group::Ticket>,
        sink: Option<SessionUpdateSink>,
        external_cancelled: Option<tokio::sync::watch::Receiver<bool>>,
    ) -> Result<CheckRun> {
        let AdmittedCheckRun {
            mut run,
            initial: _,
            tool_admitted,
            cancellation: cancelled,
            deadline,
            planned_inputs,
            _parent_permit,
            _workspace,
        } = admitted;
        let path = self.root.join(&run.id).join("record.json");
        let process_owner = _workspace.process_owner();
        let collection = CheckCollection::default();
        use futures_util::FutureExt;
        let result = std::panic::AssertUnwindSafe(self.run_inner(
            &mut run,
            CheckExecutionContext {
                ticket: ticket.as_ref(),
                sink: sink.as_ref(),
                deadline,
                planned_inputs: planned_inputs.as_ref(),
                processes: CheckProcessResources {
                    owner: &process_owner,
                    collection: &collection,
                },
            },
            &cancelled,
            external_cancelled.as_ref(),
            tool_admitted,
        ))
        .catch_unwind()
        .await
        .unwrap_or_else(|payload| {
            let cause = payload
                .downcast_ref::<String>()
                .map(String::as_str)
                .or_else(|| payload.downcast_ref::<&str>().copied())
                .unwrap_or("non-text panic payload");
            Err(crate::error::HarnessError::Rejected(format!(
                "check worker panicked: {cause}"
            )))
        });
        if !collection.confirm().await {
            let error = crate::error::HarnessError::Rejected(format!(
                "Check {} could not confirm process collection",
                run.id
            ));
            let retained = self.retain_uncollected(
                &run.id,
                UncollectedCheck {
                    _workspace,
                    _ticket: ticket,
                    _parent_permit,
                },
            );
            if let Some(sink) = sink.as_ref() {
                self.notification().error(
                    sink,
                    SessionUpdate::CheckFailure {
                        run_id: run.id.clone(),
                        error: error.to_string(),
                    },
                );
            }
            let error = match result {
                Err(primary) => primary.with_secondary(error),
                Ok(()) => error,
            };
            return Err(match retained {
                Err(secondary) => error.with_secondary(secondary),
                Ok(()) => error,
            });
        }
        if let Some(planned) = &mut run.planned_tests {
            planned.record_results(&run.commands);
        }
        if run.commands.iter().any(|command| {
            command.selected && command.context.purpose == super::CheckPurpose::Prepare
        }) {
            for command in &mut run.commands {
                if command.state == CheckState::Pending {
                    command.state = CheckState::Skipped;
                    command.error = Some(match &result {
                        Err(error) => format!("Not started: {error:#}"),
                        Ok(()) => "Not started: source-changing batch stopped".into(),
                    });
                }
            }
        }
        drop(_parent_permit);
        if let Err(error) = &result {
            run.state = super::failure::classify(error, CheckState::ExecutionError);
            for command in &mut run.commands {
                if command.state == CheckState::Running {
                    command.state = run.state;
                    command.completed_at_ms = Some(now_ms());
                    command.error = Some(format!("{error:#}"));
                } else if command.state == CheckState::Pending
                    && run.state != CheckState::Interrupted
                {
                    command.state = CheckState::Skipped;
                    command.error = Some(format!("Not started: {error:#}"));
                }
            }
            run.record(
                if run.state == CheckState::Failed {
                    CheckEventKind::Finished
                } else {
                    CheckEventKind::ExecutionError
                },
                None,
                format!("Check execution stopped: {error:#}"),
            );
        }
        if run.state == CheckState::Interrupted {
            for command in &mut run.commands {
                if matches!(command.state, CheckState::Pending | CheckState::Running) {
                    command.state = CheckState::Interrupted;
                    command.completed_at_ms = Some(now_ms());
                }
            }
        } else {
            run.cancelled_inputs = None;
        }
        run.completed_at_ms = Some(now_ms());
        // Save before publishing the terminal state, so the editor sees one terminal outcome
        // instead of a result that a failed save later replaces.
        let mut terminal = Arc::new(cancelled.collect(run.into_record()));
        let supervisor = Arc::clone(self);
        let collected = Arc::clone(&terminal);
        let saved = tokio::task::spawn_blocking(move || {
            supervisor.persist_collected_run(&path, &collected, &cancelled, tool_admitted)
        })
        .await
        .context("check result writer failed")
        .and_then(|result| result);
        match &saved {
            Ok(()) => _workspace.published()?,
            Err(error) => _workspace.unresolved(format!(
                "check {} history could not be saved: {error:#}",
                terminal.id
            ))?,
        }
        if let Err(error) = &saved {
            let failed = Arc::make_mut(&mut terminal);
            failed.state = CheckState::ExecutionError;
            failed.record(
                CheckEventKind::ExecutionError,
                None,
                format!("Check history could not be saved: {error:#}"),
            );
        }
        self.update(&terminal, sink.as_ref())?;
        saved?;
        // A deadline is a retained failed check, so the plan owner must receive its run.
        if let Err(error) = result
            && terminal.state != CheckState::Failed
        {
            return Err(error);
        }
        Ok(terminal.as_ref().clone())
    }

    fn retain_uncollected(&self, run_id: &str, resources: UncollectedCheck) -> Result<()> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        let run = state
            .active
            .get_mut(run_id)
            .context("uncollected check lost ownership")?;
        run._uncollected = Some(resources);
        Ok(())
    }

    /// Bind check delivery to the inbox of the admitting session owner.
    pub(crate) fn attach_delivery(
        &self,
        inbox: Arc<crate::history::pending_messages::PendingInbox>,
    ) {
        let _ = self.delivery_inbox.set(inbox);
    }

    fn persist_collected_run(
        &self,
        path: &Path,
        run: &CheckRun,
        cancellation: &CheckCancellation,
        tool_admitted: bool,
    ) -> Result<()> {
        let Some(exchange_id) = run.owner.exchange_id() else {
            return write_record(path, run);
        };
        let resident = self
            .presentation
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check presentation lock poisoned"))?
            .owns_live_exchange(exchange_id);
        let _state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        let writer = crate::history::writer::HistoryWriter::for_root(&self.data_root)?;
        writer.exclusive(|store| {
            // Stop holds the same state lock through commit and retirement.
            let pending = if cancellation.is_retired() {
                store.finish_retired_check(run)?;
                Vec::new()
            } else if resident {
                store.finish_live_check(run, tool_admitted)?
            } else {
                store
                    .event_check_write(run, None)?
                    .context("check has no saved exchange owner")?
            };
            if let Some(inbox) = self.delivery_inbox.get() {
                for message in pending {
                    inbox.publish(message);
                }
            }
            Ok(())
        })?
    }

    fn persist_check_finding(
        &self,
        ordinal: usize,
        run: &CheckRun,
        cancellation: &CheckCancellation,
    ) -> Result<()> {
        let _state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        let writer = crate::history::writer::HistoryWriter::for_root(&self.data_root)?;
        writer.exclusive(|store| {
            let pending =
                store.save_live_check_finding(ordinal, run, !cancellation.is_retired())?;
            if let (Some(message), Some(inbox)) = (pending, self.delivery_inbox.get()) {
                inbox.publish(message);
            }
            Ok(())
        })?
    }

    async fn run_inner(
        self: &Arc<Self>,
        run: &mut PreparedCheckRun,
        execution: CheckExecutionContext<'_>,
        cancelled: &Arc<CheckCancellation>,
        external_cancelled: Option<&tokio::sync::watch::Receiver<bool>>,
        tool_admitted: bool,
    ) -> Result<()> {
        let CheckExecutionContext {
            ticket: _,
            sink,
            deadline,
            planned_inputs,
            processes,
        } = execution;
        if let Some(deadline) = deadline {
            deadline.check()?;
        }
        if run.planned_tests.is_some() {
            super::planned::resolve_run(
                self,
                run,
                deadline.context("planned run deadline missing")?,
                planned_inputs.context("planned discovery inputs missing")?,
                cancelled,
                external_cancelled,
                processes,
            )
            .await?;
            if run.state == CheckState::Interrupted {
                return Ok(());
            }
            // Missing or ambiguous planned tests fail the gate after the run; they never stop
            // checks that do not depend on them. Only an attempt without one complete
            // resolution of its captured source starts nothing.
            if let Some(reason) = run
                .planned_tests
                .as_ref()
                .and_then(super::PlannedTestExecution::execution_blocker)
            {
                for command in &mut run.commands {
                    if command.state == CheckState::Pending {
                        command.state = CheckState::Skipped;
                        command.error = Some(format!("Not started: {reason}"));
                    }
                }
                run.state = CheckState::Failed;
                return Ok(());
            }
        }
        let applying = run.commands.iter().any(|command| {
            command.selected
                && command.context.purpose == super::CheckPurpose::Prepare
                && matches!(
                    command.context.category,
                    super::CheckCategory::Format | super::CheckCategory::Lint
                )
        });
        for index in 0..run.commands.len() {
            if let Some(inputs) = planned_inputs {
                super::planned::validate_inputs(self, run, inputs)?;
            }
            if let Some(deadline) = deadline {
                deadline.check()?;
            }
            if applying
                && let Some(previous) = run.commands[..index]
                    .iter()
                    .find(|command| command.selected && command.state != CheckState::Passed)
            {
                let reason = format!(
                    "Not started: earlier operation {} ended {:?}",
                    previous.context.definition_id, previous.state
                );
                for command in run.commands.iter_mut().skip(index) {
                    if command.state == CheckState::Pending {
                        command.state = CheckState::Skipped;
                        command.error = Some(reason.clone());
                    }
                }
                break;
            }
            if cancelled.requested.load(Ordering::Acquire)
                || external_cancelled.is_some_and(|value| *value.borrow())
            {
                run.interrupt();
                return Ok(());
            }
            let context = run.commands[index].context.clone();
            if run.commands[index].state == CheckState::Pending {
                for dependency in &context.depends_on {
                    let prerequisites: Vec<_> = run
                        .commands
                        .iter()
                        .filter(|check| &check.context.definition_id == dependency)
                        .collect();
                    ensure!(!prerequisites.is_empty(), "missing prerequisite command");
                    if let Some(prerequisite) = prerequisites
                        .iter()
                        .find(|check| check.state != CheckState::Passed)
                    {
                        run.commands[index].state =
                            if prerequisite.error.as_deref() == Some("Disabled for this task") {
                                CheckState::ConfigurationError
                            } else {
                                CheckState::Skipped
                            };
                        run.commands[index].error =
                            Some(format!("Prerequisite {dependency} did not pass"));
                        break;
                    }
                }
            }
            match run.commands[index].state {
                CheckState::Skipped
                | CheckState::ConfigurationError
                | CheckState::ExecutionError
                | CheckState::Blocked
                | CheckState::Stale
                | CheckState::Stopped => {
                    let kind = if run.commands[index].state == CheckState::Skipped {
                        CheckEventKind::CheckSkipped
                    } else if run.commands[index].state == CheckState::ConfigurationError {
                        CheckEventKind::ConfigurationError
                    } else {
                        CheckEventKind::CheckFinished
                    };
                    run.record(
                        kind,
                        Some(context.definition_id),
                        format!(
                            "{} · {:?}: {}",
                            context.name,
                            run.commands[index].state,
                            run.commands[index].error.as_deref().unwrap_or("")
                        ),
                    );
                    self.update_progress(run, sink)?;
                    continue;
                }
                CheckState::Passed | CheckState::Failed => continue,
                _ => {}
            }
            let preparing = context.purpose == super::CheckPurpose::Prepare;
            if applying {
                super::discovery::for_run(self, run)?;
            }
            if let Some(deadline) = deadline {
                deadline.check()?;
            }
            if let Some(inputs) = planned_inputs {
                super::planned::validate_inputs(self, run, inputs)?;
            }
            run.commands[index].state = CheckState::Running;
            run.commands[index].started_at_ms = Some(now_ms());
            run.commands[index].live_output = super::LiveCheckOutput::new();
            run.record(
                CheckEventKind::CheckStarted,
                Some(context.definition_id.clone()),
                format!("Check started · {}", context.name),
            );
            self.update_progress(run, sink)?;
            let execution_result = self
                .execute(
                    run,
                    index,
                    context.clone(),
                    execution,
                    cancelled,
                    external_cancelled,
                )
                .await;
            if !processes.collection.confirm().await {
                return execution_result;
            }
            if let Err(error) = &execution_result {
                run.commands[index].state = if cancelled.requested.load(Ordering::Acquire)
                    || external_cancelled.is_some_and(|value| *value.borrow())
                {
                    CheckState::Interrupted
                } else {
                    super::failure::classify(error, CheckState::ExecutionError)
                };
                run.commands[index].error = Some(format!("{error:#}"));
            }
            let command = &mut run.commands[index];
            // A tool invocation selects exactly one command. Freeze its outcome before
            // a failure can reach the caller while the final record is still saving.
            if tool_admitted && cancelled.finish_execution().is_some() {
                command.state = CheckState::Interrupted;
            }
            command.output_bytes = command.live_output.len();
            command.completed_at_ms = Some(now_ms());
            if tool_admitted
                && run.owner.exchange_id().is_some()
                && super::completion::has_reportable_failure(&run.commands[index])
            {
                let mut finding = run.clone().into_record();
                finding.commands = vec![finding.commands.swap_remove(index)];
                finding.lifecycle.clear();
                finding.state = CheckState::Failed;
                let supervisor = Arc::clone(self);
                let cancellation = Arc::clone(cancelled);
                tokio::task::spawn_blocking(move || {
                    supervisor.persist_check_finding(index, &finding, &cancellation)
                })
                .await
                .context("check finding writer failed")??;
            }
            if let Err(error) = execution_result
                && matches!(error.kind(), crate::error::HarnessError::CommandTimeout(_))
            {
                return Err(error);
            }
            if let Some(deadline) = deadline {
                deadline.check()?;
            }
            let check = &run.commands[index];
            let kind = if check.state == CheckState::ConfigurationError {
                CheckEventKind::ConfigurationError
            } else {
                CheckEventKind::CheckFinished
            };
            let text = format!(
                "Check finished · {} · {:?} · {}ms{}",
                context.name,
                check.state,
                check.elapsed_ms(0).unwrap_or(0),
                check
                    .error
                    .as_ref()
                    .map(|error| format!(" · {error}"))
                    .unwrap_or_default()
            );
            run.record(kind, Some(context.definition_id), text);
            self.update_progress(run, sink)?;
            if run.commands[index].state == CheckState::Interrupted {
                run.interrupt();
                return Ok(());
            }
            if preparing && run.commands[index].state != CheckState::Passed {
                for command in run.commands.iter_mut().skip(index + 1) {
                    if command.state == CheckState::Pending {
                        command.state = CheckState::Skipped;
                        command.error =
                            Some("Not started: an earlier source-changing operation failed".into());
                    }
                }
                break;
            }
        }
        if run.planned_tests.is_some() {
            super::planned::finish_run(
                self,
                run,
                planned_inputs.context("planned discovery inputs missing")?,
            )?;
        }
        if let Some(deadline) = deadline {
            deadline.check()?;
        }
        run.completed_at_ms = Some(now_ms());
        run.state = if run
            .commands
            .iter()
            .any(|check| check.state == CheckState::ExecutionError)
        {
            CheckState::ExecutionError
        } else if run
            .commands
            .iter()
            .any(|check| check.state == CheckState::Stopped)
        {
            CheckState::Stopped
        } else if run
            .commands
            .iter()
            .any(|check| check.state == CheckState::Stale)
        {
            CheckState::Stale
        } else if run
            .commands
            .iter()
            .any(|check| check.state == CheckState::ConfigurationError)
        {
            CheckState::ConfigurationError
        } else if run
            .commands
            .iter()
            .any(|check| check.state == CheckState::Blocked)
        {
            CheckState::Blocked
        } else if run
            .commands
            .iter()
            .any(|check| check.state == CheckState::Failed)
            || run
                .planned_tests
                .as_ref()
                .is_some_and(|planned| !planned.satisfied())
        {
            CheckState::Failed
        } else if run
            .commands
            .iter()
            .all(|check| check.state == CheckState::Skipped)
        {
            CheckState::Skipped
        } else {
            CheckState::Passed
        };
        run.record(
            CheckEventKind::Finished,
            None,
            format!("Checks · {} · {}ms", run.summary(), run.duration_ms()),
        );
        Ok(())
    }

    /// Capture the session's execution timeout before admitting or launching a check.
    fn execution_timeout(&self) -> Result<std::time::Duration> {
        Ok(crate::settings::SettingsStore::open(&self.data_root)?
            .get(&self.workspace.to_string_lossy(), &self.session_id, "")?
            .desired
            .tool_timeout
            .unwrap_or_default()
            .require_expiry()?
            .duration())
    }

    async fn execute(
        &self,
        run: &mut PreparedCheckRun,
        index: usize,
        context: super::model::CheckCommand,
        target: CheckExecutionContext<'_>,
        cancelled: &Arc<CheckCancellation>,
        external_cancelled: Option<&tokio::sync::watch::Receiver<bool>>,
    ) -> Result<()> {
        let CheckExecutionContext {
            ticket: _,
            sink,
            deadline,
            planned_inputs: _,
            processes: _,
        } = target;
        let workspace = Path::new(&run.workspace);
        let directory = workspace
            .join(super::config::relative_path(&context.directory)?)
            .canonicalize()
            .context("check working directory is unavailable")?;
        ensure!(
            directory.starts_with(workspace.canonicalize()?),
            "check directory escapes the project"
        );
        if matches!(context.selection, CheckSelection::Explicit { .. }) {
            return Box::pin(self.execute_explicit(
                run,
                index,
                context,
                &directory,
                target,
                cancelled,
                external_cancelled,
            ))
            .await;
        }
        let adapter = run
            .context
            .snapshot
            .config
            .definitions
            .iter()
            .find(|definition| definition.id == context.definition_id)
            .and_then(|definition| match &definition.runner {
                super::CheckRunner::Adapter(adapter) => Some(adapter.clone()),
                super::CheckRunner::Command(_) => None,
            });
        if let Some(adapter) = adapter {
            return self
                .execute_adapter(
                    run,
                    index,
                    context,
                    &directory,
                    adapter,
                    target,
                    cancelled,
                    external_cancelled,
                )
                .await;
        }
        let direct = context.invocation.as_ref().filter(|_| {
            context
                .operation
                .as_ref()
                .is_some_and(|operation| operation.args.is_some())
        });
        let mut command = if let Some(invocation) = direct {
            let mut command = crate::process::command(&invocation.program, &invocation.args);
            command.stdin(std::process::Stdio::null());
            command
        } else {
            let executable = run.executable.as_ref().ok_or_else(|| {
                super::failure::CheckFailure::classified(
                    CheckState::Blocked,
                    crate::error::HarnessError::Rejected(
                        "configured check shell is unavailable".to_owned(),
                    ),
                )
            })?;
            run.shell
                .command(executable, &run.commands[index].command, false)?
        };
        command
            .current_dir(&directory)
            .stdout(std::process::Stdio::piped())
            .stderr(std::process::Stdio::piped());
        let deadline = match deadline {
            Some(deadline) => deadline,
            None => CheckDeadline::new(self.execution_timeout()?),
        };
        deadline.check()?;
        let mut child = CheckChild::spawn_tracked(
            command,
            Some(target.processes.owner.clone()),
            Some(target.processes.collection),
        )
        .map_err(super::failure::CheckFailure::launch)
        .context("start configured check")?;
        let mut stdout = child.stdout.take().context("check stdout unavailable")?;
        let mut stderr = child.stderr.take().context("check stderr unavailable")?;
        let process_cancelled = Arc::clone(cancelled);
        let process_external = external_cancelled.cloned();
        let (stop, stopped) = tokio::sync::oneshot::channel();
        let worker = tokio::spawn(async move {
            let cancelled = async {
                tokio::select! {
                    _ = process_cancelled.wait(process_external) => {},
                    _ = stopped => {},
                }
            };
            tokio::select! {
                biased;
                _ = cancelled => {
                    Ok((child.terminate().await?, true))
                }
                status = child.wait_with_cleanup_on_root_exit() => Ok((status?, false)),
            }
        });
        let mut process = CheckProcess {
            worker,
            stop: Some(stop),
            collected: false,
        };
        let watchdog = forge_check_adapters::CheckWatchdog::new();
        let result = async {
            let mut stdout_buffer = [0u8; 8192];
            let mut stderr_buffer = [0u8; 8192];
            let mut stdout_done = false;
            let mut stderr_done = false;
            let mut status = None;
            let mut killed = false;
            let mut publication_deadline = None;
            while !stdout_done || !stderr_done || status.is_none() {
                tokio::select! {
                    result = stdout.read(&mut stdout_buffer), if !stdout_done => {
                        let bytes = result?; stdout_done = bytes == 0;
                        if bytes > 0 { watchdog.update(); run.commands[index].live_output.stdout(&stdout_buffer[..bytes], true);
                            run.commands[index].output_bytes += bytes as u64; append_preview(&mut run.commands[index].preview, &stdout_buffer[..bytes]);
                            publication_deadline.get_or_insert_with(|| tokio::time::Instant::now() + std::time::Duration::from_millis(250)); }
                    },
                    result = stderr.read(&mut stderr_buffer), if !stderr_done => {
                        let bytes = result?; stderr_done = bytes == 0;
                        if bytes > 0 { watchdog.update(); run.commands[index].live_output.stderr(&stderr_buffer[..bytes]);
                            run.commands[index].output_bytes += bytes as u64; append_preview(&mut run.commands[index].preview, &stderr_buffer[..bytes]);
                            publication_deadline.get_or_insert_with(|| tokio::time::Instant::now() + std::time::Duration::from_millis(250)); }
                    },
                    result = process.wait(), if status.is_none() => {
                        let (completed, interrupted) = result?;
                        status = Some(completed);
                        killed = interrupted;
                    },
                    _ = async {
                        match publication_deadline {
                            Some(deadline) => tokio::time::sleep_until(deadline).await,
                            None => std::future::pending::<()>().await,
                        }
                    } => {
                        publication_deadline = None;
                                    self.update_progress(run, sink)?;
                    },
                }
            }
            let status = status.context("check process status missing")?;
            let command = &mut run.commands[index];
            command.exit_code = status.code();
            command.state = if killed {
                CheckState::Interrupted
            } else if status.success() {
                CheckState::Passed
            } else {
                CheckState::Failed
            };
            command.context = context;
            if !killed && status.success() {
                command.context.resolved = Some(command.context.selection.clone());
            }
            Ok(())
        };
        let result = tokio::select! {
            biased;
            () = watchdog.expired() => Err(super::failure::CheckFailure::classified(
                CheckState::Failed, super::adapter::AdapterError::InactivityTimeout,
            )),
            result = result => result,
            () = tokio::time::sleep_until(deadline.instant()) => {
                let timeout = CommandTimeout(deadline.timeout);
                Err(if target.deadline.is_some() {
                    super::failure::CheckFailure::classified(CheckState::Failed, timeout)
                } else {
                    timeout.into()
                })
            },
        };
        if result.is_err() {
            process.stop().await?;
        }
        result
    }

    /// Run either explicit backend through the same process, output, and progress contract.
    #[allow(clippy::too_many_arguments)]
    async fn execute_explicit(
        &self,
        run: &mut PreparedCheckRun,
        index: usize,
        mut command: super::model::CheckCommand,
        directory: &Path,
        target: CheckExecutionContext<'_>,
        cancelled: &Arc<CheckCancellation>,
        external_cancelled: Option<&tokio::sync::watch::Receiver<bool>>,
    ) -> Result<()> {
        use super::adapter::{
            AdapterContext, AdapterError, AdapterProcesses, AdapterResult, CategoryAdapter,
            RustNextestAdapter, RustNextestOptions, VitestAdapter,
        };
        use super::explicit::Builtin;
        use super::explicit::execute::{
            BuiltinAdapter, BuiltinRunner, CheckAdapter, CommandAdapter, DiagnosticCheck,
            ExecutionContext, FormatCheck, Outcome, execute_with_before,
        };
        let CheckSelection::Explicit { invocation } = &command.selection else {
            crate::error::bail!("explicit execution requires an explicit invocation");
        };
        let definition = run
            .context
            .snapshot
            .explicit
            .as_ref()
            .and_then(|definitions| {
                definitions
                    .iter()
                    .find(|definition| definition.name() == invocation.check)
            })
            .context("admitted definition is missing")?;
        let backend: Box<dyn CheckAdapter + '_> = match command.invocation.as_ref() {
            Some(argv) => Box::new(CommandAdapter(definition, argv)),
            None if command.operation.is_some() => {
                crate::error::bail!("command arguments were not resolved")
            }
            None => match definition.builtin().context("missing builtin adapter")? {
                Builtin::RustNextest => Box::new(BuiltinAdapter(
                    definition,
                    BuiltinRunner::Nextest(RustNextestAdapter::new(RustNextestOptions {
                        locked: true,
                        ..RustNextestOptions::default()
                    })?),
                )),
                Builtin::Vitest => Box::new(BuiltinAdapter(
                    definition,
                    BuiltinRunner::Vitest(VitestAdapter),
                )),
                Builtin::RustBuild
                | Builtin::RustCheck
                | Builtin::RustClippy
                | Builtin::RustFormat => {
                    let config = definition.cargo_config(&invocation.select)?;
                    match forge_check_adapters::build(&config, command.category)? {
                        CategoryAdapter::Diagnostics(adapter) => {
                            Box::new(DiagnosticCheck(definition, adapter))
                        }
                        CategoryAdapter::Format(adapter) => {
                            Box::new(FormatCheck(definition, adapter))
                        }
                        CategoryAdapter::Test(_) => {
                            crate::error::bail!("unexpected test adapter for {}", definition.name())
                        }
                    }
                }
            },
        };
        backend.definition().validate_invocation(invocation)?;
        let deadline = match target.deadline {
            Some(deadline) => deadline,
            None => CheckDeadline::new(self.execution_timeout()?),
        };
        let (stop, stopped) = tokio::sync::watch::channel(false);
        let (progress_sink, mut progress) = tokio::sync::watch::channel(None);
        let (setup_sink, mut setup) = tokio::sync::watch::channel(None);
        let scratch = tempfile::tempdir().context("create check adapter scratch directory")?;
        let processes = AdapterProcesses::new(stopped, deadline.instant())
            .bind_output(run.commands[index].live_output.clone())
            .owner_bind(Some(target.processes.owner.clone()))
            .collection_bind(target.processes.collection.clone());
        let workspace = dunce::canonicalize(&run.workspace)?;
        let context = ExecutionContext {
            ticket: target.ticket,
            executor: self.executor.as_ref(),
            adapter: AdapterContext {
                workspace: &workspace,
                directory,
                processes: &processes,
                scratch: scratch.path(),
            },
            progress: &progress_sink,
            setup: &setup_sink,
        };
        let (outcome, inactive) = {
            let execution = execute_with_before(backend.as_ref(), &context, invocation);
            tokio::pin!(execution);
            let mut interrupted = false;
            let mut inactive = false;
            loop {
                tokio::select! {
                    result = &mut execution => break (result, inactive),
                    _ = cancelled.wait(external_cancelled.cloned()), if !interrupted => {
                        interrupted = true;
                        stop.send_replace(true);
                    }
                    () = processes.watchdog().expired(), if !interrupted => {
                        interrupted = true;
                        inactive = true;
                        stop.send_replace(true);
                    }
                    update = setup.changed() => {
                        if update.is_ok() {
                            run.commands[index].preview = setup.borrow_and_update().clone().unwrap_or_default();
                            if let Err(error) = self.update_progress(run, target.sink) {
                                stop.send_replace(true);
                                let settled = execution.as_mut().await;
                                return Err(match settled {
                                    Err(secondary) => error.with_secondary(crate::HarnessError::from(secondary)),
                                    Ok(_) => error,
                                });
                            }
                        }
                    }
                    update = progress.changed() => {
                        if update.is_ok() {
                            let progress = progress.borrow_and_update().clone();
                            processes.watchdog().update();
                            if let Some(progress) = progress
                                && record_progress(&mut run.commands[index].adapter_progress, progress)
                                && let Err(error) = self.update_progress(run, target.sink)
                            {
                                stop.send_replace(true);
                                let settled = execution.as_mut().await;
                                return Err(match settled {
                                    Err(secondary) => error.with_secondary(secondary),
                                    Ok(_) => error,
                                });
                            }
                        }
                    }
                }
            }
        };
        drop(backend);
        let check = &mut run.commands[index];
        check.preview = setup.borrow().clone().unwrap_or_default();
        check.adapter_progress = progress.borrow().clone();
        let result = outcome?;
        use forge_protocol::checks::ProcessOutcome;
        command.outcome = match &result.outcome {
            Outcome::Exited(exit) => exit.code.map(|code| ProcessOutcome::Exited { code }),
            Outcome::Terminated => Some(ProcessOutcome::Terminated),
            Outcome::LaunchFailed(message) => Some(ProcessOutcome::LaunchFailed {
                message: message.clone(),
            }),
            Outcome::TimedOut => Some(ProcessOutcome::TimedOut),
            Outcome::Cancelled if inactive => Some(ProcessOutcome::TimedOut),
            Outcome::Cancelled => Some(ProcessOutcome::Cancelled),
            Outcome::RunnerFailed(AdapterError::Command { code, .. }) => {
                code.map(|code| ProcessOutcome::Exited { code })
            }
            Outcome::RunnerFailed(_) => None,
        };
        match result.outcome {
            Outcome::Exited(exit) => {
                check.exit_code = exit.code;
                check.state = if exit.success {
                    CheckState::Passed
                } else {
                    CheckState::Failed
                };
                if let Some(AdapterResult::Diagnostics(report)) = &result.report {
                    check.state = report.state();
                    check.error = report
                        .protocol_error
                        .clone()
                        .or_else(|| report.error.clone());
                }
                if let Some(AdapterResult::Format(report)) = &result.report {
                    check.state = report.state();
                    check.error = report
                        .protocol_error
                        .clone()
                        .or_else(|| report.error.clone());
                }
                if let Some(AdapterResult::Tests(report)) = &result.report {
                    check.state = report.state();
                    check.error = report
                        .error
                        .clone()
                        .or_else(|| report.protocol_error.clone())
                        .or_else(|| {
                            (!report.not_found.is_empty())
                                .then(|| "requested test item was not found".into())
                        })
                        .or_else(|| {
                            report
                                .cases
                                .is_empty()
                                .then(|| "the selection matched no tests".into())
                        });
                }
            }
            Outcome::LaunchFailed(error) => {
                check.state = CheckState::Blocked;
                check.error = Some(error);
            }
            Outcome::Terminated => {
                check.state = CheckState::Failed;
                check.error = Some("check process terminated without an exit code".into());
            }
            Outcome::TimedOut => {
                check.state = CheckState::Failed;
                check.error = Some(AdapterError::Timeout.to_string());
            }
            Outcome::Cancelled if inactive => {
                check.state = CheckState::Failed;
                check.error = Some(AdapterError::InactivityTimeout.to_string());
            }
            Outcome::Cancelled => check.state = CheckState::Interrupted,
            Outcome::RunnerFailed(error) => {
                if let AdapterError::Command { code, .. } = &error {
                    check.exit_code = *code;
                }
                let error: crate::error::HarnessError = error.into();
                check.state = super::failure::classify(&error, CheckState::Failed);
                check.error = Some(format!("{error:#}"));
            }
        }
        if check.state == CheckState::Passed {
            command.resolved = Some(command.selection.clone());
        }
        check.context = command;
        check.result = result.report;
        Ok(())
    }

    /// Execute an adapter with the command's cancellation, deadline, and publication ownership.
    #[allow(clippy::too_many_arguments)]
    async fn execute_adapter(
        &self,
        run: &mut PreparedCheckRun,
        index: usize,
        mut context: super::model::CheckCommand,
        directory: &Path,
        config: super::adapter::AdapterConfig,
        target: CheckExecutionContext<'_>,
        cancelled: &Arc<CheckCancellation>,
        external_cancelled: Option<&tokio::sync::watch::Receiver<bool>>,
    ) -> Result<()> {
        use super::adapter::{
            AdapterContext, AdapterError, AdapterProcesses, AdapterProgress, AdapterResult,
            CategoryAdapter,
        };
        let adapter = forge_check_adapters::build(&config, context.category)?;
        let deadline = match target.deadline {
            Some(deadline) => deadline,
            None => CheckDeadline::new(self.execution_timeout()?),
        };
        deadline.check()?;
        let (stop, receiver) = tokio::sync::watch::channel(false);
        let scratch = tempfile::tempdir().context("create check adapter scratch directory")?;
        let processes = AdapterProcesses::new(receiver, deadline.instant())
            .bind_output(run.commands[index].live_output.clone())
            .owner_bind(Some(target.processes.owner.clone()))
            .collection_bind(target.processes.collection.clone());
        let workspace = Path::new(&run.workspace).canonicalize()?;
        let adapter_context = AdapterContext {
            workspace: &workspace,
            directory,
            processes: &processes,
            scratch: scratch.path(),
        };
        match adapter {
            CategoryAdapter::Test(adapter) => {
                let resolved = match &context.selection {
                    CheckSelection::All => Ok(super::adapter::TestSelection::default()),
                    CheckSelection::Tests { tests } => Ok(tests.clone()),
                    CheckSelection::Explicit { invocation } => {
                        invocation.select.nextest_selection()
                    }
                    CheckSelection::Files { .. }
                    | CheckSelection::Paths { .. }
                    | CheckSelection::Inputs { .. } => Err(AdapterError::Selection(
                        "test adapter requires test IDs, affected paths, or all".into(),
                    )),
                };
                let selection = resolved.as_ref().cloned().unwrap_or_default();
                let mut events = super::adapter::events::TestEventSink::new(
                    selection.clone(),
                    &scratch.path().join("cases"),
                )?;
                let mut progress = events.progress_subscribe();
                let outcome = if let Err(error) = resolved {
                    Err(error)
                } else {
                    let operation = adapter.run(&adapter_context, &selection, &mut events);
                    let operation = processes.watchdog().supervise(operation, &stop);
                    tokio::pin!(operation);
                    let mut interrupted = false;
                    loop {
                        tokio::select! {
                            result = &mut operation => break result,
                            _ = cancelled.wait(external_cancelled.cloned()), if !interrupted => {
                                interrupted = true;
                                stop.send_replace(true);
                            }
                            changed = progress.changed() => {
                                if changed.is_ok() {
                                    let progress = progress.borrow_and_update().clone();
                                    processes.watchdog().update();
                                    if record_progress(&mut run.commands[index].adapter_progress, AdapterProgress::Tests(progress))
                                        && let Err(error) = self.update_progress(run, target.sink)
                                    {
                                        stop.send_replace(true);
                                        let settled = operation.as_mut().await;
                                        return Err(match settled {
                                            Err(secondary) => error.with_secondary(crate::HarnessError::from(secondary)),
                                            Ok(_) => error,
                                        });
                                    }
                                }
                            }
                        }
                    }
                };
                let interrupted = matches!(outcome, Err(AdapterError::Cancelled));
                let exit = match outcome {
                    Ok(exit) => Some(exit),
                    Err(error) => {
                        events.failure(&error);
                        None
                    }
                };
                run.commands[index].adapter_progress =
                    Some(super::adapter::AdapterProgress::Tests(events.progress()));
                let result = events.finish(exit, interrupted);
                run.commands[index].state = result.state();
                run.commands[index].exit_code = result.exit;
                run.commands[index].error = result
                    .protocol_error
                    .clone()
                    .or_else(|| result.error.clone())
                    .or_else(|| {
                        (!result.not_found.is_empty())
                            .then(|| "requested test items were not found".into())
                    })
                    .or_else(|| {
                        (result.cases.is_empty()).then(|| "the selection matched no tests".into())
                    });
                if run.commands[index].state == CheckState::Passed {
                    context.resolved = Some(CheckSelection::Tests { tests: selection });
                }
                run.commands[index].context = context;
                run.commands[index].result = Some(super::adapter::AdapterResult::Tests(result));
            }
            CategoryAdapter::Diagnostics(adapter) => {
                let mut selection = match &context.selection {
                    CheckSelection::All => super::adapter::PathSelection::default(),
                    CheckSelection::Files { files } => super::adapter::PathSelection {
                        paths: files.clone(),
                    },
                    CheckSelection::Paths { paths } => paths.clone(),
                    CheckSelection::Tests { .. }
                    | CheckSelection::Inputs { .. }
                    | CheckSelection::Explicit { .. } => {
                        crate::error::bail!("diagnostic adapter requires paths or all")
                    }
                };
                selection.normalize()?;
                let mut events = super::adapter::events::DiagnosticSink::new(
                    adapter.category(),
                    selection.clone(),
                )?;
                let mut progress = events.progress_subscribe();
                let outcome = {
                    let operation = async {
                        match context.purpose {
                            super::CheckPurpose::Verify => {
                                adapter.run(&adapter_context, &selection, &mut events).await
                            }
                            super::CheckPurpose::Prepare => {
                                adapter.fix(&adapter_context, &selection, &mut events).await
                            }
                        }
                    };
                    let operation = processes.watchdog().supervise(operation, &stop);
                    tokio::pin!(operation);
                    let mut interrupted = false;
                    loop {
                        tokio::select! {
                            result = &mut operation => break result,
                            _ = cancelled.wait(external_cancelled.cloned()), if !interrupted => {
                                interrupted = true;
                                stop.send_replace(true);
                            }
                            changed = progress.changed() => {
                                if changed.is_ok() {
                                    let progress = AdapterProgress::Diagnostics(progress.borrow_and_update().clone());
                                    processes.watchdog().update();
                                    if record_progress(&mut run.commands[index].adapter_progress, progress)
                                        && let Err(error) = self.update_progress(run, target.sink)
                                    {
                                        stop.send_replace(true);
                                        let settled = operation.as_mut().await;
                                        return Err(match settled {
                                            Err(secondary) => error.with_secondary(secondary),
                                            Ok(_) => error,
                                        });
                                    }
                                }
                            }
                        }
                    }
                };
                let (progress, result) =
                    super::explicit::execute::finish_diagnostics(events, &outcome);
                run.commands[index].adapter_progress = Some(progress);
                run.commands[index].state = result.state();
                run.commands[index].exit_code = result.exit;
                run.commands[index].error = result
                    .protocol_error
                    .clone()
                    .or_else(|| result.error.clone())
                    .or_else(|| {
                        result.unsupported.then(|| match context.purpose {
                            super::CheckPurpose::Prepare => {
                                "this check's adapter has no fix operation".into()
                            }
                            super::CheckPurpose::Verify => {
                                "this check's adapter does not support the requested operation"
                                    .into()
                            }
                        })
                    });
                if run.commands[index].state == CheckState::Passed {
                    context.resolved = Some(CheckSelection::Paths { paths: selection });
                }
                run.commands[index].context = context;
                run.commands[index].result = Some(AdapterResult::Diagnostics(result));
            }
            CategoryAdapter::Format(adapter) => {
                let mut selection = match &context.selection {
                    CheckSelection::All => super::adapter::PathSelection::default(),
                    CheckSelection::Files { files } => super::adapter::PathSelection {
                        paths: files.clone(),
                    },
                    CheckSelection::Paths { paths } => paths.clone(),
                    CheckSelection::Tests { .. }
                    | CheckSelection::Inputs { .. }
                    | CheckSelection::Explicit { .. } => {
                        crate::error::bail!("format adapter requires paths or all")
                    }
                };
                selection.normalize()?;
                let mut events = super::adapter::events::FormatSink::new(
                    match context.purpose {
                        super::CheckPurpose::Verify => {
                            super::adapter::events::FormatOperation::Check
                        }
                        super::CheckPurpose::Prepare => {
                            super::adapter::events::FormatOperation::Apply
                        }
                    },
                    selection.clone(),
                )?;
                let mut progress = events.progress_subscribe();
                let outcome = {
                    let operation = async {
                        match context.purpose {
                            super::CheckPurpose::Verify => {
                                adapter
                                    .check(&adapter_context, &selection, &mut events)
                                    .await
                            }
                            super::CheckPurpose::Prepare => {
                                adapter
                                    .apply(&adapter_context, &selection, &mut events)
                                    .await
                            }
                        }
                    };
                    let operation = processes.watchdog().supervise(operation, &stop);
                    tokio::pin!(operation);
                    let mut interrupted = false;
                    loop {
                        tokio::select! {
                            result = &mut operation => break result,
                            _ = cancelled.wait(external_cancelled.cloned()), if !interrupted => {
                                interrupted = true;
                                stop.send_replace(true);
                            }
                            changed = progress.changed() => {
                                if changed.is_ok() {
                                    run.commands[index].adapter_progress = Some(AdapterProgress::Format(progress.borrow_and_update().clone()));
                                    processes.watchdog().update();
                                    if let Err(error) = self.update_progress(run, target.sink) {
                                        stop.send_replace(true);
                                        let settled = operation.as_mut().await;
                                        return Err(match settled {
                                            Err(secondary) => error.with_secondary(secondary),
                                            Ok(_) => error,
                                        });
                                    }
                                }
                            }
                        }
                    }
                };
                let interrupted = matches!(outcome, Err(AdapterError::Cancelled));
                let exit = match outcome {
                    Ok(exit) => Some(exit),
                    Err(error) => {
                        events.failure(&error);
                        None
                    }
                };
                run.commands[index].adapter_progress =
                    Some(AdapterProgress::Format(events.progress()));
                let result = events.finish(exit, interrupted);
                run.commands[index].state = result.state();
                run.commands[index].exit_code = result.exit;
                run.commands[index].error = result
                    .protocol_error
                    .clone()
                    .or_else(|| result.error.clone())
                    .or_else(|| {
                        result.unsupported.then(|| match context.purpose {
                            super::CheckPurpose::Prepare => {
                                "this check's adapter has no fix operation".into()
                            }
                            super::CheckPurpose::Verify => {
                                "this check's adapter does not support the requested operation"
                                    .into()
                            }
                        })
                    });
                if run.commands[index].state == CheckState::Passed {
                    context.resolved = Some(CheckSelection::Paths { paths: selection });
                }
                run.commands[index].context = context;
                run.commands[index].result = Some(AdapterResult::Format(result));
            }
        }
        Ok(())
    }

    /// Persists a completed external update before publishing its live state.
    pub(crate) async fn publish(
        &self,
        run: &CheckRun,
        sink: Option<&SessionUpdateSink>,
    ) -> Result<()> {
        self.validate_owner(&run.owner)?;
        if let Some(previous) = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?
            .records
            .get(&run.id)
        {
            ensure!(previous.owner == run.owner, "check ownership cannot change");
        }
        let path = self.root.join(&run.id).join("record.json");
        let record = Arc::new(run.clone());
        let pending = Arc::clone(&record);
        let root = self.data_root.clone();
        let delivery = self.delivery_inbox.get().cloned();
        tokio::task::spawn_blocking(move || {
            persist_record(&root, &path, &pending, delivery.as_deref())
        })
        .await
        .context("check persistence worker failed")??;
        self.update(&record, sink)
    }

    /// Persist a short check-record commit while the captured task authority remains current.
    pub(crate) fn publish_with_authority(
        &self,
        run: &CheckRun,
        sink: Option<&SessionUpdateSink>,
        authority: &crate::session::tasks::TaskAuthority,
    ) -> Result<()> {
        authority.commit(|| {
            self.validate_owner(&run.owner)?;
            if let Some(previous) = self
                .state
                .lock()
                .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?
                .records
                .get(&run.id)
            {
                ensure!(previous.owner == run.owner, "check ownership cannot change");
            }
            let path = self.root.join(&run.id).join("record.json");
            persist_record(
                &self.data_root,
                &path,
                run,
                self.delivery_inbox.get().map(AsRef::as_ref),
            )?;
            self.update(&Arc::new(run.clone()), sink)
        })
    }

    fn update_progress(
        &self,
        run: &PreparedCheckRun,
        sink: Option<&SessionUpdateSink>,
    ) -> Result<()> {
        let run = Arc::new(run.clone().into_record());
        self.update(&run, sink)
    }

    fn update(&self, run: &Arc<CheckRun>, sink: Option<&SessionUpdateSink>) -> Result<()> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        if run.state == CheckState::Running
            && state.records.get(&run.id).is_some_and(|previous| {
                previous.state != CheckState::Running
                    && previous.lifecycle.len() >= run.lifecycle.len()
            })
        {
            return Ok(());
        }
        state.record(Arc::clone(run));
        if run.state == CheckState::Running
            && state
                .active
                .get(&run.id)
                .is_some_and(|active| active.cancellation.is_retired())
        {
            drop(state);
            self.changed.notify_waiters();
            return Ok(());
        }
        if run.state != CheckState::Running {
            state.active.remove(&run.id);
        }
        let error = run
            .lifecycle
            .last()
            .filter(|event| {
                matches!(
                    event.kind,
                    CheckEventKind::ConfigurationError | CheckEventKind::ExecutionError
                )
            })
            .filter(|event| state.notified.insert(event.id.clone()))
            .cloned();
        // Queue under the check state lock so concurrent workers keep projection order.
        if let (Some(error), Some(sink)) = (error, sink) {
            self.notification().error(
                sink,
                SessionUpdate::CheckFailure {
                    run_id: run.id.clone(),
                    error: error.text,
                },
            );
        }
        match self.progress_patch(run, state.check_status()) {
            Ok(patch) => self.publish_progress(sink, patch),
            Err(error) => {
                tracing::warn!(run_id = run.id, %error, "check progress could not be projected");
            }
        }
        drop(state);
        self.changed.notify_waiters();
        Ok(())
    }

    fn progress_patch(
        &self,
        run: &Arc<CheckRun>,
        activity: Option<super::CheckStatus>,
    ) -> Result<crate::session::updates::stream::TimelinePatch> {
        let mut presentation = self.presentation.lock().map_err(|_| {
            crate::error::HarnessError::Poisoned("check presentation lock poisoned")
        })?;
        if run.completed_at_ms.is_some() && run.owner.exchange_id().is_some() {
            presentation.remember_check_output(run);
        }
        let needs_saved_owner = run.state != CheckState::Running
            && run
                .owner
                .exchange_id()
                .is_some_and(|id| !presentation.owns_live_exchange(id))
            && crate::history::state::database(&self.data_root).exists();
        if needs_saved_owner {
            let store = crate::history::HistoryReader::current(&self.data_root)?;
            return presentation.update_committed_checks(&store, run, activity);
        }
        presentation.update_checks(run, activity)
    }

    /// Project the owner's waiting selections under the same lock as running checks.
    pub(super) fn update_queue(
        &self,
        queued: Vec<super::CheckActivity>,
        sink: &SessionUpdateSink,
    ) -> Result<()> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        state.queued = queued;
        let patch = self
            .presentation
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check presentation lock poisoned"))?
            .update_check_queue(state.check_status())?;
        self.publish_progress(Some(sink), patch);
        Ok(())
    }

    fn publish_progress(
        &self,
        sink: Option<&SessionUpdateSink>,
        patch: crate::session::updates::stream::TimelinePatch,
    ) {
        if !patch.is_empty() && (self.owner.get().is_some() || sink.is_some()) {
            self.notification().publish(sink, patch.into_change());
        }
    }

    fn notification(&self) -> &CheckNotification {
        self.notification.get_or_init(|| {
            CheckNotification::new(
                self.session_id.clone(),
                self.owner.get().map(|owner| owner.publications.clone()),
            )
        })
    }

    /// Install check admission and the shared visual publication route together.
    pub(crate) fn install_owner(
        &self,
        sender: super::owner::CheckOwnerSender,
        publications: Arc<SessionPublications>,
    ) -> Result<()> {
        self.owner
            .set(CheckOwner {
                sender,
                publications,
            })
            .map_err(|_| {
                crate::error::HarnessError::Rejected("check owner already installed".to_owned())
            })
    }

    /// Get the installed owner route without allowing unowned check admission.
    pub(crate) fn owner_sender(&self) -> Result<super::owner::CheckOwnerSender> {
        self.owner
            .get()
            .map(|owner| owner.sender.clone())
            .context("check owner is unavailable")
    }

    /// Launch a queued tool check once its repository access is available.
    pub(super) fn launch_tool(
        self: &Arc<Self>,
        run: PreparedCheckRun,
        sink: Option<SessionUpdateSink>,
        external_cancelled: tokio::sync::watch::Receiver<bool>,
        ticket: Option<super::serial_group::Ticket>,
    ) -> Result<(String, tokio::sync::oneshot::Receiver<Result<CheckRun>>)> {
        self.admit_and_launch(run, sink, Some(external_cancelled), None, None, ticket)
    }

    async fn launch(
        self: &Arc<Self>,
        run: PreparedCheckRun,
        sink: Option<SessionUpdateSink>,
        external_cancelled: Option<tokio::sync::watch::Receiver<bool>>,
        admission: Option<crate::session::receipts::ExecutionPermit>,
        deadline: Option<CheckDeadline>,
    ) -> Result<(String, tokio::sync::oneshot::Receiver<Result<CheckRun>>)> {
        let wake = Arc::new(tokio::sync::Notify::new());
        let ticket =
            super::serial_group::Ticket::register(Path::new(&run.workspace), &run, wake.clone());
        if let Some(ticket) = &ticket {
            let mut cancellation = external_cancelled.clone();
            while !ticket.ready() {
                tokio::select! {
                    _ = wake.notified() => {}
                    _ = async {
                        if let Some(receiver) = &mut cancellation
                            && receiver.wait_for(|value| *value).await.is_ok()
                        {
                            return;
                        }
                        std::future::pending::<()>().await;
                    } => crate::error::bail!("check cancelled while queued"),
                    _ = async {
                        if let Some(limit) = deadline {
                            tokio::time::sleep_until(limit.instant()).await;
                        } else {
                            std::future::pending::<()>().await;
                        }
                    } => deadline.expect("deadline elapsed").check()?,
                }
            }
        }
        let run = self.resolve(run).await?;
        self.admit_and_launch(run, sink, external_cancelled, admission, deadline, ticket)
    }

    fn admit_and_launch(
        self: &Arc<Self>,
        run: PreparedCheckRun,
        sink: Option<SessionUpdateSink>,
        external_cancelled: Option<tokio::sync::watch::Receiver<bool>>,
        admission: Option<crate::session::receipts::ExecutionPermit>,
        deadline: Option<CheckDeadline>,
        ticket: Option<super::serial_group::Ticket>,
    ) -> Result<(String, tokio::sync::oneshot::Receiver<Result<CheckRun>>)> {
        std::fs::create_dir_all(self.root.join(&run.id))?;
        let admitted = self.admit(run, admission, deadline)?;
        let id = admitted.run.id.clone();
        if let Err(error) = self.update(&admitted.initial, sink.as_ref()) {
            let cleanup = self
                .state
                .lock()
                .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))
                .map(|mut state| {
                    state.active.remove(&id);
                });
            return Err(match cleanup {
                Err(secondary) => error.with_secondary(secondary),
                Ok(()) => error,
            });
        }
        let supervisor = Arc::clone(self);
        let task_id = id.clone();
        let (completed, receiver) = tokio::sync::oneshot::channel();
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        state.task.retain(|_, task| !task.is_finished());
        let work = async move {
            let mut result = supervisor
                .run_admitted(admitted, ticket, sink, external_cancelled)
                .await;
            match supervisor.state.lock() {
                Ok(mut state) => {
                    state.task.remove(&task_id);
                }
                Err(_) => {
                    let error = crate::error::HarnessError::Poisoned("check state lock poisoned");
                    result = Err(match result {
                        Err(primary) => primary.with_secondary(error),
                        Ok(_) => error,
                    });
                }
            }
            let _ = completed.send(result);
        };
        let task = tokio::spawn(work);
        state.task.insert(id.clone(), task);
        Ok((id, receiver))
    }
}

/// Decode one current-format run record, or `None` for a record from another history version.
pub(super) fn saved_record(path: &Path, directory_name: &str) -> Result<Option<CheckRun>> {
    forge_history::check::history::decode_saved_record(
        &std::fs::read(path)?,
        CHECK_HISTORY_VERSION,
        directory_name,
    )
    .with_context(|| format!("decode check history {}", path.display()))
}

/// Atomically replaces one run record on a blocking persistence worker.
///
/// The replacement is synced before the rename, so a crash leaves either the previous record or
/// the complete new one, never a renamed file whose contents had not reached the disk.
pub(super) fn write_record(path: &Path, run: &CheckRun) -> Result<()> {
    if path.exists()
        && let Some(previous) = saved_record(path, &run.id)?
    {
        ensure!(previous.owner == run.owner, "check ownership cannot change");
    }
    std::fs::create_dir_all(path.parent().context("check history path has no parent")?)?;
    let temporary = path.with_extension("tmp");
    let encoded = crate::codec::to_vec(&SavedRecord {
        version: CHECK_HISTORY_VERSION,
        run,
    })?;
    let mut file = std::fs::File::create(&temporary)?;
    std::io::Write::write_all(&mut file, &encoded)?;
    file.sync_all()?;
    drop(file);
    std::fs::rename(temporary, path)?;
    Ok(())
}

fn persist_event_record(
    root: &Path,
    run: &CheckRun,
    tool_receipt: Option<&[u8]>,
    delivery: Option<&crate::history::pending_messages::PendingInbox>,
) -> Result<bool> {
    if run.owner.exchange_id().is_none() {
        return Ok(false);
    }
    let writer = crate::history::writer::HistoryWriter::for_root(root)?;
    writer.exclusive(|store| {
        let Some(pending) = store.event_check_write(run, tool_receipt)? else {
            return Ok(false);
        };
        if let Some(inbox) = delivery {
            for message in pending {
                inbox.publish(message);
            }
        }
        Ok(true)
    })?
}

fn persist_record(
    root: &Path,
    path: &Path,
    run: &CheckRun,
    delivery: Option<&crate::history::pending_messages::PendingInbox>,
) -> Result<()> {
    if !persist_event_record(root, run, None, delivery)? {
        write_record(path, run)?;
    }
    Ok(())
}

/// Update a command only when the adapter changed a displayed progress field.
fn record_progress(
    retained: &mut Option<super::adapter::AdapterProgress>,
    progress: super::adapter::AdapterProgress,
) -> bool {
    use super::adapter::AdapterProgress;
    let unchanged = match (retained.as_ref(), &progress) {
        (Some(AdapterProgress::Tests(previous)), AdapterProgress::Tests(current)) => {
            Arc::ptr_eq(previous, current)
        }
        (previous, current) => previous == Some(current),
    };
    if unchanged {
        return false;
    }
    *retained = Some(progress);
    true
}

fn append_preview(preview: &mut String, bytes: &[u8]) {
    preview.push_str(&String::from_utf8_lossy(bytes));
    let start = preview
        .match_indices('\n')
        .rev()
        .nth(4)
        .map_or(0, |(index, _)| index + 1);
    if start > 0 {
        preview.drain(..start);
    }
    if preview.len() > 8192 {
        let mut start = preview.len() - 8192;
        while !preview.is_char_boundary(start) {
            start += 1;
        }
        preview.drain(..start);
    }
}

pub(crate) use forge_exchange::checks::now_ms;

// Public supervisor runs launch real commands, so exercise progress publication in isolation.
#[cfg(test)]
mod tests {
    use super::record_progress;
    use crate::session::checks::adapter::{
        AdapterProgress,
        events::{DiagnosticProgress, TestPhase},
    };

    #[test]
    fn publishes_package_changes_without_repeating_identical_counts_and_package() {
        let checking = |package: &str| {
            AdapterProgress::Diagnostics(DiagnosticProgress {
                phase: Some(TestPhase::Check),
                message: Some(package.into()),
                targets_total: None,
                targets_finished: 0,
                errors: 0,
                warnings: 1,
            })
        };
        let mut retained = None;
        assert!(record_progress(&mut retained, checking("forge-checks")));
        assert!(!record_progress(&mut retained, checking("forge-checks")));
        assert!(record_progress(&mut retained, checking("forge-harness")));
        assert_eq!(retained, Some(checking("forge-harness")));
    }
}

#[cfg(test)]
pub(crate) mod test_support {
    use super::*;

    /// Admit an exchange-owned tool check and let the caller deliver its collected result.
    pub(crate) fn hold_tool_check(
        runner: Arc<CheckSupervisor>,
        exchange: &crate::session::Exchange,
        scope: &crate::session::provider::InvocationScope,
        run_id: &str,
    ) -> Result<impl FnOnce() -> Result<()> + use<>> {
        let snapshot = ConfigSnapshot {
            digest: "held-tool-check".into(),
            config: super::super::CheckConfig {
                version: 1,
                definitions: Vec::new(),
            },
            helper_digest: BTreeMap::new(),
            explicit: None,
        };
        let mut run = runner.prepare_plan(
            snapshot,
            CheckAdmission {
                owner: crate::session::updates::TimelineOwner::exchange(exchange),
                request: RunRequest::default(),
                overrides: BTreeMap::new(),
                task_overrides: Default::default(),
                inventory: super::super::ChangeInventory::Untracked,
                shell: crate::session::CheckShell::System,
                trigger: "Held tool check".into(),
                task_id: None,
                revision: 0,
            },
        )?;
        run.id = run_id.to_owned();
        let receipt = super::super::owner::admitted_receipt(scope, run_id)?;
        let cancellation = runner.queue_tool(&run, &receipt)?;
        Ok(move || {
            let mut result = run.into_record();
            result.state = CheckState::Passed;
            result.completed_at_ms = Some(result.started_at_ms.saturating_add(1));
            runner.persist_collected_run(
                &runner.root.join(&result.id).join("record.json"),
                &result,
                &cancellation,
                true,
            )?;
            runner.update(&Arc::new(result), None)
        })
    }
}
