use super::cancellation::CheckCancellation;
use super::model::{CheckCommand, CheckEventKind, CheckRunContext, LiveCheckRun};
use super::progress_publication::CheckProgressPublisher;
use super::run_history;
use super::tool_runs::CheckRequests;
use super::{CheckRun, CheckSelection, CheckState, CommandCheck, ConfigSnapshot};
use crate::error::{Context, Result, ensure};
use crate::{
    session::publication::SessionPublications,
    session::timeline::SessionTimeline,
    session::updates::{SessionUpdate, SessionUpdateSink},
};
use forge_exchange::checks::{now_ms, result::has_reportable_failure};
use forge_process::check::CheckCollection;
use std::{
    collections::{BTreeMap, BTreeSet},
    path::{Path, PathBuf},
    sync::{Arc, Mutex, OnceLock},
};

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
    processes: CheckProcessResources<'target>,
}

/// Keep process ownership and collection shared by a check's launchers.
#[derive(Clone, Copy)]
struct CheckProcessResources<'target> {
    process_owner: &'target Arc<dyn forge_process::process::ProcessOwner>,
    collection: &'target CheckCollection,
}

/// Owns project check admission, durable run history, and process cancellation for one session.
pub struct CheckSupervisor {
    executor: Arc<dyn super::CheckCommandExecutor>,
    pub(crate) session_id: String,
    pub(crate) data_root: PathBuf,
    pub(crate) workspace: PathBuf,
    pub(crate) root: PathBuf,
    timeline: Arc<Mutex<SessionTimeline>>,
    state: Mutex<CheckStateStore>,
    pending_inputs: Option<Arc<crate::history::pending_messages::PendingInputs>>,

    progress_publisher: OnceLock<CheckProgressPublisher>,
    routes: OnceLock<CheckRoutes>,
    changed: tokio::sync::Notify,
}

struct CheckRoutes {
    requests: CheckRequests,
    publications: Arc<SessionPublications>,
}

/// Check state and its matching timeline revision captured under one lock.
pub(crate) struct CheckSnapshot {
    /// Requested run history in start order, empty when omitted.
    pub history: Vec<CheckRun>,
    /// Running and queued checks captured together for the timeline.
    pub status: Option<super::CheckStatus>,
    /// Presentation revision corresponding to this check state.
    pub revision: u64,
}

#[derive(Default)]
struct CheckStateStore {
    records: BTreeMap<String, Arc<CheckRun>>,
    active: BTreeMap<String, ActiveCheck>,
    queued: Vec<super::CheckActivity>,
    workers: BTreeMap<String, tokio::task::JoinHandle<()>>,
    published_errors: BTreeSet<String>,
    stopped_runs: BTreeSet<String>,
    stopped_exchanges: BTreeSet<String>,
    owed_checks: BTreeMap<String, Vec<String>>,
}

struct ActiveCheck {
    cancellation: Arc<CheckCancellation>,
    _uncollected: Option<UncollectedCheck>,
}

struct UncollectedCheck {
    _workspace: super::reservation::CheckReservation,
    _ticket: Option<super::serial_group::Ticket>,
}

impl CheckStateStore {
    fn history(&self) -> Vec<CheckRun> {
        let mut records: Vec<_> = self.records.values().map(|run| run.as_ref().clone()).collect();
        records.sort_by_key(|run| run.started_at_ms);
        records
    }

    fn check_status(&self, queued: &[super::CheckActivity]) -> Option<super::CheckStatus> {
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
        // Execution can publish progress before the session loop updates the waiting queue.
        let queued: Vec<_> = queued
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
    run: LiveCheckRun,
    initial: Arc<CheckRun>,
    cancellation: Arc<CheckCancellation>,
    _workspace: super::reservation::CheckReservation,
}

impl CheckSupervisor {
    /// Get the timeline placement for session-level check records.
    pub(super) fn session_placement(&self) -> crate::session::timeline::TimelinePlacement {
        crate::session::timeline::TimelinePlacement::session(&self.session_id)
    }

    /// Capture the authorized timeline placement for an exchange check.
    pub(super) fn exchange_placement(
        &self,
        exchange_id: &str,
    ) -> Result<crate::session::timeline::TimelinePlacement> {
        crate::history::writer::HistoryWriter::lease_for(&self.data_root)?
            .capture_timeline_placement(&self.session_id, exchange_id)
    }

    /// Authorize the check destination and report whether it belongs to a live exchange.
    pub(super) fn validate_placement(
        &self,
        placement: &crate::session::timeline::TimelinePlacement,
    ) -> Result<bool> {
        ensure!(
            placement.session_id() == self.session_id,
            "check placement crosses sessions"
        );
        let live_exchange = self
            .timeline
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("session timeline lock poisoned"))?
            .validate_live_check_position(placement)?;
        if live_exchange {
            return Ok(true);
        }
        crate::history::writer::HistoryWriter::lease_for(&self.data_root)?
            .validate_timeline_placement(placement)?;
        Ok(false)
    }

    /// Open check history after the session owner has settled detached exchange work.
    pub fn open(
        scope: CheckSupervisorContext,
        timeline: Arc<Mutex<SessionTimeline>>,
        pending_inputs: Option<Arc<crate::history::pending_messages::PendingInputs>>,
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
        let (history, stopped) = run_history::load(&data_root, &root, &session_id)?;
        state.stopped_runs.extend(stopped);
        for mut run in history {
            ensure!(
                run.placement.session_id() == session_id,
                "saved check placement crosses sessions"
            );
            let path = root.join(&run.id).join("record.json");
            if run.completed_at_ms.is_none() && run.placement.exchange_id().is_none() {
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
                run_history::write_file(&path, &run)?;
            }
            state.record(Arc::new(run));
        }
        Ok(Arc::new(Self {
            executor,
            session_id,
            data_root,
            workspace,
            root,
            timeline,
            state: Mutex::new(state),
            pending_inputs,
            progress_publisher: OnceLock::new(),
            routes: OnceLock::new(),
            changed: Default::default(),
        }))
    }

    /// Lists persisted runs chronologically, including settled results from earlier hosts.
    pub fn history(&self) -> Result<Vec<CheckRun>> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        Ok(state.history())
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

    /// Capture check status at its matching timeline revision and collect history on request.
    pub(crate) fn snapshot(&self, include_history: bool) -> Result<CheckSnapshot> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        let revision = self
            .timeline
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("session timeline lock poisoned"))?
            .revision();
        Ok(CheckSnapshot {
            history: if include_history { state.history() } else { Vec::new() },
            status: state.check_status(&state.queued),
            revision,
        })
    }

    /// Reads one owned run, waiting for an update or completion within one fixed deadline.
    pub async fn status(
        &self,
        id: &str,
        wait_ms: u64,
        until_finished: bool,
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
        let maximum_wait = if until_finished { 60000 } else { 30000 };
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
            if tokio::time::timeout_at(deadline, waiting).await.is_err() || !until_finished {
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
        let store = crate::history::ReadStore::current(&self.data_root)?;
        store
            .load_check_run(id, &workspace)?
            .filter(|run| run.placement.session_id() == self.session_id || run.workspace == workspace)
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
        pending_inputs: &crate::history::pending_messages::PendingInputs,
        commit: impl FnOnce() -> Result<()>,
    ) -> Result<()> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        let pending = pending_inputs.check_results(exchange_id);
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
                .is_some_and(|run| run.placement.exchange_id() == Some(exchange_id))
            {
                continue;
            }
            active.cancellation.retire();
            stopped_runs.insert(id.clone());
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

    /// Keep the exchange open while a check is running or any of its results await a turn.
    pub(crate) fn has_pending_checks(&self, exchange_id: &str) -> Result<bool> {
        let state = self.state.lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        let running = state.owed_checks.get(exchange_id).is_some_and(|runs| {
            runs.iter().any(|id| state.active.get(id)
                .is_some_and(|check| !check.cancellation.is_retired()))
        });
        Ok(running || self.pending_inputs.as_deref().is_some_and(|inputs| inputs.has_check_result(exchange_id)))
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
        if let Some(pending_inputs) = self.pending_inputs.as_deref() {
            let active_ids: BTreeSet<_> = result.iter().cloned().collect();
            result.extend(
                pending_inputs
                    .finished_check_ids(exchange_id)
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
                .is_none_or(|active| active.cancellation.is_requested())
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

    /// Bind one configured invocation before review and process admission.
    pub(super) fn prepare_invocation(
        &self,
        workspace: &Path,
        placement: crate::session::timeline::TimelinePlacement,
        invocation: super::explicit::Invocation,
        task_id: Option<String>,
        shell: crate::session::CheckShell,
    ) -> Result<LiveCheckRun> {
        let snapshot = super::load_effective(workspace, &self.data_root)?;
        let mut run = self.new_run(
            workspace, placement, snapshot, task_id, shell, "Agent requested".into(),
        )?;
        let definition = run.context.snapshot
            .explicit
            .as_ref()
            .and_then(|definitions| definitions.iter().find(|check| check.name() == invocation.check))
            .with_context(|| format!("unknown check: {}", invocation.check))?;
        let command = Self::bind_command(workspace, definition, invocation, format!("{}:0", run.id))?;
        run.commands.push(command);
        run.record(CheckEventKind::Started, None, "Checks started · 1 selected".into());
        Ok(run)
    }

    /// Create the record for a new invocation or configuration publication.
    pub(super) fn new_run(
        &self,
        workspace: &Path,
        placement: crate::session::timeline::TimelinePlacement,
        snapshot: ConfigSnapshot,
        task_id: Option<String>,
        shell: crate::session::CheckShell,
        trigger: String,
    ) -> Result<LiveCheckRun> {
        ensure!(placement.session_id() == self.session_id, "check placement crosses sessions");
        Ok(LiveCheckRun {
            id: uuid::Uuid::new_v4().to_string(),
            placement: Box::new(placement),
            revision: 0,
            context: CheckRunContext {
                automatic: false,
                trigger,
                task_id,
                snapshot,
                overrides: BTreeMap::new(),
                task_overrides: Default::default(),
                changed_files: Vec::new(),
            },
            lifecycle: Vec::new(),
            shell,
            executable: None,
            workspace: workspace.to_string_lossy().into_owned(),
            // Retain the field for saved records after retiring environment-based reuse.
            environment_digest: String::new(),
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
        })
    }

    fn bind_command(
        workspace: &Path,
        definition: &super::Definition,
        invocation: super::explicit::Invocation,
        id: String,
    ) -> Result<CommandCheck<CheckCommand>> {
        let directory = definition.directory();
        super::explicit::confined(workspace, directory, false)?;
        let operation = definition.bind(workspace, &invocation)?;
        let args = operation.as_ref().and_then(|operation| {
            operation.args.as_ref().map(|args| super::invocation::CheckInvocation {
                inputs: BTreeMap::new(),
                program: operation.command.clone(),
                args: args.clone(),
                directory: directory.into(),
                files: Vec::new(),
            })
        });
        let description = match &args {
            Some(args) => args.display(),
            None => definition.template(&invocation)?,
        };
        let purpose = if invocation.operation == super::explicit::Operation::Fix {
            super::CheckPurpose::Edit
        } else {
            super::CheckPurpose::Verify
        };
        Ok(CommandCheck {
            selected: true,
            evidence: None,
            reused_from: None,
            id,
            command: description,
            context: CheckCommand {
                outcome: None,
                purpose,
                edit_checkpoints: None,
                operation,
                invocation: args,
                definition_id: definition.name().into(),
                name: definition.name().into(),
                area: directory.into(),
                reason: "Explicitly requested".into(),
                matched_files: Vec::new(),
                category: definition.category(),
                directory: directory.into(),
                selection: CheckSelection::Explicit { invocation },
                resolved: None,
                depends_on: Vec::new(),
            },
            state: CheckState::Pending,
            started_at_ms: None,
            completed_at_ms: None,
            exit_code: None,
            error: None,
            output_bytes: 0,
            live_output: super::LiveCheckOutput::default(),
            preview: String::new(),
            result: None,
            adapter_progress: None,
        })
    }

    pub(super) fn queue_tool(
        &self,
        run: &LiveCheckRun,
        receipt: &[u8],
    ) -> Result<Arc<CheckCancellation>> {
        let live_exchange = self.validate_placement(&run.placement)?;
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
            run.placement
                .exchange_id()
                .is_none_or(|id| !state.stopped_exchanges.contains(id)),
            "check exchange was stopped before admission"
        );
        if live_exchange {
            crate::history::writer::HistoryWriter::lease_for(&self.data_root)?
                .admit_live_check(&pending, Some(receipt))?;
        } else if !run_history::save_exchange(
            &self.data_root,
            &pending,
            Some(receipt),
            self.pending_inputs.as_deref(),
        )? {
            run_history::write_file(&path, &pending)?;
        }
        if let Some(exchange_id) = pending.placement.exchange_id() {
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
            .is_none_or(|active| active.cancellation.is_requested())
    }

    /// Persist and publish a queued check's outcome when it cannot start.
    pub(super) fn finish_queued(
        &self,
        run: LiveCheckRun,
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
        let mut run = cancellation.apply_replacement(run);
        let saved = self.persist_collected_run(
            &self.root.join(&run.id).join("record.json"),
            &run,
            &cancellation,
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

    fn admit(&self, mut run: LiveCheckRun) -> Result<AdmittedCheckRun> {
        let live_exchange = self.validate_placement(&run.placement)?;
        let [command] = run.commands.as_slice() else {
            crate::error::bail!("a queued invocation must select exactly one check");
        };
        let target = Path::new(&run.workspace);
        if target != self.workspace {
            ensure!(
                dunce::canonicalize(target)? == target,
                "check workspace changed before admission"
            );
        }
        let workspace = super::reservation::CheckReservation::acquire(
            &self.data_root, target, command.context.purpose,
        )?;
        self.validate_configuration(&run)?;
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        ensure!(
            run.placement.exchange_id().is_none_or(|id| !state.stopped_exchanges.contains(id)),
            "check exchange was stopped before admission"
        );
        ensure!(
            state.records.get(&run.id).is_some_and(|run| run.state == CheckState::Pending),
            "check is no longer queued: {}", run.id
        );
        ensure!(
            !state.workers.contains_key(&run.id),
            "previous check run is still saving"
        );
        let active = state.active.get(&run.id).context("queued check lost ownership")?;
        ensure!(!active.cancellation.is_retired(), "queued check was retired before launch");
        let cancellation = Arc::clone(&active.cancellation);
        if let Some(started) = run.lifecycle.iter_mut().find(|event| matches!(event.kind, CheckEventKind::Started)) {
            started.created_at_ms = now_ms();
        }
        let initial = Arc::new(run.clone().into_record());
        if live_exchange {
            crate::history::writer::HistoryWriter::lease_for(&self.data_root)?
                .start_live_check(&initial)?;
        } else {
            run_history::save_exchange(
                &self.data_root,
                &initial,
                None,
                self.pending_inputs.as_deref(),
            )?;
        }
        state.record(Arc::clone(&initial));
        Ok(AdmittedCheckRun {
            run,
            initial,
            cancellation,
            _workspace: workspace,
        })
    }

    fn validate_configuration(&self, run: &LiveCheckRun) -> Result<()> {
        ensure!(
            super::load_effective(Path::new(&run.workspace), &self.data_root)? == run.context.snapshot,
            "check configuration, helpers, or exclusions changed since preparation"
        );
        Ok(())
    }

    async fn run_admitted(
        self: &Arc<Self>,
        admitted: AdmittedCheckRun,
        ticket: Option<super::serial_group::Ticket>,
        sink: Option<SessionUpdateSink>,
        external_cancelled: Option<tokio::sync::watch::Receiver<bool>>,
    ) -> Result<()> {
        let AdmittedCheckRun {
            mut run,
            initial: _,
            cancellation: cancelled,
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
                processes: CheckProcessResources {
                    process_owner: &process_owner,
                    collection: &collection,
                },
            },
            &cancelled,
            external_cancelled.as_ref(),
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
                },
            );
            if let Some(sink) = sink.as_ref() {
                self.progress_publisher().error(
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
        if let Err(error) = &result {
            run.state = CheckState::ExecutionError;
            for command in &mut run.commands {
                if command.state == CheckState::Running {
                    command.state = run.state;
                    command.completed_at_ms = Some(now_ms());
                    command.error = Some(format!("{error:#}"));
                } else if command.state == CheckState::Pending {
                    command.state = CheckState::Skipped;
                    command.error = Some(format!("Not started: {error:#}"));
                }
            }
            run.record(
                CheckEventKind::ExecutionError,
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
        let mut terminal = Arc::new(cancelled.apply_replacement(run.into_record()));
        let supervisor = Arc::clone(self);
        let collected = Arc::clone(&terminal);
        let saved = tokio::task::spawn_blocking(move || {
            supervisor.persist_collected_run(&path, &collected, &cancelled)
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
        result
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

    fn persist_collected_run(
        &self,
        path: &Path,
        run: &CheckRun,
        cancellation: &CheckCancellation,
    ) -> Result<()> {
        let Some(exchange_id) = run.placement.exchange_id() else {
            return run_history::write_file(path, run);
        };
        let live_exchange = self
            .timeline
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("session timeline lock poisoned"))?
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
            } else if live_exchange {
                store.finish_live_check(run, true)?
            } else {
                store
                    .save_check_run(run, None)?
                    .context("check has no saved exchange")?
            };
            if let Some(pending_inputs) = self.pending_inputs.as_deref() {
                for message in pending {
                    pending_inputs.publish(message);
                }
            }
            Ok(())
        })?
    }

    fn persist_check_finding(
        &self,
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
                store.save_live_check_finding(0, run, !cancellation.is_retired())?;
            if let (Some(message), Some(pending_inputs)) = (pending, self.pending_inputs.as_deref()) {
                pending_inputs.publish(message);
            }
            Ok(())
        })?
    }

    async fn run_inner(
        self: &Arc<Self>,
        run: &mut LiveCheckRun,
        execution: CheckExecutionContext<'_>,
        cancelled: &Arc<CheckCancellation>,
        external_cancelled: Option<&tokio::sync::watch::Receiver<bool>>,
    ) -> Result<()> {
        let interrupted = || {
            cancelled.is_requested()
                || external_cancelled.is_some_and(|value| *value.borrow())
        };
        if interrupted() {
            run.interrupt();
            return Ok(());
        }
        let context = run.commands[0].context.clone();
        if context.purpose == super::CheckPurpose::Edit {
            self.validate_configuration(run)?;
        }
        let command = &mut run.commands[0];
        command.state = CheckState::Running;
        command.started_at_ms = Some(now_ms());
        command.live_output = super::LiveCheckOutput::new();
        run.record(
            CheckEventKind::CheckStarted,
            Some(context.definition_id.clone()),
            format!("Check started · {}", context.name),
        );
        self.update_progress(run, execution.sink)?;
        let result = self
            .execute(run, context, execution, cancelled, external_cancelled)
            .await;
        if !execution.processes.collection.confirm().await {
            return result;
        }
        let command = &mut run.commands[0];
        if let Err(error) = result {
            command.state = if interrupted() {
                CheckState::Interrupted
            } else {
                CheckState::ExecutionError
            };
            command.error = Some(format!("{error:#}"));
        }
        // Freeze the outcome before a finding can reach the caller.
        if cancelled.close_replacement_window().is_some() {
            command.state = CheckState::Interrupted;
        }
        command.output_bytes = command.live_output.len();
        command.completed_at_ms = Some(now_ms());
        if run.placement.exchange_id().is_some() && has_reportable_failure(command) {
            self.publish_check_finding(run, cancelled).await?;
        }
        self.finish_command(run, execution.sink)
    }

    async fn publish_check_finding(
        self: &Arc<Self>,
        run: &LiveCheckRun,
        cancellation: &Arc<CheckCancellation>,
    ) -> Result<()> {
        let mut finding = run.clone().into_record();
        finding.lifecycle.clear();
        finding.state = CheckState::Failed;
        let supervisor = Arc::clone(self);
        let cancellation = Arc::clone(cancellation);
        tokio::task::spawn_blocking(move || supervisor.persist_check_finding(&finding, &cancellation))
            .await
            .context("check finding writer failed")?
    }

    fn finish_command(&self, run: &mut LiveCheckRun, sink: Option<&SessionUpdateSink>) -> Result<()> {
        let command = &run.commands[0];
        let kind = if command.state == CheckState::ConfigurationError {
            CheckEventKind::ConfigurationError
        } else {
            CheckEventKind::CheckFinished
        };
        let text = format!(
            "Check finished · {} · {:?} · {}ms{}",
            command.context.name,
            command.state,
            command.elapsed_ms(0).unwrap_or(0),
            command.error.as_ref().map(|error| format!(" · {error}")).unwrap_or_default()
        );
        let state = command.state;
        run.record(kind, Some(command.context.definition_id.clone()), text);
        self.update_progress(run, sink)?;
        if state == CheckState::Interrupted {
            run.interrupt();
            return Ok(());
        }
        run.completed_at_ms = Some(now_ms());
        run.state = state;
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

    /// Run an explicit backend through the shared process, output, and progress contract.
    async fn execute(
        &self,
        run: &mut LiveCheckRun,
        command: CheckCommand,
        target: CheckExecutionContext<'_>,
        cancelled: &Arc<CheckCancellation>,
        external_cancelled: Option<&tokio::sync::watch::Receiver<bool>>,
    ) -> Result<()> {
        use super::adapter::{
            AdapterConfig, AdapterContext, AdapterProcesses,
            CargoAdapter, RustFormatAdapter, RustNextestAdapter, RustNextestOptions, VitestAdapter,
        };
        use super::explicit::Builtin;
        use super::explicit::execute::{
            BuiltinAdapter, BuiltinRunner, CheckAdapter, CommandAdapter, DiagnosticCheck,
            ExecutionContext, FormatCheck, execute_with_before,
        };
        let CheckSelection::Explicit { invocation } = &command.selection else {
            crate::error::bail!("explicit execution requires an explicit invocation");
        };
        let workspace = dunce::canonicalize(&run.workspace)?;
        let directory = super::explicit::confined(&workspace, &command.directory, false)?;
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
                    match config {
                        AdapterConfig::RustBuild(options) => {
                            Box::new(DiagnosticCheck(definition, CargoAdapter::Build(options)))
                        }
                        AdapterConfig::RustCheck(options) => {
                            Box::new(DiagnosticCheck(definition, CargoAdapter::Check(options)))
                        }
                        AdapterConfig::RustClippy(options) => {
                            Box::new(DiagnosticCheck(definition, CargoAdapter::Clippy(options)))
                        }
                        AdapterConfig::RustFormat(options) => {
                            Box::new(FormatCheck(definition, RustFormatAdapter::new(options)))
                        }
                        AdapterConfig::RustNextest(_) | AdapterConfig::Vitest | AdapterConfig::Script(_) => {
                            crate::error::bail!("unexpected Cargo adapter for {}", definition.name())
                        }
                    }
                }
            },
        };
        backend.definition().validate_invocation(invocation)?;
        let deadline = tokio::time::Instant::now() + self.execution_timeout()?;
        let (stop, stopped) = tokio::sync::watch::channel(false);
        let (progress_sink, mut progress) = tokio::sync::watch::channel(None);
        let (setup_sink, mut setup) = tokio::sync::watch::channel(None);
        let scratch = tempfile::tempdir().context("create check adapter scratch directory")?;
        let processes = AdapterProcesses::new(stopped, deadline)
            .bind_output(run.commands[0].live_output.clone())
            .track_processes(
                Arc::clone(target.processes.process_owner),
                target.processes.collection.clone(),
            );
        let context = ExecutionContext {
            ticket: target.ticket,
            executor: self.executor.as_ref(),
            adapter: AdapterContext {
                workspace: &workspace,
                directory: &directory,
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
                    _ = cancelled.wait_for_request(external_cancelled.cloned()), if !interrupted => {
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
                            run.commands[0].preview = setup.borrow_and_update().clone().unwrap_or_default();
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
                                && record_progress(&mut run.commands[0].adapter_progress, progress)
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
        let check = &mut run.commands[0];
        check.preview = setup.borrow().clone().unwrap_or_default();
        check.adapter_progress = progress.borrow().clone();
        super::command_result::record(check, command, outcome?, inactive);
        Ok(())
    }

    /// Save the configuration record before updating the view, within the task commit if present.
    pub(super) async fn save_configuration_run(
        &self,
        run: CheckRun,
        sink: Option<&SessionUpdateSink>,
        task: Option<&crate::session::tasks::TaskCallbackPermit>,
    ) -> Result<()> {
        let record = Arc::new(run);
        if let Some(task) = task {
            return task.while_current(|| {
                let path = self.validated_record_path(&record)?;
                run_history::save(
                    &self.data_root,
                    &path,
                    &record,
                    self.pending_inputs.as_deref(),
                )?;
                self.update(&record, sink)
            });
        }
        let path = self.validated_record_path(&record)?;
        let pending = Arc::clone(&record);
        let root = self.data_root.clone();
        let pending_inputs = self.pending_inputs.clone();
        tokio::task::spawn_blocking(move || {
            run_history::save(&root, &path, &pending, pending_inputs.as_deref())
        })
        .await
        .context("check persistence worker failed")??;
        self.update(&record, sink)
    }

    fn validated_record_path(&self, run: &CheckRun) -> Result<PathBuf> {
        self.validate_placement(&run.placement)?;
        if let Some(previous) = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?
            .records
            .get(&run.id)
        {
            ensure!(previous.placement == run.placement, "check placement cannot change");
        }
        Ok(self.root.join(&run.id).join("record.json"))
    }

    fn update_progress(
        &self,
        run: &LiveCheckRun,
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
            .filter(|event| state.published_errors.insert(event.id.clone()))
            .cloned();
        // Queue under the check state lock to publish concurrent workers' updates in order.
        if let (Some(error), Some(sink)) = (error, sink) {
            self.progress_publisher().error(
                sink,
                SessionUpdate::CheckFailure {
                    run_id: run.id.clone(),
                    error: error.text,
                },
            );
        }
        match self.progress_patch(run, state.check_status(&state.queued)) {
            Ok(patch) => self.publish_progress(sink, patch),
            Err(error) => {
                tracing::warn!(run_id = run.id, %error, "check progress could not update the timeline");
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
    ) -> Result<crate::session::timeline::TimelineChange> {
        let mut timeline = self.timeline.lock().map_err(|_| {
            crate::error::HarnessError::Poisoned("session timeline lock poisoned")
        })?;
        if run.completed_at_ms.is_some() && run.placement.exchange_id().is_some() {
            timeline.remember_check_output(run);
        }
        let needs_saved_exchange = run.state != CheckState::Running
            && run
                .placement
                .exchange_id()
                .is_some_and(|id| !timeline.owns_live_exchange(id))
            && crate::history::state::database(&self.data_root).exists();
        if needs_saved_exchange {
            let store = crate::history::ReadStore::current(&self.data_root)?;
            return timeline.update_committed_checks(&store, run, activity);
        }
        timeline.update_checks(run, activity)
    }

    /// Update the waiting selections under the same lock as running checks.
    pub(super) fn update_queue<'run>(
        &self,
        queued: impl Iterator<Item = &'run LiveCheckRun> + Clone,
        sink: &SessionUpdateSink,
    ) -> Result<()> {
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        if queued
            .clone()
            .map(|run| &run.id)
            .eq(state.queued.iter().map(|activity| &activity.run_id))
        {
            return Ok(());
        }
        let queued: Vec<_> = queued.map(super::CheckActivity::queued).collect();
        let patch = self
            .timeline
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("session timeline lock poisoned"))?
            .update_check_queue(state.check_status(&queued))?;
        state.queued = queued;
        self.publish_progress(Some(sink), patch);
        Ok(())
    }

    fn publish_progress(
        &self,
        sink: Option<&SessionUpdateSink>,
        patch: crate::session::timeline::TimelineChange,
    ) {
        if !patch.is_empty() && (self.routes.get().is_some() || sink.is_some()) {
            self.progress_publisher().publish(sink, patch);
        }
    }

    fn progress_publisher(&self) -> &CheckProgressPublisher {
        self.progress_publisher.get_or_init(|| {
            CheckProgressPublisher::new(
                self.session_id.clone(),
                self.routes.get().map(|routes| Arc::clone(&routes.publications)),
            )
        })
    }

    /// Install check admission and the shared visual publication route together.
    pub(crate) fn install_routes(
        &self,
        requests: CheckRequests,
        publications: Arc<SessionPublications>,
    ) -> Result<()> {
        self.routes
            .set(CheckRoutes {
                requests,
                publications,
            })
            .map_err(|_| {
                crate::error::HarnessError::Rejected("check routes already installed".to_owned())
            })
    }

    /// Get the installed route for check tools to request admission and cancellation.
    pub(super) fn requests(&self) -> Result<&CheckRequests> {
        self.routes
            .get()
            .map(|routes| &routes.requests)
            .context("check request queue is unavailable")
    }

    /// Launch a queued tool check once its repository access is available.
    pub(super) fn launch_tool(
        self: &Arc<Self>,
        run: LiveCheckRun,
        sink: Option<SessionUpdateSink>,
        external_cancelled: tokio::sync::watch::Receiver<bool>,
        ticket: Option<super::serial_group::Ticket>,
    ) -> Result<tokio::sync::oneshot::Receiver<Result<()>>> {
        std::fs::create_dir_all(self.root.join(&run.id))?;
        let admitted = self.admit(run)?;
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
        let run_id = id.clone();
        let (completed, receiver) = tokio::sync::oneshot::channel();
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        state.workers.retain(|_, task| !task.is_finished());
        let work = async move {
            let mut result = supervisor
                .run_admitted(admitted, ticket, sink, Some(external_cancelled))
                .await;
            match supervisor.state.lock() {
                Ok(mut state) => {
                    state.workers.remove(&run_id);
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
        state.workers.insert(id, task);
        Ok(receiver)
    }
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
        let mut run = runner.new_run(
            &runner.workspace,
            crate::session::timeline::TimelinePlacement::exchange(exchange),
            ConfigSnapshot::in_memory(&[])?,
            None,
            crate::session::CheckShell::System,
            "Held tool check".into(),
        )?;

        run.id = run_id.to_owned();
        let receipt = super::super::tool_runs::admitted_receipt(scope, run_id)?;
        let cancellation = runner.queue_tool(&run, &receipt)?;
        Ok(move || {
            let mut result = run.into_record();
            result.state = CheckState::Passed;
            result.completed_at_ms = Some(result.started_at_ms.saturating_add(1));
            runner.persist_collected_run(
                &runner.root.join(&result.id).join("record.json"),
                &result,
                &cancellation,
            )?;
            runner.update(&Arc::new(result), None)
        })
    }
}
