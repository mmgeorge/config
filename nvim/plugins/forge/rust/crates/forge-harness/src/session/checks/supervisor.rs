use crate::history::{check as check_history, saved_timeline, writer::HistoryWriter};
use super::tools::{self, Catalog, ConfigurationEdit};
use super::{CHECK_CONFIG_PATH, ConfigureChecks};
use crate::history::preferences::WorkspaceExclusion;
use std::sync::atomic::AtomicBool;
use super::cancellation::CheckCancellation;
use super::check_progress::CheckProgressUpdates;
use super::explicit::BoundInvocation;
use super::model::{CheckCommand, CheckEventKind, CheckRunContext};
use super::tool_runs::CheckRequests;
use super::{CheckRun, CheckState, CommandCheck, ConfigSnapshot};
use crate::error::{Context, Result, ensure};
use crate::{
    session::editor::SessionEditor, session::timeline::SessionTimeline,
    session::updates::SessionUpdate, workspace_lock::RepositoryAccess,
};
use forge_exchange::checks::now_ms;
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
}

/// Keep process ownership and collection shared by a check's launchers.
#[derive(Clone, Copy)]
struct CheckExecutionContext<'target> {
    bound: &'target BoundInvocation,
    ticket: Option<&'target super::serial_group::Ticket>,
    process_owner: &'target Arc<dyn forge_process::process::ProcessOwner>,
    collection: &'target CheckCollection,
}

/// Owns project check admission, durable run history, and process cancellation for one session.
pub struct CheckSupervisor {
    executor: Arc<dyn super::CheckCommandExecutor>,
    pub(crate) session_id: String,
    pub(crate) data_root: PathBuf,
    pub(crate) workspace: PathBuf,
    timeline: Arc<Mutex<SessionTimeline>>,
    state: Mutex<CheckStateStore>,
    pending_inputs: Option<Arc<crate::history::pending_messages::PendingInputs>>,
    routes: OnceLock<CheckRoutes>,
    changed: tokio::sync::Notify,
}

impl CheckSupervisor {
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
        } = scope;
        let store = crate::history::ReadStore::current(&data_root)?;
        let mut state = CheckStateStore::default();
        state
            .stopped_runs
            .extend(check_history::retired_results(&store, &session_id)?);
        for run in check_history::load_history(&store, &session_id)? {
            state.record(Arc::new(run));
        }
        Ok(Arc::new(Self {
            executor,
            session_id,
            data_root,
            workspace,
            timeline,
            state: Mutex::new(state),
            pending_inputs,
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

    /// Capture check status at its matching timeline revision and collect history on request.
    pub fn snapshot(&self, include_history: bool) -> Result<CheckSnapshot> {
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
            history: if include_history {
                state.history()
            } else {
                Vec::new()
            },
            status: state.check_status(),
            revision,
        })
    }

    /// Read the current workspace configuration and check history.
    pub fn catalog(&self, task_id: Option<&str>) -> Result<Catalog> {
        let document = super::config::read_document(&self.workspace)?;
        tools::catalog(self, document, task_id)
    }

    /// Capture the authorized timeline placement for an exchange check.
    pub(super) fn exchange_placement(
        &self,
        exchange_id: &str,
    ) -> Result<crate::session::timeline::TimelinePlacement> {
        let store = HistoryWriter::lease_for(&self.data_root)?;
        saved_timeline::capture_placement(&store, &self.session_id, exchange_id)
    }

    /// Check that the destination is an exchange of this session, live or saved.
    pub(super) fn validate_placement(
        &self,
        placement: &crate::session::timeline::TimelinePlacement,
    ) -> Result<()> {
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
            return Ok(());
        }
        let store = HistoryWriter::lease_for(&self.data_root)?;
        saved_timeline::validate_placement(&store, placement)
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
            digest.is_none_or(|digest| run.context.snapshot.digest == digest)
                && run.lifecycle.iter().any(|event| {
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
            .first()
            .map(|check| check.run_id.clone()))
    }

    /// Read one owned run, waiting up to `wait_ms` (at most a minute) for it to finish.
    pub(crate) async fn status(&self, id: &str, wait_ms: u64) -> Result<Arc<CheckRun>> {
        let deadline =
            tokio::time::Instant::now() + std::time::Duration::from_millis(wait_ms.min(60_000));
        loop {
            let waiting = self.changed.notified();
            tokio::pin!(waiting);
            waiting.as_mut().enable();
            let run = self.owned_run(id)?;
            if !matches!(run.state, CheckState::Pending | CheckState::Running) || wait_ms == 0 {
                return Ok(run);
            }
            if tokio::time::timeout_at(deadline, waiting).await.is_err() {
                return self.owned_run(id);
            }
        }
    }

    /// Read a run for `check_detail`: this session's run when it owns one, otherwise a saved run
    /// of another live session in the same workspace.
    ///
    /// The fallback is read-only and returns only settled, saved state, so an agent can read the
    /// run a handoff or an earlier session cited but can never wait on, cancel, or watch it.
    pub(crate) fn detail_run(&self, id: &str) -> Result<CheckRun> {
        if let Ok(owned) = self.owned_run(id) {
            return Ok(owned.as_ref().clone());
        }
        let workspace = self.workspace.display().to_string();
        let store = crate::history::ReadStore::current(&self.data_root)?;
        check_history::load_run(&store, id, &workspace)?
            .filter(|run| {
                run.placement.session_id() == self.session_id || run.workspace == workspace
            })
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

    /// Requests cancellation without releasing process ownership before collection finishes.
    pub(crate) fn cancel(&self, id: &str) -> Result<()> {
        ensure!(self.cancel_if_active(id)?, "check run is not active");
        Ok(())
    }

    /// Cancel only the named run if it has been admitted and has not already finished.
    pub(crate) fn cancel_if_active(&self, id: &str) -> Result<bool> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        let Some(active) = state.active(id) else {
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
            ..
        } = &mut *state;
        stopped_exchanges.insert(exchange_id.to_owned());
        stopped_runs.extend(pending.into_iter().map(|(_, run_id)| run_id));
        for active in active {
            if !records
                .get(&active.run_id)
                .is_some_and(|run| run.placement.exchange_id() == Some(exchange_id))
            {
                continue;
            }
            active.cancellation.retire();
            stopped_runs.insert(active.run_id.clone());
        }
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
        let state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        let running = state.exchange_checks(exchange_id).next().is_some();
        Ok(running
            || self
                .pending_inputs
                .as_deref()
                .is_some_and(|inputs| inputs.has_check_result(exchange_id)))
    }

    /// Get the original check obligations for an exchange from its running work and inbox.
    pub(crate) fn pending_exchange_check_ids(&self, exchange_id: &str) -> Result<Vec<String>> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        let mut result: Vec<_> = state
            .exchange_checks(exchange_id)
            .map(|check| check.run_id.clone())
            .collect();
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
                .active(id)
                .is_none_or(|active| active.cancellation.is_requested())
        }))
    }

    /// Cancel all currently owned workers and capture the IDs to wait for during Stop.
    pub(crate) fn cancel_active_for_collection(&self) -> Result<Vec<String>> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        for active in &state.active {
            active.cancellation.cancel();
        }
        Ok(state
            .active
            .iter()
            .map(|active| active.run_id.clone())
            .collect())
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
            .active(id)
            .context("running check lost process ownership")?;
        active.cancellation.cancel();
        Ok(())
    }

    /// Confirm the supervisor settled the named run and removed its process claim.
    pub(super) fn run_collected(&self, id: &str) -> bool {
        self.state.lock().is_ok_and(|state| {
            state.active(id).is_none()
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
    ) -> Result<PreparedCheck> {
        let snapshot = super::load_effective(workspace, &self.data_root)?;
        let mut run = self.new_run(workspace, placement, snapshot, task_id)?;
        let definition = run
            .context
            .snapshot
            .definition(&invocation.check)
            .with_context(|| format!("unknown check: {}", invocation.check))?;
        let (command, bound) =
            Self::bind_command(workspace, definition, invocation, format!("{}:0", run.id))?;
        run.commands.push(command);
        run.record(
            CheckEventKind::Started,
            None,
            "Checks started · 1 selected".into(),
        );
        Ok(PreparedCheck { run, bound })
    }

    /// Create the record for a new invocation or configuration change.
    pub(super) fn new_run(
        &self,
        workspace: &Path,
        placement: crate::session::timeline::TimelinePlacement,
        snapshot: ConfigSnapshot,
        task_id: Option<String>,
    ) -> Result<CheckRun> {
        ensure!(
            placement.session_id() == self.session_id,
            "check placement crosses sessions"
        );
        Ok(CheckRun {
            id: uuid::Uuid::new_v4().to_string(),
            placement: Box::new(placement),
            revision: 0,
            context: CheckRunContext { task_id, snapshot },
            lifecycle: Vec::new(),
            workspace: workspace.to_string_lossy().into_owned(),
            started_at_ms: now_ms(),
            completed_at_ms: None,
            state: CheckState::Running,
            commands: Vec::new(),
        })
    }

    pub(super) fn bind_command(
        workspace: &Path,
        definition: &super::Definition,
        invocation: super::explicit::Invocation,
        id: String,
    ) -> Result<(CommandCheck, BoundInvocation)> {
        let directory = definition.directory();
        super::explicit::confined(workspace, directory, false)?;
        let bound = definition.bind(workspace, &invocation)?;
        let argv = match &bound {
            BoundInvocation::Command(argv) => Some(argv.clone()),
            _ => None,
        };
        let command = CommandCheck {
            id,
            command: bound.display(),
            context: CheckCommand {
                outcome: None,
                invocation: argv,
                definition_id: definition.name().into(),
                name: definition.name().into(),
                category: definition.category(),
                directory: directory.into(),
                selection: invocation,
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
        };
        Ok((command, bound))
    }

    /// Record a tool check as queued.
    pub(super) fn queue_tool(&self, run: &CheckRun) -> Result<Arc<CheckCancellation>> {
        self.validate_placement(&run.placement)?;
        let mut pending = run.clone();
        pending.state = CheckState::Pending;
        pending
            .lifecycle
            .retain(|event| !matches!(event.kind, CheckEventKind::Started));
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
        check_history::admit(&mut *HistoryWriter::lease_for(&self.data_root)?, &pending)?;
        state.record(Arc::new(pending));
        let cancellation = Arc::default();
        state.active.push(ActiveCheck {
            run_id: run.id.clone(),
            cancellation: Arc::clone(&cancellation),
            _uncollected: None,
        });
        drop(state);
        self.changed.notify_waiters();
        Ok(cancellation)
    }

    /// Show the checks that are still waiting to start.
    pub(super) fn show_queue(&self) -> Result<()> {
        let state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        let change = self
            .timeline
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("session timeline lock poisoned"))?
            .update_check_queue(state.check_status())?;
        self.refresh_progress(change);
        Ok(())
    }

    /// Get whether an owned queued run must settle without launching.
    pub(super) fn queued_cancelled(&self, id: &str) -> bool {
        self.state
            .lock()
            .expect("check state lock poisoned")
            .active(id)
            .is_none_or(|active| active.cancellation.is_requested())
    }

    /// Persist and publish a queued check's outcome when it cannot start.
    pub(super) fn finish_queued(
        &self,
        mut run: CheckRun,
        error: Option<crate::error::HarnessError>,
    ) -> Result<()> {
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
                    .active(&run.id)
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
        let saved = self.persist_collected_run(&run, &cancellation);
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
        if let Err(error) = self.update(&Arc::new(run)) {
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

    /// Save the configuration record before updating the view, within the task commit if present.
    pub(super) async fn save_configuration_run(
        self: &Arc<Self>,
        run: CheckRun,
        task: Option<&crate::session::tasks::TaskCallbackPermit>,
    ) -> Result<()> {
        self.validate_placement(&run.placement)?;
        let run = Arc::new(run);
        if let Some(task) = task {
            return task.while_current(|| {
                self.write_configuration_run(&run)?;
                self.update(&run)
            });
        }
        let supervisor = Arc::clone(self);
        let saved = Arc::clone(&run);
        tokio::task::spawn_blocking(move || supervisor.write_configuration_run(&saved))
            .await
            .context("check persistence worker failed")??;
        self.update(&run)
    }

    /// Install check requests and session output together.
    pub(crate) fn install_routes(
        &self,
        requests: CheckRequests,
        editor: Arc<SessionEditor>,
    ) -> Result<()> {
        self.routes
            .set(CheckRoutes {
                requests,
                progress: CheckProgressUpdates::new(editor),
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
        run: CheckRun,
        bound: BoundInvocation,
        external_cancelled: tokio::sync::watch::Receiver<bool>,
        ticket: Option<super::serial_group::Ticket>,
    ) -> Result<tokio::task::JoinHandle<Result<()>>> {
        let admitted = self.admit(run)?;
        let id = admitted.run.id.clone();
        if let Err(error) = self.update(&Arc::new(admitted.run.clone())) {
            let cleanup = self
                .state
                .lock()
                .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))
                .map(|mut state| {
                    state.active.retain(|check| check.run_id != id);
                });
            return Err(match cleanup {
                Err(secondary) => error.with_secondary(secondary),
                Ok(()) => error,
            });
        }
        let supervisor = Arc::clone(self);
        Ok(tokio::spawn(async move {
            supervisor
                .run_admitted(admitted, bound, ticket, external_cancelled)
                .await
        }))
    }

    /// Get admitted checks whose complete results have not reached their exchange.
    pub(crate) fn pending_exchange_checks(
        &self,
        exchange: &crate::session::Exchange,
    ) -> crate::error::Result<Vec<String>> {
        crate::error::ensure!(
            exchange.session_id == self.session_id,
            "check dependency crosses sessions"
        );
        self.pending_exchange_check_ids(&exchange.id)
    }

    /// Get check names hidden by this worktree's personal preferences.
    pub(super) fn ignored_checks(&self) -> Result<std::collections::BTreeSet<String>> {
        WorkspaceExclusion::Check
            .load(&self.data_root, &self.workspace)
            .map_err(crate::HarnessError::from)
    }

    /// Replace the check definitions and their helpers, and record the new configuration.
    pub(super) async fn replace_definitions(
        self: &Arc<Self>,
        placement: crate::session::timeline::TimelinePlacement,
        request: ConfigureChecks,
        directory: PathBuf,
        editing: &AtomicBool,
        task: Option<&crate::session::tasks::TaskCallbackPermit>,
    ) -> Result<Catalog> {
        if let Some(task) = task {
            task.validate_scope()?;
            task.admit_mutation()?;
        }
        self.validate_placement(&placement)?;
        let expected_revision = request.expected_revision.clone();
        let ignored = self.ignored_checks()?;
        let count = tools::write_definitions(
            self,
            &directory,
            &expected_revision,
            Some(editing),
            task,
            |saved| {
                let checks = request.replacement(saved, &ignored)?;
                Ok((checks, request.helpers))
            },
        )?;
        tools::record_configuration(self, placement, count, task).await?;
        self.catalog(None)
    }

    /// Delete one saved check at the configuration revision seen by the editor.
    pub(crate) fn delete_definition(
        &self,
        check_id: &str,
        expected_revision: &str,
    ) -> Result<Catalog> {
        let reservation = super::CheckReservation::acquire(
            &self.data_root,
            &self.workspace,
            crate::workspace_lock::RepositoryAccess::Write,
        )?;
        let directory = self.workspace.join(".forge");
        tools::write_definitions(self, &directory, expected_revision, None, None, |saved| {
            let mut checks = saved.entries()?.to_vec();
            super::explicit::validate_definitions(&checks)?;
            let index = checks
                .iter()
                .position(|entry| entry.name() == check_id)
                .with_context(|| format!("unknown check: {check_id}"))?;
            checks.remove(index);
            Ok((checks, Vec::new()))
        })?;
        reservation.published()?;
        self.catalog(None)
    }

    /// Apply a check picker toggle without waiting for provider or check execution.
    pub(crate) fn set_definition_ignore(
        &self,
        params: crate::protocol::settings::SetCheckIgnored,
    ) -> Result<Catalog> {
        let check_id = params.check_id.as_str();
        let expected = params.expected_revision;
        let ignore = params.ignore;
        let document = super::config::read_document(&self.workspace)?;
        ensure!(
            document.source_revision == expected,
            "{CHECK_CONFIG_PATH} configuration changed since it was loaded"
        );
        ensure!(
            super::explicit::definitions(&document)?
                .iter()
                .any(|definition| definition.name() == check_id),
            "unknown check: {check_id}"
        );
        WorkspaceExclusion::Check.set(&self.data_root, &self.workspace, check_id, ignore)?;
        self.catalog(None)
    }

    fn owned_run(&self, id: &str) -> Result<Arc<CheckRun>> {
        self.state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?
            .records
            .get(id)
            .cloned()
            .context("unknown check run")
    }

    fn admit(&self, mut run: CheckRun) -> Result<AdmittedCheckRun> {
        self.validate_placement(&run.placement)?;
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
            &self.data_root,
            target,
            repository_access(&command.context),
        )?;
        self.validate_configuration(&run)?;
        let mut state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        ensure!(
            run.placement
                .exchange_id()
                .is_none_or(|id| !state.stopped_exchanges.contains(id)),
            "check exchange was stopped before admission"
        );
        ensure!(
            state
                .records
                .get(&run.id)
                .is_some_and(|run| run.state == CheckState::Pending),
            "check is no longer queued: {}",
            run.id
        );
        let active = state
            .active(&run.id)
            .context("queued check lost ownership")?;
        ensure!(
            !active.cancellation.is_retired(),
            "queued check was retired before launch"
        );
        let cancellation = Arc::clone(&active.cancellation);
        if let Some(started) = run
            .lifecycle
            .iter_mut()
            .find(|event| matches!(event.kind, CheckEventKind::Started))
        {
            started.created_at_ms = now_ms();
        }
        check_history::start(&mut *HistoryWriter::lease_for(&self.data_root)?, &run)?;
        state.record(Arc::new(run.clone()));
        Ok(AdmittedCheckRun {
            run,
            cancellation,
            _workspace: workspace,
        })
    }

    fn validate_configuration(&self, run: &CheckRun) -> Result<()> {
        ensure!(
            super::load_effective(Path::new(&run.workspace), &self.data_root)?
                == run.context.snapshot,
            "check configuration, helpers, or exclusions changed since preparation"
        );
        Ok(())
    }

    async fn run_admitted(
        self: &Arc<Self>,
        admitted: AdmittedCheckRun,
        bound: BoundInvocation,
        ticket: Option<super::serial_group::Ticket>,
        external_cancelled: tokio::sync::watch::Receiver<bool>,
    ) -> Result<()> {
        let AdmittedCheckRun {
            mut run,
            cancellation: cancelled,
            _workspace,
        } = admitted;
        let process_owner = _workspace.process_owner();
        let collection = CheckCollection::default();
        use futures_util::FutureExt;
        let result = std::panic::AssertUnwindSafe(self.run_inner(
            &mut run,
            CheckExecutionContext {
                bound: &bound,
                ticket: ticket.as_ref(),
                process_owner: &process_owner,
                collection: &collection,
            },
            &cancelled,
            &external_cancelled,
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
            self.report_failure(&run.id, error.to_string());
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
        }
        run.completed_at_ms = Some(now_ms());
        // Save before publishing the terminal state, so the editor sees one terminal outcome
        // instead of a result that a failed save later replaces.
        let mut terminal = Arc::new(cancelled.apply_replacement(run));
        let supervisor = Arc::clone(self);
        let collected = Arc::clone(&terminal);
        let saved = tokio::task::spawn_blocking(move || {
            supervisor.persist_collected_run(&collected, &cancelled)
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
        self.update(&terminal)?;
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
            .iter_mut()
            .find(|check| check.run_id == run_id)
            .context("uncollected check lost ownership")?;
        run._uncollected = Some(resources);
        Ok(())
    }

    fn persist_collected_run(
        &self,
        run: &CheckRun,
        cancellation: &CheckCancellation,
    ) -> Result<()> {
        let exchange_id = run
            .placement
            .exchange_id()
            .context("check has no exchange")?;
        let live_exchange = self
            .timeline
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("session timeline lock poisoned"))?
            .owns_live_exchange(exchange_id);
        let _state = self
            .state
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("check state lock poisoned"))?;
        let writer = HistoryWriter::for_root(&self.data_root)?;
        writer.exclusive(|store| {
            // Stop holds the same state lock through commit and retirement.
            let owes_result = live_exchange && !cancellation.is_retired();
            let message = check_history::finish(store, run, owes_result)?;
            if let (Some(message), Some(pending_inputs)) = (message, self.pending_inputs.as_deref())
            {
                pending_inputs.publish(message);
            }
            Ok(())
        })?
    }

    async fn run_inner(
        self: &Arc<Self>,
        run: &mut CheckRun,
        execution: CheckExecutionContext<'_>,
        cancelled: &Arc<CheckCancellation>,
        external_cancelled: &tokio::sync::watch::Receiver<bool>,
    ) -> Result<()> {
        let interrupted = || cancelled.is_requested() || *external_cancelled.borrow();
        if interrupted() {
            run.interrupt();
            return Ok(());
        }
        let context = run.commands[0].context.clone();
        if repository_access(&context) == RepositoryAccess::Write {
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
        self.update(&Arc::new(run.clone()))?;
        let result = self
            .execute(run, context, execution, cancelled, external_cancelled)
            .await;
        if !execution.collection.confirm().await {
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
        // Freeze the outcome before the command's result becomes visible to the caller.
        if cancelled.close_replacement_window().is_some() {
            command.state = CheckState::Interrupted;
        }
        command.output_bytes = command.live_output.len();
        command.completed_at_ms = Some(now_ms());
        self.finish_command(run)
    }

    fn finish_command(&self, run: &mut CheckRun) -> Result<()> {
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
            command
                .error
                .as_ref()
                .map(|error| format!(" · {error}"))
                .unwrap_or_default()
        );
        let state = command.state;
        run.record(kind, Some(command.context.definition_id.clone()), text);
        self.update(&Arc::new(run.clone()))?;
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
        run: &mut CheckRun,
        command: CheckCommand,
        target: CheckExecutionContext<'_>,
        cancelled: &Arc<CheckCancellation>,
        external_cancelled: &tokio::sync::watch::Receiver<bool>,
    ) -> Result<()> {
        use super::adapter::{AdapterContext, AdapterProcesses};
        use super::explicit::execute;
        let invocation = &command.selection;
        let workspace = dunce::canonicalize(&run.workspace)?;
        let directory = super::explicit::confined(&workspace, &command.directory, false)?;
        let definition = run
            .context
            .snapshot
            .definition(&invocation.check)
            .context("admitted definition is missing")?;
        if matches!(target.bound, BoundInvocation::Command(_)) {
            ensure!(
                &definition.bind(&workspace, invocation)? == target.bound,
                "check arguments changed before launch"
            );
        }
        let deadline = tokio::time::Instant::now() + self.execution_timeout()?;
        let (stop, stopped) = tokio::sync::watch::channel(false);
        let (progress_sink, mut progress) = tokio::sync::watch::channel(None);
        let (setup_sink, mut setup) = tokio::sync::watch::channel(None);
        let scratch = tempfile::tempdir().context("create check adapter scratch directory")?;
        let processes = AdapterProcesses::new(stopped, deadline)
            .bind_output(run.commands[0].live_output.clone())
            .track_processes(Arc::clone(target.process_owner), target.collection.clone());
        let context = execute::ExecutionContext {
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
            let execution = execute::execute(definition, target.bound, invocation, &context);
            tokio::pin!(execution);
            let mut interrupted = false;
            let mut inactive = false;
            loop {
                tokio::select! {
                    result = &mut execution => break (result, inactive),
                    _ = cancelled.wait_for_request(external_cancelled.clone()), if !interrupted => {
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
                            if let Err(error) = self.update(&Arc::new(run.clone())) {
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
                                && let Err(error) = self.update(&Arc::new(run.clone()))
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
        let check = &mut run.commands[0];
        check.preview = setup.borrow().clone().unwrap_or_default();
        check.adapter_progress = progress.borrow().clone();
        super::command_result::record(check, command, outcome?, inactive);
        Ok(())
    }

    fn write_configuration_run(&self, run: &CheckRun) -> Result<()> {
        let writer = HistoryWriter::for_root(&self.data_root)?;
        writer.exclusive(|store| check_history::save_configuration(store, run))?
    }

    fn update(&self, run: &Arc<CheckRun>) -> Result<()> {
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
                .active(&run.id)
                .is_some_and(|active| active.cancellation.is_retired())
        {
            drop(state);
            self.changed.notify_waiters();
            return Ok(());
        }
        if run.state != CheckState::Running {
            state.active.retain(|check| check.run_id != run.id);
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
        if let Some(error) = error {
            self.report_failure(&run.id, error.text);
        }
        match self.progress_patch(run, state.check_status()) {
            Ok(patch) => self.refresh_progress(patch),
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
        let mut timeline = self
            .timeline
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("session timeline lock poisoned"))?;
        if run.completed_at_ms.is_some() && run.placement.exchange_id().is_some() {
            timeline.remember_check_output(run);
        }
        let needs_saved_exchange = run.state != CheckState::Running
            && run
                .placement
                .exchange_id()
                .is_some_and(|id| !timeline.owns_live_exchange(id));
        if needs_saved_exchange {
            let store = crate::history::ReadStore::current(&self.data_root)?;
            return timeline.update_committed_checks(&store, run, activity);
        }
        timeline.update_checks(run, activity)
    }

    fn refresh_progress(&self, patch: crate::session::timeline::TimelineChange) {
        if !patch.is_empty()
            && let Some(routes) = self.routes.get()
        {
            routes.progress.refresh(patch);
        }
    }

    fn report_failure(&self, run_id: &str, error: String) {
        if let Some(routes) = self.routes.get() {
            routes.progress.error(SessionUpdate::CheckFailure {
                run_id: run_id.to_owned(),
                error,
            });
        }
    }
}

struct CheckRoutes {
    requests: CheckRequests,
    progress: CheckProgressUpdates,
}

/// Check state and its matching timeline revision captured under one lock.
pub struct CheckSnapshot {
    /// Requested run history in start order, empty when omitted.
    pub(crate) history: Vec<CheckRun>,
    /// Running and queued checks captured together for the timeline.
    pub(crate) status: Option<super::CheckStatus>,
    /// Presentation revision corresponding to this check state.
    pub(crate) revision: u64,
}

#[derive(Default)]
struct CheckStateStore {
    records: BTreeMap<String, Arc<CheckRun>>,
    /// Admitted runs awaiting collection, in arrival order.
    active: Vec<ActiveCheck>,
    published_errors: BTreeSet<String>,
    stopped_runs: BTreeSet<String>,
    stopped_exchanges: BTreeSet<String>,
}

struct ActiveCheck {
    run_id: String,
    cancellation: Arc<CheckCancellation>,
    _uncollected: Option<UncollectedCheck>,
}

struct UncollectedCheck {
    _workspace: super::reservation::CheckReservation,
    _ticket: Option<super::serial_group::Ticket>,
}

impl CheckStateStore {
    fn history(&self) -> Vec<CheckRun> {
        let mut records: Vec<_> = self
            .records
            .values()
            .map(|run| run.as_ref().clone())
            .collect();
        records.sort_by_key(|run| run.started_at_ms);
        records
    }

    fn active(&self, id: &str) -> Option<&ActiveCheck> {
        self.active.iter().find(|check| check.run_id == id)
    }

    /// List runs the exchange still waits for, in arrival order.
    fn exchange_checks(&self, exchange_id: &str) -> impl Iterator<Item = &ActiveCheck> {
        self.active.iter().filter(move |check| {
            !check.cancellation.is_retired()
                && self
                    .records
                    .get(&check.run_id)
                    .is_some_and(|run| run.placement.exchange_id() == Some(exchange_id))
        })
    }

    fn check_status(&self) -> Option<super::CheckStatus> {
        let visible = || {
            self.active
                .iter()
                .filter(|check| !check.cancellation.is_retired())
                .filter_map(|check| self.records.get(&check.run_id).map(Arc::as_ref))
        };
        let mut running: Vec<_> = visible().collect();
        running.sort_by_key(|run| run.started_at_ms);
        let running: Vec<_> = running
            .into_iter()
            .filter_map(super::CheckActivity::from_run)
            .collect();
        let queued: Vec<_> = visible()
            .filter(|run| run.state == CheckState::Pending)
            .map(super::CheckActivity::queued)
            .collect();
        (!running.is_empty() || !queued.is_empty())
            .then_some(super::CheckStatus { running, queued })
    }

    fn record(&mut self, run: Arc<CheckRun>) {
        self.records.insert(run.id.clone(), run);
    }
}

/// Keep the executable selection with its review and history record until launch.
pub(super) struct PreparedCheck {
    pub(super) run: CheckRun,
    pub(super) bound: BoundInvocation,
}

struct AdmittedCheckRun {
    run: CheckRun,
    cancellation: Arc<CheckCancellation>,
    _workspace: super::reservation::CheckReservation,
}

/// A fix edits source, so it excludes every other use of the workspace.
fn repository_access(command: &CheckCommand) -> RepositoryAccess {
    match command.selection.operation {
        super::explicit::Operation::Fix => RepositoryAccess::Write,
        super::explicit::Operation::Check | super::explicit::Operation::Run => {
            RepositoryAccess::Read
        }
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

// Public supervisor runs launch real commands, so exercise progress updates in isolation.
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
pub(super) mod test_support {
    use super::*;

    /// Admit an exchange-owned tool check and let the caller deliver its collected result.
    pub(crate) fn hold_tool_check(
        runner: Arc<CheckSupervisor>,
        exchange: &crate::session::Exchange,
        run_id: &str,
    ) -> Result<impl FnOnce() -> Result<()> + use<>> {
        let mut run = runner.new_run(
            &runner.workspace,
            crate::session::timeline::TimelinePlacement::exchange(exchange),
            ConfigSnapshot::from_definitions(&runner.workspace, &[])?,
            None,
        )?;

        run.id = run_id.to_owned();
        let cancellation = runner.queue_tool(&run)?;
        Ok(move || {
            let mut result = run;
            result.state = CheckState::Passed;
            result.completed_at_ms = Some(result.started_at_ms.saturating_add(1));
            runner.persist_collected_run(&result, &cancellation)?;
            runner.update(&Arc::new(result))
        })
    }
}
