//! Capture and revalidate automatic check work independently of the session state lock.

use std::sync::Arc;
use std::sync::atomic::Ordering;

use crate::error::{Context, Result, ensure};

use super::CommandReply;
use super::{AutomaticCheckStatus, CheckSettlement};
use super::{
    Exchange, ExchangeState, SessionEvent, SessionState, TurnCancellationSignal, TurnCancelled,
    publication::SessionUpdateSink,
};
use crate::session::checks::{
    AutomaticChecks, CheckRun, CheckState, CheckSupervisor, PreparedCheckRun, RunRequest,
};
use crate::session::provider::InvocationScope;

/// Own the inputs needed to refresh check discovery without borrowing session state.
pub(crate) struct AutomaticCheckRefresh {
    supervisor: Arc<CheckSupervisor>,
    owner: crate::session::updates::TimelineOwner,
    exchange_id: String,
    change_owner: Option<String>,
    scope: Option<InvocationScope>,
    foreground_finalizing: bool,
    shell: crate::session::CheckShell,
    sink: Option<SessionUpdateSink>,
    cancelled: Arc<TurnCancellationSignal>,
}

/// Record whether an existing check is still running or discovery is ready.
pub(crate) enum AutomaticCheckRefreshResult {
    Running(AutomaticCheckRefresh),
    Ready(AutomaticCheckRefresh),
}

/// Own one admitted check process and its revision evidence.
pub(crate) struct AutomaticCheckRun {
    capture: AutomaticCheckRefresh,
    run: PreparedCheckRun,
}

/// Record one completed check without allowing it to settle a newer execution.
pub(crate) struct AutomaticCheckResult {
    capture: AutomaticCheckRefresh,
    run: CheckRun,
}

/// Distinguish invalidated work from a prepared check or an empty selection.
pub(crate) enum AutomaticCheckAdmission {
    Stale,
    Empty,
    Run(Box<AutomaticCheckRun>),
}

/// Own automatic validation state while refresh and check processes run independently.
pub(crate) struct AutomaticCheckTransaction {
    exchange_id: String,
    foreground_finalizing: bool,
    automatic: AutomaticChecks,
    change_owner: String,
    result: (CommandReply, Vec<SessionEvent>),
}

/// Route an automatic check phase without retaining a session state borrow.
pub(crate) enum AutomaticCheckAction {
    Finish((CommandReply, Vec<SessionEvent>)),
    /// Drain reopened execution evidence and refresh host prerequisites before recapturing.
    Revalidate,
    Refresh(AutomaticCheckRefresh),
    Run(Box<AutomaticCheckRun>),
    /// Deliver a blocked-check diagnostic before returning the completed result.
    Publish {
        update: Box<super::publication::SessionUpdate>,
        result: (CommandReply, Vec<SessionEvent>),
    },
    Repair {
        prompt: forge_provider_api::forge::CheckRepair,
        change_owner: String,
    },
}

impl SessionState {
    /// Distinguish workspaces without checks from a broken configured check set.
    pub(super) fn automatic_check_configuration_available(&self) -> Result<bool> {
        if crate::session::checks::ConfigSnapshot::load(std::path::Path::new(
            &self.session.workspace,
        ))
        .is_ok()
        {
            return Ok(true);
        }
        let configuration = self.check_runner.catalog(None)?;
        ensure!(
            !configuration.configured,
            "Automatic checks could not load configuration: {}",
            serde_json::to_string(&configuration.error())?
        );
        Ok(false)
    }

    /// Load the explicitly selected saved exchange for standalone check completion.
    pub(super) fn saved_automatic_check_exchange(
        &self,
        tx: &AutomaticCheckTransaction,
    ) -> Result<Option<Exchange>> {
        self.store.load_exchange(&tx.exchange_id)
    }

    /// Retain response events while an invalidated check revalidates host prerequisites.
    pub(crate) fn take_automatic_check_result(
        &self,
        tx: &mut AutomaticCheckTransaction,
    ) -> (CommandReply, Vec<SessionEvent>) {
        std::mem::take(&mut tx.result)
    }

    /// Record the exchange that owns the pending automatic repair before dispatch.
    pub(crate) fn record_automatic_repair_exchange(
        &self,
        tx: &mut AutomaticCheckTransaction,
        exchange: &Exchange,
        owner: &str,
    ) -> Result<()> {
        ensure!(
            tx.change_owner == owner && exchange.check_owner.as_deref() == Some(owner),
            "automatic repair owner changed"
        );
        tx.automatic.repair_exchange = Some(exchange.id.clone());
        tx.automatic.save()
    }

    /// Select and capture automatic completion checks after their host prerequisites settle.
    pub(crate) fn begin_automatic_checks(
        &mut self,
        result: (CommandReply, Vec<SessionEvent>),
        mode: crate::session::provider::PromptMode,
        exchange_id: Option<&str>,
    ) -> Result<(Option<AutomaticCheckTransaction>, AutomaticCheckAction)> {
        let exchange = match exchange_id {
            Some(id) => self.store.load_exchange(id)?,
            None => self.store.latest_exchange(&self.session.id)?,
        };
        self.begin_automatic_checks_for(result, mode, exchange.as_ref(), false)
    }

    /// Reserve checks inside the foreground settlement while its exchange remains finalizing.
    pub(crate) fn begin_foreground_automatic_checks(
        &mut self,
        result: (CommandReply, Vec<SessionEvent>),
        mode: crate::session::provider::PromptMode,
        exchange: &Exchange,
    ) -> Result<(Option<AutomaticCheckTransaction>, AutomaticCheckAction)> {
        self.begin_automatic_checks_for(result, mode, Some(exchange), true)
    }

    fn begin_automatic_checks_for(
        &mut self,
        mut result: (CommandReply, Vec<SessionEvent>),
        mode: crate::session::provider::PromptMode,
        interaction: Option<&Exchange>,
        foreground_finalizing: bool,
    ) -> Result<(Option<AutomaticCheckTransaction>, AutomaticCheckAction)> {
        if !matches!(
            mode,
            crate::session::provider::PromptMode::Chat
                | crate::session::provider::PromptMode::RequestChanges
                | crate::session::provider::PromptMode::GoalContinuation
        ) || self.check_setup
            || self.questions.snapshot()?.required_pending()
            || self.task_controller.current()?.is_some()
        {
            return Ok((None, AutomaticCheckAction::Finish(result)));
        }
        let Some(interaction) = interaction else {
            return Ok((None, AutomaticCheckAction::Finish(result)));
        };
        if !self.check_exchange_ready(interaction, foreground_finalizing)
            || interaction.awaiting_input()
            || interaction.check_setup.is_some()
        {
            return Ok((None, AutomaticCheckAction::Finish(result)));
        }
        let desired = self.automatic_check_settings(foreground_finalizing)?;
        if !desired.automatic_checks_enabled() {
            self.observer.completion_queue.finish()?;
            return Ok((None, AutomaticCheckAction::Finish(result)));
        }
        if !self.automatic_check_configuration_available()? {
            return Ok((None, AutomaticCheckAction::Finish(result)));
        }
        let Some(change_owner) = interaction.check_owner.clone() else {
            return Ok((None, AutomaticCheckAction::Finish(result)));
        };
        let mut automatic = AutomaticChecks::open(&self.check_runner.root, &change_owner)?;
        if self
            .observer
            .completion_queue
            .defer(desired.check_timing.unwrap_or_default(), &change_owner)?
        {
            automatic.pending = true;
            automatic.save()?;
            CheckSettlement::Deferred {
                checks_deferred: true,
            }
            .attach(&mut result.0)?;
            return Ok((None, AutomaticCheckAction::Finish(result)));
        }
        let refresh = self.capture_automatic_check(interaction)?;
        Ok((
            Some(AutomaticCheckTransaction {
                exchange_id: interaction.id.clone(),
                foreground_finalizing,
                automatic,
                change_owner,
                result,
            }),
            AutomaticCheckAction::Refresh(refresh),
        ))
    }

    /// Revalidate a completed discovery before admitting a check process.
    pub(crate) fn apply_automatic_check_refresh(
        &mut self,
        tx: &mut AutomaticCheckTransaction,
        interaction: &Exchange,
        refresh: AutomaticCheckRefreshResult,
    ) -> Result<AutomaticCheckAction> {
        if self.task_controller.current()?.is_some()
            || self.questions.snapshot()?.required_pending()
        {
            return Ok(AutomaticCheckAction::Revalidate);
        }
        let desired = self.automatic_check_settings(tx.foreground_finalizing)?;
        if !desired.automatic_checks_enabled() {
            tx.automatic.pending = false;
            tx.automatic.blocked = None;
            tx.automatic.delivered.clear();
            tx.automatic.repair_prompt = None;
            tx.automatic.repair_exchange = None;
            tx.automatic.save()?;
            self.observer.completion_queue.finish()?;
            return Ok(AutomaticCheckAction::Finish(std::mem::take(&mut tx.result)));
        }
        let capture = match refresh {
            AutomaticCheckRefreshResult::Running(capture) => {
                return Ok(
                    if self.automatic_check_current(interaction, &capture, true) {
                        AutomaticCheckAction::Refresh(capture)
                    } else {
                        AutomaticCheckAction::Revalidate
                    },
                );
            }
            AutomaticCheckRefreshResult::Ready(capture) => capture,
        };
        match self.admit_automatic_check(interaction, capture)? {
            AutomaticCheckAdmission::Stale => Ok(AutomaticCheckAction::Revalidate),
            AutomaticCheckAdmission::Empty => {
                self.observer.completion_queue.finish()?;
                tx.automatic.pending = false;
                tx.automatic.blocked = None;
                tx.automatic.delivered.clear();
                tx.automatic.repair_prompt = None;
                tx.automatic.repair_exchange = None;
                tx.automatic.save()?;
                Ok(AutomaticCheckAction::Finish(std::mem::take(&mut tx.result)))
            }
            AutomaticCheckAdmission::Run(run) => {
                tx.automatic.pending = true;
                tx.automatic.save()?;
                Ok(AutomaticCheckAction::Run(run))
            }
        }
    }

    /// Apply current check evidence or schedule another round after invalidation.
    pub(crate) fn apply_automatic_check_result(
        &mut self,
        tx: &mut AutomaticCheckTransaction,
        interaction: &Exchange,
        result: AutomaticCheckResult,
    ) -> Result<AutomaticCheckAction> {
        if self.task_controller.current()?.is_some()
            || self.questions.snapshot()?.required_pending()
        {
            return Ok(AutomaticCheckAction::Revalidate);
        }
        let Some(run) = self.commit_automatic_check(interaction, result)? else {
            return Ok(AutomaticCheckAction::Revalidate);
        };
        if run.state == CheckState::Interrupted {
            return Err(TurnCancelled.into());
        }
        let desired = self.automatic_check_settings(tx.foreground_finalizing)?;
        if !desired.automatic_checks_enabled() {
            tx.automatic.pending = false;
            tx.automatic.blocked = None;
            tx.automatic.delivered.clear();
            tx.automatic.repair_prompt = None;
            tx.automatic.repair_exchange = None;
            tx.automatic.save()?;
            self.observer.completion_queue.finish()?;
            return Ok(AutomaticCheckAction::Finish(std::mem::take(&mut tx.result)));
        }
        if run.state == CheckState::Stale {
            return Ok(AutomaticCheckAction::Refresh(
                self.capture_automatic_check(interaction)?,
            ));
        }
        let repair = tx.automatic.observe(&run)?;
        if matches!(run.state, CheckState::Stopped | CheckState::ExecutionError) {
            CheckSettlement::Finished {
                automatic_checks: AutomaticCheckStatus::Running {
                    run_id: run.id.to_string(),
                    state: run.state,
                },
            }
            .attach(&mut tx.result.0)?;
            return Ok(AutomaticCheckAction::Finish(std::mem::take(&mut tx.result)));
        }
        if let Some(reason) = &tx.automatic.blocked {
            let update = super::publication::SessionUpdate::Diagnostic {
                diagnostic: super::publication::DiagnosticView {
                    kind: forge_provider_api::ProviderFailureKind::Unknown,
                    message: forge_provider_api::SanitizedMessage::new(reason.clone())
                        .expect("host diagnostic is nonempty"),
                    severity: super::publication::DiagnosticSeverity::Warning,
                    scope: crate::session::provider::EventScope::Binding {
                        thread_id: forge_provider_api::ThreadId::from(
                            crate::session::provider::ThreadOwner::root(&self.session.id),
                        ),
                    },
                    native_scope: forge_provider_api::WarningScope::Provider,
                },
            };
            CheckSettlement::Finished {
                automatic_checks: AutomaticCheckStatus::Blocked {
                    run_id: run.id.to_string(),
                    blocked: reason.to_owned(),
                },
            }
            .attach(&mut tx.result.0)?;
            if self.event_sink.is_some() {
                return Ok(AutomaticCheckAction::Publish {
                    update: Box::new(update),
                    result: std::mem::take(&mut tx.result),
                });
            }
            tx.result.1.push(self.event(
                forge_protocol::contract::SessionEventName::ProviderEvent,
                &update,
            )?);
            return Ok(AutomaticCheckAction::Finish(std::mem::take(&mut tx.result)));
        }
        let Some(prompt) = repair else {
            self.observer.completion_queue.finish()?;
            CheckSettlement::Finished {
                automatic_checks: AutomaticCheckStatus::Running {
                    run_id: run.id.to_string(),
                    state: run.state,
                },
            }
            .attach(&mut tx.result.0)?;
            return Ok(AutomaticCheckAction::Finish(std::mem::take(&mut tx.result)));
        };
        Ok(AutomaticCheckAction::Repair {
            prompt,
            change_owner: tx.change_owner.clone(),
        })
    }

    /// Record a completed repair and either resume checking or return its pending interaction.
    pub(crate) fn apply_automatic_check_repair(
        &mut self,
        tx: &mut AutomaticCheckTransaction,
        latest: &Exchange,
        repaired: (CommandReply, Vec<SessionEvent>),
    ) -> Result<AutomaticCheckAction> {
        let repair_id = repaired
            .0
            .exchange_id()
            .context("automatic repair response is missing its exchange")?;
        ensure!(
            latest.id == repair_id && latest.check_owner.as_deref() == Some(&tx.change_owner),
            "automatic repair owner changed"
        );
        tx.result.0 = repaired.0;
        tx.result.1.extend(repaired.1);
        tx.automatic.repair_exchange = Some(latest.id.clone());
        tx.automatic.save()?;
        if !self.check_exchange_ready(latest, tx.foreground_finalizing)
            || latest.awaiting_input()
            || self.questions.snapshot()?.required_pending()
            || self.task_controller.current()?.is_some()
        {
            return Ok(AutomaticCheckAction::Finish(std::mem::take(&mut tx.result)));
        }
        tx.exchange_id.clone_from(&latest.id);
        Ok(AutomaticCheckAction::Refresh(
            self.capture_automatic_check(latest)?,
        ))
    }

    /// Refresh an invalidated check only after reopened work has settled on its original exchange.
    pub(crate) fn revalidate_automatic_checks(
        &self,
        tx: &mut AutomaticCheckTransaction,
    ) -> Result<AutomaticCheckAction> {
        let desired = self.automatic_check_settings(false)?;
        if !desired.automatic_checks_enabled() {
            tx.automatic.pending = false;
            tx.automatic.blocked = None;
            tx.automatic.delivered.clear();
            tx.automatic.repair_prompt = None;
            tx.automatic.repair_exchange = None;
            tx.automatic.save()?;
            self.observer.completion_queue.finish()?;
            return Ok(AutomaticCheckAction::Finish(std::mem::take(&mut tx.result)));
        }
        let interaction = self.store.load_exchange(&tx.exchange_id)?.ok_or_else(|| {
            crate::error::HarnessError::Rejected("automatic check exchange disappeared".to_owned())
        })?;
        let foreground_finalizing = tx.foreground_finalizing;
        if !foreground_finalizing
            && interaction
                .turn
                .last()
                .is_some_and(|turn| self.host_settlement.is_settling(&turn.provider().scope))
        {
            return Ok(AutomaticCheckAction::Revalidate);
        }
        if !self.check_exchange_ready(&interaction, foreground_finalizing)
            || interaction.awaiting_input()
            || interaction.check_owner.as_deref() != Some(tx.change_owner.as_str())
            || self.questions.snapshot()?.required_pending()
            || self.task_controller.current()?.is_some()
        {
            return Ok(AutomaticCheckAction::Finish(std::mem::take(&mut tx.result)));
        }
        Ok(AutomaticCheckAction::Refresh(
            self.capture_automatic_check(&interaction)?,
        ))
    }
    /// Capture the exchange and execution revision before starting check discovery.
    pub(crate) fn capture_automatic_check(
        &self,
        interaction: &Exchange,
    ) -> Result<AutomaticCheckRefresh> {
        let scope = interaction
            .turn
            .last()
            .map(|turn| turn.provider().scope.clone());

        Ok(AutomaticCheckRefresh {
            supervisor: self.check_runner.clone(),
            owner: crate::session::updates::TimelineOwner::exchange(interaction),
            exchange_id: interaction.id.clone(),
            change_owner: interaction.check_owner.clone(),
            scope,
            foreground_finalizing: interaction.state() == ExchangeState::Finalizing,
            shell: self.session.shell,
            sink: self.event_sink.clone(),
            cancelled: self.turn_cancellation.capture(),
        })
    }

    /// Admit refreshed checks only if the captured execution is still current.
    pub(crate) fn admit_automatic_check(
        &self,
        interaction: &Exchange,
        capture: AutomaticCheckRefresh,
    ) -> Result<AutomaticCheckAdmission> {
        if !self.automatic_check_current(interaction, &capture, true) {
            return Ok(AutomaticCheckAdmission::Stale);
        }
        if capture.cancelled.requested.load(Ordering::Acquire) {
            return Err(TurnCancelled.into());
        }
        let desired = self.automatic_check_settings(capture.foreground_finalizing)?;
        if !desired.automatic_checks_enabled() {
            return Ok(AutomaticCheckAdmission::Empty);
        }
        let mut run = capture.supervisor.prepare_request(
            capture.owner.clone(),
            RunRequest::default(),
            None,
            capture.shell,
            "Automatic completion checks".into(),
        )?;
        if !run
            .commands
            .iter()
            .any(|command| command.state != CheckState::Skipped)
        {
            return Ok(AutomaticCheckAdmission::Empty);
        }
        run.context.automatic = true;
        Ok(AutomaticCheckAdmission::Run(Box::new(AutomaticCheckRun {
            capture,
            run,
        })))
    }

    /// Reject check evidence if reopening changed its execution before the result arrived.
    pub(crate) fn commit_automatic_check(
        &self,
        interaction: &Exchange,
        result: AutomaticCheckResult,
    ) -> Result<Option<CheckRun>> {
        if !self.automatic_check_current(interaction, &result.capture, false) {
            return Ok(None);
        }
        ensure!(
            !result.capture.cancelled.requested.load(Ordering::Acquire),
            TurnCancelled
        );
        Ok(Some(result.run))
    }

    fn automatic_check_current(
        &self,
        interaction: &Exchange,
        capture: &AutomaticCheckRefresh,
        check_timeline: bool,
    ) -> bool {
        interaction.session_id == self.session.id
            && interaction.id == capture.exchange_id
            && interaction.check_owner == capture.change_owner
            && (!capture.foreground_finalizing || self.check_exchange_ready(interaction, true))
            && (!check_timeline
                || crate::session::updates::TimelineOwner::exchange(interaction) == capture.owner)
            && interaction.turn.last().map(|turn| &turn.provider().scope) == capture.scope.as_ref()
            && (capture.foreground_finalizing
                || capture
                    .scope
                    .as_ref()
                    .is_none_or(|scope| !self.host_settlement.is_settling(scope)))
    }

    fn automatic_check_settings(
        &self,
        foreground_finalizing: bool,
    ) -> Result<crate::settings::PortableSettings> {
        if foreground_finalizing {
            return self.observer.resident_settings();
        }
        let settings = self.store.open_settings_for_history()?;
        Ok(settings
            .get(
                &self.session.workspace,
                &self.session.id,
                &self.session.provider,
            )?
            .desired)
    }

    fn check_exchange_ready(&self, interaction: &Exchange, foreground_finalizing: bool) -> bool {
        if foreground_finalizing {
            interaction.state() == ExchangeState::Finalizing
                && interaction.finalization_outcome()
                    == Some(crate::session::ExchangeOutcome::Complete)
        } else {
            interaction.state() == ExchangeState::Complete
        }
    }
}

impl AutomaticCheckRefresh {
    /// Publish this captured exchange's check progress through the detached owner's stream.
    pub(super) fn publish_to(&mut self, sink: SessionUpdateSink) {
        self.sink = Some(sink);
    }

    /// Wait for an existing run or refresh discovery without holding the session state.
    pub(crate) async fn run(self) -> Result<AutomaticCheckRefreshResult> {
        if self.cancelled.requested.load(Ordering::Acquire) {
            return Err(TurnCancelled.into());
        }
        if let Some(id) = self.supervisor.active()? {
            self.supervisor.status(&id, 30_000, false).await?;
            if self.supervisor.active()?.is_some() {
                return Ok(AutomaticCheckRefreshResult::Running(self));
            }
        }
        Ok(AutomaticCheckRefreshResult::Ready(self))
    }
}

/// Interrupt only the automatic check run captured by this owner stage.
pub(crate) struct AutomaticCheckCancellation {
    supervisor: Arc<CheckSupervisor>,
    run_id: String,
    cancelled: Arc<TurnCancellationSignal>,
}

impl AutomaticCheckCancellation {
    /// Close dispatch and request process interruption without claiming collection.
    pub(crate) fn cancel(&self) -> Result<()> {
        self.cancelled.request();
        self.supervisor.cancel_if_active(&self.run_id)?;
        Ok(())
    }
}

impl AutomaticCheckRun {
    /// Capture interruption authority before the owner dispatches the check worker.
    pub(crate) fn cancellation(&self) -> AutomaticCheckCancellation {
        AutomaticCheckCancellation {
            supervisor: Arc::clone(&self.capture.supervisor),
            run_id: self.run.id.clone(),
            cancelled: Arc::clone(&self.capture.cancelled),
        }
    }

    /// Execute admitted checks independently of session state ownership.
    pub(crate) async fn run(self) -> Result<AutomaticCheckResult> {
        let run = self
            .capture
            .supervisor
            .run(
                self.run,
                self.capture.sink.clone(),
                Some(self.capture.cancelled.subscribe()),
                None,
            )
            .await?;
        Ok(AutomaticCheckResult {
            capture: self.capture,
            run,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Prepare a completed exchange whose checks can be observed with SQL reads denied.
    fn completed_exchange() -> Result<(tempfile::TempDir, tempfile::TempDir, SessionState, Exchange)>
    {
        let workspace = tempfile::tempdir()?;
        let data = tempfile::tempdir()?;
        use forge_checks::explicit::{Command, Definition, Mapping, Mappings, SelectorType};
        #[derive(serde::Serialize)]
        struct ProjectChecks {
            checks: Vec<Definition>,
        }
        let check = Mappings {
            select: vec![
                Mapping {
                    selector: SelectorType::All,
                    description: None,
                    argv: vec!["unused".into()],
                },
                Mapping {
                    selector: SelectorType::File,
                    description: None,
                    argv: vec!["unused".into(), "{path}".into()],
                },
            ],
        };
        let format = Definition::for_command("format", Command::Format { check, fix: None })?;
        std::fs::create_dir(workspace.path().join(".forge"))?;
        let source = toml::to_string(&ProjectChecks {
            checks: vec![format],
        })
        .map_err(std::io::Error::other)?;
        std::fs::write(workspace.path().join(".forge/checks.toml"), source)?;
        let mut session_state = SessionState::initialize(
            forge_provider_fixtures::catalog(),
            crate::session::state::test::initialize_request(
                workspace.path(),
                data.path(),
                "disabled-checks",
            ),
        )?;
        let mut exchange = super::super::test::completed_interaction(
            "read-only",
            &session_state.session.id,
            Vec::new(),
        );
        {
            exchange.phase = crate::session::ExchangePhase::Running;
            session_state
                .store
                .save_allocated_exchange_opening(&mut exchange, None, None)?;
            let baseline = crate::session::checkpoints::CheckpointRecord {
                id: "format-verification-baseline".into(),
                session_id: session_state.session.id.clone(),
                workspace: session_state.session.workspace.clone(),
                head: "UNBORN".into(),
                tree: None,
                retained: None,
                file: Vec::new(),
                deleted: Vec::new(),
                checkout: Default::default(),
                excluded: Default::default(),
                created_at_ms: 1,
            };
            exchange.checkpoint_before = Some(session_state.store.save_initial_checkpoint(
                &baseline,
                &exchange,
                &exchange.id,
            )?);
            exchange.check_owner = Some(exchange.id.clone());
            exchange.finish(crate::session::ExchangeOutcome::Complete, 2)?;
            session_state.store.save_event_exchange_close(&exchange)?;
        }
        Ok((workspace, data, session_state, exchange))
    }

    /// Match foreground check observations to the resident exchange and its check owner.
    #[test]
    fn foreground_checks_use_resident_state_with_history_reads_denied() -> Result<()> {
        use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

        let (_workspace, _data, mut session_state, mut exchange) = completed_exchange()?;
        exchange.phase =
            crate::session::ExchangePhase::Finalizing(crate::session::ExchangeOutcome::Complete);
        let writer = session_state.history_writer.clone();
        let deny_reads = |request: AuthContext<'_>| match request.action {
            AuthAction::Select => Authorization::Deny,
            _ => Authorization::Allow,
        };
        {
            let source = crate::session::state::test::owner_fixture_connection(&session_state);
            source.flush_prepared_statement_cache();
            source.authorizer(Some(deny_reads))?;
            let connection = writer.connection()?;
            connection.flush_prepared_statement_cache();
            connection.authorizer(Some(deny_reads))?;
        }
        let verified = (|| -> Result<()> {
            let (transaction, action) = session_state.begin_foreground_automatic_checks(
                (CommandReply::Empty, Vec::new()),
                crate::session::provider::PromptMode::Chat,
                &exchange,
            )?;
            assert!(transaction.is_none());
            assert!(matches!(action, AutomaticCheckAction::Finish(_)));
            let capture = session_state.capture_automatic_check(&exchange)?;
            assert!(matches!(
                session_state.admit_automatic_check(
                    &exchange,
                    session_state.capture_automatic_check(&exchange)?
                )?,
                AutomaticCheckAdmission::Empty,
            ));
            let mut run = session_state
                .check_runner
                .prepare_request(
                    capture.owner.clone(),
                    RunRequest::default(),
                    None,
                    session_state.session.shell,
                    "Fixture check completion".into(),
                )?
                .into_record();
            run.state = CheckState::Passed;
            run.completed_at_ms = Some(run.started_at_ms.saturating_add(1));
            assert!(
                session_state
                    .commit_automatic_check(
                        &exchange,
                        AutomaticCheckResult {
                            capture,
                            run: run.clone()
                        },
                    )?
                    .is_some()
            );

            let capture = session_state.capture_automatic_check(&exchange)?;
            exchange.check_owner = Some("different-check-owner".into());
            assert!(
                session_state
                    .commit_automatic_check(&exchange, AutomaticCheckResult { capture, run },)?
                    .is_none()
            );
            Ok(())
        })();
        crate::session::state::test::owner_fixture_connection(&session_state)
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        writer
            .connection()?
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        verified
    }
}
