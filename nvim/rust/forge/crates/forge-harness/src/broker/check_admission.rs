//! Capture and revalidate automatic check work independently of the broker lock.

use std::sync::Arc;
use std::sync::atomic::Ordering;

use anyhow::{Context, Result, ensure};

use super::{AutomaticCheckStatus, CheckSettlement};
use super::{
    Exchange, ExchangeState, HarnessBroker, SessionEvent, TurnCancellationSignal, TurnCancelled,
    publication::SessionUpdateSink,
};
use crate::checks::{
    AutomaticChecks, CheckRun, CheckState, CheckSupervisor, PreparedCheckRun, RunRequest,
};
use crate::provider::InvocationScope;
use serde::Deserialize;
use serde_json::Value;

/// Own the inputs needed to refresh check discovery without borrowing broker state.
pub(crate) struct AutomaticCheckRefresh {
    supervisor: Arc<CheckSupervisor>,
    owner: crate::timeline::TimelineOwner,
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
    result: (Value, Vec<SessionEvent>),
}

/// Route an automatic check phase without retaining a broker borrow.
pub(crate) enum AutomaticCheckAction {
    Finish((Value, Vec<SessionEvent>)),
    /// Drain reopened execution evidence and refresh host prerequisites before recapturing.
    Revalidate,
    Refresh(AutomaticCheckRefresh),
    Run(Box<AutomaticCheckRun>),
    /// Deliver a blocked-check diagnostic before returning the completed result.
    Publish {
        update: Box<super::publication::SessionUpdate>,
        result: (Value, Vec<SessionEvent>),
    },
    Repair {
        prompt: forge_provider_api::forge::CheckRepair,
        change_owner: String,
    },
}

impl HarnessBroker {
    /// Distinguish workspaces without checks from a broken configured check set.
    pub(super) fn automatic_check_configuration_available(&self) -> Result<bool> {
        if crate::checks::ConfigSnapshot::load(std::path::Path::new(&self.session.workspace))
            .is_ok()
        {
            return Ok(true);
        }
        #[derive(Deserialize)]
        struct Configuration {
            configured: bool,
            error: Option<String>,
        }
        let configuration: Configuration =
            serde_json::from_value(self.check_runner.catalog(None)?)?;
        ensure!(
            !configuration.configured,
            "Automatic checks could not load configuration: {}",
            serde_json::to_string(&configuration.error)?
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
    ) -> (Value, Vec<SessionEvent>) {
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
        result: (Value, Vec<SessionEvent>),
        mode: crate::provider::PromptMode,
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
        result: (Value, Vec<SessionEvent>),
        mode: crate::provider::PromptMode,
        exchange: &Exchange,
    ) -> Result<(Option<AutomaticCheckTransaction>, AutomaticCheckAction)> {
        self.begin_automatic_checks_for(result, mode, Some(exchange), true)
    }

    fn begin_automatic_checks_for(
        &mut self,
        mut result: (Value, Vec<SessionEvent>),
        mode: crate::provider::PromptMode,
        interaction: Option<&Exchange>,
        foreground_finalizing: bool,
    ) -> Result<(Option<AutomaticCheckTransaction>, AutomaticCheckAction)> {
        if !matches!(
            mode,
            crate::provider::PromptMode::Chat
                | crate::provider::PromptMode::RequestChanges
                | crate::provider::PromptMode::GoalContinuation
        ) || self.check_setup
            || self.agent_coordinator.active_count() != 0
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
            result.0 = CheckSettlement::Deferred.attach(&result.0)?;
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
            || self.agent_coordinator.active_count() != 0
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
            || self.agent_coordinator.active_count() != 0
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
            tx.result.0 = CheckSettlement::Finished(AutomaticCheckStatus::Running {
                run_id: &run.id,
                state: run.state,
            })
            .attach(&tx.result.0)?;
            return Ok(AutomaticCheckAction::Finish(std::mem::take(&mut tx.result)));
        }
        if let Some(reason) = &tx.automatic.blocked {
            let update = super::publication::SessionUpdate::Diagnostic {
                diagnostic: super::publication::DiagnosticView {
                    kind: forge_provider_api::ProviderFailureKind::Unknown,
                    message: forge_provider_api::SanitizedMessage::new(reason.clone())
                        .expect("host diagnostic is nonempty"),
                    severity: super::publication::DiagnosticSeverity::Warning,
                    scope: crate::provider::EventScope::Binding {
                        thread_id: forge_provider_api::ThreadId::from(
                            crate::provider::ThreadOwner::root(&self.session.id),
                        ),
                    },
                    native_scope: forge_provider_api::WarningScope::Provider,
                },
            };
            tx.result.0 = CheckSettlement::Finished(AutomaticCheckStatus::Blocked {
                run_id: &run.id,
                blocked: reason,
            })
            .attach(&tx.result.0)?;
            if self.event_sink.is_some() {
                return Ok(AutomaticCheckAction::Publish {
                    update: Box::new(update),
                    result: std::mem::take(&mut tx.result),
                });
            }
            tx.result.1.push(self.event(
                "provider_event",
                super::publication::encode_session_update(&update)?,
            )?);
            return Ok(AutomaticCheckAction::Finish(std::mem::take(&mut tx.result)));
        }
        let Some(prompt) = repair else {
            self.observer.completion_queue.finish()?;
            tx.result.0 = CheckSettlement::Finished(AutomaticCheckStatus::Running {
                run_id: &run.id,
                state: run.state,
            })
            .attach(&tx.result.0)?;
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
        repaired: (Value, Vec<SessionEvent>),
    ) -> Result<AutomaticCheckAction> {
        #[derive(Deserialize)]
        struct RepairResponse {
            exchange: RepairedExchange,
        }
        #[derive(Deserialize)]
        struct RepairedExchange {
            id: String,
        }
        let repair_id = RepairResponse::deserialize(&repaired.0)
            .context("automatic repair response is missing its exchange")?
            .exchange
            .id;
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
            || self.agent_coordinator.active_count() != 0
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
        let interaction = self
            .store
            .load_exchange(&tx.exchange_id)?
            .ok_or_else(|| anyhow::anyhow!("automatic check exchange disappeared"))?;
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
            || self.agent_coordinator.active_count() != 0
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
            owner: crate::timeline::TimelineOwner::exchange(interaction),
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
                || crate::timeline::TimelineOwner::exchange(interaction) == capture.owner)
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
                    == Some(crate::exchange::ExchangeOutcome::Complete)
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

    /// Wait for an existing run or refresh discovery without holding the broker.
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

    /// Execute admitted checks independently of broker ownership.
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
    fn completed_exchange() -> Result<(
        tempfile::TempDir,
        tempfile::TempDir,
        HarnessBroker,
        Exchange,
    )> {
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
        std::fs::write(
            workspace.path().join(".forge.json"),
            serde_json::to_vec(&ProjectChecks {
                checks: vec![format],
            })?,
        )?;
        let mut broker = HarnessBroker::initialize(
            forge_test::provider::catalog(),
            crate::broker::test::initialize_request(
                workspace.path(),
                data.path(),
                "disabled-checks",
            ),
        )?;
        let mut exchange =
            super::super::test::completed_interaction("read-only", &broker.session.id, Vec::new());
        {
            exchange.phase = crate::exchange::ExchangePhase::Running;
            broker
                .store
                .save_allocated_exchange_opening(&mut exchange, None, None)?;
            let baseline = crate::checkpoint::CheckpointRecord {
                id: "format-verification-baseline".into(),
                session_id: broker.session.id.clone(),
                workspace: broker.session.workspace.clone(),
                head: "UNBORN".into(),
                tree: None,
                retained: None,
                file: Vec::new(),
                deleted: Vec::new(),
                checkout: Default::default(),
                excluded: Default::default(),
                created_at_ms: 1,
            };
            exchange.checkpoint_before = Some(broker.store.save_initial_checkpoint(
                &baseline,
                &exchange,
                &exchange.id,
            )?);
            exchange.check_owner = Some(exchange.id.clone());
            exchange.finish(crate::exchange::ExchangeOutcome::Complete, 2)?;
            broker.store.save_event_exchange_close(&exchange)?;
        }
        Ok((workspace, data, broker, exchange))
    }

    /// Match foreground check observations to the resident exchange and its check owner.
    #[test]
    fn foreground_checks_use_resident_state_with_history_reads_denied() -> Result<()> {
        use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

        let (_workspace, _data, mut broker, mut exchange) = completed_exchange()?;
        exchange.phase =
            crate::exchange::ExchangePhase::Finalizing(crate::exchange::ExchangeOutcome::Complete);
        let writer = broker.history_writer.clone();
        let deny_reads = |request: AuthContext<'_>| match request.action {
            AuthAction::Select => Authorization::Deny,
            _ => Authorization::Allow,
        };
        {
            let source = crate::broker::test::owner_fixture_connection(&broker);
            source.flush_prepared_statement_cache();
            source.authorizer(Some(deny_reads))?;
            let connection = writer.connection()?;
            connection.flush_prepared_statement_cache();
            connection.authorizer(Some(deny_reads))?;
        }
        let verified = (|| -> Result<()> {
            let (transaction, action) = broker.begin_foreground_automatic_checks(
                (Value::Object(Default::default()), Vec::new()),
                crate::provider::PromptMode::Chat,
                &exchange,
            )?;
            assert!(transaction.is_none());
            assert!(matches!(action, AutomaticCheckAction::Finish(_)));
            let capture = broker.capture_automatic_check(&exchange)?;
            assert!(matches!(
                broker
                    .admit_automatic_check(&exchange, broker.capture_automatic_check(&exchange)?)?,
                AutomaticCheckAdmission::Empty,
            ));
            let mut run = broker
                .check_runner
                .prepare_request(
                    capture.owner.clone(),
                    RunRequest::default(),
                    None,
                    broker.session.shell,
                    "Fixture check completion".into(),
                )?
                .into_record();
            run.state = CheckState::Passed;
            run.completed_at_ms = Some(run.started_at_ms.saturating_add(1));
            assert!(
                broker
                    .commit_automatic_check(
                        &exchange,
                        AutomaticCheckResult {
                            capture,
                            run: run.clone()
                        },
                    )?
                    .is_some()
            );

            let capture = broker.capture_automatic_check(&exchange)?;
            exchange.check_owner = Some("different-check-owner".into());
            assert!(
                broker
                    .commit_automatic_check(&exchange, AutomaticCheckResult { capture, run },)?
                    .is_none()
            );
            Ok(())
        })();
        crate::broker::test::owner_fixture_connection(&broker)
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        writer
            .connection()?
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
        verified
    }
}
