//! Apply one change between turns. Commands and queued input share settings validation,
//! pausing, and compaction. Each caller decides what to send afterwards.

use std::pin::Pin;
use std::time::Duration;

use futures_util::future::{BoxFuture, MaybeDone, maybe_done};
use tokio::sync::OwnedSemaphorePermit;

use super::command::{CommandError, ContextCompactionId, SessionConfigurationPatch};
use super::compaction::{self, Compaction};
use super::error::{OperationError, StopError};
use super::provider::{ExchangeId, ProviderReadGuard, tool_admission::WriteScopeDrain};
use super::provider_slot::ProviderPermit;
use super::services::SessionServices;
use super::settings::{self, ModelList, SettingsCheck, SettingsWrite};
use super::turn_stop::{
    PAUSE, StopEvent, StopOutcome, StopProgress, StopPurpose, StoppedWork, TurnStatus, TurnStop,
    Unrecorded,
};
use super::{EditorUpdate, PolicyBaseline, Session, ValidatedSettings};

pub(super) const SETTINGS_LIMIT: Duration = Duration::from_secs(30);

pub(super) enum Change {
    Settings(Box<SessionConfigurationPatch>),
    Compact,
    Pause(StopPurpose),
}

pub(super) enum Changed {
    Settings,
    Compacted(Result<ContextCompactionId, OperationError>),
    Paused,
    Closing,
}

/// Retain the leases across validation, pause, commit, and the caller's handoff.
pub(super) struct TurnChange {
    pub(super) stop: TurnStop,
    pub(super) permit: Option<OwnedSemaphorePermit>,
    pub(super) provider: Option<ProviderReadGuard>,
    pub(super) slot: Option<ProviderPermit>,
    pub(super) exchange: Option<ExchangeId>,
    pub(super) policy: Option<PolicyBaseline>,
    pub(super) writes: Option<WriteScopeDrain>,
    stage: Stage,
}

type Progress = Result<Option<Changed>, OperationError>;
type SlotClaim = MaybeDone<BoxFuture<'static, Result<ProviderPermit, OperationError>>>;

enum Stage {
    Start(Change),
    Models(ModelList, Validation),
    Draining {
        patch: Box<SessionConfigurationPatch>,
        result: Option<crate::error::Result<()>>,
    },
    Pausing(Change),
    TakingSlot(SlotClaim, Change),
    Writing(SettingsWrite),
    Compacting(Compaction),
    Idle,
}

enum Validation {
    SelectStop(Box<SessionConfigurationPatch>),
    Apply,
}

impl TurnChange {
    pub(super) fn new(stop: TurnStop) -> Self {
        Self {
            stop,
            stage: Stage::Idle,
            permit: None,
            provider: None,
            slot: None,
            exchange: None,
            policy: None,
            writes: None,
        }
    }

    /// Reuse any existing pause when input carries both settings and content.
    pub(super) fn then(&mut self, action: Change) {
        self.stage = Stage::Start(action);
    }

    pub(super) fn waiting_for_pause(&self) -> bool {
        matches!(self.stage, Stage::Start(_) | Stage::Pausing(_) | Stage::TakingSlot(..))
    }

    pub(super) async fn next(&mut self, status: TurnStatus) -> StopEvent {
        match &mut self.stage {
            Stage::Start(_) => StopEvent::Ready,
            Stage::Pausing(_) => self.stop.next(status).await,
            Stage::Models(models, _) => self.stop.wait_for(models.ready()).await,
            Stage::TakingSlot(slot, _) => self.stop.wait_for(slot).await,
            Stage::Writing(write) => self.stop.wait_for(write.ready()).await,
            Stage::Compacting(job) => self.stop.wait_for(job.ready()).await,
            Stage::Draining { result, .. } => {
                let writes = self.writes.as_ref().expect("write admission is closed");
                *result = Some(tokio::select! {
                    biased;
                    settled = writes.settled() => settled,
                    () = std::future::ready(()), if matches!(status, TurnStatus::Idle | TurnStatus::Blocked) => Ok(()),
                });
                StopEvent::Ready
            }
            Stage::Idle => std::future::pending().await,
        }
    }

    pub(super) fn update(
        &mut self,
        event: StopEvent,
        status: TurnStatus,
        live: &mut Session,
        services: &SessionServices,
        events: &mut Vec<EditorUpdate>,
        closing: bool,
    ) -> Progress {
        if matches!(event, StopEvent::Overdue) {
            return Err(self.stop.timeout(live));
        }
        if let Stage::Compacting(job) = &mut self.stage {
            // Keep the attempt on a refused save so cleanup can retry it.
            let (updates, result) = job.save(live).map_err(OperationError::Domain)?;
            self.stage = Stage::Idle;
            self.stop.send_updates(updates);
            self.stop.remove_limit();
            return Ok(Some(Changed::Compacted(result)));
        }
        let stage = std::mem::replace(&mut self.stage, Stage::Idle);
        if let Stage::Pausing(change) = stage {
            match self.stop.update(event, status, live, services)? {
                StopProgress::Waiting { events: changed } => {
                    self.stage = Stage::Pausing(change);
                    events.extend(changed);
                    return Ok(None);
                }
                StopProgress::Finished(StopOutcome::Paused { exchange }) => self.exchange = exchange,
                StopProgress::Finished(StopOutcome::Cancelled) => unreachable!("a change only pauses"),
            }
            return self.paused(change, live, services, closing);
        }
        if closing && !matches!(stage, Stage::Writing(_)) {
            return Ok(Some(Changed::Closing));
        }
        match stage {
            Stage::Start(change) => self.start(change, status, live, services),
            Stage::Models(models, validation) => {
                let settings = models.validate(live).map_err(settings::settings_error)?;
                self.checked(settings, validation, status, live, services)
            }
            Stage::Draining { patch, result: Some(result) } => {
                result.map_err(OperationError::Domain)?;
                self.drain_finished(patch, status, live)
            }
            Stage::TakingSlot(mut slot, change) => {
                self.slot = Some(Pin::new(&mut slot).take_output().expect("slot is ready")?);
                self.after_pause(change, live)
            }
            Stage::Writing(write) => {
                write.save(live, self.stop.deadline()).map_err(settings::settings_error)?;
                Ok(Some(Changed::Settings))
            }
            _ => unreachable!("only ready changes are applied"),
        }
    }

    fn start(
        &mut self,
        change: Change,
        status: TurnStatus,
        live: &mut Session,
        services: &SessionServices,
    ) -> Progress {
        let purpose = match change {
            Change::Settings(patch) => {
                if self.stop.is_input() {
                    self.stop.limit_work(SETTINGS_LIMIT, || OperationError::JobDeadline);
                }
                let check = settings::check_settings(live, &patch, self.stop.deadline())
                    .map_err(settings::settings_error)?;
                return match check {
                    SettingsCheck::Checked(settings) => {
                        self.checked(settings, Validation::SelectStop(patch), status, live, services)
                    }
                    SettingsCheck::Load(models) => {
                        self.stage = Stage::Models(models, Validation::SelectStop(patch));
                        Ok(None)
                    }
                };
            }
            Change::Compact => {
                compaction::check_compaction(live)?;
                PAUSE
            }
            Change::Pause(purpose) => purpose,
        };
        if self.stop.began() {
            return self.after_pause(change, live);
        }
        self.pause(change, purpose, &status)
    }

    fn checked(
        &mut self,
        settings: Box<ValidatedSettings>,
        validation: Validation,
        status: TurnStatus,
        live: &mut Session,
        services: &SessionServices,
    ) -> Progress {
        if let Validation::SelectStop(patch) = validation
            && let Some(purpose) = settings::required_stop(&settings)
        {
            if purpose == StopPurpose::WriteScope && !self.stop.is_input() {
                return self.drain_writes(patch, status, live, services);
            }
            return self.pause(Change::Settings(patch), purpose, &status);
        }
        self.apply_settings(live, settings)
    }

    /// Let already admitted writes finish under their original scope. The fence stays
    /// in place until the new scope is committed, even when the old turn ends first.
    fn drain_writes(
        &mut self,
        patch: Box<SessionConfigurationPatch>,
        status: TurnStatus,
        live: &mut Session,
        services: &SessionServices,
    ) -> Progress {
        self.policy.get_or_insert_with(|| super::provider_settings::permission_baseline(live));
        let TurnStatus::Running(turn) = &status else {
            return self.drain_finished(patch, status, live);
        };
        let admission = services.provider_events.current().tool_admission(turn)
            .map_err(|error| OperationError::Domain(error.into()))?
            .ok_or(OperationError::ProviderUnavailable)?;
        self.writes = Some(admission.drain_write_scope().map_err(OperationError::Domain)?);
        self.stop.allow_stop();
        self.stop.remove_limit();
        self.stage = Stage::Draining { patch, result: None };
        Ok(None)
    }

    fn drain_finished(&mut self, patch: Box<SessionConfigurationPatch>, status: TurnStatus, live: &mut Session) -> Progress {
        self.stop.limit_work(SETTINGS_LIMIT, || OperationError::JobDeadline);
        if matches!(status, TurnStatus::Idle) {
            return self.after_pause(Change::Settings(patch), live);
        }
        self.pause(Change::Settings(patch), StopPurpose::WriteScope, &status)
    }

    fn pause(&mut self, change: Change, purpose: StopPurpose, status: &TurnStatus) -> Progress {
        if !self.stop.is_input() && purpose != StopPurpose::Steer && matches!(status, TurnStatus::Blocked) {
            return Err(StopError::Rejected(CommandError::StopFailed).into());
        }
        self.stop.begin(purpose, self.permit.take(), self.provider.clone());
        self.stage = Stage::Pausing(change);
        Ok(None)
    }

    /// A queued input already owns the provider slot. Commands claim it after the previous turn exits.
    fn paused(&mut self, change: Change, live: &mut Session, services: &SessionServices, closing: bool) -> Progress {
        if self.stop.is_input() {
            if closing {
                return Ok(Some(Changed::Closing));
            }
            return self.after_pause(change, live);
        }
        if matches!(change, Change::Pause(StopPurpose::Steer)) && self.exchange.is_none() {
            return Ok(Some(Changed::Paused));
        }
        let slot = services.provider_slot.clone();
        self.stage = Stage::TakingSlot(maybe_done(Box::pin(async move {
            slot.acquire().await.map_err(|_| OperationError::ProviderUnavailable)
        })), change);
        Ok(None)
    }

    fn after_pause(&mut self, change: Change, live: &mut Session) -> Progress {
        match change {
            Change::Pause(_) => return Ok(Some(Changed::Paused)),
            Change::Compact => {
                let (job, updates) = Compaction::start(live, self.exchange.as_ref()).map_err(OperationError::Domain)?;
                self.stop.send_updates(updates);
                self.stop.limit_work(compaction::LIMIT, compaction::timed_out);
                self.stage = Stage::Compacting(job);
            }
            Change::Settings(patch) => {
                // The old turn could have changed the session before stopping.
                match settings::check_settings(live, &patch, self.stop.deadline()).map_err(settings::settings_error)? {
                    SettingsCheck::Checked(settings) => return self.apply_settings(live, settings),
                    SettingsCheck::Load(models) => self.stage = Stage::Models(models, Validation::Apply),
                }
            }
        }
        Ok(None)
    }

    fn apply_settings(&mut self, live: &mut Session, settings: Box<ValidatedSettings>) -> Progress {
        match settings::send_settings(live, settings, self.stop.deadline()).map_err(settings::settings_error)? {
            Some(write) => {
                self.stage = Stage::Writing(write);
                Ok(None)
            }
            None => Ok(Some(Changed::Settings)),
        }
    }

    pub(super) fn into_stopped_work(self) -> StoppedWork {
        let mut work = StoppedWork::from(self.stop);
        match self.stage {
            Stage::Writing(write) => work.retain_job(tokio::spawn(write.discard())),
            Stage::Compacting(job) => work.retain_change(Unrecorded::Compaction(job)),
            _ => {}
        }
        work
    }
}
