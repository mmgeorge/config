//! Apply session settings and queued model choices while provider requests run asynchronously.

use super::command::{CommandId, ConfigurationError, SessionConfigurationPatch};
use super::failure::OperationError;
use super::exchange_stop::CheckCollectionPolicy;
use crate::session::provider::{ConfigurationResources, ProviderModel};
use crate::session::updates::SessionUpdate;
use crate::session::{
    ConfigurationCatalogResult, SettingsActivation, ProviderSettingsUpdate,
    ProviderSettingsWrite, Session, SettingsDraft, ValidatedSettings,
};

/// Track one settings patch until the session applies or rejects it.
pub(super) struct SettingsRun {
    patch: SessionConfigurationPatch,
    /// Only explicit settings commands have a command ID and deadline.
    command_id: Option<CommandId>,
    stage: SettingsStage,
    resources: Option<ConfigurationResources>,
    deadline: Option<tokio::time::Instant>,
}

impl SettingsRun {
    /// Validate a settings command before interrupting a turn.
    pub(super) fn new(
        command: CommandId,
        patch: SessionConfigurationPatch,
        admitted_at: tokio::time::Instant,
    ) -> Self {
        Self {
            patch,
            command_id: Some(command),
            stage: SettingsStage::Drafting(SettingsMode::Inspect),
            resources: None,
            deadline: Some(admitted_at + std::time::Duration::from_secs(30)),
        }
    }

    /// Resolve a model choice carried by a queued input.
    pub(super) fn for_input(
        settings: forge_exchange::input::InputConfig,
    ) -> Result<Self, super::command::SettingsPatchError> {
        Ok(Self {
            patch: SessionConfigurationPatch::queued_model(settings)?,
            command_id: None,
            stage: SettingsStage::Drafting(SettingsMode::Inspect),
            resources: None,
            deadline: None,
        })
    }

    /// Revalidate the draft after collecting the running checks.
    pub(super) fn collected(&mut self) {
        assert!(matches!(self.stage, SettingsStage::AwaitingCollection));
        self.stage = SettingsStage::Drafting(SettingsMode::Apply);
    }

    /// Time the commit and replay only after the admitted work has reached the interrupt boundary.
    pub(super) fn reset_deadline(&mut self, deadline: tokio::time::Instant) {
        self.deadline = Some(deadline);
    }

    /// Check whether the next fact can be dropped before configuration changes any state.
    pub(super) fn can_abandon_before_apply(&self, event: &SettingsEvent) -> bool {
        matches!(
            (&self.stage, event),
            (SettingsStage::Drafting(_), SettingsEvent::Ready)
                | (SettingsStage::Catalog { .. }, SettingsEvent::Catalog(_))
                | (SettingsStage::Resources { .. }, SettingsEvent::Resources(_))
        )
    }

    /// Start internal settings timing only once it has acquired its enclosing execution admission.
    fn operation_deadline(&mut self) -> tokio::time::Instant {
        *self
            .deadline
            .get_or_insert_with(|| tokio::time::Instant::now() + std::time::Duration::from_secs(30))
    }

    /// Await one correlated settings fact without holding the session state or choosing a transition.
    pub(super) async fn next(&mut self) -> SettingsEvent {
        let deadline = self.operation_deadline();
        match &mut self.stage {
            SettingsStage::Catalog { task, .. } => tokio::select! {
                biased;
                result = task => SettingsEvent::Catalog(result.unwrap_or_else(|error| Err(OperationError::WorkerFailed(error)))),
                _ = tokio::time::sleep_until(deadline) => SettingsEvent::Deadline,
            },
            SettingsStage::Resources { task, .. } => tokio::select! {
                biased;
                result = task => SettingsEvent::Resources(result.unwrap_or_else(|error| Err(OperationError::WorkerFailed(error)))),
                _ = tokio::time::sleep_until(deadline) => SettingsEvent::Deadline,
            },
            SettingsStage::Reconcile { task, .. } => tokio::select! {
                biased;
                result = task => SettingsEvent::Reconciled(result.unwrap_or_else(|error| Err(OperationError::WorkerFailed(error)))),
                _ = tokio::time::sleep_until(deadline) => SettingsEvent::Deadline,
            },
            SettingsStage::Drafting(_) | SettingsStage::Committing(_) => SettingsEvent::Ready,
            SettingsStage::AwaitingCollection | SettingsStage::Consumed => {
                std::future::pending().await
            }
        }
    }

    /// Revalidate completed facts and authorize only the next owned settings stage.
    pub(super) fn update(
        &mut self,
        event: SettingsEvent,
        live: &mut Session,
        can_commit: bool,
    ) -> Result<SettingsProgress, OperationError> {
        match self.advance(event, live, can_commit) {
            Err(OperationError::Reconciliation(source))
                if ProviderSettingsUpdate::unchanged_failure(&source) =>
            {
                Err(OperationError::Validation(source.into()))
            }
            Err(OperationError::Domain(source))
                if matches!(
                    source.kind(),
                    crate::error::HarnessError::ConfigurationError(_)
                ) || matches!(source.kind(), crate::error::HarnessError::ProviderError(error)
                        if ProviderSettingsUpdate::unchanged_failure(error)) =>
            {
                Err(OperationError::Validation(source))
            }
            result => result,
        }
    }

    /// Consume one identified stage only after its asynchronous evidence has been read.
    fn advance(
        &mut self,
        event: SettingsEvent,
        live: &mut Session,
        can_commit: bool,
    ) -> Result<SettingsProgress, OperationError> {
        // A deadline never consumes its task; recovery must join it before collecting execution.
        if matches!(event, SettingsEvent::Deadline) {
            return Err(OperationError::JobDeadline);
        }
        let stage = std::mem::replace(&mut self.stage, SettingsStage::Consumed);
        if !can_commit {
            // Job-result events have already joined their task. Dropping a reconciliation
            // result retains its uncertainty fence instead of certifying a provider write.
            return Err(OperationError::StorageUncommitted);
        }
        match event {
            SettingsEvent::Ready => match stage {
                SettingsStage::Drafting(mode) => {
                    let draft = live
                        .draft_settings(self.patch.fields())
                        .map_err(OperationError::Domain)?;
                    if draft.needs_catalog() {
                        let mut job = live
                            .configuration_catalog()
                            .map_err(OperationError::Domain)?;
                        job.restrict_deadline(self.operation_deadline());
                        self.stage = SettingsStage::Catalog {
                            mode,
                            draft,
                            task: tokio::spawn(async move {
                                job.run().await.map_err(|error| {
                                    let operation =
                                        forge_provider_api::ProviderOperation::ModelList;
                                    let cause =
                                        crate::session::provider::lifecycle_error::classify_source(
                                            operation, &error,
                                        );
                                    let rejection =
                                        ConfigurationError::provider(operation, &cause);
                                    OperationError::Validation(error.context(rejection))
                                })
                            }),
                        };
                        return Ok(SettingsProgress::Waiting);
                    }
                    self.validate(live, mode, draft, &[])
                }
                SettingsStage::Committing(mut validated) => {
                    validated.retry_commit_until(self.operation_deadline().into_std());
                    live
                        .save_settings(validated)
                        .map_err(OperationError::Domain)?;
                    let immutable_resources = match &self.resources {
                        Some(ConfigurationResources::Immutable(resources)) => {
                            Some(resources.as_ref())
                        }
                        _ => None,
                    };
                    if let Some(command) = &self.command_id
                        && let Some(revision) = self.patch.application_revision()
                    {
                        live
                            .confirm_configuration_application(
                                command.as_str(),
                                revision,
                                immutable_resources,
                            )
                            .map_err(OperationError::Domain)?;
                    }
                    let resources = match &self.resources {
                        Some(ConfigurationResources::Immutable(resources)) => {
                            Some(resources.as_ref())
                        }
                        Some(ConfigurationResources::Desired(resources)) => resources.as_deref(),
                        None => None,
                    };
                    let updates = match resources {
                        None => Vec::new(),
                        Some(resources) => live.configuration_mcp_updates(resources),
                    };
                    Ok(SettingsProgress::Committed { updates })
                }
                SettingsStage::Catalog { .. }
                | SettingsStage::Resources { .. }
                | SettingsStage::AwaitingCollection
                | SettingsStage::Reconcile { .. }
                | SettingsStage::Consumed => {
                    unreachable!("only synchronous settings stages produce ready facts")
                }
            },
            SettingsEvent::Catalog(result) => {
                let SettingsStage::Catalog {
                    mode,
                    draft,
                    task: _,
                } = stage
                else {
                    unreachable!("catalog facts belong to the retained catalog task")
                };
                let models = live
                    .validate_configuration_catalog(result?)
                    .map_err(OperationError::Domain)?;
                self.validate(live, mode, draft, &models)
            }
            SettingsEvent::Resources(result) => {
                let SettingsStage::Resources { validated, .. } = stage else {
                    unreachable!("resources belong to the retained settings operation")
                };
                self.resources = Some(result?);
                self.reconcile(live, validated)
            }
            SettingsEvent::Reconciled(result) => {
                let SettingsStage::Reconcile {
                    mut validated,
                    task: _,
                } = stage
                else {
                    unreachable!("reconciliation belongs to the retained settings operation")
                };
                live
                    .record_provider_settings(&mut validated, result?)
                    .map_err(OperationError::Domain)?;
                self.stage = SettingsStage::Committing(validated);
                Ok(SettingsProgress::Waiting)
            }
            SettingsEvent::Deadline => {
                unreachable!("deadline handling preserves the still-owned task above")
            }
        }
    }

    /// Transfer outstanding I/O into the retained collection ledger without aborting it.
    pub(super) fn into_collection_job(
        self,
    ) -> Option<tokio::task::JoinHandle<Result<(), crate::session::provider::ProviderError>>> {
        match self.stage {
            SettingsStage::Catalog { task, draft, .. } => Some(tokio::spawn(async move {
                let _draft = draft;
                match task.await {
                    Ok(Ok(_)) => Ok(()),
                    Ok(Err(_)) | Err(_) => {
                        Err(crate::session::provider::ProviderError::MutationUnconfirmed)
                    }
                }
            })),
            SettingsStage::Resources { task, .. } => Some(tokio::spawn(async move {
                let _ = task.await;
                Ok(())
            })),
            SettingsStage::Reconcile {
                task, validated, ..
            } => Some(tokio::spawn(async move {
                let _validated = validated;
                match task.await {
                    Ok(Ok(_)) => Ok(()),
                    Ok(Err(OperationError::Reconciliation(error)))
                        if ProviderSettingsUpdate::unchanged_failure(&error) =>
                    {
                        Ok(())
                    }
                    Ok(Err(_)) | Err(_) => {
                        Err(crate::session::provider::ProviderError::MutationUnconfirmed)
                    }
                }
            })),
            SettingsStage::Drafting(_)
            | SettingsStage::AwaitingCollection
            | SettingsStage::Committing(_)
            | SettingsStage::Consumed => None,
        }
    }

    /// Validate the effective selection before deciding whether collection is necessary.
    fn validate(
        &mut self,
        live: &Session,
        mode: SettingsMode,
        draft: Box<SettingsDraft>,
        models: &[ProviderModel],
    ) -> Result<SettingsProgress, OperationError> {
        let validated = live
            .validate_settings(draft, models)
            .map_err(OperationError::Domain)?;
        if matches!(mode, SettingsMode::Inspect) {
            let checks = match validated.activation {
                SettingsActivation::HostOnly => None,
                SettingsActivation::DrainWriteCallbacks => {
                    self.stage = SettingsStage::AwaitingCollection;
                    return Ok(SettingsProgress::WriteScope);
                }
                SettingsActivation::Provider(application) => {
                    use forge_provider_api::capability::CapabilityApplication::*;
                    match application {
                        Immediate | NextTurn => None,
                        Idle => Some(CheckCollectionPolicy::Preserve),
                        ReopenSession | RestartProcess => Some(CheckCollectionPolicy::Collect),
                        RestartHost | Unsupported => unreachable!("rejected during validation"),
                    }
                }
            };
            if let Some(checks) = checks {
                self.stage = SettingsStage::AwaitingCollection;
                return Ok(SettingsProgress::Collect(checks));
            }
        }
        if validated.resources_changed() {
            let request = live
                .provider_session_settings()
                .map_err(OperationError::Domain)?;
            let provider = live.provider_handle();
            self.stage = SettingsStage::Resources {
                validated,
                task: tokio::spawn(async move {
                    provider
                        .configuration_resources(&request)
                        .await
                        .map_err(OperationError::Validation)
                }),
            };
            return Ok(SettingsProgress::Waiting);
        }
        self.reconcile(live, validated)
    }

    /// Reconcile validated settings after capturing any resource selection they will confirm.
    fn reconcile(
        &mut self,
        live: &Session,
        validated: Box<ValidatedSettings>,
    ) -> Result<SettingsProgress, OperationError> {
        if let Some(revision) = self.patch.application_revision() {
            let Some(command) = &self.command_id else {
                unreachable!(
                    "restricted queued settings cannot apply an external settings revision"
                )
            };
            live
                .begin_configuration_change(command, revision)
                .map_err(OperationError::Domain)?;
        }
        self.stage = match live
            .provider_settings_update(&validated)
            .map_err(OperationError::Domain)?
        {
            Some(mut job) => {
                job.restrict_deadline(self.operation_deadline());
                SettingsStage::Reconcile {
                    validated,
                    task: tokio::spawn(async move {
                        job.run().await.map_err(|error| {
                            OperationError::Reconciliation(
                                crate::session::provider::lifecycle_error::classify(
                                    forge_provider_api::ProviderOperation::ThreadConfigure,
                                    error,
                                ),
                            )
                        })
                    }),
                }
            }
            None => SettingsStage::Committing(validated),
        };
        Ok(SettingsProgress::Waiting)
    }
}

/// Carry one result from the exact task retained in the active settings stage.
pub(super) enum SettingsEvent {
    Ready,
    Catalog(Result<ConfigurationCatalogResult, OperationError>),
    Resources(Result<ConfigurationResources, OperationError>),
    Reconciled(Result<ProviderSettingsWrite, OperationError>),
    Deadline,
}

impl SettingsEvent {
    /// Get a bounded stage label without configuration values or provider content.
    pub(super) fn name(&self) -> &'static str {
        match self {
            Self::Ready => "settings_ready",
            Self::Catalog(_) => "settings_catalog_completed",
            Self::Resources(_) => "settings_resources_captured",
            Self::Reconciled(_) => "settings_reconcile_completed",
            Self::Deadline => "settings_deadline",
        }
    }
}

/// Tell the session what the settings patch needs next.
pub(super) enum SettingsProgress {
    Waiting,
    Collect(CheckCollectionPolicy),
    WriteScope,
    Committed { updates: Vec<SessionUpdate> },
}

#[derive(Clone, Copy)]
enum SettingsMode {
    Inspect,
    Apply,
}

enum SettingsStage {
    Drafting(SettingsMode),
    Catalog {
        mode: SettingsMode,
        draft: Box<SettingsDraft>,
        task: tokio::task::JoinHandle<Result<ConfigurationCatalogResult, OperationError>>,
    },
    Resources {
        validated: Box<ValidatedSettings>,
        task: tokio::task::JoinHandle<Result<ConfigurationResources, OperationError>>,
    },
    AwaitingCollection,
    Reconcile {
        validated: Box<ValidatedSettings>,
        task: tokio::task::JoinHandle<Result<ProviderSettingsWrite, OperationError>>,
    },
    Committing(Box<ValidatedSettings>),
    Consumed,
}
