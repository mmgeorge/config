//! Stage settings I/O as facts while the exchange owner retains every commit decision.

use super::command::{CommandId, ConfigurationRejection, SessionConfigurationPatch};
use super::failure::OperationFailure;
use super::transition::CheckCollectionPolicy;
use crate::session::provider::{ConfigurationResources, ProviderModel};
use crate::session::state::publication::SessionUpdate;
use crate::session::state::{
    ConfigurationCatalogResult, ConfigurationEffect, ConfigurationReconcileJob,
    ConfigurationReconcileResult, SessionState, SettingsDraft, ValidatedSettings,
};

/// Retain validation, provider work, and host commit for one immutable settings patch.
pub(super) struct SettingsRun {
    patch: SessionConfigurationPatch,
    owner: SettingsOwner,
    stage: SettingsStage,
    resources: Option<ConfigurationResources>,
    deadline: Option<tokio::time::Instant>,
}

impl SettingsRun {
    /// Create a preflight phase that validates intent before interrupting any work.
    pub(super) fn new(
        command: CommandId,
        patch: SessionConfigurationPatch,
        admitted_at: tokio::time::Instant,
    ) -> Self {
        Self {
            patch,
            owner: SettingsOwner::Command(command),
            stage: SettingsStage::Drafting(SettingsMode::Inspect),
            resources: None,
            deadline: Some(admitted_at + std::time::Duration::from_secs(30)),
        }
    }

    /// Prepare restricted per-input settings as internal work without a synthetic caller command.
    pub(super) fn for_input(
        settings: super::command::QueuedModelSettings,
    ) -> Result<Self, super::command::SettingsPatchError> {
        Ok(Self {
            patch: SessionConfigurationPatch::queued_model(settings)?,
            owner: SettingsOwner::Input,
            stage: SettingsStage::Drafting(SettingsMode::Inspect),
            resources: None,
            deadline: None,
        })
    }

    /// Rebuild authority after collection instead of committing the preflight snapshot.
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
                result = task => SettingsEvent::Catalog(result.unwrap_or_else(|error| Err(OperationFailure::JobObservationLost(error)))),
                _ = tokio::time::sleep_until(deadline) => SettingsEvent::Deadline,
            },
            SettingsStage::Resources { task, .. } => tokio::select! {
                biased;
                result = task => SettingsEvent::Resources(result.unwrap_or_else(|error| Err(OperationFailure::JobObservationLost(error)))),
                _ = tokio::time::sleep_until(deadline) => SettingsEvent::Deadline,
            },
            SettingsStage::Reconcile { task, .. } => tokio::select! {
                biased;
                result = task => SettingsEvent::Reconciled(result.unwrap_or_else(|error| Err(OperationFailure::JobObservationLost(error)))),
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
        session_state: &mut SessionState,
        can_commit: bool,
    ) -> Result<SettingsProgress, OperationFailure> {
        match self.advance(event, session_state, can_commit) {
            Err(OperationFailure::Reconciliation(source))
                if ConfigurationReconcileJob::unchanged_failure(&source) =>
            {
                Err(OperationFailure::Validation(source.into()))
            }
            Err(OperationFailure::Domain(source))
                if matches!(
                    source.kind(),
                    crate::error::HarnessError::ConfigurationRejection(_)
                ) || matches!(source.kind(), crate::error::HarnessError::ProviderError(error)
                        if ConfigurationReconcileJob::unchanged_failure(error)) =>
            {
                Err(OperationFailure::Validation(source))
            }
            result => result,
        }
    }

    /// Consume one identified stage only after its asynchronous evidence has been read.
    fn advance(
        &mut self,
        event: SettingsEvent,
        session_state: &mut SessionState,
        can_commit: bool,
    ) -> Result<SettingsProgress, OperationFailure> {
        // A deadline never consumes its task; recovery must join it before collecting execution.
        if matches!(event, SettingsEvent::Deadline) {
            return Err(OperationFailure::JobDeadline);
        }
        let stage = std::mem::replace(&mut self.stage, SettingsStage::Consumed);
        if !can_commit {
            // Job-result events have already joined their task. Dropping a reconciliation
            // result retains its uncertainty fence instead of certifying a provider write.
            return Err(OperationFailure::StorageUncommitted);
        }
        match event {
            SettingsEvent::Ready => match stage {
                SettingsStage::Drafting(mode) => {
                    let draft = session_state
                        .draft_settings(self.patch.fields())
                        .map_err(OperationFailure::Domain)?;
                    if draft.needs_catalog() {
                        let mut job = session_state
                            .prepare_configuration_catalog()
                            .map_err(OperationFailure::Domain)?;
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
                                        ConfigurationRejection::provider(operation, &cause);
                                    OperationFailure::Validation(error.context(rejection))
                                })
                            }),
                        };
                        return Ok(SettingsProgress::Waiting);
                    }
                    self.validate(session_state, mode, draft, &[])
                }
                SettingsStage::Committing(mut validated) => {
                    validated.retry_commit_until(self.operation_deadline().into_std());
                    session_state
                        .commit_settings(validated)
                        .map_err(OperationFailure::Domain)?;
                    let immutable_resources = match &self.resources {
                        Some(ConfigurationResources::Immutable(resources)) => {
                            Some(resources.as_ref())
                        }
                        _ => None,
                    };
                    if let SettingsOwner::Command(command) = &self.owner
                        && let Some(revision) = self.patch.application_revision()
                    {
                        session_state
                            .confirm_configuration_application(
                                command.as_str(),
                                revision,
                                immutable_resources,
                            )
                            .map_err(OperationFailure::Domain)?;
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
                        Some(resources) => {
                            let mut notices = session_state
                                .prepare_configuration_mcp_notices(resources)
                                .map_err(OperationFailure::Domain)?;
                            let updates = std::mem::take(&mut notices.deliveries)
                                .into_iter()
                                .flat_map(|delivery| delivery.into_updates())
                                .collect();
                            session_state
                                .commit_configuration_mcp_notices(notices)
                                .map_err(OperationFailure::Domain)?;
                            updates
                        }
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
                let models = session_state
                    .commit_configuration_catalog(result?)
                    .map_err(OperationFailure::Domain)?;
                self.validate(session_state, mode, draft, &models)
            }
            SettingsEvent::Resources(result) => {
                let SettingsStage::Resources { validated, .. } = stage else {
                    unreachable!("resources belong to the retained settings operation")
                };
                self.resources = Some(result?);
                self.reconcile(session_state, validated)
            }
            SettingsEvent::Reconciled(result) => {
                let SettingsStage::Reconcile {
                    mut validated,
                    task: _,
                } = stage
                else {
                    unreachable!("reconciliation belongs to the retained settings operation")
                };
                session_state
                    .record_settings_reconciliation(&mut validated, result?)
                    .map_err(OperationFailure::Domain)?;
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
                    Ok(Err(OperationFailure::Reconciliation(error)))
                        if ConfigurationReconcileJob::unchanged_failure(&error) =>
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
        session_state: &SessionState,
        mode: SettingsMode,
        draft: Box<SettingsDraft>,
        models: &[ProviderModel],
    ) -> Result<SettingsProgress, OperationFailure> {
        let validated = session_state
            .validate_settings(draft, models)
            .map_err(OperationFailure::Domain)?;
        if matches!(mode, SettingsMode::Inspect) {
            let checks = match validated.effect {
                ConfigurationEffect::Local => None,
                ConfigurationEffect::WriteScope => {
                    self.stage = SettingsStage::AwaitingCollection;
                    return Ok(SettingsProgress::WriteScope);
                }
                ConfigurationEffect::Native(application) => {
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
        if validated.has_resource_selection() {
            let request = session_state
                .provider_session_settings()
                .map_err(OperationFailure::Domain)?;
            let provider = session_state.provider_handle();
            self.stage = SettingsStage::Resources {
                validated,
                task: tokio::spawn(async move {
                    provider
                        .configuration_resources(&request)
                        .await
                        .map_err(OperationFailure::Validation)
                }),
            };
            return Ok(SettingsProgress::Waiting);
        }
        self.reconcile(session_state, validated)
    }

    /// Reconcile validated settings after capturing any resource selection they will confirm.
    fn reconcile(
        &mut self,
        session_state: &SessionState,
        validated: Box<ValidatedSettings>,
    ) -> Result<SettingsProgress, OperationFailure> {
        if let Some(revision) = self.patch.application_revision() {
            let SettingsOwner::Command(command) = &self.owner else {
                unreachable!(
                    "restricted queued settings cannot apply an external settings revision"
                )
            };
            session_state
                .owner_begin_configuration_application(command, revision)
                .map_err(OperationFailure::Domain)?;
        }
        self.stage = match session_state
            .settings_reconcile_job(&validated)
            .map_err(OperationFailure::Domain)?
        {
            Some(mut job) => {
                job.restrict_deadline(self.operation_deadline());
                SettingsStage::Reconcile {
                    validated,
                    task: tokio::spawn(async move {
                        job.run().await.map_err(|error| {
                            OperationFailure::Reconciliation(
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

/// Distinguish journaled settings commands from model selection for queued input.
enum SettingsOwner {
    Command(CommandId),
    Input,
}

/// Carry one result from the exact task retained in the active settings stage.
pub(super) enum SettingsEvent {
    Ready,
    Catalog(Result<ConfigurationCatalogResult, OperationFailure>),
    Resources(Result<ConfigurationResources, OperationFailure>),
    Reconciled(Result<ConfigurationReconcileResult, OperationFailure>),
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

/// Distinguish continued I/O, an owner-selected collection scope, and host commitment.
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
        task: tokio::task::JoinHandle<Result<ConfigurationCatalogResult, OperationFailure>>,
    },
    Resources {
        validated: Box<ValidatedSettings>,
        task: tokio::task::JoinHandle<Result<ConfigurationResources, OperationFailure>>,
    },
    AwaitingCollection,
    Reconcile {
        validated: Box<ValidatedSettings>,
        task: tokio::task::JoinHandle<Result<ConfigurationReconcileResult, OperationFailure>>,
    },
    Committing(Box<ValidatedSettings>),
    Consumed,
}
