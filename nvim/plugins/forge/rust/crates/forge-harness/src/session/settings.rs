//! Check, send and save one settings change.
//!
//! The caller decides whether the running turn must stop between the check and the send.

use super::command::{ConfigurationError, SessionConfigurationPatch};
use super::error::OperationError;
use super::provider::lifecycle_error;
use super::turn_stop::{CheckCollectionPolicy, StopPurpose};
use std::pin::Pin;
use futures_util::future::{BoxFuture, MaybeDone, maybe_done};
use tokio::task::JoinHandle;
use tokio::time::Instant;
use super::{
    ConfigurationCatalogResult, ProviderSettingsUpdate, ProviderSettingsWrite, Session,
    SettingsActivation, SettingsDraft, ValidatedSettings,
};
use crate::error::HarnessError;
use forge_provider_api::ProviderOperation;

/// Check host-only patches immediately. Load the catalog only for model changes.
pub(super) fn check_settings(
    live: &Session,
    patch: &SessionConfigurationPatch,
    deadline: Option<Instant>,
) -> Result<SettingsCheck, OperationError> {
    let draft = super::provider_settings::draft_settings(live, patch.fields()).map_err(OperationError::Domain)?;
    if !draft.needs_catalog() {
        return validate(live, draft, None).map(SettingsCheck::Checked);
    }
    let mut models = super::provider_settings::configuration_catalog(live).map_err(OperationError::Domain)?;
    if let Some(deadline) = deadline {
        models.restrict_deadline(deadline);
    }
    Ok(SettingsCheck::Load(ModelList {
        draft,
        models: maybe_done(Box::pin(models.run())),
    }))
}

pub(super) enum SettingsCheck {
    Checked(Box<ValidatedSettings>),
    Load(ModelList),
}

pub(super) struct ModelList {
    draft: Box<SettingsDraft>,
    models: MaybeDone<BoxFuture<'static, crate::error::Result<ConfigurationCatalogResult>>>,
}

impl ModelList {
    pub(super) async fn ready(&mut self) {
        (&mut self.models).await;
    }

    pub(super) fn validate(mut self, live: &Session) -> Result<Box<ValidatedSettings>, OperationError> {
        let models = Pin::new(&mut self.models).take_output().expect("model list is ready");
        validate(live, self.draft, Some(models.map_err(model_list_error)?))
    }
}

fn validate(
    live: &Session,
    draft: Box<SettingsDraft>,
    models: Option<ConfigurationCatalogResult>,
) -> Result<Box<ValidatedSettings>, OperationError> {
    let models = match models {
        Some(models) => super::provider_settings::validate_configuration_catalog(live, models),
        None => Ok(Vec::new()),
    };
    models
        .and_then(|models| super::provider_settings::validate_settings(live, draft, &models))
        .map_err(OperationError::Domain)
}

fn model_list_error(error: HarnessError) -> OperationError {
    let operation = ProviderOperation::ModelList;
    let cause = lifecycle_error::classify_source(operation, &error);
    OperationError::Validation(error.context(ConfigurationError::provider(operation, &cause)))
}

/// Get how the running turn must stop before these settings can apply, or `None` to keep it.
pub(super) fn required_stop(settings: &ValidatedSettings) -> Option<StopPurpose> {
    use forge_provider_api::capability::CapabilityApplication::*;
    let checks = match settings.activation {
        SettingsActivation::HostOnly => return None,
        SettingsActivation::DrainWriteCallbacks => return Some(StopPurpose::WriteScope),
        SettingsActivation::Provider(Immediate | NextTurn) => return None,
        SettingsActivation::Provider(Idle) => CheckCollectionPolicy::Preserve,
        SettingsActivation::Provider(ReopenSession | RestartProcess) => {
            CheckCollectionPolicy::Collect
        }
        SettingsActivation::Provider(Unsupported) => {
            unreachable!("rejected during validation")
        }
    };
    Some(StopPurpose::Reconfigure { checks })
}

/// Apply local settings immediately. Keep a native write until its outcome is known.
pub(super) fn send_settings(
    live: &mut Session,
    validated: Box<ValidatedSettings>,
    deadline: Option<Instant>,
) -> Result<Option<SettingsWrite>, OperationError> {
    let update = super::provider_settings::provider_settings_update(live, &validated).map_err(OperationError::Domain)?;
    let Some(mut update) = update else {
        save_settings(live, validated, deadline)?;
        return Ok(None);
    };
    if let Some(deadline) = deadline {
        update.restrict_deadline(deadline);
    }
    Ok(Some(SettingsWrite { validated, work: maybe_done(tokio::spawn(update.run())) }))
}

pub(super) struct SettingsWrite {
    validated: Box<ValidatedSettings>,
    work: MaybeDone<JoinHandle<crate::error::Result<ProviderSettingsWrite>>>,
}

impl SettingsWrite {
    pub(super) async fn ready(&mut self) {
        (&mut self.work).await;
    }

    pub(super) fn save(mut self, live: &mut Session, deadline: Option<Instant>) -> Result<(), OperationError> {
        let result = Pin::new(&mut self.work).take_output().expect("settings write is ready");
        let write = result.map_err(OperationError::WorkerFailed)?.map_err(|error| {
            OperationError::Reconciliation(lifecycle_error::classify(ProviderOperation::ThreadConfigure, error))
        })?;
        super::provider_settings::record_provider_settings(live, &mut self.validated, write).map_err(OperationError::Domain)?;
        save_settings(live, self.validated, deadline)
    }

    /// Finish the write with the old lease held. Dropping a successful, unsaved write
    /// leaves the provider configuration fenced until recovery reconciles it.
    pub(super) async fn discard(mut self) -> Result<(), super::provider::ProviderError> {
        self.ready().await;
        let result = Pin::new(&mut self.work).take_output().expect("settings write is ready");
        match result {
            Ok(Ok(_)) => Ok(()),
            Ok(Err(error)) => {
                let cause = lifecycle_error::classify(ProviderOperation::ThreadConfigure, error);
                if ProviderSettingsUpdate::unchanged_failure(&cause) {
                    return Ok(());
                }
                Err(cause)
            }
            Err(_) => Err(super::provider::ProviderError::MutationUnconfirmed),
        }
    }
}

fn save_settings(live: &mut Session, mut validated: Box<ValidatedSettings>, deadline: Option<Instant>) -> Result<(), OperationError> {
    if let Some(deadline) = deadline {
        validated.retry_commit_until(deadline.into_std());
    }
    super::provider_settings::save_settings(live, validated).map(drop).map_err(OperationError::Domain)
}

/// Report settings as rejected when the provider still has the old ones.
pub(super) fn settings_error(error: OperationError) -> OperationError {
    match error {
        OperationError::Reconciliation(source)
            if ProviderSettingsUpdate::unchanged_failure(&source) =>
        {
            OperationError::Validation(source.into())
        }
        OperationError::Domain(source)
            if match source.kind() {
                HarnessError::ConfigurationError(_) => true,
                HarnessError::ProviderError(error) => {
                    ProviderSettingsUpdate::unchanged_failure(error)
                }
                _ => false,
            } =>
        {
            OperationError::Validation(source)
        }
        error => error,
    }
}
