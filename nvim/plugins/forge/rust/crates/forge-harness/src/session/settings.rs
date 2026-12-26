//! Check, send and save one settings change.
//!
//! The caller decides whether the running turn must stop between the check and the send.

use super::command::{ConfigurationError, SessionConfigurationPatch};
use super::failure::OperationError;
use super::provider::lifecycle_error;
use super::turn_stop::{CheckCollectionPolicy, StopPurpose, StopScope, StopSteps};
use super::{
    ConfigurationCatalogResult, ProviderSettingsUpdate, ProviderSettingsWrite, Session,
    SettingsActivation, SettingsDraft, ValidatedSettings, provider_settings::SettingsModelQuery,
};
use crate::error::HarnessError;
use forge_provider_api::ProviderOperation;

/// Check a patch against the session. Load the provider's models if the patch names one.
pub(super) async fn check_settings(
    steps: &StopSteps,
    patch: &SessionConfigurationPatch,
) -> Result<Box<ValidatedSettings>, OperationError> {
    let fields = patch.fields();
    let draft = steps.apply(move |scope| {
        let live = &*scope.live;
        let draft = live
            .draft_settings(fields)
            .map_err(OperationError::Domain)?;
        if !draft.needs_catalog() {
            return validate(live, draft, None).map(Draft::Checked);
        }
        let mut models = live
            .configuration_catalog()
            .map_err(OperationError::Domain)?;
        if let Some(deadline) = scope.deadline() {
            models.restrict_deadline(deadline);
        }
        Ok(Draft::NeedsModels(draft, models))
    });
    match draft.await? {
        Draft::Checked(validated) => Ok(validated),
        Draft::NeedsModels(draft, models) => {
            let models = models.run().await.map_err(model_list_error)?;
            steps
                .apply(move |scope| validate(scope.live, draft, Some(models)))
                .await
        }
    }
}

enum Draft {
    Checked(Box<ValidatedSettings>),
    NeedsModels(Box<SettingsDraft>, SettingsModelQuery),
}

fn validate(
    live: &Session,
    draft: Box<SettingsDraft>,
    models: Option<ConfigurationCatalogResult>,
) -> Result<Box<ValidatedSettings>, OperationError> {
    let models = match models {
        Some(models) => live.validate_configuration_catalog(models),
        None => Ok(Vec::new()),
    };
    models
        .and_then(|models| live.validate_settings(draft, &models))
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

/// Settings that the provider has accepted but the session has not saved.
///
/// Dropping them leaves the session marked as uncertain about the provider's settings.
pub(super) struct SentSettings {
    validated: Box<ValidatedSettings>,
    write: Option<ProviderSettingsWrite>,
}

/// Send checked settings to the provider, if they reach it.
pub(super) async fn send_settings(
    steps: &StopSteps,
    validated: Box<ValidatedSettings>,
) -> Result<SentSettings, OperationError> {
    let update = steps.apply(move |scope| {
        let mut update = scope
            .live
            .provider_settings_update(&validated)
            .map_err(OperationError::Domain)?;
        if let (Some(update), Some(deadline)) = (&mut update, scope.deadline()) {
            update.restrict_deadline(deadline);
        }
        Ok((validated, update))
    });
    let (validated, update) = update.await?;
    let write = match update {
        Some(update) => Some(update.run().await.map_err(|error| {
            OperationError::Reconciliation(lifecycle_error::classify(
                ProviderOperation::ThreadConfigure,
                error,
            ))
        })?),
        None => None,
    };
    Ok(SentSettings { validated, write })
}

/// Save settings after the provider has them.
pub(super) fn save_settings(
    scope: &mut StopScope<'_>,
    settings: SentSettings,
) -> Result<(), OperationError> {
    let SentSettings {
        mut validated,
        write,
    } = settings;
    if let Some(write) = write {
        scope
            .live
            .record_provider_settings(&mut validated, write)
            .map_err(OperationError::Domain)?;
    }
    if let Some(deadline) = scope.deadline() {
        validated.retry_commit_until(deadline.into_std());
    }
    scope
        .live
        .save_settings(validated)
        .map(drop)
        .map_err(OperationError::Domain)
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
