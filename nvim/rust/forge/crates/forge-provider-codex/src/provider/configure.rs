//! Apply model and resource changes while preserving binding ownership on failure.

use super::CodexProvider;
use super::background::{start_background_reader, stop_background_reader};
use super::close::release_native_thread_writer;
use super::history::NativeHistory;
use super::open::initialize_connection;
use super::session::{CodexBinding, ThreadReply, native_model_confirmation};
use super::terminal::terminal_inventory;
use super::turn::collect_retired;
use crate::error::{combine_primary, connection_failure, failure};
use crate::resources::CodexResources;
use crate::security::CodexSecurity;
use crate::transport::requests::{History, Model, OpenThread};
use crate::transport::rpc::NativeRpc;
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::events;
use forge_provider_api::generation::ReasoningSelection;
use forge_provider_api::session::{BindingId, ModelSelection};
use forge_provider_api::{AdapterActivity, ProviderError, ProviderFailure};
use forge_provider_runtime::error::LockUnpoisoned;
use std::sync::Arc;
use std::sync::atomic::Ordering;

impl CodexProvider {
    pub(super) async fn configure_binding(
        &self,
        binding: &BindingId,
        configuration: forge_provider_api::SessionConfiguration,
    ) -> Result<forge_provider_api::ConfiguredSession, ProviderError> {
        let session = self.binding(binding).await?;
        let resources = configuration.resources.clone();
        validate_model_selection(&configuration.model)?;
        let security = CodexSecurity::new(&configuration.access)?;
        if session.isolated {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::Policy,
            ));
        }
        let _admission = session.admission.lock().await;
        crate::operation::check()?;
        session.check_input_admission(ProviderOperation::ThreadConfigure)?;
        if session.active.lock().await.is_some() {
            return Err(failure(
                ProviderOperation::ThreadConfigure,
                ProviderFailureKind::ExecutionActive,
            ));
        }
        let history = session.history.lock_unpoisoned().clone();
        let mut next_profile =
            forge_provider_runtime::profile::ResourceProfile::create(&self.runtime_root, "codex")
                .map_err(|error| error.into_provider_error(ProviderOperation::ThreadConfigure))?;
        if let Err(error) = next_profile.bind_skills(&resources.skills, "skills") {
            let primary = error.into_provider_error(ProviderOperation::ThreadConfigure);
            return Err(match next_profile.close() {
                Ok(()) => primary,
                Err(error) => {
                    session.retired_profiles.lock().await.push(next_profile);
                    combine_primary(
                        primary,
                        error.into_provider_error(ProviderOperation::ThreadConfigure),
                    )
                }
            });
        }
        let next_resources =
            CodexResources::new(resources.clone(), next_profile.path().to_path_buf());
        // Validate read-only native defaults and surviving resources while the existing reader remains authoritative.
        let current_rpc = session.rpc.lock().await;
        let prepared = async {
            let thread = session.history_id();
            if session
                .normalization
                .lock()
                .await
                .has_pending_background_tools()
                || !terminal_inventory(&session, thread.as_str())
                    .await?
                    .is_empty()
            {
                return Err(failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::ResourceConflict,
                ));
            }
            resolve_model(
                &current_rpc,
                &configuration.model,
                ProviderOperation::ThreadConfigure,
            )
            .await
        }
        .await;
        let model_parameters = match prepared {
            Ok(model) => model,
            Err(error) => {
                let primary = configuration_preflight_error(error);
                return Err(match next_profile.close() {
                    Ok(()) => primary,
                    Err(error) => {
                        session.retired_profiles.lock().await.push(next_profile);
                        combine_primary(
                            primary,
                            configuration_preflight_error(
                                error.into_provider_error(ProviderOperation::ThreadConfigure),
                            ),
                        )
                    }
                });
            }
        };
        session.retired_profiles.lock().await.push(next_profile);
        crate::operation::mark_changed();
        crate::operation::check()?;
        if let Err(error) = stop_background_reader(&session).await {
            return Err(invalidate_configuration(
                &session,
                error,
                forge_provider_api::ProviderPhase::Collection,
            ));
        }
        let retired_aliases = session
            .resources
            .lock()
            .await
            .mcp_aliases()
            .into_keys()
            .collect::<Vec<_>>();
        let next_runtime = session.runtime.lock().await.clone();
        let connection = match next_runtime.connect().await {
            Ok(connection) => connection,
            Err(error) => {
                return Err(invalidate_configuration(
                    &session,
                    connection_failure(ProviderOperation::ThreadConfigure, error),
                    forge_provider_api::ProviderPhase::Preparation,
                ));
            }
        };
        let next_rpc = Arc::new(NativeRpc::new(connection));
        session.retired_rpcs.lock().await.push(next_rpc.clone());
        let resumed = async {
            initialize_connection(&next_rpc, &self.command, ProviderOperation::ThreadConfigure)
                .await?;
            let config = next_resources
                .configure(&next_rpc, &session.workspace, &retired_aliases)
                .await?;
            let thread_id = session.history_id();
            let model = configuration.model.clone();
            let access = configuration.access.clone();
            let approval = configuration.approval;
            let resume =
                matches!(&history, NativeHistory::Established(_)).then_some(thread_id.as_str());
            let parameters = OpenThread::new(
                &session.workspace,
                History::open(resume, &session.native_tools, false),
                &session.system_instructions,
                &model_parameters,
                &security,
                Some(&config),
                false,
            );
            // Loaded native threads ignore resume overrides; virgin threads have no
            // rollout at all. Collect the old writer before applying complete settings.
            release_native_thread_writer(
                &current_rpc,
                &thread_id,
                ProviderOperation::ThreadConfigure,
            )
            .await?;
            let method = match &history {
                NativeHistory::Virgin(_) => "thread/start",
                NativeHistory::Established(_) => "thread/resume",
            };
            let applied = next_rpc
                .request::<ThreadReply>(method, parameters, ProviderOperation::ThreadConfigure)
                .await?;
            let applied = applied.map_err(|source| {
                failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Protocol,
                )
                .with_source(source)
            })?;
            let next_id = applied
                .thread
                .as_ref()
                .and_then(|thread| thread.id.as_deref())
                .ok_or_else(|| {
                    failure(
                        ProviderOperation::ThreadConfigure,
                        ProviderFailureKind::Protocol,
                    )
                })?;
            let next_id = forge_provider_api::ProviderSessionId::try_from(next_id.to_owned())
                .map_err(|source| {
                    failure(
                        ProviderOperation::ThreadConfigure,
                        ProviderFailureKind::Protocol,
                    )
                    .with_source(source)
                })?;
            if matches!(&history, NativeHistory::Established(_)) && next_id != thread_id {
                return Err(failure(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::HistoryConflict,
                ));
            }
            let model_provider = applied.model_provider.clone();
            Ok::<_, ProviderError>((
                model,
                access,
                approval,
                next_id,
                native_model_confirmation(&applied)?,
                model_provider,
            ))
        }
        .await;
        let (model, access, approval, next_history, native_confirmation, model_provider) =
            match resumed {
                Ok(settings) => settings,
                Err(error) => {
                    let primary = invalidate_configuration(
                        &session,
                        error,
                        forge_provider_api::ProviderPhase::Preparation,
                    );
                    return Err(match next_rpc.close().await {
                        Ok(()) => primary,
                        Err(cleanup) => combine_primary(primary, cleanup),
                    });
                }
            };

        let old_rpc = session.rpc.replace_shared(next_rpc.clone()).await;
        session
            .retired_rpcs
            .lock()
            .await
            .retain(|rpc| !Arc::ptr_eq(rpc, &next_rpc));
        let next_profile = session
            .retired_profiles
            .lock()
            .await
            .pop()
            .expect("configuration retains its replacement profile");
        *session.runtime.lock().await = next_runtime.clone();
        {
            let mut context = session.mcp_context.lock().await;
            context.set_bindings(next_resources.mcp_aliases());
            context.clear_calls();
        }
        *session.resources.lock().await = next_resources;
        *session.model.lock().await = model;
        *session.native_confirmation.lock().await = native_confirmation;
        *session.native_model_provider.lock().await = model_provider;
        *session.access.lock().await = access;
        *session.approval.lock().await = approval;
        *session.configuration.lock().await = configuration.clone();
        if matches!(&history, NativeHistory::Virgin(_)) {
            *session.history.lock_unpoisoned() = NativeHistory::Virgin(next_history.clone());
        }
        if let Some(old_profile) = session.profile.lock().await.replace(next_profile) {
            session.retired_profiles.lock().await.push(old_profile);
        }
        session.retired_rpcs.lock().await.push(old_rpc);
        if let Err(error) = collect_retired(&session).await {
            return Err(invalidate_configuration(
                &session,
                error,
                forge_provider_api::ProviderPhase::Collection,
            ));
        }
        if &next_history != history.id()
            && let Err(error) = session
                .sink
                .activity_writer()
                .send_wait(AdapterActivity::Thread {
                    thread_id: session.owner.clone(),
                    event: forge_provider_api::ThreadEvent::IdentityResolved(next_history),
                })
                .await
        {
            return Err(invalidate_configuration(
                &session,
                error.into(),
                forge_provider_api::ProviderPhase::Observation,
            ));
        }
        match start_background_reader(&session).await {
            Ok(Some(start)) => {
                if start.send(()).is_err() {
                    return Err(invalidate_configuration(
                        &session,
                        failure(
                            ProviderOperation::ThreadConfigure,
                            ProviderFailureKind::Runtime,
                        ),
                        forge_provider_api::ProviderPhase::Collection,
                    ));
                }
            }
            Ok(None) => {}
            Err(error) => {
                return Err(invalidate_configuration(
                    &session,
                    error,
                    forge_provider_api::ProviderPhase::Collection,
                ));
            }
        }
        Ok(forge_provider_api::ConfiguredSession {
            configuration,
            capabilities: session.capabilities.clone(),
            watermark: session.sink.watermark(),
        })
    }
}

/// Preserve the live observer and unchanged binding disposition after read-only configuration preflight fails.
fn configuration_preflight_error(error: ProviderError) -> ProviderError {
    match error {
        ProviderError::Failure {
            failure,
            message,
            source,
        } => {
            let error = ProviderError::from_failure(
                failure
                    .for_operation(ProviderOperation::ThreadConfigure)
                    .at_phase(
                        forge_provider_api::error::ProviderPhase::Admission,
                        forge_provider_api::error::FailureDisposition::Unchanged,
                    ),
                message,
            );
            match source {
                Some(source) => error.with_source(source),
                None => error,
            }
        }
        ProviderError::Combined { primary, secondary } => ProviderError::Combined {
            primary: Box::new(configuration_preflight_error(*primary)),
            secondary: secondary
                .into_iter()
                .map(configuration_preflight_error)
                .collect(),
        },
        other => other,
    }
}

/// Revoke authority after replacement or collection fails beyond the observer handoff boundary.
fn invalidate_configuration(
    session: &CodexBinding,
    error: ProviderError,
    fallback_phase: forge_provider_api::ProviderPhase,
) -> ProviderError {
    session.invalidated.store(true, Ordering::Release);
    session.fenced.store(true, Ordering::Release);
    // Replacement failure revokes lifecycle observation, even when the native transport
    // remains connected and the cause is rejection, authentication, or version validation.
    session.sink.fail(events::EventDeliveryError::Observation(
        forge_provider_api::ObservationFailure::LifecycleUnavailable.with_cause(
            "Codex binding configuration could not be completed",
            error.clone(),
        ),
    ));
    match error {
        ProviderError::Failure {
            failure,
            message,
            source,
        } => {
            let phase = match failure.phase() {
                forge_provider_api::ProviderPhase::Admission => fallback_phase,
                phase => phase,
            };
            let error = ProviderError::from_failure(
                failure
                    .for_operation(ProviderOperation::ThreadConfigure)
                    .at_phase(phase, forge_provider_api::FailureDisposition::Invalidated),
                message,
            );
            match source {
                Some(source) => error.with_source(source),
                None => error,
            }
        }
        ProviderError::Combined { primary, secondary } => ProviderError::Combined {
            primary: Box::new(invalidate_configuration(session, *primary, fallback_phase)),
            secondary,
        },
        specialized => ProviderError::Combined {
            primary: Box::new(configuration_failure(&specialized, fallback_phase).into()),
            secondary: vec![specialized],
        },
    }
}

/// Normalize specialized safe evidence without losing its separately retained typed detail.
fn configuration_failure(
    error: &ProviderError,
    fallback_phase: forge_provider_api::ProviderPhase,
) -> ProviderFailure {
    use forge_provider_api::ProviderPhase as Phase;
    use forge_provider_api::lifecycle::ObservationFailureKind as Observation;
    use forge_provider_api::version::{RuntimeProbeFailure, RuntimeVersionError};
    let (kind, phase) = match error {
        ProviderError::Failure { failure: cause, .. } => (
            cause.kind(),
            match cause.phase() {
                Phase::Admission => fallback_phase,
                phase => phase,
            },
        ),
        ProviderError::Combined { primary, .. }
        | ProviderError::WithSource { error: primary, .. }
        | ProviderError::PreparationFailed(primary) => {
            return configuration_failure(primary, fallback_phase);
        }
        ProviderError::PreparationCleanup { cause, .. } => {
            return configuration_failure(cause, fallback_phase);
        }
        ProviderError::Cleanup(report) => {
            return match report.origin() {
                Some(origin) => configuration_failure(origin, fallback_phase),
                None => ProviderFailure::new(
                    ProviderOperation::ThreadConfigure,
                    ProviderFailureKind::Runtime,
                )
                .at_phase(
                    Phase::Collection,
                    forge_provider_api::FailureDisposition::Invalidated,
                ),
            };
        }
        ProviderError::RuntimeVersion(version) => (
            match version {
                RuntimeVersionError::Missing { .. } | RuntimeVersionError::Unsupported { .. } => {
                    ProviderFailureKind::Initialization
                }
                RuntimeVersionError::Malformed { .. } => ProviderFailureKind::Protocol,
                RuntimeVersionError::Probe { failure, .. } => match failure {
                    RuntimeProbeFailure::PermissionDenied => ProviderFailureKind::Authorization,
                    RuntimeProbeFailure::Unavailable => ProviderFailureKind::Transport,
                    RuntimeProbeFailure::TimedOut { .. } => ProviderFailureKind::Timeout,
                },
            },
            Phase::Preparation,
        ),
        ProviderError::RuntimeLaunch { .. } => {
            (ProviderFailureKind::Initialization, Phase::Preparation)
        }
        ProviderError::Observation(observation) => (
            match observation.kind() {
                Observation::LifecycleUnavailable => ProviderFailureKind::Runtime,
                Observation::Overflow | Observation::Disconnected => ProviderFailureKind::Transport,
                Observation::Protocol => ProviderFailureKind::Protocol,
                Observation::OwnershipConflict => ProviderFailureKind::ResourceConflict,
                Observation::UnexpectedExecution => ProviderFailureKind::WrongInvocation,
            },
            Phase::Observation,
        ),
        ProviderError::Delivery(delivery) => (
            match delivery {
                events::EventDeliveryError::Observation(observation) => {
                    return configuration_failure(
                        &ProviderError::Observation(observation.clone()),
                        Phase::Observation,
                    );
                }
                events::EventDeliveryError::Closed => ProviderFailureKind::Transport,
                events::EventDeliveryError::OwnershipMismatch { .. } => {
                    ProviderFailureKind::WrongInvocation
                }
                events::EventDeliveryError::Transport(_)
                | events::EventDeliveryError::InvalidTransportData
                | events::EventDeliveryError::IncompleteTransfer { .. } => {
                    ProviderFailureKind::Protocol
                }
                events::EventDeliveryError::Empty => ProviderFailureKind::Runtime,
            },
            Phase::Observation,
        ),
        ProviderError::Contract(_) => (ProviderFailureKind::Protocol, fallback_phase),
        ProviderError::Unsupported(_) => (ProviderFailureKind::Policy, fallback_phase),
        ProviderError::NotConsumed => (ProviderFailureKind::Rejected, fallback_phase),
        ProviderError::MutationUnconfirmed => (ProviderFailureKind::Unknown, Phase::Dispatch),
        ProviderError::Cancelled | ProviderError::Interrupted => {
            (ProviderFailureKind::Cancelled, fallback_phase)
        }
        ProviderError::Retryable(_) => (ProviderFailureKind::Runtime, fallback_phase),
    };
    ProviderFailure::new(ProviderOperation::ThreadConfigure, kind)
        .at_phase(phase, forge_provider_api::FailureDisposition::Invalidated)
}

/// Reject model controls absent from the native protocol before acquiring resources.
pub(super) fn validate_model_selection(selection: &ModelSelection) -> Result<(), ProviderError> {
    if selection.context_window.is_some() {
        return Err(forge_provider_api::capability::UnsupportedCapability(
            forge_provider_api::capability::ProviderFeature::ContextWindowSelection,
        )
        .into());
    }
    Ok(())
}

/// Resolve native catalog defaults before encoding the thread or turn.
pub(super) async fn resolve_model(
    rpc: &NativeRpc,
    selection: &ModelSelection,
    operation: ProviderOperation,
) -> Result<Model, ProviderError> {
    validate_model_selection(selection)?;
    let models = rpc.models(operation).await?;
    let selected = match selection.model.as_deref() {
        Some(id) => models.iter().find(|model| model.id == id),
        None => models.iter().find(|model| model.is_default),
    }
    .ok_or_else(|| failure(operation, ProviderFailureKind::Rejected))?;
    selection
        .service_tier
        .validate_model(selected)
        .map_err(|source| failure(operation, ProviderFailureKind::Policy).with_source(source))?;
    let reasoning = match &selection.reasoning {
        ReasoningSelection::Default => selected.default_reasoning.clone(),
        ReasoningSelection::Level(level) => {
            if !selected.reasoning.contains(level) {
                return Err(failure(operation, ProviderFailureKind::Policy));
            }
            Some(level.clone())
        }
        ReasoningSelection::Lowest => selected.reasoning.first().cloned(),
    };
    Ok(Model {
        model: selected.id.clone(),
        service_tier: selection.service_tier,
        reasoning,
    })
}
