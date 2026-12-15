//! Drain native observations while a binding has no foreground reader.

use super::session::{BackgroundReader, CodexBinding};
use super::turn::publish_event;
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::events;
use forge_provider_api::{ProviderError, ProviderFailure};
use std::sync::Arc;
use std::sync::atomic::Ordering;
use tokio::sync::mpsc;

/// Revoke local authority before publishing fatal idle-observer loss and retain its first native cause.
pub(super) async fn invalidate_background_observer(
    session: &CodexBinding,
    error: ProviderError,
    observation: forge_provider_api::ObservationFailure,
) -> ProviderError {
    session.invalidated.store(true, Ordering::Release);
    session.fenced.store(true, Ordering::Release);
    let mut cause = session.close_failure.lock().await;
    if cause.is_none() {
        *cause = Some(error.clone());
    }
    drop(cause);
    let failure = match &error {
        ProviderError::Failure { failure, .. } => *failure,
        _ => ProviderFailure::new(
            ProviderOperation::TurnStart,
            match observation.kind() {
                forge_provider_api::lifecycle::ObservationFailureKind::Protocol => {
                    ProviderFailureKind::Protocol
                }
                forge_provider_api::lifecycle::ObservationFailureKind::OwnershipConflict => {
                    ProviderFailureKind::ResourceConflict
                }
                forge_provider_api::lifecycle::ObservationFailureKind::UnexpectedExecution => {
                    ProviderFailureKind::WrongInvocation
                }
                forge_provider_api::lifecycle::ObservationFailureKind::Overflow
                | forge_provider_api::lifecycle::ObservationFailureKind::Disconnected => {
                    ProviderFailureKind::Transport
                }
                forge_provider_api::lifecycle::ObservationFailureKind::LifecycleUnavailable => {
                    ProviderFailureKind::Runtime
                }
            },
        )
        .at_phase(
            forge_provider_api::ProviderPhase::Observation,
            forge_provider_api::FailureDisposition::Invalidated,
        ),
    };
    let observation = if observation.causes().next().is_none() {
        observation.with_cause(
            "Codex background observation could not continue",
            error.clone(),
        )
    } else {
        observation
    };
    session.sink.unavailable_because(failure, observation).await;
    error
}

/// Observe delayed accounting, thread errors, and identified background work while the binding is idle.
pub(super) async fn start_background_reader(
    session: &Arc<CodexBinding>,
) -> Result<Option<tokio::sync::oneshot::Sender<()>>, ProviderError> {
    let mut slot = session.background_reader.lock().await;
    if let Some(reader) = slot.as_ref()
        && !reader.task.is_finished()
    {
        return Ok(None);
    }
    if let Some(reader) = slot.as_ref() {
        let result = reader.task.join().await;
        slot.take();
        result?;
    }
    let (cancel, mut cancelled) = mpsc::unbounded_channel();
    let (start, started) = tokio::sync::oneshot::channel();
    let retained = session.clone();
    let task = tokio::spawn(async move {
        tokio::select! {
            result = started => if result.is_err() { return Ok(()); },
            signal = cancelled.recv() => if signal.is_some() { return Ok(()); },
        }
        loop {
            let pending = retained.pending_messages.lock().await.pop_front();
            let received = match pending {
                Some(message) => Ok(message),
                None => tokio::select! {
                    signal = cancelled.recv() => if signal.is_some() { break; } else { continue; },
                    received = async { retained.rpc.lock().await.receive().await } => received,
                },
            };
            let mut message = match received {
                Ok(message) => message,
                Err(error) => {
                    let observation = match &error {
                        ProviderError::Observation(observation)
                        | ProviderError::Delivery(events::EventDeliveryError::Observation(
                            observation,
                        )) => observation.clone(),
                        ProviderError::Failure { failure: cause, .. }
                            if cause.kind() == ProviderFailureKind::Transport =>
                        {
                            forge_provider_api::ObservationFailure::Disconnected
                        }
                        ProviderError::Failure { failure: cause, .. }
                            if cause.kind() == ProviderFailureKind::Protocol =>
                        {
                            forge_provider_api::ObservationFailure::Protocol
                        }
                        _ => forge_provider_api::ObservationFailure::LifecycleUnavailable,
                    };
                    return Err(
                        invalidate_background_observer(&retained, error, observation).await,
                    );
                }
            };
            retained.mcp_context.lock().await.normalize(&mut message);
            if !message.method.is_empty()
                && let Some(id) = &message.id
            {
                retained.rpc.lock().await.reject_request(id).await?;
                continue;
            }
            let normalized = {
                let mut normalization = retained.normalization.lock().await;
                match normalization
                    .normalize_background(&message, &retained.workspace)
                    .await
                {
                    Ok(Some(events)) => Ok(Some(events)),
                    Ok(None) => {
                        normalization
                            .normalize_retained(&message, &retained.workspace)
                            .await
                    }
                    Err(error) => Err(error),
                }
            };
            match normalized {
                Ok(Some(events)) => {
                    for event in events {
                        if let Err(error) = publish_event(&retained, event).await {
                            return Err(invalidate_background_observer(
                                &retained,
                                error,
                                forge_provider_api::ObservationFailure::LifecycleUnavailable,
                            )
                            .await);
                        }
                    }
                }
                Ok(None) => {}
                Err(error) => {
                    let diagnostic = crate::events::normalization::safe_diagnostic(&error)
                        .unwrap_or("Codex background event could not be normalized");
                    let error = Arc::new(error);
                    return Err(invalidate_background_observer(
                        &retained,
                        ProviderError::from_failure(
                            ProviderFailure::new(
                                ProviderOperation::TurnStart,
                                ProviderFailureKind::Protocol,
                            ),
                            Some(diagnostic.to_owned()),
                        )
                        .with_source(Arc::clone(&error)),
                        forge_provider_api::ObservationFailure::Protocol
                            .with_cause(diagnostic, error),
                    )
                    .await);
                }
            }
        }
        Ok(())
    });
    *slot = Some(BackgroundReader {
        cancel,
        task: forge_provider_runtime::retained_task::RetainedTask::new(
            ProviderOperation::TurnStart,
            task,
        ),
    });
    Ok(Some(start))
}

/// Return the socket reader to the retained session before another operation takes it.
pub(super) async fn stop_background_reader(session: &CodexBinding) -> Result<(), ProviderError> {
    let mut slot = session.background_reader.lock().await;
    if let Some(reader) = slot.as_ref() {
        let _ = reader.cancel.send(());
        let result = reader.task.join().await;
        slot.take();
        result?;
    }
    Ok(())
}
