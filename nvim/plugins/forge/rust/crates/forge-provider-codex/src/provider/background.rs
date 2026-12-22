//! Drain native observations while a binding has no foreground reader.

use super::session::{BackgroundReader, CodexBinding};
use super::turn::publish_event;
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::events;
use forge_provider_api::{ProviderError, ProviderFailure};
use serde::Deserialize;
use std::sync::Arc;
use std::sync::atomic::Ordering;
use tokio::sync::mpsc;

/// Revoke local authority before publishing fatal idle-observer loss and retain its first native cause.
pub(super) async fn invalidate_background_observer(
    session: &CodexBinding,
    error: ProviderError,
    observation: forge_provider_api::ExecutionFault,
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
            observation.provider_kind(),
        )
        .at_phase(
            forge_provider_api::ProviderPhase::Observation,
            forge_provider_api::FailureDisposition::Invalidated,
        ),
    };
    let observation = if observation.causes().next().is_none() {
        observation.with_cause(
            "Codex idle app-server event intake or delivery",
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
                    if retained.runtime.report_exit().await {
                        return Ok(());
                    }
                    let socket_lost = retained.rpc.lock().await.transport_lost();
                    let observation = match &error {
                        ProviderError::Execution(observation)
                        | ProviderError::Delivery(events::EventDeliveryError::Execution(
                            observation,
                        )) => observation.clone(),
                        ProviderError::Failure { failure: cause, .. }
                            if cause.kind() == ProviderFailureKind::Transport =>
                        {
                            forge_provider_api::ExecutionFault::new(forge_provider_api::ExecutionFaultKind::TransportDisconnected)
                        }
                        ProviderError::Failure { failure: cause, .. }
                            if cause.kind() == ProviderFailureKind::Protocol =>
                        {
                            forge_provider_api::ExecutionFault::InvalidRequiredEvent
                        }
                        _ => forge_provider_api::ExecutionFault::CompletionUnconfirmed,
                    };
                    let error = invalidate_background_observer(&retained, error, observation).await;
                    return if socket_lost { Ok(()) } else { Err(error) };
                }
            };
            let parameters = super::turn::NoticeParameters::deserialize(&message.params).unwrap_or_default();
            if parameters.thread_id.is_some_and(|thread| thread != retained.history_id().as_str())
                && message.id.is_none()
            {
                continue;
            }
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
                                forge_provider_api::ExecutionFault::CompletionUnconfirmed,
                            )
                            .await);
                        }
                    }
                }
                Ok(None) => {}
                Err(error) => {
                    let error = crate::events::normalization::decode_failure(error);
                    let observation = forge_provider_api::ExecutionFault::InvalidRequiredEvent
                        .with_cause("Codex idle event normalization", error.clone());
                    return Err(invalidate_background_observer(
                        &retained,
                        error,
                        observation,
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
