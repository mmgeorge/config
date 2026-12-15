//! Run native context compaction and reconcile its terminal observations.

use super::CodexProvider;
use super::background::{start_background_reader, stop_background_reader};
use super::session::CodexBinding;
use super::turn::{collect_settled_execution, publish_event};
use crate::error::{combine_primary, failure};
use crate::transport::requests;
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::events;
use forge_provider_api::session::BindingId;
use forge_provider_api::{AdapterActivity, ProviderError, ProviderFailure};
use std::sync::Arc;
use std::sync::atomic::Ordering;

impl CodexProvider {
    pub(super) async fn compact_binding(
        &self,
        binding: &BindingId,
        request: forge_provider_api::CompactionRequest,
    ) -> Result<forge_provider_api::CompactionResult, ProviderError> {
        let operation =
            crate::operation::current().expect("compaction retains its operation owner");
        request.validate_context(&operation.context)?;
        let session = self.binding(binding).await?;
        let observation = session.observations.read().await;
        let admission = session.admission.lock().await;
        session.check_input_admission(ProviderOperation::ThreadCompact)?;
        if *observation {
            return Err(failure(
                ProviderOperation::ThreadCompact,
                ProviderFailureKind::BindingClosed,
            ));
        }
        if request.scope.thread_id() != &session.owner {
            return Err(failure(
                ProviderOperation::ThreadCompact,
                ProviderFailureKind::WrongInvocation,
            ));
        }
        // A terminal event can arrive before its reader returns. Join only a
        // settled execution; compaction must never interrupt an active turn.
        collect_settled_execution(&session).await?;
        if session.active.lock().await.is_some() {
            return Err(failure(
                ProviderOperation::ThreadCompact,
                ProviderFailureKind::ExecutionActive,
            ));
        }
        // Transfer exclusive notification consumption from the idle reader.
        crate::operation::check()?;
        stop_background_reader(&session).await?;
        let result = compact_session(&session, operation.context.id(), request).await;
        if matches!(&result, Err(ProviderError::Failure { failure, .. })
            if matches!(failure.kind(), ProviderFailureKind::Timeout | ProviderFailureKind::Transport | ProviderFailureKind::Protocol | ProviderFailureKind::Cancelled)
                && failure.disposition() != forge_provider_api::FailureDisposition::Unchanged)
        {
            // Unknown native completion cannot authorize another prompt on this binding.
            session.invalidated.store(true, Ordering::Release);
            session.fenced.store(true, Ordering::Release);
            if let Err(error) = &result {
                let mut cause = session.close_failure.lock().await;
                if cause.is_none() {
                    *cause = Some(error.clone());
                }
            }
            session.sink.fail(events::EventDeliveryError::Observation(
                forge_provider_api::lifecycle::ObservationFailure::LifecycleUnavailable.with_cause(
                    "Codex compaction could not be collected",
                    result
                        .as_ref()
                        .expect_err("failure branch retains its error")
                        .clone(),
                ),
            ));
            // The native reader can return interruption before the retained supervisor
            // selects its cleanup hook. Collect this binding's exclusive runtime here too.
            drop(admission);
            drop(observation);
            let cleanup = crate::operation::cleanup(self.close_binding(binding)).await;
            return match (result, cleanup) {
                (Err(primary), Err(secondary)) => Err(combine_primary(primary, secondary)),
                (Err(error), Ok(())) | (Ok(_), Err(error)) => Err(error),
                (Ok(compaction), Ok(())) => Ok(forge_provider_api::CompactionResult {
                    compaction,
                    watermark: session.sink.watermark(),
                }),
            };
        }
        let restarted = start_background_reader(&session).await;
        match (result, restarted) {
            (result, Ok(start)) => {
                if let Some(start) = start {
                    let _ = start.send(());
                }
                result.map(|compaction| forge_provider_api::CompactionResult {
                    compaction,
                    watermark: session.sink.watermark(),
                })
            }
            (Ok(_), Err(error)) => Err(error),
            (Err(primary), Err(secondary)) => Err(ProviderError::Combined {
                primary: Box::new(primary),
                secondary: vec![secondary],
            }),
        }
    }
}

/// Run native compaction while admission and notification consumption are exclusively owned.
async fn compact_session(
    session: &Arc<CodexBinding>,
    operation_id: &forge_provider_api::OperationId,
    request: forge_provider_api::CompactionRequest,
) -> Result<forge_provider_api::Compaction, ProviderError> {
    session
        .normalization
        .lock()
        .await
        .bind(Some(request.scope.clone()));
    let result = observe_compaction(session, operation_id).await;
    // Release the operation scope so later provider-initiated compaction keeps its native
    // identity and automatic provenance instead of inheriting this host attempt.
    session
        .normalization
        .lock()
        .await
        .bind(None::<forge_provider_api::EventScope>);
    result
}

/// Dispatch native compaction and read its notifications until the thread reports a terminal state.
async fn observe_compaction(
    session: &Arc<CodexBinding>,
    operation_id: &forge_provider_api::OperationId,
) -> Result<forge_provider_api::Compaction, ProviderError> {
    let thread_id = session.history_id();
    session
        .rpc
        .lock()
        .await
        .acknowledge(
            "thread/compact/start",
            requests::Thread {
                thread_id: thread_id.as_str(),
            },
            ProviderOperation::ThreadCompact,
        )
        .await?;
    loop {
        let mut message = session.rpc.lock().await.receive().await?;
        session.mcp_context.lock().await.normalize(&mut message);
        let mut output = crate::events::normalization::CodexOutput::default();
        session
            .normalization
            .lock()
            .await
            .normalize(&message, &mut output, None, &session.workspace)
            .await
            .map_err(|source| {
                failure(
                    ProviderOperation::ThreadCompact,
                    ProviderFailureKind::Protocol,
                )
                .with_source(source)
            })?;
        let mut completed = None;
        for event in output.event {
            match &event {
                AdapterActivity::Thread {
                    event:
                        forge_provider_api::ThreadEvent::CompactionUpdated {
                            compaction: update, ..
                        },
                    ..
                } if update.thread_id == session.owner.clone().as_str()
                    && update.state != forge_provider_api::compaction::CompactionState::Running =>
                {
                    completed = Some(update.as_ref().clone());
                }
                // Codex reports a failed compaction turn as an error on that turn, which
                // the normalizer lifts to the thread because the operation owns no turn.
                AdapterActivity::Thread {
                    thread_id,
                    event: forge_provider_api::ThreadEvent::Error { error, .. },
                } if thread_id == &session.owner.clone() => {
                    completed = Some(failed_compaction(session, operation_id, error));
                }
                _ => {}
            }
            publish_event(session, event).await?;
        }
        if let Some(compaction) = completed {
            return Ok(compaction);
        }
    }
}

/// Create the terminal failure record for a host compaction attempt from a native thread error.
fn failed_compaction(
    session: &CodexBinding,
    operation_id: &forge_provider_api::OperationId,
    error: &ProviderFailure,
) -> forge_provider_api::Compaction {
    forge_provider_api::Compaction {
        id: operation_id.as_str().to_owned(),
        thread_id: session.owner.clone().as_str().to_owned(),
        state: forge_provider_api::compaction::CompactionState::Failed,
        manual: true,
        started_at_ms: None,
        completed_at_ms: None,
        result: forge_provider_api::compaction::CompactionResult {
            error: Some(ProviderFailure::new(
                ProviderOperation::ThreadCompact,
                error.kind(),
            )),
            ..Default::default()
        },
    }
}
