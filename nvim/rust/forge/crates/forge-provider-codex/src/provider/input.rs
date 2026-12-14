//! Share input rendering, receipt handling, and native identity across prompts and steers.

use super::session::CodexBinding;
use crate::error::failure;
use crate::transport::requests;
use forge_provider_api::ProviderError;
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::events;
use forge_provider_api::input::PromptInput;
use forge_provider_api::session::PromptRequest;
use std::sync::Arc;
use std::sync::atomic::Ordering;

pub(super) async fn record_receipt_failure(
    receipt: Arc<dyn forge_provider_api::submission::InputReceipt>,
    primary: ProviderError,
) -> ProviderError {
    match receipt.record_failure(primary.clone()).await {
        Ok(()) => primary,
        Err(cleanup) => ProviderError::Combined {
            primary: Box::new(primary),
            secondary: vec![cleanup],
        },
    }
}

pub(super) async fn fence_unobserved_acceptance(
    session: &CodexBinding,
    _request: &PromptRequest,
    turn_id: Option<&str>,
    primary: ProviderError,
) -> ProviderError {
    let mut errors = vec![primary];
    if let Some(turn_id) = turn_id {
        let thread_id = session.history_id();
        if let Err(error) = session
            .rpc
            .lock()
            .await
            .acknowledge(
                "turn/interrupt",
                requests::Interrupt {
                    thread_id: thread_id.as_str(),
                    turn_id,
                },
                ProviderOperation::TurnInterrupt,
            )
            .await
        {
            errors.push(error);
        }
    }
    session.fenced.store(true, Ordering::Release);
    if let Some(execution) = session.active.lock().await.as_mut() {
        execution.turn_updates.send_replace(None);
    }
    let primary = errors
        .first()
        .expect("the acceptance failure is retained")
        .clone();
    session.sink.fail(events::EventDeliveryError::Observation(
        forge_provider_api::lifecycle::ObservationFailure::Disconnected.with_cause(
            "Codex input acceptance could not be observed",
            primary,
        ),
    ));
    let mut errors = errors.into_iter();
    let primary = errors
        .next()
        .unwrap_or_else(|| failure(ProviderOperation::TurnStart, ProviderFailureKind::Unknown));
    let secondary = errors.collect::<Vec<_>>();
    if secondary.is_empty() {
        primary
    } else {
        ProviderError::Combined {
            primary: Box::new(primary),
            secondary,
        }
    }
}

fn input_text(input: &PromptInput) -> String {
    match input {
        PromptInput::Text(text) => text.clone(),
        PromptInput::Skill { name, arguments } => {
            format!("Use skill {name} with arguments: {arguments}")
        }
    }
}

/// Render the user's own words of one turn input, or nothing for a Harness-started turn.
pub(super) fn user_text(input: &forge_provider_api::forge::TurnInput) -> String {
    input.user_input().map(input_text).unwrap_or_default()
}

/// Join non-empty prompt parts with one line break, keeping a block directly before its text.
pub(super) fn joined(parts: impl IntoIterator<Item = String>) -> String {
    parts
        .into_iter()
        .filter(|part| !part.is_empty())
        .collect::<Vec<_>>()
        .join("\n")
}

/// Encode the exact attempt identity for native message correlation.
pub(super) fn native_input_id(
    submission: &forge_provider_api::SubmissionId,
    attempt: &forge_provider_api::DeliveryAttemptId,
) -> String {
    serde_json::to_string(&["forge-input-v2", submission.as_str(), attempt.as_str()])
        .expect("string identity arrays always serialize")
}

/// Recover the Forge submission that a native `userMessage.clientId` echoes.
///
/// Returns `None` for client IDs that `native_input_id` did not produce, such as input another
/// client added to the shared thread.
pub(crate) fn submission_from_client_id(
    client_id: &str,
) -> Option<forge_provider_api::SubmissionId> {
    let [scheme, submission, _attempt]: [String; 3] = serde_json::from_str(client_id).ok()?;
    (scheme == "forge-input-v2")
        .then(|| forge_provider_api::SubmissionId::try_from(submission).ok())
        .flatten()
}
