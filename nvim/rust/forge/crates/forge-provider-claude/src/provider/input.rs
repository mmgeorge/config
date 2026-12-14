//! Send prompts and steering through the same user frame and receipt lifecycle.

use super::ClaudeBinding;
use super::interrupt::INTERRUPT_GRACE;
use super::error::unanswered_interrupt;
use crate::transport::conversation::wait_command;
use crate::transport::wire::stdin::UserInput;
use crate::transport::wire::stdout::CommandState;
use forge_provider_api::{
    FailureDisposition, ProviderError, ProviderFailure, ProviderFailureKind, ProviderOperation,
    ProviderPhase,
};
use forge_provider_runtime::error::failure;
use std::sync::Arc;

/// The turn one written input belongs to, as its delivery sees it.
pub(super) struct DeliveryTurn<'a> {
    /// Reports that the turn's prompt was written; a steer joins a turn that already reported.
    pub(super) dispatch: Option<&'a forge_provider_api::submission::DispatchReporter>,
    /// Fires when the turn is interrupted.
    pub(super) cancellation: &'a tokio_util::sync::CancellationToken,
}

/// Write one user input and commit its delivery evidence through the host receipt.
///
/// The CLI reports `command_lifecycle queued` once it owns the input, which is the acceptance
/// evidence; the write alone proves nothing. When the turn's cancellation fires while the CLI has
/// not acknowledged the written input, `INTERRUPT_GRACE` bounds the rest of that wait. A steer
/// needs the bound as much as a prompt: the turn ends only after every steer's delivery settles,
/// so an unanswered steer would otherwise hold the interrupted turn open.
pub(super) async fn deliver_input(
    session: &ClaudeBinding,
    operation: ProviderOperation,
    input: UserInput,
    session_id: &str,
    receipt: Option<&Arc<dyn forge_provider_api::submission::InputReceipt>>,
    turn: DeliveryTurn<'_>,
    observer: &mut tokio::sync::watch::Receiver<CommandState>,
) -> Result<(), ProviderError> {
    let sending = receipt
        .map(|receipt| {
            checkpoint_token(false, session_id, &input.uuid, receipt.as_ref(), operation)
        })
        .transpose()?;
    let accepted = receipt
        .map(|receipt| checkpoint_token(true, session_id, &input.uuid, receipt.as_ref(), operation))
        .transpose()?;
    if let Some(receipt) = receipt {
        receipt
            .clone()
            .record_sending(sending)
            .await
            .map_err(|error| error.for_operation(operation))?;
    }
    let result = async {
        session.conversation.write(&input).await?;
        if let Some(dispatch) = turn.dispatch {
            dispatch.confirm();
        }
        let acknowledged = wait_command(observer, |state| state != CommandState::Other, operation);
        tokio::pin!(acknowledged);
        tokio::select! {
            biased;
            state = &mut acknowledged => state?,
            // The input is written, so only the CLI's silence keeps this wait open. A CLI that
            // stays silent for the interrupt grace period is wedged; the caller invalidates the
            // binding on this failure so Harness can restart it.
            _ = turn.cancellation.cancelled() => {
                tokio::time::timeout(INTERRUPT_GRACE, acknowledged)
                    .await
                    .map_err(|error| unanswered_interrupt().with_source(error))??
            }
        };
        if let Some(receipt) = receipt {
            receipt
                .clone()
                .record_accepted(accepted)
                .await
                .map_err(|error| match &error {
                    ProviderError::Failure { failure, message, .. } => {
                        ProviderError::from_failure(
                            failure
                                .for_operation(operation)
                                .at_phase(ProviderPhase::Persistence, FailureDisposition::Uncertain),
                            message.clone(),
                        )
                        .with_source(error)
                    }
                    _ => ProviderError::Combined {
                        primary: Box::new(
                            ProviderFailure::new(operation, ProviderFailureKind::Unknown)
                                .at_phase(ProviderPhase::Persistence, FailureDisposition::Uncertain)
                                .into(),
                        ),
                        secondary: vec![error],
                    },
                })?;
        }
        Ok::<(), ProviderError>(())
    }
    .await;
    if let (Err(error), Some(receipt)) = (&result, receipt)
        && let Err(record) = receipt
            .clone()
            .record_failure(error.clone().for_operation(operation))
            .await
    {
        return Err(ProviderError::Combined {
            primary: Box::new(error.clone()),
            secondary: vec![record],
        });
    }
    result
}

/// Encode recovery evidence naming the input's session, uuid, and journal attempt.
fn checkpoint_token(
    accepted: bool,
    session_id: &str,
    uuid: &str,
    receipt: &dyn forge_provider_api::submission::InputReceipt,
    operation: ProviderOperation,
) -> Result<forge_provider_api::RecoveryToken, ProviderError> {
    #[derive(serde::Serialize)]
    struct Checkpoint<'a> {
        accepted: bool,
        attempt: &'a str,
        input: &'a str,
        provider: &'static str,
        session: &'a str,
        submission: &'a str,
        version: u8,
    }
    let attempt = receipt.attempt_id()?;
    let bytes = serde_json::to_vec(&Checkpoint {
        accepted,
        attempt: attempt.as_str(),
        input: uuid,
        provider: "claude",
        session: session_id,
        submission: receipt.id().as_str(),
        version: 1,
    })
    .map_err(|error| failure(operation, ProviderFailureKind::Protocol).with_source(error))?;
    forge_provider_api::RecoveryToken::new(bytes)
        .map_err(|error| failure(operation, ProviderFailureKind::Rejected).with_source(error))
}

fn prompt_input(input: &forge_provider_api::PromptInput) -> String {
    match input {
        forge_provider_api::PromptInput::Text(text) => text.clone(),
        forge_provider_api::PromptInput::Skill { name, arguments } => {
            format!("/{name} {arguments}")
        }
    }
}

/// Render the user's own words of one turn input, or nothing for a Harness-started turn.
pub(super) fn user_text(input: &forge_provider_api::forge::TurnInput) -> String {
    input.user_input().map(prompt_input).unwrap_or_default()
}
