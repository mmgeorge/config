//! Send prompts and steering through the same user frame and receipt lifecycle.

use super::ClaudeBinding;
use super::interrupt::INTERRUPT_GRACE;
use crate::thread_events::wait_for_command;
use crate::transport::wire::stdin::UserInput;
use crate::transport::wire::stdout::CommandState;
use forge_provider_api::{ProviderError, ProviderOperation};
use forge_provider_runtime::dedicated::unanswered_interrupt;
use std::sync::Arc;

/// The tracked handoff and cancellation signal for a native input write.
pub(super) struct InputSendContext<'a> {
    /// Reports that this prompt or steer was written.
    pub(super) send: Option<&'a forge_provider_api::submission::SendReporter>,
    /// Fires when the turn is interrupted.
    pub(super) cancellation: &'a tokio_util::sync::CancellationToken,
}

/// Write one user input and record the CLI's acknowledgement through the host receipt.
///
/// The CLI reports `command_lifecycle queued` once it owns the input, which is the acceptance
/// evidence. When the turn's cancellation fires while the CLI has
/// not acknowledged the written input, `INTERRUPT_GRACE` bounds the rest of that wait. A steer
/// needs the same bound as a prompt because the turn waits for all outstanding steer receipts,
/// so an unanswered steer would otherwise hold the interrupted turn open.
pub(super) async fn send_input(
    bound: &ClaudeBinding,
    operation: ProviderOperation,
    input: UserInput,
    receipt: &Arc<dyn forge_provider_api::submission::InputReceipt>,
    turn: InputSendContext<'_>,
    command_state: &mut tokio::sync::watch::Receiver<CommandState>,
) -> Result<(), ProviderError> {
    receipt
        .clone()
        .record_sending()
        .await
        .map_err(|error| error.for_operation(operation))?;

    let result = async {
        bound.native.thread.write(&input).await?;
        if let Some(send) = turn.send {
            send.confirm();
        }
        let acknowledged = wait_for_command(
            command_state,
            |state| state != CommandState::Other,
            operation,
        );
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
        receipt
            .clone()
            .record_accepted()
            .await
            .map_err(|error| error.for_operation(operation))?;
        Ok::<(), ProviderError>(())
    }
    .await;
    if let Err(error) = &result
        && let Err(record) = receipt
            .clone()
            .record_failure(error.clone().for_operation(operation))
            .await
    {
        return Err(error.clone().with_secondary(record));
    }
    result
}
