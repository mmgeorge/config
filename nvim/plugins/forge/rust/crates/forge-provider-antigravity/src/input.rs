//! Encode ACP input and correlate native sends with provider acceptance.

use super::AcpConnection;
use crate::callbacks::PromptActivity;
use agent_client_protocol::v1::schema::{self as acp, PromptRequest};
use forge_provider_api::submission::InputReceipt;
use forge_provider_api::{ProviderError, ProviderOperation};
use forge_provider_runtime::error::reject_before_send;
use forge_provider_runtime::prompt::user_text;
use std::sync::Arc;

/// Select the ACP v1 operation whose response provides delivery evidence.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum AcpSubmission {
    Prompt,
    Steer,
}

impl AcpSubmission {
    /// Get the semantic operation for every receipt and native response belonging to this send.
    fn operation(self) -> ProviderOperation {
        match self {
            Self::Prompt => ProviderOperation::TurnStart,
            Self::Steer => ProviderOperation::TurnSteer,
        }
    }

    fn method(self) -> &'static str {
        match self {
            Self::Prompt | Self::Steer => "session/prompt",
        }
    }
}

/// Report the moment a submission is accepted, before its own reply ends the turn.
///
/// A steer's caller returns on this signal while the steer's reply still owns the rest of the
/// turn. It always fires once: with `Ok` at acceptance, or with the submission's failure.
pub(super) type AcceptanceSignal = tokio::sync::oneshot::Sender<Result<(), ProviderError>>;

impl AcpConnection {
    /// Commit ACP's provider-owned delivery evidence around one native send.
    ///
    /// The reply accepts the receipt. The receipt becomes `Accepted` earlier on either signal
    /// that the agent took the request while it is still running:
    ///
    /// - With `prompt_activity` (a root prompt), the agent's first activity for the prompt's turn.
    ///   A stop that kills the agent after that point finds an accepted prompt instead of an
    ///   uncertain send, so the host does not queue a copy the agent would answer twice.
    /// - For a steer sent behind a still-open request, that request's reply. Antigravity
    ///   answers the interrupted request as soon as it takes the steer and keeps working in the
    ///   same turn, so the steer's own reply arrives only when the whole turn ends.
    ///
    /// Without either signal the receipt stays `Sending` until the reply. `acceptance` fires once
    /// at whichever point accepts the receipt, or with the failure.
    #[allow(clippy::too_many_arguments)]
    pub(super) async fn submit(
        &self,
        kind: AcpSubmission,
        parameter: PromptRequest,
        receipt: Arc<dyn InputReceipt>,
        send: Option<&forge_provider_api::submission::SendReporter>,
        cancellation: Option<&crate::transport::PromptCancellation>,
        prompt_activity: Option<&PromptActivity>,
        acceptance: Option<AcceptanceSignal>,
    ) -> Result<crate::transport::response::NativePromptEnd, ProviderError> {
        let mut acceptance = acceptance;
        let result = self
            .submit_and_accept(
                kind,
                parameter,
                receipt,
                send,
                cancellation,
                prompt_activity,
                &mut acceptance,
            )
            .await;
        if let Some(signal) = acceptance.take() {
            let _ = signal.send(result.as_ref().map(|_| ()).map_err(Clone::clone));
        }
        result
    }

    #[allow(clippy::too_many_arguments)]
    async fn submit_and_accept(
        &self,
        kind: AcpSubmission,
        parameter: PromptRequest,
        receipt: Arc<dyn InputReceipt>,
        send: Option<&forge_provider_api::submission::SendReporter>,
        cancellation: Option<&crate::transport::PromptCancellation>,
        prompt_activity: Option<&PromptActivity>,
        acceptance: &mut Option<AcceptanceSignal>,
    ) -> Result<crate::transport::response::NativePromptEnd, ProviderError> {
        let method = kind.method();
        let operation = kind.operation();
        let session_id = parameter.session_id.0.clone();
        receipt
            .clone()
            .record_sending()
            .await
            .map_err(|error| error.for_operation(operation))?;

        let mut accepted_early = false;
        let response =
            match self.send_prompt(method, parameter, send, cancellation, prompt_activity) {
                Ok(None) => Ok(None),
                Err(error) => Err(error),
                Ok(Some(mut sent)) => {
                    let handoff = sent.take_handoff();
                    let reply = self.await_prompt_reply(sent, &session_id, cancellation);
                    tokio::pin!(reply);
                    let taken = async {
                        match (handoff, prompt_activity) {
                            // The connection owns the sender, so the wait ends at that reply.
                            (Some(mut handoff), _) => {
                                let _ = handoff.wait_for(|replied| *replied).await;
                            }
                            (None, Some(prompt_activity)) => prompt_activity.wait().await,
                            (None, None) => std::future::pending().await,
                        }
                    };
                    tokio::select! {
                        biased;
                        response = &mut reply => response.map(Some),
                        () = taken => {
                            // A commit that fails here is retried when the reply arrives, which
                            // reports a failure that persists. A stop that already discarded the
                            // receipt refuses the commit, and the receipt keeps the stop's decision.
                            accepted_early = receipt
                                .clone()
                                .record_accepted()
                                .await
                                .is_ok();
                            if accepted_early && let Some(signal) = acceptance.take() {
                                let _ = signal.send(Ok(()));
                            }
                            reply.await.map(Some)
                        }
                    }
                }
            };
        let response = match response {
            Ok(Some(native_end)) => Ok(native_end),
            Ok(None) => {
                if kind == AcpSubmission::Prompt {
                    return Err(reject_before_send(&receipt, ProviderError::Cancelled).await);
                }
                receipt
                    .record_rejected(ProviderError::InputNotConsumed(None))
                    .await?;
                return Err(ProviderError::InputNotConsumed(None));
            }
            Err(error) => Err(crate::error::acp(error, operation)),
        };
        let result: Result<crate::transport::response::NativePromptEnd, ProviderError> = async {
            let native_end = response?;
            self.retain_prompt_end(
                &forge_provider_api::CoveredInput::new(receipt.id().clone(), receipt.attempt_id()?),
                native_end,
            )?;
            if !accepted_early {
                receipt
                    .clone()
                    .record_accepted()
                    .await
                    .map_err(|error| error.for_operation(operation))?;
            }
            Ok(native_end)
        }
        .await;
        if let Err(error) = &result {
            let record_result = receipt
                .record_failure(error.clone().for_operation(operation))
                .await;
            if let Err(record_error) = record_result {
                return Err(error.clone().with_secondary(record_error));
            }
        }
        result
    }
}

/// Encode current and recovered typed inputs without dropping their elements or files.
pub(super) fn prompt_content(
    request: &forge_provider_api::PromptRequest,
    supports_images: bool,
    base_instructions: Option<&str>,
) -> Result<Vec<acp::ContentBlock>, ProviderError> {
    let compact = request.recovered_inputs.is_empty()
        && matches!(
            request.input.kind(),
            forge_provider_api::forge::TurnKind::UserMessage {
                input: forge_provider_api::PromptInput::Text(text)
            } if text == "/compact"
        );
    if compact {
        return Ok(vec![acp::ContentBlock::from("/compact")]);
    }

    let mut content = Vec::new();
    let push_text = |content: &mut Vec<acp::ContentBlock>, text: String| {
        if !text.is_empty() {
            content.push(acp::ContentBlock::from(text));
        }
    };
    if let Some(instructions) = base_instructions {
        push_text(
            &mut content,
            forge_provider_api::forge::system_instructions_block(instructions),
        );
    }
    // ACP has no mid-session developer channel, so the turn's standing sections and elements
    // travel as one `<forge>` block that the open-time instructions explain.
    push_text(&mut content, request.user_message_block());
    for (index, recovered) in request.recovered_inputs.iter().enumerate() {
        push_text(&mut content, recovered.block(index + 1));
        let mut attachments =
            crate::attachments::input(String::new(), &recovered.attachments, supports_images)?;
        attachments.pop();
        content.extend(attachments);
        push_text(&mut content, user_text(&recovered.input));
    }
    let mut attachments =
        crate::attachments::input(String::new(), &request.attachments, supports_images)?;
    attachments.pop();
    content.extend(attachments);
    push_text(&mut content, user_text(&request.input));
    Ok(content)
}
