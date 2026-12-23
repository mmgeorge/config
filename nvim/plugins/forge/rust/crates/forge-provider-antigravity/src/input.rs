//! Encode ACP input and correlate prompt publication with native delivery evidence.

use super::AcpConnection;
use agent_client_protocol::v1::schema::{self as acp, PromptRequest};
use forge_provider_api::submission::InputReceipt;
use forge_provider_api::{
    FailureDisposition, ProviderError, ProviderFailure, ProviderFailureKind, ProviderOperation,
    ProviderPhase, RecoveryToken,
};
use forge_provider_runtime::error::{failure, reject_before_dispatch};
use std::sync::Arc;

/// Select the ACP v1 operation whose response provides delivery evidence.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum AcpSubmission {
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

/// Report the agent's first activity for a prompt that is still running.
///
/// ACP v1 answers `session/prompt` only when the turn ends. Until then, the agent's own
/// activity for the prompt's turn is the only evidence that it took the prompt.
#[async_trait::async_trait]
pub(super) trait PromptObservation: Send + Sync {
    /// Record that the native writer took the prompt, so later activity can answer it.
    fn published(&self);

    /// Wait until the agent reports activity for the turn of the published prompt.
    async fn observed(&self);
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
    /// - With `observation` (a root prompt), the agent's first activity for the prompt's turn.
    ///   A stop that kills the agent after that point finds an accepted prompt instead of an
    ///   uncertain send, so the host does not queue a copy the agent would answer twice.
    /// - For a steer published behind a still-open request, that request's reply. Antigravity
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
        receipt: Option<Arc<dyn InputReceipt>>,
        dispatch: Option<&forge_provider_api::submission::DispatchReporter>,
        cancellation: Option<&crate::transport::PromptCancellation>,
        observation: Option<&dyn PromptObservation>,
        acceptance: Option<AcceptanceSignal>,
    ) -> Result<crate::transport::response::NativePromptEnd, ProviderError> {
        let mut acceptance = acceptance;
        let result = self
            .submit_and_accept(
                kind,
                parameter,
                receipt,
                dispatch,
                cancellation,
                observation,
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
        receipt: Option<Arc<dyn InputReceipt>>,
        dispatch: Option<&forge_provider_api::submission::DispatchReporter>,
        cancellation: Option<&crate::transport::PromptCancellation>,
        observation: Option<&dyn PromptObservation>,
        acceptance: &mut Option<AcceptanceSignal>,
    ) -> Result<crate::transport::response::NativePromptEnd, ProviderError> {
        let method = kind.method();
        let operation = kind.operation();
        let session_id = parameter.session_id.0.clone();
        let sending_checkpoint = receipt
            .as_ref()
            .map(|receipt| checkpoint(false, method, &session_id, receipt.as_ref(), operation))
            .transpose()?;
        let accepted_checkpoint = receipt
            .as_ref()
            .map(|receipt| checkpoint(true, method, &session_id, receipt.as_ref(), operation))
            .transpose()?;
        if let Some(receipt) = &receipt {
            receipt
                .clone()
                .record_sending(sending_checkpoint)
                .await
                .map_err(|error| error.for_operation(operation))?;
        }
        let mut accepted_early = false;
        let response =
            match self.publish_prompt(method, parameter, dispatch, cancellation, observation) {
                Ok(None) => Ok(None),
                Err(error) => Err(error),
                Ok(Some(mut published)) => {
                    let handoff = published.take_handoff();
                    let reply = self.await_prompt_reply(published, &session_id, cancellation);
                    tokio::pin!(reply);
                    let taken = async {
                        match (handoff, observation) {
                            // The connection owns the sender, so the wait ends at that reply.
                            (Some(mut handoff), _) => {
                                let _ = handoff.wait_for(|replied| *replied).await;
                            }
                            (None, Some(observation)) => observation.observed().await,
                            (None, None) => std::future::pending().await,
                        }
                    };
                    match &receipt {
                        Some(receipt) => tokio::select! {
                            biased;
                            response = &mut reply => response.map(Some),
                            () = taken => {
                                // A commit that fails here is retried when the reply arrives, which
                                // reports a failure that persists. A stop that already discarded the
                                // receipt refuses the commit, and the receipt keeps the stop's decision.
                                accepted_early = receipt
                                    .clone()
                                    .record_accepted(accepted_checkpoint.clone())
                                    .await
                                    .is_ok();
                                if accepted_early && let Some(signal) = acceptance.take() {
                                    let _ = signal.send(Ok(()));
                                }
                                reply.await.map(Some)
                            }
                        },
                        None => reply.await.map(Some),
                    }
                }
            };
        let response = match response {
            Ok(Some(native_end)) => Ok(native_end),
            Ok(None) => {
                if kind == AcpSubmission::Prompt {
                    return Err(match receipt {
                        Some(receipt) => {
                            reject_before_dispatch(&receipt, ProviderError::Cancelled).await
                        }
                        None => ProviderError::Cancelled,
                    });
                }
                if let Some(receipt) = receipt {
                    receipt
                        .record_rejected(ProviderError::InputNotConsumed(None))
                        .await?;
                }
                return Err(ProviderError::InputNotConsumed(None));
            }
            Err(error) => Err(crate::error::acp(error, operation)),
        };
        let result: Result<crate::transport::response::NativePromptEnd, ProviderError> = async {
            let native_end = response?;
            if let Some(receipt) = &receipt {
                self.retain_prompt_end(
                    &forge_provider_api::CoveredInput::new(
                        receipt.id().clone(),
                        receipt.attempt_id()?,
                    ),
                    native_end,
                )?;
            }
            if let Some(receipt) = receipt.as_ref().filter(|_| !accepted_early) {
                receipt
                    .clone()
                    .record_accepted(accepted_checkpoint)
                    .await
                    .map_err(|error| match error {
                        ProviderError::Failure {
                            failure,
                            message,
                            source,
                        } => {
                            let error = ProviderError::from_failure(
                                failure.for_operation(operation).at_phase(
                                    ProviderPhase::Persistence,
                                    FailureDisposition::Uncertain,
                                ),
                                message,
                            );
                            source.map_or(error.clone(), |source| error.with_source(source))
                        }
                        error => ProviderError::Combined {
                            primary: Box::new(
                                ProviderFailure::new(operation, ProviderFailureKind::Unknown)
                                    .at_phase(
                                        ProviderPhase::Persistence,
                                        FailureDisposition::Uncertain,
                                    )
                                    .into(),
                            ),
                            secondary: vec![error],
                        },
                    })?;
            }
            Ok(native_end)
        }
        .await;
        if let (Err(error), Some(receipt)) = (&result, receipt) {
            let record_result = receipt
                .record_failure(error.clone().for_operation(operation))
                .await;
            if let Err(record_error) = record_result {
                return Err(ProviderError::Combined {
                    primary: Box::new(error.clone()),
                    secondary: vec![record_error],
                });
            }
        }
        result
    }
}

/// Scope opaque evidence to the exact logical input and immutable delivery attempt.
fn checkpoint(
    accepted: bool,
    method: &str,
    session_id: &str,
    receipt: &dyn InputReceipt,
    operation: ProviderOperation,
) -> Result<RecoveryToken, ProviderError> {
    let attempt = receipt.attempt_id()?;
    #[derive(serde::Serialize)]
    struct Checkpoint<'a> {
        accepted: bool,
        attempt: &'a str,
        method: &'a str,
        session: &'a str,
        submission: &'a str,
        version: u8,
    }
    let bytes = serde_json::to_vec(&Checkpoint {
        accepted,
        attempt: attempt.as_str(),
        method,
        session: session_id,
        submission: receipt.id().as_str(),
        version: 2,
    })
    .map_err(|source| failure(operation, ProviderFailureKind::Protocol).with_source(source))?;
    RecoveryToken::new(bytes).map_err(Into::into)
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
