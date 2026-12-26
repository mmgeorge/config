use copilot_sdk::types::{Attachment, DeliveryMode as SendMode, MessageOptions};
use forge_provider_api::input::FileAttachment;
use forge_provider_api::{ProviderError, ProviderErrorKind, ProviderOperation};

/// Encode explicitly admitted files without discovering attachments in prompt text.
pub(crate) fn message<'attachment>(
    prompt: String,
    attachments: impl IntoIterator<Item = &'attachment FileAttachment>,
) -> MessageOptions {
    let message =
        MessageOptions::new(prompt).with_agent_mode(copilot_sdk::types::AgentMode::Interactive);
    let attachments: Vec<_> = attachments
        .into_iter()
        .map(|attachment| Attachment::File {
            path: attachment.path.clone(),
            display_name: Some(attachment.label.clone()),
            line_range: None,
        })
        .collect();
    if attachments.is_empty() {
        return message;
    }
    message.with_attachments(attachments)
}

/// Hand one tracked native input to the SDK writer before waiting for its acknowledgement.
pub(crate) async fn send(
    session: &copilot_sdk::session::Session,
    message: MessageOptions,
    send: Option<&forge_provider_api::submission::SendReporter>,
    turn: &super::turn::TurnLedger,
    operation: ProviderOperation,
) -> Result<String, forge_provider_api::ProviderError> {
    use std::future::Future;
    use std::task::Poll;
    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct SendMessage<'a> {
        session_id: &'a str,
        prompt: String,
        agent_mode: copilot_sdk::types::AgentMode,
        #[serde(skip_serializing_if = "Option::is_none")]
        attachments: Option<Vec<Attachment>>,
        #[serde(skip_serializing_if = "Option::is_none")]
        mode: Option<SendMode>,
    }
    // Reject an unencodable attachment before starting a native send.
    let params = serde_json::to_value(SendMessage {
        session_id: session.id().as_ref(),
        prompt: message.prompt,
        agent_mode: copilot_sdk::types::AgentMode::Interactive,
        attachments: message.attachments,
        mode: message.mode,
    })
    .map_err(|_| ProviderError::InputNotConsumed(None))?;
    let sending = session.client().call("session.send", Some(params));
    tokio::pin!(sending);
    // The first poll hands the frame to the SDK writer. Release the turn lock
    // before waiting for its reply so the provider can still interrupt the turn.
    let immediate = std::future::poll_fn(|context| {
        Poll::Ready(turn.send_to_writer(|| {
            tracing::trace!(
                target: "forge::record",
                event_name = "provider.request",
                provider = "copilot",
                direction = "outgoing",
                method = "session.send",
                thread_id = %session.id(),
            );
            match sending.as_mut().poll(context) {
                Poll::Ready(result) => Some(result),
                Poll::Pending => None,
            }
        }))
    })
    .await?;
    if immediate.as_ref().is_none_or(Result::is_ok)
        && let Some(send) = send
    {
        send.confirm();
    }
    let reply = match immediate {
        Some(result) => result,
        None => sending.await,
    };
    let response = acknowledgement(operation, reply.map(serde_json::from_value));
    tracing::trace!(
        target: "forge::record",
        event_name = "provider.response",
        provider = "copilot",
        direction = "incoming",
        method = "session.send",
        thread_id = %session.id(),
        succeeded = response.is_ok(),
    );
    response
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct Acknowledgement {
    message_id: String,
}

/// Preserve the failing SDK boundary after the send reaches the native writer.
fn acknowledgement(
    operation: ProviderOperation,
    reply: copilot_sdk::Result<serde_json::Result<Acknowledgement>>,
) -> Result<String, ProviderError> {
    use copilot_sdk::{ErrorKind, ProtocolErrorKind, SessionErrorKind};
    let reply = reply.map_err(|error| {
        let kind = match error.kind() {
            ErrorKind::Rpc { .. } => ProviderErrorKind::Rejected,
            ErrorKind::Protocol(ProtocolErrorKind::UncorrelatedRejection { .. }) => {
                ProviderErrorKind::Protocol
            }
            ErrorKind::Protocol(ProtocolErrorKind::RequestCancelled) => {
                ProviderErrorKind::Cancelled
            }
            ErrorKind::Session(SessionErrorKind::Timeout(_)) => ProviderErrorKind::Timeout,
            ErrorKind::Session(SessionErrorKind::NotFound(_)) => ProviderErrorKind::SessionMissing,
            ErrorKind::Session(SessionErrorKind::EventLoopClosed) => ProviderErrorKind::Transport,
            ErrorKind::Protocol(_) | ErrorKind::Json => ProviderErrorKind::Protocol,
            ErrorKind::Io => ProviderErrorKind::Transport,
            ErrorKind::GitHubTokenProvider => ProviderErrorKind::Authentication,
            _ => ProviderErrorKind::Unknown,
        };
        acknowledgement_failure(operation, kind, super::error::sdk_message(&error))
    })?;
    reply
        .ok()
        .map(|reply| reply.message_id)
        .filter(|id| !id.is_empty())
        .ok_or_else(|| acknowledgement_failure(operation, ProviderErrorKind::Protocol, None))
}

fn acknowledgement_failure(
    operation: ProviderOperation,
    kind: ProviderErrorKind,
    message: Option<&str>,
) -> ProviderError {
    ProviderError::from_failure(
        forge_provider_api::ProviderOperationError::new(operation, kind).at_phase(
            forge_provider_api::ProviderPhase::ReadingResult,
            forge_provider_api::FailureDisposition::Uncertain,
        ),
        message.map(str::to_owned),
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Preserve send errors without exposing native response payloads.
    #[tokio::test]
    async fn send_failures_preserve_error_classification_without_native_payloads() {
        #[derive(serde::Serialize, serde::Deserialize)]
        struct Probe<'a> {
            fixture: &'a str,
            prompt: &'a str,
        }
        let (client, peer) = crate::test_client::client(|request| {
            use crate::test_peer;
            let response = match request.params::<Probe>().fixture {
                "rpc" => test_peer::failure(
                    request,
                    -32001,
                    "Request session.send failed with message: private-native-detail",
                    Some("private-data"),
                ),
                "malformed" => test_peer::response(request, {
                    #[derive(serde::Serialize)]
                    #[serde(rename_all = "camelCase")]
                    struct MalformedReply<'a> {
                        message_id: Option<&'a str>,
                        body: &'a str,
                    }
                    MalformedReply {
                        message_id: None,
                        body: "private-reply",
                    }
                }),
                _ => test_peer::response(request, test_peer::message("private-native-id", None)),
            };
            vec![response]
        });
        for case in ["rpc", "malformed", "success"] {
            let reply = crate::transport::request::call(
                &client,
                "session.send",
                Some(Probe {
                    fixture: case,
                    prompt: "private-prompt",
                }),
            )
            .await;
            let result = acknowledgement(ProviderOperation::TurnStart, reply);
            if case == "success" {
                assert_eq!(result.unwrap(), "private-native-id");
            } else {
                let error = result.as_ref().unwrap_err();
                assert_eq!(
                    error.message(),
                    (case == "rpc").then_some("private-native-detail")
                );
                assert!(!error.to_string().contains("private-data"));
                let kind = if case == "rpc" {
                    ProviderErrorKind::Rejected
                } else {
                    ProviderErrorKind::Protocol
                };
                assert!(matches!(
                    result,
                    Err(ProviderError::Failure { failure, .. })
                        if failure.kind() == kind
                            && failure.disposition() == forge_provider_api::FailureDisposition::Uncertain
                ));
            }
        }
        drop(client);
        peer.collected().await;
    }
}
