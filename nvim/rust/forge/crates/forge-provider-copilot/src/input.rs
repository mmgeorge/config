use forge_provider_api::input::FileAttachment;
use forge_provider_api::{
    ProviderError, ProviderFailureKind, ProviderOperation,
};
use github_copilot_sdk::types::{Attachment, MessageOptions};

/// Encode explicitly admitted files without discovering attachments in prompt text.
pub fn message<'attachment>(
    prompt: String,
    attachments: impl IntoIterator<Item = &'attachment FileAttachment>,
) -> MessageOptions {
    let message = MessageOptions::new(prompt)
        .with_agent_mode(github_copilot_sdk::types::AgentMode::Interactive);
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
pub async fn send(
    session: &github_copilot_sdk::session::Session,
    message: MessageOptions,
    dispatch: Option<&forge_provider_api::submission::DispatchReporter>,
    authority: super::turn::NativeSendAuthority<'_>,
    operation: ProviderOperation,
) -> Result<String, forge_provider_api::ProviderError> {
    use std::future::Future;
    use std::task::Poll;
    #[derive(serde::Serialize)]
    #[serde(rename_all = "camelCase")]
    struct SendMessage<'a> {
        session_id: &'a str,
        prompt: String,
        agent_mode: github_copilot_sdk::types::AgentMode,
        #[serde(skip_serializing_if = "Option::is_none")]
        attachments: Option<Vec<Attachment>>,
        #[serde(skip_serializing_if = "Option::is_none")]
        mode: Option<github_copilot_sdk::types::DeliveryMode>,
    }
    // Reject an unencodable attachment before committing native dispatch.
    let params = serde_json::to_value(SendMessage {
        session_id: session.id().as_ref(),
        prompt: message.prompt,
        agent_mode: github_copilot_sdk::types::AgentMode::Interactive,
        attachments: message.attachments,
        mode: message.mode,
    })
    .map_err(|_| ProviderError::NotConsumed)?;
    let sending = session.client().call("session.send", Some(params));
    tokio::pin!(sending);
    // Client::call commits its writer-actor frame before its first yield. Poll it
    // once before confirming dispatch; response latency cannot block cancellation.
    let immediate = std::future::poll_fn(|context| {
        Poll::Ready(
            authority
                .commit(|| {
                    super::operation::dispatch()?;
                    tracing::trace!(
                        target: "forge::record",
                        event_name = "provider.request",
                        provider = "copilot",
                        direction = "outgoing",
                        method = "session.send",
                        thread_id = %session.id(),
                    );
                    Ok(match sending.as_mut().poll(context) {
                        Poll::Ready(result) => Some(result),
                        Poll::Pending => None,
                    })
                })
                .and_then(|result| result),
        )
    })
    .await?;
    if immediate.as_ref().is_none_or(Result::is_ok)
        && let Some(dispatch) = dispatch
    {
        dispatch.confirm();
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
    reply: github_copilot_sdk::Result<serde_json::Result<Acknowledgement>>,
) -> Result<String, ProviderError> {
    use github_copilot_sdk::{ErrorKind, ProtocolErrorKind, SessionErrorKind};
    let reply = reply.map_err(|error| {
        let kind = match error.kind() {
            ErrorKind::Rpc { .. } => ProviderFailureKind::Rejected,
            ErrorKind::Protocol(ProtocolErrorKind::UncorrelatedRejection { .. }) => {
                ProviderFailureKind::Protocol
            }
            ErrorKind::Protocol(ProtocolErrorKind::RequestCancelled) => ProviderFailureKind::Cancelled,
            ErrorKind::Session(SessionErrorKind::Timeout(_)) => ProviderFailureKind::Timeout,
            ErrorKind::Session(SessionErrorKind::NotFound(_)) => ProviderFailureKind::SessionMissing,
            ErrorKind::Session(SessionErrorKind::EventLoopClosed) => ProviderFailureKind::Transport,
            ErrorKind::Protocol(_) | ErrorKind::Json => ProviderFailureKind::Protocol,
            ErrorKind::Io => ProviderFailureKind::Transport,
            ErrorKind::GitHubTokenProvider => ProviderFailureKind::Authentication,
            _ => ProviderFailureKind::Unknown,
        };
        acknowledgement_failure(operation, kind, super::error::sdk_message(&error))
    })?;
    reply
        .ok()
        .map(|reply| reply.message_id)
        .filter(|id| !id.is_empty())
        .ok_or_else(|| {
            acknowledgement_failure(operation, ProviderFailureKind::Protocol, None)
        })
}

fn acknowledgement_failure(
    operation: ProviderOperation,
    kind: ProviderFailureKind,
    message: Option<&str>,
) -> ProviderError {
    ProviderError::from_failure(
        forge_provider_api::ProviderFailure::new(operation, kind).at_phase(
            forge_provider_api::ProviderPhase::Observation,
            forge_provider_api::FailureDisposition::Uncertain,
        ),
        message.map(str::to_owned),
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Preserve delivery errors without exposing native response payloads.
    #[tokio::test]
    async fn delivery_failures_preserve_error_classification_without_native_payloads() {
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
            let reply = super::super::request::call(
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
                    ProviderFailureKind::Rejected
                } else {
                    ProviderFailureKind::Protocol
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
