use forge_provider_api::input::FileAttachment;
use forge_provider_api::{
    CoveredInput, InvocationScope, ProviderError, ProviderFailureKind, ProviderOperation,
};
use github_copilot_sdk::types::{Attachment, MessageOptions};

/// Identify the delivery boundary that still has the original failure evidence.
#[derive(Clone, Copy, Debug)]
pub(super) enum DeliveryStage {
    Send,
    Acknowledgement,
    SendingReceipt,
    AcceptanceReceipt,
    AcceptanceChannel,
}

/// Correlate failure-only diagnostics without retaining the request or the native reply.
pub(super) struct DeliveryTrace {
    scope: InvocationScope,
    input: Option<CoveredInput>,
    operation: ProviderOperation,
    started: std::time::Instant,
}

impl DeliveryTrace {
    /// Create the diagnostic identity before either foreground or steering delivery.
    pub(super) fn new(
        scope: &InvocationScope,
        input: Option<CoveredInput>,
        operation: ProviderOperation,
    ) -> Self {
        Self {
            scope: scope.clone(),
            input,
            operation,
            started: std::time::Instant::now(),
        }
    }

    /// Record only controlled categories and numeric RPC codes, never SDK error text.
    pub(super) fn failure(
        &self,
        stage: DeliveryStage,
        kind: ProviderFailureKind,
        code: Option<i64>,
    ) {
        tracing::warn!(target: "forge::provider", event_name = "provider.input_delivery_failed",
            provider = "copilot", operation = ?self.operation, stage = ?stage, kind = ?kind, code,
            session_id = self.scope.thread_id.host_parts().ok().map(|(session, _)| session),
            exchange_id = self.scope.exchange_id.as_str(), turn_id = self.scope.turn_id.as_str(),
            submission_id = self.input.as_ref().map(|input| input.submission_id().as_str()),
            attempt_id = self.input.as_ref().map(|input| input.attempt_id().as_str()),
            elapsed_ms = u64::try_from(self.started.elapsed().as_millis()).unwrap_or(u64::MAX));
    }
}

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
    trace: &DeliveryTrace,
) -> Result<String, forge_provider_api::ProviderError> {
    use super::request::SdkRequest;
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
    let sending = session
        .client()
        .call("session.send", Some(params))
        .trace_request("session.send");
    tokio::pin!(sending);
    // Client::call commits its writer-actor frame before its first yield. Poll it
    // once before confirming dispatch; response latency cannot block cancellation.
    let immediate = std::future::poll_fn(|context| {
        Poll::Ready(
            authority
                .commit(|| {
                    super::operation::dispatch()?;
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
    acknowledgement(trace, reply)
}

/// Preserve the failing SDK boundary after the send reaches the native writer.
fn acknowledgement(
    trace: &DeliveryTrace,
    reply: github_copilot_sdk::Result<serde_json::Value>,
) -> Result<String, ProviderError> {
    use github_copilot_sdk::{ErrorKind, ProtocolErrorKind, SessionErrorKind};
    let reply = reply.map_err(|error| {
        let (kind, code) = match error.kind() {
            ErrorKind::Rpc { code } => (ProviderFailureKind::Rejected, Some(i64::from(*code))),
            ErrorKind::Protocol(ProtocolErrorKind::UncorrelatedRejection { code, .. }) => {
                (ProviderFailureKind::Protocol, Some(*code))
            }
            ErrorKind::Protocol(ProtocolErrorKind::RequestCancelled) => {
                (ProviderFailureKind::Cancelled, None)
            }
            ErrorKind::Session(SessionErrorKind::Timeout(_)) => {
                (ProviderFailureKind::Timeout, None)
            }
            ErrorKind::Session(SessionErrorKind::NotFound(_)) => {
                (ProviderFailureKind::SessionMissing, None)
            }
            ErrorKind::Session(SessionErrorKind::EventLoopClosed) => {
                (ProviderFailureKind::Transport, None)
            }
            ErrorKind::Protocol(_) | ErrorKind::Json => (ProviderFailureKind::Protocol, None),
            ErrorKind::Io => (ProviderFailureKind::Transport, None),
            ErrorKind::GitHubTokenProvider => (ProviderFailureKind::Authentication, None),
            _ => (ProviderFailureKind::Unknown, None),
        };
        trace.failure(DeliveryStage::Send, kind, code);
        acknowledgement_failure(trace.operation, kind, super::error::sdk_message(&error))
    })?;
    #[derive(serde::Deserialize)]
    #[serde(rename_all = "camelCase")]
    struct Acknowledgement {
        message_id: String,
    }
    serde_json::from_value::<Acknowledgement>(reply)
        .ok()
        .map(|reply| reply.message_id)
        .filter(|id| !id.is_empty())
        .ok_or_else(|| {
            trace.failure(
                DeliveryStage::Acknowledgement,
                ProviderFailureKind::Protocol,
                None,
            );
            acknowledgement_failure(trace.operation, ProviderFailureKind::Protocol, None)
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
    use std::sync::{Arc, Mutex};
    use tracing::instrument::WithSubscriber;
    use tracing_subscriber::{Layer, layer::SubscriberExt};

    #[derive(Clone, Default)]
    struct Records(Arc<Mutex<Vec<String>>>);

    impl<S: tracing::Subscriber> Layer<S> for Records {
        /// Capture the structured fields emitted at the SDK boundary, not the SDK's own events.
        fn on_event(
            &self,
            event: &tracing::Event<'_>,
            _: tracing_subscriber::layer::Context<'_, S>,
        ) {
            if event.metadata().target() == "forge::provider" {
                let mut fields = String::new();
                event.record(
                    &mut |field: &tracing::field::Field, value: &dyn std::fmt::Debug| {
                        use std::fmt::Write;
                        write!(fields, "{}={value:?};", field.name()).unwrap();
                    },
                );
                self.0.lock().unwrap().push(fields);
            }
        }
    }

    /// Distinguish RPC rejection from malformed success without disclosing either payload.
    #[tokio::test]
    async fn provider_error_message_delivery_failure_records_only_correlated_metadata() {
        let records = Records::default();
        let subscriber =
            tracing::Dispatch::new(tracing_subscriber::registry().with(records.clone()));
        let trace = DeliveryTrace::new(
            &InvocationScope::new(
                forge_provider_api::ThreadId::host("session", "root").unwrap(),
                "exchange",
            ),
            Some(CoveredInput::new(
                forge_provider_api::SubmissionId::try_from("input".to_owned()).unwrap(),
                forge_provider_api::DeliveryAttemptId::new("attempt").unwrap(),
            )),
            ProviderOperation::TurnStart,
        );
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
                    crate::test_peer::encode(MalformedReply {
                        message_id: None,
                        body: "private-reply",
                    })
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
            .with_subscriber(subscriber.clone())
            .await;
            let result =
                tracing::dispatcher::with_default(&subscriber, || acknowledgement(&trace, reply));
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
        let rows = records.0.lock().unwrap();
        let requests: Vec<_> = rows
            .iter()
            .filter(|row| row.contains("method=\"session.send\""))
            .collect();
        assert_eq!(requests.len(), 6);
        let (pairs, _) = requests.as_chunks::<2>();
        for (pair, outcome) in pairs.iter().zip(["error", "ok", "ok"]) {
            assert!(pair[0].contains("provider.request.started"), "{pair:?}");
            assert!(pair[1].contains("provider.request.finished"), "{pair:?}");
            assert!(
                pair[1].contains(&format!("outcome=\"{outcome}\"")),
                "{pair:?}"
            );
        }
        assert!(rows.iter().all(|row| !row.contains("private-")), "{rows:?}");
        let rows: Vec<_> = rows.iter().filter(|row| row.contains("stage=")).collect();
        assert_eq!(rows.len(), 2);
        assert!(
            rows[0].contains("stage=Send") && rows[0].contains("code=-32001"),
            "{rows:?}"
        );
        assert!(rows[1].contains("stage=Acknowledgement"), "{rows:?}");
        for row in rows.iter() {
            assert!(
                row.contains("attempt_id=\"attempt\"")
                    && row.contains("session_id=\"session\"")
                    && row.contains("elapsed_ms="),
                "{row}"
            );
        }
    }
}
