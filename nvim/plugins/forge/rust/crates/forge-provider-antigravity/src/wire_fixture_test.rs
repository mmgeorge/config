//! Verify private submission ordering, native terminal evidence and callback withdrawal.

use super::{AcpConnection, AcpHandler, AcpLaunch, input::AcpSubmission};
use crate::events::{ClientReply, ClientRequest};
use crate::support::peer::{Empty, RequestId, call, reply};
use crate::support::{FixtureReceipt, InMemoryPeer, wire_peer_handler};
use agent_client_protocol::v1::schema::{ContentBlock, PromptRequest, RequestPermissionOutcome};
use async_trait::async_trait;
use forge_provider_api::ProviderError;
use forge_provider_api::submission::InputReceipt;
use serde_json::Value;

fn prompt(text: &str) -> PromptRequest {
    PromptRequest::new("fixture", vec![text.into()])
}

fn permission_callback(id: &str) -> crate::events::Permission {
    crate::events::Permission {
        session_id: id.into(),
        tool_call: crate::events::Tool::default(),
        options: Vec::new(),
    }
}

#[derive(serde::Serialize)]
#[serde(rename_all = "camelCase")]
struct Withdraw<'a> {
    request_id: &'a str,
}
use std::{collections::BTreeMap, sync::Arc};

struct IgnoreCallbacks;

#[async_trait]
impl AcpHandler for IgnoreCallbacks {
    async fn notification(&self, _: &str, _: &Value) -> Result<(), super::AcpConnectionError> {
        Ok(())
    }
    async fn request(
        &self,
        _: ClientRequest,
    ) -> Result<ClientReply, super::AcpConnectionError> {
        Err(super::AcpConnectionError::Configuration(
            "fixture did not expect a callback",
        ))
    }
}

struct WireFixture {
    connection: AcpConnection,
    peer: InMemoryPeer,
    // Declared last: fields drop in order, and Windows cannot delete files still open.
    _directory: tempfile::TempDir,
}

impl WireFixture {
    async fn start(mode: &str) -> Result<Self, Box<dyn std::error::Error>> {
        let directory = tempfile::tempdir()?;
        let mode = mode.to_owned();
        let peer = InMemoryPeer::register(
            directory.path(),
            Box::new(move || wire_peer_handler(mode.clone())),
        );
        let command = vec![peer.program()];
        let environment = BTreeMap::new();
        let workspace = directory.path().to_string_lossy().into_owned();
        let connection = AcpConnection::launch_retained(
            AcpLaunch {
                connector: Some(&peer.connector()),
                process_owner: None,
                command: &command,
                environment: &environment,
                workspace: &workspace,
                profile: None,
            },
            Arc::new(IgnoreCallbacks),
            &Default::default(),
        )
        .await?;
        Ok(Self {
            _directory: directory,
            connection,
            peer,
        })
    }

    async fn ready(&self) -> Result<(), ProviderError> {
        self.connection
            .request("initialize", crate::events::Initialize::default())
            .await
            .map_err(|error| {
                crate::error::acp(error, forge_provider_api::ProviderOperation::ThreadOpen)
            })?;
        self.connection
            .request(
                "session/new",
                agent_client_protocol::v1::schema::NewSessionRequest::new("."),
            )
            .await
            .map_err(|error| {
                crate::error::acp(error, forge_provider_api::ProviderOperation::ThreadOpen)
            })?;
        Ok(())
    }
}

#[tokio::test]
async fn prompt_terminal_response_commits_native_acceptance_and_normalizes_cancelled_stop() {
    for (mode, outcome) in [
        (
            "ok",
            super::PromptOutcome::Completed(forge_provider_api::turn::TurnCompletionReason::Normal),
        ),
        ("cancelled", super::PromptOutcome::Cancelled),
        ("unknown_stop", super::PromptOutcome::Unknown),
    ] {
        let fixture = WireFixture::start(mode).await.unwrap();
        fixture.ready().await.unwrap();
        let receipt = FixtureReceipt::named("fixture-submission");
        let image = forge_provider_api::input::FileAttachment {
            path: fixture._directory.path().join("image.png"),
            label: "image.png".into(),
            media_type: "image/png".into(),
            contents: forge_provider_api::input::AttachmentContents::InlineImage(Arc::new(vec![
                1_u8, 2, 3,
            ])),
            context: "image context".into(),
        };
        let prompt = super::attachments::input("prompt".into(), &[image], true).unwrap();
        let result = fixture
            .connection
            .submit(
                AcpSubmission::Prompt,
                PromptRequest::new("fixture", prompt),
                Some(receipt.clone()),
                None,
                None,
                None,
                None,
            )
            .await;
        assert_eq!(result.unwrap().outcome(), outcome);
        {
            let state = receipt.state.lock().unwrap();
            assert!(state.sending && state.accepted && !state.rejected && !state.failed);
        }
        let requests = fixture.peer.requests();
        let request = requests
            .iter()
            .find(|request| request.method == "session/prompt")
            .unwrap();
        assert_eq!(
            request.params.prompt,
            vec![
                ContentBlock::from("image context"),
                ContentBlock::Image(agent_client_protocol::v1::schema::ImageContent::new(
                    "AQID",
                    "image/png"
                )),
                ContentBlock::from("prompt"),
            ],
        );
        fixture.connection.shutdown().await.unwrap();
    }
}

/// Each ACP prompt owns its receipt even when a steer causes the first reply to arrive early.
#[tokio::test]
async fn early_root_reply_cannot_accept_pending_steer() {
    let fixture = WireFixture::start("steering_split").await.unwrap();
    fixture.ready().await.unwrap();
    let original_receipt = FixtureReceipt::named("original");
    let steer_receipt = FixtureReceipt::named("steer");
    let scope = forge_provider_api::InvocationScope::new(
        forge_provider_api::testing::root_thread("fixture-owner"),
        "fixture-turn",
    );
    let (dispatch, mut handoff) = forge_provider_api::submission::DispatchReporter::channel(
        forge_provider_api::BindingId::new("fixture-binding").unwrap(),
        scope.clone(),
        steer_receipt.id().clone(),
        steer_receipt.attempt_id().unwrap(),
    );
    let original = fixture.connection.submit(
        AcpSubmission::Prompt,
        prompt("original"),
        Some(original_receipt.clone()),
        None,
        None,
        None,
        None,
    );
    tokio::pin!(original);
    assert!(futures_util::poll!(&mut original).is_pending());

    fixture.peer.wait_for_request("session/prompt").await;
    let steer = fixture.connection.submit(
        AcpSubmission::Steer,
        prompt("steer"),
        Some(steer_receipt.clone()),
        Some(&dispatch),
        None,
        None,
        None,
    );
    tokio::pin!(steer);
    assert!(futures_util::poll!(&mut steer).is_pending());
    assert_eq!(handoff.wait().await.unwrap().scope(), &scope);
    original.await.unwrap();
    assert!(original_receipt.state.lock().unwrap().accepted);
    {
        let state = steer_receipt.state.lock().unwrap();
        assert!(state.sending && !state.accepted);
    }

    fixture
        .connection
        .request("fixture/release", Empty {})
        .await
        .unwrap();
    steer.await.unwrap();
    assert!(steer_receipt.state.lock().unwrap().accepted);
    fixture.connection.shutdown().await.unwrap();
}

/// Derive terminal order from the peer even when the consumers resume in reverse order.
#[tokio::test]
async fn wire_reply_order_survives_reverse_waiter_order() {
    let fixture = WireFixture::start("steer_ends_first").await.unwrap();
    fixture.ready().await.unwrap();
    let root = fixture.connection.submit(
        AcpSubmission::Prompt,
        prompt("root"),
        Some(FixtureReceipt::named("root")),
        None,
        None,
        None,
        None,
    );
    let steer = fixture.connection.submit(
        AcpSubmission::Steer,
        prompt("steer"),
        Some(FixtureReceipt::named("steer")),
        None,
        None,
        None,
        None,
    );
    tokio::pin!(root, steer);
    assert!(futures_util::poll!(&mut root).is_pending());
    assert!(futures_util::poll!(&mut steer).is_pending());
    // The peer replies to the steer first, then releases the root before acknowledging this call.
    fixture
        .connection
        .request("fixture/release", Empty {})
        .await
        .unwrap();
    let root = root.await.unwrap();
    let steer = steer.await.unwrap();
    assert_eq!(steer.outcome(), super::PromptOutcome::Cancelled);
    assert_eq!(
        root.latest(steer).outcome(),
        super::PromptOutcome::Completed(forge_provider_api::turn::TurnCompletionReason::Normal),
    );
    fixture.connection.shutdown().await.unwrap();
}

/// Each steer is accepted when the request it interrupted replies, and the last one ends the turn.
#[tokio::test]
async fn chained_steers_are_each_accepted_by_the_previous_reply() {
    let fixture = WireFixture::start("steering_split").await.unwrap();
    fixture.ready().await.unwrap();
    let cancellation = crate::transport::PromptCancellation::default();
    let submit = |kind, text, signal| {
        fixture.connection.submit(
            kind,
            prompt(text),
            Some(FixtureReceipt::named(text)),
            None,
            Some(&cancellation),
            None,
            signal,
        )
    };
    let (first_signal, mut first_accepted) = tokio::sync::oneshot::channel();
    let (second_signal, mut second_accepted) = tokio::sync::oneshot::channel();
    let root = submit(AcpSubmission::Prompt, "root", None);
    tokio::pin!(root);
    assert!(futures_util::poll!(&mut root).is_pending());
    let first = submit(AcpSubmission::Steer, "first", Some(first_signal));
    tokio::pin!(first);
    assert!(futures_util::poll!(&mut first).is_pending());
    root.await.unwrap();
    // Drive the first steer until the handoff reply accepts it.
    tokio::select! {
        biased;
        accepted = &mut first_accepted => accepted.unwrap().unwrap(),
        _ = &mut first => panic!("the first steer's own reply has not arrived"),
    }
    assert!(second_accepted.try_recv().is_err());
    let second = submit(AcpSubmission::Steer, "second", Some(second_signal));
    tokio::pin!(second);
    assert!(futures_util::poll!(&mut second).is_pending());
    let first_end = first.await.unwrap();
    assert!(first_end.usage().is_none());
    tokio::select! {
        biased;
        accepted = &mut second_accepted => accepted.unwrap().unwrap(),
        _ = &mut second => panic!("the second steer's own reply has not arrived"),
    }
    fixture
        .connection
        .request("fixture/release", Empty {})
        .await
        .unwrap();
    // The final native reply closes admission before its receipt worker resumes.
    let late = submit(AcpSubmission::Steer, "after terminal", None);
    tokio::pin!(late);
    assert!(matches!(
        futures_util::poll!(&mut late),
        std::task::Poll::Ready(Err(ProviderError::NotConsumed))
    ));
    cancellation.notify(&fixture.connection, "fixture").unwrap();
    let second_end = second.await.unwrap();
    assert_eq!(
        second_end
            .usage()
            .map(crate::transport::response::NativePromptUsage::tokens),
        Some(forge_provider_api::usage::TokenUsage {
            input: Some(28775),
            cached_input: Some(12485),
            reasoning: Some(2467),
            output: Some(3756),
        }),
    );
    assert_eq!(first_end.latest(second_end).usage(), second_end.usage());
    fixture
        .connection
        .request("fixture/barrier", Empty {})
        .await
        .unwrap();
    assert!(
        fixture
            .peer
            .requests()
            .iter()
            .all(|request| request.method != "session/cancel")
    );
    assert_eq!(
        fixture
            .peer
            .requests()
            .iter()
            .filter(|request| request.method == "session/prompt")
            .count(),
        3,
    );
    fixture.connection.shutdown().await.unwrap();
}

/// Reject both kinds of input before publication and preserve their distinct retry semantics.
#[tokio::test]
async fn pre_dispatch_cancellation_keeps_prompts_and_steers_off_the_wire() {
    let fixture = WireFixture::start("ok").await.unwrap();
    fixture.ready().await.unwrap();
    for (kind, text) in [
        (AcpSubmission::Prompt, "root"),
        (AcpSubmission::Steer, "steer"),
    ] {
        let receipt = FixtureReceipt::named(text);
        let cancellation = crate::transport::PromptCancellation::default();
        cancellation.stop();
        let error = fixture
            .connection
            .submit(
                kind,
                prompt(text),
                Some(receipt.clone()),
                None,
                Some(&cancellation),
                None,
                None,
            )
            .await
            .unwrap_err();
        match kind {
            AcpSubmission::Prompt => assert!(error.is_clean_cancellation()),
            AcpSubmission::Steer => assert!(matches!(error, ProviderError::NotConsumed)),
        }
        let state = receipt.state.lock().unwrap();
        assert!(state.rejected && !state.accepted && !state.failed);
    }
    assert!(
        fixture
            .peer
            .requests()
            .iter()
            .all(|request| request.method != "session/prompt")
    );
    fixture.connection.shutdown().await.unwrap();
}

/// Order direct cancellation after every published request and prevent any later publication.
#[tokio::test]
async fn one_wire_cancel_follows_all_published_prompts_and_prevents_late_steer() {
    let fixture = WireFixture::start("cancel_multiple").await.unwrap();
    fixture.ready().await.unwrap();
    let cancellation = crate::transport::PromptCancellation::default();
    let original_receipt = FixtureReceipt::named("original");
    let steer_receipt = FixtureReceipt::named("pending-steer");
    let original = fixture.connection.submit(
        AcpSubmission::Prompt,
        prompt("original"),
        Some(original_receipt.clone()),
        None,
        Some(&cancellation),
        None,
        None,
    );
    tokio::pin!(original);
    assert!(futures_util::poll!(&mut original).is_pending());

    let steer = fixture.connection.submit(
        AcpSubmission::Steer,
        prompt("pending steer"),
        Some(steer_receipt.clone()),
        None,
        Some(&cancellation),
        None,
        None,
    );
    tokio::pin!(steer);
    assert!(futures_util::poll!(&mut steer).is_pending());

    cancellation.notify(&fixture.connection, "fixture").unwrap();
    cancellation.notify(&fixture.connection, "fixture").unwrap();
    let late_receipt = FixtureReceipt::named("late-steer");
    let late = fixture
        .connection
        .submit(
            AcpSubmission::Steer,
            prompt("late steer"),
            Some(late_receipt.clone()),
            None,
            Some(&cancellation),
            None,
            None,
        )
        .await;
    assert!(matches!(late, Err(ProviderError::NotConsumed)));

    let (original, steer) = tokio::join!(original, steer);
    assert_eq!(
        original.unwrap().outcome(),
        crate::transport::response::PromptOutcome::Cancelled,
    );
    assert_eq!(
        steer.unwrap().outcome(),
        crate::transport::response::PromptOutcome::Cancelled,
    );
    assert!(original_receipt.state.lock().unwrap().accepted);
    assert!(steer_receipt.state.lock().unwrap().accepted);
    assert!(late_receipt.state.lock().unwrap().rejected);

    let requests = fixture.peer.requests();
    let methods = requests
        .iter()
        .map(|request| request.method.as_str())
        .collect::<Vec<_>>();
    assert_eq!(
        methods,
        [
            "initialize",
            "session/new",
            "session/prompt",
            "session/prompt",
            "session/cancel"
        ],
    );
    fixture.connection.shutdown().await.unwrap();
}

#[derive(Default)]
struct PendingPermissionCallbacks {
    withdrawn_started: tokio::sync::Notify,
    withdrawn_release: tokio::sync::Notify,
    withdrawn_dropped: tokio::sync::Notify,
    unrelated_started: tokio::sync::Notify,
    unrelated_release: tokio::sync::Notify,
}

struct CallbackDropNotice<'callback>(&'callback tokio::sync::Notify);

impl Drop for CallbackDropNotice<'_> {
    fn drop(&mut self) {
        self.0.notify_one();
    }
}

#[async_trait]
impl AcpHandler for PendingPermissionCallbacks {
    async fn notification(&self, _: &str, _: &Value) -> Result<(), super::AcpConnectionError> {
        Ok(())
    }

    async fn request(
        &self,
        request: ClientRequest,
    ) -> Result<ClientReply, super::AcpConnectionError> {
        let ClientRequest::Permission(callback) = request else {
            panic!("expected a permission callback")
        };
        let response = match callback.session_id.as_str() {
            "withdrawn" => {
                let _drop_notice = CallbackDropNotice(&self.withdrawn_dropped);
                self.withdrawn_started.notify_one();
                self.withdrawn_release.notified().await;
                crate::tools::permission::permission_reply(Some(
                    "withdrawn-choice",
                ))
            }
            "unrelated" => {
                self.unrelated_started.notify_one();
                self.unrelated_release.notified().await;
                crate::tools::permission::permission_reply(Some(
                    "fixture-choice",
                ))
            }
            _ => panic!("unexpected permission callback"),
        };
        Ok(ClientReply::Permission(response))
    }
}

/// A native cancellation withdraws only the approval with the matching wire request ID.
#[tokio::test]
async fn wire_permission_cancellation_drops_only_the_withdrawn_callback() {
    let directory = tempfile::tempdir().unwrap();
    let (reply_sender, mut replies) = tokio::sync::mpsc::unbounded_channel();
    let peer = InMemoryPeer::register(
        directory.path(),
        Box::new(move || {
            let reply_sender = reply_sender.clone();
            let mut ordinary_messages = wire_peer_handler("ok".into());
            Box::new(move |request| match request.method.as_str() {
                "fixture/inject_permissions" => vec![
                    reply(&request.id, Empty {}),
                    call(
                        Some("withdrawn"),
                        "session/request_permission",
                        permission_callback("withdrawn"),
                    ),
                    call(
                        Some("unrelated"),
                        "session/request_permission",
                        permission_callback("unrelated"),
                    ),
                ],
                "fixture/withdraw_permission" => vec![
                    call(
                        None,
                        "$/cancel_request",
                        Withdraw {
                            request_id: "withdrawn",
                        },
                    ),
                    reply(&request.id, Empty {}),
                ],
                "" => {
                    reply_sender.send(request.clone()).unwrap();
                    Vec::new()
                }
                _ => ordinary_messages(request),
            })
        }),
    );
    let callbacks = Arc::new(PendingPermissionCallbacks::default());
    let connection = AcpConnection::launch_retained(
        AcpLaunch {
            connector: Some(&peer.connector()),
            process_owner: None,
            command: &[peer.program()],
            environment: &BTreeMap::new(),
            workspace: directory.path().to_str().unwrap(),
            profile: None,
        },
        callbacks.clone(),
        &Default::default(),
    )
    .await
    .unwrap();
    connection
        .request("initialize", crate::events::Initialize::default())
        .await
        .unwrap();
    connection
        .request("fixture/inject_permissions", Empty {})
        .await
        .unwrap();
    callbacks.withdrawn_started.notified().await;
    callbacks.unrelated_started.notified().await;
    connection
        .request("fixture/withdraw_permission", Empty {})
        .await
        .unwrap();
    // The acknowledgement follows the cancellation frame on the same byte stream.
    callbacks.withdrawn_release.notify_one();
    callbacks.withdrawn_dropped.notified().await;
    let withdrawn = replies.recv().await.unwrap();
    assert_eq!(withdrawn.id, RequestId::Text("withdrawn".into()));
    assert_eq!(
        withdrawn.result.unwrap().outcome,
        RequestPermissionOutcome::Cancelled
    );

    callbacks.unrelated_release.notify_one();
    let unrelated = replies.recv().await.unwrap();
    assert_eq!(unrelated.id, RequestId::Text("unrelated".into()));
    assert!(
        matches!(unrelated.result.unwrap().outcome, RequestPermissionOutcome::Selected(choice) if choice.option_id.0.as_ref() == "fixture-choice")
    );
    connection.shutdown().await.unwrap();
}
