//! Exercise turn dispatch, cancellation and settlement.
use super::*;

#[tokio::test]
async fn unknown_methods_warn_once_across_turns_and_ignored_methods_are_silent() {
    let (provider, session, mut events, mut socket) = open_durable().await;
    for (index, turn) in ["atlas", "survey"].into_iter().enumerate() {
        start(&provider, &session, &mut socket, request_for(&session, turn), turn).await;
        for method in [
            "map/legendUpdated",
            "map/legendUpdated",
            "thread/reverted",
            "item/plan/delta",
            "hook/started",
            "rawResponse/completed",
            "remoteControl/status/changed",
            "skills/changed",
            "thread/name/updated",
            "thread/settings/updated",
            "turn/moderationMetadata",
        ] {
            send(&mut socket, peer::Notification { method, params: () }).await;
        }
        send(&mut socket, completed(turn, "completed")).await;
        let (warnings, result) = warnings_and_completion(&mut events).await;
        assert_eq!(warnings.len(), usize::from(index == 0), "{warnings:?}");
        if let Some(warning) = warnings.first() {
            assert!(matches!(warning.kind, forge_provider_api::ProviderWarningKind::UnsupportedNativeEvent));
            assert!(warning.message.as_str().contains("map/legendUpdated"));
        }
        assert!(matches!(result.outcome(), TurnOutcome::Completed { .. }));
    }
}

pub(super) async fn warnings_and_completion(
    events: &mut ProviderEventStream,
) -> (Vec<forge_provider_api::ProviderWarning>, forge_provider_api::TurnResult) {
    let mut warnings = Vec::new();
    loop {
        match events.recv().await.unwrap().unwrap().event {
            ProviderEvent::Provider {
                event: forge_provider_api::ProviderConnectionEvent::Warning(warning),
            } => warnings.push(warning),
            ProviderEvent::Turn {
                event: forge_provider_api::TurnEvent::Completed(completed),
                ..
            } => return (warnings, completed.result().clone()),
            _ => {}
        }
    }
}

/// A rejected display delta must not cancel the turn or poison the next request.
#[tokio::test]
async fn malformed_optional_updates_warn_and_allow_native_completion() {
    #[derive(Serialize)]
    #[serde(rename_all = "camelCase")]
    struct Delta {
        thread_id: &'static str,
        turn_id: &'static str,
        item_id: &'static str,
        summary_index: &'static str,
        delta: &'static str,
        model: &'static str,
    }

    let (provider, session, mut events, mut socket) = open_durable().await;
    start(&provider, &session, &mut socket, request(&session), "atlas").await;
    send(
        &mut socket,
        peer::Notification {
            method: "item/reasoning/summaryTextDelta",
            params: Delta {
                thread_id: peer::THREAD,
                turn_id: "atlas",
                item_id: "map",
                summary_index: "private invalid index",
                delta: "private fragment",
                model: "",
            },
        },
    )
    .await;
    send(&mut socket, peer::commentary_delta("atlas", 7)).await;
    send(&mut socket, peer::commentary_delta("atlas", "Surveyed the quay.")).await;
    send(&mut socket, completed("atlas", "completed")).await;
    let mut warnings = Vec::new();
    let mut commentary = Vec::new();
    loop {
        let event = tokio::select! {
            event = events.recv() => event.unwrap().unwrap().event,
            frame = receive(&mut socket) => panic!("unexpected native request {}", frame.method),
        };
        match event {
            ProviderEvent::Provider {
                event: forge_provider_api::ProviderConnectionEvent::Warning(warning),
            } => warnings.push(warning.message.as_str().to_owned()),
            ProviderEvent::Item {
                event: forge_provider_api::ItemEvent::Message {
                    event: forge_provider_api::MessageItemEvent::Delta(text),
                },
                ..
            } => commentary.push(text),
            ProviderEvent::Turn {
                event: forge_provider_api::TurnEvent::Completed(done),
                ..
            } => {
                assert!(matches!(
                    done.result().outcome(),
                    TurnOutcome::Completed { .. }
                ));
                break;
            }
            _ => {}
        }
    }
    assert!(warnings.iter().any(|text| text.contains("part index")));
    assert!(warnings.iter().any(|text| text.contains("model ID")));
    assert!(warnings.iter().any(|text| text.contains("invalid text")));
    assert!(warnings.iter().all(|text| !text.contains("private")));
    assert_eq!(commentary, ["Surveyed the quay."]);
    start(
        &provider,
        &session,
        &mut socket,
        request_for(&session, "next"),
        "next-map",
    )
    .await;
    send(&mut socket, peer::commentary_delta("atlas", "Late draft.")).await;
    let result = finish(&mut socket, &mut events, "next-map", "completed").await;
    assert!(matches!(result.outcome(), TurnOutcome::Completed { .. }));
    provider.shutdown(context()).await.unwrap();
}

#[tokio::test]
async fn unattributed_reasoning_and_unknown_result_keep_the_thread() {
    let (provider, session, mut events, mut socket) = open_durable().await;
    start(
        &provider,
        &session,
        &mut socket,
        request(&session),
        "harbor",
    )
    .await;
    send(
        &mut socket,
        peer::Notification {
            method: "item/reasoning/summaryTextDelta",
            params: serde_json::json!({ "threadId": peer::THREAD, "delta": "Chart the bay" }),
        },
    )
    .await;
    let result = finish(&mut socket, &mut events, "harbor", "new_terminal_status").await;
    assert_eq!(result.outcome(), TurnOutcome::Unknown);
    start(
        &provider,
        &session,
        &mut socket,
        request_for(&session, "follow-up"),
        "tide",
    )
    .await;
    let follow_up = finish(&mut socket, &mut events, "tide", "completed").await;
    assert!(matches!(follow_up.outcome(), TurnOutcome::Completed { .. }));
    provider.shutdown(context()).await.unwrap();
}

#[tokio::test]
async fn quota_failure_with_invalid_message_keeps_the_original_thread() {
    let (provider, session, mut events, mut socket) = open_durable().await;
    start(&provider, &session, &mut socket, request(&session), "failed-turn").await;
    send(&mut socket, peer::quota_failure_with_invalid_message()).await;
    let (warnings, result) = warnings_and_completion(&mut events).await;
    let TurnOutcome::Failed { error, retry } = result.outcome() else {
        panic!("expected a failed turn");
    };
    assert_eq!(error.kind(), ProviderFailureKind::Quota);
    assert_eq!(error.disposition(), forge_provider_api::FailureDisposition::Uncertain);
    assert_eq!(retry, forge_provider_api::turn::RetryDecision::NotAllowed);
    assert!(warnings.iter().any(|warning| warning.message.as_str().contains("failure message")));

    let next = request_for(&session, "next-survey");
    let request = start(&provider, &session, &mut socket, next, "next-survey").await;
    assert_eq!(request.parameters::<peer::StartTurn>().thread_id, peer::THREAD);
    let result = finish(&mut socket, &mut events, "next-survey", "completed").await;
    assert!(matches!(result.outcome(), TurnOutcome::Completed { .. }));
    provider.shutdown(context()).await.unwrap();
}

#[tokio::test]
async fn malformed_model_does_not_erase_turn_admission() {
    let (provider, session, mut events, mut socket) = open_durable().await;
    let app_server = async {
        answer_native_request(&mut socket, "thread/inject_items", ACK).await;
        answer_native_request(&mut socket, "turn/start", peer::admitted_with_invalid_model("quay"))
            .await;
    };
    let (admitted, _) = tokio::join!(
        provider.turn_start(context(), &session.binding.id, request(&session)),
        app_server,
    );
    admitted.unwrap();
    send(&mut socket, completed("quay", "completed")).await;
    let (warnings, result) = warnings_and_completion(&mut events).await;
    assert!(warnings.iter().any(|warning| warning.message.as_str().contains("model ID")));
    assert!(matches!(result.outcome(), TurnOutcome::Completed { .. }));
    provider.shutdown(context()).await.unwrap();
}

#[tokio::test]
async fn disconnect_interrupts_the_turn_and_a_new_conversation_reloads_the_catalog() {
    let (provider, session, mut events, mut socket) = open_durable().await;
    start(&provider, &session, &mut socket, request(&session), "quay").await;
    socket.close(None).await.unwrap();
    drop(socket);
    loop {
        match events.recv().await {
            Err(forge_provider_api::events::EventDeliveryError::Execution(observation)) => {
                assert_eq!(observation.kind(), forge_provider_api::ExecutionFaultKind::TransportDisconnected);
                break;
            }
            Ok(Some(event)) => assert!(!matches!(event.event, ProviderEvent::Turn {
                event: forge_provider_api::TurnEvent::Completed(_), ..
            })),
            event => panic!("expected loss of observation: {event:?}"),
        }
    }

    let reopened = SessionRequest {
        thread_id: forge_provider_api::testing::root_thread("new-survey"),
        mode: forge_provider_api::SessionMode::Interactive,
        workspace: session.workspace.clone(),
        history: forge_provider_api::SessionHistory::Durable { resume: None },
        configuration: configuration(),
        resource_lease: None,
        tools: Vec::new(),
        tool_endpoint: None,
        system_instructions: String::new(),
    };
    let replacement = async {
        let (stream, _) = session.listener.accept().await.unwrap();
        let mut socket = tokio_tungstenite::accept_async(stream).await.unwrap();
        answer_native_request(
            &mut socket,
            "initialize",
            Reply::Result(peer::Initialize {
                user_agent: Some("codex/0.167.0"),
            }),
        )
        .await;
        assert_eq!(receive(&mut socket).await.method, "initialized");
        answer_native_request(&mut socket, "config/read", peer::native_settings()).await;
        answer_native_request(&mut socket, "model/list", peer::models()).await;
        answer_native_request(&mut socket, "thread/start", opened("new-survey-history")).await;
        no_background_terminals(&mut socket).await;
        socket
    };
    let (opened, _socket) = tokio::join!(provider.thread_open(context(), reopened), replacement);
    let opened = opened.unwrap();
    assert_ne!(opened.binding.id, session.binding.id);
    assert_eq!(
        opened.binding.provider_session_id.as_ref().unwrap().as_str(),
        "new-survey-history"
    );
    provider.terminate(context()).await.unwrap();
    // Shutdown joins the original interrupted turn and reports its retained failure.
    let error = provider.shutdown(context()).await.unwrap_err();
    let ProviderError::Combined { primary, secondary } = error else {
        panic!("expected both transport failures: {error:?}");
    };
    let shutdown = primary.primary_failure().unwrap();
    assert_eq!(shutdown.operation(), ProviderOperation::Shutdown);
    assert_eq!(shutdown.kind(), ProviderFailureKind::Transport);
    assert_eq!(secondary.len(), 1);
    let turn = secondary[0].primary_failure().unwrap();
    assert_eq!(turn.operation(), ProviderOperation::TurnStart);
    assert_eq!(turn.kind(), ProviderFailureKind::Transport);
}

#[tokio::test]
async fn terminating_the_instance_releases_an_active_turn_and_rejects_opens() {
    let (provider, session, _events, mut socket) = open_durable().await;
    start(
        &provider,
        &session,
        &mut socket,
        request(&session),
        "active",
    )
    .await;
    provider.terminate(context()).await.unwrap();
    assert!(!provider.instance_healthy());
    assert!(
        provider
            .terminal_list(context(), &session.binding.id)
            .await
            .is_err()
    );
    let reopened = SessionRequest {
        thread_id: forge_provider_api::testing::root_thread("closed-orchard"),
        mode: forge_provider_api::SessionMode::Interactive,
        workspace: session.workspace.clone(),
        history: forge_provider_api::SessionHistory::Durable { resume: None },
        configuration: configuration(),
        resource_lease: None,
        tools: Vec::new(),
        tool_endpoint: None,
        system_instructions: String::new(),
    };
    assert!(provider.thread_open(context(), reopened).await.is_err());
    provider.shutdown(context()).await.unwrap();
}

/// Request interruption after dispatch, before allowing the peer to acknowledge the start.
/// Codex can reject an interrupt before and immediately after its start notification.
#[tokio::test]
async fn cancellation_before_start_acknowledgment_interrupts_after_admission() {
    let (provider, session, mut events, mut socket) =
        open(forge_provider_api::SessionHistory::Temporary).await;
    let mut input = request(&session);
    input.input = forge_provider_api::forge::TurnInput::new(
        forge_provider_api::forge::TurnKind::Background {
            input: PromptInput::Text("Generate a title".into()),
        },
    );
    let scope = input.scope.clone();
    let binding = &session.binding.id;
    let submitted = provider.turn_start(context(), binding, input);
    tokio::pin!(submitted);
    let frame = tokio::select! {
        result = &mut submitted => panic!("accepted without an acknowledgment: {result:?}"),
        frame = receive(&mut socket) => frame,
    };
    assert_eq!(frame.method, "turn/start");
    let start: peer::StartTurn = frame.parameters();
    assert_eq!(start.summary.as_deref(), Some("concise"));
    assert_eq!(start.approval_policy, "never");
    assert_eq!(start.sandbox_policy.r#type, "readOnly");
    assert!(
        start
            .input
            .iter()
            .all(|peer::Input::Text { text }| !text.contains("<forge>"))
    );
    let interrupt = provider.turn_interrupt(
        context(),
        binding,
        forge_provider_api::CancelRequest {
            scope: scope.clone(),
            input: forge_provider_api::operations::InterruptInput::Retain,
        },
    );
    tokio::pin!(interrupt);
    assert!(futures_util::poll!(&mut interrupt).is_pending());
    let peer = acknowledge_late_start(&mut socket, frame);
    let (accepted, settled, ()) = tokio::join!(submitted, interrupt, peer);
    accepted.unwrap();
    let settled = settled.unwrap();
    assert_eq!(settled.thread_id, session.binding.thread_id);
    assert_eq!(settled.turn_id, scope.turn_id().unwrap());
    assert!(matches!(
        completion(&mut events).await.outcome(),
        TurnOutcome::Interrupted
    ));
    provider.shutdown(context()).await.unwrap();
}

async fn acknowledge_late_start(socket: &mut Socket, frame: Frame) {
    send(
        socket,
        Envelope {
            id: frame.id.unwrap(),
            body: admitted("late-ack-turn"),
        },
    )
    .await;
    #[derive(serde::Deserialize)]
    #[serde(rename_all = "camelCase")]
    struct Interrupt {
        turn_id: String,
    }
    for notification in [
        peer::started("late-ack-turn"),
        peer::Event::Diff {
            thread_id: peer::THREAD,
            turn_id: "late-ack-turn",
            diff: "",
        },
    ] {
        let early = answer_native_request(
            socket,
            "turn/interrupt",
            error(-32600, Some("no active turn to interrupt")),
        )
        .await;
        assert_eq!(early.parameters::<Interrupt>().turn_id, "late-ack-turn");
        send(socket, notification).await;
    }
    let interrupt = receive(socket).await;
    assert_eq!(interrupt.method, "turn/interrupt");
    assert_eq!(interrupt.parameters::<Interrupt>().turn_id, "late-ack-turn");
    send(
        socket,
        peer::command("late-ack-turn", "command", Some("42")),
    )
    .await;
    send(
        socket,
        Envelope {
            id: interrupt.id.unwrap(),
            body: ACK,
        },
    )
    .await;
    send(socket, completed("late-ack-turn", "interrupted")).await;
    no_background_terminals(socket).await;
}

/// Preserve a start notification that arrives before the turn/start response.
#[tokio::test]
async fn response_dispatch_keeps_unrelated_notifications_in_order() {
    let (provider, session, mut events, mut socket) = open_durable().await;
    let peer = async {
        answer_native_request(&mut socket, "thread/inject_items", ACK).await;
        let frame = receive(&mut socket).await;
        assert_eq!(frame.method, "turn/start");
        send(
            &mut socket,
            peer::Event::Early {
                thread_id: peer::THREAD,
                turn_id: "early-turn",
            },
        )
        .await;
        frame
    };
    let (accepted, frame) = tokio::join!(
        provider.turn_start(context(), &session.binding.id, request(&session)),
        peer
    );
    accepted.unwrap();
    send(
        &mut socket,
        Envelope {
            id: frame.id.unwrap(),
            body: Reply::Result(peer::TurnId {
                turn_id: "early-turn",
            }),
        },
    )
    .await;
    let completed = finish(&mut socket, &mut events, "early-turn", "completed").await;
    assert_eq!(completed.checkpoint_id().unwrap().as_str(), "early-turn");
    provider.shutdown(context()).await.unwrap();
}

/// Precede the owning turn's failure with a retryable notification and a child failure.
async fn fail_native_turn(socket: &mut Socket, code: &str, sensitive: bool, reason: Option<&str>) {
    if sensitive {
        send(socket, peer::command("failed-turn", "shell", None)).await;
        no_background_terminals(socket).await;
    }
    for message in [
        peer::retry("failed-turn"),
        peer::child_failure("failed-turn"),
    ] {
        send(socket, message).await;
    }
    send(socket, peer::failed(code, reason, None)).await;
}

/// Canonical failure and legacy publication share the same retained retry permission.
#[tokio::test]
async fn canonical_native_failure_preserves_coverage_and_retry_decision() {
    use ProviderFailureKind::{Authentication, Transport};
    let reason = Some("  Native failure Ω\nrequest 45  ");
    for (code, sensitive, allowed, kind, reason) in [
        ("serverOverloaded", false, true, Transport, reason),
        ("serverOverloaded", false, true, Transport, None),
        ("serverOverloaded", true, false, Transport, reason),
        ("unauthorized", false, false, Authentication, reason),
    ] {
        let (provider, session, mut events, mut socket) = open_durable().await;
        let mut input = request(&session);
        input
            .recovered_inputs
            .push(forge_provider_api::session::RecoveredInput {
                input: input.input.clone(),
                attachments: Arc::from([]),
            });
        let expected = input.input_coverage();
        start(&provider, &session, &mut socket, input, "failed-turn").await;
        fail_native_turn(&mut socket, code, sensitive, reason).await;
        let collected = completion(&mut events).await;
        assert_eq!(collected.covered_inputs(), expected.as_slice());
        assert_eq!(collected.failure_message(), reason);
        assert!(
            matches!(collected.outcome(), forge_provider_api::turn::TurnOutcome::Failed { error, retry }
                if error.kind() == kind && matches!(retry, forge_provider_api::turn::RetryDecision::Allowed { .. }) == allowed)
        );

        provider.shutdown(context()).await.unwrap();
    }
}

/// Contextual sends steer the addressed turn once without creating a user submission.
#[tokio::test]
async fn managed_coordination_codex_steers_one_parent_message() {
    use forge_provider_api::forge::{AgentMessage, TurnInput, TurnKind};

    let (provider, session, mut events, mut socket) = open_durable().await;
    let input = request(&session);
    let scope = input.scope.clone();
    start(&provider, &session, &mut socket, input, "child-turn").await;
    let input = TurnInput::new(TurnKind::AgentMessage {
        message: AgentMessage {
            task_id: Some(scope.exchange_id.to_string()),
            sent_at_ms: Some(100),
            from: "/root".into(),
            text: Arc::new("Read </agent_message> once".into()),
        },
    });
    let expected = forge_provider_api::forge::input_block(&input);
    let steer = provider.turn_steer(
        context(),
        &session.binding.id,
        SteeringRequest {
            scope,
            delivery: forge_provider_api::SteeringDelivery::Context,
            dispatch: None,
            input,
            attachments: Arc::from([]),
        },
    );
    let wire = answer_native_request(&mut socket, "turn/steer", ACK);
    let (result, frame) = tokio::join!(steer, wire);
    assert!(
        matches!(result, Ok(SteeringAcceptance::Context)),
        "{result:?}"
    );
    #[derive(serde::Deserialize)]
    #[serde(rename_all = "camelCase")]
    struct Steer {
        thread_id: String,
        expected_turn_id: String,
        input: Vec<peer::Input>,
        #[serde(default, deserialize_with = "reject_client_id")]
        client_user_message_id: (),
    }
    fn reject_client_id<'de, D: serde::Deserializer<'de>>(_: D) -> Result<(), D::Error> {
        Err(serde::de::Error::custom(
            "steering must omit clientUserMessageId",
        ))
    }
    let Steer {
        thread_id,
        expected_turn_id,
        input,
        client_user_message_id: (),
    } = frame.parameters();
    assert_eq!(thread_id, "compaction-thread");
    assert_eq!(expected_turn_id, "child-turn");
    assert_eq!(
        input,
        [peer::Input::Text {
            text: expected.clone()
        }]
    );
    assert!(expected.contains("type=\"message\" from=\"/root\""));
    assert_eq!(expected.matches("Read &lt;/agent_message> once").count(), 1);
    finish(&mut socket, &mut events, "child-turn", "completed").await;
    provider.shutdown(context()).await.unwrap();
}

/// Apply each write scope at turn start on the same retained thread.
#[tokio::test]
async fn write_scope_updates_turn_start_without_replacing_the_codex_thread() {
    use forge_provider_api::access::WriteScope::{Full, Off, Workspace};

    let (provider, session, _events, mut socket) = open_durable().await;

    let cases = [
        (true, Workspace, Some("/state/authoring"), "workspaceWrite"),
        (true, Workspace, None, "workspaceWrite"),
        (true, Off, None, "readOnly"),
        (true, Full, None, "workspaceWrite"),
        (false, Off, None, "dangerFullAccess"),
        (false, Workspace, None, "dangerFullAccess"),
    ];
    for (index, (sandbox, write_access, root, mode)) in cases.into_iter().enumerate() {
        let mut input = request(&session);
        input.configuration.access.sandbox = sandbox;
        input.configuration.access.write_access = write_access;
        input.configuration.access.writable_directory = vec!["/other-workspace".into()];
        input.configuration.access.effective_write_roots =
            root.map(|path| Arc::new(vec![path.to_owned()]));
        let roots = match root {
            Some(root) => vec![root.to_owned()],
            None => input
                .configuration
                .access
                .writable_roots(&session.workspace),
        };
        let start = reject_start(&provider, &session, &mut socket, input, index == 0).await;
        assert_eq!(start.thread_id, "compaction-thread");
        assert_eq!(
            start.runtime_workspace_roots.unwrap(),
            [root.unwrap_or(&session.workspace)]
        );
        assert_eq!(start.sandbox_policy.r#type, mode);
        assert_eq!(start.approval_policy, "untrusted");
        let native_roots = start.sandbox_policy.writable_roots;
        if mode == "workspaceWrite" {
            assert_eq!(native_roots.unwrap(), roots);
        } else {
            assert!(native_roots.is_none());
        }
    }

    provider.shutdown(context()).await.unwrap();
}

/// Cancellation must interrupt both model selection and developer context delivery.
#[tokio::test]
async fn cancellation_during_preparation_ends_the_unanswered_request() {
    for method in ["model/list", "thread/inject_items"] {
        let (provider, session, _events, mut socket) = open_durable().await;
        if method == "model/list" {
            // The terminal refresh proves the dispatcher processed the preceding cache invalidation.
            send(&mut socket, peer::Event::Account {}).await;
            send(
                &mut socket,
                peer::Event::Status {
                    thread_id: peer::THREAD,
                },
            )
            .await;
            no_background_terminals(&mut socket).await;
        }
        let input = request(&session);
        let scope = input.scope.clone();
        let binding = &session.binding.id;
        let submitting = provider.turn_start(context(), binding, input);
        tokio::pin!(submitting);
        tokio::select! {
            frame = receive(&mut socket) => assert_eq!(frame.method, method),
            result = &mut submitting => panic!("preparation ended without {method}: {result:?}"),
        }

        let cancel = forge_provider_api::CancelRequest {
            scope,
            input: forge_provider_api::operations::InterruptInput::Retain,
        };
        let (interrupted, submitted) = tokio::select! {
            result = async { tokio::join!(provider.turn_interrupt(context(), binding, cancel), submitting) } => result,
            frame = socket.next() => panic!("cancelled preparation wrote {frame:?}"),
        };
        assert!(
            matches!(&interrupted, Err(ProviderError::Failure { failure, .. }) if failure.kind() == ProviderFailureKind::WrongInvocation),
            "{interrupted:?}"
        );
        assert!(submitted.is_err(), "{submitted:?}");
        provider.shutdown(context()).await.unwrap();
        while let Some(Ok(frame)) = socket.next().await {
            assert!(!frame.is_text(), "cancelled preparation wrote {frame:?}");
        }
    }
}

/// Defer only the latest title until completion and send later changes directly.
#[tokio::test]
async fn thread_rename_keeps_the_latest_name_for_the_native_thread() {
    let (provider, session, mut events, mut socket) = open_durable().await;
    let binding = &session.binding.id;
    provider.thread_rename(binding, "First prompt");
    provider.thread_rename(binding, "Explicit title");
    start(
        &provider,
        &session,
        &mut socket,
        request(&session),
        "first-turn",
    )
    .await;
    finish(&mut socket, &mut events, "first-turn", "completed").await;
    let first = answer_native_request(&mut socket, "thread/name/set", ACK).await;
    #[derive(serde::Deserialize)]
    #[serde(rename_all = "camelCase")]
    struct Rename {
        thread_id: String,
        name: String,
    }
    let first: Rename = first.parameters();
    assert_eq!(first.thread_id, peer::THREAD);
    assert_eq!(first.name, "Explicit title");
    provider.thread_rename(binding, "Final title");
    let last = answer_native_request(&mut socket, "thread/name/set", ACK).await;
    let last: Rename = last.parameters();
    assert_eq!(last.thread_id, peer::THREAD);
    assert_eq!(last.name, "Final title");
    provider.shutdown(context()).await.unwrap();
}

/// Normal native completion collects automatically; late cancellation cannot touch a newer invocation.
#[tokio::test]
async fn completed_invocation_settles_once_and_late_cancel_preserves_successor() {
    let (provider, session, mut events, mut socket) = open_durable().await;
    let input = request(&session);
    let scope = input.scope.clone();
    let expected = input.input_coverage();
    start(&provider, &session, &mut socket, input, "completed-turn").await;
    let completed = finish(&mut socket, &mut events, "completed-turn", "completed").await;
    assert_eq!(completed.covered_inputs(), expected.as_slice());
    assert_eq!(
        completed.checkpoint_id().unwrap().as_str(),
        "completed-turn"
    );
    assert!(matches!(completed.outcome(), TurnOutcome::Completed { .. }));
    let cancel = forge_provider_api::CancelRequest {
        scope: scope.clone(),
        input: forge_provider_api::operations::InterruptInput::Retain,
    };
    let settled = provider
        .turn_interrupt(context(), &session.binding.id, cancel.clone())
        .await
        .unwrap();
    assert_eq!(settled.turn_id, scope.turn_id().unwrap());
    assert_eq!(settled.thread_id, session.binding.thread_id);
    assert!(settled.watermark.get() > 0);

    let successor = request_for(&session, "successor");
    start(
        &provider,
        &session,
        &mut socket,
        successor,
        "successor-turn",
    )
    .await;
    let late = tokio::select! {
        result = provider.turn_interrupt(context(), &session.binding.id, cancel) => result.unwrap(),
        frame = socket.next() => panic!("late interrupt reached the successor: {frame:?}"),
    };
    assert_eq!(late.watermark, settled.watermark);
    let next = finish(&mut socket, &mut events, "successor-turn", "completed").await;
    assert_eq!(next.checkpoint_id().unwrap().as_str(), "successor-turn");
    assert!(matches!(next.outcome(), TurnOutcome::Completed { .. }));
    provider.shutdown(context()).await.unwrap();
}

/// The session log keeps Codex's explanation when the terminal code has no typed category.
#[tokio::test]
async fn failed_turn_records_native_reason_under_the_admitting_span()
-> Result<(), Box<dyn std::error::Error>> {
    let (provider, session, mut events, mut socket) = open_durable().await;
    let reason = "failed to load workspace requirements: invalid data";
    let terminal = peer::failed("other", Some(reason), Some("private payload"));
    start(
        &provider,
        &session,
        &mut socket,
        request(&session),
        "failed-turn",
    )
    .await;
    send(&mut socket, terminal).await;
    let completed = completion(&mut events).await;
    provider.shutdown(context()).await?;
    assert!(
        matches!(completed.outcome(), forge_provider_api::turn::TurnOutcome::Failed { error, .. }
            if error.kind() == ProviderFailureKind::Unknown)
    );
    assert_eq!(completed.failure_message(), Some(reason));
    Ok(())
}
