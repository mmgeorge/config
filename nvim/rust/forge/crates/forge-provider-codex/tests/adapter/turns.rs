//! Exercise turn dispatch, cancellation and settlement.
use super::*;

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
    assert_eq!(frame["method"], "turn/start");
    assert_eq!(frame["params"]["summary"], "concise");
    assert_eq!(frame["params"]["approvalPolicy"], "never");
    assert_eq!(frame["params"]["sandboxPolicy"]["type"], "readOnly");
    assert!(!frame["params"]["input"].to_string().contains("<forge>"));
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
    let peer = async {
        send(
            &mut socket,
            json!({"id":frame["id"],"result":{"turn":{"id":"late-ack-turn"}}}),
        )
        .await;
        for notification in [
            json!({"method":"turn/started","params":{"threadId":"compaction-thread","turn":{"id":"late-ack-turn","status":"inProgress"}}}),
            json!({"method":"turn/diff/updated","params":{"threadId":"compaction-thread","turnId":"late-ack-turn","diff":""}}),
        ] {
            let early = answer_native_request(
                &mut socket,
                "turn/interrupt",
                json!({"error":{"code":-32600,"message":"no active turn to interrupt"}}),
            )
            .await;
            assert_eq!(early["params"]["turnId"], "late-ack-turn");
            send(&mut socket, notification).await;
        }
        let interrupt = receive(&mut socket).await;
        assert_eq!(interrupt["method"], "turn/interrupt");
        assert_eq!(interrupt["params"]["turnId"], "late-ack-turn");
        send(&mut socket, json!({"method":"item/started","params":{"threadId":"compaction-thread","turnId":"late-ack-turn",
                "item":{"type":"commandExecution","id":"command","command":"check-project",
                    "status":"inProgress","source":"unifiedExecStartup","processId":"42"}}})).await;
        send(&mut socket, json!({"id":interrupt["id"],"result":{}})).await;
        send(&mut socket, json!({"method":"turn/completed","params":{"threadId":"compaction-thread","turn":{"id":"late-ack-turn","status":"interrupted"}}})).await;
        answer_native_request(
            &mut socket,
            "thread/backgroundTerminals/list",
            json!({"result":{"data":[]}}),
        )
        .await;
    };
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

/// Preserve a start notification that arrives before the turn/start response.
#[tokio::test]
async fn response_dispatch_keeps_unrelated_notifications_in_order() {
    let (provider, session, mut events, mut socket) =
        open(forge_provider_api::SessionHistory::Durable { resume: None }).await;
    let peer = async {
        answer_native_request(&mut socket, "thread/inject_items", json!({"result":{}})).await;
        let frame = receive(&mut socket).await;
        assert_eq!(frame["method"], "turn/start");
        send(&mut socket, json!({"method":"turn/started","params":{"threadId":"compaction-thread","turnId":"early-turn"}})).await;
        frame
    };
    let (accepted, frame) = tokio::join!(
        provider.turn_start(context(), &session.binding.id, request(&session)),
        peer
    );
    accepted.unwrap();
    send(
        &mut socket,
        json!({"id":frame["id"], "result":{"turnId":"early-turn"}}),
    )
    .await;
    let completed = finish(&mut socket, &mut events, "early-turn", "completed").await;
    assert_eq!(completed.checkpoint_id().unwrap().as_str(), "early-turn");
    provider.shutdown(context()).await.unwrap();
}

/// Canonical failure and legacy publication share the same retained retry permission.
#[tokio::test]
async fn canonical_native_failure_preserves_coverage_and_retry_decision() {
    let reason = Some("  Native failure Ω\nrequest 45  ");
    for (code, sensitive, allowed, kind, reason) in [
        (
            "serverOverloaded",
            false,
            true,
            ProviderFailureKind::Transport,
            reason,
        ),
        (
            "serverOverloaded",
            false,
            true,
            ProviderFailureKind::Transport,
            None,
        ),
        (
            "serverOverloaded",
            true,
            false,
            ProviderFailureKind::Transport,
            reason,
        ),
        (
            "unauthorized",
            false,
            false,
            ProviderFailureKind::Authentication,
            reason,
        ),
    ] {
        let (provider, session, mut events, mut socket) =
            open(forge_provider_api::SessionHistory::Durable { resume: None }).await;
        let mut input = request(&session);
        let original = input.input_coverage().pop().unwrap();
        let steering = forge_provider_api::CoveredInput::new(
            "steering".try_into().unwrap(),
            forge_provider_api::DeliveryAttemptId::new("steering-attempt").unwrap(),
        );
        for covered_input in [original.clone(), steering.clone()] {
            input
                .recovered_inputs
                .push(forge_provider_api::session::RecoveredInput {
                    covered_input: Some(covered_input),
                    input: input.input.clone(),
                    attachments: Arc::from([]),
                });
        }
        start(&provider, &session, &mut socket, input, "failed-turn").await;
        if sensitive {
            send(
                &mut socket,
                json!({"method":"item/started","params":{
                    "threadId":"compaction-thread","turnId":"failed-turn","item":{
                        "type":"commandExecution","id":"shell","cwd":".",
                        "command":"check-project","status":"inProgress"}}}),
            )
            .await;
            answer_native_request(
                &mut socket,
                "thread/backgroundTerminals/list",
                json!({"result":{"data":[]}}),
            )
            .await;
        }
        for message in [
            json!({"method":"error","params":{
                "threadId":"compaction-thread","turnId":"failed-turn",
                "willRetry":true,"error":{"message":"superseded request"}
            }}),
            json!({"method":"turn/completed","params":{
                "threadId":"child-thread","turn":{"id":"failed-turn","status":"failed",
                    "error":{"message":"child failure"}}
            }}),
            json!({"method":"turn/completed","params":{
                "threadId":"compaction-thread","turn":{"id":"failed-turn","status":"failed",
                    "error":{"codexErrorInfo":code,"message":reason}}
            }}),
        ] {
            send(&mut socket, message).await;
        }
        let collected = completion(&mut events).await;
        assert_eq!(collected.covered_inputs(), &[original, steering]);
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

    let (provider, session, mut events, mut socket) =
        open(forge_provider_api::SessionHistory::Durable { resume: None }).await;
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
    let wire = answer_native_request(&mut socket, "turn/steer", json!({"result": {}}));
    let (result, frame) = tokio::join!(steer, wire);
    assert!(
        matches!(result, Ok(SteeringAcceptance::Context)),
        "{result:?}"
    );
    assert_eq!(frame["params"]["threadId"], "compaction-thread");
    assert_eq!(frame["params"]["expectedTurnId"], "child-turn");
    assert!(frame["params"].get("clientUserMessageId").is_none());
    assert_eq!(
        frame["params"]["input"],
        json!([{"type":"text", "text":expected}])
    );
    assert!(expected.contains("type=\"message\" from=\"/root\""));
    assert_eq!(expected.matches("Read &lt;/agent_message> once").count(), 1);
    finish(&mut socket, &mut events, "child-turn", "completed").await;
    provider.shutdown(context()).await.unwrap();
}

/// Apply each write scope at turn start on the same retained thread.
#[tokio::test]
async fn write_scope_updates_turn_start_without_replacing_the_codex_thread() {
    use forge_provider_api::access::WriteScope;

    let (provider, session, _events, mut socket) =
        open(forge_provider_api::SessionHistory::Durable { resume: None }).await;

    let cases = [
        (
            true,
            WriteScope::Workspace,
            Some("/state/authoring"),
            "workspaceWrite",
        ),
        (true, WriteScope::Workspace, None, "workspaceWrite"),
        (true, WriteScope::Off, None, "readOnly"),
        (true, WriteScope::Full, None, "workspaceWrite"),
        (false, WriteScope::Off, None, "dangerFullAccess"),
        (false, WriteScope::Workspace, None, "dangerFullAccess"),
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
        let submitted = provider.turn_start(context(), &session.binding.id, input);
        let wire = async {
            if index == 0 {
                answer_unsupported(&mut socket).await;
            }
            // Reject before admission so the next case uses the same idle binding.
            answer_native_request(
                &mut socket,
                "turn/start",
                json!({"error":{"code":-32602,"message":"test reply"}}),
            )
            .await
        };
        let (result, start) = tokio::join!(submitted, wire);
        assert!(
            matches!(result, Err(ProviderError::PreparationFailed(_))),
            "{result:?}"
        );
        assert_eq!(start["params"]["threadId"], "compaction-thread");
        assert_eq!(
            start["params"]["runtimeWorkspaceRoots"],
            json!([root.unwrap_or(&session.workspace)])
        );
        assert_eq!(start["params"]["sandboxPolicy"]["type"], mode);
        assert_eq!(start["params"]["approvalPolicy"], "untrusted");
        let native_roots = &start["params"]["sandboxPolicy"]["writableRoots"];
        if mode == "workspaceWrite" {
            assert_eq!(*native_roots, json!(roots));
        } else {
            assert!(native_roots.is_null());
        }
    }

    provider.shutdown(context()).await.unwrap();
}

/// Cancellation must interrupt both model selection and developer context delivery.
#[tokio::test]
async fn cancellation_during_preparation_ends_the_unanswered_request() {
    for method in ["model/list", "thread/inject_items"] {
        let (provider, session, _events, mut socket) =
            open(forge_provider_api::SessionHistory::Durable { resume: None }).await;
        if method == "model/list" {
            // The terminal refresh proves the dispatcher processed the preceding cache invalidation.
            send(&mut socket, json!({"method":"account/updated","params":{}})).await;
            send(
                &mut socket,
                json!({"method":"thread/status/changed","params":{"threadId":"compaction-thread"}}),
            )
            .await;
            answer_native_request(
                &mut socket,
                "thread/backgroundTerminals/list",
                json!({"result":{"data":[]}}),
            )
            .await;
        }
        let input = request(&session);
        let scope = input.scope.clone();
        let binding = &session.binding.id;
        let submitting = provider.turn_start(context(), binding, input);
        tokio::pin!(submitting);
        tokio::select! {
            frame = receive(&mut socket) => assert_eq!(frame["method"], method),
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
    let (provider, session, mut events, mut socket) =
        open(forge_provider_api::SessionHistory::Durable { resume: None }).await;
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
    let first = answer_native_request(&mut socket, "thread/name/set", json!({"result": {}})).await;
    assert_eq!(
        first["params"],
        json!({"threadId":"compaction-thread","name":"Explicit title"})
    );
    provider.thread_rename(binding, "Final title");
    let last = answer_native_request(&mut socket, "thread/name/set", json!({"result": {}})).await;
    assert_eq!(
        last["params"],
        json!({"threadId":"compaction-thread","name":"Final title"})
    );
    provider.shutdown(context()).await.unwrap();
}

/// Normal native completion collects automatically; late cancellation cannot touch a newer invocation.
#[tokio::test]
async fn completed_invocation_settles_once_and_late_cancel_preserves_successor() {
    let (provider, session, mut events, mut socket) =
        open(forge_provider_api::SessionHistory::Durable { resume: None }).await;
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

    let mut successor = request(&session);
    successor.scope =
        forge_provider_api::InvocationScope::new(session.binding.thread_id.clone(), "successor");
    successor.turn_id = successor.scope.turn_id().unwrap();
    successor.dispatch = forge_provider_api::submission::DispatchReporter::channel(
        session.binding.id.clone(),
        successor.scope.clone(),
        successor.submission_id.clone(),
        successor.attempt_id.clone(),
    )
    .0;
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
async fn failed_turn_records_native_reason_under_the_admitting_span() -> anyhow::Result<()> {
    use forge_test_support::diagnostics::CapturedFields;
    use tracing::instrument::WithSubscriber;
    use tracing_subscriber::layer::SubscriberExt;

    let (provider, session, mut events, mut socket) =
        open(forge_provider_api::SessionHistory::Durable { resume: None }).await;
    let reason = "failed to load workspace requirements: invalid data";
    let terminal = json!({"method": "turn/completed", "params": {
        "threadId": "compaction-thread",
        "turn": {"id": "failed-turn", "status": "failed", "error": {
            "message": reason, "codexErrorInfo": "other", "additionalDetails": "private payload"
        }}
    }});
    let fields = Arc::new(std::sync::Mutex::new(Vec::new()));
    let subscriber = tracing_subscriber::Registry::default().with(CapturedFields(fields.clone()));
    let completed = async {
        use tracing::Instrument;
        start(
            &provider,
            &session,
            &mut socket,
            request(&session),
            "failed-turn",
        )
        .instrument(tracing::info_span!(
            "provider.operation",
            session_id = "session"
        ))
        .await;
        send(&mut socket, terminal).await;
        completion(&mut events).await
    }
    .with_subscriber(subscriber)
    .await;
    provider.shutdown(context()).await?;
    assert!(
        matches!(completed.outcome(), forge_provider_api::turn::TurnOutcome::Failed { error, .. }
            if error.kind() == ProviderFailureKind::Unknown)
    );
    assert_eq!(completed.failure_message(), Some(reason));
    let recorded = fields.lock().unwrap().join("\n");
    assert_eq!(recorded.matches("provider.turn.failed").count(), 1);
    for expected in [
        "provider.turn.failed",
        reason,
        "other",
        "failed-turn",
        "span=provider.operation",
    ] {
        assert!(
            recorded.contains(expected),
            "missing {expected} in {recorded}"
        );
    }
    assert!(!recorded.contains("private payload"));
    Ok(())
}
