//! Check history membership, rewind, and authorized retraction.
use super::*;

/// Thread history whose turns carry exactly these ids.
fn thread_history(turn_ids: &[&str]) -> Value {
    let turns = turn_ids
        .iter()
        .map(|id| json!({"id":id,"status":"completed","items":[]}))
        .collect::<Vec<_>>();
    json!({"result":{"thread":{"id":"compaction-thread","turns":turns}}})
}

#[tokio::test]
async fn inherited_checkpoint_membership_reads_the_exact_bound_native_history() -> anyhow::Result<()>
{
    use futures_util::StreamExt;
    let (provider, session, _events, mut socket) = open_durable().await;
    let history = session.binding.provider_session_id.clone().unwrap();
    let checkpoint = forge_provider_api::CheckpointId::new("inherited-turn")?;
    let foreign = forge_provider_api::ProviderSessionId::try_from("foreign-thread".to_owned())?;
    tokio::select! {
        found = provider.thread_contains_checkpoint(context(), &session.binding.id, &foreign, &checkpoint) => assert!(!found?),
        request = socket.next() => panic!("foreign history was queried: {request:?}"),
    }
    let mut foreign_reply = thread_history(&["inherited-turn"]);
    foreign_reply["result"]["thread"]["id"] = json!("foreign-thread");
    for (reply, expected) in [
        (thread_history(&["inherited-turn", "newer-turn"]), true),
        (thread_history(&["newer-turn"]), false),
        (foreign_reply, false),
    ] {
        let (found, request) = tokio::join!(
            provider.thread_contains_checkpoint(
                context(),
                &session.binding.id,
                &history,
                &checkpoint
            ),
            answer_native_request(&mut socket, "thread/read", reply),
        );
        assert_eq!(request["params"]["threadId"], history.as_str());
        assert_eq!(request["params"]["includeTurns"], true);
        assert_eq!(found?, expected);
    }
    provider.shutdown(context()).await?;
    Ok(())
}

#[tokio::test]
async fn fork_copies_only_the_verified_checkpoint_and_releases_the_target() -> anyhow::Result<()> {
    let (provider, session, _events, mut socket) = open_durable().await;
    let history = session.binding.provider_session_id.clone().unwrap();
    let checkpoint = forge_provider_api::CheckpointId::new("inherited-turn")?;
    let request = forge_provider_api::SessionForkRequest {
        source: forge_provider_api::ForkSource::BindingCheckpoint {
            binding: session.binding.id.clone(),
            provider_session_id: history.clone(),
            checkpoint: checkpoint.clone(),
        },
        target: forge_provider_api::ForkTarget {
            thread_id: forge_provider_api::testing::root_thread("inherited-fork-target"),
            workspace: session.workspace.clone(),
            configuration: session.configuration.clone(),
            system_instructions: String::new(),
        },
    };
    let wire = async {
        answer_native_request(
            &mut socket,
            "thread/read",
            thread_history(&[checkpoint.as_str()]),
        )
        .await;

        let copied = answer_native_request(
            &mut socket,
            "thread/fork",
            json!({"result":{"thread":{"id":"inherited-fork-target"}}}),
        )
        .await;
        assert_eq!(copied["params"]["threadId"], history.as_str());
        assert_eq!(copied["params"]["lastTurnId"], checkpoint.as_str());
        let released = answer_native_request(
            &mut socket,
            "thread/unsubscribe",
            json!({"result":{"status":"unsubscribed"}}),
        )
        .await;
        assert_eq!(released["params"]["threadId"], "inherited-fork-target");
        answer_native_request(
            &mut socket,
            "thread/loaded/list",
            json!({"result":{"data":[]}}),
        )
        .await;
    };
    let (forked, ()) = tokio::join!(provider.thread_fork(context(), request), wire);
    assert_eq!(
        forked?.provider_session_id.as_str(),
        "inherited-fork-target"
    );
    provider.shutdown(context()).await.unwrap();
    Ok(())
}

/// `thread/revert` cuts history where the first removed turn starts, so the developer context
/// injected before that turn, such as a goal's `<task kind="goal">`, stays in native history.
/// A rewind that removed a turn therefore appends a developer note voiding that context once
/// the verification read confirms the cut, and the note's failure never fails the rewind.
#[tokio::test]
async fn rewind_that_removes_turns_voids_the_surviving_context_item() {
    for injection_reply in [
        json!({"result":{}}),
        json!({"error":{"code":-32000,"message":"injection refused"}}),
    ] {
        let (provider, session, _events, mut socket) = open_durable().await;
        use futures_util::StreamExt;
        let binding = session.binding.id.clone();
        let rewind = provider.thread_rewind(
            context(),
            &binding,
            forge_provider_api::ThreadRewindRequest {
                after: Some(forge_provider_api::CheckpointId::new("kept-turn").unwrap()),
            },
        );
        tokio::pin!(rewind);
        let verified = async {
            answer_native_request(
                &mut socket,
                "thread/read",
                thread_history(&["kept-turn", "goal-turn", "continuation-turn"]),
            )
            .await;
            let revert =
                answer_native_request(&mut socket, "thread/revert", json!({"result":{}})).await;
            assert_eq!(revert["params"]["beforeTurnId"], "goal-turn");
            answer_native_request(&mut socket, "thread/read", thread_history(&["kept-turn"])).await;
        };
        tokio::select! {
            biased;
            () = verified => {}
            result = &mut rewind => panic!("rewind finished before its verification read: {result:?}"),
        }
        // The note is the next native request; a rewind that finishes first never sent it.
        let frame = tokio::select! {
            biased;
            frame = socket.next() => frame.unwrap().unwrap(),
            result = &mut rewind => panic!("rewind finished without a rollback note: {result:?}"),
        };
        let (injection, rewound) = tokio::join!(
            reply_native_request(
                &mut socket,
                frame,
                "thread/inject_items",
                injection_reply.clone()
            ),
            &mut rewind
        );
        rewound.unwrap();
        assert_eq!(injection["params"]["threadId"], "compaction-thread");
        let items = injection["params"]["items"].as_array().unwrap();
        assert_eq!(items.len(), 1, "{injection}");
        assert_eq!(items[0]["role"], "developer");
        let note = items[0]["content"][0]["text"].as_str().unwrap();
        assert!(note.starts_with("[Forge: the user rolled the conversation back to this point"));
        assert!(note.contains("its <task> and <instructions> are void"));
        provider.shutdown(context()).await.unwrap();
    }
}

/// A no-op rewind and a runtime without injection both omit the developer note.
#[tokio::test]
async fn rewind_omits_notes_without_removed_context() {
    use futures_util::StreamExt;
    for remove in [false, true] {
        let (provider, session, _events, mut socket) = open_durable().await;
        if remove {
            reject_context(&provider, &session, &mut socket).await;
        }
        let binding = session.binding.id.clone();
        let rewind = provider.thread_rewind(
            context(),
            &binding,
            forge_provider_api::ThreadRewindRequest {
                after: (!remove)
                    .then(|| forge_provider_api::CheckpointId::new("goal-turn").unwrap()),
            },
        );
        let native = async {
            answer_native_request(&mut socket, "thread/read", thread_history(&["goal-turn"])).await;
            if remove {
                answer_native_request(&mut socket, "thread/revert", json!({"result":{}})).await;
                answer_native_request(&mut socket, "thread/read", thread_history(&[])).await;
            }
        };
        let (rewound, ()) = tokio::join!(rewind, native);
        rewound.unwrap();
        provider.shutdown(context()).await.unwrap();
        while let Some(Ok(frame)) = socket.next().await {
            assert!(
                !frame.is_text(),
                "unexpected native request after rewind: {frame}"
            );
        }
    }
}

/// Interrupt an admitted prompt and retain the exact native input identity.
async fn interrupt(
    provider: &impl Provider,
    session: &Session,
    socket: &mut Socket,
    input: PromptRequest,
) -> Value {
    let cancel = forge_provider_api::CancelRequest {
        scope: input.scope.clone(),
        input: forge_provider_api::operations::InterruptInput::Retain,
    };
    let frame = start(provider, session, socket, input, "cancelled-turn").await;
    let peer = async {
        answer_native_request(socket, "turn/interrupt", json!({"result":{}})).await;
        send(socket, json!({"method":"turn/completed","params":{"threadId":"compaction-thread","turn":{"id":"cancelled-turn","status":"interrupted"}}})).await;
    };
    let (result, ()) = tokio::join!(
        provider.turn_interrupt(context(), &session.binding.id, cancel),
        peer
    );
    result.unwrap();
    frame["params"]["clientUserMessageId"].clone()
}

/// Lost rollback acknowledgment retains uncertainty and cannot remove a newer turn on retry.
#[tokio::test]
async fn uncertain_retraction_never_repeats_native_rollback() {
    let (provider, session, _events, mut socket) = open_durable().await;
    let input = request(&session);
    let operation = context();
    let request = forge_provider_api::InputRetractRequest {
        scope: input.scope.clone(),
        submission_id: input.submission_id.clone(),
        attempt_id: input.attempt_id.clone(),
        boundary: forge_provider_api::CheckpointId::new("cancelled-turn").unwrap(),
        authorization: forge_provider_api::RetractionAuthorization::OutputFreeCancellation,
    };
    let client_id = interrupt(&provider, &session, &mut socket, input).await;
    let wire = async {
        answer_native_request(&mut socket,"thread/read", json!({"result":{"thread":{"turns":[{"id":"cancelled-turn","status":"interrupted","items":[{"type":"userMessage","clientId":client_id}]}]}}})).await;
        let rollback = receive(&mut socket).await;
        assert_eq!(rollback["method"], "thread/revert");
        assert_eq!(rollback["params"]["beforeTurnId"], "cancelled-turn");
        socket.close(None).await.unwrap();
    };
    let (result, ()) = tokio::join!(
        provider.input_retract(operation.clone(), &session.binding.id, request.clone()),
        wire
    );
    assert_eq!(
        result.unwrap(),
        forge_provider_api::InputRetractOutcome::Unknown
    );
    assert!(
        provider
            .terminal_list(context(), &session.binding.id)
            .await
            .is_err()
    );

    assert_eq!(
        provider
            .input_retract(operation.clone(), &session.binding.id, request.clone())
            .await
            .unwrap(),
        forge_provider_api::InputRetractOutcome::Unknown
    );
    let mut substituted = request;
    substituted.submission_id = "newer-input".try_into().unwrap();
    let error = provider
        .input_retract(operation, &session.binding.id, substituted)
        .await
        .unwrap_err();
    assert!(
        matches!(error, ProviderError::Failure { failure, .. } if failure.kind() == ProviderFailureKind::OperationConflict)
    );
    assert!(provider.shutdown(context()).await.is_err());
}

/// A prompt interrupted before Codex recorded it is retracted with its empty native turn.
///
/// Codex records the user message only when the turn begins sampling, so an interrupt in
/// the first half second leaves an interrupted turn with no items. That turn once failed
/// the boundary check, and the output-free exchange stayed in history as `Cancelled 0s`
/// instead of returning its prompt to the composer.
#[tokio::test]
async fn prompt_interrupted_before_codex_recorded_it_is_retracted() {
    let (provider, session, _events, mut socket) = open_durable().await;
    let input = request(&session);
    let request = forge_provider_api::InputRetractRequest {
        scope: input.scope.clone(),
        submission_id: input.submission_id.clone(),
        attempt_id: input.attempt_id.clone(),
        boundary: forge_provider_api::CheckpointId::new("cancelled-turn").unwrap(),
        authorization: forge_provider_api::RetractionAuthorization::OutputFreeCancellation,
    };
    interrupt(&provider, &session, &mut socket, input).await;
    let wire = async {
        answer_native_request(&mut socket,"thread/read",json!({"result":{"thread":{"turns":[{"id":"answered-turn","status":"completed","items":[]},{"id":"cancelled-turn","status":"interrupted","items":[]}]}}})).await;
        let rollback =
            answer_native_request(&mut socket, "thread/revert", json!({"result":{}})).await;
        assert_eq!(rollback["params"]["beforeTurnId"], "cancelled-turn");
        answer_native_request(
            &mut socket,
            "thread/read",
            thread_history(&["answered-turn"]),
        )
        .await;
    };
    let (outcome, ()) = tokio::join!(
        provider.input_retract(context(), &session.binding.id, request.clone()),
        wire
    );
    assert_eq!(
        outcome.unwrap(),
        forge_provider_api::InputRetractOutcome::Retracted {
            boundary: request.boundary.clone()
        }
    );
    provider.shutdown(context()).await.unwrap();
}
