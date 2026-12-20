//! Check history membership, rewind, and authorized retraction.
use super::*;

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct ReadThread {
    thread_id: String,
    include_turns: bool,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct ForkThread {
    thread_id: String,
    last_turn_id: Option<String>,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct ReleaseThread {
    thread_id: String,
}

#[derive(serde::Deserialize)]
#[serde(rename_all = "camelCase")]
struct RevertThread {
    before_turn_id: String,
}

#[derive(Serialize)]
struct History<'a> {
    #[serde(skip_serializing_if = "Option::is_none")]
    id: Option<&'a str>,
    turns: Vec<HistoryTurn<'a>>,
}

#[derive(Serialize)]
struct HistoryTurn<'a> {
    id: &'a str,
    status: &'a str,
    items: Vec<UserMessage<'a>>,
}

#[derive(Serialize)]
#[serde(tag = "type", rename = "userMessage", rename_all = "camelCase")]
struct UserMessage<'a> {
    client_id: &'a str,
}

#[derive(Serialize)]
struct Subscription {
    status: &'static str,
}

/// Thread history whose turns carry exactly these ids.
fn thread_history<'a>(turn_ids: &[&'a str]) -> peer::Thread<History<'a>> {
    let turns = turn_ids
        .iter()
        .map(|id| HistoryTurn {
            id,
            status: "completed",
            items: vec![],
        })
        .collect();
    peer::Thread {
        thread: History {
            id: Some(peer::THREAD),
            turns,
        },
    }
}

/// Simulate the cancellation boundary returned by thread/read.
fn interrupted_history(client_id: Option<&str>) -> Reply<'_, peer::Thread<History<'_>>> {
    let mut turns = Vec::new();
    if client_id.is_none() {
        turns.push(HistoryTurn {
            id: "answered-turn",
            status: "completed",
            items: vec![],
        });
    }
    turns.push(HistoryTurn {
        id: "cancelled-turn",
        status: "interrupted",
        items: client_id
            .map(|client_id| UserMessage { client_id })
            .into_iter()
            .collect(),
    });
    Reply::Result(peer::Thread {
        thread: History { id: None, turns },
    })
}

#[tokio::test]
async fn inherited_checkpoint_membership_reads_the_exact_bound_native_history()
-> Result<(), Box<dyn std::error::Error>> {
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
    foreign_reply.thread.id = Some("foreign-thread");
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
            answer_native_request(&mut socket, "thread/read", Reply::Result(reply)),
        );
        let request: ReadThread = request.parameters();
        assert_eq!(request.thread_id, history.as_str());
        assert!(request.include_turns);
        assert_eq!(found?, expected);
    }
    provider.shutdown(context()).await?;
    Ok(())
}

#[tokio::test]
async fn fork_copies_only_the_verified_checkpoint_and_releases_the_target()
-> Result<(), Box<dyn std::error::Error>> {
    let (provider, session, _events, mut socket) = open_durable().await;
    let history = session.binding.provider_session_id.clone().unwrap();
    let checkpoint = forge_provider_api::CheckpointId::new("inherited-turn")?;
    let mut configuration = session.configuration.clone();
    configuration.resources.mcp_overrides =
        [("weather".into(), false), ("charts".into(), true)].into();
    configuration.resources.skill_overrides = [("forecast".into(), false)].into();
    let request = forge_provider_api::SessionForkRequest {
        source: forge_provider_api::ForkSource::BindingCheckpoint {
            binding: session.binding.id.clone(),
            provider_session_id: history.clone(),
            checkpoint: checkpoint.clone(),
        },
        target: forge_provider_api::ForkTarget {
            thread_id: forge_provider_api::testing::root_thread("inherited-fork-target"),
            workspace: session.workspace.clone(),
            configuration,
            system_instructions: String::new(),
        },
    };
    let wire = async {
        answer_native_request(
            &mut socket,
            "thread/read",
            Reply::Result(thread_history(&[checkpoint.as_str()])),
        )
        .await;

        answer_native_request(&mut socket, "config/read", peer::native_settings()).await;
        let copied =
            answer_native_request(&mut socket, "thread/fork", opened("inherited-fork-target"))
                .await;
        let config = copied.parameters::<peer::ThreadSettings>().config;
        let servers = config.mcp_servers.unwrap();
        assert!(!servers["weather"].enabled);
        assert!(servers["charts"].enabled);
        assert!(!servers.contains_key("tides"));
        assert!(config.plugins.is_none());
        let skills = config.skills.unwrap();
        assert!(skills.bundled.is_none());
        assert_eq!(
            skills.config,
            [
                peer::SkillChoice {
                    name: "maps".into(),
                    enabled: false,
                },
                peer::SkillChoice {
                    name: "forecast".into(),
                    enabled: false,
                },
            ]
        );
        let copied: ForkThread = copied.parameters();
        assert_eq!(copied.thread_id, history.as_str());
        assert_eq!(copied.last_turn_id.as_deref(), Some(checkpoint.as_str()));
        let released = answer_native_request(
            &mut socket,
            "thread/unsubscribe",
            Reply::Result(Subscription {
                status: "unsubscribed",
            }),
        )
        .await;
        assert_eq!(
            released.parameters::<ReleaseThread>().thread_id,
            "inherited-fork-target"
        );
        answer_native_request(&mut socket, "thread/loaded/list", empty_page()).await;
    };
    let (forked, ()) = tokio::join!(provider.thread_fork(context(), request), wire);
    assert_eq!(
        forked?.provider_session_id.as_str(),
        "inherited-fork-target"
    );
    provider.shutdown(context()).await.unwrap();
    Ok(())
}

#[tokio::test]
async fn live_fork_copies_before_the_source_turn_completes()
-> Result<(), Box<dyn std::error::Error>> {
    let (provider, session, mut events, mut socket) = open_durable().await;
    start(&provider, &session, &mut socket, request(&session), "survey").await;
    let fork = forge_provider_api::SessionForkRequest {
        source: forge_provider_api::ForkSource::Binding(session.binding.id.clone()),
        target: forge_provider_api::ForkTarget {
            thread_id: forge_provider_api::testing::root_thread("survey-branch"),
            workspace: session.workspace.clone(),
            configuration: session.configuration.clone(),
            system_instructions: String::new(),
        },
    };
    let wire = async {
        answer_native_request(&mut socket, "config/read", peer::native_settings()).await;
        let frame = answer_native_request(&mut socket, "thread/fork", opened("survey-copy")).await;
        let copied: ForkThread = frame.parameters();
        let history = session.binding.provider_session_id.as_ref().unwrap();
        assert_eq!(copied.thread_id, history.as_str());
        assert!(copied.last_turn_id.is_none());
        answer_native_request(
            &mut socket,
            "thread/unsubscribe",
            Reply::Result(Subscription {
                status: "unsubscribed",
            }),
        )
        .await;
        answer_native_request(&mut socket, "thread/loaded/list", empty_page()).await;
    };
    let (forked, ()) = tokio::join!(provider.thread_fork(context(), fork), wire);
    assert_eq!(forked?.provider_session_id.as_str(), "survey-copy");
    finish(&mut socket, &mut events, "survey", "completed").await;
    provider.shutdown(context()).await?;
    Ok(())
}

/// `thread/revert` cuts history where the first removed turn starts, so the developer context
/// injected before that turn, such as a goal's `<task kind="goal">`, stays in native history.
/// A rewind that removed a turn therefore appends a developer note voiding that context once
/// the verification read confirms the cut, and the note's failure never fails the rewind.
#[tokio::test]
async fn rewind_that_removes_turns_voids_the_surviving_context_item() {
    for injection_reply in [ACK, error(-32000, Some("injection refused"))] {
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
                Reply::Result(thread_history(&[
                    "kept-turn",
                    "goal-turn",
                    "continuation-turn",
                ])),
            )
            .await;
            let revert = answer_native_request(&mut socket, "thread/revert", ACK).await;
            assert_eq!(
                revert.parameters::<RevertThread>().before_turn_id,
                "goal-turn"
            );
            answer_native_request(
                &mut socket,
                "thread/read",
                Reply::Result(thread_history(&["kept-turn"])),
            )
            .await;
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
            reply_native_request(&mut socket, frame, "thread/inject_items", injection_reply),
            &mut rewind
        );
        rewound.unwrap();
        let injection: peer::Injection = injection.parameters();
        assert_eq!(injection.thread_id, "compaction-thread");
        let items = injection.items;
        assert_eq!(items.len(), 1);
        assert_eq!(items[0].role, "developer");
        let note = &items[0].content[0].text;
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
            answer_native_request(
                &mut socket,
                "thread/read",
                Reply::Result(thread_history(&["goal-turn"])),
            )
            .await;
            if remove {
                answer_native_request(&mut socket, "thread/revert", ACK).await;
                answer_native_request(
                    &mut socket,
                    "thread/read",
                    Reply::Result(thread_history(&[])),
                )
                .await;
            }
        };
        let (rewound, ()) = tokio::join!(rewind, native);
        rewound.unwrap();
        provider.shutdown(context()).await.unwrap();
        while let Some(Ok(frame)) = socket.next().await {
            assert!(
                !frame.is_text(),
                "unexpected native request after rewind: {frame:?}"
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
) -> String {
    let cancel = forge_provider_api::CancelRequest {
        scope: input.scope.clone(),
        input: forge_provider_api::operations::InterruptInput::Retain,
    };
    let frame = start(provider, session, socket, input, "cancelled-turn").await;
    let peer = async {
        answer_native_request(socket, "turn/interrupt", ACK).await;
        send(socket, completed("cancelled-turn", "interrupted")).await;
    };
    let (result, ()) = tokio::join!(
        provider.turn_interrupt(context(), &session.binding.id, cancel),
        peer
    );
    result.unwrap();
    frame
        .parameters::<peer::StartTurn>()
        .client_user_message_id
        .unwrap()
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
        answer_native_request(
            &mut socket,
            "thread/read",
            interrupted_history(Some(&client_id)),
        )
        .await;
        let rollback = receive(&mut socket).await;
        assert_eq!(rollback.method, "thread/revert");
        assert_eq!(
            rollback.parameters::<RevertThread>().before_turn_id,
            "cancelled-turn"
        );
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
        answer_native_request(&mut socket, "thread/read", interrupted_history(None)).await;
        let rollback = answer_native_request(&mut socket, "thread/revert", ACK).await;
        assert_eq!(
            rollback.parameters::<RevertThread>().before_turn_id,
            "cancelled-turn"
        );
        answer_native_request(
            &mut socket,
            "thread/read",
            Reply::Result(thread_history(&["answered-turn"])),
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
