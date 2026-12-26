//! Check history membership, rewind, and authorized retraction.
use super::*;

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

#[tokio::test]
async fn checkpoint_fork_copies_that_history_and_releases_the_target()
-> Result<(), Box<dyn std::error::Error>> {
    let (provider, session, _events, _socket) = open_durable().await;
    let history = session.binding.provider_session_id.clone().unwrap();
    let checkpoint = forge_provider_api::CheckpointId::new("inherited-turn")?;
    let mut configuration = session.configuration.clone();
    configuration.resources.mcp_overrides =
        [("weather".into(), false), ("charts".into(), true)].into();
    configuration.resources.skill_overrides = [("forecast".into(), false)].into();
    let request = forge_provider_api::SessionForkRequest {
        source: forge_provider_api::ForkSource::Checkpoint {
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
        let mut socket = accept_connection(&session).await;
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
        socket
    };
    let (forked, _control) = tokio::join!(provider.thread_fork(context(), request), wire);
    assert_eq!(forked?.as_str(), "inherited-fork-target");
    provider.shutdown(context()).await.unwrap();
    Ok(())
}

#[tokio::test]
async fn live_fork_copies_before_the_source_turn_completes()
-> Result<(), Box<dyn std::error::Error>> {
    let (provider, session, mut events, mut socket) = open_durable().await;
    start(
        &provider,
        &session,
        &mut socket,
        request(&session),
        "survey",
    )
    .await;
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
    assert_eq!(forked?.as_str(), "survey-copy");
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
