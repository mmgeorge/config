use super::{
    Client, Context, Duration, EventFixtureProvider, Result, descriptor, install, json, service,
    settled,
};
use forge_harness::{exchange::ExchangeState, session::SessionStore};
use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
use forge_provider_fixtures::native_result;

/// Lose the host after durable cancellation but before the native interrupt returns.
#[test]
fn editor_exit_that_outlives_the_host_reopens_cancelled() -> Result<()> {
    let root = tempfile::tempdir()?;
    let runtime = || {
        tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
    };
    let (session, id) = runtime()?.block_on(async {
        let host = service();
        let mut client = Client::new(&host);
        let (session, store) = client.open_session(&root).await?;
        client
            .mock(&session, json!({"operation":"hold_interrupt"}))
            .await?;
        client.hold_turn(&session).await?;
        let pending = async {
            loop {
                if let Some(exchange) = store.list_exchange(&session)?.pop()
                    && exchange.cancellation_requested
                {
                    return Ok::<_, anyhow::Error>(exchange.id);
                }
                tokio::task::yield_now().await;
            }
        };
        let id = tokio::select! {
            result = host.sessions.shutdown(Duration::from_secs(5)) => {
                anyhow::bail!("shutdown finished before host loss: {result:?}")
            }
            id = pending => id?,
        };
        Ok::<_, anyhow::Error>((session, id))
    })?;

    runtime()?.block_on(async {
        let host = service();
        let mut options = super::super::initialize(&root)?;
        options.session_id = Some(session.clone());
        let (_, store) = Client::new(&host).open_with(options).await?;
        let exchanges = store.list_exchange(&session)?;
        let [recovered] = exchanges.as_slice() else {
            anyhow::bail!("expected one recovered exchange, got {}", exchanges.len())
        };
        assert_eq!(recovered.id, id);
        assert!(
            recovered.state() == ExchangeState::Cancelled
                || recovered.finalization_outcome()
                    == Some(forge_harness::exchange::ExchangeOutcome::Cancelled)
        );
        host.sessions.shutdown(Duration::from_secs(5)).await
    })
}

#[tokio::test(start_paused = true)]
async fn interrupt_timeout_warns_then_restarts_while_status_tracks_new_input() -> Result<()> {
    let root = tempfile::tempdir()?;
    let service = service();
    let mut client = Client::new(&service);
    let (session, store) = client.open_session(&root).await?;
    client
        .mock(&session, json!({"operation":"hold_interrupt"}))
        .await?;
    client.hold_turn(&session).await?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    let started = tokio::time::Instant::now();
    let stopped = client.stop(&session, "stuck-interrupt").await?;
    assert_eq!(stopped["input_suspended"], true);
    assert_eq!(
        store.list_exchange(&session)?[0].state(),
        ExchangeState::Cancelled
    );
    let status = client
        .call(Some(&session), "session.active.state.get", json!({}))
        .await?;
    assert_eq!(status["status"]["kind"], "idle", "{status}");
    client
        .submit(&session, "after", "Run this after Stop")
        .await?;
    let status = client
        .call(Some(&session), "session.active.state.get", json!({}))
        .await?;
    assert_eq!(status["status"]["kind"], "working", "{status}");
    assert!(started.elapsed() < Duration::from_secs(5));
    for code in ["stop_interrupt_slow", "stop_interrupt_timeout"] {
        loop {
            let frame = client.frame().await?;
            let payload = &frame["payload"];
            assert_ne!(payload["status"]["kind"], "stopping");
            if frame["event"] == "provider_event" && payload["kind"] == "error" {
                assert_eq!(payload["code"], code, "{payload}");
                assert_eq!(
                    payload["data"]["severity"] == "error",
                    code == "stop_interrupt_timeout"
                );
                break;
            }
        }
    }
    tokio::time::sleep(Duration::from_secs(30)).await;
    let exchanges = settled(&store, &session, 2).await?;
    assert_eq!(exchanges[1].state(), ExchangeState::Complete);
    service.sessions.shutdown(Duration::from_secs(5)).await
}

/// Stop discards unsent drafts but keeps a dispatched opening, even with a late acknowledgment.
#[tokio::test(start_paused = true)]
async fn stop_discards_drafts_and_preserves_a_dispatched_opening_once() -> Result<()> {
    let root = tempfile::tempdir()?;
    let service = service();
    let mut client = Client::new(&service);
    let (session, store) = client.open_session(&root).await?;
    client
        .mock(
            &session,
            json!({"operation":"script","script":{
                "acceptance":"after_response", "steps":[{"kind":"barrier","id":"unanswered"}],
                "terminal":"completed"
            }}),
        )
        .await?;
    client.submit(&session, "opening", "First prompt").await?;
    client
        .mock(&session, json!({"operation":"wait","id":"unanswered"}))
        .await?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    client.queue(&session, "draft", "Discard this").await?;
    let stopped = client.stop(&session, "opening-stop").await?;
    assert!(stopped["restored_drafts"].is_null(), "{stopped}");
    assert_eq!(stopped["input"]["messages"], json!([]), "{stopped}");
    let repeated = client.stop(&session, "opening-stop").await?;
    assert_eq!(repeated["sequence"], stopped["sequence"]);
    // Stop answers before native collection. Configuration waits for the
    // previous turn to release its binding, so the next Stop targets idle input.
    client
        .call(
            Some(&session),
            "session.active.configure",
            json!({"effort":"high"}),
        )
        .await?;
    client
        .queue(&session, "idle-draft", "Also discard this")
        .await?;
    let idle = client.stop(&session, "idle-stop").await?;
    assert_eq!(idle["input"]["messages"], json!([]), "{idle}");
    client.submit(&session, "next", "Only this prompt").await?;
    let exchanges = settled(&store, &session, 2).await?;
    assert_eq!(exchanges[0].input_message_id.as_deref(), Some("opening"));
    assert_eq!(exchanges[0].state(), ExchangeState::Cancelled);
    assert_eq!(exchanges[1].input_message_id.as_deref(), Some("next"));
    assert_eq!(exchanges[1].state(), ExchangeState::Complete);
    service.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test(start_paused = true)]
async fn stop_removes_only_unclassified_streamed_prose() -> Result<()> {
    let root = tempfile::tempdir()?;
    let service = service();
    let mut client = Client::new(&service);
    let (session, store) = client.open_session(&root).await?;
    client
        .mock(
            &session,
            json!({"operation":"script","script":{"steps":[
        {"kind":"message","content":"commentary","text":"Commentary before the reply"},
        {"kind":"unclassified_message_start","item":"draft","text":"The reply starts"},
        {"kind":"message_delta","item":"draft","text":" and stops mid-wo"},
        {"kind":"barrier","id":"streaming"}
    ],"terminal":"completed"}}),
        )
        .await?;
    client
        .submit(&session, "stream", "Answer at length")
        .await?;
    client
        .mock(&session, json!({"operation":"wait","id":"streaming"}))
        .await?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    let live = client.transcript(&session).await?;
    assert!(live.contains("stops mid-wo"), "{live}");
    client.stop(&session, "stop-stream").await?;
    let exchanges = settled(&store, &session, 1).await?;
    assert_eq!(exchanges[0].state(), ExchangeState::Cancelled);
    assert!(
        exchanges[0]
            .turn
            .iter()
            .flat_map(|turn| turn.messages())
            .all(|message| !message.text().contains("stops mid-wo"))
    );
    let saved = client.transcript(&session).await?;
    assert!(
        saved.contains("Commentary before the reply") && !saved.contains("stops mid-wo"),
        "{saved}"
    );
    service.sessions.shutdown(Duration::from_secs(5)).await
}

/// Script an answered turn with an optional command before the barrier.
fn answering_script(
    ran_command: bool,
    barrier: Option<&str>,
) -> Result<forge_provider_api::testing::TestPromptScript> {
    use forge_provider_api::testing::{
        TestHoldId, TestInputAcceptance, TestMessageContent, TestPromptScript, TestPromptStep,
        TestPromptTerminal, TestToolEvent,
    };
    let id = forge_provider_api::ItemId::new("ran-command")?;
    let mut steps = vec![
        TestPromptStep::Message {
            content: TestMessageContent::Response,
            text: "Running".into(),
        },
        TestPromptStep::ToolEvent {
            id: id.clone(),
            event: TestToolEvent::Announced {
                descriptor: forge_provider_api::ToolDescriptor {
                    name: "shell".into(),
                    title: "nu -c 1".into(),
                    semantics: forge_provider_api::tool::ToolSemantics::Command {
                        text: "nu -c 1".into(),
                        shell: None,
                        directory: None,
                    },
                    arguments: forge_provider_api::InspectableArguments::new(serde_json::json!({})),
                },
            },
        },
        TestPromptStep::ToolEvent {
            id: id.clone(),
            event: TestToolEvent::ExecutionStarted,
        },
        TestPromptStep::ToolEvent {
            id,
            event: TestToolEvent::Completed {
                outcome: forge_provider_api::ToolOutcome::Succeeded,
            },
        },
    ];
    if !ran_command {
        steps.truncate(1);
    }
    if let Some(barrier) = barrier {
        steps.push(TestPromptStep::Barrier {
            id: TestHoldId::new(barrier)?,
        });
    }
    Ok(TestPromptScript {
        acceptance: TestInputAcceptance::BeforeResponse,
        steps,
        terminal: TestPromptTerminal::Completed,
    })
}

#[tokio::test(start_paused = true)]
async fn stopping_a_command_then_an_unanswered_steer_keeps_the_same_conversation() -> Result<()> {
    let root = tempfile::tempdir()?;
    let service = service();
    let mut client = Client::new(&service);
    let (session, store) = client.open_session(&root).await?;
    let mut provider = None;
    for (id, command) in [("shell", true), ("follow", false)] {
        client
            .mock(
                &session,
                json!({"operation":"script","script":answering_script(command, Some(id))?}),
            )
            .await?;
        client.submit(&session, id, "Work on this").await?;
        client
            .mock(&session, json!({"operation":"wait","id":id}))
            .await?;
        tokio::time::sleep(Duration::from_secs(1)).await;
        if command {
            provider = store
                .load_session(&session)?
                .context("session missing")?
                .provider_session_id;
            assert!(provider.is_some());
        } else {
            client
                .mock(&session, json!({"operation":"hold_steer"}))
                .await?;
            client
                .submit(&session, "held-steer", "Change course")
                .await?;
            tokio::time::sleep(Duration::from_secs(1)).await;
        }
        let stopped = client.stop(&session, &format!("cancel-{id}")).await?;
        assert_eq!(stopped["input"]["messages"], json!([]), "{stopped}");
        tokio::time::sleep(Duration::from_secs(1)).await;
    }
    client.submit(&session, "after", "Run this").await?;
    let exchanges = settled(&store, &session, 3).await?;
    assert_eq!(exchanges[0].state(), ExchangeState::Cancelled);
    assert_eq!(exchanges[1].state(), ExchangeState::Cancelled);
    assert_eq!(exchanges[2].state(), ExchangeState::Complete);
    assert_eq!(
        store
            .load_session(&session)?
            .context("session missing")?
            .provider_session_id,
        provider
    );
    service.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test(start_paused = true)]
async fn stop_releases_a_refused_steer_after_the_next_explicit_prompt() -> Result<()> {
    let root = tempfile::tempdir()?;
    let (started, mut starts) = tokio::sync::mpsc::unbounded_channel();
    let (refused, mut refusals) = tokio::sync::mpsc::unbounded_channel();
    let native =
        EventFixtureProvider::new(descriptor(), move |request, _sink, start, mut cancelled| {
            let started = started.clone();
            async move {
                start.observed(1).await?;
                let held = request.input.user_input().is_some_and(|input| {
                    matches!(input, forge_provider_api::PromptInput::Text(text) if text == "Held")
                });
                let _ = started.send(());
                if !held {
                    return Ok(native_result(
                        &request,
                        TurnOutcome::Completed {
                            stop_reason: TurnCompletionReason::Normal,
                        },
                    ));
                }
                // A killed provider reports nothing further.
                while !*cancelled.borrow() {
                    cancelled
                        .changed()
                        .await
                        .map_err(|_| forge_provider_api::ProviderError::Cancelled)?;
                }
                Ok(native_result(&request, TurnOutcome::Interrupted))
            }
        });
    native.with_steering(move |_| {
        let refused = refused.clone();
        async move {
            let _ = refused.send(());
            Err(forge_provider_api::ProviderError::NotConsumed)
        }
    });

    let _registration = install(&root, native)?;
    let service = service();
    let mut client = Client::new(&service);
    let (session, store) = client.open_session(&root).await?;
    client.submit(&session, "held", "Held").await?;
    starts.recv().await.context("opening never started")?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    client.submit(&session, "refused", "Refused steer").await?;
    refusals.recv().await.context("steer never offered")?;
    let stopped = client
        .call(Some(&session), "session.active.turn.cancel", json!({}))
        .await?;
    assert_eq!(stopped["input_suspended"], true);
    assert!(
        stopped["input"]["messages"]
            .as_array()
            .context("missing queue")?
            .iter()
            .any(|message| message["id"] == "refused"),
        "{stopped}"
    );
    client.submit(&session, "after", "After").await?;
    tokio::time::sleep(Duration::from_secs(30)).await;
    let exchanges = settled(&store, &session, 3).await?;
    let order: Vec<_> = exchanges
        .iter()
        .filter_map(|exchange| exchange.input_message_id.as_deref())
        .collect();
    assert_eq!(order, ["held", "after", "refused"]);
    service.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test(start_paused = true)]
async fn prompt_submitted_behind_stop_uses_the_pre_stop_control_revision() -> Result<()> {
    let root = tempfile::tempdir()?;
    let service = service();
    let mut client = Client::new(&service);
    let (session, store) = client.open_session(&root).await?;
    client.hold_turn(&session).await?;
    let queue = client
        .call(Some(&session), "session.active.input.get", json!({}))
        .await?;
    let mut sender = Client::new(&service);
    let (stopped, receipt) = tokio::join!(
        client.stop(&session, "stop"),
        sender.call(Some(&session), "session.active.input.apply", json!({
            "id":"behind", "control_revision":queue["control_revision"], "after_control":"stop",
            "action":{"kind":"submit","message":{"id":"behind","text":"Run next","intent":"auto","attachments":[]}}
        }))
    );
    stopped?;
    let receipt = receipt?;
    assert!(receipt["error"].is_null(), "{receipt}");
    let exchanges = settled(&store, &session, 2).await?;
    assert_eq!(exchanges[0].state(), ExchangeState::Cancelled);
    assert_eq!(exchanges[1].state(), ExchangeState::Complete);
    assert_eq!(exchanges[1].input_message_id.as_deref(), Some("behind"));
    service.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test(start_paused = true)]
async fn stop_records_a_late_steering_echo_without_returning_an_extra_draft() -> Result<()> {
    use std::sync::Arc;
    let root = tempfile::tempdir()?;
    let (echo_sent, mut echoes) = tokio::sync::mpsc::unbounded_channel();
    let (started, mut starts) = tokio::sync::mpsc::unbounded_channel();
    let (steering, mut sends) = tokio::sync::mpsc::unbounded_channel();
    let coverage = Arc::new(std::sync::Mutex::new(
        Vec::<forge_provider_api::CoveredInput>::new(),
    ));
    let covered = coverage.clone();
    let mut descriptor = descriptor();
    // This fixture implements native interruption and leaves the stopped exchange in history.
    descriptor.capability.native_conversation_rewind = false;
    let native =
        EventFixtureProvider::new(descriptor, move |request, sink, start, mut cancelled| {
            let started = started.clone();
            let covered = covered.clone();
            let echo_sent = echo_sent.clone();
            async move {
                start.observed(1).await?;
                let _ = started.send(request.scope.exchange_id.clone());
                let _ = cancelled.wait_for(|cancelled| *cancelled).await;
                let steered = std::mem::take(&mut *covered.lock().unwrap());
                {
                    let receipt = steered
                        .first()
                        .expect("acknowledged steer")
                        .submission_id()
                        .clone();
                    let echo = forge_provider_api::ProviderEvent::Item {
                        thread_id: request.thread_id.clone(),
                        turn_id: request.turn_id.clone(),
                        item_id: forge_provider_api::ItemId::new("late-user-steer")?,
                        event: forge_provider_api::ItemEvent::Started(
                            forge_provider_api::ItemStart::UserMessage(
                                forge_provider_api::UserMessageStart {
                                    text: "Unread steer".into(),
                                    submission_id: Some(receipt),
                                },
                            ),
                        ),
                    };
                    sink.send_wait(forge_provider_fixtures::activity(echo)?)
                        .await?;
                    let _ = echo_sent.send(());
                }
                let mut input = request.input_coverage();
                input.extend(steered);
                Ok(forge_provider_api::TurnResult::new(
                    forge_provider_api::turn::TurnOutcome::Interrupted,
                    2,
                    None,
                    input,
                    Vec::new(),
                    None,
                )
                .expect("fixture coverage"))
            }
        });

    native.with_steering(move |request| {
        let coverage = coverage.clone();
        let steering = steering.clone();
        async move {
            let receipt = request.delivery.receipt().expect("steering receipt");
            coverage
                .lock()
                .unwrap()
                .push(forge_provider_api::CoveredInput::new(
                    receipt.id().clone(),
                    receipt.attempt_id()?,
                ));
            let _ = steering.send(());
            Ok(())
        }
    });
    let _registration = install(&root, native)?;
    let service = service();
    let mut client = Client::new(&service);
    let (session, store) = client.open_session(&root).await?;
    client.submit(&session, "opening", "Opening prompt").await?;
    starts.recv().await.context("opening never arrived")?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    client
        .submit(&session, "unread-steer", "Unread steer")
        .await?;
    sends.recv().await.context("steer never arrived")?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    let stopped = client.stop(&session, "stop-before-echo").await?;
    assert!(stopped["restored_drafts"].is_null(), "{stopped}");
    assert_eq!(stopped["input"]["messages"], json!([]), "{stopped}");
    echoes.recv().await.context("provider never echoed")?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    let exchanges = settled(&store, &session, 1).await?;
    assert!(
        exchanges[0]
            .input_node("unread-steer")
            .is_some_and(|input| input.consumption.is_consumed())
    );
    service.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn closing_one_session_keeps_the_sibling_turn_alive() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&root).await?;
    client.hold_turn(&session).await?;
    let sibling = client
        .call(Some(&session), "session.new", json!({}))
        .await?;
    let second = sibling["session"]["id"]
        .as_str()
        .context("missing sibling")?;
    let hold = client.hold_turn(second).await?;
    client
        .call(Some(&session), "session.active.stop", json!({}))
        .await?;
    assert_eq!(
        store.list_exchange(&session)?[0].state(),
        ExchangeState::Cancelled
    );
    assert!(!store.list_exchange(second)?[0].is_finished());
    client
        .mock(second, json!({"operation":"release","id":hold["id"]}))
        .await?;
    assert_eq!(
        settled(&store, second, 1).await?[0].state(),
        ExchangeState::Complete
    );
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn reconnect_and_stop_replay_preserve_new_drafts_until_explicit_resume() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&root).await?;
    client.hold_turn(&session).await?;
    let initial = client
        .call(Some(&session), "session.active.state.get", json!({}))
        .await?;
    let stopped = client.stop(&session, "stop").await?;
    let queued = client
        .queue(&session, "after", "Queued before scope changed")
        .await?;
    assert_eq!(queued["suspended"], true, "{queued}");
    client
        .call(
            Some(&session),
            "session.active.permission.set",
            json!({
                "operation_id":"before-dispatch","change":{"kind":"toggle_write_enabled"}
            }),
        )
        .await?;
    let mut reconnected = Client::new(&host);
    let current = reconnected
        .call(Some(&session), "session.active.state.get", json!({}))
        .await?;
    assert_eq!(current["input"], queued);
    assert_eq!(
        current["live_publication"]["epoch"],
        initial["live_publication"]["epoch"]
    );
    assert!(
        current["live_publication"]["sequence"].as_u64()
            > initial["live_publication"]["sequence"].as_u64()
    );
    let replay = reconnected.stop(&session, "stop").await?;
    assert_eq!(replay["sequence"], stopped["sequence"]);
    assert_eq!(replay["input"], queued);
    let resume = reconnected.call(Some(&session),"session.active.input.apply",json!({
        "id":"resume","control_revision":queued["control_revision"],"action":{"kind":"resume"}
    })).await?;
    assert!(resume["error"].is_null(), "{resume}");
    let history = settled(&store, &session, 2).await?;
    assert_eq!(history[1].input_message_id.as_deref(), Some("after"));
    assert_eq!(history[1].turn[0].access_label(), Some("rx"));
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test(start_paused = true)]
async fn stop_after_reasoning_retains_the_opening_and_session_settings() -> Result<()> {
    let root = tempfile::tempdir()?;
    let host = service();
    let mut client = Client::new(&host);
    let (session, store) = client.open_session(&root).await?;
    client
        .mock(
            &session,
            json!({"operation":"script","script":{"steps":[
        {"kind":"message","content":{"reasoning":"summary"},"text":"Considering the evidence"},
        {"kind":"barrier","id":"reasoning"}
    ],"terminal":"completed"}}),
        )
        .await?;
    client
        .submit(&session, "reasoning", "Investigate this")
        .await?;
    client
        .mock(&session, json!({"operation":"wait","id":"reasoning"}))
        .await?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    client
        .call(
            Some(&session),
            "session.active.configure",
            json!({
                "tool_timeout":{"amount":43,"unit":"s"},"approval_timeout":{"amount":45,"unit":"s"}
            }),
        )
        .await?;
    let before = store
        .load_session(&session)?
        .context("missing active session")?;
    let stopped = client.stop(&session, "stop-reasoning").await?;
    assert!(stopped["restored_drafts"].is_null(), "{stopped}");
    let history = settled(&store, &session, 1).await?;
    assert_eq!(history[0].state(), ExchangeState::Cancelled);
    assert_eq!(history[0].input_message_id.as_deref(), Some("reasoning"));
    let saved = store
        .load_session(&session)?
        .context("session disappeared")?;
    assert_eq!(saved.tool_timeout, before.tool_timeout);
    assert_eq!(saved.approval_timeout, before.approval_timeout);
    host.sessions.shutdown(Duration::from_secs(5)).await
}
