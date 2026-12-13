//! Recover steers only when the replacement never crossed the native dispatch boundary.
use super::{Client, Context, Duration, EventFixtureProvider, Result, descriptor, json, settled};
use forge_harness::exchange::ExchangeState;
use forge_provider_api::turn::{TurnCompletionReason, TurnOutcome};
use forge_test::provider::{native_result, wait_gate};
use std::sync::{Arc, atomic::Ordering};

/// A steer admitted during collection belongs to the replacement's initial input.
#[tokio::test(start_paused = true)]
async fn steering_interrupt_carries_input_admitted_during_collection() -> Result<()> {
    steering_interrupt_during_collection(ReplacementStart::Success).await
}

#[tokio::test(start_paused = true)]
async fn steering_interrupt_retains_drafts_when_replacement_fails_before_dispatch() -> Result<()> {
    steering_interrupt_during_collection(ReplacementStart::Rejected).await
}

#[tokio::test(start_paused = true)]
async fn steering_interrupt_does_not_resend_after_replacement_handoff() -> Result<()> {
    steering_interrupt_during_collection(ReplacementStart::Failed).await
}

#[tokio::test(start_paused = true)]
async fn active_stop_retires_steers_when_the_replacement_crossed_handoff() -> Result<()> {
    steering_interrupt_during_collection(ReplacementStart::Stopped).await
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum ReplacementStart {
    Success,
    Failed,
    Rejected,
    Stopped,
}

async fn steering_interrupt_during_collection(replacement_start: ReplacementStart) -> Result<()> {
    let providers = crate::MockProvider::default();
    let root = tempfile::tempdir()?;
    let workspace = if replacement_start == ReplacementStart::Success {
        forge_test_support::git_repository()
    } else {
        tempfile::tempdir()?
    };
    std::fs::write(workspace.path().join(".forge.json"), r#"{"checks":[]}"#)?;
    let (started, mut starts) = tokio::sync::mpsc::unbounded_channel();
    let (interrupting, mut interrupts) = tokio::sync::mpsc::unbounded_channel();
    let (replacement_pending, mut pending_starts) = tokio::sync::mpsc::unbounded_channel();
    let collect = Arc::new(tokio::sync::Semaphore::new(0));
    let start_replacement = Arc::new(tokio::sync::Semaphore::new(0));
    let replacement_gate = start_replacement.clone();
    let finish_replacement = Arc::new(tokio::sync::Semaphore::new(0));
    let replacement_completion = finish_replacement.clone();
    let before_dispatch = replacement_pending.clone();
    let pre_dispatch_gate = start_replacement.clone();
    let opened = std::sync::atomic::AtomicBool::new(false);
    let native =
        EventFixtureProvider::new(descriptor(), move |request, _sink, start, mut cancelled| {
            let started = started.clone();
            let replacement_pending = replacement_pending.clone();
            let replacement_gate = replacement_gate.clone();
            let replacement_completion = replacement_completion.clone();
            let opening = !opened.swap(true, Ordering::AcqRel);
            async move {
                let replacement = request.input.restarted_steering_ids().next().is_some();
                if replacement {
                    let _ = replacement_pending.send(());
                    tokio::select! {
                        result = wait_gate(&replacement_gate) => result?,
                        _ = cancelled.wait_for(|cancelled| *cancelled) => {
                            return Err(forge_provider_api::ProviderError::NotConsumed);
                        }
                    }
                    if replacement_start == ReplacementStart::Failed {
                        return Err(forge_provider_api::ProviderError::NotConsumed);
                    }
                }
                start.observed(1).await?;
                let _ = started.send(request.clone());
                if replacement {
                    wait_gate(&replacement_completion).await?;
                }
                let outcome = if opening {
                    let _ = cancelled.wait_for(|cancelled| *cancelled).await;
                    TurnOutcome::Interrupted
                } else {
                    TurnOutcome::Completed {
                        stop_reason: TurnCompletionReason::Normal,
                    }
                };
                Ok(native_result(&request, outcome))
            }
        });
    if replacement_start == ReplacementStart::Rejected {
        native.with_pre_dispatch(move |request| {
            let before_dispatch = before_dispatch.clone();
            let pre_dispatch_gate = pre_dispatch_gate.clone();
            async move {
                if request.input.restarted_steering_ids().next().is_none() {
                    return Ok(());
                }
                let _ = before_dispatch.send(());
                wait_gate(&pre_dispatch_gate).await?;
                Err(forge_provider_api::ProviderError::NotConsumed)
            }
        });
    }
    native.with_steering(|_| async { Err(forge_provider_api::ProviderError::NotConsumed) });
    let collect_after_interrupt = collect.clone();
    let interrupted = std::sync::atomic::AtomicBool::new(false);
    native.with_interrupt_settlement(move |_| {
        let interrupting = interrupting.clone();
        let collect = collect_after_interrupt.clone();
        let first = !interrupted.swap(true, Ordering::AcqRel);
        async move {
            if first {
                let _ = interrupting.send(());
                wait_gate(&collect).await?;
            }
            Ok(())
        }
    });

    providers.session(crate::with_models(native)?);
    let service = crate::service_with(&providers);
    let mut client = Client::new(&service);
    let mut options = super::super::initialize(&root)?;
    options.workspace = workspace.path().to_string_lossy().into_owned();
    let opened = service.open_session(1, options).await?;
    let session = opened.result().context("session did not open")?["session"]["id"]
        .as_str()
        .context("missing session")?;
    service
        .sessions
        .start_provider_session(session, &client.sink)
        .await?;
    #[expect(
        clippy::disallowed_methods,
        reason = "verify durable delivery boundaries independently of editor status"
    )]
    let store = forge_harness::storage::SqliteStore::read_only(&root.path().join("data"))?;
    client.submit(session, "opening", "Opening request").await?;
    let opening = tokio::time::timeout(Duration::from_secs(5), starts.recv())
        .await
        .context("opening timeout")?
        .context("opening did not start")?;
    tokio::time::sleep(Duration::from_millis(100)).await;
    // Request the interrupt at intake, before the adapter can return NotConsumed.
    let (sink, mut frames) = forge_protocol::outbound::channel();
    let first = service.dispatch(
        Some(session.to_owned()),
        forge_protocol::message::Request {
            id: 45,
            method: "session.active.input.apply".into(),
            params: json!({"id":"before interrupt", "action":{"kind":"submit", "message":{
                "id":"before interrupt","text":"before interrupt","intent":"auto","attachments":[]
            }}}),
        },
        &sink,
    );
    let mut controls = Client::new(&service);
    let interrupt = async {
        loop {
            let frame = frames.recv().await?.context("intake closed")?;
            if serde_json::from_slice::<serde_json::Value>(frame.bytes())?["event"]
                == "input_received"
            {
                break;
            }
        }
        controls
            .request(Some(session), "session.active.turn.interrupt", json!({}))
            .await
    };
    tokio::pin!(interrupt);
    let admission = async {
        tokio::try_join!(biased; first, async {
            interrupts.recv().await.context("native interrupt missing")
        })
    };
    tokio::select! {
        biased;
        result = admission => { result?; }
        result = &mut interrupt => anyhow::bail!("steering was not interrupted: {result:?}"),
        _ = tokio::time::sleep(Duration::from_secs(4)) => anyhow::bail!("native interrupt never requested"),
    }
    let attachment = workspace.path().join("new-steer.txt");
    std::fs::write(&attachment, "attachment submitted during the interrupt")?;
    let mut editor = Client::new(&service);
    let queued = editor.queue(session, "separate exchange", "separate exchange");
    let mut intake = Client::new(&service);
    let later = intake.call(Some(session), "session.active.input.apply", json!({
        "id":"during interrupt","action":{"kind":"submit","message":{
            "id":"during interrupt","text":"during interrupt","intent":"auto","attachments":[attachment]
        }}
    }));
    let handoff = async {
        tokio::time::sleep(Duration::from_millis(100)).await;
        collect.add_permits(1);
        tokio::time::timeout(Duration::from_secs(5), pending_starts.recv())
            .await
            .with_context(|| {
                format!(
                    "replacement never started, next delivery: {:?}",
                    starts.try_recv().ok().map(|request| request.scope.turn_id)
                )
            })?
            .context("replacement missing")?;
        if replacement_start == ReplacementStart::Stopped {
            let response = client.stop(session, "replacement-stop").await?;
            assert!(response["restored_drafts"].is_null(), "{response}");
        } else {
            start_replacement.add_permits(1);
        }
        Ok::<(), anyhow::Error>(())
    };
    let (response, _, later, _) = tokio::time::timeout(Duration::from_secs(10), async {
        tokio::try_join!(interrupt, queued, later, handoff)
    })
    .await
    .context("intake or interrupt did not settle after handoff")??;
    assert!(later["error"].is_null(), "{later}");
    tokio::time::sleep(Duration::from_millis(100)).await;

    if replacement_start == ReplacementStart::Success {
        assert!(response["error"].is_null(), "{response}");
        let replacement = starts.recv().await.context("replacement never started")?;
        assert_eq!(replacement.scope.exchange_id, opening.scope.exchange_id);
        assert_eq!(
            replacement
                .input
                .restarted_steering_ids()
                .collect::<Vec<_>>(),
            ["before interrupt", "during interrupt"]
        );
        let [attachment] = replacement.attachments.as_ref() else {
            anyhow::bail!("later attachment must be delivered once");
        };
        assert_eq!(
            std::fs::read_to_string(&attachment.path)?,
            "attachment submitted during the interrupt"
        );
        let running = store.list_exchange(session)?;
        let baseline = running[0]
            .checkpoint_before
            .as_deref()
            .context("opening checkpoint missing")?;
        for id in ["before interrupt", "during interrupt"] {
            assert!(
                running[0]
                    .input_node(id)
                    .is_some_and(|input| input.consumption.is_consumed()),
                "{id}"
            );
        }
        finish_replacement.add_permits(1);
        let follow_up = starts.recv().await.context("follow-up never started")?;
        assert_ne!(follow_up.scope.exchange_id, opening.scope.exchange_id);
        let completed = settled(&store, session, 2).await?;
        assert_eq!(completed[0].state(), ExchangeState::Complete);
        assert_eq!(completed[0].checkpoint_before.as_deref(), Some(baseline));
        assert!(completed[0].checkpoint_after.is_some());
    } else {
        let queue = client
            .call(Some(session), "session.active.input.get", json!({}))
            .await?;
        let retained: Vec<_> = queue["messages"]
            .as_array()
            .context("missing queue")?
            .iter()
            .filter(|message| {
                matches!(
                    message["text"].as_str(),
                    Some("before interrupt" | "during interrupt")
                )
            })
            .collect();
        if replacement_start == ReplacementStart::Rejected {
            assert_eq!(retained.len(), 2, "{queue}");
            assert!(
                retained
                    .iter()
                    .all(|message| message["delivery"] == "failed"
                        && message["error"]
                            .as_str()
                            .is_some_and(|error| error.contains("not sent"))),
                "{queue}"
            );
        } else {
            assert!(retained.is_empty(), "{queue}");
        }
    }
    service.sessions.shutdown(Duration::from_secs(5)).await
}

/// The old turn confirms the pending steer during cancellation, leaving nothing to resend.
#[tokio::test(start_paused = true)]
async fn steering_interrupt_resumes_when_the_old_turn_echoes_every_steer() -> Result<()> {
    let providers = crate::MockProvider::default();
    use forge_provider_api::{
        CoveredInput, ItemEvent, ItemId, ItemStart, ProviderEvent, UserMessageStart,
    };
    let (started, mut starts) = tokio::sync::mpsc::unbounded_channel();
    let (received, mut steers) = tokio::sync::mpsc::unbounded_channel();
    let receipt = Arc::new(std::sync::Mutex::new(None::<CoveredInput>));
    let pending = receipt.clone();
    let first = std::sync::atomic::AtomicBool::new(true);
    let native =
        EventFixtureProvider::new(descriptor(), move |request, sink, start, mut cancelled| {
            let started = started.clone();
            let pending = pending.clone();
            let opening = first.swap(false, Ordering::AcqRel);
            async move {
                start.observed(1).await?;
                let _ = started.send(request.clone());
                if !opening {
                    return Ok(native_result(
                        &request,
                        TurnOutcome::Completed {
                            stop_reason: TurnCompletionReason::Normal,
                        },
                    ));
                }
                let _ = cancelled.wait_for(|flag| *flag).await;
                let accepted = pending
                    .lock()
                    .unwrap()
                    .take()
                    .expect("steer reached native turn");
                sink.send_wait(forge_test::provider::activity(ProviderEvent::Item {
                    thread_id: request.thread_id.clone(),
                    turn_id: request.turn_id.clone(),
                    item_id: ItemId::new("echo")?,
                    event: ItemEvent::Started(ItemStart::UserMessage(UserMessageStart {
                        text: "Use the verified approach".into(),
                        submission_id: Some(accepted.submission_id().clone()),
                    })),
                })?)
                .await?;
                let mut inputs = request.input_coverage();
                inputs.push(accepted);
                Ok(forge_provider_api::TurnResult::new(
                    TurnOutcome::Interrupted,
                    2,
                    None,
                    inputs,
                    Vec::new(),
                    None,
                )
                .expect("opening and steer coverage"))
            }
        });
    native.with_steering(move |request| {
        let receipt = receipt.clone();
        let received = received.clone();
        async move {
            let delivery = request.delivery.receipt().expect("steer receipt");
            *receipt.lock().unwrap() = Some(CoveredInput::new(
                delivery.id().clone(),
                delivery.attempt_id()?,
            ));
            let _ = received.send(());
            Ok(())
        }
    });
    providers.session(crate::with_models(native)?);
    let mut test = forge_test::Test::new().provider(providers).await?;
    let session = &test.session;
    let client = &mut test.client;
    client.submit(session, "opening", "Opening request").await?;
    let opening = starts.recv().await.context("opening did not start")?;
    client
        .submit(session, "echoed-steer", "Use the verified approach")
        .await?;
    steers.recv().await.context("steer never arrived")?;
    tokio::time::sleep(Duration::from_millis(100)).await;
    client
        .call(Some(session), "session.active.turn.interrupt", json!({}))
        .await?;
    let replacement = starts
        .recv()
        .await
        .context("interrupted exchange never resumed")?;
    assert_eq!(replacement.scope.exchange_id, opening.scope.exchange_id);
    assert!(replacement.input.restarted_steering_ids().next().is_none());
    let history = settled(&test.store, session, 1).await?;
    assert!(
        history[0]
            .input_node("echoed-steer")
            .is_some_and(|input| input.consumption.is_consumed())
    );
    assert_eq!(history[0].node_list.iter().filter(|node| {
        matches!(node, forge_harness::exchange::ExchangeNode::ExchangeInput { prompt } if prompt.id == "echoed-steer")
    }).count(),1);
    test.shutdown().await
}
