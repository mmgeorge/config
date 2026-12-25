//! Preserve pending steering across root interrupts and recover only proven-unsent drafts.
use crate::{Client, descriptor, settled};
use forge_harness::error::{Context, Result};
use std::time::Duration;
use forge_test::provider::EventFixtureProvider;
use forge_harness::protocol::configuration::ConfigurationState;
use forge_harness::protocol::input::InterruptTurn;
use forge_harness::session::ExchangeState;
use forge_provider_api::turn::{TurnEndReason, TurnOutcome};
use forge_test::provider::{call_tool, held_provider, native_result, wait_gate};
use std::sync::{Arc, atomic::Ordering};

/// Hold the first steer until its root is interrupted. Leave later results to the next turn.
struct InterruptibleRoot {
    providers: crate::MockProvider,
    turns: tokio::sync::mpsc::UnboundedReceiver<forge_test::provider::HeldTurn>,
    offers: tokio::sync::mpsc::UnboundedReceiver<forge_provider_api::TurnId>,
    interrupts: tokio::sync::mpsc::UnboundedReceiver<()>,
}

fn interruptible_root() -> InterruptibleRoot {
    root_with_collection_gate(None)
}

fn root_with_collection_gate(gate: Option<Arc<tokio::sync::Semaphore>>) -> InterruptibleRoot {
    let providers = crate::MockProvider::default();
    let (native, turns) = held_provider(descriptor());
    let (offered, offers) = tokio::sync::mpsc::unbounded_channel();
    let interrupted = Arc::new(tokio::sync::Notify::new());
    let release = interrupted.clone();
    let first = std::sync::atomic::AtomicBool::new(true);
    native.with_steering(move |request| {
        let _ = offered.send(request.scope.turn_id);
        let interrupted = interrupted.clone();
        let pending = first.swap(false, Ordering::AcqRel);
        async move {
            if pending {
                interrupted.notified().await;
            }
            Err(forge_provider_api::ProviderError::InputNotConsumed(None))
        }
    });
    let (interrupt, interrupts) = tokio::sync::mpsc::unbounded_channel();
    native.with_interrupt_settlement(move |_| {
        release.notify_one();
        let _ = interrupt.send(());
        let gate = gate.clone();
        async move {
            if let Some(gate) = gate {
                wait_gate(&gate).await?;
            }
            Ok(())
        }
    });
    providers.session(native.with_models(vec![forge_test::model("mock-model")]));
    InterruptibleRoot {
        providers,
        turns,
        offers,
        interrupts,
    }
}

#[tokio::test(start_paused = true)]
async fn steering_interrupt_preserves_running_check_and_reports_its_result_once() -> Result<()> {
    let InterruptibleRoot {
        providers,
        mut turns,
        mut offers,
        mut interrupts,
    } = interruptible_root();
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .checks(["first"])
        .open()
        .await?;
    let session = &test.session;
    test.client
        .submit(session, "opening", "Run the check")
        .await?;
    let opening = turns.recv().await.context("opening missing")?;
    call_tool(
        &opening.request,
        "check_run",
        forge_test::provider::step::check_request("first"),
    )
    .await?;
    let check = test.checks.started("first").await?;
    test.client
        .submit(session, "correction", "Inspect the parser")
        .await?;
    assert_eq!(
        offers.recv().await,
        Some(opening.request.scope.turn_id.clone())
    );
    let receipt = test.client.rpc(Some(session), InterruptTurn {}).await?;
    assert!(!receipt.no_work());
    interrupts.recv().await.context("no root interrupt")?;
    let next = turns.recv().await.context("missing replacement")?;
    assert_eq!(
        next.request.scope.exchange_id,
        opening.request.scope.exchange_id
    );
    assert_eq!(
        next.request
            .input
            .restarted_steering_ids()
            .collect::<Vec<_>>(),
        ["correction"]
    );
    next.finish(crate::fixtures::normal_turn_outcome())?;
    check.exit(0)?;
    let result = turns.recv().await.context("lost check result")?;
    assert_eq!(
        result.request.scope.exchange_id,
        opening.request.scope.exchange_id
    );
    assert!(matches!(
        result.request.input.kind(),
        forge_provider_api::forge::TurnKind::CheckResult { .. }
    ));
    result.finish(crate::fixtures::normal_turn_outcome())?;
    assert_eq!(settled(&test.store, session, 1).await?[0].turn.len(), 3);
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn steering_interrupt_collects_check_before_queued_yolo() -> Result<()> {
    use forge_harness::protocol::configuration::{PermissionChange, SetPermission};
    let gate = Arc::new(tokio::sync::Semaphore::new(0));
    let InterruptibleRoot {
        providers,
        mut turns,
        mut offers,
        mut interrupts,
    } = root_with_collection_gate(Some(gate.clone()));
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .checks(["first"])
        .open()
        .await?;
    let session = &test.session;
    test.client
        .submit(session, "opening", "Run a check")
        .await?;
    let opening = turns.recv().await.context("opening missing")?;
    call_tool(
        &opening.request,
        "check_run",
        forge_test::provider::step::check_request("first"),
    )
    .await?;
    let check = test.checks.started("first").await?;
    test.client
        .submit(session, "correction", "Inspect the parser")
        .await?;
    assert_eq!(
        offers.recv().await,
        Some(opening.request.scope.turn_id.clone())
    );
    let mut editor = Client::new(&test.client.service);
    let interrupt = test.client.rpc(Some(session), InterruptTurn {});
    let configure = async {
        interrupts.recv().await.context("interrupt missing")?;
        check.exit(0)?;
        let mut change = Box::pin(editor.rpc(
            Some(session),
            SetPermission::new("later", PermissionChange::ToggleYolo),
        ));
        tokio::select! {
            result = &mut change => forge_harness::bail!("configuration overtook collection: {result:?}"),
            _ = tokio::time::sleep(Duration::from_secs(1)) => {}
        }
        gate.add_permits(2);
        change.await
    };
    let (interrupt, change) = tokio::time::timeout(Duration::from_secs(4), async {
        tokio::try_join!(interrupt, configure)
    })
    .await
    .context("overlapping transitions stalled")??;
    assert!(!interrupt.no_work());
    assert_eq!(change.state, ConfigurationState::Completed);
    let next = turns.recv().await.context("missing steering replacement")?;
    assert_eq!(
        next.request
            .input
            .restarted_steering_ids()
            .collect::<Vec<_>>(),
        ["correction"]
    );
    assert_eq!(
        next.request
            .recovered_inputs
            .iter()
            .flat_map(|input| input.input.check_results())
            .count(),
        1
    );
    let replay = turns.recv().await.context("missing policy replay")?;
    assert_eq!(
        replay.request.scope.exchange_id,
        opening.request.scope.exchange_id
    );
    assert!(
        replay
            .request
            .input
            .restarted_steering_ids()
            .next()
            .is_none()
    );
    assert!(replay.request.recovered_inputs.is_empty());
    replay.finish(crate::fixtures::normal_turn_outcome())?;
    let history = settled(&test.store, session, 1).await?;
    assert_eq!(
        history[0]
            .turn
            .iter()
            .map(|turn| turn.access_label())
            .collect::<Vec<_>>(),
        [Some("rw"), Some("rw"), Some("rxwx")]
    );
    test.shutdown().await
}

/// A steer admitted during collection belongs to the replacement's initial input.
#[tokio::test(start_paused = true)]
async fn steering_interrupt_carries_input_admitted_during_collection() -> Result<()> {
    steering_interrupt_during_collection(ReplacementStart::Success).await
}

#[tokio::test(start_paused = true)]
async fn steering_interrupt_retains_drafts_when_replacement_cannot_send() -> Result<()> {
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

#[tokio::test(start_paused = true)]
async fn late_steering_acceptance_consumes_the_original_input() -> Result<()> {
    use forge_harness::protocol::input::{InputStatus, InputUpdate};

    let providers = crate::MockProvider::default();
    let (native, mut turns) = held_provider(descriptor());
    let (send_receipt, mut receipts) = tokio::sync::mpsc::unbounded_channel();
    native.with_steering(move |request| {
        send_receipt
            .send(request.source.receipt().cloned())
            .unwrap();
        async { Err(forge_provider_api::ProviderError::MutationUnconfirmed) }
    });
    providers.session(native.with_models(vec![forge_test::model("mock-model")]));
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    let session = &test.session;
    test.client
        .submit(session, "bird-count", "Count the finches")
        .await?;
    let _opening = turns.recv().await.context("opening missing")?;
    test.client
        .submit(session, "correction", "Include the marsh")
        .await?;
    let receipt = receipts
        .recv()
        .await
        .flatten()
        .context("steering receipt missing")?;
    test.client
        .wait_for_event::<InputUpdate>(|_, update| {
            update.upsert.iter().any(|message| {
                message.id.as_str() == "correction" && message.status() == InputStatus::Failed
            })
        })
        .await?;

    receipt.record_accepted(None).await?;
    test.client
        .wait_for_event::<InputUpdate>(|_, update| {
            update.removed.iter().any(|id| id == "correction")
                || update.upsert.iter().any(|message| {
                    message.id.as_str() == "correction" && message.status() == InputStatus::Accepted
                })
        })
        .await?;
    let failed = settled(&test.store, session, 1).await?;
    assert_eq!(failed[0].state(), ExchangeState::Failed);
    test.client
        .submit(session, "next", "Describe the habitat")
        .await?;
    let next = turns.recv().await.context("successor missing")?;
    next.finish(crate::fixtures::normal_turn_outcome())?;
    let exchanges = settled(&test.store, session, 2).await?;
    assert_eq!(exchanges[1].input_message_id.as_deref(), Some("next"));
    assert_eq!(exchanges[1].state(), ExchangeState::Complete);
    assert!(receipts.try_recv().is_err());
    test.shutdown().await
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
    forge_test::checks::empty_config(&workspace)?;
    let (started, mut starts) = tokio::sync::mpsc::unbounded_channel();
    let (interrupting, mut interrupts) = tokio::sync::mpsc::unbounded_channel();
    let (replacement_pending, mut pending_starts) = tokio::sync::mpsc::unbounded_channel();
    let collect = Arc::new(tokio::sync::Semaphore::new(0));
    let start_replacement = Arc::new(tokio::sync::Semaphore::new(0));
    let replacement_gate = start_replacement.clone();
    let finish_replacement = Arc::new(tokio::sync::Semaphore::new(0));
    let replacement_finish_gate = finish_replacement.clone();
    let before_send = replacement_pending.clone();
    let pre_dispatch_gate = start_replacement.clone();
    let opened = std::sync::atomic::AtomicBool::new(false);
    let native =
        EventFixtureProvider::new(descriptor(), move |request, _sink, start, mut cancelled| {
            let started = started.clone();
            let replacement_pending = replacement_pending.clone();
            let replacement_gate = replacement_gate.clone();
            let replacement_finish_gate = replacement_finish_gate.clone();
            let opening = !opened.swap(true, Ordering::AcqRel);
            async move {
                let replacement = request.input.restarted_steering_ids().next().is_some();
                if replacement {
                    let _ = replacement_pending.send(());
                    tokio::select! {
                        result = wait_gate(&replacement_gate) => result?,
                        _ = cancelled.wait_for(|cancelled| *cancelled) => {
                            return Err(forge_provider_api::ProviderError::InputNotConsumed(None));
                        }
                    }
                    if replacement_start == ReplacementStart::Failed {
                        return Err(forge_provider_api::ProviderError::InputNotConsumed(None));
                    }
                }
                start.publish_started(1).await?;
                let _ = started.send(request.clone());
                if replacement {
                    wait_gate(&replacement_finish_gate).await?;
                }
                let outcome = if opening {
                    let _ = cancelled.wait_for(|cancelled| *cancelled).await;
                    TurnOutcome::Interrupted
                } else {
                    TurnOutcome::Completed {
                        stop_reason: TurnEndReason::Normal,
                    }
                };
                Ok(native_result(&request, outcome))
            }
        });
    if replacement_start == ReplacementStart::Rejected {
        native.with_pre_dispatch(move |request| {
            let before_send = before_send.clone();
            let pre_dispatch_gate = pre_dispatch_gate.clone();
            async move {
                if request.input.restarted_steering_ids().next().is_none() {
                    return Ok(());
                }
                let _ = before_send.send(());
                wait_gate(&pre_dispatch_gate).await?;
                Err(forge_provider_api::ProviderError::InputNotConsumed(None))
            }
        });
    }
    native.with_steering(|_| async {
        Err(forge_provider_api::ProviderError::InputNotConsumed(None))
    });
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

    providers.session(crate::with_models(native));
    let service = crate::service_with(&providers);
    let mut client = Client::new(&service);
    let mut options = crate::initialize(&root)?;
    options.workspace = workspace.path().to_string_lossy().into_owned();
    let (session, store) = client.open_with(options).await?;
    let session = session.as_str();
    client.submit(session, "opening", "Opening request").await?;
    let opening = tokio::time::timeout(Duration::from_secs(5), starts.recv())
        .await
        .context("opening timeout")?
        .context("opening did not start")?;
    tokio::time::sleep(Duration::from_millis(100)).await;
    // Request the interrupt at intake, before the adapter can return NotConsumed.
    let (sink, mut frames) = forge_protocol::outbound::channel();
    use forge_harness::{
        attachment::PromptDraft,
        protocol::input::{ApplyInput, GetInput, InputStatus, InputIntent},
    };
    use forge_protocol::RpcRequest;
    let first = service.handle_request(
        Some(session.to_owned()),
        forge_harness::protocol::RuntimeMethod::SessionInputApply,
        ApplyInput::submit("before interrupt", "before interrupt", InputIntent::Auto)?
            .into_request(45)?,
        &sink,
    );
    let mut controls = Client::new(&service);
    let interrupt = async {
        loop {
            let frame = frames.recv().await?.context("intake closed")?;
            #[derive(serde::Deserialize)]
            struct Notification {
                event: Option<String>,
            }
            if frame.decode::<Notification>()?.event.as_deref() == Some("input_received") {
                break;
            }
        }
        controls
            .rpc_response(
                Some(session),
                forge_harness::protocol::input::InterruptTurn {},
            )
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
        result = &mut interrupt => forge_harness::bail!("steering was not interrupted: {result:?}"),
        _ = tokio::time::sleep(Duration::from_secs(4)) => forge_harness::bail!("native interrupt never requested"),
    }
    let attachment = workspace.path().join("new-steer.txt");
    std::fs::write(&attachment, "attachment submitted during the interrupt")?;
    let mut editor = Client::new(&service);
    let queued = editor.queue(session, "separate exchange", "separate exchange");
    let mut intake = Client::new(&service);
    let draft = PromptDraft {
        text: "during interrupt".into(),
        attachments: vec![attachment],
    };
    let request = ApplyInput::submit_draft(
        "during interrupt",
        "during interrupt",
        InputIntent::Auto,
        draft,
        None,
    )?;
    let later = intake.rpc(Some(session), request);
    let handoff = async {
        tokio::time::sleep(Duration::from_millis(100)).await;
        collect.add_permits(1);
        tokio::time::timeout(Duration::from_secs(5), pending_starts.recv())
            .await
            .with_context(|| {
                format!(
                    "replacement never started, next provider request: {:?}",
                    starts.try_recv().ok().map(|request| request.scope.turn_id)
                )
            })?
            .context("replacement missing")?;
        if replacement_start == ReplacementStart::Stopped {
            let response = client.stop(session, "replacement-stop").await?;
            assert!(response.restored_drafts.is_empty(), "{response:?}");
        } else {
            start_replacement.add_permits(1);
        }
        Ok::<(), forge_harness::HarnessError>(())
    };
    let (response, _, later, _) = tokio::time::timeout(Duration::from_secs(10), async {
        tokio::try_join!(interrupt, queued, later, handoff)
    })
    .await
    .context("intake or interrupt did not settle after handoff")??;
    assert!(later.error.is_none(), "{later:?}");
    tokio::time::sleep(Duration::from_millis(100)).await;

    if replacement_start == ReplacementStart::Success {
        assert!(response.error().is_none(), "{response:?}");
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
            forge_harness::bail!("later attachment must reach the provider once");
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
        finish_replacement.add_permits(1);
        let follow_up = starts.recv().await.context("follow-up never started")?;
        assert_ne!(follow_up.scope.exchange_id, opening.scope.exchange_id);
        let completed = settled(&store, session, 2).await?;
        assert_eq!(completed[0].state(), ExchangeState::Complete);
        assert_eq!(completed[0].checkpoint_before.as_deref(), Some(baseline));
        assert!(completed[0].checkpoint_after.is_some());
        for id in ["before interrupt", "during interrupt"] {
            assert!(
                completed[0]
                    .input_node(id)
                    .is_some_and(|input| input.consumption.is_consumed()),
                "{id}"
            );
        }
    } else {
        let queue = client.rpc(Some(session), GetInput {}).await?;
        let retained: Vec<_> = queue
            .messages
            .iter()
            .filter(|message| {
                matches!(
                    message.text.as_str(),
                    "before interrupt" | "during interrupt"
                )
            })
            .collect();
        if replacement_start == ReplacementStart::Rejected {
            assert_eq!(retained.len(), 2, "{queue:?}");
            assert!(
                retained
                    .iter()
                    .all(|message| message.status() == InputStatus::Failed
                        && message
                            .error()
                            .is_some_and(|error| error.contains("not sent"))),
                "{queue:?}"
            );
        } else {
            assert!(retained.is_empty(), "{queue:?}");
        }
    }
    service.sessions.shutdown(Duration::from_secs(5)).await
}

/// The old turn confirms the pending steer during cancellation, leaving nothing to resend.
#[tokio::test(start_paused = true)]
async fn steering_interrupt_resumes_when_the_old_turn_echoes_every_steer() -> Result<()> {
    let crate::fixtures::EchoOnInterrupt {
        mut test,
        opening,
        mut starts,
        ..
    } = crate::fixtures::echo_on_interrupt(descriptor()).await?;
    let session = &test.session;
    test.client
        .rpc(
            Some(session),
            forge_harness::protocol::input::InterruptTurn {},
        )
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
        matches!(node, forge_harness::session::ExchangeNode::ExchangeInput { prompt } if prompt.id == "echoed-steer")
    }).count(),1);
    test.shutdown().await
}
