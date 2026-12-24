use crate::{Client, descriptor, settled};
use crate::fixtures::normal_turn_outcome;
use forge_harness::error::{Context, Result};
use std::time::Duration;
use forge_harness::protocol::configuration::ConfigureSession;
use forge_harness::protocol::input::SessionStatus;
use forge_harness::protocol::settings::{GetSettings, UpdateSettings};
use forge_harness::settings::{PortableSettings, SettingScope};
use forge_harness::{protocol::session::NewSessionRequest, session::ExchangeState};
use forge_provider_api::testing::{TestMessageContent, TestPromptStep, TestToolEvent};
use forge_test::provider::step::{barrier, commentary, response};

/// Lose the host after durable cancellation but before the native interrupt returns.
#[test]
fn editor_exit_that_outlives_the_host_reopens_cancelled() -> Result<()> {
    let state = forge_test::TestState::new()?;
    let runtime = || {
        tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
    };
    let (session, id) = runtime()?.block_on(async {
        let mut test = forge_test::SessionFixture::builder()
            .state(state.clone())
            .open()
            .await?;
        test.client.provider(&test.session).hold_interrupt().await?;
        test.client.hold_turn(&test.session).await?;
        let id = tokio::select! {
            result = test.client.service.sessions.shutdown(Duration::from_secs(5)) => {
                forge_harness::bail!("shutdown finished before host loss: {result:?}")
            }
            id = crate::fixtures::pending_cancellation(&test) => id?,
        };
        Ok::<_, forge_harness::HarnessError>((test.session, id))
    })?;

    runtime()?.block_on(async {
        let test = forge_test::SessionFixture::builder()
            .state(state)
            .resume(session.clone())
            .open()
            .await?;
        let exchanges = test.store.list_exchange(&session)?;
        let [recovered] = exchanges.as_slice() else {
            forge_harness::bail!("expected one recovered exchange, got {}", exchanges.len())
        };
        assert_eq!(recovered.id, id);
        assert!(recovered.cancellation_requested);
        let transcript = test.client.transcript(&session).await?;
        assert!(transcript.contains("Cancelled"), "{transcript}");
        test.shutdown().await
    })
}

#[tokio::test(start_paused = true)]
async fn interrupt_timeout_warns_then_restarts_while_status_tracks_new_input() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let session = &test.session;
    let client = &mut test.client;
    client.provider(session).hold_interrupt().await?;
    client.hold_turn(session).await?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    let started = tokio::time::Instant::now();
    let stopped = client.stop(session, "stuck-interrupt").await?;
    assert!(stopped.input_suspended);
    assert_eq!(
        test.store.list_exchange(session)?[0].state(),
        ExchangeState::Cancelled
    );
    let status = client.state(session).await?;
    assert_eq!(status.status, SessionStatus::Idle, "{status:?}");
    client
        .submit(session, "after", "Run this after Stop")
        .await?;
    let status = client.state(session).await?;
    assert!(
        matches!(status.status, SessionStatus::Working { .. }),
        "{status:?}"
    );
    assert!(started.elapsed() < Duration::from_secs(5));
    for code in ["stop_interrupt_slow", "stop_interrupt_timeout"] {
        let event = next_interrupt_notice(client).await?;
        assert_eq!(event.code.as_deref(), Some(code), "{event:?}");
        assert_eq!(
            event
                .data
                .as_ref()
                .and_then(|details| details.severity.as_deref())
                == Some("error"),
            code == "stop_interrupt_timeout",
            "{event:?}"
        );
    }
    client.wait_for_idle_event().await?;
    let exchanges = settled(&test.store, session, 2).await?;
    assert_eq!(exchanges[1].state(), ExchangeState::Complete);
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn interrupt_timeout_with_failed_close_recovers_on_a_fresh_provider_instance() -> Result<()> {
    use forge_harness::session::provider::mock_response::MockResponseCommand;

    let (providers, mut instances) = tracked_shared_provider();
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    let failed = instances
        .try_recv()
        .context("missing initial provider instance")?;
    let session = &test.session;
    let client = &mut test.client;
    client
        .rpc(Some(session), MockResponseCommand::FailClose)
        .await?;
    client.provider(session).hold_interrupt().await?;
    client.hold_turn(session).await?;
    assert!(client.stop(session, "cancel-label").await?.input_suspended);
    client
        .submit(session, "next-label", "Read the next label")
        .await?;
    for code in ["stop_interrupt_slow", "stop_interrupt_timeout"] {
        let notice = next_interrupt_notice(client).await?;
        assert_eq!(notice.code.as_deref(), Some(code), "{notice:?}");
    }
    client.wait_for_idle_event().await?;
    let exchanges = settled(&test.store, session, 2).await?;
    assert_eq!(exchanges[0].state(), ExchangeState::Cancelled);
    assert_eq!(exchanges[1].state(), ExchangeState::Complete);
    let replacement = instances
        .try_recv()
        .context("missing replacement provider instance")?;
    assert!(!failed.instance_healthy());
    assert!(replacement.instance_healthy());
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn shared_binding_loss_preserves_partial_history_and_sends_queued_input_once()
-> Result<()> {
    let (providers, mut instances) = tracked_shared_provider();
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    let session = &test.session;
    let client = &mut test.client;
    let first = instances.recv().await.context("missing shared instance")?;
    let sibling = client
        .rpc(Some(session), NewSessionRequest::default())
        .await?;
    let sibling = sibling.session.id.as_str();
    client
        .provider(sibling)
        .turn([commentary("Found two seed trays"), barrier("inventory")])
        .await?;
    client
        .submit(sibling, "inventory", "Count the seed trays")
        .await?;
    client.wait(sibling, "inventory").await?;
    client
        .queue(sibling, "catalog", "Catalog the envelopes")
        .await?;
    let before = saved_provider_session_id(&test.store, sibling)?;
    assert!(
        instances.try_recv().is_err(),
        "sessions must share the original instance"
    );

    trigger_binding_loss(client, session).await?;
    client
        .submit(session, "after", "Read the next label")
        .await?;
    let next = instances.recv().await.context("no replacement")?;
    // Let the paused runtime drive the handoff timers before polling persistent history.
    client.wait_for_idle_event().await?;
    client.wait_for_idle_event().await?;
    let sibling_history = settled(&test.store, sibling, 2).await?;
    assert_eq!(sibling_history[0].state(), ExchangeState::Interrupted);
    assert_eq!(
        sibling_history[0].input_message_id.as_deref(),
        Some("inventory")
    );
    assert!(
        sibling_history[0]
            .turn
            .iter()
            .flat_map(|turn| turn.messages())
            .any(|message| message.text() == "Found two seed trays")
    );
    assert_eq!(sibling_history[1].state(), ExchangeState::Complete);
    assert_eq!(
        sibling_history[1].input_message_id.as_deref(),
        Some("catalog")
    );
    assert_eq!(saved_provider_session_id(&test.store, sibling)?, before);
    assert_eq!(
        settled(&test.store, session, 2).await?[1].state(),
        ExchangeState::Complete
    );
    assert!(!first.instance_healthy());
    assert!(next.instance_healthy());
    assert!(
        instances.try_recv().is_err(),
        "both sessions must reuse the replacement"
    );
    test.shutdown().await
}

#[tokio::test]
async fn idle_sibling_reattaches_when_explicitly_closed_session_cannot_release_binding()
-> Result<()> {
    use forge_harness::{
        protocol::session::StopSession, session::provider::mock_response::MockResponseCommand,
    };

    let (providers, mut instances) = tracked_shared_provider();
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    let session = &test.session;
    let client = &mut test.client;
    instances.recv().await.context("missing shared instance")?;
    let sibling = client
        .rpc(Some(session), NewSessionRequest::default())
        .await?;
    let sibling = sibling.session.id.as_str();
    client
        .submit(sibling, "before", "List the spring seeds")
        .await?;
    settled(&test.store, sibling, 1).await?;
    let before = saved_provider_session_id(&test.store, sibling)?;
    assert!(
        instances.try_recv().is_err(),
        "sessions must share the original instance"
    );
    client
        .rpc(Some(session), MockResponseCommand::FailClose)
        .await?;
    let stopped = client.rpc(Some(session), StopSession {}).await?;
    assert_eq!(stopped.stopped, session.as_str());

    instances
        .recv()
        .await
        .context("idle sibling did not initiate replacement")?;
    client
        .submit(sibling, "after", "List the autumn seeds")
        .await?;
    assert_eq!(
        settled(&test.store, sibling, 2).await?[1].state(),
        ExchangeState::Complete
    );
    assert_eq!(saved_provider_session_id(&test.store, sibling)?, before);
    assert_eq!(client.rpc(Some(session), StopSession {}).await?, stopped);
    assert!(
        instances.try_recv().is_err(),
        "only the idle sibling should reattach"
    );
    test.shutdown().await
}

#[tokio::test]
async fn shared_binding_loss_leaves_interrupted_history_when_replacement_cannot_open() -> Result<()>
{
    use forge_harness::{
        protocol::session::StopSession, session::provider::mock_response::MockResponseCommand,
    };
    use forge_provider_api::{
        ProviderError, ProviderErrorKind, ProviderOperation, registry::ProviderPurpose,
    };
    use std::sync::{
        Arc,
        atomic::{AtomicUsize, Ordering},
    };

    let providers = crate::MockProvider::default();
    let launches = Arc::new(AtomicUsize::new(0));
    let attempts = launches.clone();
    providers.sessions(move |launch, path, purpose| {
        if purpose == ProviderPurpose::Session && attempts.fetch_add(1, Ordering::AcqRel) > 0 {
            return Err(ProviderError::failure(
                ProviderOperation::ThreadOpen,
                ProviderErrorKind::Runtime,
            ));
        }
        forge_test::provider::scripted(launch, path, purpose)
    });
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    let client = &mut test.client;
    let sibling = client
        .rpc(Some(&test.session), NewSessionRequest::default())
        .await?;
    let sibling = sibling.session.id.as_str();
    client.hold_turn(sibling).await?;
    let before = saved_provider_session_id(&test.store, sibling)?;
    client
        .rpc(Some(&test.session), MockResponseCommand::FailClose)
        .await?;
    client.rpc(Some(&test.session), StopSession {}).await?;

    client
        .wait_for_event::<crate::fixtures::ProviderNotice>(|name, notice| {
            name == "provider_event" && notice.code.as_deref() == Some("provider_restart_failed")
        })
        .await?;
    assert_eq!(
        settled(&test.store, sibling, 1).await?[0].state(),
        ExchangeState::Interrupted
    );
    assert_eq!(saved_provider_session_id(&test.store, sibling)?, before);
    assert_eq!(launches.load(Ordering::Acquire), 2);
    test.shutdown().await
}

async fn trigger_binding_loss(client: &mut Client, session: &str) -> Result<()> {
    use forge_harness::session::provider::mock_response::MockResponseCommand;

    client
        .rpc(Some(session), MockResponseCommand::FailClose)
        .await?;
    client.provider(session).hold_interrupt().await?;
    client.hold_turn(session).await?;
    client.stop(session, "cancel-held-turn").await?;
    for code in ["stop_interrupt_slow", "stop_interrupt_timeout"] {
        let notice = next_interrupt_notice(client).await?;
        assert_eq!(notice.code.as_deref(), Some(code), "{notice:?}");
    }
    Ok(())
}

fn saved_provider_session_id(
    store: &forge_harness::history::HistoryStore,
    session: &str,
) -> Result<String> {
    store
        .load_session(session)?
        .context("missing saved session")?
        .provider_session_id
        .context("missing native conversation")
}

fn tracked_shared_provider() -> (
    crate::MockProvider,
    tokio::sync::mpsc::UnboundedReceiver<
        std::sync::Arc<dyn forge_provider_api::provider::Provider>,
    >,
) {
    use forge_provider_api::registry::ProviderPurpose;

    let providers = crate::MockProvider::default();
    let (started, instances) = tokio::sync::mpsc::unbounded_channel();
    providers.sessions(move |launch, path, purpose| {
        let instance = forge_test::provider::scripted(launch, path, purpose)?;
        if purpose == ProviderPurpose::Session {
            let _ = started.send(instance.adapter.clone());
        }
        Ok(instance)
    });
    (providers, instances)
}

#[tokio::test(start_paused = true)]
async fn stop_keeps_the_binding_while_host_collection_exceeds_the_interrupt_deadline() -> Result<()>
{
    let (mut test, sending) = crate::input::send::hold_prompt_send(false).start().await?;
    let session = &test.session;
    let client = &mut test.client;
    assert!(client.stop(session, "stop").await?.input_suspended);
    let notice = tokio::time::timeout(Duration::from_secs(21), next_interrupt_notice(client)).await;
    assert!(notice.is_err(), "{notice:?}");
    assert!(sending.release.send(Ok(())).is_ok());
    client
        .submit(session, "next", "Read the label again")
        .await?;
    let exchanges = settled(&test.store, session, 2).await?;
    assert_eq!(exchanges[0].state(), ExchangeState::Cancelled);
    assert_eq!(exchanges[1].state(), ExchangeState::Complete);
    test.shutdown().await
}

async fn next_interrupt_notice(client: &mut Client) -> Result<crate::fixtures::ProviderNotice> {
    use serde::Deserialize;
    #[derive(Deserialize)]
    struct StatusUpdate {
        status: SessionStatus,
    }
    loop {
        let forge_protocol::message::Message::Event(frame) = client.frame().await? else {
            continue;
        };
        if let Ok(update) = frame.decode_payload::<StatusUpdate>() {
            assert!(!matches!(update.status, SessionStatus::Stopping { .. }));
        }
        if let Ok(notice) = frame.decode_payload::<crate::fixtures::ProviderNotice>()
            && frame.event == "provider_event"
            && notice.kind == "error"
        {
            return Ok(notice);
        }
    }
}

/// Stop discards unsent drafts but keeps a dispatched opening, even with a late acknowledgment.
#[tokio::test(start_paused = true)]
async fn stop_discards_drafts_and_preserves_the_sent_opening_once() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let session = &test.session;
    let client = &mut test.client;
    client
        .provider(session)
        .acknowledge_after_response([barrier("unanswered")])
        .await?;
    client.submit(session, "opening", "First prompt").await?;
    client.wait(session, "unanswered").await?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    client.queue(session, "draft", "Discard this").await?;
    let stopped = client.stop(session, "opening-stop").await?;
    assert!(stopped.restored_drafts.is_empty(), "{stopped:?}");
    assert!(stopped.input.messages.is_empty(), "{stopped:?}");
    let repeated = client.stop(session, "opening-stop").await?;
    assert_eq!(repeated.sequence, stopped.sequence);
    client.submit(session, "next", "Only this prompt").await?;
    let exchanges = settled(&test.store, session, 2).await?;
    assert_eq!(exchanges[0].input_message_id.as_deref(), Some("opening"));
    assert_eq!(exchanges[0].state(), ExchangeState::Cancelled);
    assert_eq!(exchanges[1].input_message_id.as_deref(), Some("next"));
    assert_eq!(exchanges[1].state(), ExchangeState::Complete);
    test.shutdown().await
}

#[tokio::test]
async fn stop_clears_idle_drafts_without_starting_a_turn() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    test.client.hold_turn(&test.session).await?;
    test.client.stop(&test.session, "suspend").await?;
    // Configuration waits for native collection before we exercise Stop while idle.
    test.client
        .rpc(
            Some(&test.session),
            ConfigureSession::default().effort("high")?,
        )
        .await?;
    test.queue("Discard this").await?;
    let idle = test.client.stop(&test.session, "idle-stop").await?;
    assert!(idle.input.messages.is_empty(), "{idle:?}");
    assert_eq!(test.store.list_exchange(&test.session)?.len(), 1);
    test.shutdown().await
}

async fn hold_after(
    client: &mut Client,
    session: &str,
    id: &str,
    steps: impl IntoIterator<Item = TestPromptStep>,
) -> Result<()> {
    client
        .provider(session)
        .turn(steps.into_iter().chain([barrier(id)]))
        .await?;
    client.submit(session, id, "Work on this").await?;
    client.wait(session, id).await?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    Ok(())
}

#[tokio::test(start_paused = true)]
async fn stop_removes_only_unclassified_streamed_prose() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let session = &test.session;
    let client = &mut test.client;
    hold_after(
        client,
        session,
        "stream",
        [
            commentary("Commentary before the reply"),
            TestPromptStep::UnclassifiedMessageStart {
                item: "draft".into(),
                text: "The reply starts".into(),
            },
            TestPromptStep::MessageDelta {
                item: "draft".into(),
                text: " and stops mid-wo".into(),
            },
        ],
    )
    .await?;
    let live = client.transcript(session).await?;
    assert!(live.contains("stops mid-wo"), "{live}");
    client.stop(session, "stop-stream").await?;
    let exchanges = settled(&test.store, session, 1).await?;
    assert_eq!(exchanges[0].state(), ExchangeState::Cancelled);
    assert!(
        exchanges[0]
            .turn
            .iter()
            .flat_map(|turn| turn.messages())
            .all(|message| !message.text().contains("stops mid-wo"))
    );
    let saved = client.transcript(session).await?;
    assert!(
        saved.contains("Commentary before the reply") && !saved.contains("stops mid-wo"),
        "{saved}"
    );
    test.shutdown().await
}

fn answered_command() -> Result<Vec<TestPromptStep>> {
    let id = forge_provider_api::ItemId::new("ran-command")?;
    Ok(vec![
        response("Running"),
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
                    arguments: forge_provider_api::InspectableArguments::empty(),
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
    ])
}

#[tokio::test(start_paused = true)]
async fn stopping_a_command_then_an_unanswered_steer_keeps_the_provider_session() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let session = &test.session;
    let client = &mut test.client;
    let provider_id = || -> Result<_> {
        test.store
            .load_session(session)?
            .context("session missing")?
            .provider_session_id
            .context("provider missing")
    };
    hold_after(client, session, "shell", answered_command()?).await?;
    let provider = provider_id()?;
    let first = client.stop(session, "cancel-shell").await?;
    assert!(first.input.messages.is_empty(), "{first:?}");
    tokio::time::sleep(Duration::from_secs(1)).await;

    hold_after(client, session, "follow", [response("Running")]).await?;
    client.provider(session).hold_steer().await?;
    client
        .submit(session, "held-steer", "Change course")
        .await?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    let stopped = client.stop(session, "cancel-follow").await?;
    assert!(stopped.input.messages.is_empty(), "{stopped:?}");
    tokio::time::sleep(Duration::from_secs(1)).await;
    client.submit(session, "after", "Run this").await?;
    let exchanges = settled(&test.store, session, 3).await?;
    assert_eq!(exchanges[0].state(), ExchangeState::Cancelled);
    assert_eq!(exchanges[1].state(), ExchangeState::Cancelled);
    assert_eq!(exchanges[2].state(), ExchangeState::Complete);
    assert_eq!(provider_id()?, provider);
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn stop_releases_a_refused_steer_after_the_next_explicit_prompt() -> Result<()> {
    let (mut test, mut turns, mut refusals) = crate::fixtures::refused_steer().await?;
    let session = &test.session;
    let client = &mut test.client;
    client.submit(session, "held", "Held").await?;
    let _held = turns.recv().await.context("opening never started")?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    client.submit(session, "refused", "Refused steer").await?;
    refusals.recv().await.context("steer never offered")?;
    let stopped = client.cancel_turn(session).await?;
    assert!(stopped.input_suspended);
    assert!(
        stopped
            .input
            .messages
            .iter()
            .any(|message| message.id.as_str() == "refused"),
        "{stopped:?}"
    );
    client.submit(session, "after", "After").await?;
    for _ in 0..2 {
        turns
            .recv()
            .await
            .context("missing follow-up")?
            .finish(normal_turn_outcome())?;
    }
    let exchanges = settled(&test.store, session, 3).await?;
    let order: Vec<_> = exchanges
        .iter()
        .filter_map(|exchange| exchange.input_message_id.as_deref())
        .collect();
    assert_eq!(order, ["held", "after", "refused"]);
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn prompt_submitted_behind_stop_uses_the_pre_stop_control_revision() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let session = &test.session;
    let client = &mut test.client;
    client.hold_turn(session).await?;
    use forge_harness::protocol::input::{ApplyInput, GetInput, InputIntent};
    let queue = client.rpc(Some(session), GetInput {}).await?;
    let mut sender = client.observer();
    let mut request = ApplyInput::submit("behind", "Run next", InputIntent::Auto)?;
    request.operation.control_revision = queue.control_revision;
    request.operation.after_control = Some("stop".into());
    let (_, receipt) = tokio::try_join!(
        client.stop(session, "stop"),
        sender.rpc(Some(session), request)
    )?;
    assert!(receipt.error.is_none(), "{receipt:?}");
    let exchanges = settled(&test.store, session, 2).await?;
    assert_eq!(exchanges[0].state(), ExchangeState::Cancelled);
    assert_eq!(exchanges[1].state(), ExchangeState::Complete);
    assert_eq!(exchanges[1].input_message_id.as_deref(), Some("behind"));
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn stop_records_a_late_steering_echo_without_returning_an_extra_draft() -> Result<()> {
    let mut descriptor = descriptor();
    descriptor.capability.native_thread_rewind = false;
    let crate::fixtures::EchoOnInterrupt {
        mut test,
        mut echoes,
        ..
    } = crate::fixtures::echo_on_interrupt(descriptor).await?;
    let session = &test.session;
    let stopped = test.client.stop(session, "stop-before-echo").await?;
    assert!(stopped.restored_drafts.is_empty(), "{stopped:?}");
    assert!(stopped.input.messages.is_empty(), "{stopped:?}");
    echoes.recv().await.context("provider never echoed")?;
    tokio::time::sleep(Duration::from_secs(1)).await;
    let exchanges = settled(&test.store, session, 1).await?;
    assert!(
        exchanges[0]
            .input_node("echoed-steer")
            .is_some_and(|input| input.consumption.is_consumed())
    );
    test.shutdown().await
}

#[tokio::test]
async fn closing_one_session_keeps_the_sibling_turn_alive() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let session = &test.session;
    let client = &mut test.client;
    client.hold_turn(session).await?;
    let sibling = client
        .rpc(Some(session), NewSessionRequest::default())
        .await?;
    let second = sibling.session.id.as_str();
    let hold = client.hold_turn(second).await?;
    client
        .rpc(
            Some(session),
            forge_harness::protocol::session::StopSession {},
        )
        .await?;
    assert_eq!(
        test.store.list_exchange(session)?[0].state(),
        ExchangeState::Cancelled
    );
    assert!(!test.store.list_exchange(second)?[0].is_finished());
    client.release(second, &hold).await?;
    assert_eq!(
        settled(&test.store, second, 1).await?[0].state(),
        ExchangeState::Complete
    );
    test.shutdown().await
}

#[tokio::test]
async fn closing_a_session_can_be_retried_before_resuming() -> Result<()> {
    use forge_harness::protocol::session::{ResumeSession, StopSession};

    let mut test = forge_test::SessionFixture::builder().open().await?;
    let session = &test.session;
    let stopped = test.client.rpc(Some(session), StopSession {}).await?;
    assert_eq!(
        test.client.rpc(Some(session), StopSession {}).await?,
        stopped
    );

    let resumed = test
        .client
        .rpc(
            Some(session),
            ResumeSession {
                session_id: session.clone(),
            },
        )
        .await?;
    assert_ne!(resumed.runtime_epoch, stopped.runtime_epoch);
    test.chat("Sort the seed packets").await?;
    test.shutdown().await
}

#[tokio::test]
async fn reconnect_and_stop_replay_preserve_new_drafts_until_explicit_resume() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let session = &test.session;
    let client = &mut test.client;
    client.hold_turn(session).await?;
    let initial = client.state(session).await?;
    let stopped = client.stop(session, "stop").await?;
    let queued = client
        .queue(session, "after", "Queued before scope changed")
        .await?;
    assert!(queued.suspended);
    let assert_retained = |snapshot: &forge_harness::protocol::input::InputSnapshot| {
        assert!(snapshot.suspended);
        assert_eq!(snapshot.control_revision, queued.control_revision);
        assert_eq!(snapshot.revision, queued.revision);
        assert_eq!(snapshot.messages.len(), queued.messages.len());
        for (actual, original) in snapshot.messages.iter().zip(&queued.messages) {
            assert_eq!(actual.id, original.id);
            assert_eq!(actual.revision, original.revision);
            assert_eq!(actual.text, original.text);
            assert_eq!(actual.status(), original.status());
        }
    };
    client
        .rpc(Some(session), crate::permissions::toggle_write())
        .await?;
    let mut reconnected = client.observer();
    let current = reconnected.state(session).await?;
    assert_retained(&current.input);
    assert_eq!(
        current.live_publication.epoch,
        initial.live_publication.epoch
    );
    assert!(current.live_publication.sequence > initial.live_publication.sequence);
    let replay = reconnected.stop(session, "stop").await?;
    assert_eq!(replay.sequence, stopped.sequence);
    assert_retained(&replay.input);
    use forge_harness::protocol::input::{ApplyInput, InputAction};
    let mut operation = ApplyInput::new("resume", InputAction::Resume);
    operation.operation.control_revision = queued.control_revision;
    let resume = reconnected.rpc(Some(session), operation).await?;
    assert!(resume.error.is_none(), "{resume:?}");
    let history = settled(&test.store, session, 2).await?;
    assert_eq!(history[1].input_message_id.as_deref(), Some("after"));
    assert_eq!(history[1].turn[0].access_label(), Some("r"));
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn stop_after_reasoning_retains_the_opening_and_session_settings() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let session = &test.session;
    let client = &mut test.client;
    let settings = client
        .rpc(Some(session), GetSettings::default())
        .await?
        .settings()?;
    client
        .rpc(
            Some(session),
            UpdateSettings::portable(
                SettingScope::User,
                settings.revision,
                PortableSettings {
                    tool_timeout: Some(forge_harness::session::InputTimeout {
                        amount: 43,
                        unit: forge_harness::session::TimeoutUnit::S,
                    }),
                    approval_timeout: Some(forge_harness::session::InputTimeout {
                        amount: 45,
                        unit: forge_harness::session::TimeoutUnit::S,
                    }),
                    ..settings.layers.user
                },
            ),
        )
        .await?;
    let reasoning = TestPromptStep::Message {
        content: TestMessageContent::Reasoning(forge_provider_api::ReasoningKind::Summary),
        text: "Considering the evidence".into(),
    };
    hold_after(client, session, "reasoning", [reasoning]).await?;
    let before = test
        .store
        .load_session(session)?
        .context("missing active session")?;
    let stopped = client.stop(session, "stop-reasoning").await?;
    assert!(stopped.restored_drafts.is_empty(), "{stopped:?}");
    let history = settled(&test.store, session, 1).await?;
    assert_eq!(history[0].state(), ExchangeState::Cancelled);
    assert_eq!(history[0].input_message_id.as_deref(), Some("reasoning"));
    let saved = test
        .store
        .load_session(session)?
        .context("session disappeared")?;
    assert_eq!(saved.tool_timeout, before.tool_timeout);
    assert_eq!(saved.approval_timeout, before.approval_timeout);
    test.shutdown().await
}

#[tokio::test]
async fn shared_binding_loss_does_not_resend_a_prompt_without_a_receipt() -> Result<()>
{
    use forge_harness::{
        protocol::session::StopSession, session::provider::mock_response::MockResponseCommand,
    };

    let (providers, mut instances) = tracked_shared_provider();
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    let client = &mut test.client;
    instances.recv().await.context("missing shared instance")?;
    let sibling = client
        .rpc(Some(&test.session), NewSessionRequest::default())
        .await?;
    let sibling = sibling.session.id.as_str();
    client
        .provider(sibling)
        .acknowledge_after_response([barrier("dispatched")])
        .await?;
    client
        .submit(sibling, "transfer", "Move the potted fern")
        .await?;
    client.wait(sibling, "dispatched").await?;
    client
        .rpc(Some(&test.session), MockResponseCommand::FailClose)
        .await?;
    client.rpc(Some(&test.session), StopSession {}).await?;

    instances.recv().await.context("missing replacement")?;
    client
        .submit(sibling, "inspect", "Inspect the shelf")
        .await?;
    let history = settled(&test.store, sibling, 2).await?;
    assert_eq!(history[0].state(), ExchangeState::Interrupted);
    assert_eq!(history[0].input_message_id.as_deref(), Some("transfer"));
    assert_eq!(history[1].input_message_id.as_deref(), Some("inspect"));
    assert_eq!(history[1].state(), ExchangeState::Complete);
    test.shutdown().await
}
