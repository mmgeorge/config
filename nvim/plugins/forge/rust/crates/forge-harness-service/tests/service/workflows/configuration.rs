use super::*;
use crate::descriptor;
use forge_harness::protocol::TaskCommandStatus;
use forge_harness::protocol::SessionCommand;
use forge_harness::protocol::configuration::{ConfigurationState, ConfigureSession};
use forge_harness::protocol::session::ResumeSession;
use serde::Deserialize;

#[tokio::test]
async fn clearing_the_sandbox_override_reapplies_the_inherited_default() -> Result<()> {
    let providers = crate::MockProvider::default();
    let mut descriptor = descriptor();
    descriptor.capability.os_sandbox = true;
    let (peer, _) = forge_test::provider::recording_provider(descriptor);
    providers.session(crate::with_models(peer));
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    test.chat("Count the orchard rows").await?;
    test.wait_idle().await?;
    let resume = ResumeSession {
        session_id: test.session.clone(),
    };
    for value in [Some(false), None] {
        let receipt = test
            .client
            .rpc(
                Some(test.session.as_str()),
                ConfigureSession::default().sandbox_override(value),
            )
            .await?;
        assert_eq!(receipt.state, ConfigurationState::Completed, "{receipt:?}");
        let snapshot = test
            .client
            .rpc(Some(test.session.as_str()), resume.clone())
            .await?;
        assert_eq!(snapshot.session.access.sandbox, value.unwrap_or(true));
        assert_eq!(snapshot.sandbox_override, value);
    }
    test.shutdown().await
}

async fn current_effort(client: &mut Client, session: &str) -> Result<String> {
    Ok(client.state(session).await?.session.effort)
}

#[tokio::test]
async fn first_prompt_persists_and_requests_the_first_concrete_model() -> Result<()> {
    let providers = crate::MockProvider::default();
    let (peer, mut turns) = forge_test::provider::recording_provider(descriptor());
    let mut atlas = forge_test::model("atlas-2");
    atlas.is_default = false;
    atlas.reasoning = vec!["low".into(), "high".into()];
    atlas.default_reasoning = Some("high".into());
    let mut older = forge_test::model("atlas-1");
    older.is_default = false;
    providers.session(peer.with_models(vec![forge_test::model("auto"), atlas, older]));
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    test.chat("Review").await?;
    let saved = test
        .store
        .load_session(&test.session)?
        .context("missing session")?;
    assert_eq!(saved.model, "atlas-2");
    assert_eq!(saved.effort, "high");
    let requested = turns
        .try_recv()
        .context("missing first prompt")?
        .configuration
        .model;
    assert_eq!(requested.model.as_deref(), Some("atlas-2"));
    assert_eq!(
        requested.reasoning,
        forge_provider_api::ReasoningSelection::Level("high".into())
    );
    test.shutdown().await
}

#[derive(Deserialize)]
struct ProviderUpdate {
    kind: String,
    text: Option<String>,
    data: Option<TerminalUpdate>,
}

#[derive(Deserialize)]
struct TerminalUpdate {
    #[serde(default)]
    terminal: Vec<forge_provider_api::terminal::BackgroundTerminal>,
}

impl ProviderUpdate {
    fn has_terminal(&self, id: &str) -> bool {
        self.kind == "terminals_changed"
            && self.data.as_ref().is_some_and(|data| {
                data.terminal
                    .iter()
                    .any(|terminal| terminal.id.as_str() == id)
            })
    }
}

use std::sync::{
    Arc,
    atomic::{AtomicBool, AtomicUsize, Ordering},
};

#[tokio::test(start_paused = true)]
async fn configuration_waits_for_native_start_even_when_a_previous_turn_streamed() -> Result<()> {
    deferred_change(false, false).await?;
    deferred_change(true, false).await
}

#[tokio::test(start_paused = true)]
async fn stop_overtakes_configuration_while_the_provider_is_starting() -> Result<()> {
    deferred_change(false, true).await
}

async fn deferred_change(replay: bool, stop: bool) -> Result<()> {
    let providers = crate::MockProvider::default();
    use forge_provider_api::{
        AdapterActivity, AgentMessageStart, ItemEvent, ItemId, ItemStart, MessageClassification,
    };
    let execution_count = Arc::new(AtomicUsize::new(0));
    let replay_interrupted_before_start = Arc::new(AtomicBool::new(false));
    let replay_start = Arc::new(tokio::sync::Notify::new());
    let (milestone, mut milestones) = tokio::sync::mpsc::unbounded_channel::<&'static str>();
    let native = {
        let execution_count = execution_count.clone();
        let replay_interrupted_before_start = replay_interrupted_before_start.clone();
        let replay_start = replay_start.clone();
        forge_test::provider::EventFixtureProvider::new(
            descriptor(),
            move |request, writer, start, mut cancelled| {
                let execution = execution_count.fetch_add(1, Ordering::AcqRel);
                let milestone = milestone.clone();
                let replay_interrupted_before_start = replay_interrupted_before_start.clone();
                let replay_start = replay_start.clone();
                async move {
                    let outcome = match execution {
                        // The opening turn starts and streams output, then runs until stopped.
                        0 if replay => {
                            start.publish_started(1).await?;
                            let address = forge_test::provider::address(&request.scope);
                            writer
                                .send_wait(AdapterActivity::Item {
                                    thread_id: address.thread_id.clone(),
                                    turn_id: address.turn_id.clone(),
                                    item_id: ItemId::new("opening-reply")
                                        .expect("fixture item ID is valid"),
                                    event: ItemEvent::Started(ItemStart::AgentMessage(
                                        AgentMessageStart {
                                            text: "Working".to_owned().into(),
                                            classification: MessageClassification::Unclassified,
                                        },
                                    )),
                                })
                                .await?;
                            let _ = milestone.send("opening output");
                            while !*cancelled.borrow() {
                                cancelled
                                    .changed()
                                    .await
                                    .map_err(|_| forge_provider_api::ProviderError::Cancelled)?;
                            }
                            forge_provider_api::turn::TurnOutcome::Interrupted
                        }
                        // The replay holds the accepted input until the scenario starts it.
                        index if index == usize::from(replay) => {
                            let _ = milestone.send("replay accepted");
                            tokio::select! {
                                () = replay_start.notified() => {}
                                changed = cancelled.changed() => {
                                    let _ = changed;
                                    replay_interrupted_before_start.store(true, Ordering::Release);
                                }
                            }
                            start.publish_started(1).await?;
                            while !*cancelled.borrow() {
                                cancelled
                                    .changed()
                                    .await
                                    .map_err(|_| forge_provider_api::ProviderError::Cancelled)?;
                            }
                            forge_provider_api::turn::TurnOutcome::Interrupted
                        }
                        _ => {
                            start.publish_started(1).await?;
                            forge_provider_api::turn::TurnOutcome::Completed {
                                stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
                            }
                        }
                    };
                    Ok(forge_test::provider::native_result(&request, outcome))
                }
            },
        )
    };
    providers.session(crate::with_models(native));
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    let owner = Some(test.session.as_str());
    test.client
        .submit(&test.session, "opening", "First prompt")
        .await?;
    if replay {
        assert_eq!(milestones.recv().await, Some("opening output"));
        test.client
            .rpc(owner, ConfigureSession::default().effort("high")?)
            .await?;
    }
    assert_eq!(milestones.recv().await, Some("replay accepted"));
    let effort = if replay { "low" } else { "high" };
    {
        let mut settings = Client::new(&test.client.service);
        let change = settings.rpc(owner, ConfigureSession::default().effort(effort)?);
        tokio::pin!(change);
        tokio::select! {
            result = &mut change => forge_harness::bail!("configuration completed before native start: {result:?}"),
            () = tokio::time::sleep(Duration::from_secs(1)) => {}
        }
        assert!(!replay_interrupted_before_start.load(Ordering::Acquire));
        if stop {
            test.client.cancel_turn(&test.session).await?;
        } else {
            replay_start.notify_one();
        }
        change.await?;
    }
    assert_eq!(
        current_effort(&mut test.client, &test.session).await?,
        effort
    );
    let history = settled(&test.store, &test.session, 1).await?;
    if stop {
        assert!(replay_interrupted_before_start.load(Ordering::Acquire));
        assert_eq!(execution_count.load(Ordering::Acquire), 1);
    } else {
        assert_eq!(history[0].state(), ExchangeState::Complete);
        assert_eq!(history[0].turn.len(), 2 + usize::from(replay));
    }
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn stopping_an_unsent_goal_resume_does_not_consume_future_attempts() -> Result<()> {
    let providers = crate::MockProvider::default();
    let (running, mut starts) = tokio::sync::mpsc::unbounded_channel();
    let (held, mut holds) = tokio::sync::mpsc::unbounded_channel();
    let native = forge_test::provider::EventFixtureProvider::new(
        descriptor(),
        move |request, _, start, mut cancelled| {
            let running = running.clone();
            async move {
                start.publish_started(1).await?;
                let _ = running.send(());
                cancelled
                    .wait_for(|stopped| *stopped)
                    .await
                    .map_err(|_| forge_provider_api::ProviderError::Cancelled)?;
                Ok(forge_test::provider::native_result(
                    &request,
                    forge_provider_api::turn::TurnOutcome::Interrupted,
                ))
            }
        },
    );
    let prompts = AtomicUsize::new(0);
    native.with_pre_dispatch(move |_| {
        let first_resume = prompts.fetch_add(1, Ordering::AcqRel) == 1;
        let held = held.clone();
        async move {
            if first_resume {
                let _ = held.send(());
                std::future::pending::<()>().await;
            }
            Ok(())
        }
    });
    providers.session(crate::with_models(native));
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    let owner = Some(test.session.as_str());
    test.client
        .rpc(owner, SessionCommand::goal("start", "Resume after stop"))
        .await?;
    starts.recv().await.context("goal did not start")?;
    test.client.cancel_turn(&test.session).await?;
    let mut attempt = Client::new(&test.client.service);
    let (reply, stop) = tokio::join!(
        attempt.rpc_response(owner, SessionCommand::resume("unsent")),
        async {
            holds.recv().await.context("first resume not held")?;
            test.client.cancel_turn(&test.session).await
        }
    );
    stop?;
    let reply = reply?;
    if let Some(receipt) = reply.decode_result::<forge_harness::protocol::TaskReceipt>()? {
        assert!(matches!(
            receipt.state,
            TaskCommandStatus::Failed { .. }
        ));
    }
    for id in ["second", "third"] {
        test.client.rpc(owner, SessionCommand::resume(id)).await?;
        starts.recv().await.context("goal did not resume")?;
        assert!(
            test.client
                .rpc(owner, forge_harness::protocol::input::GetInput {})
                .await?
                .suspended
        );
        test.client.cancel_turn(&test.session).await?;
    }
    test.shutdown().await
}

async fn connected_provider() -> Result<(
    SessionFixture,
    Arc<forge_test::provider::EventFixtureProvider>,
    Arc<AtomicUsize>,
)> {
    let providers = crate::MockProvider::default();
    let native = forge_test::provider::EventFixtureProvider::new(
        descriptor(),
        |request, _, start, _| async move {
            start.publish_started(1).await?;
            Ok(forge_test::provider::native_result(
                &request,
                forge_provider_api::turn::TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
                },
            ))
        },
    );
    crate::with_models(native.clone());
    let opens = Arc::new(AtomicUsize::new(0));
    native.with_session_open({
        let opens = opens.clone();
        move |_| {
            opens.fetch_add(1, Ordering::AcqRel);
            async { Ok(()) }
        }
    });
    providers.session(native.clone());
    let test = SessionFixture::builder().provider(providers).open().await?;
    Ok((test, native, opens))
}

#[tokio::test]
async fn startup_and_first_prompt_share_one_native_binding() -> Result<()> {
    let (mut test, _, opens) = connected_provider().await?;
    while opens.load(Ordering::Acquire) == 0 {
        tokio::task::yield_now().await;
    }
    assert!(test.store.list_exchange(&test.session)?.is_empty());
    assert_eq!(
        test.chat("Open the conversation").await?.state(),
        ExchangeState::Complete
    );
    assert_eq!(opens.load(Ordering::Acquire), 1);
    test.shutdown().await
}

#[tokio::test]
async fn idle_stop_keeps_terminal_updates_and_native_warnings_attached() -> Result<()> {
    let (mut test, native, _) = connected_provider().await?;
    test.chat("Open the conversation").await?;
    use forge_provider_api::terminal::{BackgroundTerminal, TerminalId, TerminalInventory};
    let owner = forge_thread_identity::ThreadIdentity::root(&test.session);
    test.wait_idle().await?;
    let native_events = native.event_sink(&owner).await?;
    native_events
        .send_wait(forge_provider_api::AdapterActivity::Thread {
            thread_id: owner.thread_id(),
            event: forge_provider_api::ThreadEvent::TerminalsUpdated(Ok(
                TerminalInventory::complete(vec![BackgroundTerminal {
                    id: TerminalId::new("held-terminal")?,
                    command: "fixture background shell".into(),
                }]),
            )),
        })
        .await?;
    test.client
        .wait_for_event::<ProviderUpdate>(|_, update| update.has_terminal("held-terminal"))
        .await?;
    test.client.cancel_turn(&test.session).await?;
    let tag = "Still attached after Stop";
    native_events
        .send_wait(forge_provider_api::AdapterActivity::Warning(
            forge_provider_api::ProviderWarning {
                severity: forge_provider_api::ProviderNoticeSeverity::Warning,
                scope: forge_provider_api::WarningScope::Provider,
                kind: forge_provider_api::ProviderWarningKind::NativeNotice {
                    category: forge_provider_api::ProviderErrorKind::Unknown,
                },
                message: forge_provider_api::SanitizedMessage::new(tag).unwrap(),
            },
        ))
        .await?;
    loop {
        let forge_protocol::message::Message::Event(frame) = test.client.frame().await? else {
            continue;
        };
        let Ok(event) = frame.decode_payload::<ProviderUpdate>() else {
            continue;
        };
        if event.kind == "terminals_changed" {
            assert!(event.has_terminal("held-terminal"));
        }
        if event.text.as_deref() == Some(tag) {
            break;
        }
    }
    test.shutdown().await
}

#[tokio::test]
async fn losing_observation_after_acceptance_fails_the_turn_without_resending() -> Result<()> {
    let providers = crate::MockProvider::default();
    let calls = Arc::new(AtomicUsize::new(0));
    let count = calls.clone();
    let release = Arc::new(tokio::sync::Notify::new());
    let loss = release.clone();
    let native =
        forge_test::provider::EventFixtureProvider::new(descriptor(), move |_, _, start, _| {
            let loss = loss.clone();
            count.fetch_add(1, Ordering::AcqRel);
            async move {
                start.publish_started(1).await?;
                loss.notified().await;
                Err(forge_provider_api::ProviderError::Execution(
                    forge_provider_api::lifecycle::ExecutionError::ResultUnconfirmed
                        .with_cause(
                            "fixture turn result",
                            forge_provider_api::ProviderError::from_failure(
                                forge_provider_api::ProviderOperationError::new(
                                    forge_provider_api::ProviderOperation::TurnStart,
                                    forge_provider_api::ProviderErrorKind::Protocol,
                                ),
                                Some("result omitted its collection key".into()),
                            )
                            .with_source(std::io::Error::other("private fixture payload")),
                        ),
                ))
            }
        });
    providers.session(crate::with_models(native));
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    let submission = test.submit("Keep this submitted request").await?;
    // Complete submission before failing the provider's observation stream.
    release.notify_one();
    test.client
        .wait_for_event::<ProviderUpdate>(|_, update| {
            update.text.as_deref().is_some_and(|text| {
                text.contains("native lifecycle observation is unavailable")
                    && text.contains("fixture turn result")
                    && text.contains("TurnStart")
                    && text.contains("result omitted its collection key")
                    && !text.contains("private fixture payload")
            })
        })
        .await?;
    assert_eq!(
        test.settled(&submission).await?.state(),
        ExchangeState::Failed
    );
    // The exchange close commits before the session withdraws the pending input.
    loop {
        let input = test
            .client
            .rpc(
                Some(&test.session),
                forge_harness::protocol::input::GetInput {},
            )
            .await?;
        if input.messages.is_empty() {
            break;
        }
        tokio::task::yield_now().await;
    }
    let text = test.client.transcript(&test.session).await?;
    assert!(!text.contains("Thinking"), "{text}");
    assert!(text.contains("Failed"), "{text}");
    // Shutdown can collect a pending observation failure or find it already consumed.
    if let Err(error) = test.shutdown().await {
        assert!(
            format!("{error:#}").contains("native lifecycle observation is unavailable"),
            "{error:#}"
        );
    }
    assert_eq!(calls.load(Ordering::Acquire), 1);
    Ok(())
}

use forge_provider_api::{
    FailureDisposition, ProviderError, ProviderOperationError, ProviderErrorKind, ProviderOperation,
    ProviderPhase,
};

fn configuration_provider() -> Arc<forge_test::provider::EventFixtureProvider> {
    crate::with_models(forge_test::provider::EventFixtureProvider::new(
        descriptor(),
        |_, _, _, _| async { panic!("model configuration must not dispatch a native prompt") },
    ))
}

#[tokio::test]
async fn failed_catalog_preserves_settings_and_allows_a_retry() -> Result<()> {
    let providers = crate::MockProvider::default();
    let fail_catalog = Arc::new(AtomicBool::new(true));
    let native = configuration_provider();
    native.with_model_list_answer({
        let fail_catalog = fail_catalog.clone();
        move || {
            let fail = fail_catalog.load(Ordering::Acquire);
            async move {
                if fail {
                    Err(ProviderError::from_failure(
                        ProviderOperationError::new(
                            ProviderOperation::ModelList,
                            ProviderErrorKind::Timeout,
                        ),
                        Some("Catalog Ω\nrequest expired".into()),
                    ))
                } else {
                    Ok(())
                }
            }
        }
    });
    providers.session(native);
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    let owner = Some(test.session.as_str());
    let change = ConfigureSession::default()
        .model("fixture-model")?
        .effort("high")?
        .session_policy();
    let rejected = test.client.rpc_response(owner, change.clone()).await?;
    let error = rejected
        .error()
        .context("accepted a rejected configuration")?;
    assert_eq!(error.code, "configuration_provider_rejected");
    let text = &error.message;
    assert_eq!(
        text.matches("Catalog Ω\nrequest expired").count(),
        1,
        "{text}"
    );
    assert!(text.contains("Existing settings remain active"), "{text}");
    fail_catalog.store(false, Ordering::Release);
    test.client.rpc(owner, change).await?;
    assert_eq!(
        current_effort(&mut test.client, &test.session).await?,
        "high"
    );
    test.shutdown().await
}

#[tokio::test]
async fn rejected_configuration_preserves_settings_and_labels_an_invalidated_binding() -> Result<()>
{
    let providers = crate::MockProvider::default();
    let native = configuration_provider();
    providers.session(native.clone());
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    let owner = Some(test.session.as_str());
    let change = ConfigureSession::default()
        .model("fixture-model")?
        .effort("high")?
        .session_policy();
    test.client.rpc(owner, change).await?;
    for (disposition, message, code, reminder) in [
        (
            FailureDisposition::Unchanged,
            "another client holds the model lock",
            "configuration_provider_rejected",
            "Existing settings remain active",
        ),
        (
            FailureDisposition::Invalidated,
            "binding revoked by the server",
            "configuration_reconciliation_failed",
            "Execution remains blocked for recovery",
        ),
    ] {
        native.with_session_configure(move |_, _| async move {
            Err(ProviderError::from_failure(
                ProviderOperationError::new(
                    ProviderOperation::ThreadConfigure,
                    ProviderErrorKind::ResourceConflict,
                )
                .at_phase(ProviderPhase::ReadingResult, disposition),
                Some(message.into()),
            ))
        });
        let config = ConfigureSession::default()
            .model("fixture-model")?
            .effort("low")?
            .session_policy();
        let reply = test.client.rpc_response(owner, config).await?;
        let error = reply.error().context("accepted a rejected configuration")?;
        assert_eq!(error.code, code);
        let text = &error.message;
        assert_eq!(text.matches(message).count(), 1, "{text}");
        assert!(text.contains(reminder), "{text}");
        assert_eq!(
            current_effort(&mut test.client, &test.session).await?,
            "high"
        );
    }
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn session_open_does_not_wait_for_a_slow_model_list() -> Result<()> {
    let providers = crate::MockProvider::default();
    let root = tempfile::tempdir()?;

    let (answer, answered) = tokio::sync::watch::channel(false);
    let native = forge_test::provider::EventFixtureProvider::new(
        descriptor(),
        |_request, _sink, _start, _cancelled| async move {
            Err(forge_provider_api::ProviderError::Cancelled)
        },
    )
    .with_models(vec![forge_provider_api::ProviderModel {
        default_reasoning: Some("medium".into()),
        ..forge_test::model("fixture-model")
    }])
    .with_model_list_answer(move || {
        let mut answered = answered.clone();
        async move {
            answered
                .wait_for(|answered| *answered)
                .await
                .map_err(|_| forge_provider_api::ProviderError::Cancelled)?;
            Ok(())
        }
    });
    let host = crate::service_with(&providers);
    let request = initialize(&root)?;
    forge_history::history_file::History::update(
        std::path::Path::new(&request.data_root),
        |history| {
            history.providers.insert(
                "mock".into(),
                serde_json::json!({
                    "model": "fixture-model",
                    "effort": "xhigh"
                }),
            );
            Ok(())
        },
    )?;
    host.initialize_services(1, request).await?;
    let mut client = Client::new(&host);
    providers.session(native);
    let (session, _) = client.open_session(&root).await?;
    assert_eq!(current_effort(&mut client, &session).await?, "xhigh");
    answer.send_replace(true);
    while current_effort(&mut client, &session).await? != "medium" {
        tokio::task::yield_now().await;
    }
    host.sessions.shutdown(Duration::from_secs(5)).await
}
