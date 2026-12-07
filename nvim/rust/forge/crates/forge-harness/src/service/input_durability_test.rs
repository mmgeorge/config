use super::*;

/// Retry an acknowledged submit and removal without restoring the prompt's queue entry.
#[tokio::test]
async fn replay_of_removed_prompt_returns_a_receipt_without_requeueing() -> Result<()> {
    if !crate::storage::database::EVENT_HISTORY_ACTIVE {
        return Ok(());
    }
    let root = tempfile::tempdir()?;
    let controller = receipt_test_controller(root.path()).await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let submit = |request, operation| Request {
        id: request,
        method: "session.input.apply".into(),
        params: json!({"id":operation,"action":{"kind":"submit","message":{
            "id":"original-prompt","text":"Retain this draft","intent":"queue"
        }}}),
    };
    controller
        .input_request(
            submit(1, "first-send"),
            RuntimeMethod::SessionInputApply,
            &sink,
        )
        .await?;
    let revision = controller.coordinator.submissions.snapshot()?.messages[0].revision;
    let remove = |request, operation| Request {
        id: request,
        method: "session.input.apply".into(),
        params: json!({"id":operation,"action":{"kind":"remove","id":"original-prompt","revision":revision}}),
    };
    controller
        .input_request(
            remove(2, "first-remove"),
            RuntimeMethod::SessionInputApply,
            &sink,
        )
        .await?;
    assert!(
        controller
            .coordinator
            .submissions
            .snapshot()?
            .messages
            .is_empty()
    );
    controller
        .input_request(
            submit(3, "repeat-send"),
            RuntimeMethod::SessionInputApply,
            &sink,
        )
        .await?;
    controller
        .input_request(
            remove(4, "repeat-remove"),
            RuntimeMethod::SessionInputApply,
            &sink,
        )
        .await?;

    for (request, operation) in [(3, "repeat-send"), (4, "repeat-remove")] {
        loop {
            let frame = output
                .recv()
                .await?
                .context("the host closed before replying to the replay")?;
            let response: Value = serde_json::from_slice(frame.bytes())?;
            if response.get("id") == Some(&json!(request)) {
                assert!(response.get("error").is_none(), "{response}");
                assert!(response["result"]["error"].is_null(), "{response}");
                assert_eq!(response["result"]["operation_id"], operation);
                assert_eq!(response["result"]["snapshot"]["messages"], json!([]));
                break;
            }
        }
    }
    assert!(
        controller
            .coordinator
            .submissions
            .snapshot()?
            .messages
            .is_empty()
    );
    assert_eq!(
        SqliteStore::read_only(&controller.data_root)?
            .list_prompt_history()?
            .len(),
        1
    );
    controller.finish_exchange_owner().await?;
    Ok(())
}

/// Bind a queued user steer to its active exchange before the mock provider can accept it.
#[tokio::test]
async fn steering_receipt_is_bound_to_the_active_exchange_before_native_acceptance() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;

    if !crate::storage::database::EVENT_HISTORY_ACTIVE {
        return Ok(());
    }
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let controller = receipt_test_controller(root.path()).await?;
    let session = controller.observer.session_id();
    let mock = controller
        .provider_handle()
        .mock_response_control()
        .context("mock control")?;
    let hold = mock
        .dispatch(
            session,
            MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            },
        )
        .await?;
    let hold = hold["id"].as_str().context("hold identity")?.to_owned();
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    let submit = |request, id, text| Request {
        id: request,
        method: "session.input.apply".into(),
        params: json!({"id":id,"action":{"kind":"submit","message":{
            "id":id,"text":text,"intent":"auto"
        }}}),
    };
    controller
        .input_request(
            submit(1, "held-opening", "Await a user steer"),
            RuntimeMethod::SessionInputApply,
            &sink,
        )
        .await?;
    mock.dispatch(session, MockResponseCommand::Wait { id: hold.clone() })
        .await?;
    let exchange = SqliteStore::read_only(&controller.data_root)?
        .latest_exchange(session)?
        .context("held turn has no committed exchange")?;
    controller
        .input_request(
            submit(2, "held-steer", "Use the captured turn"),
            RuntimeMethod::SessionInputApply,
            &sink,
        )
        .await?;

    let history = crate::storage::test::raw_connection(&controller.data_root)?;
    let binding = loop {
        let prompt: (String, Option<String>) = history.query_row(
            "SELECT state, exchange_id FROM prompt WHERE session_id = ?1 AND id = 'held-steer'",
            [session],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )?;
        if prompt.0 == "accepted" {
            break prompt.1;
        }
        if let Some(input) = controller
            .coordinator
            .submissions
            .snapshot()?
            .messages
            .iter()
            .find(|input| input.id == "held-steer")
        {
            assert_ne!(
                input.delivery(),
                crate::input::InputDelivery::Failed,
                "{input:?}"
            );
            if let Some(receipt_id) = input.submission_id() {
                let receipt = controller.submission_store.submission(receipt_id)?;
                if *receipt.acceptance().borrow() {
                    let exchange = history.query_row(
                        "SELECT exchange_id FROM prompt WHERE session_id = ?1 AND id = 'held-steer'",
                        [session], |row| row.get::<_, Option<String>>(0),
                    )?;
                    break exchange;
                }
            }
        }
        tokio::task::yield_now().await;
    };
    mock.dispatch(session, MockResponseCommand::Release { id: hold })
        .await?;
    assert_eq!(binding.as_deref(), Some(exchange.id.as_str()));
    controller.finish_exchange_owner().await?;
    reader.abort();
    Ok(())
}

/// Recover a completed tool check into durable input without launching check commands.
#[tokio::test]
async fn completed_check_is_delivered_once_after_owner_restart() -> Result<()> {
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let broker = HarnessBroker::initialize(serde_json::from_value(json!({
        "workspace":root.path(),"data_root":root.path().join("data"),"client_id":"check-results",
        "provider":{"kind":"mock","command":[]},
    }))?)?;
    let session_record = broker.snapshot()?.session;
    let session = session_record.id.clone();
    let mut exchange = crate::storage::test::running_exchange("check-owner");
    exchange.session_id = session.clone();
    exchange.agent_id = session_record.primary_agent_id;
    let run: crate::checks::CheckRun = serde_json::from_value(json!({
        "id":"completed-check","owner":{"kind":"session","session_id":session},"revision":0,
        "shell":"system","executable":null,"workspace":root.path(),"environment_digest":"fixture",
        "started_at_ms":1,"completed_at_ms":2,"state":"failed",
        "progress":crate::plan::execution::SemanticProgress::default(),"workspace_identity":null,"workspace_digest":{},
        "commands":[{"id":"command","command":"fixture","state":"failed","selected":true,
            "started_at_ms":1,"completed_at_ms":2,"exit_code":1,"error":"fixture failure",
            "stdout":"unused","stderr":"unused","output":"unused","output_bytes":0,"preview":""}]
    }))?;
    let scope = crate::provider::InvocationScope::new(
        crate::provider::ThreadOwner::root(&session),
        exchange.id.as_str(),
    );
    let mut store = SqliteStore::open(&broker.data_root)?;
    let indexed = store.uses_event_history();
    if indexed {
        store.save_event_exchange_opening(&exchange)?;
    }
    retain_completed_check_fixture(&mut store, &broker.checks().root, &exchange, &scope, run)?;
    park_check_fixture_exchange(&mut store, &mut exchange)?;
    drop(store);
    let user_input = &broker.observer().input;
    if indexed {
        let update = user_input.apply(serde_json::from_value(json!({
            "id":"queued-draft","action":{"kind":"submit","message":{
                "id":"draft","text":"Keep this unrelated draft paused","intent":"queue"
            }}
        }))?)?;
        assert!(update.error.is_none());
    }
    user_input.suspend(true, None)?;
    drop(broker);
    let controller = receipt_test_controller_with_session(root.path(), &session).await?;
    let input = &controller.observer.check_inbox;
    controller
        .exchange_owner
        .command_status(crate::exchange::command::CommandId::new(
            "startup-check-inbox",
        )?)
        .await?;
    assert!(
        input
            .admission_receipt("check-result:completed-check")?
            .is_some(),
        "owner recovery did not admit the completed check"
    );
    let snapshot = input.snapshot()?;
    let preserved_user_input = |controller: &SessionController| -> Result<()> {
        let user_input = controller.coordinator.submissions.snapshot()?;
        let ids: Vec<_> = user_input
            .messages
            .iter()
            .map(|message| message.id.as_str())
            .collect();
        let expected: &[_] = if indexed { &["draft"] } else { &[] };
        assert_eq!(
            ids.as_slice(),
            expected,
            "check completion leaked into the user queue"
        );
        assert!(user_input.suspended, "completion resumed a paused queue");
        if let Some(draft) = user_input.messages.first() {
            assert_eq!(draft.text, "Keep this unrelated draft paused");
            assert_eq!(draft.delivery(), crate::input::InputDelivery::Queued);
        }
        Ok(())
    };
    preserved_user_input(&controller)?;
    assert!(
        controller
            .coordinator
            .submissions
            .admission_receipt("check-result:completed-check")?
            .is_none(),
        "check completion leaked into the user queue"
    );
    let message = snapshot
        .messages
        .iter()
        .find(|message| message.id == "check-result:completed-check")
        .context("result input")?;
    assert!(!snapshot.suspended, "user pause reached the internal inbox");
    assert!(
        matches!(&message.purpose, crate::input::InputPurpose::CheckResult { exchange_id, run_id } if exchange_id == "check-owner" && run_id == "completed-check")
    );
    assert!(
        matches!(message.turn().unwrap().kind(), forge_provider_api::forge::TurnKind::CheckResult { result } if result.checks[0].error.as_deref() == Some("fixture failure"))
    );
    let claimed = input
        .claim(
            &message.id,
            message.revision,
            crate::input::InputRoute::Turn,
        )?
        .context("internal claim")?
        .message;
    input.delivery_if_current(
        &claimed.id,
        crate::input::InputDeliveryGuard::Claimed(claimed.revision),
        None,
        None,
        None,
    )?;
    controller.finish_exchange_owner().await?;
    drop(controller);
    let reopened = receipt_test_controller_with_session(root.path(), &session).await?;
    reopened
        .exchange_owner
        .command_status(crate::exchange::command::CommandId::new(
            "recovery-barrier",
        )?)
        .await?;
    assert!(
        reopened
            .observer
            .check_inbox
            .admission_receipt("check-result:completed-check")?
            .is_some()
    );
    assert!(
        reopened
            .observer
            .check_inbox
            .snapshot()?
            .messages
            .is_empty()
    );
    if indexed {
        let retained = crate::storage::HistoryReader::current(&reopened.data_root)?
            .load_exchange(&exchange.id)?
            .context("parked result owner after shutdown")?;
        assert!(retained.is_parked());
    }
    preserved_user_input(&reopened)?;
    reopened.finish_exchange_owner().await?;
    Ok(())
}

/// Commit a completed tool run and its admission through the active history boundary.
fn retain_completed_check_fixture(
    store: &mut SqliteStore,
    checks_root: &std::path::Path,
    exchange: &crate::exchange::Exchange,
    scope: &crate::provider::InvocationScope,
    mut run: crate::checks::CheckRun,
) -> Result<()> {
    let receipt = json!({
        "scope":scope,"call_id":run.id,"request":crate::checks::RunRequest::default(),
        "run_id":run.id,"state":"admitted"
    });
    if store.uses_event_history() {
        run.owner = Box::new(crate::timeline::TimelineOwner::exchange(exchange));
        assert!(store.event_check_write(&run, Some(&crate::codec::to_vec(&receipt)?))?);
        return Ok(());
    }
    let record = checks_root.join(&run.id);
    std::fs::create_dir_all(&record)?;
    std::fs::write(
        record.join("record.json"),
        serde_json::to_vec(&json!({"version":crate::storage::state::VERSION,"run":run}))?,
    )?;
    let receipts = checks_root.join("owner-receipts");
    std::fs::create_dir_all(&receipts)?;
    std::fs::write(
        receipts.join(format!("{}.json", run.id)),
        serde_json::to_vec(&receipt)?,
    )?;
    Ok(())
}

fn park_check_fixture_exchange(
    store: &mut SqliteStore,
    exchange: &mut crate::exchange::Exchange,
) -> Result<()> {
    if store.uses_event_history() {
        exchange.pause(100);
        store.save_paused_exchange_clock(exchange, 100)
    } else {
        exchange.finish(crate::exchange::ExchangeOutcome::Complete, 100)?;
        store.save_exchange(exchange)
    }
}

/// Recovered receipts deduplicate completed runs and keep them outside the user queue.
#[tokio::test]
async fn check_result_replay_preserves_receipts_and_delivers_later_runs() -> Result<()> {
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let broker = HarnessBroker::initialize(serde_json::from_value(json!({
        "workspace":root.path(),"data_root":root.path().join("data"),"client_id":"check-replay",
        "provider":{"kind":"mock","command":[]},
    }))?)?;
    let session = broker.snapshot()?.session;
    let mut exchange = crate::storage::test::running_exchange("check-owner");
    exchange.session_id = session.id.clone();
    exchange.agent_id = session.primary_agent_id;
    let checks_root = broker.checks().root.clone();
    let scope = crate::provider::InvocationScope::new(
        crate::provider::ThreadOwner::root(&session.id),
        exchange.id.as_str(),
    );
    let mut store = SqliteStore::open(&broker.data_root)?;
    let indexed = store.uses_event_history();
    if indexed {
        store.save_event_exchange_opening(&exchange)?;
        // Retain the first inbox receipt before collecting the later runs in the same exchange.
        let first = completed_check_fixture(&session.id, "first")?;
        let result = crate::checks::completion::result(&first, &exchange.id);
        retain_completed_check_fixture(&mut store, &checks_root, &exchange, &scope, first)?;
        enqueue_check_result(&broker.observer().check_inbox, result)?;
        for id in ["second", "third"] {
            let run = completed_check_fixture(&session.id, id)?;
            retain_completed_check_fixture(&mut store, &checks_root, &exchange, &scope, run)?;
        }
    } else {
        seed_completed_check(&checks_root, &session.id, &scope, "first")?;
    }
    park_check_fixture_exchange(&mut store, &mut exchange)?;
    drop(store);
    broker.observer().input.suspend(true, None)?;
    drop(broker);
    if !indexed {
        let controller = receipt_test_controller_with_session(root.path(), &session.id).await?;
        let input = &controller.observer.check_inbox;
        controller
            .exchange_owner
            .command_status(crate::exchange::command::CommandId::new(
                "first-check-receipt",
            )?)
            .await?;
        assert!(input.admission_receipt("check-result:first")?.is_some());
        controller.finish_exchange_owner().await?;
        drop(controller);
        seed_completed_check(&checks_root, &session.id, &scope, "second")?;
        seed_completed_check(&checks_root, &session.id, &scope, "third")?;
    }
    let reopened = receipt_test_controller_with_session(root.path(), &session.id).await?;
    let input = &reopened.observer.check_inbox;
    reopened
        .exchange_owner
        .command_status(crate::exchange::command::CommandId::new("replay-barrier")?)
        .await?;
    assert!(
        input.admission_receipt("check-result:second")?.is_some(),
        "replayed first result blocked the second result"
    );
    let messages = input.snapshot()?.messages;
    assert_eq!(messages.len(), 2);
    for id in ["first", "second"] {
        assert_eq!(
            messages
                .iter()
                .filter(|message| message.id == format!("check-result:{id}"))
                .count(),
            1
        );
    }
    let grouped = messages
        .iter()
        .find(|message| message.id == "check-result:second")
        .unwrap();
    assert_eq!(
        grouped
            .turn()
            .unwrap()
            .check_results()
            .map(|result| result.run_id.as_str())
            .collect::<Vec<_>>(),
        ["second", "third"]
    );
    assert!(
        reopened
            .coordinator
            .submissions
            .snapshot()?
            .messages
            .is_empty()
    );
    reopened.finish_exchange_owner().await?;
    Ok(())
}

/// Deliver an owned result through MockProvider while verification runs and user follow-ups wait.
#[tokio::test]
async fn check_result_reaches_mock_provider_while_other_checks_run() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_buffer::node::NodeKind;
    use forge_provider_api::testing::{
        TestInputAcceptance, TestMessageContent, TestPromptScript, TestPromptStep,
        TestPromptTerminal,
    };
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let broker = HarnessBroker::initialize(serde_json::from_value(json!({
        "workspace":root.path(),"data_root":root.path().join("data"),"client_id":"internal-result",
        "provider":{"kind":"mock","command":[]},
    }))?)?;
    let session = broker.snapshot()?.session;
    let mut exchange = crate::storage::test::running_exchange("check-owner");
    exchange.session_id = session.id.clone();
    exchange.agent_id = session.primary_agent_id;
    let address = crate::turn::test_support::address(&exchange, "initial");
    let mut store = SqliteStore::open(&broker.data_root)?;
    if store.uses_event_history() {
        store.save_event_exchange_opening(&exchange)?;
        retain_fixture_native_turn_start(&mut store, &mut exchange, &address, 1)?;
    } else {
        exchange.start_turn(address.clone(), 1)?;
    }
    for (at, event) in [
        (
            1,
            crate::turn::test_support::message(
                &address,
                "initial-commentary",
                Some(forge_provider_api::AgentMessageRole::Commentary),
                "Starting checks.",
            ),
        ),
        (
            2,
            crate::turn::test_support::message(
                &address,
                "pending-response",
                Some(forge_provider_api::AgentMessageRole::Response),
                "Checks are pending.",
            ),
        ),
        // A response renders only once the provider completes it.
        (
            2,
            crate::turn::test_support::message_completed(
                &address,
                "pending-response",
                "Checks are pending.",
            ),
        ),
    ] {
        if store.uses_event_history() {
            let crate::provider::HarnessEvent::Native { scope, event, .. } = event else {
                anyhow::bail!("fixture message has no native provenance");
            };
            let awaiting = if at == 2 {
                vec!["recovered".into()]
            } else {
                Vec::new()
            };
            let update = exchange
                .observe_provider_evidence(&scope, &event, at, awaiting)?
                .message
                .context("fixture message evidence")?;
            match update {
                crate::exchange::MessageUpdate::Started(_) => {
                    assert!(store.save_addressed_item_admission(&exchange, Some(&update), None)?);
                }
                _ => assert!(store.save_addressed_message_lifecycle(&exchange, Some(&update))?),
            }
            if at == 1 {
                // The run owns the source position after the initial commentary.
                retain_completed_check_fixture(
                    &mut store,
                    &broker.checks().root,
                    &exchange,
                    &address.scope,
                    completed_check_fixture(&session.id, "recovered")?,
                )?;
            }
        } else {
            exchange.observe_event(&event, at)?;
        }
    }
    let terminal = crate::turn::test_support::completed_event(
        &address,
        crate::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        },
        3,
    );
    if store.uses_event_history() {
        let crate::provider::HarnessEvent::Native { event, .. } = terminal else {
            anyhow::bail!("fixture terminal has no native provenance");
        };
        let forge_provider_api::ProviderEvent::Turn {
            event: forge_provider_api::TurnEvent::Completed(receipt),
            ..
        } = event.as_ref()
        else {
            anyhow::bail!("fixture terminal event has no collection receipt");
        };
        let terminal = exchange
            .prepare_terminal_turn(&address, receipt, 3)?
            .context("fixture terminal evidence")?;
        store.save_terminal_turn(&exchange, &terminal)?;
        exchange.apply_terminal_turn(&terminal);
    } else {
        exchange.observe_event(&terminal, 3)?;
    }
    if !store.uses_event_history() {
        retain_completed_check_fixture(
            &mut store,
            &broker.checks().root,
            &exchange,
            &address.scope,
            completed_check_fixture(&session.id, "recovered")?,
        )?;
    }
    park_check_fixture_exchange(&mut store, &mut exchange)?;
    drop(store);
    let queued_text = "Keep this follow-up paused while the check result runs";
    let queue = broker.observer().input.clone();
    let offered = queue.apply(serde_json::from_value(json!({
        "id":"queue-follow-up", "action":{"kind":"submit", "message":{
            "id":"held-follow-up", "text":queued_text, "intent":"queue"
        }}
    }))?)?;
    assert!(offered.error.is_none());
    queue.suspend(true, None)?;
    drop(queue);
    drop(broker);
    let controller = receipt_test_controller_with_session(root.path(), &session.id).await?;
    controller.trace.configure(crate::trace::LogLevel::Trace)?;
    let runner = controller.broker.lock().await.checks();
    let finish_first_check = crate::checks::hold_verification(runner.clone())?;
    let finish_second_check = crate::checks::hold_verification(runner.clone())?;
    assert_eq!(
        runner
            .snapshot()?
            .history
            .iter()
            .filter(|run| run.state == crate::checks::CheckState::Running)
            .count(),
        2
    );
    let assert_user_draft_held = || -> Result<()> {
        let queue = controller.coordinator.submissions.snapshot()?;
        assert!(queue.suspended);
        let [draft] = queue.messages.as_slice() else {
            anyhow::bail!("the same user draft must stay paused during check delivery");
        };
        assert_eq!(draft.id, "held-follow-up");
        assert_eq!(draft.text, queued_text);
        assert_eq!(draft.delivery(), crate::input::InputDelivery::Queued);
        Ok(())
    };
    assert_user_draft_held()?;
    let control = controller
        .provider_handle()
        .mock_response_control()
        .context("mock control")?;
    let hold = control
        .dispatch(
            &session.id,
            MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            },
        )
        .await?;
    control
        .dispatch(
            &session.id,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: TestInputAcceptance::BeforeResponse,
                    steps: vec![
                        TestPromptStep::FileRead {
                            path: "check-output.txt".into(),
                        },
                        TestPromptStep::Message {
                            content: TestMessageContent::Commentary,
                            text: "Reviewing the check result.".into(),
                        },
                        TestPromptStep::Message {
                            content: TestMessageContent::Response,
                            text: "Checks passed.".into(),
                        },
                    ],
                    terminal: TestPromptTerminal::Completed,
                },
            },
        )
        .await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<_, anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    let inbox = &controller.observer.check_inbox;
    let rejected = async {
        loop {
            let changed = inbox.changed.notified();
            if let Some(message) = inbox.snapshot()?.messages.into_iter().find(|message| {
                matches!(
                    message.delivery(),
                    crate::input::InputDelivery::Failed | crate::input::InputDelivery::Unknown
                )
            }) {
                anyhow::bail!(
                    "recovered check result failed to dispatch: {:?} {:?}",
                    message.delivery(),
                    message.error()
                );
            }
            changed.await;
        }
    };
    let delivered = tokio::select! {
        result = control.dispatch(&session.id, MockResponseCommand::Wait {
            id: hold["id"].as_str().context("mock result hold")?.into(),
        }) => result,
        result = rejected => result,
    }?;
    assert!(delivered["prompt"].as_str().unwrap().contains("recovered"));
    assert_eq!(
        runner
            .snapshot()?
            .history
            .iter()
            .filter(|run| run.state == crate::checks::CheckState::Running)
            .count(),
        2
    );
    assert_user_draft_held()?;
    finish_first_check()?;
    finish_second_check()?;
    control
        .dispatch(
            &session.id,
            MockResponseCommand::Release {
                id: hold["id"].as_str().unwrap().into(),
            },
        )
        .await?;
    let execution = controller
        .coordinator
        .execution
        .clone()
        .acquire_owned()
        .await?;
    drop(execution);
    assert_user_draft_held()?;
    controller.finish_exchange_owner().await?;
    controller.trace.flush()?;
    let trace = std::fs::read_to_string(controller.trace.session_status(&session.id).path)?;
    assert!(!trace.contains("\"event\":\"exchange.restart.requested\""));
    let completed = crate::storage::HistoryReader::current(&controller.data_root)?
        .latest_exchange(&session.id)?
        .context("completed exchange")?;
    assert_eq!(completed.state(), crate::exchange::ExchangeState::Complete);
    assert_eq!(completed.turn.len(), 2);
    let projected = crate::buffer::projection::project(
        crate::buffer::projection::ProjectionSource::Exchange(&completed),
        &forge_buffer::width::WidthProfile::default(),
        100,
        false,
        &std::collections::HashMap::new(),
        &std::collections::HashMap::new(),
        &mut crate::buffer::identity::DisplayRegistry::default(),
    )?;
    let blocks = &projected.entry.block;
    let block_text = |block: &forge_buffer::block::BufferBlock| block.text.wire_rows().join("\n");
    let summary = blocks
        .iter()
        .find(|block| block.id.0 == "check-owner:summary")
        .context("activity summary")?;
    let activity_end = blocks
        .iter()
        .position(|block| block.id == summary.metadata.fold[0].end.block)
        .context("activity fold end")?;
    let has_initial_heading = blocks
        .iter()
        .any(|block| block_text(block).contains("Considering initial steps"));
    assert!(
        !has_initial_heading,
        "a delivered check result restarted the commentary grouping"
    );
    let commentary = blocks
        .iter()
        .position(|block| block_text(block).contains("Starting checks."))
        .context("initial commentary")?;
    let tools = blocks
        .iter()
        .map(|block| block.metadata.node.as_ref())
        .position(|node| node.is_some_and(|node| node.kind == NodeKind::ToolGroup))
        .context("tool group from the check continuation")?;
    let fold = blocks[commentary]
        .metadata
        .fold
        .first()
        .context("commentary fold")?;
    let commentary_end = blocks
        .iter()
        .position(|block| block.id == fold.end.block)
        .context("commentary fold end")?;
    assert!(
        (commentary + 1..=commentary_end).contains(&tools),
        "the tool should be grouped under the commentary preceding the check result"
    );
    for text in [
        "Checks are pending.",
        "Reviewing the check result.",
        "Checks passed.",
    ] {
        let position = blocks
            .iter()
            .position(|block| block_text(block).contains(text))
            .with_context(|| format!("missing rendered message: {text}"))?;
        if text == "Checks passed." {
            assert!(
                position > activity_end,
                "final response belongs outside the activity fold"
            );
        } else {
            assert!(
                position <= activity_end,
                "continued activity escaped the Thought fold: {text}"
            );
            assert_eq!(blocks[position].metadata.layout.as_ref().unwrap().indent, 4);
        }
    }
    drop(sink);
    drop(controller);
    reader.abort();
    Ok(())
}

/// Collect a naturally completed native turn, then reconcile a late check result.
///
/// The indexed exchange is already closed, so the result cannot revive it. Legacy history
/// retains its continuation and the collected engine must accept that prepared submission.
#[tokio::test]
async fn check_result_continues_an_exchange_collected_after_its_turn_completed() -> Result<()> {
    use crate::provider::ScopeOwner;
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestInputAcceptance, TestMessageContent, TestPromptScript, TestPromptStep,
        TestPromptTerminal,
    };
    let completed_script = |text: &str| MockResponseCommand::Script {
        script: TestPromptScript {
            acceptance: TestInputAcceptance::BeforeResponse,
            steps: vec![TestPromptStep::Message {
                content: TestMessageContent::Response,
                text: text.into(),
            }],
            terminal: TestPromptTerminal::Completed,
        },
    };
    let root = tempfile::tempdir()?;
    let controller = receipt_test_controller(root.path()).await?;
    let session = controller.observer.session_id().to_owned();
    let control = controller
        .provider_handle()
        .mock_response_control()
        .context("mock control")?;
    control
        .dispatch(&session, completed_script("Started the check."))
        .await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<_, anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    queued_offer_input(&controller, "user", "Start the check", None)?;
    let submissions = &controller.coordinator.submissions;
    loop {
        let changed = submissions.changed.notified();
        if submissions.snapshot()?.messages.is_empty() {
            break;
        }
        changed.await;
    }
    let started = crate::storage::HistoryReader::current(&controller.data_root)?
        .latest_exchange(&session)?
        .context("started exchange")?;
    assert_eq!(started.state(), crate::exchange::ExchangeState::Complete);
    // The interrupt pinned the finalizing turn and collects its exchange, as
    // `transition::collect_resources` does for the scope it captured.
    let scope = started
        .turn
        .last()
        .context("started turn")?
        .provider()
        .scope
        .clone();
    let engine = controller
        .broker
        .lock()
        .await
        .execution_registry()
        .existing_owner(&scope.owner())?
        .context("root execution owner")?;
    engine.cancel_exchange(scope).await?;
    control
        .dispatch(&session, completed_script("Reviewed the check result."))
        .await?;
    let inbox = &controller.observer.check_inbox;
    submit_check_result(&controller, &started.id, "interrupted-run")?;
    controller.exchange_owner.input_ready(sink.clone()).await?;
    loop {
        let changed = inbox.changed.notified();
        // The result leaves the inbox once its turn settles; a failed turn leaves it failed.
        if inbox.snapshot()?.messages.iter().all(|message| {
            matches!(
                message.delivery(),
                crate::input::InputDelivery::Failed | crate::input::InputDelivery::Unknown
            )
        }) {
            break;
        }
        changed.await;
    }
    let remaining = inbox.snapshot()?.messages;
    assert!(
        remaining.is_empty(),
        "check result did not settle: {:?}",
        remaining
            .iter()
            .map(|message| (message.delivery(), message.error()))
            .collect::<Vec<_>>()
    );
    let continued = crate::storage::HistoryReader::current(&controller.data_root)?
        .load_exchange(&started.id)?
        .context("continued exchange")?;
    assert_eq!(
        continued.state(),
        crate::exchange::ExchangeState::Complete,
        "check result continuation failed: {:?}",
        continued.finalization_error
    );
    if crate::storage::database::EVENT_HISTORY_ACTIVE {
        assert_eq!(
            continued.turn.len(),
            1,
            "late check result revived a closed exchange"
        );
        controller.finish_exchange_owner().await?;
        drop(sink);
        drop(controller);
        reader.abort();
        return Ok(());
    }
    assert_eq!(continued.turn.len(), 2, "check result never reached a turn");
    assert!(
        matches!(
            continued.turn[1].state(),
            crate::turn::TurnState::Finished {
                outcome: crate::turn::TurnOutcome::Completed { .. }
            }
        ),
        "check result turn ended as {:?}",
        continued.turn[1].state()
    );
    let cancelled_report = controller
        .publications
        .after(None, std::num::NonZeroU16::new(u16::MAX).unwrap())?
        .into_iter()
        .find(|publication| {
            publication
                .event()
                .payload
                .to_string()
                .contains("provider execution cancelled")
        });
    assert!(
        cancelled_report.is_none(),
        "the continuation reported a cancellation: {:?}",
        cancelled_report.map(|publication| publication.event().clone())
    );
    controller.finish_exchange_owner().await?;
    drop(sink);
    drop(controller);
    reader.abort();
    Ok(())
}

/// Seed collected check evidence and its admission receipt without running a command.
fn seed_completed_check(
    root: &std::path::Path,
    session: &str,
    scope: &crate::provider::InvocationScope,
    id: &str,
) -> Result<()> {
    let record = root.join(id);
    std::fs::create_dir_all(&record)?;
    let run = completed_check_fixture(session, id)?;
    std::fs::write(
        record.join("record.json"),
        serde_json::to_vec(&json!({
            "version":crate::storage::state::VERSION,"run":run
        }))?,
    )?;
    let receipts = root.join("owner-receipts");
    std::fs::create_dir_all(&receipts)?;
    std::fs::write(
        receipts.join(format!("{id}.json")),
        serde_json::to_vec(&json!({
            "scope":scope,"call_id":id,"request":crate::checks::RunRequest::default(),
            "run_id":id,"state":"admitted"
        }))?,
    )?;
    Ok(())
}

fn completed_check_fixture(session: &str, id: &str) -> Result<crate::checks::CheckRun> {
    Ok(serde_json::from_value(json!({
        "id":id,"owner":{"kind":"session","session_id":session},"revision":0,
        "shell":"system","executable":null,"workspace":".","environment_digest":"fixture",
        "started_at_ms":1,"completed_at_ms":2,"state":"passed",
        "progress":crate::plan::execution::SemanticProgress::default(),"workspace_identity":null,"workspace_digest":{},
        "commands":[]
    }))?)
}

/// Reopen the same mock session so the real owner recovers its persisted check result.
async fn receipt_test_controller_with_session(
    root: &std::path::Path,
    session: &str,
) -> Result<Arc<SessionController>> {
    SessionController::new(HarnessBroker::initialize(serde_json::from_value(json!({
        "workspace":root,"data_root":root.join("data"),"client_id":"check-results","session_id":session,
        "provider":{"kind":"mock","command":[]},
    }))?)?).await
}

/// Committing an answer must retain it even without an editor or a free dispatch lane.
#[tokio::test]
async fn question_outbox_retains_headless_answers_while_dispatch_is_blocked() -> Result<()> {
    let root = tempfile::tempdir()?;
    let controller = receipt_test_controller(root.path()).await?;
    let mut store = SqliteStore::open(&controller.data_root)?;
    if store.uses_event_history() {
        let session = controller.broker.lock().await.snapshot()?.session;
        let mut exchange = crate::storage::test::running_exchange("question-exchange");
        exchange.session_id = session.id;
        exchange.agent_id = session.primary_agent_id;
        store.save_event_exchange_opening(&exchange)?;
        exchange.finish(crate::exchange::ExchangeOutcome::Complete, 100)?;
        store.save_event_exchange_close(&exchange)?;
    }
    drop(store);
    let execution = controller.coordinator.execution.acquire().await?;
    let control = controller.coordinator.control.acquire().await?;
    let broker = controller.broker.lock().await;
    let questions = controller.questions.ask(
        "headless-question",
        "question-exchange",
        crate::question::QuestionOrigin::Discussion(None),
        vec![crate::question::QuestionDraft {
            header: "Scope".into(),
            question: "Which scope?".into(),
            requirement: crate::question::QuestionRequirement::Optional,
            options: Vec::new(),
        }],
    )?;
    controller
        .questions
        .apply(crate::question::QuestionCommand {
            operation_id: "headless-answer".into(),
            question_id: questions[0].clone(),
            revision: 1,
            action: crate::question::QuestionAction::Answer {
                answer: crate::question::QuestionAnswer::Other {
                    text: "Workspace".into(),
                },
            },
        })?;
    let message = controller.questions.outbox()?[0].clone();
    controller.exchange_owner.reconcile_questions(None).await?;
    let queued = controller.coordinator.submissions.snapshot()?;
    assert!(queued.messages.is_empty());
    let retained = controller.questions.outbox()?;
    assert_eq!(retained.len(), 1);
    assert_eq!(retained[0].id, message.id);
    assert_eq!(retained[0].question_id, questions[0]);
    assert_eq!(retained[0].reply, message.reply);
    assert!(controller.coordinator.execution.try_acquire().is_err());
    assert!(
        controller
            .coordinator
            .control
            .clone()
            .try_acquire_owned()
            .is_err()
    );
    drop(broker);
    drop(control);
    drop(execution);
    controller.finish_exchange_owner().await?;
    Ok(())
}

/// Policy updates neither wait for native lanes nor let a replay overwrite a later committed policy.
#[tokio::test]
async fn task_policy_commits_with_control_and_execution_held_without_replaying_later_policy()
-> Result<()> {
    use crate::exchange::command::{
        Command, CommandId, CommandOutcome, CommandRequest, InputControl, PlanAcceptancePolicy,
        TaskCommand, TaskCommandOutcome, TaskSelection,
    };
    let root = tempfile::tempdir()?;
    let controller = receipt_test_controller(root.path()).await?;
    let plan: crate::plan::PlanRecord = serde_json::from_value(json!({
        "id":"owned-policy-plan","session_id":controller.observer.session_id(),"request":"Plan a change",
        "state":"configuring_checks","working_path":"working.json","model_revision":0,"user_revision":0,"created_at_ms":1,"updated_at_ms":1,
    }))?;
    let task = controller
        .task_controller
        .change(
            &mut SqliteStore::open(&controller.data_root)?,
            None,
            crate::task::TaskChange::Install(Box::new(crate::task::Task::plan(plan, 1)?)),
            1,
        )?
        .unwrap();
    let execution = controller.coordinator.execution.acquire().await?;
    let control = controller
        .coordinator
        .control
        .clone()
        .acquire_owned()
        .await?;
    let (sink, _output) = forge_protocol::outbound::channel();
    let request = CommandRequest {
        id: CommandId::new("accept-policy-on")?,
        command: Command::Task(TaskCommand::SetAutoAccept(PlanAcceptancePolicy {
            target: TaskSelection::capture(&task),
            enabled: true,
        })),
        input_control: InputControl::AtExecution,
    };
    let committed = controller
        .exchange_owner
        .execute_identified(request.clone(), sink.clone())
        .await?;
    assert!(matches!(
        committed.outcome,
        CommandOutcome::Task(TaskCommandOutcome::AutoAcceptChanged { enabled: true, .. })
    ));
    controller
        .exchange_owner
        .execute_command(Command::Task(TaskCommand::SetAutoAccept(
            PlanAcceptancePolicy {
                target: TaskSelection::capture(&task),
                enabled: false,
            },
        )))
        .await?;
    let replay = controller
        .exchange_owner
        .execute_identified(request, sink)
        .await?;
    assert_eq!(replay.sequence, committed.sequence);
    assert!(
        !controller
            .task_controller
            .current()?
            .unwrap()
            .auto_accept_plan
    );
    assert_eq!(
        controller.task_controller.current()?.unwrap().revision,
        task.revision
    );
    assert_eq!(controller.coordinator.control.available_permits(), 0);
    assert_eq!(controller.coordinator.execution.available_permits(), 0);
    drop(control);
    drop(execution);
    controller.finish_exchange_owner().await?;
    Ok(())
}

/// Readiness selects current input, bypasses queued drafts, and retains sends after a waiter drops.
#[tokio::test]
async fn input_readiness_owns_steering_burst_without_waiting_for_acknowledgments() -> Result<()> {
    let root = tempfile::tempdir()?;
    let controller = receipt_test_controller(root.path()).await?;
    controller.coordinator.submissions.apply(serde_json::from_value(json!({
        "id":"submit-draft","action":{"kind":"submit","message":{"id":"draft","text":"Wait for a new turn","intent":"queue"}},
    }))?)?;
    queued_offer_input(&controller, "first", "First immediate input", None)?;
    queued_offer_input(&controller, "second", "Second immediate input", None)?;
    let execution = controller.coordinator.execution.acquire().await?;
    let mut steering = SteeringReceiptFixture::start(&controller).await?;
    let (sink, _output) = forge_protocol::outbound::channel();
    let mut readiness = Box::pin(controller.exchange_owner.input_ready(sink.clone()));
    assert!(futures_util::poll!(readiness.as_mut()).is_pending());
    drop(readiness);
    let first = steering
        .active
        .receive()
        .await
        .context("dropped readiness waiter cancelled its admitted send")?;
    assert_eq!(first.text, "First immediate input");
    let first_receipt = first
        .submission
        .as_ref()
        .context("first input has no receipt")?
        .clone();
    async {
        loop {
            let changed = controller.coordinator.submissions.changed.notified();
            match controller.exchange_owner.input_ready(sink.clone()).await? {
                crate::exchange::InputReadiness::Started => return Ok::<(), anyhow::Error>(()),
                crate::exchange::InputReadiness::Waiting => changed.await,
                crate::exchange::InputReadiness::WaitExecution => {
                    anyhow::bail!("second immediate input waited for native acknowledgment")
                }
            }
        }
    }
    .await?;
    let second = steering
        .active
        .receive()
        .await
        .context("second immediate input was not handed off")?;
    assert_eq!(second.text, "Second immediate input");
    let second_receipt = second
        .submission
        .as_ref()
        .context("second input has no receipt")?
        .clone();
    assert_eq!(
        first_receipt.record()?.delivery,
        crate::provider::submission::SubmissionState::Prepared
    );
    assert_ne!(first_receipt.receipt_id(), second_receipt.receipt_id());
    steering.accept(&controller, &second_receipt).await?;
    steering.complete(&controller, second).await?;
    steering.accept(&controller, &first_receipt).await?;
    steering.complete(&controller, first).await?;
    async {
        loop {
            let changed = controller.coordinator.submissions.changed.notified();
            let queue = controller.coordinator.submissions.snapshot()?;
            if queue.messages.len() == 1 {
                assert_eq!(queue.messages[0].id, "draft");
                assert_eq!(
                    queue.messages[0].delivery(),
                    crate::input::InputDelivery::Queued
                );
                return Ok::<(), anyhow::Error>(());
            }
            changed.await;
        }
    }
    .await?;
    steering.finish_turn(&controller)?;
    drop(steering);
    drop(execution);
    controller.finish_exchange_owner().await?;
    let registry = controller.broker.lock().await.execution_registry();
    registry.close().await?;
    Ok(())
}

/// Steering remains owner-controlled after its offer waiter drops, and handoff precedes acknowledgment.
#[tokio::test]
async fn steering_owner_retains_dropped_offer_and_settles_receipt_after_handoff() -> Result<()> {
    #[derive(Debug)]
    enum ControlChange {
        Unchanged,
        Cancellation,
    }
    for change in [ControlChange::Unchanged, ControlChange::Cancellation] {
        let root = tempfile::tempdir()?;
        let controller = receipt_test_controller(root.path()).await?;
        let input_id = "owned-steering";
        let input = queued_offer_input(&controller, input_id, "Keep the captured target", None)?;
        let execution = controller.coordinator.execution.acquire().await?;
        let mut steering = SteeringReceiptFixture::start(&controller).await?;
        let ordering = Arc::new(tokio::sync::Semaphore::new(1));
        let control = controller
            .coordinator
            .control
            .clone()
            .acquire_owned()
            .await?;
        let order = ordering.clone().acquire_owned().await?;
        let (sink, mut output) = forge_protocol::outbound::channel();
        let mut offered = Box::pin(controller.exchange_owner.offer_steering(
            crate::exchange::SteeringDeliveryOffer {
                direct: None,
                input,
                control,
                order,
            },
            sink.clone(),
        ));
        assert!(futures_util::poll!(offered.as_mut()).is_pending());
        drop(offered);
        let command = steering
            .active
            .receive()
            .await
            .context("owned steering was not delivered")?;
        let receipt = command
            .submission
            .as_ref()
            .context("steering has no durable receipt")?
            .clone();
        assert_eq!(
            receipt.record()?.input_message_id.as_deref(),
            Some(input_id)
        );
        let handoff = ordering.clone().acquire_owned().await?;
        assert_eq!(
            receipt.record()?.delivery,
            crate::provider::submission::SubmissionState::Prepared
        );
        drop(handoff);
        steering.accept(&controller, &receipt).await?;
        async {
            loop {
                let changed = controller.coordinator.submissions.changed.notified();
                if controller
                    .coordinator
                    .submissions
                    .snapshot()?
                    .messages
                    .iter()
                    .any(|message| {
                        message.id == input_id
                            && message.delivery() == crate::input::InputDelivery::Accepted
                    })
                {
                    return Ok::<(), anyhow::Error>(());
                }
                changed.await;
            }
        }
        .await?;
        // The original receipt remains observable after dispatch authority changes.
        match change {
            ControlChange::Unchanged => {}
            ControlChange::Cancellation => controller.cancellation.request_native_cancel(),
        }
        steering.complete(&controller, command).await?;
        async {
            loop {
                let changed = controller.coordinator.submissions.changed.notified();
                let snapshot = controller.coordinator.submissions.snapshot()?;
                assert!(
                    snapshot
                        .messages
                        .iter()
                        .all(|message| message.delivery() != crate::input::InputDelivery::Failed),
                    "accepted receipt completion failed its input"
                );
                if snapshot.messages.is_empty() {
                    return Ok::<(), anyhow::Error>(());
                }
                changed.await;
            }
        }
        .await?;
        controller.cancellation.arm();

        // Reuse the same captured lane after receipt settlement, rather than recovering a fenced owner.
        let input = queued_offer_input(
            &controller,
            "reused-steering",
            "Use the same owner again",
            None,
        )?;
        assert!(
            controller
                .exchange_owner
                .offer_steering(
                    crate::exchange::SteeringDeliveryOffer {
                        direct: None,
                        input,
                        control: controller
                            .coordinator
                            .control
                            .clone()
                            .acquire_owned()
                            .await?,
                        order: ordering.clone().acquire_owned().await?,
                    },
                    sink.clone()
                )
                .await?
        );
        let reused = steering
            .active
            .receive()
            .await
            .context("receipt settlement fenced subsequent steering")?;
        let reused_receipt = reused
            .submission
            .as_ref()
            .context("reused steering has no receipt")?
            .clone();
        steering.accept(&controller, &reused_receipt).await?;
        controller
            .exchange_owner
            .observe_input_receipt(
                crate::exchange::InputReceiptFact::Acceptance {
                    submission: reused_receipt.receipt_id().clone(),
                },
                None,
            )
            .await?;
        steering.complete(&controller, reused).await?;
        async {
            loop {
                let changed = controller.coordinator.submissions.changed.notified();
                let snapshot = controller.coordinator.submissions.snapshot()?;
                assert!(
                    snapshot
                        .messages
                        .iter()
                        .all(|message| message.delivery() != crate::input::InputDelivery::Failed)
                );
                if snapshot.messages.is_empty() {
                    return Ok::<(), anyhow::Error>(());
                }
                changed.await;
            }
        }
        .await?;
        controller
            .exchange_owner
            .command_status(crate::exchange::command::CommandId::new(
                "settled-receipt-barrier",
            )?)
            .await?;
        while let Ok(frame) = output.try_recv() {
            if let forge_protocol::message::Message::Event(event) =
                serde_json::from_slice(frame.bytes())?
            {
                assert!(
                    !(event.event == "provider_event" && event.payload["kind"] == "error"),
                    "successful receipt completion published failure: {:?}",
                    event.payload
                );
            }
        }
        let exchanges = SqliteStore::read_only(&controller.data_root)?
            .list_exchange(controller.observer.session_id())?;
        let original = steering
            .observation
            .as_ref()
            .map(|(scope, _)| scope.exchange_id.as_str());
        assert_eq!(
            exchanges
                .iter()
                .map(|exchange| exchange.id.as_str())
                .collect::<Vec<_>>(),
            original.into_iter().collect::<Vec<_>>(),
            "steering must not manufacture a new foreground exchange"
        );
        steering.finish_turn(&controller)?;
        drop(steering);
        drop(execution);
        controller.finish_exchange_owner().await?;
        let registry = controller.broker.lock().await.execution_registry();
        registry.close().await?;
    }
    Ok(())
}

struct SteeringReceiptFixture {
    active: crate::provider::ActiveSteering,
    observation: Option<(
        crate::provider::InvocationScope,
        crate::provider::events::HarnessEventStream,
    )>,
}

impl SteeringReceiptFixture {
    async fn start(controller: &SessionController) -> Result<Self> {
        let mut store = SqliteStore::open(&controller.data_root)?;
        let (sender, observation) = if store.uses_event_history() {
            let session = controller.observer.session_id();
            let mut exchange = crate::storage::test::running_exchange("steering-owner");
            exchange.session_id = session.to_owned();
            exchange.agent_id = crate::session::HarnessSession::primary_agent_id(session);
            let scope = seed_indexed_steering_turn(&mut store, &mut exchange)?;
            let (sender, stream) = crate::provider::events::channel(scope.clone());
            (Some(sender), Some((scope, stream)))
        } else {
            (None, None)
        };
        Ok(Self {
            active: controller.parent_input.activate(sender)?,
            observation,
        })
    }

    async fn accept(
        &self,
        controller: &SessionController,
        receipt: &Arc<crate::provider::submission::Submission>,
    ) -> Result<()> {
        if let Some((scope, _)) = &self.observation {
            let attempt = receipt.record()?.attempt_id;
            receipt.bind_steering_scope(attempt.clone(), scope.clone())?;
            SqliteStore::persist_provider_steering_claim(
                &controller.data_root,
                scope.clone(),
                receipt.clone(),
                attempt,
            )
            .await?;
        }
        receipt.sending(None)?;
        receipt.accepted(None)?;
        Ok(())
    }

    async fn complete(
        &mut self,
        controller: &SessionController,
        command: crate::provider::SteerCommand,
    ) -> Result<()> {
        command.complete(Ok(())).await;
        if let Some((_, stream)) = &mut self.observation {
            controller
                .observer
                .session_events()
                .push_observation(stream.try_recv()?)?;
            controller
                .exchange_owner
                .observe_provider_retained(None)
                .await?;
        }
        Ok(())
    }

    /// Give the synthetic native turn its terminal before owner shutdown begins.
    fn finish_turn(&self, controller: &SessionController) -> Result<()> {
        let Some((scope, _)) = &self.observation else {
            return Ok(());
        };
        let mut store = SqliteStore::open(&controller.data_root)?;
        let mut exchange = store
            .load_exchange(scope.exchange_id.as_str())?
            .context("the fixture steering exchange disappeared")?;
        let address = exchange
            .turn
            .last()
            .context("the fixture steering turn disappeared")?
            .provider()
            .clone();
        assert_eq!(&address.scope, scope);
        let now_ms = crate::provider::retry::now_ms();
        let result = forge_provider_api::TurnResult::new(
            crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            now_ms,
            None,
            Vec::new(),
            Vec::new(),
            None,
        )?;
        let receipt = crate::provider::test_support::completed_turn(scope.clone(), result)?;
        let terminal = exchange
            .prepare_terminal_turn(&address, &receipt, now_ms)?
            .context("the fixture steering turn has no terminal evidence")?;
        store.save_terminal_turn(&exchange, &terminal)?;
        exchange.apply_terminal_turn(&terminal);
        exchange.finish(crate::exchange::ExchangeOutcome::Complete, now_ms)?;
        store.save_event_exchange_close(&exchange)?;
        assert_eq!(
            store
                .load_exchange(&exchange.id)?
                .context("the fixture steering close disappeared")?
                .state(),
            crate::exchange::ExchangeState::Complete,
        );
        Ok(())
    }
}

/// Recover acceptance committed after the old owner stopped without replaying the stored prompt.
#[tokio::test]
async fn owner_recovers_stored_acceptance_without_dispatching_input() -> Result<()> {
    if crate::storage::database::EVENT_HISTORY_ACTIVE {
        return recover_indexed_acceptance_without_redelivery().await;
    }
    let root = tempfile::tempdir()?;
    let controller = receipt_test_controller(root.path()).await?;
    let session = controller.observer.session_id().to_owned();
    let (_, submission) =
        registered_receipt(&controller, "recover", crate::input::InputPurpose::User).await?;
    controller.finish_exchange_owner().await?;
    submission.sending(None)?;
    submission.accepted(None)?;
    drop(submission);
    drop(controller);
    let controller =
        SessionController::new(HarnessBroker::initialize(serde_json::from_value(json!({
            "workspace":root.path(),"data_root":root.path().join("data"),
            "session_id":session,"client_id":"receipt-recovery",
            "provider":{"kind":"mock","command":[]},
        }))?)?)
        .await?;
    controller
        .exchange_owner
        .command_status(crate::exchange::command::CommandId::new(
            "receipt-recovery-barrier",
        )?)
        .await?;
    let input = controller.coordinator.submissions.snapshot()?;
    assert!(input.suspended);
    assert!(input.messages.is_empty());
    assert!(
        SqliteStore::read_only(&controller.data_root)?
            .latest_exchange(&session)?
            .is_none()
    );
    controller.finish_exchange_owner().await?;
    Ok(())
}

async fn recover_indexed_acceptance_without_redelivery() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use crate::provider::submission::SubmissionState;
    use forge_provider_api::testing::{
        TestHoldId, TestInputAcceptance, TestPromptScript, TestPromptStep, TestPromptTerminal,
    };

    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let controller = receipt_test_controller(root.path()).await?;
    let session = controller.observer.session_id().to_owned();
    let mock = controller
        .provider_handle()
        .mock_response_control()
        .context("mock control")?;
    let hold = TestHoldId::new("before-acceptance")?;
    mock.dispatch(
        &session,
        MockResponseCommand::Script {
            script: TestPromptScript {
                acceptance: TestInputAcceptance::AfterResponse,
                steps: vec![TestPromptStep::Barrier { id: hold.clone() }],
                terminal: TestPromptTerminal::Completed,
            },
        },
    )
    .await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<(), anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    queued_offer_input(&controller, "recover", "Owned receipt", None)?;
    mock.dispatch(
        &session,
        MockResponseCommand::Wait {
            id: hold.as_str().into(),
        },
    )
    .await?;

    let history = crate::storage::test::raw_connection(&controller.data_root)?;
    let (state, exchange, turn, receipt): (String, String, String, String) = history.query_row(
        "SELECT prompt.state, event.exchange_id, event.turn_id,
                json_extract(prompt.submission, '$.delivery.receipt')
         FROM prompt JOIN session_event AS event ON event.session_id=prompt.session_id
           AND event.exchange_id=prompt.exchange_id AND event.kind='turn_requested'
         WHERE prompt.session_id=?1 AND prompt.id='recover'
         ORDER BY event.event_id LIMIT 1",
        [&session],
        |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?, row.get(3)?)),
    )?;
    assert_eq!(state, "sending");
    let submission = controller.submission_store.submission(&receipt)?;
    assert!(matches!(
        submission.record()?.delivery,
        SubmissionState::Sending { .. }
    ));
    while !history.query_row(
        "SELECT EXISTS(SELECT 1 FROM session_event WHERE session_id=?1 AND exchange_id=?2
         AND turn_id=?3 AND kind='turn_timing' AND json_extract(details, '$.native_started_at_ms') IS NOT NULL)",
        [&session, &exchange, &turn],
        |row| row.get::<_, bool>(0),
    )? {
        tokio::task::yield_now().await;
    }

    // The provider writes its own receipt independently of the broker. Stop the old owner
    // while it is excluded from applying that acceptance to the indexed prompt.
    let mut broker = controller.broker.lock().await;
    let mut acceptance = submission.acceptance();
    mock.dispatch(
        &session,
        MockResponseCommand::Release {
            id: hold.as_str().into(),
        },
    )
    .await?;
    acceptance.wait_for(|accepted| *accepted).await?;
    assert!(matches!(
        submission.record()?.delivery,
        SubmissionState::Accepted { .. }
    ));
    let prompt_state = || {
        history.query_row(
            "SELECT state FROM prompt WHERE session_id=?1 AND id='recover'",
            [&session],
            |row| row.get::<_, String>(0),
        )
    };
    assert_eq!(prompt_state()?, "sending");
    controller.input_stopping.store(true, Ordering::Release);
    controller.coordinator.submissions.changed.notify_one();
    let owner = controller
        .exchange_task
        .lock()
        .await
        .take()
        .context("missing owner task")?;
    owner.abort();
    assert!(owner.await.is_err_and(|error| error.is_cancelled()));
    let execution = broker.execution_registry();
    drop(broker);
    controller
        .stop_session_tasks("after losing the acceptance owner")
        .await?;
    execution.close().await?;
    assert_eq!(prompt_state()?, "sending");
    drop(submission);
    drop(controller);
    reader.abort();

    let reopened = receipt_test_controller_with_session(root.path(), &session).await?;
    assert!(
        reopened
            .coordinator
            .submissions
            .snapshot()?
            .messages
            .is_empty()
    );
    assert_eq!(prompt_state()?, "accepted");
    let exchanges = SqliteStore::read_only(&reopened.data_root)?.list_exchange(&session)?;
    let [recovered] = exchanges.as_slice() else {
        anyhow::bail!("acceptance recovery changed the exchange count");
    };
    assert_eq!(recovered.id, exchange);
    assert_eq!(recovered.prompt, "Owned receipt");
    assert_eq!(recovered.turn.len(), 1);
    assert_eq!(recovered.turn[0].provider().scope.turn_id.as_str(), turn);
    reopened.finish_exchange_owner().await?;
    Ok(())
}

/// Recover the original text when native acceptance outlives its transcript append.
#[tokio::test]
async fn accepted_steering_reopens_in_its_exchange_without_replay() -> Result<()> {
    use crate::input::{InputDelivery, InputRoute};
    let root = tempfile::tempdir()?;
    let controller = receipt_test_controller(root.path()).await?;
    let session = controller.broker.lock().await.snapshot()?.session;
    let mut exchange = crate::storage::test::running_exchange("steering-owner");
    exchange.session_id = session.id.clone();
    exchange.agent_id = session.primary_agent_id;
    let mut store = SqliteStore::open(&controller.data_root)?;
    let indexed = store.uses_event_history();
    let (input, submission, indexed_scope) = if indexed {
        let (input, submission, scope) =
            prepare_indexed_accepted_steer(&controller, &mut store, &mut exchange).await?;
        (input, submission, Some(scope))
    } else {
        let scope = crate::provider::InvocationScope::new(
            crate::provider::ThreadOwner::root(&session.id),
            exchange.id.clone(),
        );
        exchange.finish(crate::exchange::ExchangeOutcome::Complete, 100)?;
        store.save_exchange(&exchange)?;
        let (input, submission) = registered_receipt_on_route(
            &controller,
            "accepted-steer",
            crate::input::InputPurpose::User,
            InputRoute::Steering,
        )
        .await?;
        submission.bind_steering_scope(submission.record()?.attempt_id, scope)?;
        (input.id, submission, None)
    };
    submission.sending(None)?;
    submission.accepted(None)?;
    let receipt = submission.receipt_id().clone();
    if !indexed {
        controller
            .exchange_owner
            .observe_input_receipt(
                crate::exchange::InputReceiptFact::Settled {
                    submission: receipt.clone(),
                    result: crate::exchange::InputExecutionResult::Completed,
                    activity: crate::exchange::InputDispatchActivity::Active,
                },
                None,
            )
            .await?;
        assert_eq!(
            controller.coordinator.submissions.snapshot()?.messages[0].delivery(),
            InputDelivery::Accepted,
            "settlement dropped the only copy before the transcript append"
        );
        controller.finish_exchange_owner().await?;
    } else {
        // Lose the old owner before it can observe the receipt or collect the seeded turn.
        controller.input_stopping.store(true, Ordering::Release);
        controller.coordinator.submissions.changed.notify_one();
        let owner = controller
            .exchange_task
            .lock()
            .await
            .take()
            .context("steering exchange owner")?;
        owner.abort();
        assert!(owner.await.is_err_and(|error| error.is_cancelled()));
        controller
            .stop_session_tasks("after losing the steering receipt owner")
            .await?;
        let connection = crate::storage::test::raw_connection(&controller.data_root)?;
        let state: String = connection.query_row(
            "SELECT state FROM prompt WHERE session_id = ?1 AND id = ?2",
            (&session.id, input.as_str()),
            |row| row.get(0),
        )?;
        assert_eq!(
            state, "sending",
            "the indexed append must remain pending until reopen"
        );
        let retained = store
            .load_exchange(&exchange.id)?
            .context("original steering exchange")?;
        assert!(retained.input_node(input.as_str()).is_none());
    }
    drop(submission);
    drop(controller);
    drop(store);

    for _ in 0..2 {
        let reopened = receipt_test_controller_with_session(root.path(), &session.id).await?;
        let history = SqliteStore::read_only(&reopened.data_root)?.list_exchange(&session.id)?;
        assert_eq!(
            history.len(),
            1,
            "acceptance was replayed as a new exchange"
        );
        assert_eq!(history[0].id, exchange.id);
        if let Some(scope) = &indexed_scope {
            let [turn] = history[0].turn.as_slice() else {
                anyhow::bail!("recovering the steer must keep its one original turn");
            };
            assert_eq!(&turn.provider().scope, scope);
        }
        let prompts: Vec<_> = history[0]
            .node_list
            .iter()
            .filter_map(|node| match node {
                crate::exchange::ExchangeNode::ExchangeInput { prompt }
                    if prompt.submission_id.as_ref() == Some(&receipt) =>
                {
                    Some(prompt)
                }
                _ => None,
            })
            .collect();
        let [prompt] = prompts.as_slice() else {
            anyhow::bail!("the original exchange must show the accepted steer once");
        };
        assert_eq!(prompt.id, input.as_str());
        assert_eq!(prompt.text, "Owned receipt");
        assert_eq!(
            prompt.consumption,
            crate::exchange::InputConsumption::Unconfirmed
        );
        assert!(
            reopened
                .coordinator
                .submissions
                .snapshot()?
                .messages
                .is_empty()
        );
        reopened.finish_exchange_owner().await?;
    }
    Ok(())
}

/// Bind a claimed prompt to the original native turn without registering an acceptance observer.
async fn prepare_indexed_accepted_steer(
    controller: &SessionController,
    store: &mut SqliteStore,
    exchange: &mut crate::exchange::Exchange,
) -> Result<(
    crate::exchange::command::InputId,
    Arc<crate::provider::submission::Submission>,
    crate::provider::InvocationScope,
)> {
    use crate::input::{InputDelivery, InputRoute};
    use crate::provider::submission::SubmissionOrigin;
    let scope = seed_indexed_steering_turn(store, exchange)?;
    let input = queued_offer_input(controller, "accepted-steer", "Owned receipt", None)?;
    let queue = &controller.coordinator.submissions;
    let message = queue
        .claim(input.id.as_str(), input.revision, InputRoute::Steering)?
        .context("claimed steering input")?
        .message;
    let request = controller.broker.lock().await.input_submission_request(
        crate::provider::ProviderInput::from_message(&message),
        crate::provider::PromptMode::Chat,
    )?;
    let submission = controller.submission_store.prepare_input_request(
        &request,
        controller.provider_handle().descriptor().kind.clone(),
        SubmissionOrigin::QueuedInput(input.id.clone()),
    )?;
    queue.delivery(
        input.id.as_str(),
        Some(InputDelivery::Delivering),
        Some(submission.id().into()),
        None,
    )?;
    let attempt = submission.record()?.attempt_id;
    submission.bind_steering_scope(attempt.clone(), scope.clone())?;
    SqliteStore::persist_provider_steering_claim(
        &controller.data_root,
        scope.clone(),
        submission.clone(),
        attempt,
    )
    .await?;
    Ok((input.id, submission, scope))
}

fn seed_indexed_steering_turn(
    store: &mut SqliteStore,
    exchange: &mut crate::exchange::Exchange,
) -> Result<crate::provider::InvocationScope> {
    store.save_event_exchange_opening(exchange)?;
    let address = crate::turn::test_support::address(exchange, "original-turn");
    retain_fixture_native_turn_start(store, exchange, &address, 30)?;
    Ok(address.scope)
}

fn retain_fixture_native_turn_start(
    store: &mut SqliteStore,
    exchange: &mut crate::exchange::Exchange,
    address: &crate::provider::TurnAddress,
    at: i64,
) -> Result<()> {
    use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};

    let scope = address.scope.clone();
    crate::storage::test::seed_event_turn_request(store, &scope, at - 1)?;
    let event = ProviderEvent::Turn {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        event: TurnEvent::Started(TurnStarted::new(at)),
    };
    let start = exchange
        .observe_provider_evidence(&scope.into(), &event, at, Vec::new())?
        .turn_start
        .context("fixture native turn start")?;
    assert!(store.save_native_turn_start(exchange, &start)?);
    Ok(())
}

/// Close the exchange owner while it waits for catalog evidence for an unapplied queued choice.
#[tokio::test]
async fn closing_owner_keeps_queued_settings_after_catalog_returns() -> Result<()> {
    use crate::input::InputDelivery;
    let root = tempfile::tempdir()?;
    let descriptor = forge_providers::registry::descriptor(
        &forge_providers::registry::nonselectable_id().context("fixture provider missing")?,
    )
    .context("fixture descriptor missing")?;
    let queried = Arc::new(tokio::sync::Notify::new());
    let release = Arc::new(tokio::sync::Notify::new());
    let native = crate::provider::test_support::EventFixtureProvider::new(
        descriptor,
        |_request, _sink, _start, _cancelled| async {
            Err(crate::provider::ProviderError::Cancelled)
        },
    )
    .with_models(vec![serde_json::from_value(json!({
        "id":"fixture-model", "reasoning":["low","high"],
        "context_window":[], "vision":false, "is_default":true,
    }))?])
    .with_model_list_answer({
        let queried = queried.clone();
        let release = release.clone();
        move || {
            let queried = queried.clone();
            let release = release.clone();
            async move {
                queried.notify_one();
                release.notified().await;
                Ok(())
            }
        }
    });
    let provider = crate::provider::test_support::ProviderTestSession::from_native(native)?;
    let mut broker = HarnessBroker::initialize(serde_json::from_value(json!({
        "workspace":root.path(),"data_root":root.path().join("data"),"client_id":"closing-settings",
        "provider":{"kind":"mock","command":[]},
    }))?)?;
    broker.set_provider_for_test(provider.provider_handle());
    let initial_model = broker.snapshot()?.session.model;
    let controller = SessionController::new(broker).await?;
    let (sink, _output) = forge_protocol::outbound::channel();
    let input = queued_offer_input(
        &controller,
        "queued-settings",
        "",
        Some(json!({
            "model":"fixture-model", "effort":"high",
        })),
    )?;
    controller.attach_input(&sink).await?;
    queried.notified().await;
    controller.input_stopping.store(true, Ordering::Release);
    controller.coordinator.submissions.changed.notify_one();
    controller.exchange_owner.close().await;
    while controller
        .exchange_owner
        .input_ready(sink.clone())
        .await
        .is_ok()
    {}
    release.notify_one();
    controller.finish_exchange_owner().await?;

    let snapshot = controller.coordinator.submissions.snapshot()?;
    let [message] = snapshot.messages.as_slice() else {
        anyhow::bail!("shutdown consumed queued settings");
    };
    assert_eq!(message.id, input.id.as_str());
    assert_eq!(message.delivery(), InputDelivery::Queued);
    assert!(snapshot.suspended);
    assert_eq!(
        controller.broker.lock().await.snapshot()?.session.model,
        initial_model
    );
    provider.provider_handle().shutdown().await?;
    Ok(())
}

/// Retire a staged steer while its captured foreground receiver is still open.
#[tokio::test]
async fn stopped_staged_steering_returns_to_the_paused_queue() -> Result<()> {
    use crate::input::InputDelivery;
    let root = tempfile::tempdir()?;
    let controller = receipt_test_controller(root.path()).await?;
    let input = queued_offer_input(&controller, "staged-steer", "Preserve this text", None)?;
    let execution = controller.coordinator.execution.acquire().await?;
    let mut active = controller.parent_input.activate(None)?;
    let (sink, _output) = forge_protocol::outbound::channel();
    assert!(
        controller
            .exchange_owner
            .offer_steering(
                crate::exchange::SteeringDeliveryOffer {
                    direct: None,
                    input: input.clone(),
                    control: controller
                        .coordinator
                        .control
                        .clone()
                        .acquire_owned()
                        .await?,
                    order: Arc::new(tokio::sync::Semaphore::new(1))
                        .acquire_owned()
                        .await?,
                },
                sink,
            )
            .await?
    );
    let command = active
        .receive()
        .await
        .context("steering was never staged")?;
    let queue = &controller.coordinator.submissions;
    queue.suspend(true, None)?;
    // The foreground effect gate drops this command before running it and waits for the
    // provider's separate collection to close the lane.
    drop(command);
    loop {
        let changed = queue.changed.notified();
        let snapshot = queue.snapshot()?;
        let [message] = snapshot.messages.as_slice() else {
            anyhow::bail!("stopping removed the unsent steer");
        };
        if message.delivery() != InputDelivery::Delivering {
            assert_eq!(message.id, input.id.as_str());
            assert_eq!(message.text, "Preserve this text");
            assert_eq!(message.delivery(), InputDelivery::Queued);
            assert!(snapshot.suspended);
            break;
        }
        changed.await;
    }
    drop(active);
    drop(execution);
    controller.finish_exchange_owner().await?;
    Ok(())
}

/// Accept a draft into the actual queue without starting its legacy readiness listener.
fn queued_offer_input(
    controller: &SessionController,
    id: &str,
    text: &str,
    config: Option<Value>,
) -> Result<crate::exchange::command::InputRevision> {
    controller.coordinator.submissions.apply(serde_json::from_value(json!({
        "id":format!("submit-{id}"),"action":{"kind":"submit","message":{"id":id,"text":text,"intent":"auto","config":config}},
    }))?)?;
    let message = controller
        .coordinator
        .submissions
        .snapshot()?
        .messages
        .into_iter()
        .find(|message| message.id == id)
        .unwrap();
    Ok(crate::exchange::command::InputRevision {
        id: crate::exchange::command::InputId::new(id)?,
        revision: message.revision,
    })
}

/// Create the real session owner without starting input dispatch or a live native process.
async fn receipt_test_controller(root: &std::path::Path) -> Result<Arc<SessionController>> {
    SessionController::new(HarnessBroker::initialize(serde_json::from_value(json!({
        "workspace":root,"data_root":root.join("data"),"client_id":"owner-receipts",
        "provider":{"kind":"mock","command":[]},
    }))?)?)
    .await
}

/// Register the real input journal and receipt binding used by owner observation tests.
async fn registered_receipt(
    controller: &SessionController,
    id: &str,
    purpose: crate::input::InputPurpose,
) -> Result<(
    crate::exchange::command::InputRevision,
    Arc<crate::provider::submission::Submission>,
)> {
    registered_receipt_on_route(controller, id, purpose, crate::input::InputRoute::Turn).await
}

/// Register one real receipt on the route whose recovery authority the test exercises.
async fn registered_receipt_on_route(
    controller: &SessionController,
    id: &str,
    purpose: crate::input::InputPurpose,
    route: crate::input::InputRoute,
) -> Result<(
    crate::exchange::command::InputRevision,
    Arc<crate::provider::submission::Submission>,
)> {
    use crate::input::{InputAction, InputIntent, InputMessage, InputOperation};
    controller.coordinator.submissions.apply(InputOperation {
        id: format!("submit-{id}"),
        control_revision: 0,
        after_control: None,
        action: InputAction::Submit {
            message: Box::new(InputMessage::queued(crate::input::InputDraft {
                id: id.into(),
                text: "Owned receipt".into(),
                purpose: purpose.clone(),
                attachments: Vec::new(),
                config: None,
                intent: InputIntent::Auto,
            })),
        },
    })?;
    let message = controller
        .coordinator
        .submissions
        .claim(id, 1, route)?
        .unwrap()
        .message;
    let catalog = controller.catalog_request.read().await.clone();
    let provider = controller.provider_handle().descriptor().kind.clone();
    let input = crate::provider::ProviderInput::from_user_text(message.text);
    let submission = match purpose {
        crate::input::InputPurpose::TaskEntry { id, .. }
        | crate::input::InputPurpose::TaskContinuation { id, .. } => controller
            .submission_store
            .prepare_task_input(&catalog, input, provider, &id)?,
        crate::input::InputPurpose::Clarification { .. }
        | crate::input::InputPurpose::User
        | crate::input::InputPurpose::CheckResult { .. }
        | crate::input::InputPurpose::Question { .. }
        | crate::input::InputPurpose::QuestionContinuation { .. }
        | crate::input::InputPurpose::ExplicitQuestionContinuation { .. } => controller
            .submission_store
            .prepare_input(&catalog, input, provider, Some(id.into()))?,
    };
    let selected = crate::exchange::command::InputRevision {
        id: crate::exchange::command::InputId::new(id)?,
        revision: message.revision,
    };
    controller
        .exchange_owner
        .observe_input_receipt(
            crate::exchange::InputReceiptFact::Prepared {
                input: selected.clone(),
                submission: submission.clone(),
            },
            None,
        )
        .await?;
    Ok((selected, submission))
}

/// Restore server-acknowledged drafts through the real controller constructor without dispatch.
#[tokio::test]
async fn controller_reopens_acknowledged_queue_suspended() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let initialize: InitializeRequest = serde_json::from_value(json!({
        "workspace":fixture.path(), "data_root":fixture.path().join("data"),
        "client_id":"input-durability", "provider":{"kind":"mock","command":[]},
    }))?;
    let controller = SessionController::new(HarnessBroker::initialize(initialize.clone())?).await?;
    let session_id = controller.observer.session_id().to_owned();
    let (sink, mut output) = forge_protocol::outbound::channel();
    // Typed input commands resolve each attachment before acknowledgment, so the fixture
    // imports a real retained file with a non-ASCII name instead of an untyped placeholder.
    let source = fixture.path().join("資料.txt");
    std::fs::write(&source, "retained notes")?;
    let attachment =
        crate::attachment::Attachment::import(&controller.data_root, &source)?.selection(1)?;
    for (request_id, message_id) in [(1, "first"), (2, "second")] {
        controller.input_request(Request {
            id: request_id, method: "session.input.apply".into(),
            params: json!({"id":format!("submit-{message_id}"), "action":{"kind":"submit","message":{
                "id":message_id,"text":format!("{} draft {message_id}", attachment.label),"intent":"queue",
                "attachments":[attachment],"config":{"model":"mock"}
            }}}),
        }, RuntimeMethod::SessionInputApply, &sink).await?;
        loop {
            let frame = output
                .recv()
                .await?
                .context("input acknowledgment channel closed")?;
            let response: Value = serde_json::from_slice(frame.bytes())?;
            if response["id"] == request_id {
                assert!(response["error"].is_null());
                break;
            }
        }
    }
    let before = controller.coordinator.submissions.snapshot()?;
    controller.finish_exchange_owner().await?;
    drop(controller);
    let mut reopened = initialize;
    reopened.session_id = Some(session_id);
    let controller = SessionController::new(HarnessBroker::initialize(reopened)?).await?;
    let restored = controller.coordinator.submissions.snapshot()?;
    assert!(restored.suspended);
    let indexed = crate::storage::database::EVENT_HISTORY_ACTIVE;
    let mut expected_messages = before.messages;
    if indexed {
        assert_eq!(expected_messages.len(), restored.messages.len());
        for (expected, restored) in expected_messages.iter_mut().zip(&restored.messages) {
            assert_ne!(expected.revision, restored.revision);
            expected.revision = restored.revision;
        }
    }
    let first_revision = restored
        .messages
        .first()
        .context("missing restored prompt")?
        .revision;
    assert_eq!(
        serde_json::to_value(restored.messages)?,
        serde_json::to_value(expected_messages)?
    );
    assert_eq!(
        controller
            .coordinator
            .submissions
            .operation("submit-first")?
            .is_some(),
        !indexed,
    );
    assert!(
        controller
            .coordinator
            .submissions
            .claim("first", first_revision, crate::input::InputRoute::Turn)?
            .is_none()
    );
    Ok(())
}

/// Reuse preparation after a crash before the queue can link its submission ID.
#[tokio::test]
async fn queue_claim_preparation_gap_reuses_only_one_native_submission() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let initialize: InitializeRequest = serde_json::from_value(json!({
        "workspace":fixture.path(), "data_root":fixture.path().join("data"),
        "client_id":"input-gap", "provider":{"kind":"mock","command":[]},
    }))?;
    let controller = SessionController::new(HarnessBroker::initialize(initialize.clone())?).await?;
    let session_id = controller.observer.session_id().to_owned();
    controller.coordinator.submissions.apply(serde_json::from_value(json!({
        "id":"submit-gap", "action":{"kind":"submit","message":{"id":"gap","text":"once","intent":"queue"}}
    }))?)?;
    controller
        .coordinator
        .submissions
        .claim("gap", 1, crate::input::InputRoute::Turn)?
        .context("claim failed")?;
    let catalog = controller.catalog_request.read().await.clone();
    let journal = controller.submission_store.clone();
    let prepared = journal.prepare_input(
        &catalog,
        crate::provider::ProviderInput::from_user_text("once"),
        forge_providers::registry::nonselectable_id()
            .expect("registry supplies a nonselectable fixture identity"),
        Some("gap".into()),
    )?;
    controller.finish_exchange_owner().await?;
    drop(controller);
    let mut resumed = initialize;
    resumed.session_id = Some(session_id);
    let controller = SessionController::new(HarnessBroker::initialize(resumed)?).await?;
    assert!(controller.coordinator.submissions.snapshot()?.suspended);
    let again = journal.prepare_input(
        &catalog,
        crate::provider::ProviderInput::from_user_text("once"),
        forge_providers::registry::nonselectable_id()
            .expect("registry supplies a nonselectable fixture identity"),
        Some("gap".into()),
    )?;
    assert_eq!(prepared.id(), again.id());
    let edited = journal.prepare_input(
        &catalog,
        crate::provider::ProviderInput::from_user_text("edited"),
        forge_providers::registry::nonselectable_id()
            .expect("registry supplies a nonselectable fixture identity"),
        Some("gap".into()),
    )?;
    assert_ne!(prepared.id(), edited.id());
    assert!(matches!(
        prepared.record()?.delivery,
        crate::provider::submission::SubmissionState::Cancelled
    ));
    assert_eq!(
        journal
            .pending(
                &edited.record()?.request,
                forge_providers::registry::nonselectable_id()
                    .expect("registry supplies a nonselectable fixture identity"),
                None
            )?
            .len(),
        1
    );
    Ok(())
}

/// Own one mock-provider session with the agent tools enabled, for prompts that arrive while
/// the parent exchange delegates to children.
struct DelegatingSession {
    controller: Arc<SessionController>,
    session: String,
    sink: MessageSender,
    reader: tokio::task::JoinHandle<Result<()>>,
    // Declared last: fields drop in order, and Windows cannot delete files still open.
    _root: tempfile::TempDir,
}

impl DelegatingSession {
    async fn start(client_id: &str) -> Result<Self> {
        let root = tempfile::tempdir()?;
        crate::checks::configure_fixture(root.path());
        let controller =
            SessionController::new(HarnessBroker::initialize(serde_json::from_value(json!({
                "workspace":root.path(),"data_root":root.path().join("data"),"client_id":client_id,
                "provider":{"kind":"mock","command":[]},
            }))?)?)
            .await?;
        let session = controller.observer.session_id().to_owned();
        controller.agent_coordinator.set_enabled(true);
        let (sink, mut output) = forge_protocol::outbound::channel();
        let reader = tokio::spawn(async move {
            while output.recv().await?.is_some() {}
            Ok::<_, anyhow::Error>(())
        });
        controller.attach_input(&sink).await?;
        Ok(Self {
            controller,
            session,
            sink,
            reader,
            _root: root,
        })
    }

    async fn control(
        &self,
        command: crate::provider::mock_response::MockResponseCommand,
    ) -> Result<Value> {
        self.controller
            .provider_handle()
            .mock_response_control()
            .context("mock control")?
            .dispatch(&self.session, command)
            .await
    }

    async fn script(&self, script: forge_provider_api::testing::TestPromptScript) -> Result<()> {
        self.control(crate::provider::mock_response::MockResponseCommand::Script { script })
            .await?;
        Ok(())
    }

    /// Queue one user prompt, as the editor's composer does.
    fn submit(&self, id: &str, text: &str) -> Result<()> {
        use crate::input::{InputAction, InputIntent, InputMessage, InputOperation};
        self.controller
            .coordinator
            .submissions
            .apply(InputOperation {
                id: format!("submit-{id}"),
                control_revision: 0,
                after_control: None,
                action: InputAction::Submit {
                    message: Box::new(InputMessage::queued(crate::input::InputDraft {
                        id: id.into(),
                        text: text.into(),
                        purpose: crate::input::InputPurpose::User,
                        attachments: Vec::new(),
                        config: None,
                        intent: InputIntent::Auto,
                    })),
                },
            })?;
        Ok(())
    }

    /// Wait until execution is idle, the queue is empty, and at least `count` exchanges exist,
    /// all of them settled.
    async fn settled_exchanges(&self, count: usize) -> Result<Vec<crate::exchange::Exchange>> {
        loop {
            if self.controller.coordinator.execution.available_permits() == 1
                && self
                    .controller
                    .coordinator
                    .submissions
                    .snapshot()?
                    .messages
                    .is_empty()
            {
                let exchanges = crate::storage::HistoryReader::current(&self.controller.data_root)?
                    .list_exchange(&self.session)?;
                if exchanges.len() >= count
                    && exchanges.iter().all(|exchange| exchange.is_finished())
                {
                    return Ok(exchanges);
                }
            }
            tokio::task::yield_now().await;
        }
    }

    async fn finish(self) -> Result<()> {
        self.controller.finish_exchange_owner().await?;
        drop(self.sink);
        self.reader.abort();
        Ok(())
    }
}

/// Commit a completed run at the same inbox boundary used by check collection.
fn submit_check_result(controller: &SessionController, owner: &str, run: &str) -> Result<()> {
    let result = serde_json::from_value(json!({
        "run_id":run,"exchange_id":owner,"state":"failed","complete":true,"checks":[]
    }))?;
    enqueue_check_result(&controller.observer.check_inbox, result)
}

fn enqueue_check_result(
    inbox: &crate::input::SessionInputQueue,
    result: forge_provider_api::forge::CheckResult,
) -> Result<()> {
    use crate::input::{
        InputAction, InputDraft, InputIntent, InputMessage, InputOperation, InputPurpose,
    };
    use forge_provider_api::forge::{TurnInput, TurnKind};
    let id = format!("check-result:{}", result.run_id);
    let purpose = InputPurpose::CheckResult {
        exchange_id: result.exchange_id.clone(),
        run_id: result.run_id.clone(),
    };
    let turn = TurnInput::new(TurnKind::CheckResult { result });
    let message = InputMessage::queued(InputDraft {
        id: id.clone(),
        text: turn.label(),
        purpose,
        attachments: Vec::new(),
        config: None,
        intent: InputIntent::Auto,
    })
    .with_turn(turn);
    let update = inbox.apply(InputOperation {
        id,
        control_revision: 0,
        after_control: None,
        action: InputAction::Submit {
            message: Box::new(message),
        },
    })?;
    ensure!(
        update.error.is_none(),
        "the fixture could not enqueue the check result: {:?}",
        update.error
    );
    Ok(())
}

/// Keep the exact pending result when the owner's Stop transaction rolls back.
#[tokio::test]
async fn failed_stop_keeps_the_parked_exchange_check_delivery() -> Result<()> {
    use crate::exchange::command::{
        CancelExchangeRequest, Command, CommandId, CommandRequest, InputControl,
    };

    if !crate::storage::database::EVENT_HISTORY_ACTIVE {
        return Ok(());
    }
    let root = tempfile::tempdir()?;
    let controller = receipt_test_controller(root.path()).await?;
    let session = controller.observer.snapshot()?.session;
    let mut exchange = crate::storage::test::running_exchange("parked-for-check");
    exchange.session_id = session.id;
    exchange.agent_id = session.primary_agent_id;
    let address = crate::turn::test_support::address(&exchange, "check-origin");
    let mut store = SqliteStore::open(&controller.data_root)?;
    store.save_event_exchange_opening(&exchange)?;
    retain_fixture_native_turn_start(&mut store, &mut exchange, &address, 1)?;
    let run = "collected-before-stop";
    let checks_root = controller.broker.lock().await.checks().root.clone();
    let collected = completed_check_fixture(&exchange.session_id, run)?;
    let result_input = crate::checks::completion::result(&collected, &exchange.id);
    retain_completed_check_fixture(
        &mut store,
        &checks_root,
        &exchange,
        &address.scope,
        collected,
    )?;
    let result = forge_provider_api::TurnResult::new(
        crate::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        },
        3,
        None,
        Vec::new(),
        Vec::new(),
        None,
    )?;
    let completed = crate::provider::test_support::completed_turn(address.scope.clone(), result)?;
    let terminal = exchange
        .prepare_terminal_turn(&address, &completed, 3)?
        .context("native completion")?;
    store.save_terminal_turn(&exchange, &terminal)?;
    exchange.apply_terminal_turn(&terminal);
    park_check_fixture_exchange(&mut store, &mut exchange)?;
    enqueue_check_result(&controller.observer.check_inbox, result_input)?;
    {
        let broker = controller.broker.lock().await;
        crate::broker::test::execute_owner_fixture_sql(
            &broker,
            "CREATE TEMP TRIGGER reject_parked_stop BEFORE INSERT ON session_event
             WHEN NEW.kind='exchange_closed' AND NEW.exchange_id='parked-for-check'
             BEGIN SELECT RAISE(ABORT,'mock parked Stop commit failure'); END;",
        )?;
    }

    let (sink, _output) = forge_protocol::outbound::channel();
    let stopped = controller
        .exchange_owner
        .execute_identified(
            CommandRequest {
                id: CommandId::new("stop-with-uncommitted-close")?,
                command: Command::CancelExchange(CancelExchangeRequest::default()),
                input_control: InputControl::AtExecution,
            },
            sink,
        )
        .await;
    assert!(
        stopped.is_err(),
        "Stop committed its rejected close: {stopped:?}"
    );
    let retained = store
        .load_exchange(&exchange.id)?
        .context("retained check owner")?;
    assert!(retained.is_parked());
    assert_eq!(
        store.pending_event_check_results(&exchange.session_id, &exchange.id)?,
        [run]
    );
    let connection = crate::storage::test::raw_connection(&controller.data_root)?;
    let retired: i64 = connection.query_row(
        "SELECT count(*) FROM session_event WHERE session_id = ?1 AND exchange_id = ?2
         AND kind IN ('delivery_retired', 'check_retired')",
        (&exchange.session_id, &exchange.id),
        |row| row.get(0),
    )?;
    assert_eq!(
        retired, 0,
        "the failed Stop irreversibly retired the pending result"
    );
    assert!(controller.observer.check_inbox.snapshot()?.messages.iter().any(|message| {
        matches!(&message.purpose, crate::input::InputPurpose::CheckResult { run_id, .. } if run_id == run)
    }));
    controller.finish_exchange_owner().await
}

/// Charge the goal once after its opening turn and check response settle in one exchange.
#[tokio::test]
async fn goal_budget_waits_for_its_exchange_to_close() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use crate::task::WorkflowSnapshot;

    let fixture = DelegatingSession::start("goal-budget").await?;
    let controller = &fixture.controller;
    let session = &fixture.session;
    let hold = || async {
        let held = fixture
            .control(MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            })
            .await?;
        Ok::<_, anyhow::Error>(held["id"].as_str().context("provider hold")?.to_owned())
    };
    let budget = || {
        let task = controller
            .task_controller
            .current()?
            .context("missing goal task")?;
        let WorkflowSnapshot::Goal { goal } = &task.workflow else {
            anyhow::bail!("task is not a goal");
        };
        Ok::<_, anyhow::Error>((goal.continuation.turn_count, task.turn.clone()))
    };
    let initial = hold().await?;
    let request = forge_protocol::message::Request {
        id: 2,
        method: "session.goal.set".into(),
        params: json!({"operation_id":"goal-budget","objective":"Review the check result"}),
    };
    assert!(super::task_state::apply(controller, session, &request, 30, &fixture.sink).await?);
    fixture
        .control(MockResponseCommand::Wait {
            id: initial.clone(),
        })
        .await?;
    let history = crate::storage::HistoryReader::current(&controller.data_root)?;
    let original = loop {
        if let Some(exchange) = history.latest_exchange(session)?
            && !exchange.turn.is_empty()
        {
            break exchange;
        }
        tokio::task::yield_now().await;
    };
    let check = "goal-budget-check";
    let checks_root = controller.broker.lock().await.checks().root.clone();
    retain_completed_check_fixture(
        &mut SqliteStore::open(&controller.data_root)?,
        &checks_root,
        &original,
        &original.turn[0].provider().scope,
        completed_check_fixture(session, check)?,
    )?;
    if !crate::storage::database::EVENT_HISTORY_ACTIVE {
        let receipt = std::fs::read(
            checks_root
                .join("owner-receipts")
                .join(format!("{check}.json")),
        )?;
        let broker = controller.broker.lock().await;
        crate::checks::owner::test_support::retain_admission(&broker.checks(), &receipt)?;
    }

    let answer = hold().await?;
    let successor = hold().await?;
    fixture
        .control(MockResponseCommand::Release { id: initial })
        .await?;
    let execution = controller
        .coordinator
        .execution
        .clone()
        .acquire_owned()
        .await?;
    let parked = history
        .load_exchange(&original.id)?
        .context("parked goal exchange")?;
    assert!(parked.is_parked());
    let (charged, turn) = budget()?;
    assert_eq!(charged, 0, "an open exchange spent goal allowance");
    assert!(
        turn.is_none_or(|turn| turn.continuation.is_none()),
        "an open exchange reserved a task successor"
    );
    submit_check_result(controller, &original.id, check)?;
    drop(execution);
    controller
        .exchange_owner
        .input_ready(fixture.sink.clone())
        .await?;
    fixture
        .control(MockResponseCommand::Wait { id: answer.clone() })
        .await?;
    assert_eq!(
        budget()?.0,
        0,
        "the check follow-up spent allowance before close"
    );
    assert_eq!(
        history
            .latest_exchange(session)?
            .context("check exchange")?
            .id,
        original.id
    );

    fixture
        .control(MockResponseCommand::Release { id: answer })
        .await?;
    fixture
        .control(MockResponseCommand::Wait {
            id: successor.clone(),
        })
        .await?;
    let closed = history
        .load_exchange(&original.id)?
        .context("closed goal exchange")?;
    assert_eq!(closed.state(), crate::exchange::ExchangeState::Complete);
    assert_eq!(closed.turn.len(), 2);
    assert_eq!(
        budget()?.0,
        1,
        "the two-turn exchange charged more than one allowance"
    );
    let mut store = SqliteStore::open(&controller.data_root)?;
    assert!(store.save_foreground_task_close(&closed, None)?.is_none());
    assert_eq!(
        budget()?.0,
        1,
        "replaying the same exchange close charged allowance again"
    );
    drop(store);
    fixture
        .control(MockResponseCommand::Cancel { id: successor })
        .await?;
    fixture.finish().await
}

/// Keep the first exchange open through check delivery and its answering turn.
#[tokio::test]
async fn check_follow_up_finishes_before_the_next_exchange_opens() -> Result<()> {
    use crate::exchange::ExchangeState;
    use crate::provider::mock_response::MockResponseCommand;
    use forge_buffer::{
        identity::{DocumentId, ViewId},
        width::WidthProfile,
    };
    use forge_provider_api::testing::{
        TestHoldId, TestInputAcceptance, TestMessageContent, TestPromptScript, TestPromptStep,
        TestPromptTerminal,
    };

    let fixture = DelegatingSession::start("check-before-next-exchange").await?;
    let controller = &fixture.controller;
    let history = crate::storage::HistoryReader::current(&controller.data_root)?;
    let presentation = controller.broker.lock().await.presentation();
    let document = DocumentId("check-response-document".into());
    presentation.lock().expect("transcript lock").open(
        document.clone(),
        ViewId("check-response-view".into()),
        WidthProfile::default(),
    )?;
    let initial = TestHoldId::new("check-owner-before-reply")?;
    let steering = TestHoldId::new("check-owner-steering-turn")?;
    let follow_up = TestHoldId::new("check-follow-up-before-reply")?;
    let interim = "The check is still being collected.";
    let steering_reply = "I will review the output when the check completes.";
    let final_reply = "The check passed.";
    for (barrier, reply) in [
        (&initial, interim),
        (&steering, steering_reply),
        (&follow_up, final_reply),
    ] {
        fixture
            .script(TestPromptScript {
                acceptance: TestInputAcceptance::BeforeResponse,
                steps: vec![
                    TestPromptStep::Barrier {
                        id: barrier.clone(),
                    },
                    TestPromptStep::Message {
                        content: TestMessageContent::Response,
                        text: reply.into(),
                    },
                ],
                terminal: TestPromptTerminal::Completed,
            })
            .await?;
    }
    fixture.submit("first", "Run the check")?;
    fixture
        .control(MockResponseCommand::Wait {
            id: initial.as_str().to_owned(),
        })
        .await?;
    // MockProvider has started, but the owner still needs to commit its start observation.
    let original = loop {
        if let Some(exchange) = history.latest_exchange(&fixture.session)?
            && !exchange.turn.is_empty()
        {
            break exchange;
        }
        tokio::task::yield_now().await;
    };
    let scope = &original.turn[0].provider().scope;
    let check = "verify-first-exchange";
    let checks_root = controller.broker.lock().await.checks().root.clone();
    retain_completed_check_fixture(
        &mut SqliteStore::open(&controller.data_root)?,
        &checks_root,
        &original,
        scope,
        completed_check_fixture(&fixture.session, check)?,
    )?;
    if !crate::storage::database::EVENT_HISTORY_ACTIVE {
        let receipt = std::fs::read(
            checks_root
                .join("owner-receipts")
                .join(format!("{check}.json")),
        )?;
        let broker = controller.broker.lock().await;
        crate::checks::owner::test_support::retain_admission(&broker.checks(), &receipt)?;
        let store = crate::storage::HistoryReader::current(&controller.data_root)?;
        assert_eq!(
            broker.checks().pending_exchange_checks(&store, &original)?,
            [check]
        );
    }

    // Keep collection and input delivery separate while the first native turn settles.
    fixture
        .control(MockResponseCommand::Release {
            id: initial.as_str().to_owned(),
        })
        .await?;
    let execution = controller
        .coordinator
        .execution
        .clone()
        .acquire_owned()
        .await?;
    let parked = history
        .load_exchange(&original.id)?
        .context("parked check owner")?;
    assert!(
        parked.is_parked(),
        "check delivery was outstanding at {:?}",
        parked.state()
    );
    let interim_message = parked.turn[0]
        .messages()
        .iter()
        .find(|message| message.text() == interim)
        .context("missing interim reply")?;
    assert_eq!(interim_message.pending_check_results, [check]);
    assert!(
        parked.response().is_none(),
        "the interim reply became the exchange response"
    );
    let live = presentation
        .lock()
        .expect("transcript lock")
        .snapshot(&document)?;
    assert!(
        !live.block.iter().any(|block| block
            .metadata
            .layout
            .as_ref()
            .and_then(|layout| layout.marker.as_ref())
            .is_some_and(|marker| marker.capture == "ForgeHarnessResponse")),
        "the open transcript presented the interim reply as final"
    );

    // The native turn released execution. Wait for its input receipt to retire too.
    let submissions = &controller.coordinator.submissions;
    loop {
        let changed = submissions.changed.notified();
        if submissions
            .snapshot()?
            .messages
            .iter()
            .all(|message| message.id != "first")
        {
            break;
        }
        changed.await;
    }

    // Queue a new exchange, then submit a steer while the original exchange owns the result.
    controller
        .coordinator
        .submissions
        .apply(serde_json::from_value(json!({
            "id":"submit-next", "action":{"kind":"submit", "message":{
                "id":"next", "text":"Start the next exchange", "intent":"queue"
            }}
        }))?)?;
    controller
        .input_request(
            forge_protocol::message::Request {
                id: 2,
                method: "session.input.apply".into(),
                params: json!({
                    "id":"submit-steer", "action":{"kind":"submit", "message":{
                        "id":"steer", "text":"Review the output when it arrives", "intent":"auto"
                    }}
                }),
            },
            crate::protocol::RuntimeMethod::SessionInputApply,
            &fixture.sink,
        )
        .await?;
    drop(execution);
    controller
        .exchange_owner
        .input_ready(fixture.sink.clone())
        .await?;
    // Readiness only wakes the owner. The provider's barrier establishes that dispatch ran.
    fixture
        .control(MockResponseCommand::Wait {
            id: steering.as_str().to_owned(),
        })
        .await?;
    assert!(
        !controller
            .coordinator
            .submissions
            .snapshot()?
            .messages
            .iter()
            .any(|message| {
                message.id == "steer" && message.delivery() == crate::input::InputDelivery::Queued
            }),
        "Ctrl-S stayed queued while its exchange waited for the check"
    );
    // The provider barrier can arrive before the owner applies its start.
    let live = loop {
        let broker = controller.broker.lock().await;
        if history
            .load_exchange(&original.id)?
            .is_some_and(|exchange| exchange.turn.len() == 2)
        {
            break presentation
                .lock()
                .expect("transcript lock")
                .snapshot(&document)?;
        }
        drop(broker);
        tokio::task::yield_now().await;
    };
    assert_eq!(
        live.block
            .iter()
            .filter(|block| block
                .text
                .rows()
                .any(|row| row.contains("Review the output when it arrives")))
            .count(),
        1,
        "the resumed steer should appear once while its turn is running"
    );
    fixture
        .control(MockResponseCommand::Release {
            id: steering.as_str().to_owned(),
        })
        .await?;
    let execution = controller
        .coordinator
        .execution
        .clone()
        .acquire_owned()
        .await?;
    let parked = history
        .load_exchange(&original.id)?
        .context("steered check owner")?;
    assert!(parked.is_parked());
    assert_eq!(parked.turn.len(), 2);
    assert!(
        parked.response().is_none(),
        "the steering reply became the exchange response"
    );
    assert_eq!(history.list_exchange(&fixture.session)?.len(), 1);

    // Deliver the final result to the same exchange before allowing the queued exchange.
    enqueue_check_result(
        &controller.observer.check_inbox,
        serde_json::from_value(json!({
            "run_id":check, "exchange_id":original.id, "state":"passed", "complete":true, "checks":[]
        }))?,
    )?;
    controller
        .exchange_owner
        .input_ready(fixture.sink.clone())
        .await?;
    drop(execution);
    fixture
        .control(MockResponseCommand::Wait {
            id: follow_up.as_str().to_owned(),
        })
        .await?;
    let exchanges = loop {
        let exchanges = history.list_exchange(&fixture.session)?;
        if exchanges.len() != 1 || exchanges[0].turn.len() == 3 {
            break exchanges;
        }
        tokio::task::yield_now().await;
    };
    assert_eq!(
        exchanges.len(),
        1,
        "the next exchange opened before check settlement"
    );
    assert_eq!(exchanges[0].id, original.id);
    assert_eq!(
        exchanges[0].turn.len(),
        3,
        "the result did not continue its check owner"
    );
    assert_eq!(exchanges[0].state(), ExchangeState::Running);
    let queued = controller.coordinator.submissions.snapshot()?;
    let next = queued
        .messages
        .iter()
        .find(|message| message.id == "next")
        .context("next input")?;
    assert_eq!(next.delivery(), crate::input::InputDelivery::Queued);

    fixture
        .control(MockResponseCommand::Release {
            id: follow_up.as_str().to_owned(),
        })
        .await?;
    let exchanges = fixture.settled_exchanges(2).await?;
    let [checked, next] = exchanges.as_slice() else {
        anyhow::bail!("expected exactly the check exchange and its successor");
    };
    assert_eq!(checked.id, original.id);
    assert_eq!(checked.state(), ExchangeState::Complete);
    assert_eq!(checked.turn.len(), 3);
    assert_eq!(
        checked.input_node("steer").map(|input| input.text.as_str()),
        Some("Review the output when it arrives"),
        "reopened history should retain the resumed steer"
    );
    let (_, answer) = checked.response().context("missing final reply")?;
    assert_eq!(answer.text(), final_reply);
    assert_eq!(next.prompt, "Start the next exchange");
    if !crate::storage::database::EVENT_HISTORY_ACTIVE {
        return fixture.finish().await;
    }
    let page = history
        .indexed_transcript_page(&fixture.session, None, 8, &WidthProfile::default())?
        .context("indexed transcript")?;
    let first = page
        .entries
        .first()
        .context("check exchange document entry")?;
    let blocks = &first.entry.block;
    let finals: Vec<_> = blocks
        .iter()
        .filter(|block| {
            block
                .metadata
                .layout
                .as_ref()
                .and_then(|layout| layout.marker.as_ref())
                .is_some_and(|marker| marker.capture == "ForgeHarnessResponse")
        })
        .collect();
    assert_eq!(finals.len(), 1);
    assert!(finals[0].text.rows().any(|row| row.contains(final_reply)));
    assert!(
        blocks
            .iter()
            .any(|block| block.text.rows().any(|row| row.contains(interim)))
    );
    assert_eq!(
        blocks
            .iter()
            .filter(|block| block
                .text
                .rows()
                .any(|row| row.contains("Review the output when it arrives")))
            .count(),
        1
    );
    let connection = crate::storage::test::raw_connection(&controller.data_root)?;
    let (close, start): (i64, i64) = connection.query_row(
        "SELECT
           (SELECT event_id FROM session_event WHERE exchange_id = ?1 AND kind = 'exchange_closed'),
           (SELECT MIN(event_id) FROM session_event WHERE exchange_id = ?2 AND kind = 'turn_timing'
                AND json_extract(details, '$.native_started_at_ms') IS NOT NULL)",
        (&checked.id, &next.id),
        |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    assert!(
        close < start,
        "the next native turn began before the check exchange closed"
    );
    fixture.finish().await
}

/// Reopen an exchange after MockProvider echoes an accepted check result sent as steering.
#[tokio::test]
async fn echoed_check_steering_preserves_next_prompt_admission() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    if !crate::storage::database::EVENT_HISTORY_ACTIVE {
        return Ok(());
    }
    let fixture = DelegatingSession::start("echoed-check-steering").await?;
    let hold = fixture
        .control(MockResponseCommand::Hold {
            mode: None,
            any_session: false,
        })
        .await?;
    let barrier = hold["id"].as_str().context("mock hold")?.to_owned();
    fixture.submit("initial", "Review the check results")?;
    fixture
        .control(MockResponseCommand::Wait {
            id: barrier.clone(),
        })
        .await?;
    let controller = &fixture.controller;
    let history = crate::storage::HistoryReader::current(&controller.data_root)?;
    let exchange = history
        .latest_exchange(&fixture.session)?
        .context("active exchange")?;
    submit_check_result(controller, &exchange.id, "echoed")?;
    controller
        .exchange_owner
        .input_ready(fixture.sink.clone())
        .await?;
    let inbox = &controller.observer.check_inbox;
    loop {
        let changed = inbox.changed.notified();
        if inbox.snapshot()?.messages.is_empty() {
            break;
        }
        changed.await;
    }
    fixture
        .control(MockResponseCommand::Release { id: barrier })
        .await?;
    let exchanges = fixture.settled_exchanges(1).await?;
    let input = exchanges[0]
        .input_node("check-result:echoed")
        .context("retained check result")?;
    assert_eq!(
        input.consumption,
        crate::exchange::InputConsumption::Consumed
    );

    fixture.submit("next", "Continue with the next step")?;
    let exchanges = fixture.settled_exchanges(2).await?;
    assert_eq!(exchanges[1].prompt, "Continue with the next step");
    fixture.finish().await
}

/// Check steering into an older reopened owner on the legacy backend.
#[tokio::test]
async fn check_results_steer_resumed_exchange_below_newer_history() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    if crate::storage::database::EVENT_HISTORY_ACTIVE {
        return Ok(());
    }
    let fixture = DelegatingSession::start("resumed-check-owner").await?;
    fixture.submit("original", "Set up the checks")?;
    let owner = fixture.settled_exchanges(1).await?[0].id.clone();
    fixture.submit("question", "Which command ran?")?;
    fixture.settled_exchanges(2).await?;
    let hold = fixture
        .control(MockResponseCommand::Hold {
            mode: None,
            any_session: false,
        })
        .await?;
    let barrier = hold["id"].as_str().context("mock hold")?.to_owned();
    let inbox = &fixture.controller.observer.check_inbox;
    submit_check_result(&fixture.controller, &owner, "first")?;
    fixture
        .controller
        .exchange_owner
        .input_ready(fixture.sink.clone())
        .await?;
    fixture
        .control(MockResponseCommand::Wait {
            id: barrier.clone(),
        })
        .await?;
    submit_check_result(&fixture.controller, &owner, "second")?;
    fixture
        .controller
        .exchange_owner
        .input_ready(fixture.sink.clone())
        .await?;
    let steered = tokio::time::timeout(std::time::Duration::from_secs(2), async {
        loop {
            let changed = inbox.changed.notified();
            if inbox.snapshot()?.messages.iter().all(|message| {
                message.id != "check-result:second"
                    || message.delivery() == crate::input::InputDelivery::Accepted
            }) {
                return Ok::<_, anyhow::Error>(());
            }
            changed.await;
        }
    })
    .await;
    steered.context("second result never reached the resumed turn")??;
    let controller = &fixture.controller;
    let control = controller
        .coordinator
        .control
        .clone()
        .acquire_owned()
        .await?;
    let followup = "Why did that command wait?";
    let input = queued_offer_input(controller, "followup", followup, None)?;
    let offered = controller
        .exchange_owner
        .offer_steering(
            crate::exchange::SteeringDeliveryOffer {
                direct: None,
                input,
                control,
                order: Arc::new(tokio::sync::Semaphore::new(1))
                    .acquire_owned()
                    .await?,
            },
            fixture.sink.clone(),
        )
        .await?;
    fixture
        .control(MockResponseCommand::Release { id: barrier })
        .await?;
    assert!(
        !offered,
        "user prompt was steered into the older check exchange"
    );
    let exchanges = tokio::time::timeout(
        std::time::Duration::from_secs(2),
        fixture.settled_exchanges(3),
    )
    .await
    .context("queued follow-up did not start a new exchange")??;
    assert_eq!(exchanges.len(), 3);
    assert_eq!(exchanges[2].prompt, followup);
    assert_eq!(exchanges[0].id, owner);
    assert_eq!(exchanges[0].turn.len(), 2);
    assert_eq!(exchanges[1].turn.len(), 1);
    assert_eq!(exchanges[2].turn.len(), 1);
    fixture.finish().await
}

/// A result addressed to a closed exchange cannot reach another exchange's provider turn.
#[tokio::test]
async fn check_result_waits_for_its_own_exchange() -> Result<()> {
    use crate::exchange::command::{InputId, InputRevision};
    use crate::provider::mock_response::MockResponseCommand;
    let fixture = DelegatingSession::start("other-check-owner").await?;
    fixture.submit("original", "Start checks")?;
    let origin = fixture.settled_exchanges(1).await?[0].id.clone();
    let hold = fixture
        .control(MockResponseCommand::Hold {
            mode: None,
            any_session: false,
        })
        .await?;
    let barrier = hold["id"].as_str().context("mock hold")?.to_owned();
    fixture.submit("question", "What command ran?")?;
    fixture
        .control(MockResponseCommand::Wait {
            id: barrier.clone(),
        })
        .await?;
    let controller = &fixture.controller;
    let control = controller
        .coordinator
        .control
        .clone()
        .acquire_owned()
        .await?;
    submit_check_result(controller, &origin, "deferred")?;
    let inbox = &controller.observer.check_inbox;
    if crate::storage::database::EVENT_HISTORY_ACTIVE {
        drop(control);
        fixture
            .control(MockResponseCommand::Release { id: barrier })
            .await?;
        loop {
            let changed = inbox.changed.notified();
            if inbox.snapshot()?.messages.is_empty() {
                break;
            }
            changed.await;
        }
        let exchanges = fixture.settled_exchanges(2).await?;
        assert_eq!(exchanges[0].id, origin);
        assert_eq!(exchanges[0].turn.len(), 1);
        assert_eq!(exchanges[1].turn.len(), 1);
        return fixture.finish().await;
    }
    let message = inbox.snapshot()?.messages.remove(0);
    let offered = controller
        .exchange_owner
        .offer_steering(
            crate::exchange::SteeringDeliveryOffer {
                direct: None,
                input: InputRevision {
                    id: InputId::new(message.id)?,
                    revision: message.revision,
                },
                control,
                order: Arc::new(tokio::sync::Semaphore::new(1))
                    .acquire_owned()
                    .await?,
            },
            fixture.sink.clone(),
        )
        .await?;
    assert!(!offered, "another exchange accepted the result");
    assert_eq!(
        inbox.snapshot()?.messages[0].delivery(),
        crate::input::InputDelivery::Queued
    );
    fixture
        .control(MockResponseCommand::Release { id: barrier })
        .await?;
    loop {
        let changed = inbox.changed.notified();
        if inbox.snapshot()?.messages.is_empty() {
            break;
        }
        changed.await;
    }
    let exchanges = fixture.settled_exchanges(2).await?;
    assert_eq!(
        exchanges
            .iter()
            .find(|exchange| exchange.id == origin)
            .context("check owner")?
            .turn
            .len(),
        2
    );
    fixture.finish().await
}

/// A prompt submitted while the parent continues after its children steers that continuation.
///
/// The child's result continues the parent under a successor invocation of the same exchange, and
/// the steer's acceptance must be applied to that exchange rather than refused as belonging to
/// another invocation, which failed the exchange and lost the prompt.
#[tokio::test]
async fn prompt_during_the_continuation_after_children_steers_it() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestInputAcceptance, TestMessageContent, TestPromptScript, TestPromptStep,
        TestPromptTerminal,
    };
    let fixture = DelegatingSession::start("continuation-steer").await?;
    let first_turn = forge_provider_api::testing::TestHoldId::new("before-delegation")?;
    fixture
        .script(TestPromptScript {
            acceptance: TestInputAcceptance::BeforeResponse,
            steps: vec![
                TestPromptStep::Barrier {
                    id: first_turn.clone(),
                },
                TestPromptStep::ToolCall {
                    name: "agent_spawn".into(),
                    arguments: json!({"profile":"worker","text":"Inspect the sources"}),
                },
                TestPromptStep::Message {
                    content: TestMessageContent::Response,
                    text: "Waiting for the child".into(),
                },
            ],
            terminal: TestPromptTerminal::Completed,
        })
        .await?;
    fixture.submit("delegate", "Delegate an inspection")?;
    fixture
        .control(MockResponseCommand::Wait {
            id: first_turn.as_str().to_owned(),
        })
        .await?;
    // The original prompt has passed the generic hold point. Arm the hold for the next root
    // prompt while the scripted barrier still prevents it from completing.
    let hold = fixture
        .control(MockResponseCommand::Hold {
            mode: None,
            any_session: false,
        })
        .await?;
    let hold_id = hold["id"].as_str().context("hold identity")?.to_owned();
    fixture
        .control(MockResponseCommand::Release {
            id: first_turn.as_str().to_owned(),
        })
        .await?;
    let continuation = fixture
        .control(MockResponseCommand::Wait {
            id: hold_id.clone(),
        })
        .await?;
    ensure!(
        continuation["prompt"]
            .as_str()
            .is_some_and(|prompt| prompt.contains("final_answer")),
        "the held turn did not carry a managed child report: {continuation}"
    );
    fixture.submit("steer", "Also name the exported types")?;
    // Release the continuation only once the provider holds the steer, so the turn cannot end
    // before the steer reaches it and send the prompt as a later follow-up instead.
    loop {
        let changed = fixture
            .controller
            .coordinator
            .submissions
            .changed
            .notified();
        if fixture
            .controller
            .coordinator
            .submissions
            .snapshot()?
            .messages
            .iter()
            .all(|message| {
                message.id != "steer" || message.delivery() == crate::input::InputDelivery::Accepted
            })
        {
            break;
        }
        changed.await;
    }
    fixture
        .control(MockResponseCommand::Release { id: hold_id })
        .await?;
    let exchanges = fixture.settled_exchanges(1).await?;
    ensure!(
        exchanges.len() == 1,
        "the steer started a separate exchange instead of steering the continuation"
    );
    let exchange = &exchanges[0];
    ensure!(
        exchange.state() == crate::exchange::ExchangeState::Complete && exchange.turn.len() == 2,
        "the steered continuation settled {:?} after {} turns: {:?}",
        exchange.state(),
        exchange.turn.len(),
        exchange.finalization_error
    );
    ensure!(
        serde_json::to_string(exchange)?.contains("Also name the exported types"),
        "the steered prompt is not in its exchange"
    );
    fixture.finish().await
}

/// A prompt submitted while the parent waits for its children is never lost and never fails the
/// exchange, and the parent's report survives.
///
/// The prompt waits while the parent is parked and then reaches the parent with the children's
/// results as the prompt of a successor invocation. That invocation's acceptance travels under the
/// exchange's first invocation, which the foreground once refused as crossing invocations.
#[tokio::test]
async fn prompt_while_the_parent_waits_for_children_reaches_the_parent() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestInputAcceptance, TestMessageContent, TestPromptScript, TestPromptStep,
        TestPromptTerminal,
    };
    let fixture = DelegatingSession::start("parked-steer").await?;
    fixture
        .script(TestPromptScript {
            acceptance: TestInputAcceptance::BeforeResponse,
            steps: vec![
                TestPromptStep::Barrier {
                    id: forge_provider_api::testing::TestHoldId::new("before-spawn")?,
                },
                TestPromptStep::Message {
                    content: TestMessageContent::Response,
                    text: "Waiting for the child".into(),
                },
            ],
            terminal: TestPromptTerminal::Completed,
        })
        .await?;
    fixture
        .script(TestPromptScript {
            acceptance: TestInputAcceptance::BeforeResponse,
            steps: vec![TestPromptStep::Message {
                content: TestMessageContent::Response,
                text: "The child inspected the sources".into(),
            }],
            terminal: TestPromptTerminal::Completed,
        })
        .await?;
    fixture.submit("delegate", "Delegate an inspection")?;
    fixture
        .control(MockResponseCommand::Wait {
            id: "before-spawn".into(),
        })
        .await?;
    // Reserve the child for this exchange, then hold its launch while the parent settles.
    // Releasing the coordinator's hold admits the real mock child and its result.
    let mut parent = crate::storage::HistoryReader::current(&fixture.controller.data_root)?
        .latest_exchange(&fixture.session)?
        .context("delegating exchange")?;
    let coordinator = &fixture.controller.agent_coordinator;
    let spawn = crate::agent::SpawnAgentRequest {
        fork: false,
        profile: Some("worker".into()),
        access: None,
        text: "Inspect the sources".into(),
    };
    let reservation = coordinator.reserve_spawn(
        &crate::agent::AgentRequest {
            operation_id: "inspect-sources".into(),
            source: crate::agent::AgentSource::Model,
            operation: crate::agent::AgentOperation::Spawn(spawn.clone()),
        },
        &spawn,
        crate::agent::PreparedAgentSpawn::fresh(crate::agent::AgentSelection {
            builtin: None,
            forked: false,
            profile: "worker".into(),
            instructions: String::new(),
            provider: fixture
                .controller
                .provider_handle()
                .descriptor()
                .kind
                .clone(),
            model: "default".into(),
            reasoning_effort: "low".into(),
            context_window: None,
            service_tier: crate::provider::ServiceTier::Standard,
            access: Default::default(),
            approval_mode: crate::session::ApprovalMode::Ask,
        }),
        &parent.id,
        1,
    )?;
    parent.append_agent_task(&reservation.task)?;
    crate::storage::SqliteStore::open(&fixture.controller.data_root)?.admit_agent_task(
        &reservation.agent,
        &reservation.task,
        &parent,
        reservation.continuation_authorization(),
    )?;
    let launch_hold = coordinator.hold_launches()?;
    ensure!(
        matches!(reservation.commit()?, crate::agent::AgentCommit::Admitted(work) if !work.launch),
        "child must be queued"
    );
    fixture
        .control(MockResponseCommand::Release {
            id: "before-spawn".into(),
        })
        .await?;
    loop {
        let parked = coordinator.has_active_task(&parent.id)
            && crate::storage::HistoryReader::current(&fixture.controller.data_root)?
                .list_exchange(&fixture.session)?
                .first()
                .and_then(|exchange| exchange.turn.last())
                .is_some_and(|turn| {
                    matches!(turn.state(), crate::turn::TurnState::Finished { .. })
                });
        if parked {
            break;
        }
        tokio::task::yield_now().await;
    }
    fixture.submit("steer", "Also name the exported types")?;
    drop(launch_hold);
    let exchanges = fixture.settled_exchanges(1).await?;
    ensure!(
        exchanges
            .iter()
            .all(|exchange| exchange.state() == crate::exchange::ExchangeState::Complete),
        "an exchange did not complete: {:?}",
        exchanges
            .iter()
            .map(|exchange| (exchange.state(), exchange.finalization_error.clone()))
            .collect::<Vec<_>>()
    );
    let transcript = serde_json::to_string(&exchanges)?;
    ensure!(
        transcript.contains("Also name the exported types"),
        "the prompt submitted during the wait was lost"
    );
    ensure!(
        transcript.contains("The child inspected the sources"),
        "the parent's report after its children is missing"
    );
    fixture.finish().await
}

/// A prompt submitted after an exchange failed runs as the next exchange.
///
/// The failed prompt stays in the queue as a failed entry and pauses it. A new prompt resumes the
/// queue, as it does after an interrupt, so it must not wait behind the failed entry, which only an
/// explicit retry sends again.
#[tokio::test]
async fn prompt_after_a_failed_exchange_runs_and_leaves_the_failure_to_retry() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{TestInputAcceptance, TestPromptScript, TestPromptTerminal};
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let controller = receipt_test_controller(root.path()).await?;
    let session = controller.observer.session_id().to_owned();
    let control = controller
        .provider_handle()
        .mock_response_control()
        .context("mock control")?;
    control
        .dispatch(
            &session,
            MockResponseCommand::Script {
                script: TestPromptScript {
                    acceptance: TestInputAcceptance::BeforeResponse,
                    steps: vec![],
                    terminal: TestPromptTerminal::RejectedBeforeDispatch(
                        forge_provider_api::ProviderFailureKind::Runtime,
                    ),
                },
            },
        )
        .await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<_, anyhow::Error>(())
    });
    controller.attach_input(&sink).await?;
    let submit = |request: u64, id: &str, text: &str, control_revision: u64| Request {
        id: request,
        method: "session.input.apply".into(),
        params: json!({"id":format!("submit-{id}"),"control_revision":control_revision,"action":{
            "kind":"submit","message":{"id":id,"text":text,"intent":"auto"}
        }}),
    };
    controller
        .input_request(
            submit(1, "failed-prompt", "Prompt whose exchange fails", 0),
            RuntimeMethod::SessionInputApply,
            &sink,
        )
        .await
        .context("first submission")?;
    let paused = tokio::time::timeout(std::time::Duration::from_secs(2), async {
        loop {
            let snapshot = controller.coordinator.submissions.snapshot()?;
            if snapshot.messages.iter().any(|message| {
                message.id == "failed-prompt"
                    && message.delivery() == crate::input::InputDelivery::Failed
            }) {
                break Ok::<_, anyhow::Error>(snapshot);
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("the scripted failure never settled as a failed entry")??;
    assert!(paused.suspended, "the failed prompt left the queue running");
    controller
        .input_request(
            submit(
                2,
                "next-prompt",
                "Prompt after the failure",
                paused.control_revision,
            ),
            RuntimeMethod::SessionInputApply,
            &sink,
        )
        .await
        .context("second submission")?;
    tokio::time::timeout(std::time::Duration::from_secs(2), async {
        loop {
            let finished = SqliteStore::read_only(&controller.data_root)?
                .list_exchange(&session)?
                .iter()
                .any(|exchange| {
                    exchange.input_message_id.as_deref() == Some("next-prompt")
                        && exchange.is_finished()
                });
            if finished {
                break Ok::<_, anyhow::Error>(());
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("the prompt after the failure waited behind the failed entry")??;
    let snapshot = controller.coordinator.submissions.snapshot()?;
    assert!(
        snapshot
            .messages
            .iter()
            .any(|message| message.id == "failed-prompt"
                && message.delivery() == crate::input::InputDelivery::Failed),
        "the failed prompt left the queue instead of waiting for its retry: {:?}",
        snapshot.messages
    );
    controller.finish_exchange_owner().await?;
    drop(sink);
    reader.abort();
    Ok(())
}
