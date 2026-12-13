//! Deadlines and policy choices must reach both the provider and the editor.
use super::{
    Client, Context, Duration, EventFixtureProvider, Result, Value, descriptor, install, json,
    service, settled,
};
use anyhow::ensure;
use forge_harness::exchange::{Exchange, ExchangeState};
use forge_provider_api::permissions::{
    PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget,
};
use std::sync::{
    Arc,
    atomic::{AtomicUsize, Ordering},
};

/// Native item identity of the command whose approval outlasts the tool timeout.
const COMMAND_ITEM: &str = "approval-gated-command";

/// Run the first turn's approval-gated command: announce it as running, as Codex does, then ask
/// to run it and complete it with the approval's outcome.
async fn run_gated_command(
    request: &forge_provider_api::PromptRequest,
    sink: &forge_provider_api::AdapterActivityWriter,
) -> std::result::Result<(), forge_provider_api::ProviderError> {
    run_command_requesting(
        request,
        sink,
        PermissionTarget::Tool {
            target: "fixture-approval".into(),
        },
        COMMAND_ITEM,
        Some("fixture approval was not granted"),
    )
    .await
}

/// Start the fixture command, ask permission for `target`, and complete it with the answer.
async fn run_command_requesting(
    request: &forge_provider_api::PromptRequest,
    sink: &forge_provider_api::AdapterActivityWriter,
    target: PermissionTarget,
    command_item: &str,
    provider_denial: Option<&str>,
) -> std::result::Result<(), forge_provider_api::ProviderError> {
    let item_id = forge_provider_api::ItemId::new(command_item).expect("fixture item ID is valid");
    let tool_event = |event| forge_provider_api::AdapterActivity::Item {
        thread_id: request.thread_id.clone(),
        turn_id: request.turn_id.clone(),
        item_id: item_id.clone(),
        event,
    };
    for event in [
        forge_provider_api::ItemEvent::Started(forge_provider_api::ItemStart::CommandExecution(
            forge_provider_api::ToolDescriptor {
                semantics: Default::default(),
                name: "shell".into(),
                title: "Approval-gated fixture command".into(),
                arguments: forge_provider_api::InspectableArguments::new(
                    json!({"command":"fixture"}),
                ),
            },
        )),
        forge_provider_api::ItemEvent::Tool {
            event: forge_provider_api::ToolItemEvent::ExecutionStarted,
        },
    ] {
        sink.send_wait(tool_event(event)).await?;
    }
    // Open the approval after the tool deadline starts, as Codex does, so the unsuspended tool
    // deadline would expire before the approval timeout.
    tokio::time::sleep(Duration::from_secs(1)).await;
    let response = request
        .permissions
        .authorize(
            &request.scope,
            PermissionRequest {
                id: format!("fixture-approval-{}", request.turn_id),
                provider: forge_provider_fixtures::catalog()
                    .nonselectable_id()
                    .unwrap(),
                subject: PermissionSubject::Tool(item_id.clone()),
                reason: None,
                target_list: vec![target],
            },
        )
        .await;
    let outcome = match response {
        PermissionResponse::Allow => forge_provider_api::ToolOutcome::Succeeded,
        PermissionResponse::Deny { reason } => forge_provider_api::ToolOutcome::Denied {
            reason: forge_provider_api::diagnostic::SanitizedMessage::new(
                provider_denial
                    .or(reason.as_deref())
                    .unwrap_or("fixture approval was not granted"),
            )
            .expect("static diagnostic is valid"),
        },
        PermissionResponse::Cancelled => forge_provider_api::ToolOutcome::Cancelled,
    };
    sink.send_wait(tool_event(forge_provider_api::ItemEvent::Completed(
        forge_provider_api::ItemCompletion::CommandExecution(forge_provider_api::ToolCompletion {
            outcome,
            descriptor: None,
            output: None,
            changes: Default::default(),
        }),
    )))
    .await?;
    Ok(())
}

/// Complete a fixture turn normally, covering its own submission and any input steered into it.
fn completed_turn(
    request: &forge_provider_api::PromptRequest,
    steered: Vec<forge_provider_api::CoveredInput>,
) -> std::result::Result<forge_provider_api::TurnResult, forge_provider_api::ProviderError> {
    finished_turn(
        request,
        steered,
        forge_provider_api::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        },
    )
}

/// End a fixture turn with `outcome`, covering its own submission and any input steered into it.
fn finished_turn(
    request: &forge_provider_api::PromptRequest,
    steered: Vec<forge_provider_api::CoveredInput>,
    outcome: forge_provider_api::turn::TurnOutcome,
) -> std::result::Result<forge_provider_api::TurnResult, forge_provider_api::ProviderError> {
    let mut coverage = vec![forge_provider_api::CoveredInput::new(
        request.submission_id.clone(),
        request.attempt_id.clone(),
    )];
    coverage.extend(steered);
    forge_provider_api::TurnResult::new(outcome, 2, None, coverage, Vec::new(), None).map_err(
        |_| {
            forge_provider_api::ProviderError::Observation(
                forge_provider_api::ObservationFailure::Protocol,
            )
        },
    )
}

async fn wait_for_approval(client: &mut Client<'_>) -> Result<()> {
    loop {
        let frame = client.frame().await?;
        if frame["payload"]["kind"] == "approval_requested"
            || frame["event"] == "approval_requested"
        {
            return Ok(());
        }
    }
}

async fn run_expiring_approval(
    first_outcome: forge_provider_api::turn::TurnOutcome,
) -> Result<(
    Vec<Exchange>,
    Vec<forge_provider_api::forge::TurnKind>,
    Vec<String>,
)> {
    let root = tempfile::tempdir()?;
    let (continued, mut continuations) = tokio::sync::mpsc::unbounded_channel();
    let runs = Arc::new(AtomicUsize::new(0));
    let native =
        EventFixtureProvider::new(descriptor(), move |request, sink, start, _cancelled| {
            let first = runs.fetch_add(1, Ordering::AcqRel) == 0;
            let continued = continued.clone();
            async move {
                start.observed(1).await?;
                if first {
                    run_gated_command(&request, &sink).await?;
                    return finished_turn(&request, Vec::new(), first_outcome);
                }
                let _ = continued.send(request.input.kind().clone());
                completed_turn(&request, Vec::new())
            }
        });

    let _registration = install(&root, native)?;
    let service = service();
    let mut client = Client::new(&service);
    let (session, store) = client.open_session(&root).await?;
    client
        .submit(&session, "expiry", "Run the gated command")
        .await?;
    tokio::time::sleep(Duration::from_secs(3600)).await;
    let mut kinds = Vec::new();
    while let Ok(kind) = continuations.try_recv() {
        kinds.push(kind);
    }
    let exchanges = store.list_exchange(&session)?;
    let rows = client
        .transcript(&session)
        .await?
        .lines()
        .map(str::to_owned)
        .collect();
    service.sessions.shutdown(Duration::from_secs(5)).await?;
    Ok((exchanges, kinds, rows))
}

#[tokio::test(start_paused = true)]
async fn approval_expiring_inside_a_completed_turn_starts_no_continuation() -> Result<()> {
    let (exchanges, kinds, rows) =
        run_expiring_approval(forge_provider_api::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
        })
        .await?;
    let exchange = exchanges
        .iter()
        .find(|exchange| exchange.ordinal == 1)
        .context("the gated command lost its exchange")?;
    ensure!(
        exchange.state() == forge_harness::exchange::ExchangeState::Complete,
        "the tool timeout ended the gated turn as {:?}",
        exchange.state()
    );
    let resolution = serde_json::to_value(&exchange.approval_resolution)?;
    ensure!(
        resolution[0]["Resolved"]["targets"][0]["source"] == "Timeout",
        "the approval did not end through its own timeout: {resolution}"
    );
    ensure!(
        resolution[0]["Resolved"]["scope"]["Item"]["item_id"] == COMMAND_ITEM,
        "the approval was not scoped to its tool item: {resolution}"
    );
    ensure!(
        kinds.is_empty() && exchanges.len() == 1,
        "a completed turn's expiry started more turns: {kinds:?}"
    );
    let notice = rows
        .iter()
        .position(|row| row.contains("An approval timed out"))
        .with_context(|| format!("the expiry left no transcript row: {rows:#?}"))?;
    let tool = rows
        .iter()
        .position(|row| row.contains("Approval-gated fixture command"))
        .with_context(|| format!("the gated command left no tool row: {rows:#?}"))?;
    ensure!(
        tool < notice,
        "the expiry row is not beside its request: {rows:#?}"
    );
    Ok(())
}

/// A turn interrupted after the expiry continues, and the continuation says the operation did
/// not run, is not approved, and must not be performed by another route.
///
/// The guidance used to say only that the expiry "was not an explicit user rejection", and a
/// model read that as permission to run the refused command through a terminal MCP tool.
#[tokio::test(start_paused = true)]
async fn interrupted_turn_continues_with_guidance_that_forbids_other_routes() -> Result<()> {
    let (exchanges, kinds, rows) =
        run_expiring_approval(forge_provider_api::turn::TurnOutcome::Interrupted).await?;
    let [forge_provider_api::forge::TurnKind::PermissionTimeout { feedback }] = kinds.as_slice()
    else {
        anyhow::bail!(
            "the interrupted turn's expiry dispatched {kinds:?} with history {:?} and rows {rows:?}",
            exchanges.len(),
        );
    };
    for statement in [
        "fixture-approval",
        "the operation did not run",
        "It is not approved",
        "another shell, a terminal or MCP tool",
        "Continue the parts of the user's request that do not depend on it",
        "still needs the user's approval",
    ] {
        ensure!(
            feedback.contains(statement),
            "the continuation omitted {statement:?}: {feedback}"
        );
    }
    ensure!(
        !feedback.contains("not an explicit user rejection") && !feedback.contains("\nRequest\n"),
        "the continuation kept the old guidance or the human notice: {feedback}"
    );
    Ok(())
}

#[tokio::test(start_paused = true)]
async fn steering_preserves_pending_approval_until_the_selected_mode_decides_it() -> Result<()> {
    let (response, _) = resolve_pending("allow").await?;
    ensure!(
        matches!(response, PermissionResponse::Allow),
        "switching to Allow did not approve the pending request: {response:?}"
    );

    let (response, resolution) = resolve_pending("deny").await?;
    let PermissionResponse::Deny {
        reason: Some(reason),
    } = &response
    else {
        anyhow::bail!("switching to Deny did not reject the pending request: {response:?}");
    };
    ensure!(
        reason.contains("current approval mode denies")
            && reason.contains(forge_provider_api::forge::REJECT_ALL_GUIDANCE),
        "the rejection did not carry the Deny mode reason: {reason}"
    );
    // The recorded decision explains itself on the tool row, as a new request under Deny does,
    // instead of the generic "Permission denied".
    let recorded = &resolution[0]["Resolved"]["targets"][0];
    ensure!(
        recorded["source"] == "ApprovalMode"
            && recorded["decision"]["Deny"]["reason"]
                .as_str()
                .is_some_and(|reason| reason.contains("denies requests that need confirmation")),
        "the recorded mode decision kept a generic reason: {resolution}"
    );
    Ok(())
}

async fn resolve_pending(mode: &str) -> Result<(PermissionResponse, Value)> {
    let root = tempfile::tempdir()?;
    let (decided, mut decisions) = tokio::sync::mpsc::unbounded_channel();
    let (sent, mut received) = tokio::sync::mpsc::unbounded_channel();
    let runs = Arc::new(AtomicUsize::new(0));
    let attempts = runs.clone();
    let covered = Arc::new(std::sync::Mutex::new(Vec::new()));
    let accepted = covered.clone();
    let native = EventFixtureProvider::new(descriptor(), move |request, _, start, _| {
        attempts.fetch_add(1, Ordering::AcqRel);
        let decided = decided.clone();
        let covered = covered.clone();
        async move {
            start.observed(1).await?;
            let decision = request
                .permissions
                .authorize(
                    &request.scope,
                    PermissionRequest {
                        id: "steering-approval".into(),
                        provider: descriptor().kind,
                        subject: PermissionSubject::Unattached,
                        reason: None,
                        target_list: vec![PermissionTarget::Tool {
                            target: "fixture-approval".into(),
                        }],
                    },
                )
                .await;
            let _ = decided.send(decision);
            completed_turn(&request, std::mem::take(&mut *covered.lock().unwrap()))
        }
    })
    .with_steering(move |request| {
        let sent = sent.clone();
        let accepted = accepted.clone();
        async move {
            let receipt = request
                .delivery
                .receipt()
                .expect("user steer has a receipt");
            accepted
                .lock()
                .unwrap()
                .push(forge_provider_api::CoveredInput::new(
                    receipt.id().clone(),
                    receipt.attempt_id()?,
                ));
            let _ = sent.send(());
            Ok(())
        }
    });
    let _registration = install(&root, native)?;
    let service = service();
    let mut client = Client::new(&service);
    let (session, store) = client.open_session(&root).await?;
    client.submit(&session, "gated", "Run gated tool").await?;
    wait_for_approval(&mut client).await?;
    client
        .submit(&session, "steer", "Use a read-only approach")
        .await?;
    tokio::time::timeout(Duration::from_secs(2), received.recv())
        .await?
        .context("steer lost")?;
    ensure!(
        decisions.try_recv().is_err(),
        "steering cleared the approval"
    );
    client.call(Some(&session), "session.active.command.apply", json!({
        "operation_id":"mode", "action":"permission","change":{"kind":"set_approval","mode":mode}
    })).await?;
    let response = decisions.recv().await.context("no approval answer")?;
    let exchanges = settled(&store, &session, 1).await?;
    assert_eq!(runs.load(Ordering::Acquire), 1);
    assert_eq!(exchanges[0].state(), ExchangeState::Complete);
    let resolution = serde_json::to_value(&exchanges[0].approval_resolution)?;
    service.sessions.shutdown(Duration::from_secs(5)).await?;
    Ok((response, resolution))
}

#[tokio::test(start_paused = true)]
async fn tool_watchdog_reports_one_timeout_and_returns_to_idle() -> Result<()> {
    let root = tempfile::tempdir()?;
    let native = EventFixtureProvider::new(
        descriptor(),
        move |request, sink, start, mut cancelled| async move {
            start.observed(1).await?;
            let item_id =
                forge_provider_api::ItemId::new("held-command").expect("fixture item ID is valid");
            let tool_event = |event| forge_provider_api::AdapterActivity::Item {
                thread_id: request.thread_id.clone(),
                turn_id: request.turn_id.clone(),
                item_id: item_id.clone(),
                event,
            };
            for event in [
                forge_provider_api::ItemEvent::Started(
                    forge_provider_api::ItemStart::CommandExecution(
                        forge_provider_api::ToolDescriptor {
                            semantics: Default::default(),
                            name: "shell".into(),
                            title: "Held fixture command".into(),
                            arguments: forge_provider_api::InspectableArguments::new(
                                json!({"command":"held"}),
                            ),
                        },
                    ),
                ),
                forge_provider_api::ItemEvent::Tool {
                    event: forge_provider_api::ToolItemEvent::ExecutionStarted,
                },
            ] {
                sink.send_wait(tool_event(event)).await?;
            }
            while !*cancelled.borrow() {
                cancelled
                    .changed()
                    .await
                    .map_err(|_| forge_provider_api::ProviderError::Cancelled)?;
            }
            // Providers report a call their turn interrupt stopped as interrupted, not failed.
            sink.send_wait(tool_event(forge_provider_api::ItemEvent::Completed(
                forge_provider_api::ItemCompletion::CommandExecution(
                    forge_provider_api::ToolCompletion {
                        outcome: forge_provider_api::ToolOutcome::Interrupted,
                        descriptor: None,
                        output: None,
                        changes: Default::default(),
                    },
                ),
            )))
            .await?;
            finished_turn(
                &request,
                Vec::new(),
                forge_provider_api::turn::TurnOutcome::Interrupted,
            )
        },
    );
    let interrupted = Arc::new(tokio::sync::Notify::new());
    native.with_interrupt_settlement({
        let interrupted = interrupted.clone();
        move |_| {
            let interrupted = interrupted.clone();
            async move {
                interrupted.notify_one();
                Ok(())
            }
        }
    });

    let _registration = install(&root, native)?;
    let service = service();
    let mut client = Client::new(&service);
    let (session, store) = client.open_session(&root).await?;
    client
        .submit(&session, "held-command", "Run the held command")
        .await?;
    tokio::time::timeout(Duration::from_secs(800), interrupted.notified()).await?;
    let mut notices = 0;
    loop {
        let frame = client.frame().await?;
        let payload = &frame["payload"];
        if frame["event"] == "provider_event"
            && payload["kind"] == "error"
            && payload["text"]
                .as_str()
                .is_some_and(|text| text.contains("exceeded its"))
        {
            notices += 1;
        }
        if notices > 0
            && frame["event"] == "activity_changed"
            && payload["activity"]["phase"] == "idle"
        {
            break;
        }
    }
    assert_eq!(notices, 1);
    let exchanges = settled(&store, &session, 1).await?;
    assert_eq!(exchanges[0].state(), ExchangeState::Failed);
    assert_eq!(
        exchanges[0].tool_timeout[0].item_id.as_str(),
        "held-command"
    );
    let text = client.transcript(&session).await?;
    assert!(
        text.contains("Held fixture command") && text.contains("timed out after 10m"),
        "{text}"
    );
    service.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test(start_paused = true)]
async fn approval_expiry_continuation_does_not_lose_a_queued_follow_up() -> Result<()> {
    let root = tempfile::tempdir()?;
    let (delivered, mut deliveries) = tokio::sync::mpsc::unbounded_channel();
    let runs = Arc::new(AtomicUsize::new(0));
    let turn_deliveries = delivered.clone();
    // Input the provider accepted as steering, reported as covered by the turn it joined.
    let steered = Arc::new(std::sync::Mutex::new(Vec::new()));
    let turn_steered = steered.clone();
    let native =
        EventFixtureProvider::new(descriptor(), move |request, sink, start, _cancelled| {
            let first = runs.fetch_add(1, Ordering::AcqRel) == 0;
            let delivered = turn_deliveries.clone();
            let steered = turn_steered.clone();
            async move {
                start.observed(1).await?;
                if first {
                    // An interrupted turn keeps its expiry feedback for a continuation, which is
                    // the delivery the follow-up must not race.
                    run_gated_command(&request, &sink).await?;
                    return finished_turn(
                        &request,
                        std::mem::take(&mut *steered.lock().expect("steering lock")),
                        forge_provider_api::turn::TurnOutcome::Interrupted,
                    );
                } else {
                    let input =
                        serde_json::to_string(&request.input).expect("turn input serializes");
                    let _ = delivered.send(input);
                    // Keep later turns open long enough for queued input to steer into them.
                    tokio::time::sleep(Duration::from_secs(1)).await;
                }
                let steered = std::mem::take(&mut *steered.lock().expect("steering lock"));
                completed_turn(&request, steered)
            }
        })
        .with_pre_dispatch(move |request| {
            async move {
                let input = serde_json::to_string(&request.input).expect("turn input serializes");
                let continuation = input.contains("permission_timeout");
                if continuation {
                    // Hold the continuation before its send, where the readiness change lands.
                    tokio::time::sleep(Duration::from_secs(1)).await;
                }
                Ok(())
            }
        })
        .with_steering(move |request| {
            let delivered = delivered.clone();
            let steered = steered.clone();
            async move {
                if let Some(receipt) = request.delivery.receipt() {
                    steered.lock().expect("steering lock").push(
                        forge_provider_api::CoveredInput::new(
                            receipt.id().clone(),
                            receipt.attempt_id()?,
                        ),
                    );
                }
                let input =
                    serde_json::to_string(&request.input).expect("steering input serializes");
                let _ = delivered.send(input);
                Ok(())
            }
        });

    let _registration = install(&root, native)?;
    let service = service();
    let mut client = Client::new(&service);
    let (session, store) = client.open_session(&root).await?;
    client
        .submit(&session, "expiry", "Run the gated command")
        .await?;
    wait_for_approval(&mut client).await?;
    client
        .queue(&session, "follow-up", "Check the next file")
        .await?;
    tokio::time::sleep(Duration::from_secs(3600)).await;
    let mut inputs = Vec::new();
    while let Ok(input) = deliveries.try_recv() {
        inputs.push(input);
    }
    assert_eq!(
        inputs
            .iter()
            .filter(|text| text.contains("Check the next file"))
            .count(),
        1,
        "{inputs:?}"
    );
    assert!(
        store
            .list_exchange(&session)?
            .iter()
            .all(|exchange| exchange.is_finished())
    );
    service.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test(start_paused = true)]
async fn antigravity_denial_explains_policy_without_replaying_the_request() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut options = super::super::initialize(&root)?;
    options.provider.kind = forge_provider_api::ProviderId::new("antigravity")?;
    let descriptor = forge_provider_fixtures::catalog()
        .descriptor(&options.provider.kind)
        .unwrap();
    let (sent, mut received) = tokio::sync::mpsc::unbounded_channel();
    let native = EventFixtureProvider::new(descriptor, move |request, sink, start, _| {
        let sent = sent.clone();
        async move {
            start.observed(1).await?;
            let _ = sent.send(serde_json::to_string(&request.input).unwrap());
            run_command_requesting(
                &request,
                &sink,
                PermissionTarget::Command {
                    command: "Set-Content notes.txt hello".into(),
                    shell: Some(forge_shell::shell::CommandShell::PowerShell),
                },
                &format!("{COMMAND_ITEM}-{}", request.turn_id),
                None,
            )
            .await?;
            completed_turn(&request, Vec::new())
        }
    });
    let _registration = install(&root, native)?;
    let service = service();
    let mut client = Client::new(&service);
    std::fs::write(root.path().join(".forge.json"), r#"{"checks":[]}"#)?;
    let opened = service.open_session(1, options).await?;
    let session = opened.result().context("opening failed")?["session"]["id"]
        .as_str()
        .context("session missing")?;
    service
        .sessions
        .start_provider_session(session, &client.sink)
        .await?;
    client.submit(session, "denial", "Write the notes").await?;
    tokio::time::sleep(Duration::from_secs(60)).await;
    let original = received.try_recv()?;
    let feedback = received.try_recv().context("missing denial continuation")?;
    ensure!(original.contains("Write the notes"));
    ensure!(
        !feedback.contains("Write the notes")
            && feedback.contains("writes files through the shell"),
        "{feedback}"
    );
    ensure!(received.try_recv().is_err(), "a repeated denial looped");
    let text = client.transcript(session).await?;
    ensure!(
        text.contains("Denied by Harness policy")
            && text.contains("writes files through the shell")
            && !text.contains("fixture approval was not granted"),
        "{text}"
    );
    service.sessions.shutdown(Duration::from_secs(5)).await
}
