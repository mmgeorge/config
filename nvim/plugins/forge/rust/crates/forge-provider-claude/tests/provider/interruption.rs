use super::*;

#[tokio::test]
async fn terminating_the_adapter_closes_all_active_bindings() {
    let directory = tempfile::tempdir().unwrap();
    let launcher =
        PeerLauncher::new(|| Box::new(|frame| user_uuid(frame).map(|id| first_reply(&[id]))));
    let (provider, mut first) = open(launcher, directory.path()).await;
    let mut sibling = session_request(directory.path());
    sibling.thread_id = forge_provider_api::testing::root_thread("sibling");
    let mut second = provider
        .thread_open(operation_context(), sibling)
        .await
        .unwrap();
    let prompt = |owner, binding: &forge_provider_api::BindingId, turn| {
        owner_prompt(
            owner,
            binding,
            turn,
            receipt(turn),
            forge_provider_api::permissions::PermissionResponse::Allow,
        )
    };
    for (owner, session) in [("claude-owner", &mut first), ("sibling", &mut second)] {
        let binding = &session.binding.id;
        provider
            .turn_start(
                operation_context(),
                binding,
                prompt(owner, binding, "active"),
            )
            .await
            .unwrap();
        until_message(&mut session.events).await;
    }

    provider.terminate(operation_context()).await.unwrap();

    for (owner, binding) in [
        ("claude-owner", &first.binding.id),
        ("sibling", &second.binding.id),
    ] {
        assert!(
            provider
                .turn_start(
                    operation_context(),
                    binding,
                    prompt(owner, binding, "later")
                )
                .await
                .is_err()
        );
    }
    provider.shutdown(operation_context()).await.unwrap();
}

fn follow_up(
    binding: &forge_provider_api::BindingId,
    turn: &str,
) -> forge_provider_api::PromptRequest {
    let mut request = prompt_request(
        binding,
        turn,
        receipt(turn),
        forge_provider_api::permissions::PermissionResponse::Allow,
    );
    request.input = forge_provider_api::forge::TurnInput::user(
        forge_provider_api::input::PromptInput::Text("again".into()),
    );
    request
}

async fn assert_binding_usable(
    provider: &ClaudeProvider,
    opened: &mut forge_provider_api::OpenedSession,
    turn: &str,
) {
    let binding = &opened.binding.id;
    provider
        .turn_start(operation_context(), binding, follow_up(binding, turn))
        .await
        .unwrap();
    let (events, completed) = until_completed(&mut opened.events).await;
    assert_eq!(streamed_text(&events), "answer");
    assert!(matches!(
        completed.result().outcome(),
        forge_provider_api::turn::TurnOutcome::Completed { .. }
    ));
}

/// Interruption sends `interrupt` with queued steers cancelled, and the aborted result ends the
/// turn as interrupted.
#[tokio::test]
async fn interrupt_ends_the_turn_as_interrupted() {
    use forge_provider_api::message::{FinishedItem, ItemEvent, MessageOutcome};

    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| {
        Box::new(move |frame| {
            if let Some(uuid) = user_uuid(frame) {
                let mut frames = vec![lifecycle(&uuid, "queued"), lifecycle(&uuid, "started")];
                frames.extend(text_message("msg-1", &["partial"]));
                return Some(frames);
            }
            if frame.request.subtype == "interrupt" {
                let mut interrupted = result_interrupted();
                interrupted
                    .turn_result()
                    .errors
                    .push("interrupted failure".into());
                return Some(vec![
                    success(frame.request_id.clone(), ControlResult::Acknowledged {}),
                    interrupted,
                ]);
            }
            None
        })
    });
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    let binding = opened.binding.id.clone();
    let scope = start_prompt(&provider, &binding, "turn-1").await;
    until_message(&mut opened.events).await;
    interrupt(&provider, &binding, scope).await;
    let (events, completed) = until_completed(&mut opened.events).await;
    assert_eq!(completed.result().failure_message(), None);

    assert_eq!(
        completed.result().outcome(),
        forge_provider_api::turn::TurnOutcome::Interrupted
    );
    assert_eq!(classifications(&events), ["Known(Response)"]);
    let outcomes = events
        .iter()
        .filter_map(|event| match event {
            forge_provider_api::ProviderEvent::Item {
                event: ItemEvent::Completed(FinishedItem::AgentMessage(snapshot)),
                ..
            } => Some((snapshot.text.as_str(), snapshot.outcome)),
            _ => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(outcomes, [("partial", MessageOutcome::Interrupted)]);
    let interrupt = launcher
        .frames("control_request")
        .into_iter()
        .find(|frame| frame.request.subtype == "interrupt")
        .unwrap();
    assert!(interrupt.request.cancel_queued);
    provider.shutdown(operation_context()).await.unwrap();
}

/// The CLI closes a running tool with an error result when the client interrupts the turn.
///
/// That result reports no failure of the tool itself, so the tool ends as interrupted, as the
/// tools the CLI leaves without any result do.
#[tokio::test]
async fn interrupted_tool_result_ends_the_tool_as_interrupted() {
    use forge_provider_api::message::{FinishedItem, ItemEvent, ItemStart};
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| {
        Box::new(move |frame| {
            if let Some(uuid) = user_uuid(frame) {
                return Some(vec![
                    lifecycle(&uuid, "queued"),
                    lifecycle(&uuid, "started"),
                    Reply::tool_start(),
                ]);
            }
            if frame.request.subtype == "interrupt" {
                let mut aborted = result_interrupted();
                aborted.turn_result().terminal_reason = Some("aborted_tools");
                return Some(vec![
                    success(frame.request_id.clone(), ControlResult::Acknowledged {}),
                    Reply::tool_interrupted(),
                    aborted,
                ]);
            }
            None
        })
    });
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    let binding = opened.binding.id.clone();
    let scope = start_prompt(&provider, &binding, "turn-1").await;
    loop {
        let envelope = opened.events.recv().await.unwrap().unwrap();
        if matches!(
            envelope.event,
            forge_provider_api::ProviderEvent::Item {
                event: ItemEvent::Started(ItemStart::CommandExecution(_)),
                ..
            }
        ) {
            break;
        }
    }
    interrupt(&provider, &binding, scope).await;
    let (events, completed) = until_completed(&mut opened.events).await;

    assert_eq!(
        completed.result().outcome(),
        forge_provider_api::turn::TurnOutcome::Interrupted
    );
    let outcomes = events
        .iter()
        .filter_map(|event| match event {
            forge_provider_api::ProviderEvent::Item {
                event: ItemEvent::Completed(FinishedItem::CommandExecution(snapshot)),
                ..
            } => Some(snapshot.outcome.clone()),
            _ => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(
        outcomes,
        [forge_provider_api::tool::ToolOutcome::Interrupted]
    );
    provider.shutdown(operation_context()).await.unwrap();
}

/// Refuse a prompt whose stop arrived before the provider first polled it.
#[tokio::test]
async fn stop_before_the_first_poll_sends_nothing() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| answering_peer(&["answer"]));
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    let binding = opened.binding.id.clone();
    let request = follow_up(&binding, "unsent");
    let scope = request.scope.clone();
    let prompt = provider.turn_start(operation_context(), &binding, request);
    let stopped = provider
        .turn_interrupt(operation_context(), &binding, cancel_request(scope))
        .await;

    // The binding never held this turn, so the stop has no turn to report on.
    assert!(matches!(
        stopped,
        Err(ProviderError::Failure { failure, .. })
            if failure.kind() == forge_provider_api::ProviderErrorKind::WrongInvocation
    ));
    assert!(matches!(
        prompt.await,
        Err(ProviderError::InputNotConsumed(Some(_)))
    ));
    assert!(launcher.frames("user").is_empty());
    assert_binding_usable(&provider, &mut opened, "next").await;
    provider.shutdown(operation_context()).await.unwrap();
}

/// Start an answer that never ends and ignore the interrupt.
fn wedged_peer() -> PeerHandler {
    Box::new(|frame| {
        if let Some(uuid) = user_uuid(frame) {
            return Some(first_reply(&[uuid]));
        }
        (frame.request.subtype == "interrupt").then(Vec::new)
    })
}

/// Settle the running turn when its binding closes while a stop waits for it.
#[tokio::test(start_paused = true)]
async fn close_racing_a_turn_settles_it() {
    let directory = tempfile::tempdir().unwrap();
    let (provider, mut opened) = open(PeerLauncher::new(wedged_peer), directory.path()).await;
    let binding = opened.binding.id.clone();
    let scope = start_prompt(&provider, &binding, "raced").await;
    until_message(&mut opened.events).await;

    // The bound is shorter than the interrupt grace, so only the close can end the turn.
    let (closed, _) = tokio::time::timeout(std::time::Duration::from_secs(5), async {
        tokio::join!(
            provider.thread_close(operation_context(), &binding),
            provider.turn_interrupt(operation_context(), &binding, cancel_request(scope)),
        )
    })
    .await
    .expect("the close ends the turn and its stop");
    closed.unwrap();
    assert!(
        provider
            .turn_start(operation_context(), &binding, follow_up(&binding, "late"))
            .await
            .is_err()
    );
    provider.shutdown(operation_context()).await.unwrap();
}

/// Settle the turn when the CLI exits while a close collects it.
#[tokio::test(start_paused = true)]
async fn cli_exit_during_close_settles_the_turn() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(wedged_peer);
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    let binding = opened.binding.id.clone();
    let scope = start_prompt(&provider, &binding, "orphaned").await;
    until_message(&mut opened.events).await;

    let mut close = Box::pin(provider.thread_close(operation_context(), &binding));
    tokio::select! {
        biased;
        closed = &mut close => panic!("the close did not wait for the CLI: {closed:?}"),
        () = std::future::ready(()) => {},
    }
    launcher.exit();
    // The uncertain turn stays its stop's error. It does not fail a close that collected the CLI.
    tokio::time::timeout(std::time::Duration::from_secs(5), async {
        close.await.unwrap();
        let _ = provider
            .turn_interrupt(operation_context(), &binding, cancel_request(scope))
            .await;
    })
    .await
    .expect("the exit ends the turn and the close");
    provider.shutdown(operation_context()).await.unwrap();
}

/// A CLI that never answers an interrupt cannot leave the turn running forever.
#[tokio::test(start_paused = true)]
async fn unanswered_interrupt_ends_the_turn() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| {
        Box::new(move |frame| {
            if let Some(uuid) = user_uuid(frame) {
                let mut frames = vec![lifecycle(&uuid, "queued"), lifecycle(&uuid, "started")];
                frames.extend(text_message("msg-1", &["partial"]));
                return Some(frames);
            }
            // The wedged CLI ignores the interrupt request entirely.
            (frame.request.subtype == "interrupt").then(Vec::new)
        })
    });
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    let binding = opened.binding.id.clone();
    let scope = start_prompt(&provider, &binding, "turn-1").await;
    until_message(&mut opened.events).await;
    let interrupt = provider.turn_interrupt(operation_context(), &binding, cancel_request(scope));
    let ended = async {
        loop {
            match opened.events.recv().await {
                Ok(Some(envelope)) => {
                    if let forge_provider_api::ProviderEvent::Turn {
                        event: forge_provider_api::TurnEvent::Completed(_),
                        ..
                    } = envelope.event
                    {
                        return "completed";
                    }
                }
                // Invalidation closes the binding's observation; Harness restarts the provider.
                Ok(None) | Err(_) => return "invalidated",
            }
        }
    };
    let (_, ended) = tokio::join!(interrupt, ended);

    assert_eq!(ended, "invalidated");
    let request = follow_up(&binding, "turn-2");
    assert!(
        provider
            .turn_start(operation_context(), &binding, request)
            .await
            .is_err()
    );
    provider.shutdown(operation_context()).await.unwrap();
}

/// Answer the first `get_context_usage` request, the startup instruction query, and leave every
/// later one unanswered, as a CLI whose context accounting hangs does.
fn context_query_hangs_after_startup(prompt: PeerHandler) -> PeerHandler {
    let mut prompt = prompt;
    let mut answered = false;
    Box::new(move |frame| {
        if frame.request.subtype == "get_context_usage" {
            if std::mem::replace(&mut answered, true) {
                return Some(Vec::new());
            }
            return None;
        }
        prompt(frame)
    })
}

/// A turn whose `result` arrived completes although the context-usage query after it never
/// returns.
///
/// The figure only decorates the status line, so the turn completes and classifies its reply as
/// the response without it. The outer bound fails the test instead of hanging it.
#[tokio::test(start_paused = true)]
async fn completed_turn_does_not_wait_for_an_unanswered_context_query() {
    let directory = tempfile::tempdir().unwrap();
    let launcher =
        PeerLauncher::new(|| context_query_hangs_after_startup(answering_peer(&["ready"])));
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    let binding = opened.binding.id.clone();
    start_prompt(&provider, &binding, "turn-1").await;
    let (events, completed) = tokio::time::timeout(
        std::time::Duration::from_secs(60),
        until_completed(&mut opened.events),
    )
    .await
    .expect("the turn completes without its context usage");

    assert_eq!(classifications(&events), ["Known(Response)"]);
    assert_eq!(
        completed.result().outcome(),
        forge_provider_api::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnEndReason::Normal
        }
    );
    assert_eq!(context_queries(&launcher), 2);
    provider.shutdown(operation_context()).await.unwrap();
}

/// An interrupt that arrives after the CLI's `result`, while the adapter still finishes the turn,
/// ends the interrupt operation promptly.
///
/// No `interrupt` request is needed, because the CLI already ended its turn; the interrupt only
/// abandons the context-usage query. The outer bound is shorter than that query's own deadline.
#[tokio::test(start_paused = true)]
async fn interrupt_after_the_result_abandons_the_context_query() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| {
        context_query_hangs_after_startup(Box::new(|frame| {
            if frame.request.subtype == "interrupt" {
                return Some(Vec::new());
            }
            answering_peer(&["ready"])(frame)
        }))
    });
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    let binding = opened.binding.id.clone();
    let scope = start_prompt(&provider, &binding, "turn-1").await;
    while context_queries(&launcher) < 2 {
        tokio::time::sleep(std::time::Duration::from_millis(1)).await;
    }
    tokio::time::timeout(
        std::time::Duration::from_secs(1),
        provider.turn_interrupt(unbounded_context(), &binding, cancel_request(scope)),
    )
    .await
    .expect("the interrupt ends before the context query's deadline")
    .unwrap();
    let (_, completed) = until_completed(&mut opened.events).await;

    assert_eq!(
        completed.result().outcome(),
        forge_provider_api::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnEndReason::Normal
        }
    );
    assert!(
        launcher
            .frames("control_request")
            .iter()
            .all(|frame| frame.request.subtype != "interrupt")
    );
    provider.shutdown(operation_context()).await.unwrap();
}

/// A steer the CLI never acknowledges cannot hold an interrupted turn open.
///
/// The CLI answers the interrupt and ends its turn, but the steer's acknowledgement wait keeps the
/// steering boundary that ends the turn. The interrupt bounds that wait by the interrupt grace
/// period, as it bounds a prompt's, and the steer fails because its consumption is unknown.
#[tokio::test(start_paused = true)]
async fn unacknowledged_steer_cannot_outlive_its_interrupt() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| {
        let mut prompted = false;
        Box::new(move |frame| {
            if frame.request.subtype == "interrupt" {
                return Some(vec![
                    success(frame.request_id.clone(), ControlResult::Acknowledged {}),
                    result_interrupted(),
                ]);
            }
            let uuid = user_uuid(frame)?;
            if std::mem::replace(&mut prompted, true) {
                // The wedged CLI never acknowledges the steer.
                return Some(Vec::new());
            }
            let mut frames = vec![lifecycle(&uuid, "queued"), lifecycle(&uuid, "started")];
            frames.extend(text_message("msg-1", &["partial"]));
            Some(frames)
        })
    });
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    let binding = opened.binding.id.clone();
    let scope = start_prompt(&provider, &binding, "turn-1").await;
    until_message(&mut opened.events).await;
    let steer = tokio::spawn({
        let provider = provider.clone();
        let binding = binding.clone();
        let scope = scope.clone();
        async move {
            provider
                .turn_steer(
                    unbounded_context(),
                    &binding,
                    steering_request(scope, "more", "steer"),
                )
                .await
        }
    });
    while launcher.frames("user").len() < 2 {
        tokio::time::sleep(std::time::Duration::from_millis(1)).await;
    }
    let interrupted = tokio::time::timeout(
        std::time::Duration::from_secs(60),
        provider.turn_interrupt(unbounded_context(), &binding, cancel_request(scope)),
    )
    .await;

    assert!(interrupted.is_ok(), "the interrupt operation ended");
    assert!(steer.await.unwrap().is_err());
    provider.shutdown(operation_context()).await.unwrap();
}

/// Interrupting an input the CLI has queued but not started ends the turn without a `result`.
///
/// A CLI that is still starting, as after a resume or a fork, queues the first input. An interrupt
/// then cancels that input: the CLI reports `command_lifecycle cancelled`, lists the input in the
/// interrupt response, and prints no `result`, because no turn ever ran. The paused clock runs the
/// interrupt grace period out at once, so a binding that waited for a `result` is invalidated here
/// and refuses the second turn.
#[tokio::test(start_paused = true)]
async fn interrupting_a_queued_input_ends_the_turn_and_keeps_the_binding() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| {
        let mut queued_input: Option<String> = None;
        let mut cancelled = false;
        Box::new(move |frame| {
            if let Some(uuid) = user_uuid(frame) {
                if !cancelled {
                    queued_input = Some(uuid.clone());
                    return Some(vec![lifecycle(&uuid, "queued")]);
                }
                let mut frames = vec![lifecycle(&uuid, "queued"), lifecycle(&uuid, "started")];
                frames.extend(text_message("msg-1", &["answer"]));
                frames.push(result_success());
                frames.push(lifecycle(&uuid, "completed"));
                return Some(frames);
            }
            if frame.request.subtype == "interrupt" {
                cancelled = true;
                let uuid = queued_input
                    .clone()
                    .expect("the interrupt follows an input");
                return Some(vec![
                    lifecycle(&uuid, "cancelled"),
                    success(
                        frame.request_id.clone(),
                        ControlResult::Cancelled {
                            still_queued: [],
                            cancelled: [uuid],
                        },
                    ),
                ]);
            }
            None
        })
    });
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    let binding = opened.binding.id.clone();
    let queued_receipt = receipt("first");
    let request = prompt_request(
        &binding,
        "turn-1",
        queued_receipt.clone(),
        forge_provider_api::permissions::PermissionResponse::Allow,
    );
    let scope = request.scope.clone();
    // `turn_start` returns once the turn starts natively, which this input never does.
    let start = pending_start(&provider, &binding, operation_context(), request);
    while !queued_receipt.state.lock().unwrap().accepted {
        tokio::task::yield_now().await;
    }

    interrupt(&provider, &binding, scope).await;
    assert!(
        matches!(start.await.unwrap(), Err(ProviderError::Cancelled)),
        "the cancelled input started no turn"
    );

    assert_binding_usable(&provider, &mut opened, "turn-2").await;
    provider.shutdown(operation_context()).await.unwrap();
}

/// Interrupting a prompt that is still held before dispatch reports the turn collected.
///
/// The host holds every prompt before dispatch until its baseline checkpoint is captured, and the
/// adapter installs the turn's collector before that hold. A cancel that arrives during the hold
/// ends the turn as a pre-dispatch rejection: nothing was written to the CLI, so no native turn
/// exists and the interrupt has nothing left to stop. Reporting that rejection as an interrupt
/// failure made the host treat the stop as uncertain and restart a healthy provider. The second
/// prompt covers the journal the host has already retired, which refuses the adapter's rejection
/// record.
#[tokio::test]
async fn interrupting_a_prompt_held_before_dispatch_reports_it_collected() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| answering_peer(&["answer"]));
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    let binding = opened.binding.id.clone();
    for (turn, retired) in [("turn-1", false), ("turn-2", true)] {
        let held_receipt = receipt(turn);
        held_receipt.state.lock().unwrap().retired = retired;
        let guard = Arc::new(HeldTurnGuard::default());
        let mut request = prompt_request(
            &binding,
            turn,
            held_receipt,
            forge_provider_api::permissions::PermissionResponse::Allow,
        );
        request.turn_guard = guard.clone();
        let scope = request.scope.clone();
        let start = pending_start(&provider, &binding, operation_context(), request);
        guard.entered.notified().await;

        interrupt(&provider, &binding, scope).await;
        assert!(
            start.await.unwrap().is_err(),
            "{turn}: the cancelled prompt reported acceptance"
        );
        assert!(
            launcher.frames("user").is_empty(),
            "{turn}: the cancelled prompt reached the CLI"
        );
    }

    assert_binding_usable(&provider, &mut opened, "turn-3").await;
    provider.shutdown(operation_context()).await.unwrap();
}

/// A CLI that never acknowledges an input cannot keep that input's interrupt waiting forever.
///
/// A frozen CLI receives the prompt and reports nothing, so the prompt worker is still waiting for
/// the CLI to acknowledge the prompt when the interrupt arrives. The interrupt bounds that wait by
/// the interrupt grace period and then invalidates the binding, as it does for a CLI that ignores
/// an interrupt during a turn. The paused clock runs both that period and this test's outer bound
/// out at once.
#[tokio::test(start_paused = true)]
async fn unacknowledged_input_cannot_outlive_its_interrupt() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| {
        Box::new(move |frame| {
            // The frozen CLI reads the prompt and the interrupt and answers neither.
            (user_uuid(frame).is_some() || frame.request.subtype == "interrupt").then(Vec::new)
        })
    });
    let (provider, _opened) = open(launcher.clone(), directory.path()).await;
    let binding = _opened.binding.id.clone();
    let request = prompt_request(
        &binding,
        "turn-1",
        receipt("first"),
        forge_provider_api::permissions::PermissionResponse::Allow,
    );
    let scope = request.scope.clone();
    // Harness gives a turn start no deadline, so only the interrupt can end this wait.
    let start_context = unbounded_context();
    let start = pending_start(&provider, &binding, start_context, request);
    while launcher.frames("user").is_empty() {
        tokio::task::yield_now().await;
    }

    let interrupt = provider.turn_interrupt(operation_context(), &binding, cancel_request(scope));
    let started = tokio::time::timeout(std::time::Duration::from_secs(120), async {
        let _ = interrupt.await;
        start.await.unwrap()
    })
    .await
    .expect("the unacknowledged prompt outlived its interrupt");
    assert!(
        started.is_err(),
        "a prompt the CLI never acknowledged started"
    );

    let request = follow_up(&binding, "turn-2");
    assert!(
        provider
            .turn_start(operation_context(), &binding, request)
            .await
            .is_err(),
        "the binding of a frozen CLI accepted another turn"
    );
    provider.shutdown(operation_context()).await.unwrap();
}
