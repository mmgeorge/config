//! Deadlines and policy choices must reach both the provider and the editor.
use crate::{Client, descriptor, settled};
use crate::fixtures::normal_turn_outcome;
use forge_harness::error::{Context, Result};
use std::time::Duration;
use forge_test::provider::EventFixtureProvider;
use forge_harness::error::ensure;
use forge_harness::protocol::configuration::{PermissionChange, PermissionCommand};
use forge_harness::session::provider::{
    ApprovalDecisionSource, ApprovalScope, PermissionApprovalEvent, PermissionApprovalResolution,
    PermissionDecision,
};
use forge_harness::session::{Exchange, ExchangeState};
use forge_provider_api::permissions::{
    PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget,
};
use forge_provider_api::{
    AdapterActivityWriter, ItemId, PromptRequest, ProviderError, ToolOutcome, forge::TurnKind,
    turn::TurnOutcome,
};
use std::sync::{
    Arc,
    atomic::{AtomicUsize, Ordering},
};

/// Native item identity of the command awaiting approval.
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
    let item_id = ItemId::new(command_item).expect("fixture item ID is valid");
    start_command(request, sink, &item_id).await?;
    // The provider can announce a tool before requesting permission.
    tokio::time::sleep(Duration::from_secs(1)).await;
    let response = request
        .permissions
        .authorize(
            &request.scope,
            PermissionRequest {
                id: format!("fixture-approval-{}", request.turn_id),
                provider: forge_test::provider::catalog().nonselectable_id().unwrap(),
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
    finish_command(request, sink, &item_id, outcome).await
}

fn command_event(
    request: &PromptRequest,
    item_id: &ItemId,
    event: forge_provider_api::ItemEvent,
) -> forge_provider_api::AdapterActivity {
    forge_provider_api::AdapterActivity::Item {
        thread_id: request.thread_id.clone(),
        turn_id: request.turn_id.clone(),
        item_id: item_id.clone(),
        event,
    }
}

async fn start_command(
    request: &PromptRequest,
    sink: &AdapterActivityWriter,
    item_id: &ItemId,
) -> Result<(), ProviderError> {
    use forge_provider_api::{
        InspectableArguments, ItemEvent, ItemStart, ToolDescriptor, ToolItemEvent,
    };
    let command = ToolDescriptor {
        semantics: forge_provider_api::tool::ToolSemantics::Command {
            text: "fixture".into(),
            shell: None,
            directory: None,
        },
        name: "shell".into(),
        title: "Approval-gated fixture command".into(),
        arguments: InspectableArguments::empty(),
    };
    for event in [
        ItemEvent::Started(ItemStart::CommandExecution(command)),
        ItemEvent::Tool {
            event: ToolItemEvent::ExecutionStarted,
        },
    ] {
        sink.send_wait(command_event(request, item_id, event))
            .await?;
    }
    Ok(())
}

async fn finish_command(
    request: &PromptRequest,
    sink: &AdapterActivityWriter,
    item_id: &ItemId,
    outcome: ToolOutcome,
) -> Result<(), ProviderError> {
    use forge_provider_api::{FinishedItem, ItemEvent, ToolSnapshot};
    let event = ItemEvent::Completed(FinishedItem::CommandExecution(ToolSnapshot {
        outcome,
        descriptor: None,
        output: None,
        changes: Default::default(),
    }));
    sink.send_wait(command_event(request, item_id, event))
        .await?;
    Ok(())
}

fn completed_turn(
    request: &PromptRequest,
    steered: Vec<forge_provider_api::CoveredInput>,
) -> Result<forge_provider_api::TurnResult, ProviderError> {
    finished_turn(request, steered, normal_turn_outcome())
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
            forge_provider_api::ProviderError::Execution(
                forge_provider_api::ExecutionError::InvalidRequiredEvent,
            )
        },
    )
}

async fn wait_for_approval(client: &mut Client) -> Result<()> {
    use serde::Deserialize;
    #[derive(Deserialize)]
    struct ApprovalUpdate {
        kind: Option<String>,
    }
    client
        .wait_for_event::<Option<ApprovalUpdate>>(|event, update| {
            event == "approval_requested"
                || update.as_ref().and_then(|payload| payload.kind.as_deref())
                    == Some("approval_requested")
        })
        .await?;
    Ok(())
}

fn resolution(exchange: &Exchange) -> Result<&PermissionApprovalResolution> {
    let [PermissionApprovalEvent::Resolved(decision)] = exchange.approval_resolution.as_slice()
    else {
        forge_harness::bail!("expected one decision: {:?}", exchange.approval_resolution);
    };
    Ok(decision)
}

async fn run_expiring_approval(
    first_outcome: forge_provider_api::turn::TurnOutcome,
) -> Result<(
    Vec<Exchange>,
    Vec<forge_provider_api::forge::TurnKind>,
    Vec<String>,
)> {
    let (mut test, mut continuations) = expiring_approval(first_outcome).await?;
    let session = &test.session;
    let client = &mut test.client;
    tokio::time::sleep(Duration::from_secs(3600)).await;
    let mut kinds = Vec::new();
    while let Ok(input) = continuations.try_recv() {
        kinds.push(input.kind().clone());
    }
    let exchanges = test.store.list_exchange(session)?;
    let rows = client
        .transcript(session)
        .await?
        .lines()
        .map(str::to_owned)
        .collect();
    test.shutdown().await?;
    Ok((exchanges, kinds, rows))
}

#[tokio::test(start_paused = true)]
async fn approval_expiring_inside_a_completed_turn_starts_no_continuation() -> Result<()> {
    let (exchanges, kinds, rows) = run_expiring_approval(normal_turn_outcome()).await?;
    assert!(kinds.is_empty(), "unexpected continuations: {kinds:?}");
    let [exchange] = exchanges.as_slice() else {
        forge_harness::bail!("expected one exchange, got {}", exchanges.len());
    };
    assert_eq!(exchange.state(), ExchangeState::Complete);
    let decision = resolution(exchange)?;
    assert!(matches!(
        decision.targets[0].source,
        ApprovalDecisionSource::Timeout
    ));
    assert!(
        matches!(&decision.scope, ApprovalScope::Item { item_id, .. } if item_id.as_str() == COMMAND_ITEM)
    );

    let row = |text: &str| {
        rows.iter()
            .position(|row| row.contains(text))
            .with_context(|| format!("missing {text:?} in {rows:#?}"))
    };
    assert!(
        row("Approval-gated fixture command")? < row("An approval timed out")?,
        "{rows:#?}"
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
    let (_, kinds, _) = run_expiring_approval(TurnOutcome::Interrupted).await?;
    let [TurnKind::PermissionTimeout { feedback }] = kinds.as_slice() else {
        forge_harness::bail!("expected a single timeout continuation: {kinds:?}");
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
async fn stop_rejects_a_late_persistent_approval() -> Result<()> {
    use forge_harness::protocol::approval::{ApprovalAnswer, PermissionApprovalRequest, Resolve};

    #[derive(serde::Deserialize)]
    struct Review {
        kind: String,
        data: PermissionApprovalRequest,
    }

    let providers = crate::MockProvider::default();
    let (native, mut turns) = forge_test::provider::held_provider(descriptor());
    providers.session(crate::with_models(native));
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    let prompt = test.submit("Inspect the inventory").await?;
    let turn = turns.recv().await.context("missing inventory turn")?;
    let request = PermissionRequest {
        id: "inventory-approval".into(),
        provider: descriptor().kind,
        subject: PermissionSubject::Unattached,
        reason: None,
        target_list: vec![PermissionTarget::Tool {
            target: "fixture-inventory".into(),
        }],
    };
    let callback = turn
        .request
        .permissions
        .authorize(&turn.request.scope, request);
    tokio::pin!(callback);
    let pending = tokio::select! {
        result = &mut callback => panic!("permission resolved before review: {result:?}"),
        review = test.client.wait_for_event::<Review>(|_, update| update.kind == "approval_requested") => review?.data,
    };
    test.client.cancel_turn(&test.session).await?;
    assert!(matches!(callback.await, PermissionResponse::Cancelled));
    let late = test
        .client
        .rpc_response(
            Some(&test.session),
            Resolve {
                approval_id: pending.request_id.into(),
                answer_list: vec![ApprovalAnswer {
                    item_id: pending.targets[0].target_id.as_str().into(),
                    choice_id: "allow_exact".into(),
                }],
            },
        )
        .await
        .expect_err("the retired approval must be rejected at dispatch");
    assert!(
        format!("{late:#}").contains("no longer pending"),
        "{late:#}"
    );
    assert_eq!(
        test.settled(&prompt).await?.state(),
        ExchangeState::Cancelled
    );
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn steering_preserves_pending_approval_until_the_selected_mode_decides_it() -> Result<()> {
    let (response, _) = resolve_pending(forge_harness::session::ApprovalMode::Allow).await?;
    assert!(
        matches!(response, PermissionResponse::Allow),
        "{response:?}"
    );

    let (response, exchange) = resolve_pending(forge_harness::session::ApprovalMode::Deny).await?;
    let PermissionResponse::Deny {
        reason: Some(reason),
    } = &response
    else {
        forge_harness::bail!("expected a denial with a reason: {response:?}");
    };
    assert!(reason.contains("current approval mode denies"), "{reason}");
    assert!(
        reason.contains(forge_provider_api::forge::REJECT_ALL_GUIDANCE),
        "{reason}"
    );
    let recorded = &resolution(&exchange)?.targets[0];
    assert!(matches!(
        recorded.source,
        ApprovalDecisionSource::ApprovalMode
    ));
    let PermissionDecision::Deny { reason, .. } = &recorded.decision else {
        forge_harness::bail!("expected a saved denial: {recorded:?}");
    };
    assert!(
        reason
            .as_str()
            .contains("denies requests that need confirmation"),
        "{recorded:?}"
    );
    Ok(())
}

async fn resolve_pending(
    mode: forge_harness::session::ApprovalMode,
) -> Result<(PermissionResponse, Exchange)> {
    let providers = crate::MockProvider::default();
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
            start.publish_started(1).await?;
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
                .source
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
    providers.session(crate::with_models(native));
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    let session = &test.session;
    let client = &mut test.client;
    client.submit(session, "gated", "Run gated tool").await?;
    wait_for_approval(client).await?;
    client
        .submit(session, "steer", "Use a read-only approach")
        .await?;
    tokio::time::timeout(Duration::from_secs(2), received.recv())
        .await?
        .context("steer lost")?;
    ensure!(
        decisions.try_recv().is_err(),
        "steering cleared the approval"
    );
    client
        .rpc(
            Some(session),
            PermissionCommand::identified("mode", PermissionChange::SetApproval { mode }),
        )
        .await?;
    let response = decisions.recv().await.context("no approval answer")?;
    let exchanges = settled(&test.store, session, 1).await?;
    assert_eq!(runs.load(Ordering::Acquire), 1);
    assert_eq!(exchanges[0].state(), ExchangeState::Complete);
    let exchange = exchanges.into_iter().next().context("missing exchange")?;
    test.shutdown().await?;
    Ok((response, exchange))
}

#[tokio::test(start_paused = true)]
async fn incomplete_observation_does_not_interrupt_successful_retry() -> Result<()> {
    let providers = crate::MockProvider::default();
    let (result, mut outcome) = tokio::sync::mpsc::unbounded_channel();
    let native =
        EventFixtureProvider::new(descriptor(), move |request, sink, start, mut cancelled| {
            let result = result.clone();
            async move {
                start.publish_started(1).await?;
                let first = ItemId::new("initial-operation").expect("valid item ID");
                start_command(&request, &sink, &first).await?;
                let decision = request
                    .permissions
                    .authorize(
                        &request.scope,
                        PermissionRequest {
                            id: "reconcile-initial".into(),
                            provider: descriptor().kind,
                            subject: PermissionSubject::Tool(first),
                            reason: None,
                            target_list: vec![PermissionTarget::Tool {
                                target: "reconcile".into(),
                            }],
                        },
                    )
                    .await;
                assert!(matches!(decision, PermissionResponse::Allow));
                let retry = ItemId::new("retried-operation").expect("valid item ID");
                start_command(&request, &sink, &retry).await?;
                finish_command(&request, &sink, &retry, ToolOutcome::Succeeded).await?;
                tokio::select! {
                    _ = cancelled.wait_for(|flag| *flag) => {
                        let _ = result.send(false);
                        return finished_turn(&request, vec![], TurnOutcome::Interrupted);
                    }
                    _ = tokio::time::sleep(Duration::from_secs(620)) => {}
                }
                let next = ItemId::new("follow-up").expect("valid item ID");
                start_command(&request, &sink, &next).await?;
                finish_command(&request, &sink, &next, ToolOutcome::Succeeded).await?;
                let _ = result.send(true);
                completed_turn(&request, vec![])
            }
        });
    providers.session(crate::with_models(native));
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    let prompt = test.submit("Reconcile the order").await?;
    wait_for_approval(&mut test.client).await?;
    test.client
        .rpc(
            Some(&test.session),
            PermissionCommand::identified(
                "mode",
                PermissionChange::SetApproval {
                    mode: forge_harness::session::ApprovalMode::Allow,
                },
            ),
        )
        .await?;
    assert_eq!(outcome.recv().await, Some(true), "provider was interrupted");
    let exchange = test.settled(&prompt).await?;
    assert_eq!(exchange.state(), ExchangeState::Complete);
    assert!(exchange.tool_timeout.is_empty());
    test.shutdown().await
}

// A queued prompt can carry the timeout notice instead of a standalone continuation.
fn reports_expiry(input: &forge_provider_api::forge::TurnInput) -> bool {
    matches!(input.kind(), TurnKind::PermissionTimeout { .. })
        || input.notices().iter().any(|notice| {
            matches!(
                notice,
                forge_provider_api::forge::Notice::PermissionTimeout { .. }
            )
        })
}

async fn expiring_approval(
    first_outcome: TurnOutcome,
) -> Result<(
    forge_test::SessionFixture,
    tokio::sync::mpsc::UnboundedReceiver<forge_provider_api::forge::TurnInput>,
)> {
    let providers = crate::MockProvider::default();
    let (input_sender, received_inputs) = tokio::sync::mpsc::unbounded_channel();
    let runs = Arc::new(AtomicUsize::new(0));
    let turn_input_sender = input_sender.clone();
    // Input the provider accepted as steering, reported as covered by the turn it joined.
    let steered = Arc::new(std::sync::Mutex::new(Vec::new()));
    let turn_steered = steered.clone();
    let native =
        EventFixtureProvider::new(descriptor(), move |request, sink, start, _cancelled| {
            let first = runs.fetch_add(1, Ordering::AcqRel) == 0;
            let input_sender = turn_input_sender.clone();
            let steered = turn_steered.clone();
            async move {
                start.publish_started(1).await?;
                if first {
                    // An interrupted turn keeps its expiry feedback for a continuation, which is
                    // the continuation the follow-up is waiting for.
                    run_gated_command(&request, &sink).await?;
                    return finished_turn(
                        &request,
                        std::mem::take(&mut *steered.lock().expect("steering lock")),
                        first_outcome,
                    );
                } else {
                    let _ = input_sender.send(request.input.clone());
                    // Keep later turns open long enough for queued input to steer into them.
                    tokio::time::sleep(Duration::from_secs(1)).await;
                }
                let steered = std::mem::take(&mut *steered.lock().expect("steering lock"));
                completed_turn(&request, steered)
            }
        })
        .with_pre_dispatch(move |request| {
            async move {
                if reports_expiry(&request.input) {
                    // Hold the continuation before its send, where the readiness change lands.
                    tokio::time::sleep(Duration::from_secs(1)).await;
                }
                Ok(())
            }
        })
        .with_steering(move |request| {
            let input_sender = input_sender.clone();
            let steered = steered.clone();
            async move {
                if let Some(receipt) = request.source.receipt() {
                    steered.lock().expect("steering lock").push(
                        forge_provider_api::CoveredInput::new(
                            receipt.id().clone(),
                            receipt.attempt_id()?,
                        ),
                    );
                }
                let _ = input_sender.send(request.input.clone());
                Ok(())
            }
        });

    providers.session(crate::with_models(native));
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    test.submit("Run the gated command").await?;
    wait_for_approval(&mut test.client).await?;
    Ok((test, received_inputs))
}

#[tokio::test(start_paused = true)]
async fn approval_expiry_continuation_does_not_lose_a_queued_follow_up() -> Result<()> {
    let (mut test, mut received_inputs) = expiring_approval(TurnOutcome::Interrupted).await?;
    let follow_up = "Check the next file";
    test.queue(follow_up).await?;
    tokio::time::sleep(Duration::from_secs(3600)).await;
    let mut inputs = Vec::new();
    while let Ok(input) = received_inputs.try_recv() {
        inputs.push(input);
    }
    assert!(inputs.iter().any(reports_expiry), "{inputs:?}");
    let prompts = inputs
        .iter()
        .filter_map(|input| match input.kind() {
            TurnKind::UserMessage {
                input: forge_provider_api::PromptInput::Text(text),
            } => Some(text.as_str()),
            _ => None,
        })
        .collect::<Vec<_>>();
    assert_eq!(prompts, [follow_up], "{inputs:?}");
    assert!(
        test.store
            .list_exchange(&test.session)?
            .iter()
            .all(|exchange| exchange.is_finished())
    );
    test.shutdown().await
}

#[tokio::test(start_paused = true)]
async fn antigravity_denial_explains_policy_without_replaying_the_request() -> Result<()> {
    let providers = crate::MockProvider::default();
    let root = tempfile::tempdir()?;
    let mut options = crate::initialize(&root)?;
    options.provider.kind = forge_provider_api::ProviderId::new("antigravity")?;
    let descriptor = forge_test::provider::catalog()
        .descriptor(&options.provider.kind)
        .unwrap();
    let (sent, mut received) = tokio::sync::mpsc::unbounded_channel();
    let native = EventFixtureProvider::new(descriptor, move |request, sink, start, _| {
        let sent = sent.clone();
        async move {
            start.publish_started(1).await?;
            let _ = sent.send(request.input.clone());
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
    providers.session(crate::with_models(native));
    let service = crate::service_with(&providers);
    let mut client = Client::new(&service);
    forge_test::checks::empty_config(&root)?;
    let (session, _store) = client.open_with(options).await?;
    client.submit(&session, "denial", "Write the notes").await?;
    tokio::time::sleep(Duration::from_secs(60)).await;
    let original = received.try_recv()?;
    let feedback = received.try_recv().context("missing denial continuation")?;
    assert_eq!(
        original
            .user_input()
            .context("missing original input")?
            .display_text(),
        "Write the notes"
    );
    assert!(feedback.user_input().is_none());
    assert!(
        feedback.notices().iter().any(|notice| matches!(
            notice,
            forge_provider_api::forge::Notice::PermissionDenied { reason }
                if reason.contains("writes files through the shell")
        )),
        "{feedback:?}"
    );
    ensure!(received.try_recv().is_err(), "a repeated denial looped");
    let text = client.transcript(&session).await?;
    ensure!(
        text.contains("Denied by Harness policy")
            && text.contains("writes files through the shell")
            && !text.contains("fixture approval was not granted"),
        "{text}"
    );
    service.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test(start_paused = true)]
async fn approval_answers_require_the_requesting_session() -> Result<()> {
    use forge_harness::protocol::approval::{ApprovalAnswer, PermissionApprovalRequest, Resolve};
    use forge_harness::protocol::session::NewSessionRequest;

    #[derive(serde::Deserialize)]
    struct Review {
        kind: String,
        data: PermissionApprovalRequest,
    }

    let providers = crate::MockProvider::default();
    let (native, mut turns) = forge_test::provider::held_provider(descriptor());
    providers.session(crate::with_models(native));
    let mut test = forge_test::SessionFixture::builder()
        .provider(providers)
        .open()
        .await?;
    let client = &mut test.client;
    let first = test.session.as_str();
    let sibling = client
        .rpc(Some(first), NewSessionRequest::default())
        .await?;
    let second = sibling.session.id.as_str();
    client.submit(first, "maps", "Review maps").await?;
    let maps = turns.recv().await.context("missing maps turn")?;
    client.submit(second, "routes", "Review routes").await?;
    let routes = turns.recv().await.context("missing routes turn")?;
    let request = |name: &str| PermissionRequest {
        id: name.into(),
        provider: descriptor().kind,
        subject: PermissionSubject::Unattached,
        reason: None,
        target_list: vec![PermissionTarget::Tool {
            target: name.into(),
        }],
    };
    let answer = |pending: &PermissionApprovalRequest| Resolve {
        approval_id: pending.request_id.clone().into(),
        answer_list: vec![ApprovalAnswer {
            item_id: pending.targets[0].target_id.as_str().into(),
            choice_id: "allow_once".into(),
        }],
    };
    {
        let a = maps
            .request
            .permissions
            .authorize(&maps.request.scope, request("map-reader"));
        let b = routes
            .request
            .permissions
            .authorize(&routes.request.scope, request("route-reader"));
        tokio::pin!(a, b);
        let review = tokio::select! {
            response = &mut a => panic!("unexpected maps response {response:?}"),
            event = client.wait_for_event::<Review>(|_, event| event.kind == "approval_requested") => event?.data,
        };
        let other = tokio::select! {
            response = &mut b => panic!("unexpected routes response {response:?}"),
            event = client.wait_for_event::<Review>(|_, event| event.kind == "approval_requested") => event?.data,
        };
        let error = client
            .rpc_response(Some(second), answer(&review))
            .await
            .unwrap_err();
        assert!(format!("{error:#}").contains("no longer pending"));
        tokio::select! {
            biased;
            response = &mut a => panic!("cross-session answer reached maps {response:?}"),
            response = &mut b => panic!("cross-session answer reached routes {response:?}"),
            result = client.rpc(Some(first), answer(&review)) => { result?; }
        }
        assert!(matches!(a.await, PermissionResponse::Allow));
        client.rpc(Some(second), answer(&other)).await?;
        assert!(matches!(b.await, PermissionResponse::Allow));
    }
    maps.finish(normal_turn_outcome())?;
    routes.finish(normal_turn_outcome())?;
    settled(&test.store, first, 1).await?;
    settled(&test.store, second, 1).await?;
    test.shutdown().await
}
