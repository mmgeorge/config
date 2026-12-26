//! Exercise the public provider against an ACP agent over framed byte streams.

mod support;

use agent_client_protocol::v1::schema::ContentBlock;
use async_trait::async_trait;
use forge_provider_antigravity::{AcpStreams, AntigravityProvider};
use forge_provider_api::ProviderError;
use forge_provider_api::session::SteeringRequest;
use forge_provider_api::submission::InputReceipt;
use std::sync::Arc;
use support::{FixtureReceipt, InMemoryPeer, wire_peer_handler};

const BASE_INSTRUCTIONS: &str = "Keep the fixture base instructions.";

/// Reuse the native new-session catalog for discovery without opening another ACP session.
#[tokio::test]
async fn opened_session_supplies_workspace_models() {
    use forge_provider_api::{QueryContext, WorkspaceContext, provider::Provider};

    let (fixture, provider, _opened) = provider_fixture("held", "").await;
    let query = QueryContext::Workspace(WorkspaceContext {
        workspace: fixture.directory.path().to_string_lossy().into_owned(),
    });
    let models = provider
        .model_list(operation_context(), query)
        .await
        .unwrap();
    assert!(models.iter().any(|model| model.is_default));
    assert_eq!(
        fixture
            .peer
            .requests()
            .iter()
            .filter(|request| request.method == "session/new")
            .count(),
        1
    );
    provider.shutdown(operation_context()).await.unwrap();
}

#[tokio::test]
async fn wire_invalid_accounting_does_not_erase_prompt_result() {
    use forge_provider_api::{provider::Provider, turn::TurnOutcome};

    let (fixture, provider, mut opened) = provider_fixture("invalid_accounting", "").await;
    let request = fixture_prompt(&opened, "Count the pear trees");
    provider
        .turn_start(operation_context(), &opened.binding.id, request)
        .await
        .unwrap();
    assert!(matches!(
        turn_outcome(&mut opened).await,
        TurnOutcome::Completed { .. }
    ));
    assert_eq!(prompt_count(&fixture), 1);
    provider.shutdown(operation_context()).await.unwrap();
}

#[tokio::test]
async fn wire_unknown_outcome_and_child_labels_preserve_the_binding() {
    use forge_provider_api::{provider::Provider, turn::TurnOutcome};

    let (fixture, provider, mut opened) = provider_fixture("degraded_observations", "").await;
    for prompt in ["Count the pear trees", "Check the nursery"] {
        let request = fixture_prompt(&opened, prompt);
        provider
            .turn_start(operation_context(), &opened.binding.id, request)
            .await
            .unwrap();
        assert_eq!(turn_outcome(&mut opened).await, TurnOutcome::Unknown);
    }
    assert_eq!(prompt_count(&fixture), 2);
    provider.shutdown(operation_context()).await.unwrap();
}

#[tokio::test]
async fn wire_live_fork_releases_only_the_child() {
    use forge_provider_api::provider::Provider;

    let (fixture, provider, opened) = provider_fixture("live_fork", "").await;
    let binding = &opened.binding.id;
    let receipt = FixtureReceipt::named("orchard-prompt");
    let request = fixture_prompt_with_receipt(&opened, "Survey the orchard", receipt.clone());
    let mut prompt = Box::pin(provider.turn_start(operation_context(), binding, request));
    accepted_while_running(&receipt, &mut prompt).await;

    let result = provider
        .thread_fork(operation_context(), live_fork_request(&fixture, &opened))
        .await
        .unwrap();
    assert_eq!(result.as_str(), "orchard-copy");
    let requests = fixture.peer.requests();
    let fork_and_close: Vec<_> = requests
        .iter()
        .filter(|request| matches!(request.method.as_str(), "session/fork" | "session/close"))
        .map(|request| (request.method.as_str(), request.params.session_id.as_str()))
        .collect();
    assert_eq!(
        fork_and_close,
        [
            ("session/fork", "fixture"),
            ("session/close", "orchard-copy")
        ]
    );
}

#[tokio::test]
async fn wire_live_fork_requires_negotiated_support() {
    use forge_provider_api::capability::{ProviderFeature, UnsupportedCapabilityError};
    use forge_provider_api::provider::Provider;

    let (fixture, provider, opened) = provider_fixture("held", "").await;
    let error = provider
        .thread_fork(operation_context(), live_fork_request(&fixture, &opened))
        .await
        .unwrap_err();
    assert!(matches!(
        error,
        ProviderError::Unsupported(UnsupportedCapabilityError(ProviderFeature::LiveFork))
    ));
    assert!(
        fixture
            .peer
            .requests()
            .iter()
            .all(|request| request.method != "session/fork")
    );
}

fn live_fork_request(
    fixture: &WireFixture,
    opened: &forge_provider_api::OpenedSession,
) -> forge_provider_api::SessionForkRequest {
    use forge_provider_api::{
        ForkSource, ForkTarget, SessionConfiguration, SessionForkRequest, testing::root_thread,
    };

    SessionForkRequest {
        source: ForkSource::Binding(opened.binding.id.clone()),
        target: ForkTarget {
            thread_id: root_thread("orchard-child"),
            workspace: fixture.directory.path().to_string_lossy().into_owned(),
            configuration: SessionConfiguration {
                model: Default::default(),
                access: Default::default(),
                approval: forge_provider_api::approval::ApprovalMode::Ask,
                resources: Default::default(),
            },
            system_instructions: BASE_INSTRUCTIONS.into(),
        },
    }
}

#[tokio::test]
async fn wire_elicitation_is_rejected_without_stopping_the_turn() {
    use forge_provider_api::turn::TurnOutcome;
    use forge_provider_api::{
        ProviderConnectionEvent, ProviderEvent, ProviderNoticeSeverity, TurnEvent,
    };

    let (fixture, _provider, mut opened) = start_prompt_with_event_stream("elicitation").await;
    let mut rejected = false;
    loop {
        match opened.events.recv().await.unwrap().unwrap().event {
            ProviderEvent::Provider {
                event: ProviderConnectionEvent::Warning(warning),
            } => {
                assert_eq!(warning.severity, ProviderNoticeSeverity::Error);
                rejected = warning.message.as_str().contains("elicitation");
            }
            ProviderEvent::Turn {
                event: TurnEvent::Completed(completed),
                ..
            } => {
                assert!(matches!(
                    completed.result().outcome(),
                    TurnOutcome::Completed { .. }
                ));
                break;
            }
            _ => {}
        }
    }
    assert!(rejected);
    let response = fixture
        .peer
        .requests()
        .into_iter()
        .find_map(|request| request.error.map(|error| (request.id, error.code)));
    assert_eq!(
        response,
        Some((
            support::peer::RequestId::Text("orchard-form".into()),
            agent_client_protocol::Error::method_not_found().code
        ))
    );
}

#[tokio::test]
async fn wire_subagent_metadata_reaches_the_child() {
    use forge_provider_api::{AgentEvent, AgentLifecycleEvent, ProviderEvent, TurnEvent};

    let (_fixture, _provider, mut opened) = start_prompt_with_event_stream("children").await;
    loop {
        match opened.events.recv().await.unwrap().unwrap().event {
            ProviderEvent::Agent {
                event:
                    AgentEvent::Lifecycle {
                        event: AgentLifecycleEvent::Updated { agent, .. },
                    },
                ..
            } => {
                assert_eq!(agent.nickname.as_deref(), Some("Orchard survey"));
                assert_eq!(agent.task.as_deref(), Some("Count flowering trees"));
                assert_eq!(
                    agent.delegation.as_ref().unwrap().parent_thread_id,
                    opened.binding.thread_id
                );
                break;
            }
            ProviderEvent::Turn {
                event: TurnEvent::Completed(_),
                ..
            } => {
                panic!("turn completed without reporting child metadata");
            }
            _ => {}
        }
    }
}

#[tokio::test]
async fn wire_rewind_leaves_the_turn_without_a_diagnostic() {
    use forge_provider_api::turn::TurnOutcome;
    use forge_provider_api::{ProviderConnectionEvent, ProviderEvent, TurnEvent};

    let (_fixture, _provider, mut opened) = start_prompt_with_event_stream("rewind").await;
    loop {
        match opened.events.recv().await.unwrap().unwrap().event {
            ProviderEvent::Provider {
                event: ProviderConnectionEvent::Warning(warning),
            } => {
                panic!("rewind unexpectedly emitted {warning:?}");
            }
            ProviderEvent::Turn {
                event: TurnEvent::Completed(completed),
                ..
            } => {
                assert!(matches!(
                    completed.result().outcome(),
                    TurnOutcome::Completed { .. }
                ));
                break;
            }
            _ => {}
        }
    }
}

async fn start_prompt_with_event_stream(
    mode: &str,
) -> (
    WireFixture,
    AntigravityProvider,
    forge_provider_api::OpenedSession,
) {
    use forge_provider_api::provider::Provider;

    let (fixture, provider, opened) = provider_fixture(mode, "").await;
    provider
        .turn_start(
            operation_context(),
            &opened.binding.id,
            fixture_prompt(&opened, "Survey the orchard"),
        )
        .await
        .unwrap();
    (fixture, provider, opened)
}

/// A host that admits a prompt without callbacks or starting a turn.
struct InstructionTurnHost;

#[async_trait]
impl forge_provider_api::permissions::ProviderPermissions for InstructionTurnHost {
    async fn authorize(
        &self,
        _: &forge_provider_api::InvocationScope,
        _: forge_provider_api::permissions::PermissionRequest,
    ) -> forge_provider_api::permissions::PermissionResponse {
        panic!("the instruction fixture does not request tools")
    }

    async fn before_tool(
        &self,
        _: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        panic!("the instruction fixture does not run tools")
    }
}

#[async_trait]
impl forge_provider_api::host_tools::ProviderTools for InstructionTurnHost {
    async fn call(
        &self,
        _: &forge_provider_api::InvocationScope,
        _: forge_provider_api::host_tools::ToolCall,
    ) -> Result<forge_provider_api::host_tools::ToolReply, ProviderError> {
        panic!("the instruction fixture does not call host tools")
    }
}

#[async_trait]
impl forge_provider_api::turn_guard::TurnGuard for InstructionTurnHost {
    async fn before_send(
        &self,
        _: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        Ok(())
    }

    fn is_cancelled(&self, _: &forge_provider_api::InvocationScope) -> Result<bool, ProviderError> {
        Ok(false)
    }
}

/// Rename only when the agent advertises session titles, without submitting a turn.
#[tokio::test]
async fn thread_rename_requires_acp_title_support() {
    use forge_provider_api::provider::Provider;

    for mode in ["title", "default"] {
        let (fixture, provider, opened) = provider_fixture(mode, "").await;
        provider.thread_rename(&opened.binding.id, "Release notes");
        if mode == "title" {
            fixture.peer.wait_for_request("session/set_title").await;
        }
        provider
            .thread_close(operation_context(), &opened.binding.id)
            .await
            .unwrap();
        let requests = fixture.peer.requests();
        let rename = requests.iter().find(|r| r.method == "session/set_title");
        assert_eq!(
            rename.map(|r| (r.params.session_id.as_str(), r.params.title.as_str())),
            (mode == "title").then_some(("fixture", "Release notes"))
        );
        assert!(!requests.iter().any(|r| r.method == "session/prompt"));
    }
}

/// Closing one ACP binding leaves its sibling connection able to accept prompts.
#[tokio::test]
async fn closing_a_binding_preserves_the_sibling_agent() {
    use forge_provider_api::provider::Provider;

    let (fixture, provider, mut sibling) = provider_fixture("ok", "").await;
    let mut stopped_request = resume_request(&fixture, "stopped-owner");
    stopped_request.history = forge_provider_api::SessionHistory::Durable {
        resume: Some("stopped".to_owned().try_into().unwrap()),
    };
    let stopped = provider
        .thread_open(operation_context(), stopped_request)
        .await
        .unwrap();

    provider
        .thread_close(operation_context(), &stopped.binding.id)
        .await
        .unwrap();
    send_instruction_fixture_prompt(&provider, &mut sibling, "sibling still responds").await;
    provider
        .thread_close(operation_context(), &sibling.binding.id)
        .await
        .unwrap();
    provider.shutdown(operation_context()).await.unwrap();
}

/// Build an ordinary prompt with a tracked input and the fixture host callbacks.
fn fixture_prompt(
    opened: &forge_provider_api::OpenedSession,
    prompt: &str,
) -> forge_provider_api::PromptRequest {
    let receipt = FixtureReceipt::named(prompt);
    fixture_prompt_with_receipt(opened, prompt, receipt)
}

fn fixture_prompt_with_receipt(
    opened: &forge_provider_api::OpenedSession,
    prompt: &str,
    receipt: Arc<FixtureReceipt>,
) -> forge_provider_api::PromptRequest {
    let host = Arc::new(InstructionTurnHost);
    let scope = forge_provider_api::InvocationScope::new(opened.binding.thread_id.clone(), prompt);
    let attempt_id = receipt.attempt_id().unwrap();
    let (send, _confirmation) = forge_provider_api::submission::SendReporter::channel(
        opened.binding.id.clone(),
        scope.clone(),
        receipt.id.clone(),
        attempt_id.clone(),
    );
    forge_provider_api::PromptRequest {
        thread_id: scope.thread_id.clone(),
        turn_id: scope.turn_id.clone(),
        scope,
        send,
        execution: forge_provider_api::ExecutionMode::Default,
        configuration: forge_provider_api::session::InvocationConfiguration {
            agent_overrides: Default::default(),
            model: Default::default(),
            access: forge_provider_api::access::AccessPolicy {
                sandbox: false,
                ..Default::default()
            },
            approval: forge_provider_api::approval::ApprovalMode::Ask,
        },
        tools: Vec::new(),
        tool_endpoint: None,
        resource_lease: None,
        submission_id: receipt.id.clone(),
        attempt_id,
        input: forge_provider_api::forge::TurnInput::user(
            forge_provider_api::input::PromptInput::Text(prompt.into()),
        ),
        recovered_inputs: Vec::new(),
        context: forge_provider_api::forge::PromptSections {
            task: Some(forge_provider_api::forge::Task::None),
            ..Default::default()
        },
        attachments: Default::default(),
        receipt,
        permissions: host.clone(),
        provider_tools: host.clone(),
        turn_guard: host,
    }
}

fn steering_request(
    scope: forge_provider_api::InvocationScope,
    text: &str,
    receipt: Arc<FixtureReceipt>,
) -> SteeringRequest {
    SteeringRequest {
        scope,
        receipt,
        send: None,
        input: forge_provider_api::forge::TurnInput::user(
            forge_provider_api::input::PromptInput::Text(text.into()),
        ),
        attachments: Default::default(),
    }
}

fn prompt_count(fixture: &WireFixture) -> usize {
    fixture
        .peer
        .requests()
        .iter()
        .filter(|request| request.method == "session/prompt")
        .count()
}

async fn turn_outcome(
    opened: &mut forge_provider_api::OpenedSession,
) -> forge_provider_api::turn::TurnOutcome {
    loop {
        let envelope = opened.events.recv().await.unwrap().unwrap();
        match envelope.event {
            forge_provider_api::ProviderEvent::Turn {
                event: forge_provider_api::TurnEvent::Completed(completed),
                ..
            } => return completed.result().outcome(),
            forge_provider_api::ProviderEvent::Provider {
                event: forge_provider_api::ProviderConnectionEvent::Unavailable(unavailable),
            } => panic!("the turn failed: {}", unavailable.failure),
            _ => {}
        }
    }
}

/// Drive an ordinary prompt through the production adapter and collect its terminal event.
async fn send_instruction_fixture_prompt(
    provider: &AntigravityProvider,
    opened: &mut forge_provider_api::OpenedSession,
    prompt: &str,
) -> String {
    use forge_provider_api::provider::Provider;
    let request = fixture_prompt(opened, prompt);
    let scope = request.scope.clone();
    let context = request.user_message_block();
    assert!(context.starts_with("<forge>"));
    provider
        .turn_start(operation_context(), &opened.binding.id, request)
        .await
        .unwrap();
    turn_outcome(opened).await;
    // Await collection before trying to admit the next prompt on this binding.
    provider
        .turn_interrupt(
            operation_context(),
            &opened.binding.id,
            forge_provider_api::CancelRequest { scope },
        )
        .await
        .unwrap();
    context
}

/// Wait until the adapter accepts `receipt` while its held `prompt` is still running.
///
/// The caller runs on a paused clock. The bound then elapses only once the adapter is idle, so
/// a prompt that the agent's activity did not accept fails at once instead of hanging.
async fn accepted_while_running<Output: std::fmt::Debug>(
    receipt: &FixtureReceipt,
    prompt: &mut (impl std::future::Future<Output = Output> + Unpin),
) {
    let accepted = tokio::time::timeout(std::time::Duration::from_secs(1), async {
        tokio::select! {
            () = receipt.acceptance_recorded.notified() => {},
            result = prompt => panic!("held prompt returned early: {result:?}"),
        }
    })
    .await;
    assert!(
        accepted.is_ok(),
        "the agent's streamed answer did not accept the prompt it answers",
    );
}

/// Unblock the host's unbounded interrupt by reaping the exact unresponsive transport.
#[tokio::test(start_paused = true)]
async fn instance_termination_reaps_unresponsive_native_prompt() {
    use forge_provider_api::{CancelRequest, provider::Provider};

    let (fixture, provider, opened) = provider_fixture("held_cancel", "").await;
    let binding = &opened.binding.id;
    let receipt = FixtureReceipt::named("held-prompt");
    let request = fixture_prompt_with_receipt(&opened, "Held prompt", receipt.clone());
    let scope = request.scope.clone();
    let mut prompt = Box::pin(provider.turn_start(operation_context(), binding, request));
    // The peer streams answer text before it holds the prompt, which accepts the prompt.
    accepted_while_running(&receipt, &mut prompt).await;
    let (_, cancellation) = forge_provider_api::OperationCancellation::channel();
    let interrupt_context = forge_provider_api::OperationContext::unbounded(
        forge_provider_api::OperationId::new("held-interrupt").unwrap(),
        cancellation,
    );
    let mut interrupt =
        Box::pin(provider.turn_interrupt(interrupt_context, binding, CancelRequest { scope }));
    tokio::select! {
        () = fixture.peer.wait_for_request("session/cancel") => {},
        result = &mut interrupt => panic!("unresponsive peer acknowledged cancellation: {result:?}"),
    }

    let termination = operation_context();
    provider.terminate(termination).await.unwrap();
    assert!(prompt.await.is_err());
    assert!(interrupt.await.is_err());
    {
        // The agent answered before it was reaped, so the prompt stays accepted and the host
        // keeps it in the stopped exchange instead of queuing a copy to resend.
        let receipt = receipt.state.lock().unwrap();
        assert!(receipt.sending && receipt.failed && receipt.accepted && !receipt.rejected);
    }
    assert!(
        fixture
            .peer
            .requests()
            .iter()
            .all(|request| request.method != "session/close")
    );
    assert!(
        provider
            .thread_open(
                operation_context(),
                resume_request(&fixture, "successor-owner"),
            )
            .await
            .is_err()
    );
    provider.shutdown(operation_context()).await.unwrap();
}

/// Accept a root prompt at the agent's first activity for its turn, while its request still runs.
///
/// ACP v1 answers `session/prompt` only when the turn ends. A receipt left `Sending` until then
/// made every stop of a running Antigravity turn report an uncertain delivery, and the host
/// queued a copy of a prompt the agent was already answering.
#[tokio::test(start_paused = true)]
async fn agent_activity_accepts_a_running_prompt_before_its_reply() {
    use forge_provider_api::{CancelRequest, provider::Provider};

    let (fixture, provider, opened) = provider_fixture("held", "").await;
    let binding = &opened.binding.id;
    let receipt = FixtureReceipt::named("running-prompt");
    let request = fixture_prompt_with_receipt(&opened, "Running prompt", receipt.clone());
    let scope = request.scope.clone();
    let mut prompt = Box::pin(provider.turn_start(operation_context(), binding, request));
    // The peer streams answer text and then holds the prompt.
    accepted_while_running(&receipt, &mut prompt).await;
    {
        let receipt = receipt.state.lock().unwrap();
        assert!(receipt.sending && receipt.accepted && !receipt.rejected && !receipt.failed);
    }
    assert!(
        futures_util::poll!(&mut prompt).is_pending(),
        "the native request must still be running when its prompt is accepted",
    );
    assert_eq!(prompt_count(&fixture), 1,);

    // The held peer answers the prompt as cancelled once it receives `session/cancel`.
    let (interrupted, _) = tokio::join!(
        provider.turn_interrupt(operation_context(), binding, CancelRequest { scope },),
        prompt,
    );
    interrupted.unwrap();
    provider
        .thread_close(operation_context(), binding)
        .await
        .unwrap();
}

/// Refuse a prompt whose stop arrived before the provider first polled it.
#[tokio::test]
async fn stop_before_the_first_poll_sends_nothing() {
    use forge_provider_api::{CancelRequest, provider::Provider};

    let (fixture, provider, opened) = provider_fixture("ok", "").await;
    let binding = &opened.binding.id;
    let request = fixture_prompt(&opened, "Unsent prompt");
    let scope = request.scope.clone();
    let prompt = provider.turn_start(operation_context(), binding, request);
    let stopped = provider
        .turn_interrupt(operation_context(), binding, CancelRequest { scope })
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
    assert_eq!(prompt_count(&fixture), 0);
    provider
        .turn_start(
            operation_context(),
            binding,
            fixture_prompt(&opened, "Next prompt"),
        )
        .await
        .unwrap();
    provider.shutdown(operation_context()).await.unwrap();
}

/// End the turn and its running tool as interrupted when a stop arrives during the tool call.
#[tokio::test(start_paused = true)]
async fn stop_during_a_tool_call_interrupts_the_tool() {
    use forge_provider_api::{
        CancelRequest, FinishedItem, ItemEvent, ProviderEvent, TurnEvent, provider::Provider,
        tool::ToolOutcome, turn::TurnOutcome,
    };

    let (_fixture, provider, mut opened) = provider_fixture("held_tool", "").await;
    let binding = opened.binding.id.clone();
    let receipt = FixtureReceipt::named("tool-prompt");
    let request = fixture_prompt_with_receipt(&opened, "Tool prompt", receipt.clone());
    let scope = request.scope.clone();
    let mut prompt = Box::pin(provider.turn_start(operation_context(), &binding, request));
    // The tool call is the agent's first activity, so it accepts the prompt.
    accepted_while_running(&receipt, &mut prompt).await;
    let (stopped, _) = tokio::join!(
        provider.turn_interrupt(operation_context(), &binding, CancelRequest { scope }),
        prompt,
    );
    stopped.unwrap();

    let mut tool_outcomes = Vec::new();
    let turn_outcome = loop {
        match opened.events.recv().await.unwrap().unwrap().event {
            ProviderEvent::Item {
                event:
                    ItemEvent::Completed(
                        FinishedItem::CommandExecution(tool) | FinishedItem::ToolCall(tool),
                    ),
                ..
            } => tool_outcomes.push(tool.outcome),
            ProviderEvent::Turn {
                event: TurnEvent::Completed(completed),
                ..
            } => break completed.result().outcome(),
            _ => {}
        }
    };
    assert_eq!(tool_outcomes, [ToolOutcome::Interrupted]);
    assert_eq!(turn_outcome, TurnOutcome::Interrupted);
    provider.shutdown(operation_context()).await.unwrap();
}

/// Settle the running turn when its binding closes while a stop waits for it.
#[tokio::test(start_paused = true)]
async fn close_racing_a_turn_settles_it() {
    use forge_provider_api::{CancelRequest, provider::Provider};

    let (_fixture, provider, opened) = provider_fixture("held_cancel", "").await;
    let binding = &opened.binding.id;
    let receipt = FixtureReceipt::named("raced-prompt");
    let request = fixture_prompt_with_receipt(&opened, "Raced prompt", receipt.clone());
    let scope = request.scope.clone();
    let mut prompt = Box::pin(provider.turn_start(operation_context(), binding, request));
    accepted_while_running(&receipt, &mut prompt).await;

    // The peer never answers `session/cancel`, so only the close can end the turn.
    let (closed, stopped, prompt) = tokio::join!(
        provider.thread_close(operation_context(), binding),
        provider.turn_interrupt(operation_context(), binding, CancelRequest { scope }),
        prompt,
    );
    closed.unwrap();
    assert!(!timed_out(&stopped) && !timed_out(&prompt));
    assert!(
        provider
            .turn_start(
                operation_context(),
                binding,
                fixture_prompt(&opened, "Late prompt"),
            )
            .await
            .is_err()
    );
    provider.shutdown(operation_context()).await.unwrap();
}

/// Settle the turn and release the binding when the agent exits while a close collects it.
#[tokio::test(start_paused = true)]
async fn agent_exit_during_close_settles_the_turn() {
    use forge_provider_api::provider::Provider;

    let (fixture, provider, opened) = provider_fixture("held_cancel", "").await;
    let binding = &opened.binding.id;
    let receipt = FixtureReceipt::named("orphaned-prompt");
    let request = fixture_prompt_with_receipt(&opened, "Orphaned prompt", receipt.clone());
    let mut prompt = Box::pin(provider.turn_start(operation_context(), binding, request));
    accepted_while_running(&receipt, &mut prompt).await;

    let mut close = Box::pin(provider.thread_close(operation_context(), binding));
    assert!(futures_util::poll!(&mut close).is_pending());
    fixture.peer.exit.cancel();
    let (closed, prompt) = tokio::join!(close, prompt);
    assert!(!timed_out(&closed) && !timed_out(&prompt));
    // A close that reported the broken connection must leave nothing for its retry to collect.
    provider
        .thread_close(operation_context(), binding)
        .await
        .unwrap();
    provider.shutdown(operation_context()).await.unwrap();
}

/// Report whether an operation ended only because its own deadline elapsed.
fn timed_out<Output>(result: &Result<Output, ProviderError>) -> bool {
    matches!(
        result,
        Err(ProviderError::Failure { failure, .. })
            if failure.kind() == forge_provider_api::ProviderErrorKind::Timeout
    )
}

/// Keep a prompt uncertain when the agent is reaped before it reports any activity.
///
/// Publishing the request proves nothing about delivery, so the receipt must stay `Sending`
/// and the host offers the documented copy marked as an unknown delivery.
#[tokio::test]
async fn prompt_reaped_before_agent_activity_stays_uncertain() {
    use forge_provider_api::provider::Provider;

    let (fixture, provider, opened) = provider_fixture("held_no_start", "").await;
    let binding = &opened.binding.id;
    let receipt = FixtureReceipt::named("silent-prompt");
    let request = fixture_prompt_with_receipt(&opened, "Silent prompt", receipt.clone());
    let mut prompt = Box::pin(provider.turn_start(operation_context(), binding, request));
    tokio::select! {
        () = fixture.peer.wait_for_request("session/prompt") => {},
        result = &mut prompt => panic!("held prompt returned early: {result:?}"),
    }

    provider.terminate(operation_context()).await.unwrap();
    assert!(prompt.await.is_err());
    {
        let receipt = receipt.state.lock().unwrap();
        assert!(receipt.sending && receipt.failed && !receipt.accepted && !receipt.rejected);
    }
    provider
        .thread_close(operation_context(), binding)
        .await
        .unwrap();
}

/// Keep a steer uncertain while activity streams, because only its own reply accepts it.
///
/// A steer is a second `session/prompt` on a turn that already reports activity, and ACP v1
/// names no prompt in a session update, so text that follows the steer may still answer the
/// original prompt.
#[tokio::test(start_paused = true)]
async fn activity_after_a_steer_does_not_accept_the_steer() {
    use forge_provider_api::provider::Provider;

    let (fixture, provider, mut opened) = provider_fixture("held", "").await;
    let binding = opened.binding.id.clone();
    let root_receipt = FixtureReceipt::named("steered-root");
    let request = fixture_prompt_with_receipt(&opened, "Steered root", root_receipt.clone());
    let scope = request.scope.clone();
    let mut prompt = Box::pin(provider.turn_start(operation_context(), &binding, request));
    accepted_while_running(&root_receipt, &mut prompt).await;

    let steer_receipt = FixtureReceipt::named("held-steer");
    let mut steer = Box::pin(provider.turn_steer(
        operation_context(),
        &binding,
        steering_request(scope, "steer", steer_receipt.clone()),
    ));
    // The peer streams a second answer chunk when it receives the steer, then holds it.
    loop {
        tokio::select! {
            result = &mut steer => panic!("held steer settled: {result:?}"),
            envelope = opened.events.recv() => {
                if matches!(
                    envelope.unwrap().unwrap().event,
                    forge_provider_api::ProviderEvent::Item {
                        event: forge_provider_api::ItemEvent::Message {
                            event: forge_provider_api::MessageItemEvent::Delta(_),
                        },
                        ..
                    },
                ) {
                    break;
                }
            }
        }
    }
    {
        let steer_receipt = steer_receipt.state.lock().unwrap();
        assert!(steer_receipt.sending && !steer_receipt.accepted && !steer_receipt.rejected);
    }
    assert_eq!(prompt_count(&fixture), 2,);

    provider.terminate(operation_context()).await.unwrap();
    assert!(steer.await.is_err());
    assert!(prompt.await.is_err());
    assert!(root_receipt.state.lock().unwrap().accepted);
    assert!(!steer_receipt.state.lock().unwrap().accepted);
    provider
        .thread_close(operation_context(), &binding)
        .await
        .unwrap();
}

/// Echo a steer on its original turn only when the CLI confirms it.
#[tokio::test]
async fn only_accepted_steers_echo_on_their_original_turn() {
    assert_steer_echo("steer_echo", 1).await;
    assert_steer_echo("cancelled_steer_echo", 0).await;
}

async fn assert_steer_echo(mode: &str, expected_echoes: usize) {
    use forge_provider_api::provider::Provider;
    use forge_provider_api::{FinishedItem, ItemEvent, ItemStart, ProviderEvent, TurnEvent};

    let (_fixture, provider, mut opened) = provider_fixture(mode, "").await;
    let binding = opened.binding.id.clone();
    let root_receipt = FixtureReceipt::named("root");
    let request = fixture_prompt_with_receipt(&opened, "root", root_receipt.clone());
    let turn_id = request.turn_id.clone();
    let scope = request.scope.clone();
    let mut prompt = Box::pin(provider.turn_start(operation_context(), &binding, request));
    accepted_while_running(&root_receipt, &mut prompt).await;

    let receipt = FixtureReceipt::named("steered draft");
    provider
        .turn_steer(
            operation_context(),
            &binding,
            steering_request(scope, "steered draft", receipt.clone()),
        )
        .await
        .unwrap();
    assert!(receipt.state.lock().unwrap().accepted);
    prompt.await.unwrap();

    let mut starts = Vec::new();
    let mut finished_items = Vec::new();
    let mut responses = Vec::new();
    loop {
        match opened.events.recv().await.unwrap().unwrap().event {
            ProviderEvent::Item {
                turn_id: actual_turn,
                item_id,
                event: ItemEvent::Started(ItemStart::UserMessage(start)),
                ..
            } => {
                assert_eq!(actual_turn, turn_id);
                assert_eq!(start.submission_id.as_ref(), Some(receipt.id()));
                assert_eq!(start.text, "steered draft");
                starts.push(item_id);
            }
            ProviderEvent::Item {
                item_id,
                event: ItemEvent::Completed(FinishedItem::UserMessage(_)),
                ..
            } => {
                finished_items.push(item_id);
            }
            ProviderEvent::Item {
                turn_id: actual_turn,
                event: ItemEvent::Completed(FinishedItem::AgentMessage(message)),
                ..
            } => {
                assert_eq!(actual_turn, turn_id);
                responses.push(message.text.to_string());
            }
            ProviderEvent::Turn {
                event: TurnEvent::Completed(_),
                ..
            } => break,
            _ => {}
        }
    }
    assert_eq!(starts.len(), expected_echoes, "correlated steering echoes");
    assert_eq!(starts, finished_items);
    assert_eq!(responses, ["Original answer"]);
    provider
        .thread_close(operation_context(), &binding)
        .await
        .unwrap();
}

/// Reject an unsupported image before wire dispatch while the original turn stays usable.
#[tokio::test]
async fn unsupported_attachment_does_not_poison_a_running_prompt() {
    use forge_provider_api::provider::Provider;

    let (fixture, provider, mut opened) = provider_fixture("attachment_steer", "").await;
    let binding = opened.binding.id.clone();
    let request = fixture_prompt(&opened, "root");
    let scope = request.scope.clone();
    let primary = provider.turn_start(operation_context(), &binding, request);
    tokio::pin!(primary);
    loop {
        tokio::select! {
            result = &mut primary => panic!("held primary settled: {result:?}"),
            envelope = opened.events.recv() => {
                if matches!(
                    envelope.unwrap().unwrap().event,
                    forge_provider_api::ProviderEvent::Turn {
                        event: forge_provider_api::TurnEvent::Started(_),
                        ..
                    },
                ) {
                    break;
                }
            }
        }
    }

    let receipt = FixtureReceipt::named("unsupported attachment");
    let mut image = steering_request(scope.clone(), "see the image", receipt.clone());
    image.attachments = vec![forge_provider_api::input::FileAttachment {
        path: fixture.directory.path().join("image.png"),
        label: "image.png".into(),
        media_type: "image/png".into(),
        contents: forge_provider_api::input::AttachmentContents::InlineImage(Arc::new(vec![1_u8])),
        context: "image context".into(),
    }]
    .into();
    let rejected = provider
        .turn_steer(operation_context(), &binding, image)
        .await;
    assert!(matches!(
        rejected,
        Err(ProviderError::InputNotConsumed(Some(cause))) if matches!(
            *cause, ProviderError::Unsupported(_)
        ),
    ));
    {
        let receipt = receipt.state.lock().unwrap();
        assert!(receipt.rejected && !receipt.sending && !receipt.accepted);
    }

    provider
        .turn_steer(
            operation_context(),
            &binding,
            steering_request(scope, "finish", FixtureReceipt::named("finish")),
        )
        .await
        .unwrap();
    primary.await.unwrap();
    assert_eq!(
        turn_outcome(&mut opened).await,
        forge_provider_api::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
        },
    );
    assert_eq!(prompt_count(&fixture), 2,);
    provider
        .thread_close(operation_context(), &binding)
        .await
        .unwrap();
}

/// Preserve native append on setup and attach the defensive prelude only after resume.
#[tokio::test]
async fn bundled_instruction_append_covers_fresh_and_resumed_history() {
    use forge_provider_api::provider::Provider;
    let (fixture, provider, mut opened) =
        provider_fixture("native_instructions", BASE_INSTRUCTIONS).await;
    let fresh_context =
        send_instruction_fixture_prompt(&provider, &mut opened, "fixture prompt").await;
    provider
        .thread_close(operation_context(), &opened.binding.id)
        .await
        .unwrap();

    let resumed_instructions = "Use the current fixture base instructions.";
    let mut request = resume_request(&fixture, "resumed-instruction-owner");
    request.system_instructions = resumed_instructions.to_owned();
    let mut resumed = provider
        .thread_open(operation_context(), request)
        .await
        .unwrap();
    let resumed_context =
        send_instruction_fixture_prompt(&provider, &mut resumed, "fixture prompt").await;
    let followup_context =
        send_instruction_fixture_prompt(&provider, &mut resumed, "followup").await;
    provider
        .thread_close(operation_context(), &resumed.binding.id)
        .await
        .unwrap();

    let requests = fixture.peer.requests();
    let setup: Vec<_> = requests
        .iter()
        .filter(|request| matches!(request.method.as_str(), "session/new" | "session/resume"))
        .collect();
    assert_eq!(setup.len(), 2);
    assert_eq!(setup[0].method, "session/new");
    assert_eq!(setup[1].method, "session/resume");
    assert_eq!(setup[1].params.session_id, "fixture");
    for (request, instructions) in setup
        .into_iter()
        .zip([BASE_INSTRUCTIONS, resumed_instructions])
    {
        assert_eq!(
            request
                .params
                .meta
                .as_ref()
                .unwrap()
                .antigravity
                .system_prompt
                .append,
            instructions
        );
        assert!(request.params.system_prompt.is_none());
    }
    let prompts: Vec<_> = requests
        .iter()
        .filter(|request| request.method == "session/prompt")
        .map(|request| request.params.prompt.as_slice())
        .collect();
    let prelude = forge_provider_api::forge::system_instructions_block(resumed_instructions);
    assert_eq!(
        prompts,
        vec![
            vec![
                ContentBlock::from(&fresh_context),
                ContentBlock::from("fixture prompt")
            ],
            vec![
                ContentBlock::from(&prelude),
                ContentBlock::from(&resumed_context),
                ContentBlock::from("fixture prompt")
            ],
            vec![
                ContentBlock::from(&prelude),
                ContentBlock::from(&followup_context),
                ContentBlock::from("followup")
            ],
        ]
    );
}

/// Keep fallback instructions available even when an ACP peer reports no compaction event.
#[tokio::test]
async fn unadvertised_instruction_append_uses_the_prompt_prelude() {
    use forge_provider_api::provider::Provider;
    let (fixture, provider, mut opened) = provider_fixture("ok", BASE_INSTRUCTIONS).await;
    send_instruction_fixture_prompt(&provider, &mut opened, "/compact").await;
    let context = send_instruction_fixture_prompt(&provider, &mut opened, "fixture prompt").await;
    let followup_context =
        send_instruction_fixture_prompt(&provider, &mut opened, "followup").await;
    provider
        .thread_close(operation_context(), &opened.binding.id)
        .await
        .unwrap();

    let requests = fixture.peer.requests();
    let setup = requests
        .iter()
        .find(|request| request.method == "session/new")
        .unwrap();
    assert!(setup.params.meta.is_none());
    assert!(setup.params.system_prompt.is_none());
    let prompts: Vec<_> = requests
        .iter()
        .filter(|request| request.method == "session/prompt")
        .map(|request| request.params.prompt.as_slice())
        .collect();
    let prelude = forge_provider_api::forge::system_instructions_block(BASE_INSTRUCTIONS);
    assert_eq!(
        prompts,
        vec![
            vec![ContentBlock::from("/compact")],
            vec![
                ContentBlock::from(&prelude),
                ContentBlock::from(&context),
                ContentBlock::from("fixture prompt")
            ],
            vec![
                ContentBlock::from(&prelude),
                ContentBlock::from(&followup_context),
                ContentBlock::from("followup")
            ],
        ]
    );
}

/// Build a durable resume with an independent host owner for history-exclusion regressions.
fn resume_request(fixture: &WireFixture, owner: &str) -> forge_provider_api::SessionRequest {
    forge_provider_api::SessionRequest {
        thread_id: (forge_provider_api::testing::root_thread(owner)).clone(),
        mode: forge_provider_api::SessionMode::Interactive,
        workspace: fixture.directory.path().to_string_lossy().into_owned(),
        history: forge_provider_api::SessionHistory::Durable {
            resume: Some("fixture".to_owned().try_into().unwrap()),
        },
        configuration: forge_provider_api::SessionConfiguration {
            model: Default::default(),
            access: forge_provider_api::access::AccessPolicy {
                sandbox: false,
                ..Default::default()
            },
            approval: forge_provider_api::approval::ApprovalMode::Ask,
            resources: Default::default(),
        },
        resource_lease: None,
        tools: Vec::new(),
        tool_endpoint: None,
        system_instructions: String::new(),
    }
}

/// ACP reads its tool list at startup. Never acknowledge a live change that
/// would leave a delegating profile running after the user disables agents.
#[tokio::test]
async fn native_delegation_requires_an_interactive_profile_and_reopen() {
    use forge_provider_api::{SessionMode, capability::CapabilityId, provider::Provider};
    for (mode, handshake, enabled) in [
        (SessionMode::Interactive, "ok", true),
        (SessionMode::Interactive, "children", true),
        (SessionMode::Background, "children", false),
    ] {
        let fixture = WireFixture::new(handshake);
        let provider = connected_provider(&fixture);
        let mut request = resume_request(&fixture, "library");
        request.mode = mode;
        request.configuration.resources.native_agents = true;
        let mut configuration = request.configuration.clone();
        let opened = provider
            .thread_open(operation_context(), request)
            .await
            .unwrap();
        let id = &opened.binding.id;
        let report = provider.capabilities(Some(id)).await.unwrap();
        assert_eq!(report.supports(CapabilityId::NativeSpawn), enabled);
        assert_eq!(
            report.supports(CapabilityId::ChildActivity),
            enabled && handshake == "children"
        );
        if enabled {
            configuration.resources.native_agents = false;
            assert!(matches!(
                provider
                    .thread_configure(operation_context(), id, configuration)
                    .await,
                Err(ProviderError::Unsupported(_))
            ));
        }
        provider
            .thread_close(operation_context(), id)
            .await
            .unwrap();
        provider.shutdown(operation_context()).await.unwrap();
    }
}

/// Reject workspace changes the CLI could only apply by writing the project file.
#[tokio::test]
async fn unsupported_workspace_mcp_change_keeps_the_project_file() {
    use forge_provider_api::provider::Provider;

    let fixture = WireFixture::new("ok");
    let provider = connected_provider(&fixture);
    let source = disabled_workspace_server(&fixture);
    let original = std::fs::read(&source).unwrap();
    let mut request = resume_request(&fixture, "palette-owner");
    request
        .configuration
        .resources
        .mcp_overrides
        .insert("palette".into(), true);
    let Err(error) = provider.thread_open(operation_context(), request).await else {
        panic!("unsupported workspace override was accepted");
    };
    assert!(error.message().unwrap().contains("palette"));
    assert_eq!(std::fs::read(source).unwrap(), original);
    assert!(fixture.peer.requests().is_empty());
    provider.shutdown(operation_context()).await.unwrap();
}

/// Preserve the login remedy for both session admission and disposable model discovery.
#[tokio::test]
async fn login_required_open_and_discovery_report_authentication() {
    use forge_provider_api::provider::Provider;
    for mode in ["initialize_auth_required", "auth_required"] {
        let fixture = WireFixture::new(mode);
        let provider = connected_provider(&fixture);
        let rejected = provider
            .thread_open(
                operation_context(),
                resume_request(&fixture, "signed-out-owner"),
            )
            .await
            .err()
            .expect("a signed-out runtime cannot open a conversation");
        assert_antigravity_login(rejected, forge_provider_api::ProviderOperation::ThreadOpen);

        let error = provider
            .model_list(
                operation_context(),
                forge_provider_api::QueryContext::Workspace(forge_provider_api::WorkspaceContext {
                    workspace: fixture.directory.path().to_string_lossy().into_owned(),
                }),
            )
            .await
            .unwrap_err();
        assert_antigravity_login(error, forge_provider_api::ProviderOperation::ModelList);
    }
}

/// Keep the requested operation and provide the Antigravity login command.
fn assert_antigravity_login(
    error: ProviderError,
    operation: forge_provider_api::ProviderOperation,
) {
    let rendered = error.to_string();
    let ProviderError::Failure { failure, .. } = error else {
        panic!("unexpected login-required failure: {error:?}");
    };
    assert_eq!(failure.operation(), operation);
    assert_eq!(
        failure.kind(),
        forge_provider_api::ProviderErrorKind::Authentication
    );
    assert_eq!(rendered.matches("agy acp --login").count(), 1);
    assert_eq!(
        rendered
            .matches("Authentication required with fixture detail")
            .count(),
        1
    );
    assert!(!rendered.contains("claude"));
    assert!(!rendered.contains("fixture-private"));
}

/// Preserve remote explanations and keep one native prompt even for an unknown code.
#[tokio::test]
async fn provider_error_message_acp_prompt() {
    use forge_provider_api::{ProviderErrorKind, ProviderOperation, provider::Provider};

    for (mode, kind) in [
        ("remote_error", ProviderErrorKind::Protocol),
        ("unknown_error", ProviderErrorKind::Unknown),
    ] {
        let (fixture, provider, opened) = provider_fixture(mode, "").await;
        let error = provider
            .turn_start(
                operation_context(),
                &opened.binding.id,
                fixture_prompt(&opened, "prompt"),
            )
            .await
            .expect_err("fixture rejects the prompt");
        let failure = error.primary_failure().unwrap();
        assert_eq!(failure.operation(), ProviderOperation::TurnStart);
        assert_eq!(failure.kind(), kind);
        assert_eq!(error.message(), Some("Native prompt error λ\nsecond line"));
        assert!(!error.to_string().contains("fixture-private"));
        assert_eq!(prompt_count(&fixture), 1);
        provider
            .thread_close(operation_context(), &opened.binding.id)
            .await
            .unwrap();
    }
}

/// Keep the model rejection attached to the invalidated configuration.
#[tokio::test]
async fn provider_error_message_acp_configuration() {
    use forge_provider_api::provider::Provider;
    use forge_provider_api::{
        FailureDisposition, ProviderErrorKind, ProviderOperation, ProviderPhase,
    };

    let (fixture, provider, opened) = provider_fixture("model_rejected", "").await;
    let mut configuration = resume_request(&fixture, "fixture-owner").configuration;
    configuration.model.model = Some("other".into());
    let error = provider
        .thread_configure(operation_context(), &opened.binding.id, configuration)
        .await
        .expect_err("fixture rejects the model");
    let failure = error.primary_failure().unwrap();
    assert_eq!(failure.operation(), ProviderOperation::ThreadConfigure);
    assert_eq!(failure.kind(), ProviderErrorKind::Protocol);
    assert_eq!(failure.phase(), ProviderPhase::TransportSetup);
    assert_eq!(failure.disposition(), FailureDisposition::Invalidated);
    assert_eq!(error.message(), Some("No quota for other"));
    assert!(!error.to_string().contains("fixture-private"));
    provider
        .thread_close(operation_context(), &opened.binding.id)
        .await
        .unwrap();
}

/// Collect each rejected open before a different owner attempts that history again.
#[tokio::test]
async fn rejected_resume_releases_private_profile_and_history() {
    use forge_provider_api::provider::Provider;
    struct OpenLease;
    impl forge_provider_api::session::ResourceLease for OpenLease {}

    let (fixture, provider, opened) = provider_fixture("missing_history", "").await;
    provider
        .thread_close(operation_context(), &opened.binding.id)
        .await
        .unwrap();
    for owner in ["first-resume", "second-resume"] {
        let lease = Arc::new(OpenLease);
        let retained = Arc::downgrade(&lease);
        let mut request = resume_request(&fixture, owner);
        request.resource_lease = Some(lease);
        let error = provider
            .thread_open(operation_context(), request)
            .await
            .err()
            .expect("the fixture has no saved conversation");
        assert_eq!(
            error.message(),
            Some(
                "Failed to read session fixture; retry, or load it with session/load\nAntigravity could not read the saved conversation."
            )
        );
        assert!(retained.upgrade().is_none());
    }
    let requests = fixture.peer.requests();
    assert_eq!(
        requests
            .iter()
            .filter(|r| r.method == "session/new")
            .count(),
        1
    );
    assert_eq!(
        requests
            .iter()
            .filter(|r| r.method == "session/resume")
            .count(),
        2
    );
    assert!(!requests.iter().any(|r| r.method == "session/prompt"));
    let runtime = fixture
        .directory
        .path()
        .join("runtime/provider-runtime/antigravity");
    let profile_names = std::fs::read_dir(runtime)
        .unwrap()
        .map(|entry| entry.unwrap().file_name())
        .collect::<Vec<_>>();
    assert_eq!(profile_names, [std::ffi::OsString::from("cli")]);
}

/// Preserve the close rejection while allowing a replacement after actual collection.
#[tokio::test]
async fn rejected_native_close_releases_collected_history() {
    use forge_provider_api::provider::Provider;
    let (fixture, provider, opened) = provider_fixture("close_rejected", "").await;
    let result = provider
        .thread_close(operation_context(), &opened.binding.id)
        .await;
    assert_eq!(
        result.as_ref().unwrap_err().message(),
        Some("native close failed")
    );
    assert!(matches!(result, Err(ProviderError::Failure { failure, .. })
        if failure.operation() == forge_provider_api::ProviderOperation::ThreadClose
            && failure.kind() == forge_provider_api::ProviderErrorKind::Protocol));
    let replacement = provider
        .thread_open(
            operation_context(),
            resume_request(&fixture, "replacement-owner"),
        )
        .await
        .unwrap();
    let reopened = provider
        .thread_open(
            operation_context(),
            resume_request(&fixture, "replacement-owner"),
        )
        .await
        .unwrap();
    assert_ne!(reopened.binding.id, replacement.binding.id);
    assert_eq!(
        reopened.binding.provider_session_id,
        replacement.binding.provider_session_id,
    );
    assert!(
        provider
            .thread_close(operation_context(), &reopened.binding.id)
            .await
            .is_err()
    );
}

/// Replace the history link of the fixture binding's profile with a directory.
///
/// Link removal rejects a directory, so the profile cannot close until the returned path is
/// removed again.
fn obstruct_profile_link(fixture: &WireFixture) -> std::path::PathBuf {
    let profiles = fixture
        .directory
        .path()
        .join("runtime/provider-runtime/antigravity");
    let links = std::fs::read_dir(profiles)
        .unwrap()
        .map(|entry| entry.unwrap().path().join("antigravity-cli"))
        .filter(|link| link.exists())
        .collect::<Vec<_>>();
    let [link] = links.as_slice() else {
        panic!("expected one durable profile, found the links {links:?}");
    };
    std::fs::remove_dir(link)
        .or_else(|_| std::fs::remove_file(link))
        .unwrap();
    std::fs::create_dir(link).unwrap();
    link.clone()
}

/// Close a forcibly terminated binding without addressing its reaped agent.
///
/// A forced termination succeeds once the agent process and its readers are collected, even
/// when the binding's profile cannot be removed yet. A close that follows has no transport left
/// to address, so it only retries the profile and reports that removal while it still fails.
/// Gated on the whole cleanup graph, the close sent `session/close` to the collected transport
/// and reported a `Transport` failure for a process that was already reaped.
#[tokio::test]
async fn close_after_forced_termination_only_retries_the_retained_profile() {
    use forge_provider_api::provider::Provider;
    use forge_provider_api::{ProviderErrorKind, ProviderOperation};

    let (fixture, provider, opened) = provider_fixture("ok", "").await;
    let binding = &opened.binding.id;
    let obstruction = obstruct_profile_link(&fixture);
    let profile = obstruction.parent().unwrap().to_owned();
    provider.terminate(operation_context()).await.unwrap();
    assert!(profile.exists(), "the obstructed profile was removed");

    let retained = provider
        .thread_close(operation_context(), binding)
        .await
        .unwrap_err();
    assert!(
        matches!(&retained, ProviderError::Failure { failure, .. }
            if failure.operation() == ProviderOperation::ThreadClose
                && failure.kind() == ProviderErrorKind::Runtime),
        "the close must report only the profile it could not remove: {retained:?}",
    );

    std::fs::remove_dir(&obstruction).unwrap();
    provider
        .thread_close(operation_context(), binding)
        .await
        .unwrap();
    assert!(!profile.exists(), "the retried close left the profile");
    assert!(
        fixture
            .peer
            .requests()
            .iter()
            .all(|request| request.method != "session/close"),
        "a terminated binding has no agent to close",
    );
}

/// Bound the unanswered native close below the host shutdown budget.
#[tokio::test(start_paused = true)]
async fn unanswered_native_close_reaches_force_collection_within_host_shutdown() {
    use forge_provider_api::provider::Provider;
    let (fixture, provider, opened) = provider_fixture("close_unanswered", "").await;
    let started_at = tokio::time::Instant::now();
    let result = provider
        .thread_close(operation_context(), &opened.binding.id)
        .await;
    assert!(matches!(result, Err(ProviderError::Failure { failure, .. })
        if failure.operation() == forge_provider_api::ProviderOperation::ThreadClose
            && failure.kind() == forge_provider_api::ProviderErrorKind::Timeout));
    assert!(started_at.elapsed() < std::time::Duration::from_secs(2));
    let replacement = provider
        .thread_open(
            operation_context(),
            resume_request(&fixture, "replacement-owner"),
        )
        .await
        .unwrap();
    assert!(
        provider
            .thread_close(operation_context(), &replacement.binding.id)
            .await
            .is_err()
    );
}

/// Concurrent resumes cannot obtain two writable bindings for one native history.
#[tokio::test]
async fn concurrent_resumes_admit_only_one_history_owner() {
    use forge_provider_api::provider::Provider;
    let (fixture, provider, opened) = provider_fixture("ok", "").await;
    provider
        .thread_close(operation_context(), &opened.binding.id)
        .await
        .unwrap();
    let (left, right) = tokio::join!(
        provider.thread_open(operation_context(), resume_request(&fixture, "left-owner")),
        provider.thread_open(operation_context(), resume_request(&fixture, "right-owner"))
    );
    let (winner, rejected) = match (left, right) {
        (Ok(winner), Err(rejected)) | (Err(rejected), Ok(winner)) => (winner, rejected),
        _ => panic!("one exact durable history must admit only one writable owner"),
    };
    assert!(
        matches!(rejected, ProviderError::Failure { failure, .. } if failure.operation() == forge_provider_api::ProviderOperation::ThreadOpen && failure.kind() == forge_provider_api::ProviderErrorKind::HistoryConflict)
    );
    assert_eq!(
        fixture
            .peer
            .requests()
            .iter()
            .filter(|request| request.method == "session/resume")
            .count(),
        1
    );
    provider
        .thread_close(operation_context(), &winner.binding.id)
        .await
        .unwrap();
}
/// Add a native server without passing a launch request to the adapter.
fn disabled_workspace_server(fixture: &WireFixture) -> std::path::PathBuf {
    #[derive(serde::Serialize)]
    struct Catalog {
        #[serde(rename = "mcpServers")]
        servers: std::collections::BTreeMap<&'static str, Server>,
    }
    #[derive(serde::Serialize)]
    struct Server {
        command: &'static str,
        disabled: bool,
    }
    let directory = fixture.directory.path().join(".agents");
    std::fs::create_dir(&directory).unwrap();
    let server = Server {
        command: "mix-colors",
        disabled: true,
    };
    let catalog = Catalog {
        servers: [("palette", server)].into(),
    };
    let source = directory.join("mcp_config.json");
    std::fs::write(&source, serde_json::to_vec(&catalog).unwrap()).unwrap();
    source
}

/// An opaque ACP peer cannot answer bundled CLI queries. A workspace file must
/// never turn this into a supported catalog or a successful empty list.
#[tokio::test]
async fn custom_connector_cannot_advertise_local_files_as_provider_resources() {
    use forge_provider_api::provider::Provider;
    use forge_provider_api::{McpQuery, QueryContext, WorkspaceContext};

    let fixture = WireFixture::new("ok");
    let provider = connected_provider(&fixture);
    disabled_workspace_server(&fixture);
    let context = QueryContext::Workspace(WorkspaceContext {
        workspace: fixture.directory.path().to_string_lossy().into_owned(),
    });
    let agents = provider
        .agent_definition_list(operation_context(), context.clone())
        .await
        .unwrap();
    assert!(agents.is_none());
    assert!(matches!(
        provider
            .skill_list(operation_context(), context.clone())
            .await,
        Err(ProviderError::Unsupported(_))
    ));
    let query = McpQuery::Details {
        context,
        name: "palette".into(),
    };
    assert!(matches!(
        provider.mcp_list(operation_context(), query).await,
        Err(ProviderError::Unsupported(_))
    ));
    assert!(fixture.peer.requests().is_empty());
    provider.shutdown(operation_context()).await.unwrap();
}

/// Open a production ACP binding against the deterministic native-wire peer.
async fn provider_fixture(
    mode: &str,
    system_instructions: &str,
) -> (
    WireFixture,
    AntigravityProvider,
    forge_provider_api::OpenedSession,
) {
    use forge_provider_api::provider::Provider;
    let fixture = WireFixture::new(mode);
    let provider = connected_provider(&fixture);
    let opened = provider
        .thread_open(
            operation_context(),
            forge_provider_api::SessionRequest {
                thread_id: (forge_provider_api::testing::root_thread("fixture-owner")).clone(),
                mode: forge_provider_api::SessionMode::Interactive,
                workspace: fixture.directory.path().to_string_lossy().into_owned(),
                history: forge_provider_api::SessionHistory::Durable { resume: None },
                configuration: forge_provider_api::SessionConfiguration {
                    model: Default::default(),
                    access: forge_provider_api::access::AccessPolicy {
                        sandbox: false,
                        ..Default::default()
                    },
                    approval: forge_provider_api::approval::ApprovalMode::Ask,
                    resources: forge_provider_api::session::ResourceOverrides {
                        native_agents: mode == "children",
                        ..Default::default()
                    },
                },
                resource_lease: None,
                tools: Vec::new(),
                tool_endpoint: None,
                system_instructions: system_instructions.to_owned(),
            },
        )
        .await
        .unwrap();
    (fixture, provider, opened)
}

/// Create a fresh bounded host operation whose dropped cancellation source stays inert.
fn operation_context() -> forge_provider_api::OperationContext {
    let (_, cancellation) = forge_provider_api::OperationCancellation::channel();
    forge_provider_api::OperationContext::new(
        forge_provider_api::OperationId::new(uuid::Uuid::new_v4().to_string()).unwrap(),
        std::time::Duration::from_secs(10),
        cancellation,
    )
    .unwrap()
}

/// Create a provider that opens a new connection to the fixture's agent for each launch.
fn connected_provider(fixture: &WireFixture) -> AntigravityProvider {
    AntigravityProvider::from_connector(
        vec![fixture.peer.program()],
        fixture.directory.path().join("runtime"),
        fixture.peer.connector(),
    )
    .unwrap()
}

/// Maintain a temporary runtime and the agent serving its sessions.
struct WireFixture {
    peer: InMemoryPeer,
    directory: tempfile::TempDir,
}

impl WireFixture {
    /// Prepare the agent before opening a session or attempting discovery.
    fn new(mode: &str) -> Self {
        let directory = tempfile::tempdir().unwrap();
        let mode = mode.to_owned();
        let peer = InMemoryPeer::register(
            directory.path(),
            Box::new(move || wire_peer_handler(mode.clone())),
        );
        Self { peer, directory }
    }
}
