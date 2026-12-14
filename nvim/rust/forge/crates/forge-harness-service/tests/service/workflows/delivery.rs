use super::*;
use forge_harness::protocol::SessionCommand;
use forge_harness::protocol::configuration::{ConfigureSession, PermissionChange, SetPermission};
use forge_harness::protocol::input::InputSnapshot;
use forge_harness::protocol::input::{
    ApplyInput, GetInput, InputAction, InputDelivery, InputMessage,
};
use forge_protocol::message::Message;
use forge_provider_api::{ProviderFailureKind, testing::TestPromptTerminal};
use forge_test::provider::step;
use serde::Deserialize;

use forge_harness::protocol::input::{ActiveState, SessionStatus as Status, WorkflowActivity};

async fn delivery_state(test: &mut Test) -> Result<ActiveState> {
    test.client.state(&test.session).await
}

fn messages(input: &InputSnapshot) -> Vec<(&str, u64, &str, InputDelivery)> {
    input
        .messages
        .iter()
        .map(|message| {
            (
                message.id.as_str(),
                message.revision,
                message.text.as_str(),
                message.delivery(),
            )
        })
        .collect()
}

#[tokio::test]
async fn idle_interrupt_keeps_input_unchanged() -> Result<()> {
    let mut test = Test::new().await?;
    let before = delivery_state(&mut test).await?;
    let reply = test
        .client
        .rpc(
            Some(&test.session),
            forge_harness::protocol::input::InterruptTurn {},
        )
        .await?;
    assert!(reply.no_work());
    test.client.cancel_turn(&test.session).await?;
    let idle = delivery_state(&mut test).await?;
    assert_eq!(idle.status, Status::Idle);
    assert_eq!(messages(&idle.input), messages(&before.input));
    test.shutdown().await
}

#[tokio::test]
async fn permission_replays_are_idempotent() -> Result<()> {
    let mut test = Test::new().await?;
    let before = delivery_state(&mut test).await?;
    let initial = before.session.access.write_access;
    for (operation, changed) in [("first", true), ("second", false), ("first", false)] {
        test.client
            .rpc(
                Some(&test.session),
                SetPermission::new(operation, PermissionChange::ToggleWriteEnabled),
            )
            .await?;
        let current = delivery_state(&mut test).await?;
        let write = current.session.access.write_access;
        assert_eq!(write != initial, changed, "operation {operation}");
    }
    test.shutdown().await
}

#[tokio::test]
async fn usage_and_context_inspection_leave_the_live_prompt_alone() -> Result<()> {
    let mut test = Test::new().await?;
    let hold = test.client.hold_turn(&test.session).await?;
    let owner = Some(test.session.as_str());
    let before = test.client.rpc(owner, GetInput {}).await?;
    let report = test
        .client
        .rpc(owner, forge_harness::protocol::history::InspectContext {})
        .await?;
    assert_eq!(report.session_id, test.session);
    assert!(
        test.client
            .rpc(owner, forge_harness::protocol::history::ProviderUsage {})
            .await?
            .is_none()
    );
    test.client
        .rpc(owner, forge_harness::protocol::history::TokenUsage {})
        .await?;
    let after = test.client.rpc(owner, GetInput {}).await?;
    assert_eq!(messages(&before), messages(&after));
    test.client.release(&test.session, &hold).await?;
    assert_eq!(
        settled(&test.store, &test.session, 1).await?[0].turn.len(),
        1
    );
    test.shutdown().await
}

async fn failed_input(test: &mut Test, id: &str) -> Result<InputMessage> {
    loop {
        let state = delivery_state(test).await?;
        if state.status == Status::Idle
            && let Some(message) = state
                .input
                .messages
                .into_iter()
                .find(|m| m.id == id && m.delivery() == InputDelivery::Failed)
        {
            return Ok(message);
        }
        tokio::task::yield_now().await;
    }
}

#[tokio::test]
async fn retry_after_pre_dispatch_failure_keeps_one_authored_prompt() -> Result<()> {
    let mut test = Test::new().await?;
    let hold = test.client.hold_turn(&test.session).await?;
    test.provider()
        .outcome(
            [],
            TestPromptTerminal::RejectedBeforeDispatch(ProviderFailureKind::Timeout),
        )
        .await?;
    test.client
        .queue(&test.session, "retry-message", "Try once more")
        .await?;
    test.client.release(&test.session, &hold).await?;
    let failed = failed_input(&mut test, "retry-message").await?;
    assert!(
        failed
            .error()
            .is_some_and(|error| error.to_lowercase().contains("timeout")),
        "{failed:?}"
    );
    let authored = test
        .store
        .latest_prompt_id(&test.session)?
        .context("missing authored prompt after dispatch failure")?;
    let retry = ApplyInput::new(
        "retry",
        InputAction::Retry {
            id: failed.id,
            revision: failed.revision,
        },
    );
    for _ in 0..2 {
        let response = test.client.rpc(Some(&test.session), retry.clone()).await?;
        assert!(response.error.is_none(), "{response:?}");
    }
    loop {
        let state = delivery_state(&mut test).await?;
        if state.input.messages.is_empty() && state.status == Status::Idle {
            break;
        }
        tokio::task::yield_now().await;
    }
    let exchanges = test.store.list_exchange(&test.session)?;
    // The rejected attempt also owns a history row for this input.
    let mut deliveries = exchanges.iter().filter(|exchange| {
        exchange.input_message_id.as_deref() == Some("retry-message")
            && exchange.state() == ExchangeState::Complete
    });
    let delivered = deliveries.next().context("missing retried exchange")?;
    assert_eq!(test.store.opening_prompt_id(&delivered.id)?, Some(authored));
    assert!(deliveries.next().is_none(), "retry delivered twice");
    assert_eq!(test.store.latest_prompt_id(&test.session)?, Some(authored));
    test.shutdown().await
}

#[tokio::test]
async fn steering_a_child_report_continuation_keeps_the_parent_exchange() -> Result<()> {
    let mut test = Test::new().await?;
    test.client
        .rpc(
            Some(&test.session),
            ConfigureSession::default().subagent_tools(true),
        )
        .await?;
    test.provider()
        .turn([
            step::barrier("before-delegation"),
            step::tool(
                "agent_spawn",
                forge_harness::agent::SpawnAgentRequest {
                    profile: Some("worker".into()),
                    text: "Inspect the sources".into(),
                    access: None,
                },
            ),
            step::response("Waiting for the child"),
        ])
        .await?;
    test.submit("Delegate an inspection").await?;
    test.client.wait(&test.session, "before-delegation").await?;
    let hold = test.client.hold(&test.session).await?;
    test.client
        .release(&test.session, "before-delegation")
        .await?;
    let report = test.client.wait(&test.session, &hold).await?;
    assert!(report.contains("final_answer"), "{report}");
    let pending = test.store.list_exchange(&test.session)?;
    assert_eq!(pending.len(), 1);
    assert!(
        pending[0].response().is_none(),
        "a parent waiting for its child exposed an interim answer"
    );
    let instructions = ["Name the exported types", "Include source paths"];
    for text in instructions {
        test.submit(text).await?;
    }
    loop {
        let queue = test.client.rpc(Some(&test.session), GetInput {}).await?;
        if queue
            .messages
            .iter()
            .all(|m| m.delivery() == InputDelivery::Accepted)
        {
            break;
        }
        tokio::task::yield_now().await;
    }
    test.client.release(&test.session, &hold).await?;
    let exchanges = settled(&test.store, &test.session, 1).await?;
    assert_eq!(exchanges[0].state(), ExchangeState::Complete);
    let interim = exchanges[0]
        .turn
        .iter()
        .flat_map(|turn| turn.messages())
        .find(|message| message.text() == "Waiting for the child")
        .context("missing interim message in saved history")?;
    assert_eq!(
        interim.role(),
        Some(forge_provider_api::AgentMessageRole::Commentary)
    );
    let (_, answer) = exchanges[0].response().context("missing final response")?;
    assert_ne!(answer.text(), interim.text());
    for expected in instructions {
        assert!(
            exchanges[0]
                .input_nodes()
                .any(|input| input.text.contains(expected)),
            "missing steer {expected}"
        );
    }
    test.shutdown().await
}

#[tokio::test]
async fn automatic_handoff_never_publishes_idle_between_turns() -> Result<()> {
    for goal in [false, true] {
        let mut test = Test::new().await?;
        let first = test.client.hold(&test.session).await?;
        if goal {
            test.client
                .rpc(
                    Some(&test.session),
                    SessionCommand::goal("start-goal", "Keep working"),
                )
                .await?;
        } else {
            test.submit("Inspect the sources").await?;
        }
        test.client.wait(&test.session, &first).await?;
        if !goal {
            test.queue("Read the report").await?;
        }
        let next = test.client.hold(&test.session).await?;
        // Only publications after the hold reply describe the handoff.
        test.client.discard_buffered_notifications();
        test.client.send_release(&test.session, &first).await?;
        let waiting = test.client.send_wait(&test.session, &next).await?;
        // Delivery of the RPC reply is independent of the visual publication lane.
        // Observe the actual transition through the first working frame of the successor.
        let mut handoff = false;
        let mut working = false;
        let mut reached = false;
        while !(reached && working) {
            let message = test.client.frame().await?;
            let status = match message {
                Message::Response(reply) if reply.id == waiting => {
                    assert!(reply.error().is_none(), "{reply:?}");
                    reached = true;
                    continue;
                }
                Message::Event(event) if !goal && event.event == "document_changed" => {
                    #[derive(Deserialize)]
                    struct DocumentUpdate {
                        status: Option<Status>,
                    }
                    event.decode_payload::<DocumentUpdate>()?.status
                }
                Message::Event(event) if goal && event.event == "session_changed" => {
                    #[derive(Deserialize)]
                    struct ExecutionUpdate {
                        snapshot: Execution,
                    }
                    #[derive(Deserialize)]
                    struct Execution {
                        status: Option<Status>,
                    }
                    event.decode_payload::<ExecutionUpdate>()?.snapshot.status
                }
                _ => continue,
            };
            let Some(status) = status else { continue };
            assert_ne!(status, Status::Idle, "{status:?}");
            if matches!(
                status,
                Status::Working {
                    activity: WorkflowActivity::HandingOff,
                    ..
                }
            ) {
                handoff = true;
            } else if handoff && matches!(status, Status::Working { .. }) {
                working = true;
            }
        }
        test.client
            .provider(&test.session)
            .cancel_hold(&next)
            .await?;
        test.shutdown().await?;
    }
    Ok(())
}
