use crate::settled;
use forge_harness::{
    error::{Context, Result},
    protocol::input::{
        ApplyInput, InputAction, InputMessage, InputSnapshot, InputStatus, SessionStatus as Status,
    },
    session::ExchangeState,
};
use forge_history::{
    database::HistoryConnection,
    prompt::{self, PromptId},
};
use forge_protocol::message::Message;
use forge_provider_api::{ProviderErrorKind, testing::TestPromptTerminal};
use forge_test::SessionFixture;
use forge_test::protocol::input::GetInput;
use forge_test::protocol::task::TaskCommand;
use serde::Deserialize;

fn messages(input: &InputSnapshot) -> Vec<(&str, u64, &str, InputStatus)> {
    input
        .messages
        .iter()
        .map(|message| {
            (
                message.id.as_str(),
                message.revision,
                message.text.as_str(),
                message.status(),
            )
        })
        .collect()
}

#[tokio::test]
async fn idle_interrupt_keeps_input_unchanged() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let before = test.client.state(&test.session).await?;
    let reply = test
        .client
        .rpc(
            Some(&test.session),
            forge_test::protocol::input::InterruptTurn {},
        )
        .await?;
    assert!(reply.no_work());
    test.client.cancel_turn(&test.session).await?;
    let idle = test.client.state(&test.session).await?;
    assert_eq!(idle.status, Status::Idle);
    assert_eq!(messages(&idle.input), messages(&before.input));
    test.shutdown().await
}

#[tokio::test]
async fn usage_and_context_inspection_leave_the_live_prompt_alone() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let hold = test.client.hold_turn(&test.session).await?;
    let owner = Some(test.session.as_str());
    // The provider can enter the hold before the owner publishes its acceptance receipt.
    let before = loop {
        let input = test.client.rpc(owner, GetInput {}).await?;
        if input.messages.iter().any(|message| {
            message.id.as_str() == "running" && message.status() == InputStatus::Accepted
        }) {
            break input;
        }
        tokio::task::yield_now().await;
    };
    let report = test
        .client
        .rpc(owner, forge_test::protocol::history::InspectContext {})
        .await?;
    assert_eq!(report.session_id, test.session);
    assert!(
        test.client
            .rpc(owner, forge_test::protocol::history::ProviderUsage {})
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

async fn failed_input(test: &mut SessionFixture, id: &str) -> Result<InputMessage> {
    loop {
        let state = test.client.state(&test.session).await?;
        if state.status == Status::Idle
            && let Some(message) = state
                .input
                .messages
                .into_iter()
                .find(|m| m.id.as_str() == id && m.status() == InputStatus::Failed)
        {
            return Ok(message);
        }
        tokio::task::yield_now().await;
    }
}

#[tokio::test]
async fn retry_after_send_failure_keeps_one_prompt_id() -> Result<()> {
    let mut test = SessionFixture::builder().open().await?;
    let hold = test.client.hold_turn(&test.session).await?;
    test.provider()
        .outcome(
            [],
            TestPromptTerminal::RejectedBeforeDispatch(ProviderErrorKind::Timeout),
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
    #[expect(
        clippy::disallowed_methods,
        reason = "verify saved prompt identity independently of the live input queue"
    )]
    let history = HistoryConnection::read_only(&test.state.path().join("data"))?;
    let authored = latest_prompt_id(&history, &test.session)?;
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
        let state = test.client.state(&test.session).await?;
        if state.input.messages.is_empty() && state.status == Status::Idle {
            break;
        }
        tokio::task::yield_now().await;
    }
    let exchanges = test.store.list_exchange(&test.session)?;
    // The rejected attempt also owns a history row for this input.
    let mut retried = exchanges.iter().filter(|exchange| {
        exchange.input_message_id.as_deref() == Some("retry-message")
            && exchange.state() == ExchangeState::Complete
    });
    let exchange = retried.next().context("missing retried exchange")?;
    assert_eq!(
        prompt::opening_prompt_id(&history, &exchange.id)?.map(PromptId::get),
        Some(authored)
    );
    assert!(retried.next().is_none(), "retry ran twice");
    assert_eq!(latest_prompt_id(&history, &test.session)?, authored);
    test.shutdown().await
}

/// Get the newest saved prompt, which a retry must reuse.
fn latest_prompt_id(history: &HistoryConnection, session_id: &str) -> Result<i64> {
    Ok(history.query_row(
        "SELECT MAX(id) FROM prompt WHERE session_id = ?1",
        [session_id],
        |row| row.get(0),
    )?)
}

#[tokio::test]
async fn automatic_handoff_never_publishes_idle_between_turns() -> Result<()> {
    for goal in [false, true] {
        let mut test = SessionFixture::builder().open().await?;
        let first = test.client.hold(&test.session).await?;
        if goal {
            test.client
                .rpc(
                    Some(&test.session),
                    TaskCommand::goal("start-goal", "Keep working"),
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
        // The RPC reply can arrive before or after the document update.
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
                    handing_off: true,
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
