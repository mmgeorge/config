//! Keep an unfinished native item independent of a completed retry and subsequent work.
use crate::plan_review::submit_plan;
use forge_exchange::turn::ToolState;
use forge_harness::{
    error::{Context, Result},
    protocol::{
        SessionCommand,
        configuration::ConfigureSession,
        plan::ExecuteSelection,
    },
    session::{ApprovalMode, Exchange, ExchangeState},
};
use forge_harness::task::{TaskKind, TaskStatus};
use forge_provider_api::{
    InspectableArguments, FinishedItem, ItemEvent, ItemId, ItemStart, ToolSnapshot,
    ToolDescriptor, ToolItemEvent, ToolOutcome,
    permissions::{PermissionRequest, PermissionResponse, PermissionSubject, PermissionTarget},
    turn::{TurnEndReason, TurnOutcome},
};
use forge_test::{SessionFixture, provider::{HeldTurn, held_provider}};
use std::time::Duration;

const COMPLETED: TurnOutcome = TurnOutcome::Completed {
    stop_reason: TurnEndReason::Normal,
};

/// Verify that a missing tool result neither pauses a goal nor claims a later turn's result.
#[tokio::test(start_paused = true)]
async fn goal_continues_after_retry_and_reuses_the_original_item_id() -> Result<()> {
    let providers = crate::MockProvider::default();
    let (native, mut turns) = held_provider(crate::descriptor());
    providers.session(crate::with_models(native));
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    allow_operations(&mut test).await?;
    test.client
        .rpc(
            Some(&test.session),
            SessionCommand::goal("catalog", "Reconcile the catalog"),
        )
        .await?;
    let first = turns.recv().await.context("missing goal invocation")?;
    let exchange = first.request.scope.exchange_id.to_string();
    let original = retry_and_continue(&first).await?;
    first.finish(COMPLETED)?;

    let next = turns.recv().await.context("goal did not continue")?;
    assert_running(&mut test, TaskKind::Goal).await?;
    let next_exchange = next.request.scope.exchange_id.to_string();
    start(&next, &original, "Check the new index").await?;
    succeed(&next, &original).await?;
    next.finish(COMPLETED)?;
    let _continuation = turns.recv().await.context("missing next goal turn")?;
    let first = saved_retry(&test, &exchange)?;
    assert_eq!(item_state(&first, &original)?, ToolState::Unknown);
    let second = test
        .store
        .load_exchange(&next_exchange)?
        .context("missing goal continuation")?;
    assert_eq!(second.state(), ExchangeState::Complete);
    assert_eq!(item_state(&second, &original)?, ToolState::Completed);
    test.client.cancel_turn(&test.session).await?;
    test.shutdown().await
}

/// Preserve a late original result after the retry while implementing an accepted plan.
#[tokio::test]
async fn implementation_accepts_a_late_tool_result_after_the_former_deadline() -> Result<()> {
    let mut planner = SessionFixture::builder().open().await?;
    let plan = submit_plan(&mut planner).await?;
    let setup = SessionFixture::builder()
        .state(planner.state.clone())
        .resume(planner.session.clone());
    planner.shutdown().await?;
    let providers = crate::MockProvider::default();
    let (native, mut turns) = held_provider(crate::descriptor());
    providers.session(crate::with_models(native));
    let mut test = setup.provider(providers).open().await?;
    test.client
        .rpc(
            Some(&test.session),
            ExecuteSelection {
                approval_mode: Some(ApprovalMode::Allow),
                plan_compact: Some(false),
                ..ExecuteSelection::for_plan(&plan)
            },
        )
        .await?;
    let turn = turns.recv().await.context("missing implementation")?;
    let exchange = turn.request.scope.exchange_id.to_string();
    // Only the item lifecycle uses simulated time. Plan submission and
    // shutdown both coordinate with work outside the Tokio scheduler.
    tokio::time::pause();
    let original = retry_and_continue(&turn).await?;
    succeed(&turn, &original).await?;
    tokio::time::resume();
    turn.finish(COMPLETED)?;

    let _continuation = turns.recv().await.context("implementation paused")?;
    assert_running(&mut test, TaskKind::Implement).await?;
    let saved = saved_retry(&test, &exchange)?;
    assert_eq!(item_state(&saved, &original)?, ToolState::Completed);
    test.client.cancel_turn(&test.session).await?;
    test.shutdown().await
}

/// Use the normal authorization callback without a pending approval.
async fn allow_operations(test: &mut SessionFixture) -> Result<()> {
    test.client
        .rpc(
            Some(&test.session),
            ConfigureSession::default().approval_mode(ApprovalMode::Allow),
        )
        .await?;
    Ok(())
}

/// Wait past the former ten-minute deadline before exercising another authorized operation.
async fn retry_and_continue(turn: &HeldTurn) -> Result<ItemId> {
    let original = ItemId::new("initial")?;
    let retry = ItemId::new("retry")?;
    start(turn, &original, "Refresh catalog").await?;
    start(turn, &retry, "Refresh catalog").await?;
    succeed(turn, &retry).await?;
    tokio::time::advance(Duration::from_secs(620)).await;
    let audit = ItemId::new("audit")?;
    start(turn, &audit, "Inspect catalog totals").await?;
    succeed(turn, &audit).await?;
    Ok(original)
}

/// Exercise the real authorization callback after the provider announces execution.
async fn start(turn: &HeldTurn, item: &ItemId, title: &str) -> Result<()> {
    let descriptor = ToolDescriptor {
        name: "catalog".into(),
        title: title.into(),
        semantics: Default::default(),
        arguments: InspectableArguments::empty(),
    };
    turn.item(item, ItemEvent::Started(ItemStart::ToolCall(descriptor)))
        .await?;
    turn.item(
        item,
        ItemEvent::Tool {
            event: ToolItemEvent::ExecutionStarted,
        },
    )
    .await?;
    let permission = PermissionRequest {
        id: format!("{}-{item}", turn.request.turn_id),
        provider: crate::descriptor().kind,
        subject: PermissionSubject::Tool(item.clone()),
        reason: None,
        target_list: vec![PermissionTarget::Tool {
            target: "catalog".into(),
        }],
    };
    let answer = turn
        .request
        .permissions
        .authorize(&turn.request.scope, permission)
        .await;
    assert!(matches!(answer, PermissionResponse::Allow), "{answer:?}");
    Ok(())
}

/// Report only the successful result that belongs to the supplied provider item.
async fn succeed(turn: &HeldTurn, item: &ItemId) -> Result<()> {
    let result = ToolSnapshot {
        outcome: ToolOutcome::Succeeded,
        descriptor: None,
        output: None,
        changes: Default::default(),
    };
    turn.item(item, ItemEvent::Completed(FinishedItem::ToolCall(result)))
        .await?;
    Ok(())
}

/// Verify that the owner kept the same workflow active across settlement.
async fn assert_running(test: &mut SessionFixture, kind: TaskKind) -> Result<()> {
    let state = test.client.state(&test.session).await?;
    let task = state.session.active_task.context("missing active task")?;
    assert_eq!(task.kind(), kind);
    assert_eq!(task.status(), TaskStatus::Running);
    Ok(())
}

/// Check that the retry and subsequent work each have one successful record.
fn saved_retry(test: &SessionFixture, id: &str) -> Result<Exchange> {
    let exchange = test.store.load_exchange(id)?.context("missing exchange")?;
    assert_eq!(exchange.state(), ExchangeState::Complete);
    assert!(exchange.tool_timeout.is_empty());
    for name in ["retry", "audit"] {
        assert_eq!(
            item_state(&exchange, &ItemId::new(name)?)?,
            ToolState::Completed
        );
    }
    Ok(exchange)
}

/// Locate exactly one saved observation for this item within its exchange.
fn item_state(exchange: &Exchange, id: &ItemId) -> Result<ToolState> {
    let mut matching = exchange.tools().filter(|(_, tool)| tool.id == id.as_str());
    let (_, tool) = matching.next().context("missing catalog operation")?;
    assert!(matching.next().is_none(), "duplicate item {id}");
    Ok(tool.state())
}
