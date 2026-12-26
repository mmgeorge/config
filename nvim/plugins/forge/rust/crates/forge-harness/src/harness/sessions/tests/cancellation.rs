//! Races at admission, history commit, and shutdown that require a held session.

use super::input::InputSession;
use crate::error::{Context, Result};
use forge_protocol::message::Request;
use std::time::Duration;

/// Stop can end task creation before it obtains compatibility control.
#[tokio::test]
async fn stop_revokes_task_creation_while_control_is_held() -> Result<()> {
    use crate::session::{
        command::{
            Command, CommandError, CommandId, CommandRequest, NewTask, TaskCommand,
            TaskCommandError,
        },
        command_records::CommandState,
    };

    let fixture = InputSession::start("stop-waiting-task").await?;
    let gate = fixture
        .handle
        .services
        .command_lock
        .clone()
        .acquire_owned()
        .await?;
    let operation = CommandId::new("waiting-goal")?;
    let request = CommandRequest {
        id: operation.clone(),
        command: Command::Task(TaskCommand::StartGoal(NewTask::new("The new goal".into())?)),
    };
    let handle = fixture.handle.clone();
    let sink = fixture.sink.clone();
    let creation =
        tokio::spawn(async move { handle.sender.execute_identified(request, sink).await });
    loop {
        let record = fixture
            .handle
            .sender
            .command_status(operation.clone())
            .await?;
        if record.is_some_and(|record| matches!(record.state, CommandState::Active { .. })) {
            break;
        }
        tokio::task::yield_now().await;
    }
    #[derive(serde::Serialize)]
    struct StopGoal<'a> {
        operation_id: &'a str,
        #[serde(rename = "foreground_id")]
        target_operation: Option<&'a str>,
    }
    super::super::cancellation::apply(
        &fixture.handle,
        &Request::new(
            2,
            "session.active.turn.cancel",
            StopGoal {
                operation_id: "stop-waiting-goal",
                target_operation: None,
            },
        )?,
        &fixture.sink,
    )
    .await?;
    assert!(creation.await?.is_err());
    let receipt = fixture
        .handle
        .sender
        .command_status(operation)
        .await?
        .context("missing goal command receipt")?;
    assert!(matches!(
        receipt.into_result(),
        Some(Err(CommandError::Task(TaskCommandError::CommandStopped)))
    ));
    assert!(fixture.handle.services.tasks.current()?.is_none());
    assert!(fixture.exchanges()?.is_empty());
    drop(gate);
    fixture.finish().await
}

/// Reject a delayed Stop after the session restarts or a different operation starts.
#[tokio::test]
async fn stop_matches_only_the_selected_idle_session_or_terminal_operation() -> Result<()> {
    use crate::session::command::StopTarget;

    let fixture = InputSession::start("stop-target").await?;
    let services = &fixture.handle.services;
    let epoch = services.view.runtime_epoch().to_owned();
    let previous = services
        .view
        .activity
        .read()
        .map_err(|_| crate::HarnessError::Poisoned("session activity lock poisoned"))?
        .last_operation_id;
    let operation = uuid::Uuid::new_v4();
    let replacement = uuid::Uuid::new_v4();
    let target = StopTarget::Idle {
        runtime_epoch: epoch.clone(),
        previous_operation: previous,
        operation_with_terminals: Some(operation),
    };
    assert!(services.matches_stop(&target, None));
    assert!(services.matches_stop(&target, Some(operation)));
    assert!(!services.matches_stop(&target, Some(replacement)));
    assert!(!services.matches_stop(
        &StopTarget::Idle {
            runtime_epoch: epoch,
            previous_operation: Some(replacement),
            operation_with_terminals: None,
        },
        None,
    ));
    assert!(!services.matches_stop(
        &StopTarget::Idle {
            runtime_epoch: "previous-runtime".into(),
            previous_operation: previous,
            operation_with_terminals: Some(operation),
        },
        Some(operation),
    ));
    assert!(!services.matches_stop(
        &StopTarget::Checks {
            operation: None,
            run: "finished-check".into()
        },
        None,
    ));
    fixture.finish().await
}

fn write_scope_command(operation_id: &str) -> Result<crate::session::command::CommandRequest> {
    use crate::protocol::configuration::{PermissionChange, SetPermission};
    use forge_protocol::RpcRequest;
    let request =
        SetPermission::new(operation_id, PermissionChange::ToggleWriteEnabled).into_request(1)?;
    super::super::configuration::decode_permission(&request)
}

/// A rolled-back storage commit cannot publish a new access limit or dispatch a replacement.
#[tokio::test]
async fn write_scope_leaves_old_policy_on_commit_failure() -> Result<()> {
    let fixture = InputSession::start("write-scope-commit-failure").await?;
    {
        let live = fixture.handle.session.lock().await;
        crate::session::test::fixture_connection(&live).execute_batch(
            "CREATE TEMP TRIGGER reject_write_scope
             BEFORE UPDATE OF settings ON session
             WHEN json_extract(OLD.settings,'$.applied.access.write_access')
               IS NOT json_extract(NEW.settings,'$.applied.access.write_access')
             BEGIN SELECT RAISE(ABORT,'mock configuration commit failure'); END;",
        )?;
    }
    let hold = fixture.hold().await?;
    fixture.submit("prompt", "Inspect the sources")?;
    fixture.wait(&hold).await?;
    let exchange_id = tokio::time::timeout(Duration::from_secs(3), async {
        loop {
            if let Some(exchange) = fixture.exchanges()?.first()
                && fixture
                    .live_exchange(&exchange.id)
                    .is_some_and(|live| live.turn.len() == 1)
            {
                return Ok::<_, crate::error::HarnessError>(exchange.id.clone());
            }
            tokio::task::yield_now().await;
        }
    })
    .await
    .context("mock did not publish the held native start")??;
    let result = tokio::time::timeout(
        Duration::from_secs(3),
        fixture.handle.sender.execute_identified(
            write_scope_command("reject-write-scope")?,
            fixture.sink.clone(),
        ),
    )
    .await
    .context("write-scope acknowledgement was lost")?;
    assert!(result.is_err(), "{result:?}");
    assert_eq!(
        fixture
            .handle
            .services
            .view
            .snapshot()?
            .session
            .access
            .write_access,
        crate::session::WriteScope::Workspace
    );
    assert_eq!(
        fixture
            .live_exchange(&exchange_id)
            .context("live exchange disappeared")?
            .turn
            .len(),
        1
    );
    // A rejected write closes the session to new commands. Retire the failed session.
    tokio::time::timeout(Duration::from_secs(2), async {
        fixture
            .handle
            .provider_handle()
            .mock_response_control()
            .context("mock control")?
            .cancel_session(&fixture.session);
        fixture.handle.stop_failed_session(false).await?;
        fixture.finish().await
    })
    .await
    .context("could not retire the session after a failed write-scope update")?
}

/// Keep the prompt queued if shutdown happens before the provider receives it.
#[tokio::test]
async fn shutdown_before_provider_send_keeps_the_prompt_queued() -> Result<()> {
    let fixture = InputSession::start("shutdown-before-send").await?;
    let generation = fixture.handle.services.provider.lane.write().await;
    fixture.submit("prompt", "Keep this unsent prompt")?;
    let queue = &fixture.handle.services.view.input;
    while !queue
        .snapshot()?
        .messages
        .iter()
        .any(|message| message.status() == crate::session::input::InputStatus::Sending)
    {
        tokio::task::yield_now().await;
    }
    fixture.handle.sender.close().await;
    let closed = crate::session::command::CommandId::new("closed")?;
    while fixture
        .handle
        .sender
        .command_status(closed.clone())
        .await
        .is_ok()
    {}
    drop(generation);
    tokio::time::timeout(Duration::from_secs(1), fixture.handle.finish_session_task())
        .await
        .context("the closed session waited for a new turn")??;

    let snapshot = queue.snapshot()?;
    assert_eq!(snapshot.messages.len(), 1);
    assert_eq!(
        snapshot.messages[0].status(),
        crate::session::input::InputStatus::Queued
    );
    assert!(fixture.exchanges()?.is_empty());
    fixture.finish().await
}
