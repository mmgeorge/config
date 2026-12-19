//! Races at admission, commit, and shutdown that a service client cannot pause.
use super::super::{HarnessBroker, SessionController};
use crate::error::{Context, Result};
use crate::storage::SqliteStore;
use forge_protocol::message::Request;
use forge_protocol::outbound::MessageSender;

use std::sync::Arc;
use std::time::Duration;

struct MockOwnerFixture {
    controller: Arc<SessionController>,
    session: String,
    sink: MessageSender,
    reader: tokio::task::JoinHandle<Result<()>>,
    // Declared last: fields drop in order, and Windows cannot delete files still open.
    _root: tempfile::TempDir,
}

impl MockOwnerFixture {
    /// Start a controller with input attached.
    async fn start(client_id: &str) -> Result<Self> {
        let root = tempfile::tempdir()?;
        crate::checks::configure_fixture(root.path());
        let controller = SessionController::new(HarnessBroker::initialize(
            forge_test::provider::catalog(),
            super::super::mock_session(root.path(), client_id),
        )?)
        .await?;
        let session = controller.observer.session_id().to_owned();
        let (sink, output) = forge_protocol::outbound::channel();
        let reader = super::bootstrap::drain_output(output);
        controller.attach_input(&sink).await?;
        Ok(Self {
            controller,
            session,
            sink,
            reader,
            _root: root,
        })
    }

    fn control(&self) -> Result<crate::provider::mock_response::MockResponseControl> {
        self.controller
            .provider_handle()
            .mock_response_control()
            .context("mock control")
    }

    /// Queue one user prompt, as the editor's composer does.
    fn submit(&self, text: &str) -> Result<()> {
        use crate::input::{InputAction, InputIntent, InputMessage, InputOperation};
        self.controller
            .coordinator
            .submissions
            .apply(InputOperation {
                id: "submit-prompt".into(),
                control_revision: 0,
                after_control: None,
                action: InputAction::Submit {
                    message: Box::new(InputMessage::queued(crate::input::InputDraft {
                        id: "prompt".into(),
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

    /// Submit a prompt and wait until the provider holds its running turn.
    async fn hold_running_turn(&self) -> Result<()> {
        use crate::provider::mock_response::MockResponseCommand;
        let control = self.control()?;
        let hold = control
            .dispatch(
                &self.session,
                MockResponseCommand::Hold {
                    mode: None,
                    any_session: false,
                },
            )
            .await?;
        self.submit("Inspect the sources")?;
        control
            .dispatch(
                &self.session,
                MockResponseCommand::Wait {
                    id: match hold {
                        crate::provider::mock_response::MockReply::Held { id } => id,
                        _ => crate::error::bail!("missing provider hold"),
                    },
                },
            )
            .await?;
        Ok(())
    }

    /// Read the session's exchanges from durable history.
    fn exchanges(&self) -> Result<Vec<crate::exchange::Exchange>> {
        SqliteStore::read_only(&self.controller.data_root)?.list_exchange(&self.session)
    }

    /// Read the currently running live exchange from resident presentation state.
    fn live_exchange(&self, exchange_id: &str) -> Option<crate::exchange::Exchange> {
        self.controller
            .presentation
            .lock()
            .expect("presentation lock")
            .live_exchange(exchange_id)
            .cloned()
    }

    /// Stop the owner and its publication reader.
    async fn finish(self) -> Result<()> {
        self.controller.finish_exchange_owner().await?;
        drop(self.sink);
        self.reader.abort();
        Ok(())
    }
}

/// Stop can end task creation before it obtains compatibility control.
#[tokio::test]
async fn stop_revokes_task_creation_while_control_is_held() -> Result<()> {
    use crate::exchange::{
        command::{
            Command, CommandFailure, CommandId, CommandRequest, InputControl, NewGoal, TaskCommand,
            TaskCommandFailure,
        },
        journal::CommandState,
    };

    let fixture = MockOwnerFixture::start("stop-task-preparation").await?;
    let gate = fixture
        .controller
        .coordinator
        .control
        .clone()
        .acquire_owned()
        .await?;
    let operation = CommandId::new("waiting-goal")?;
    let request = CommandRequest {
        id: operation.clone(),
        command: Command::Task(TaskCommand::StartGoal(NewGoal::new("The new goal".into())?)),
        input_control: InputControl::AtExecution,
    };
    let controller = fixture.controller.clone();
    let sink = fixture.sink.clone();
    let creation = tokio::spawn(async move {
        controller
            .exchange_owner
            .execute_identified(request, sink)
            .await
    });
    loop {
        let record = fixture
            .controller
            .exchange_owner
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
        foreground_id: Option<&'a str>,
    }
    super::super::cancellation::apply(
        &fixture.controller,
        &Request::new(
            2,
            "session.active.turn.cancel",
            StopGoal {
                operation_id: "stop-waiting-goal",
                foreground_id: None,
            },
        )?,
        &fixture.sink,
    )
    .await?;
    assert!(creation.await?.is_err());
    let receipt = fixture
        .controller
        .exchange_owner
        .command_status(operation)
        .await?
        .context("missing goal command receipt")?;
    assert!(matches!(
        receipt.completion(),
        Some(Err(CommandFailure::Task(
            TaskCommandFailure::PreparationStopped
        )))
    ));
    assert!(fixture.controller.task_controller.current()?.is_none());
    assert!(fixture.exchanges()?.is_empty());
    drop(gate);
    fixture.finish().await
}

fn write_scope_command(operation_id: &str) -> Result<crate::exchange::command::CommandRequest> {
    use crate::protocol::configuration::{PermissionChange, SetPermission};
    use forge_protocol::RpcRequest;
    let request =
        SetPermission::new(operation_id, PermissionChange::ToggleWriteEnabled).into_request(1)?;
    super::super::native_permission::decode_command(&request)
}

/// A rolled-back storage commit cannot publish a new access limit or dispatch a replacement.
#[tokio::test]
async fn write_scope_leaves_old_policy_on_commit_failure() -> Result<()> {
    let fixture = MockOwnerFixture::start("write-scope-commit-failure").await?;
    {
        let broker = fixture.controller.broker.lock().await;
        crate::broker::test::execute_owner_fixture_sql(
            &broker,
            "CREATE TEMP TRIGGER reject_write_scope
             BEFORE UPDATE OF configuration_operation_json ON session
             WHEN OLD.configuration_operation_json IS NULL AND NEW.configuration_operation_json IS NOT NULL
             BEGIN SELECT RAISE(ABORT,'mock configuration commit failure'); END;",
        )?;
    }
    fixture.hold_running_turn().await?;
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
        fixture.controller.exchange_owner.execute_identified(
            write_scope_command("reject-write-scope")?,
            fixture.sink.clone(),
        ),
    )
    .await
    .context("write-scope acknowledgement was lost")?;
    assert!(result.is_err(), "{result:?}");
    assert_eq!(
        fixture
            .controller
            .observer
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
    // A rolled-back owner command fences normal intake. Use the replacement owner's cleanup
    // path, which releases that failed generation without another domain commit.
    tokio::time::timeout(Duration::from_secs(2), async {
        fixture.control()?.cancel_session(&fixture.session).await?;
        fixture.controller.stop_failed_owner(false).await?;
        fixture.finish().await
    })
    .await
    .context("could not retire the failed write-scope owner")?
}

/// Keep a queued prompt when shutdown wins before preparation can publish a foreground.
#[tokio::test]
async fn exit_during_input_preparation_keeps_the_unsent_prompt_queued() -> Result<()> {
    let fixture = MockOwnerFixture::start("exit-preparation").await?;
    let generation = fixture.controller.provider_lane.write().await;
    fixture.submit("Keep this unsent prompt")?;
    let queue = &fixture.controller.coordinator.submissions;
    while !queue
        .snapshot()?
        .messages
        .iter()
        .any(|message| message.delivery() == crate::input::InputDelivery::Delivering)
    {
        tokio::task::yield_now().await;
    }
    fixture.controller.exchange_owner.close().await;
    while fixture
        .controller
        .exchange_owner
        .input_ready(fixture.sink.clone())
        .await
        .is_ok()
    {}
    drop(generation);
    tokio::time::timeout(
        Duration::from_secs(1),
        fixture.controller.finish_exchange_owner(),
    )
    .await
    .context("the closed owner waited on a new foreground handoff")??;

    let snapshot = queue.snapshot()?;
    assert_eq!(snapshot.messages.len(), 1);
    assert_eq!(
        snapshot.messages[0].delivery(),
        crate::input::InputDelivery::Queued
    );
    assert!(fixture.exchanges()?.is_empty());
    fixture.finish().await
}
