use super::super::{Session, SessionFixture, SessionHandle, mock_session};
use super::bootstrap::{drain_output, initialize, service};
use crate::error::{Context, Result};
use crate::history::HistoryStore;
use crate::protocol::input::{ApplyInput, InputOperation};
use forge_protocol::outbound::MessageSender;
use std::path::Path;
use std::sync::Arc;
use std::time::Duration;

/// Run a mock session with input attached.
pub(super) struct InputSession {
    pub(super) handle: Arc<SessionHandle>,
    pub(super) session: String,
    pub(super) sink: MessageSender,
    reader: tokio::task::JoinHandle<Result<()>>,
    // Declared last: fields drop in order, and Windows cannot delete files still open.
    _root: tempfile::TempDir,
}

impl InputSession {
    /// Start the mock session and subscribe to its input queue.
    pub(super) async fn start(client_id: &str) -> Result<Self> {
        let root = tempfile::tempdir()?;
        crate::session::checks::configure_fixture(root.path());
        let handle = start_fixture_session(root.path(), client_id, None)?;
        let session = handle.services.view.session_id().to_owned();
        let (sink, output) = forge_protocol::outbound::channel();
        let reader = drain_output(output);
        handle.attach_input(&sink)?;
        Ok(Self {
            handle,
            session,
            sink,
            reader,
            _root: root,
        })
    }

    /// Send a command to the mock provider.
    pub(super) async fn control(
        &self,
        command: crate::session::provider::mock_response::MockResponseCommand,
    ) -> Result<crate::session::provider::mock_response::MockReply> {
        self.handle
            .provider_handle()
            .mock_response_control()
            .context("mock control")?
            .apply_command(&self.session, command)
            .await
    }

    /// Script a reply that waits at the named barrier.
    pub(super) async fn held_reply(&self, id: &str, text: &str) -> Result<()> {
        use forge_provider_api::testing::{TestPromptScript, TestPromptTerminal};
        use forge_provider_fixtures::step::{barrier, response};
        let script = TestPromptScript {
            acceptance: Default::default(),
            steps: vec![barrier(id), response(text)],
            terminal: TestPromptTerminal::Completed,
        };
        self.control(
            crate::session::provider::mock_response::MockResponseCommand::Script { script },
        )
        .await?;
        Ok(())
    }

    /// Hold the next provider turn and get its barrier ID.
    pub(super) async fn hold(&self) -> Result<String> {
        let held = self
            .control(
                crate::session::provider::mock_response::MockResponseCommand::Hold {
                    mode: None,
                    any_session: false,
                },
            )
            .await?;
        let crate::session::provider::mock_response::MockReply::Held { id } = held else {
            crate::error::bail!("missing provider hold")
        };
        Ok(id)
    }

    /// Wait for the provider to reach the barrier.
    pub(super) async fn wait(&self, id: &str) -> Result<()> {
        self.control(
            crate::session::provider::mock_response::MockResponseCommand::Wait {
                id: id.to_owned(),
            },
        )
        .await
        .with_context(|| format!("provider did not reach hold {id}"))?;
        Ok(())
    }

    /// Release the provider barrier.
    pub(super) async fn release(&self, id: &str) -> Result<()> {
        self.control(
            crate::session::provider::mock_response::MockResponseCommand::Release {
                id: id.to_owned(),
            },
        )
        .await?;
        Ok(())
    }

    /// Read the saved exchanges for this session.
    pub(super) fn exchanges(&self) -> Result<Vec<crate::session::Exchange>> {
        HistoryStore::read_only(&self.handle.services.view.data_root)?.list_exchange(&self.session)
    }

    /// Read the live exchange without requiring a SQLite commit.
    pub(super) fn live_exchange(&self, id: &str) -> Option<crate::session::Exchange> {
        self.handle
            .services
            .view
            .timeline
            .lock()
            .expect("timeline lock")
            .live_exchange(id)
            .map(|exchange| (**exchange).clone())
    }

    /// Read the exchange after the session applies the provider turn start.
    pub(super) async fn started_exchange(
        &self,
        history: &HistoryStore,
    ) -> Result<crate::session::Exchange> {
        loop {
            if let Some(exchange) = history.latest_exchange(&self.session)?
                && let Some(live) = self.live_exchange(&exchange.id)
                && !live.turn.is_empty()
            {
                return Ok(live);
            }
            tokio::task::yield_now().await;
        }
    }

    /// Keep queued inputs waiting while the caller inspects the just-settled turn.
    pub(super) async fn park_after_reply(
        &self,
        id: &str,
    ) -> Result<crate::session::provider_slot::ProviderPermit> {
        self.release(id).await?;
        Ok(self.handle.services.provider_slot.acquire().await?)
    }

    /// Queue one user prompt, as the editor's composer does.
    pub(super) fn submit(&self, id: &str, text: &str) -> Result<()> {
        self.handle
            .services
            .view
            .input
            .apply(Self::submission(id, text, true)?)?;
        Ok(())
    }

    /// Build an input operation with the requested steering choice.
    pub(super) fn submission(id: &str, text: &str, can_steer: bool) -> Result<InputOperation> {
        let request = if can_steer {
            ApplyInput::submit(id, text)?
        } else {
            ApplyInput::queue(id, text)?
        };
        let mut input = request.operation;
        input.id = format!("submit-{id}");
        Ok(input)
    }

    /// Wait until the provider is idle, the queue is empty, and at least `count` exchanges exist,
    /// all of them settled.
    pub(super) async fn settled_exchanges(
        &self,
        count: usize,
    ) -> Result<Vec<crate::session::Exchange>> {
        loop {
            if self.handle.services.provider_slot.available_permits() == 1
                && self
                    .handle
                    .services
                    .view
                    .input
                    .snapshot()?
                    .messages
                    .is_empty()
            {
                let exchanges =
                    crate::history::ReadStore::current(&self.handle.services.view.data_root)?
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

    /// Stop the session and close its event channel.
    pub(super) async fn finish(self) -> Result<()> {
        self.handle.finish_session_task().await?;
        drop(self.sink);
        self.reader.abort();
        Ok(())
    }
}

/// Opening a session must not send its queued prompt before an editor asks for delivery.
#[tokio::test]
async fn queued_input_waits_for_an_editor_to_ask_for_delivery() -> Result<()> {
    use crate::session::{command::CommandId, input::InputStatus};

    let root = tempfile::tempdir()?;
    crate::session::checks::configure_fixture(root.path());
    let handle = start_fixture_session(root.path(), "delivery", None)?;
    let (sink, output) = forge_protocol::outbound::channel();
    let reader = drain_output(output);
    handle.attach_editor(&sink)?;
    super::steering::queue_prompt(&handle, "waiting", "Wait for an editor")?;
    // The second reply proves the session finished the step that saw the new prompt.
    for barrier in ["seen", "handled"] {
        handle
            .sender
            .command_status(CommandId::new(barrier)?)
            .await?;
    }
    let queue = &handle.services.view.input;
    assert_eq!(queue.snapshot()?.messages[0].status(), InputStatus::Queued);

    handle.attach_input(&sink)?;
    while !queue.snapshot()?.messages.is_empty() {
        tokio::task::yield_now().await;
    }
    handle.begin_shutdown();
    handle.finish_session_task().await?;
    reader.abort();
    Ok(())
}

#[tokio::test(start_paused = true)]
async fn an_expired_approval_resumes_when_a_fork_releases_the_provider() -> Result<()> {
    use crate::session::provider::{InvocationScope, ThreadIdentity, events};
    use forge_provider_api::permissions::{PermissionRequest, PermissionSubject, PermissionTarget};

    let fixture = InputSession::start("pending-approval").await?;
    let handle = &fixture.handle;
    let blocked = handle
        .services
        .provider_slot
        .try_acquire()
        .expect("idle session");
    let thread = ThreadIdentity::root(&fixture.session);
    let (sink, _events) = events::channel(InvocationScope::new(thread.clone(), "weather"));
    let approvals = &handle.services.view.approvals;
    let request = PermissionRequest {
        id: "wind".into(),
        provider: forge_provider_api::ProviderId::new("mock")?,
        subject: PermissionSubject::Unattached,
        reason: None,
        target_list: vec![PermissionTarget::Mcp {
            target: "weather/forecast".into(),
        }],
    };
    {
        let decision = approvals.authorize(
            crate::session::ApprovalMode::Ask,
            request,
            std::sync::Arc::new(crate::session::approvals::directory::DirectoryPolicy {
                access: Default::default(),
                amendment: None,
                root_write_scope: None,
                workspace: handle.services.view.data_root.clone(),
                session_id: fixture.session.clone(),
                settings_root: None,
            }),
            crate::session::provider::approval::ApprovalRequester::managed(Some(&sink)),
        );
        tokio::pin!(decision);
        assert!(futures_util::poll!(&mut decision).is_pending());
        // The paused clock advances to the approval deadline.
        decision.await?;
    }

    // The next request confirms the session saw the timeout while the slot was held.
    let seen = crate::session::command::CommandId::new("timeout-seen")?;
    handle.sender.command_status(seen).await?;
    assert!(approvals.has_timeout_feedback(&thread)?);
    drop(blocked);
    let exchanges = fixture.settled_exchanges(1).await?;
    assert_eq!(exchanges.len(), 1);
    assert!(!approvals.has_timeout_feedback(&thread)?);
    fixture.finish().await
}

#[tokio::test(start_paused = true)]
async fn document_shows_admitted_inputs_while_the_session_is_busy() -> Result<()> {
    use crate::session::timeline::ViewRequest;
    use forge_buffer::{
        identity::{DocumentId, ViewId},
        width::WidthProfile,
    };
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    let fixture = hold_provider_turn().await?;
    let document = DocumentId("pending-composer-input".into());
    let opened = fixture
        .service
        .document(
            Some(fixture.session.clone()),
            ViewRequest::Open {
                document: document.clone(),
                view: ViewId("pending-composer-view".into()),
                width: WidthProfile::default(),
            },
            &fixture.sink,
        )
        .await?;
    let revision = super::opened_transcript(opened)?.transcript.revision;
    let (sink, mut frames) = forge_protocol::outbound::channel();
    let live = fixture.handle.session.lock().await;
    let submit = |id, request: ApplyInput| -> Result<_> {
        Ok(fixture.handle.input_request(
            forge_protocol::RpcRequest::into_request(request, id)?,
            crate::protocol::RuntimeMethod::SessionInputApply,
            &sink,
        ))
    };
    let mut first = std::pin::pin!(submit(
        3,
        ApplyInput::queue("first follow-up", "first follow-up")?
    )?);
    let mut steer = std::pin::pin!(submit(
        4,
        ApplyInput::submit("pending steer", "pending steer")?
    )?);
    let mut follow_up = std::pin::pin!(submit(
        5,
        ApplyInput::queue("pending follow-up", "pending follow-up")?
    )?);
    for wait in [first.as_mut(), steer.as_mut(), follow_up.as_mut()] {
        assert!(futures_util::poll!(wait).is_pending());
        let frame = frames.recv().await?.context("admission transport closed")?;
        let event: forge_protocol::message::SessionEvent = frame.decode()?;
        assert_eq!(event.event, "input_received");
    }
    assert!(
        !fixture
            .handle
            .services
            .view
            .input
            .snapshot()?
            .messages
            .iter()
            .any(|message| message.id.as_str() == "pending follow-up")
    );
    let initial = fixture
        .service
        .document(
            Some(fixture.session.clone()),
            ViewRequest::Sync {
                document: document.clone(),
                revision,
            },
            &sink,
        )
        .await?
        .into_sync()?;
    assert!(initial.state.can_interrupt_steering);
    let rows = initial
        .status
        .as_ref()
        .context("pending follow-up status")?
        .block
        .iter()
        .flat_map(|block| block.text.rows())
        .collect::<Vec<_>>();
    assert!(rows.iter().any(|row| row.contains("pending follow-up")));
    assert!(!rows.iter().any(|row| row.contains("pending steer")));
    tokio::time::advance(std::time::Duration::from_millis(64)).await;
    let synced = fixture
        .service
        .document(
            Some(fixture.session.clone()),
            ViewRequest::Sync { document, revision },
            &sink,
        )
        .await?;
    let synced = synced.into_sync()?;
    assert!(synced.state.can_interrupt_steering);
    let lines: Vec<_> = synced
        .status
        .as_ref()
        .context("revealed steering status")?
        .block
        .iter()
        .flat_map(|block| block.text.rows())
        .collect();
    let steering = lines
        .iter()
        .position(|line| *line == "Steering active turn")
        .context("steering heading")?;
    let queue = lines
        .iter()
        .position(|line| *line == "Queued follow-up inputs")
        .context("follow-up heading")?;
    assert!(
        lines[steering + 1..queue]
            .iter()
            .any(|line| line.contains("pending steer")),
        "{lines:?}"
    );
    assert_eq!(
        lines[queue + 1..]
            .iter()
            .filter(|line| line.contains("pending follow-up"))
            .count(),
        1,
        "{lines:?}"
    );
    let data = &fixture.handle.services.view.data_root;
    {
        let reader = crate::history::ReadStore::current(data)?;
        let connection = crate::history::test::fixture_connection(&reader);
        connection.flush_prepared_statement_cache();
        connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
            AuthAction::Select => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;
    }
    let interrupt = super::super::cancellation::capture_steering_interrupt(&fixture.handle);
    {
        let reader = crate::history::ReadStore::current(data)?;
        crate::history::test::fixture_connection(&reader)
            .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
    }
    let interrupt = interrupt?
        .context("Ctrl-I could not find the admitted steer while the session was busy")?;
    assert_eq!(
        interrupt
            .steering
            .iter()
            .map(|id| id.as_str())
            .collect::<Vec<_>>(),
        ["pending steer"]
    );
    tokio::time::resume();
    drop(live);
    let (first, steer, follow_up) = tokio::join!(first, steer, follow_up);
    first?;
    steer?;
    follow_up?;
    fixture.service.shutdown(Duration::from_secs(5)).await?;
    fixture.reader.abort();
    Ok(())
}

/// Keep a provider turn open while inspecting the session document.
struct HeldProviderTurn {
    service: SessionFixture,
    handle: Arc<SessionHandle>,
    session: String,
    /// Retain the provider thread during the held turn.
    _thread: Arc<crate::session::provider::threads::ThreadHandle>,
    sink: MessageSender,
    reader: tokio::task::JoinHandle<Result<()>>,
    // Declared last: fields drop in order, and Windows cannot delete files still open.
    _root: tempfile::TempDir,
}

/// Hold a running root turn while admission and document requests overlap.
async fn hold_provider_turn() -> Result<HeldProviderTurn> {
    use crate::session::provider::mock_response::MockResponseCommand;
    let root = tempfile::tempdir()?;
    crate::session::checks::configure_fixture(root.path());
    let service = service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session = registry.initial_session_id().to_owned();
    let handle = registry.resolve(&session).await?;
    let provider = handle.provider_handle();
    let script = provider
        .mock_response_control()
        .context("fixture controls missing")?;
    let hold = script
        .apply_command(
            &session,
            MockResponseCommand::Hold {
                mode: None,
                any_session: false,
            },
        )
        .await?;
    let (sink, output) = forge_protocol::outbound::channel();
    let reader = super::bootstrap::drain_output(output);
    handle.attach_input(&sink)?;
    service
        .handle_request(
            Some(session.clone()),
            forge_protocol::RpcRequest::into_request(
                ApplyInput::submit(
                    "opening-input",
                    "Keep this transcript through configuration",
                )?,
                2,
            )?,
            &sink,
        )
        .await?;
    script
        .apply_command(
            &session,
            MockResponseCommand::Wait {
                id: match hold {
                    crate::session::provider::mock_response::MockReply::Held { id } => id,
                    _ => crate::error::bail!("missing provider hold"),
                },
            },
        )
        .await?;
    let threads = handle.session.lock().await.provider_threads();
    let thread = threads
        .open_thread(&crate::session::provider::SessionId::from(session.as_str()))
        .await?;
    Ok(HeldProviderTurn {
        _root: root,
        service,
        handle,
        session,
        _thread: thread,
        sink,
        reader,
    })
}

/// Start a mock session with its input queue detached.
pub(super) fn start_fixture_session(
    root: &Path,
    client_id: &str,
    session_id: Option<&str>,
) -> Result<Arc<SessionHandle>> {
    let mut request = mock_session(root, client_id);
    request.session_id = session_id.map(str::to_owned);
    SessionHandle::start(crate::session::test::initialize(request)?)
}

/// Reserve the turn in history through the session admission request.
pub(super) fn admit_fixture_turn(
    store: &mut HistoryStore,
    live: &Session,
    exchange: &crate::session::Exchange,
    requested_at: i64,
) -> Result<crate::session::provider::InvocationScope> {
    let request = live.input_submission_request(
        crate::session::provider::ProviderInput::from_user_text(exchange.prompt.clone()),
        crate::session::provider::PromptMode::Chat,
    )?;
    crate::session::fixture::allocate_turn(
        store,
        &request,
        "mock",
        exchange.id.as_str().into(),
        requested_at,
    )
}

/// Address the provider turn by its admitted scope.
pub(super) fn native_fixture_address(
    scope: crate::session::provider::InvocationScope,
) -> crate::session::provider::TurnAddress {
    crate::session::provider::TurnAddress {
        thread_id: scope.thread_id.clone(),
        turn_id: scope.turn_id.clone(),
        scope,
    }
}

/// Apply the provider start to the admitted turn.
pub(super) fn apply_fixture_turn_start(
    store: &mut HistoryStore,
    exchange: &mut crate::session::Exchange,
    address: &crate::session::provider::TurnAddress,
    at: i64,
) -> Result<()> {
    use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};
    let event = ProviderEvent::Turn {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        event: TurnEvent::Started(TurnStarted::new(at)),
    };
    crate::session::fixture::start(store, exchange, &address.scope.clone().into(), &event)?;
    Ok(())
}
