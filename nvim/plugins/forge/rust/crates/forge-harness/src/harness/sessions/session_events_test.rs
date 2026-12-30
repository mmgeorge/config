use {
  super::*,
  crate::{
    protocol::input::ApplyInput,
    session::provider::{
      Compaction, CompactionResult, CompactionState, EventScope, ThreadIdentity, ThreadScope,
    },
  },
  forge_protocol::outbound,
  futures_util::FutureExt,
  tokio::sync::Notify,
};

// Host requests cannot cancel the loop itself. Abort the real task on the
// current-thread runtime before yielding, so the loop has never been polled.
#[tokio::test]
async fn abort_before_poll_releases_output_with_a_live_handle() -> Result<()> {
  let root = tempfile::tempdir()?;
  let live = crate::session::test::initialize(mock_session(root.path(), "orchard"))?;
  let handle = Session::start(live)?;
  let (sender, mut receiver) = outbound::channel();
  handle.attach_editor(&sender)?;
  drop(sender);

  abort_session_loop(&handle).await;

  assert!(matches!(receiver.recv().now_or_never(), Some(None)));
  let (replacement, _receiver) = outbound::channel();
  assert!(handle.attach_editor(&replacement).is_err());
  Ok(())
}

// A complete connection buffer keeps the loop's send pending until abort.
#[tokio::test]
async fn abort_during_send_releases_output_with_a_live_handle() -> Result<()> {
  let (_root, handle) = super::question_event_test::question_session().await?;
  let (sender, mut receiver) = outbound::channel();
  let session = handle.state.session_id();
  let event = provider_error(session, "Irrigation scheduled", None);
  for _ in 0..forge_protocol::MAX_PENDING_FRAMES {
    assert!(sender.try_send(event.clone()).is_ok());
  }
  handle.attach_editor(&sender)?;
  drop(sender);
  let output = &handle.state.output;
  output.send(event)?;
  tokio::time::timeout(Duration::from_secs(1), async {
    while output.event_cursor().sequence == 0 {
      tokio::task::yield_now().await;
    }
  })
  .await?;

  abort_session_loop(&handle).await;

  for _ in 0..forge_protocol::MAX_PENDING_FRAMES {
    assert!(receiver.try_recv().is_ok());
  }
  assert!(matches!(receiver.recv().now_or_never(), Some(None)));
  Ok(())
}

async fn abort_session_loop(handle: &Session) {
  let task = handle.session_task.try_lock().unwrap().take().expect("session loop");
  task.abort();
  assert!(task.await.expect_err("loop should be cancelled").is_cancelled());
}

fn provider_descriptor() -> forge_provider_api::ProviderDescriptor {
  forge_provider_api::ProviderDescriptor {
    kind: forge_provider_fixtures::catalog()
      .nonselectable_id()
      .expect("mock fixture identity"),
    label: "provider event fixture".into(),
    capability: Default::default(),
  }
}

fn session_test_diagnostic(message: impl Into<String>) -> forge_provider_api::AdapterActivity {
  forge_provider_api::AdapterActivity::Warning(forge_provider_api::ProviderWarning {
    severity: forge_provider_api::ProviderNoticeSeverity::Warning,
    scope: forge_provider_api::WarningScope::Provider,
    kind: forge_provider_api::ProviderWarningKind::NativeNotice {
      category: forge_provider_api::ProviderErrorKind::Unknown,
    },
    message: forge_provider_api::SanitizedMessage::new(message)
      .expect("fixture diagnostic is nonempty"),
  })
}

fn install_event_provider(
  live: &mut Execution,
  native: &Arc<crate::session::provider::test_support::EventFixtureProvider>,
) -> Arc<crate::session::provider::Provider> {
  let provider = crate::session::provider::test_support::host_fixture_provider(
    &live.state.data_root,
    native.clone(),
  );
  live.set_provider_for_test(provider.clone());
  provider
}

/// Send the first prompt and wait for its exchange and provider events to
/// settle.
async fn open_root_binding(
  handle: &Arc<Session>,
  provider: &crate::session::provider::test_support::EventFixtureProvider,
  thread: &ThreadIdentity,
  message_sink: &forge_protocol::outbound::Sender,
) -> Result<()> {
  use crate::session::phase::SessionPhase;
  handle.start_provider(message_sink).await;
  async {
    while !handle.provider_ready().await {
      tokio::task::yield_now().await;
    }
  }
  .await;
  handle.attach_input(message_sink)?;
  let store = HistoryStore::read_only(&handle.state.data_root)?;
  let session = handle.state.session_id();
  let prior_exchange_count = store.list_exchange(session)?.len();
  handle
    .input_request(
      crate::protocol::input::ApplyInput::submit("binding-open", "Open the native binding")?,
      message_sink,
      None,
    )
    .await?
    .send(1, message_sink)
    .await?;
  async {
    loop {
      let settled = {
        let snapshot = handle.attachment_snapshot()?;
        let exchanges = store.list_exchange(session)?;
        matches!(snapshot.status, SessionPhase::Idle)
          && exchanges.len() == prior_exchange_count + 1
          && exchanges
            .last()
            .is_some_and(|exchange| exchange.state() == crate::session::ExchangeState::Complete)
      };
      if settled
        && handle.state.inputs.snapshot()?.messages.is_empty()
        && !handle.state.provider.events.current().has_pending()?
        && provider.event_sink(thread).await.is_ok()
      {
        break Ok::<(), crate::error::HarnessError>(());
      }
      tokio::task::yield_now().await;
    }
  }
  .await
}

/// Accept native observations during a history commit, then publish them in
/// source order.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn provider_events_are_accepted_during_a_history_commit() -> Result<()> {
  let fixture = tempfile::tempdir()?;
  let mut live =
    crate::session::test::initialize(mock_session(fixture.path(), "provider-event-fixture"))?;
  let session_id = live.snapshot()?.session.details.id.clone();
  let thread = ThreadIdentity::root(&session_id);
  let scope = EventScope::SessionOperation {
    thread_id: forge_provider_api::ThreadId::from(thread.clone()),
    operation_id: forge_provider_api::OperationId::new("provider-event-fixture")
      .expect("fixture operation identity is nonempty"),
  };
  let provider = crate::session::provider::test_support::EventFixtureProvider::new(
    provider_descriptor(),
    |request, _, start, _| async move {
      start.publish_started(1).await?;
      Ok(crate::session::provider::test_support::native_result(
        &request,
        forge_provider_api::turn::TurnOutcome::Completed {
          stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
        },
      ))
    },
  );
  install_event_provider(&mut live, &provider);
  let handle = Session::start(live)?;
  let (message_sink, mut output) = forge_protocol::outbound::channel();
  handle.attach_editor(&message_sink)?;
  open_root_binding(&handle, &provider, &thread, &message_sink).await?;
  let exchange = HistoryStore::read_only(&handle.state.data_root)?
    .latest_exchange(&session_id)?
    .context("settled exchange missing")?;
  let turn = exchange
    .turn
    .last()
    .context("settled provider turn missing")?
    .provider()
    .clone();
  // Ordering and non-blocking intake need only a few distinct observations;
  // saturation of the intake bound is covered by the overflow test below.
  let diagnostic_count = 16;
  // Keep the native session stream open after the producer finishes. Dropping
  // its last sender would be an unexpected disconnect, not a drained session.
  let provider_sink = provider.event_sink(&thread).await?;
  let session_sink = provider_sink.clone();
  let (committing, commit_started) = tokio::sync::oneshot::channel();
  let (finish_commit, wait_for_commit) = std::sync::mpsc::channel::<()>();
  handle.inspect(move |live| {
    let mut commit = Some((committing, wait_for_commit));
    crate::session::test::fixture_connection(live).commit_hook(Some(move || {
      if let Some((committing, wait_for_commit)) = commit.take() {
        let _ = committing.send(());
        let _ = tokio::task::block_in_place(|| wait_for_commit.recv());
      }
      false
    }))?;
    Ok(())
  }).await?;
  let producer = tokio::spawn(async move {
    let thread_id = scope.thread_id().clone();
    provider_sink
      .send_wait(forge_provider_api::AdapterActivity::Thread {
        // The sink rejects a compaction whose thread differs from its envelope.
        thread_id: thread_id.clone(),
        event: forge_provider_api::ThreadEvent::compaction_updated(Compaction {
          id: "saved-compaction".into(),
          thread_id: thread_id.as_str().into(),
          state: CompactionState::Completed,
          manual: false,
          started_at_ms: Some(10),
          completed_at_ms: Some(20),
          result: CompactionResult {
            context_tokens_before: Some(100),
            context_tokens_after: Some(25),
            ..Default::default()
          },
        }),
      })
      .await?;
    commit_started.await.context("compaction commit did not start")?;
    provider_sink
      .register_child_turn(turn.clone())?
      .send_wait(forge_provider_api::AdapterActivity::Thread {
        thread_id: turn.thread_id,
        event: forge_provider_api::ThreadEvent::CompactionUpdated {
          turn_id: Some(turn.turn_id),
          compaction: Box::new(Compaction {
            id: "late-turn-compaction".into(),
            thread_id: thread_id.as_str().into(),
            state: CompactionState::Completed,
            manual: false,
            started_at_ms: None,
            completed_at_ms: Some(20),
            result: CompactionResult::default(),
          }),
        },
      })
      .await?;
    for sequence in 0..diagnostic_count {
      provider_sink
        .send_wait(session_test_diagnostic(format!("provider-event-{sequence}")))
        .await?;
    }
    Ok::<_, crate::error::HarnessError>(())
  });
  tokio::time::timeout(Duration::from_secs(2), producer)
    .await
    .context("provider intake blocked on the compaction commit")???;
  // A wake from the opening turn may still be pending. Wait for the listener
  // to transfer an observation while the loop is blocked in the commit.
  let events = handle.state.provider.events.current();
  while !events.has_pending()? && !events.is_closed() {
    events.notified().await?;
  }
  assert!(events.has_pending()?);
  // Earlier output can still reach the connection while the new observations
  // wait for the compaction commit.
  while let Ok((message, _)) = output.try_recv() {
    let outbound::Message::SessionEvent(event) = message else { continue };
    let fixture_diagnostic = super::tests::output::diagnostic(&event)
      .is_some_and(|error| error.text.starts_with("provider-event-"));
    let payload: &serde_json::value::RawValue = event.decode_payload()?;
    assert!(
      !fixture_diagnostic && !payload.get().contains("\"saved-compaction\""),
      "observations published before the compaction committed: {event:?}"
    );
  }
  drop(finish_commit);

  async {
    let mut expected_sequence = 0;
    while expected_sequence < diagnostic_count {
      let (message, _) = output
        .recv()
        .await
        .context("provider event output closed")?;
      let outbound::Message::SessionEvent(event) = message
      else {
        continue;
      };
      if event.event != "provider_event" {
        continue;
      }
      assert_eq!(event.session_id, session_id);
      let Some(error) = super::tests::output::diagnostic(&event)
      else {
        continue;
      };
      assert_eq!(
        error.data.as_ref().map(|data| data.kind.as_str()),
        Some("unknown"),
        "unexpected provider error: {error:?}"
      );
      assert_eq!(error.text, format!("provider-event-{expected_sequence}"));
      expected_sequence += 1;
    }
    Ok::<_, crate::error::HarnessError>(())
  }
  .await?;
  let store = HistoryStore::read_only(&handle.state.data_root)?;
  let thread_id = thread.thread_id();
  let persisted = crate::history::compaction::load_session(
    &store,
    &session_id,
    thread_id.as_str(),
    "saved-compaction",
  )?
  .context("provider event was not saved")?;
  let crate::session::timeline::SessionEventKind::Compaction { compaction } = persisted.detail
  else {
    crate::error::bail!("saved provider event did not retain a compaction");
  };
  assert_eq!(compaction.state, CompactionState::Completed);
  assert_eq!(compaction.result.context_tokens_before, Some(100));
  assert_eq!(compaction.result.context_tokens_after, Some(25));
  assert!(
    crate::history::compaction::load_session(
      &store,
      &session_id,
      thread_id.as_str(),
      "late-turn-compaction"
    )?
    .is_none()
  );
  let exchange = store
    .load_exchange(&exchange.id)?
    .context("exchange with compaction is missing")?;
  assert!(exchange.node_list.iter().any(|node| matches!(
      node, crate::session::ExchangeNode::Compaction { compaction, .. }
      if compaction.id == "late-turn-compaction"
  )));
  let mut display = forge_transcript::identity::DisplayRegistry::default();
  for expanded in [false, true] {
    let intent = std::collections::HashMap::from([(format!("{}:exchange", exchange.id), expanded)]);
    let rendered = forge_transcript::render::render(
      forge_transcript::render::EntrySource::standalone(&exchange),
      &forge_buffer::width::WidthProfile::default(),
      20,
      false,
      &intent,
      &std::collections::HashMap::new(),
      &mut display,
    )?;
    let visible = forge_transcript::sections::preview_with_intent(rendered.entry, &intent)?;
    assert_eq!(
      visible.block.iter().any(|block| block
        .text
        .rows()
        .any(|row| row.contains("Context compacted"))),
      expanded
    );
  }
  drop(session_sink);
  Ok(())
}

/// Drain shutdown evidence through the real collector and store before
/// releasing its lease.
#[tokio::test]
async fn shutdown_drains_background_terminal_evidence_before_releasing_lease() -> Result<()> {
  use forge_provider_api::{
    AdapterActivity, ItemId,
    message::{FinishedItem, ItemEvent, ItemStart},
    tool::{
      InspectableArguments, TextUpdate, ToolDescriptor, ToolItemEvent, ToolOutcome, ToolSemantics,
      ToolSnapshot,
    },
  };
  let fixture = tempfile::tempdir()?;
  crate::session::checks::configure_fixture(fixture.path());
  let data_root = fixture.path().join("data");
  let mut live =
    crate::session::test::initialize(mock_session(fixture.path(), "shutdown-event-fixture"))?;
  let session_id = live.snapshot()?.session.details.id.clone();
  let recorded = Arc::new(std::sync::Mutex::new(None));
  let capture = recorded.clone();
  let provider = crate::session::provider::test_support::EventFixtureProvider::new(
    provider_descriptor(),
    move |request, writer, start, _| {
      let capture = capture.clone();
      async move {
        start.publish_started(1).await?;
        *capture.lock().unwrap() = Some(request.scope.clone());
        let item_id = ItemId::new("background-tool").unwrap();
        for event in [
          ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
            name: "exec".into(),
            title: "Background command".into(),
            semantics: ToolSemantics::Other,
            arguments: InspectableArguments::absent(),
          })),
          ItemEvent::Tool {
            event: ToolItemEvent::ExecutionStarted,
          },
          ItemEvent::Tool {
            event: ToolItemEvent::Output(TextUpdate::Append("BEGIN\n".into())),
          },
          ItemEvent::Tool {
            event: ToolItemEvent::Backgrounded,
          },
        ] {
          writer
            .send_wait(AdapterActivity::Item {
              thread_id: request.thread_id.clone(),
              turn_id: request.turn_id.clone(),
              item_id: item_id.clone(),
              event,
            })
            .await?;
        }
        Ok(crate::session::provider::test_support::native_result(
          &request,
          forge_provider_api::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
          },
        ))
      }
    },
  );
  let weak_provider = Arc::downgrade(&provider);
  let shutdown_recorded = recorded.clone();
  let (evidence_sent, evidence_ready) = tokio::sync::oneshot::channel();
  let (finish_close, wait_for_close) = tokio::sync::oneshot::channel::<()>();
  let close_barrier = std::sync::Mutex::new(Some((evidence_sent, wait_for_close)));
  provider.with_session_close(move |_| {
    let provider = weak_provider
      .upgrade()
      .expect("fixture remains alive during shutdown");
    let scope = shutdown_recorded
      .lock()
      .unwrap()
      .clone()
      .expect("input request registered its background item");
    let close_barrier = close_barrier.lock().unwrap().take();
    async move {
      let writer = provider.invocation_sink(&scope).await?;
      for event in [
        ItemEvent::Tool {
          event: ToolItemEvent::Output(TextUpdate::Append("STOPPED\n".into())),
        },
        ItemEvent::Completed(FinishedItem::CommandExecution(ToolSnapshot {
          outcome: ToolOutcome::Interrupted,
          descriptor: None,
          output: None,
          changes: Default::default(),
        })),
      ] {
        writer
          .send_wait(AdapterActivity::Item {
            thread_id: scope.thread_id().clone(),
            turn_id: scope.turn_id.clone(),
            item_id: ItemId::new("background-tool").unwrap(),
            event,
          })
          .await?;
      }
      if let Some((evidence_sent, wait_for_close)) = close_barrier {
        let _ = evidence_sent.send(());
        let _ = wait_for_close.await;
      }
      Ok(())
    }
  });
  install_event_provider(&mut live, &provider);
  let execution = live.provider_threads();
  let handle = Session::start(live)?;
  let (message_sink, mut output) = forge_protocol::outbound::channel();
  let reader = tokio::spawn(async move {
    while output.recv().await.is_some() {}
  });
  handle.attach_editor(&message_sink)?;
  handle.attach_input(&message_sink)?;
  let mut input = ApplyInput::submit("background-input", "Run background command")?.operation;
  input.id = "submit-background-command".into();
  handle.state.inputs.apply(input)?;
  let exchange_id = tokio::time::timeout(std::time::Duration::from_secs(2), async {
    loop {
      let scope = recorded.lock().unwrap().clone();
      // Native completion does not close the exchange while a certified
      // terminal lives.
      if let Some(scope) = scope {
        let completed = handle.state.timeline.read(|timeline| {
          timeline.live_exchange(scope.exchange_id.as_str()).is_some_and(|exchange| {
            if !exchange.turn.iter().any(|turn| turn.completed_at_ms().is_some()) {
              return false;
            }
            assert_eq!(exchange.state(), crate::session::ExchangeState::Running);
            true
          })
        })?;
        if completed {
          break Ok::<_, crate::error::HarnessError>(scope.exchange_id.as_str().to_owned());
        }
      }
      tokio::task::yield_now().await;
    }
  })
  .await
  .context("background exchange's native turn did not settle")??;
  use crate::session::command::{CancellationOutcome, Command, CommandOutcome};
  let stopped = handle

    .execute_unidentified(Command::CancelExchange(Default::default()))
    .await?;
  assert!(
    matches!(stopped.outcome, CommandOutcome::Cancelled(CancellationOutcome::Cancelled { exchange })
        if exchange.as_str() == exchange_id)
  );
  let released = tokio::time::timeout(
    std::time::Duration::from_secs(2),
    handle.state.provider_slot.acquire(),
  )
  .await
  .context("native Stop did not release its exchange")??;
  drop(released);
  let closing_session = handle.clone();
  let thread_session = crate::session::provider::SessionId::from(session_id.as_str());
  let shutdown = tokio::spawn(async move {
    execution.retire_for_shutdown(&thread_session).await?;
    closing_session.finish_session_task().await?;
    closing_session.release_lease();
    Ok::<_, crate::error::HarnessError>(())
  });
  evidence_ready.await.context("provider closed without publishing terminal evidence")?;
  assert!(crate::history::session_lease::session_locked(
    &HistoryStore::read_only(&data_root)?,
    &session_id
  )?);
  drop(finish_close);
  shutdown.await??;

  let store = HistoryStore::read_only(&data_root)?;
  let saved = store.load_exchange(&exchange_id)?.unwrap();
  let tool = saved.tools().next().unwrap().1;
  assert_eq!(tool.state(), forge_exchange::turn::ToolState::Interrupted);
  assert!(tool.output.is_empty());
  assert_eq!(saved.state(), crate::session::ExchangeState::Cancelled);
  reader.abort();
  assert!(!crate::history::session_lease::session_locked(&store, &session_id)?);
  Ok(())
}

struct BackgroundTerminalFixture {
  _workspace: tempfile::TempDir,
  handle: Arc<Session>,
  native: Arc<crate::session::provider::test_support::EventFixtureProvider>,
  finish_first_turn: Arc<Notify>,
  calls: tokio::sync::mpsc::UnboundedReceiver<crate::session::provider::InvocationScope>,
  reader: tokio::task::JoinHandle<()>,
  errors: Arc<std::sync::Mutex<Vec<String>>>,
}

impl BackgroundTerminalFixture {
  async fn open() -> Result<Self> {
    use forge_provider_api::{
      AdapterActivity, InspectableArguments, ItemEvent, ItemId, ItemStart, TextUpdate,
      ToolDescriptor, ToolItemEvent, tool::ToolSemantics,
    };

    let workspace = tempfile::tempdir()?;
    crate::session::checks::configure_fixture(workspace.path());
    let mut live =
      crate::session::test::initialize(mock_session(workspace.path(), "background-retention"))?;
    let first = Arc::new(AtomicBool::new(true));
    let finish_first_turn = Arc::new(Notify::new());
    let release = finish_first_turn.clone();
    let (sent, calls) = tokio::sync::mpsc::unbounded_channel();
    let native = crate::session::provider::test_support::EventFixtureProvider::new(
      provider_descriptor(),
      move |request, sink, start, _| {
        let is_first = first.swap(false, Ordering::AcqRel);
        let release = release.clone();
        let sent = sent.clone();
        async move {
          start.publish_started(1).await?;
          let _ = sent.send(request.scope.clone());
          if is_first {
            for id in ["terminal-a", "terminal-b"] {
              for event in [
                ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                  name: "exec".into(),
                  title: id.into(),
                  semantics: ToolSemantics::Other,
                  arguments: InspectableArguments::absent(),
                })),
                ItemEvent::Tool {
                  event: ToolItemEvent::ExecutionStarted,
                },
                ItemEvent::Tool {
                  event: ToolItemEvent::Output(TextUpdate::Append("BEGIN\n".into())),
                },
                ItemEvent::Tool {
                  event: ToolItemEvent::Backgrounded,
                },
              ] {
                sink
                  .send_wait(AdapterActivity::Item {
                    thread_id: request.thread_id.clone(),
                    turn_id: request.turn_id.clone(),
                    item_id: ItemId::new(id).expect("fixture item ID"),
                    event,
                  })
                  .await?;
              }
            }
            release.notified().await;
          }
          Ok(crate::session::provider::test_support::native_result(
            &request,
            forge_provider_api::turn::TurnOutcome::Completed {
              stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
            },
          ))
        }
      },
    );
    install_event_provider(&mut live, &native);
    let handle = Session::start(live)?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let errors = Arc::new(std::sync::Mutex::new(Vec::new()));
    let reported_errors = errors.clone();
    let reader = tokio::spawn(async move {
      while let Some((message, _)) = output.recv().await {
        let error = match message {
          outbound::Message::Response(response) => response.error().map(|error| format!("{error:?}")),
          outbound::Message::SessionEvent(event) => {
            super::tests::output::diagnostic(&event).map(|error| format!("{error:?}"))
          },
          outbound::Message::RequestEvent(_) | outbound::Message::DocumentEvent(_) => None,
        };
        if let Some(error) = error {
          reported_errors
            .lock()
            .expect("fixture error list")
            .push(error);
        }
      }
    });
    handle.attach_editor(&sink)?;
    handle.attach_input(&sink)?;
    Ok(Self {
      _workspace: workspace,
      handle,
      native,
      finish_first_turn,
      calls,
      reader,
      errors,
    })
  }

  fn submit(&self, id: &str) -> Result<()> {
    let queue = &self.handle.state.inputs;
    let mut input = ApplyInput::queue(id, id)?.operation;
    input.pause_revision = queue.snapshot()?.pause_revision;
    queue.apply(input)?;
    Ok(())
  }

  async fn next_call(
    &mut self,
    expected: &str,
  ) -> Result<crate::session::provider::InvocationScope> {
    tokio::time::timeout(std::time::Duration::from_secs(2), self.calls.recv())
      .await
      .with_context(|| {
        let errors = self.errors.lock().expect("fixture error list");
        format!("native call for {expected} did not arrive, errors {errors:?}")
      })?
      .context("native call stream closed")
  }

  async fn live_exchange_when(
    &self,
    scope: &crate::session::provider::InvocationScope,
    expected: &str,
    ready: impl Fn(&crate::session::Exchange) -> bool,
  ) -> Result<Arc<crate::session::Exchange>> {
    tokio::time::timeout(std::time::Duration::from_secs(2), async {
      loop {
        if let Some(exchange) = self.handle.state.timeline.read(|timeline| {
          timeline.live_exchange(scope.exchange_id.as_str()).filter(|exchange| ready(exchange)).cloned()
        })? {
          return Ok(exchange);
        }
        tokio::task::yield_now().await;
      }
    })
    .await
    .with_context(|| {
      let errors = self.errors.lock().expect("fixture error list");
      format!("live background exchange did not reach {expected}, errors {errors:?}")
    })?
  }

  async fn exchange_when(
    &self,
    scope: &crate::session::provider::InvocationScope,
    expected: &str,
    ready: impl Fn(&crate::session::Exchange) -> bool,
  ) -> Result<crate::session::Exchange> {
    let store = HistoryStore::read_only(&self.handle.state.data_root)?;
    tokio::time::timeout(std::time::Duration::from_secs(2), async {
      loop {
        if let Some(exchange) = store.load_exchange(scope.exchange_id.as_str())?
          && ready(&exchange)
        {
          return Ok(exchange);
        }
        tokio::task::yield_now().await;
      }
    })
    .await
    .with_context(|| {
      let result = store.load_exchange(scope.exchange_id.as_str());
      let state = result
        .as_ref()
        .ok()
        .and_then(Option::as_ref)
        .map(|exchange| {
          (
            exchange.state(),
            exchange
              .turn
              .iter()
              .map(|turn| turn.state())
              .collect::<Vec<_>>(),
            exchange
              .tools()
              .map(|(_, tool)| (&tool.title, tool.state()))
              .collect::<Vec<_>>(),
          )
        });
      let errors = self.errors.lock().expect("fixture error list");
      format!("background exchange did not reach {expected}, state {state:?}, errors {errors:?}")
    })?
  }

  async fn tool_event(
    &self,
    scope: &crate::session::provider::InvocationScope,
    id: &str,
    event: forge_provider_api::ItemEvent,
  ) -> Result<()> {
    self
      .native
      .invocation_sink(scope)
      .await?
      .send_wait(forge_provider_api::AdapterActivity::Item {
        thread_id: scope.thread_id().clone(),
        turn_id: scope.turn_id.clone(),
        item_id: forge_provider_api::ItemId::new(id)?,
        event,
      })
      .await?;
    Ok(())
  }

  async fn deny_exchange_hydration(&self) -> Result<()> {
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    fn install(connection: &rusqlite::Connection) -> Result<()> {
      connection.flush_prepared_statement_cache();
      let selecting = AtomicBool::new(false);
      connection.authorizer(Some(move |context: AuthContext<'_>| {
        match context.action {
          AuthAction::Select => selecting.store(true, Ordering::Relaxed),
          AuthAction::Insert { .. } | AuthAction::Update { .. } | AuthAction::Delete { .. } => {
            selecting.store(false, Ordering::Relaxed);
          },
          AuthAction::Read {
            table_name: "exchange_text",
            ..
          } if selecting.load(Ordering::Relaxed) => {
            return Authorization::Deny;
          },
          _ => {},
        }
        Authorization::Allow
      }))?;
      Ok(())
    }

    self.handle.inspect(|live| install(crate::session::test::fixture_connection(live))).await?;
    let writer =
      crate::history::writer::HistoryWriter::for_root(&self.handle.state.data_root)?;
    let lease = writer.lease()?;
    let connection = crate::history::test::fixture_connection(&lease);
    install(connection)?;
    drop(lease);
    let reader = crate::history::ReadStore::current(&self.handle.state.data_root)?;
    install(crate::history::test::fixture_connection(&reader))?;
    Ok(())
  }

  async fn finish(self) -> Result<()> {
    self.handle.finish_session_task().await?;
    self.reader.abort();
    Ok(())
  }
}

fn successful_terminal_exit() -> forge_provider_api::ItemEvent {
  forge_provider_api::ItemEvent::Completed(forge_provider_api::FinishedItem::CommandExecution(
    forge_provider_api::ToolSnapshot {
      outcome: forge_provider_api::ToolOutcome::Succeeded,
      descriptor: None,
      output: None,
      changes: Default::default(),
    },
  ))
}

#[tokio::test]
async fn background_terminals_keep_their_exchange_open() -> Result<()> {
  let mut fixture = BackgroundTerminalFixture::open().await?;
  fixture.submit("open-background-terminals")?;
  let first = fixture.next_call("opening the first exchange").await?;
  let exchange = fixture
    .live_exchange_when(&first, "two admitted terminals", |exchange| exchange.tools().count() == 2)
    .await?;
  let finish_check = crate::session::checks::hold_tool_check(
    fixture.handle.state.checks.clone(),
    &exchange,
    "background-owed-check",
  )?;
  fixture.submit("next-user-prompt")?;
  fixture.finish_first_turn.notify_one();
  let waiting = fixture
    .live_exchange_when(&first, "the first native completion", |exchange| {
      exchange
        .turn
        .last()
        .is_some_and(|turn| turn.completed_at_ms().is_some())
    })
    .await?;
  assert_eq!(waiting.state(), crate::session::ExchangeState::Running);

  let execution = tokio::time::timeout(
    std::time::Duration::from_secs(2),
    fixture.handle.state.provider_slot.acquire(),
  )
  .await
  .context("the completed native turn did not release pending check results")??;
  assert_eq!(
    fixture.handle.inspect(|live| Ok(
      crate::session::exchange::open_exchange::waiting_exchange_id(live).map(str::to_owned)
    )).await?.as_deref(),
    Some(first.exchange_id.as_str()),
  );
  finish_check()?;
  let writer =
    crate::history::writer::HistoryWriter::for_root(&fixture.handle.state.data_root)?;
  let pending = writer
    .pending(first.thread().session_id().as_str())
    .context("check recipient")?;
  assert!(pending.contains("check-result:background-owed-check"));
  drop(execution);
  let check_follow_up = fixture.next_call("the check result follow-up").await?;
  assert_eq!(check_follow_up.exchange_id, first.exchange_id);
  fixture
    .live_exchange_when(&first, "the provider result for the check follow-up", |exchange| {
      exchange.turn.len() == 2
        && exchange
          .turn
          .iter()
          .all(|turn| turn.completed_at_ms().is_some())
    })
    .await?;

  fixture.deny_exchange_hydration().await?;
  fixture
    .tool_event(&first, "terminal-a", successful_terminal_exit())
    .await?;
  let waiting = fixture
    .live_exchange_when(&first, "the first terminal exit", |exchange| {
      exchange.tools().any(|(_, tool)| {
        tool.title == "terminal-a" && tool.state() == forge_exchange::turn::ToolState::Completed
      })
    })
    .await?;
  assert_eq!(waiting.state(), crate::session::ExchangeState::Running);
  assert!(fixture.calls.try_recv().is_err());

  fixture
    .tool_event(&first, "terminal-b", successful_terminal_exit())
    .await?;
  let finished = fixture
    .exchange_when(&first, "the original exchange close", |exchange| exchange.is_finished())
    .await?;
  assert_eq!(
    finished.state(),
    crate::session::ExchangeState::Complete,
    "close diagnostic {:?}, host errors {:?}",
    finished.finalization_error,
    fixture.errors.lock().expect("fixture error list"),
  );
  assert_eq!(finished.turn.len(), 2);
  let next = fixture
    .next_call("the queued prompt after both exits")
    .await?;
  assert_ne!(next.exchange_id, first.exchange_id);
  fixture.finish().await
}

#[tokio::test]
async fn stop_releases_background_terminal_wait() -> Result<()> {
  use {
    crate::session::command::{
      CancelExchangeRequest, CancellationOutcome, Command, CommandOutcome,
    },
    forge_provider_api::{ItemEvent, TextUpdate, ToolItemEvent},
  };

  let mut fixture = BackgroundTerminalFixture::open().await?;
  let interrupt_started = Arc::new(Notify::new());
  let interrupt_release = Arc::new(Notify::new());
  let (started, release) = (interrupt_started.clone(), interrupt_release.clone());
  fixture.native.with_interrupt_settlement(move |_| {
    let (started, release) = (started.clone(), release.clone());
    async move {
      started.notify_one();
      release.notified().await;
      Ok(())
    }
  });
  fixture.submit("stop-background-terminals")?;
  let first = fixture.next_call("opening the exchange to Stop").await?;
  fixture.finish_first_turn.notify_one();
  fixture
    .live_exchange_when(&first, "native completion before Stop", |exchange| {
      exchange
        .turn
        .last()
        .is_some_and(|turn| turn.completed_at_ms().is_some())
    })
    .await?;
  fixture
    .tool_event(&first, "terminal-a", successful_terminal_exit())
    .await?;
  let waiting = fixture
    .live_exchange_when(&first, "the terminal exit before Stop", |exchange| {
      exchange.tools().any(|(_, tool)| {
        tool.title == "terminal-a" && tool.state() == forge_exchange::turn::ToolState::Completed
      })
    })
    .await?;
  assert!(waiting.has_running_background_terminals());

  let result = tokio::time::timeout(
    std::time::Duration::from_secs(2),
    fixture
      .handle

      .execute_unidentified(Command::CancelExchange(CancelExchangeRequest::default())),
  )
  .await
  .context("Stop waited for its outstanding native interrupt")??;
  assert!(
    matches!(result.outcome, CommandOutcome::Cancelled(CancellationOutcome::Cancelled { ref exchange })
        if exchange == &first.exchange_id)
  );
  tokio::time::timeout(std::time::Duration::from_secs(2), interrupt_started.notified())
    .await
    .context("Stop skipped the provider's native interrupt")?;
  assert_eq!(
    fixture
      .exchange_when(&first, "the committed Stop", |exchange| exchange.is_finished())
      .await?
      .state(),
    crate::session::ExchangeState::Cancelled
  );
  interrupt_release.notify_one();

  // Post-settlement late terminal events are dropped without reopening SQLite
  // rows.
  fixture.deny_exchange_hydration().await?;
  fixture
    .tool_event(&first, "terminal-b", ItemEvent::Tool {
      event: ToolItemEvent::Output(TextUpdate::Append("LATE\n".into())),
    })
    .await?;
  fixture
    .tool_event(&first, "terminal-b", successful_terminal_exit())
    .await?;
  let stopped = fixture
    .exchange_when(&first, "settled Stop remains intact", |exchange| {
      exchange.state() == crate::session::ExchangeState::Cancelled
    })
    .await?;
  let survivor = stopped
    .tools()
    .find(|(_, tool)| tool.title == "terminal-b")
    .context("surviving terminal")?
    .1;
  assert!(survivor.output.is_empty());
  assert_ne!(survivor.state(), forge_exchange::turn::ToolState::Completed);
  fixture.finish().await
}
