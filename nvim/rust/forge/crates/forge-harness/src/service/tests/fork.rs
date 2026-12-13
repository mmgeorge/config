//! Fork a session while it is idle, executing, or itself a fresh fork, and open an aside of it.

use super::super::SessionController;
use super::bootstrap::initialize;
use super::owner_fixture::owner_transition_fixture;
use super::owner_transition::{finish_first_exchange, settle_exchanges, submit_input};
use crate::session::SessionStore;
use anyhow::{Context, Result};
use forge_protocol::message::Request;
use serde_json::json;
use std::sync::Arc;
use std::time::Duration;

/// Wait for the fork's own startup task, without opening the provider from the test.
async fn assert_child_connected(child: &SessionController) -> Result<()> {
    tokio::time::timeout(Duration::from_secs(5), async {
        while !child
            .provider_startup
            .lock()
            .await
            .as_ref()
            .context("fork did not start its provider")?
            .is_finished()
        {
            tokio::task::yield_now().await;
        }
        Ok::<(), anyhow::Error>(())
    })
    .await??;
    let catalog = child.catalog_request.read().await.clone();
    assert!(matches!(
        child.provider_handle().query_context(&catalog).await?,
        forge_provider_api::QueryContext::Binding(_)
    ));
    Ok(())
}

/// Persist a fork child directly, as a host does before its native fork task starts.
///
/// Resolving the child records the fork as interrupted, which leaves a `Failed` child holding the
/// fork point its source's state produced.
pub(super) async fn interrupted_fork(
    registry: &Arc<super::super::SessionControllerRegistry>,
    source_session_id: &str,
    source_is_executing: bool,
    params: serde_json::Value,
) -> Result<(Arc<SessionController>, String)> {
    let provider = registry
        .runtime
        .provider_handle(registry.initialize.provider.kind.as_str())?;
    let capability = &provider.descriptor().capability;
    let root = std::path::Path::new(&registry.initialize.data_root);
    let preparation = {
        let source = registry.resolve(source_session_id).await?;
        let mut store = crate::storage::writer::HistoryWriter::lease_for(root)?;
        let mut params = params;
        if source_is_executing && params.get("exchange_id").is_none() {
            let exchanges = store.list_exchange(source_session_id)?;
            let settled = exchanges
                .iter()
                .rev()
                .find(|exchange| exchange.is_finished())
                .context("the interrupted fork requires a settled source checkpoint")?;
            params["exchange_id"] = json!(settled.id);
            params["turn_id"] = json!(
                settled
                    .turn
                    .last()
                    .context("settled turn")?
                    .provider()
                    .scope
                    .turn_id
            );
        }
        crate::broker::HarnessBroker::prepare_event_fork(
            &mut store,
            registry.initialize.provider.kind.as_str(),
            capability,
            source_session_id,
            &params,
            crate::broker::ForkTarget::Conversation,
            Some(source.coordinator.execution.as_ref()),
        )?
        .0
    };
    let child = registry.resolve(&preparation.child.id).await?;
    assert!(matches!(
        child.broker.lock().await.provider_fork_state(),
        crate::session::ProviderForkState::Failed { .. }
    ));
    Ok((child, preparation.child.id))
}

/// A fork during the source's first turn has no completed turn to inherit, so it opens at once
/// on a fresh provider conversation instead of waiting for that turn.
#[tokio::test]
async fn fork_during_a_first_turn_opens_without_waiting() -> Result<()> {
    let fixture = owner_transition_fixture().await?;
    let registry = fixture.service.registry().await?;
    let (child, gate) = super::super::start_session_fork(
        registry.clone(),
        fixture.session.clone(),
        json!({"session_id": fixture.session}),
        None,
        crate::broker::ForkTarget::Conversation,
        &fixture.sink,
    )
    .await?;

    assert_eq!(
        child.broker.lock().await.provider_fork_state(),
        crate::session::ProviderForkState::Ready
    );
    gate.wait().await?;
    Ok(())
}

/// Spawn through the provider tool while the parent turn is still open.
#[tokio::test]
async fn agent_spawn_forks_only_finished_parent_history() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{TestPromptScript, TestPromptStep, TestPromptTerminal};

    let root = tempfile::tempdir()?;
    let workspace = crate::broker::test::git_repository();
    crate::checks::configure_fixture(workspace.path());
    let profiles = workspace.path().join(".rulesync/subagents");
    std::fs::create_dir_all(&profiles)?;
    std::fs::write(
        profiles.join("reader.md"),
        "---\nname: reader\n---\nRead the workspace.\n",
    )?;
    let service = super::bootstrap::service();
    let mut request = initialize(&root, "mock");
    request.workspace = workspace.path().to_string_lossy().into_owned();
    service.open_session(1, request).await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    controller.agent_coordinator.set_enabled(true);
    let script = controller
        .provider_handle()
        .mock_response_control()
        .context("mock controls missing")?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move {
        while output.recv().await?.is_some() {}
        Ok::<_, anyhow::Error>(())
    });
    controller.start_provider(&sink).await;
    controller.attach_agents(&sink).await?;
    controller.attach_input(&sink).await?;
    let store = crate::storage::HistoryReader::current(&controller.data_root)?;
    let presentation = controller.broker.lock().await.presentation();

    for number in 1..=2 {
        script
            .dispatch(
                &session_id,
                MockResponseCommand::Script {
                    script: TestPromptScript {
                        acceptance: Default::default(),
                        steps: vec![TestPromptStep::ToolCall {
                            name: "agent_spawn".into(),
                            arguments: json!({
                                "profile": "reader",
                                "text": "Inspect the entry point.",
                            }),
                        }],
                        terminal: TestPromptTerminal::Completed,
                    },
                },
            )
            .await?;
        submit_input(
            &service,
            &controller,
            &session_id,
            number as u64 + 10,
            &format!("fork-child-{number}"),
            "Delegate an investigation.",
            &sink,
        )
        .await?;
        settle_exchanges(&controller, &session_id, number).await?;
        let exchanges = store.list_exchange(&session_id)?;
        let exchange = store
            .load_exchange(&exchanges[number - 1].id)?
            .context("missing saved exchange with spawn output")?;
        assert!(exchange.checkpoint_before.is_some());
        assert!(exchange.checkpoint_after.is_some());
        let tools = exchange
            .turn
            .iter()
            .flat_map(|turn| exchange.tools_for_turn(turn.id()))
            .collect::<Vec<_>>();
        let [spawn] = tools.as_slice() else {
            anyhow::bail!("expected one spawn tool call in exchange {number}");
        };
        assert_eq!(spawn.title, "agent_spawn");
        assert!(spawn.output.is_empty());
        let expected = "\"status\":\"admitted\"";
        {
            let presentation = presentation.lock().expect("session presentation lock");
            let resident = presentation
                .resident_exchange(&exchange.id)
                .context("missing resident exchange")?;
            let spawn = resident
                .turn
                .iter()
                .flat_map(|turn| resident.tools_for_turn(turn.id()))
                .find(|tool| tool.title == "agent_spawn")
                .context("missing resident spawn tool")?;
            assert!(spawn.output.contains(expected), "{}", &*spawn.output);
        }
        let assignments = store.list_agent_task(&session_id)?;
        assert_eq!(assignments.len(), number);
        let task = assignments
            .iter()
            .find(|task| task.parent_exchange_id == exchange.id)
            .context("missing the child for this assigning exchange")?;
        let agent = store
            .list_agent_run(&session_id)?
            .into_iter()
            .find(|agent| agent.id == task.agent_id)
            .context("child was not retained")?;
        let selection = agent.selection.context("child selection missing")?;
        assert_eq!(selection.forked, number == 2);
        assert_eq!(
            selection.access.write_access,
            crate::session::WriteScope::Off
        );
        let child_thread = agent.provider_thread_id.context("child thread missing")?;
        let parent = store.load_session(&session_id)?.context("parent missing")?;
        assert_ne!(
            parent.provider_session_id.as_deref(),
            Some(child_thread.as_str())
        );
        let exchange = store
            .load_exchange(&task.id)?
            .context("child exchange missing")?;
        assert_eq!(task.state, crate::exchange::ExchangeState::Complete);
        assert!(exchange.checkpoint_before.is_none());
        assert!(exchange.checkpoint_after.is_none());
    }
    service.shutdown(Duration::from_secs(5)).await?;
    reader.abort();
    Ok(())
}

/// A failed fork refuses input rather than opening fresh provider history that lacks the forked
/// conversation, and stays failed so a later input can retry it.
#[tokio::test]
async fn failed_fork_refuses_input_while_its_source_cannot_be_copied() -> Result<()> {
    let fixture = RunningSourceFixture::start().await?;
    let scenario = async {
        let registry = fixture.service.registry().await?;

        {
            fixture
                .release(&fixture.session_id, &fixture.hold_id)
                .await?;
            settle_exchanges(&fixture.controller, &fixture.session_id, 2).await?;
        }
        // An aside keeps its immediate origin, so this copy needs the idle source conversation.
        let (source, source_id) = fixture.fork().await?;
        let (child, child_id) =
            interrupted_fork(&registry, &source_id, false, json!({"aside": true})).await?;
        let hold = fixture
            .hold_turn(&source, &source_id, 30, "Start the forked work")
            .await?;
        let submitted = submit_input(
            &fixture.service,
            &child,
            &child_id,
            31,
            "forked-input",
            "What word did I ask you to remember?",
            &fixture.sink,
        )
        .await;

        let error = submitted
            .err()
            .context("input must not run before the fork is ready")?;
        let unavailable = { "inherited native fork boundary is unavailable for retry" };
        assert!(format!("{error:#}").contains(unavailable), "{error:#}");
        let snapshot = child.broker.lock().await.snapshot()?;
        assert!(matches!(
            snapshot.session.provider_fork_state,
            crate::session::ProviderForkState::Failed { .. }
        ));
        assert_eq!(snapshot.session.provider_session_id, None);
        assert!(
            crate::storage::SqliteStore::open(&child.data_root)?
                .list_exchange(&child_id)?
                .is_empty()
        );
        {
            fixture.release(&source_id, &hold).await?;
            settle_exchanges(&source, &source_id, 1).await?;
        }
        Ok(())
    }
    .await;
    fixture.finish(scenario).await
}

/// Open one mock session whose first exchange finished and whose second is held mid-turn.
pub(super) async fn fork_transcript(
    service: &crate::service::SessionFixture,
    session_id: &str,
    sink: &forge_protocol::outbound::MessageSender,
) -> Result<String> {
    use crate::buffer::session::PresentationRequest;
    use forge_buffer::{
        identity::{DocumentId, ViewId},
        width::WidthProfile,
    };

    Ok(service
        .document(
            Some(session_id.to_owned()),
            PresentationRequest::Open {
                document: DocumentId(format!("fork-document:{session_id}")),
                view: ViewId(format!("fork-view:{session_id}")),
                width: WidthProfile::default(),
            },
            sink,
        )
        .await?
        .to_string())
}

struct RunningSourceFixture {
    service: super::super::SessionFixture,
    controller: Arc<SessionController>,
    session_id: String,
    script: crate::provider::mock_response::MockResponseControl,
    /// Holds the source's second turn open until a test releases it.
    hold_id: String,
    sink: forge_protocol::outbound::MessageSender,
    /// Every frame the host sent to the editor, oldest first.
    outbound_frames: Arc<std::sync::Mutex<Vec<serde_json::Value>>>,
    reader: tokio::task::JoinHandle<Result<()>>,
    // Declared last: fields drop in order, and Windows cannot delete files still open.
    _root: tempfile::TempDir,
}

/// Copy the exact native checkpoint and open a transcript containing only child work.
#[tokio::test]
async fn fork_at_uses_the_selected_exchange_not_the_last_settled_exchange() -> Result<()> {
    let fixture = RunningSourceFixture::start().await?;
    let scenario = async {
        let options = fixture.fork_options(&fixture.session_id, 21).await?;
        assert_eq!(options.len(), 1);

        let store = crate::storage::HistoryReader::current(&fixture.controller.data_root)?;
        // The held turn's row commits after the provider reports the hold, so wait for it.
        let running = tokio::time::timeout(Duration::from_secs(4), async {
            loop {
                let exchanges = store.list_exchange(&fixture.session_id)?;
                if let Some(running) = exchanges.get(1).filter(|exchange| !exchange.turn.is_empty()) {
                    return Ok::<_, anyhow::Error>(running.clone());
                }
                tokio::task::yield_now().await;
            }
        })
        .await??;
        let running_fork = super::super::start_session_fork(
            fixture.service.registry().await?,
            fixture.session_id.clone(),
            json!({"exchange_id": running.id, "turn_id": running.turn[0].provider().scope.turn_id}),
            None,
            crate::broker::ForkTarget::Conversation,
            &fixture.sink,
        )
        .await;
        fixture
            .release(&fixture.session_id, &fixture.hold_id)
            .await?;
        settle_exchanges(&fixture.controller, &fixture.session_id, 2).await?;
        let refused = running_fork.err().context("historical fork accepted an unfinished exchange")?;
        assert!(refused.to_string().contains("finished exchange"), "{refused:#}");
        let exchanges = store.list_exchange(&fixture.session_id)?;
        let retained = &exchanges[0];
        assert_eq!(options[0]["id"], retained.id);
        assert_eq!(options[0]["turn_id"], retained.turn[0].provider().scope.turn_id.as_str());
        assert_eq!(options[0]["turn_ordinal"], 1);
        assert!(options[0].get("fork_unavailable").is_none());
        let checkpoints = fixture.native_checkpoints(&fixture.session_id).await?;
        assert_eq!(checkpoints.len(), 2);

        let session_count = store.list_session(None)?.len();
        let refused = fixture
            .fork_with(json!({"exchange_id": i64::MAX.to_string(), "turn_id": i64::MAX.to_string()}))
            .await
            .err()
            .context("an unknown selection must not fork at the tip")?;

        let missing_selection = { "outside session" };
        assert!(
            refused.to_string().contains(missing_selection),
            "{refused:#}"
        );
        assert_eq!(store.list_session(None)?.len(), session_count);

        let refused = fixture
            .fork_with(json!({"exchange_id": retained.id, "turn_id": exchanges[1].turn[0].provider().scope.turn_id}))
            .await
            .err()
            .context("a turn from a different exchange must be refused")?;
        assert!(refused.to_string().contains("visible history"), "{refused:#}");
        assert_eq!(store.list_session(None)?.len(), session_count);

        let params = json!({
            "session_id": fixture.session_id,
            "exchange_id": options[0]["id"],
            "turn_id": options[0]["turn_id"],
        });
        let (_, child_id) = fixture.fork_with(params.clone()).await?;
        let timeline = fixture.transcript(&child_id).await?;
        assert!(timeline.contains("Remember the word harbor"), "{timeline}");
        assert!(!timeline.contains("Keep working on the task"), "{timeline}");
        assert_eq!(
            fixture.native_checkpoints(&child_id).await?,
            checkpoints[..1]
        );

        let registry = fixture.service.registry().await?;
        let (retry, retry_id) =
            interrupted_fork(&registry, &fixture.session_id, false, params).await?;
        let hold = fixture
            .hold_turn(
                &fixture.controller,
                &fixture.session_id,
                30,
                "Advance the source",
            )
            .await?;
        Box::pin(submit_input(
            &fixture.service,
            &retry,
            &retry_id,
            31,
            "fork-retry",
            "Continue in the fork",
            &fixture.sink,
        ))
        .await?;
        settle_exchanges(&retry, &retry_id, 1).await?;
        let retry_checkpoints = fixture.native_checkpoints(&retry_id).await?;
        assert_eq!(retry_checkpoints.len(), 2);
        assert_eq!(retry_checkpoints[0], checkpoints[0]);
        assert_eq!(
            fixture.native_checkpoints(&fixture.session_id).await?,
            checkpoints
        );
        let timeline = { fixture.transcript(&retry_id).await? };
        assert!(!timeline.contains("Keep working on the task"), "{timeline}");
        assert!(!timeline.contains("Advance the source"), "{timeline}");
        assert!(timeline.contains("Remember the word harbor"), "{timeline}");
        assert!(timeline.contains("Continue in the fork"), "{timeline}");
        let inherited = timeline.find("Remember the word harbor");
        assert!(inherited < timeline.find("Continue in the fork"), "{timeline}");
        fixture.release(&fixture.session_id, &hold).await?;
        Ok(())
    }
    .await;
    fixture.finish(scenario).await
}

/// Fork at an inherited exchange and reject source turns beyond the branch point.
#[tokio::test]
async fn fork_at_lists_and_copies_only_the_inherited_prefix() -> Result<()> {
    let fixture = RunningSourceFixture::start().await?;
    let scenario = async {
        fixture
            .release(&fixture.session_id, &fixture.hold_id)
            .await?;
        settle_exchanges(&fixture.controller, &fixture.session_id, 2).await?;
        let store = crate::storage::HistoryReader::current(&fixture.controller.data_root)?;
        let exchanges = store.list_exchange(&fixture.session_id)?;
        let checkpoints = fixture.native_checkpoints(&fixture.session_id).await?;
        assert_eq!(checkpoints.len(), 2);
        let (source, source_id) = fixture.fork().await?;
        assert_child_connected(&source).await?;
        assert_eq!(fixture.native_checkpoints(&source_id).await?, checkpoints);

        let options = fixture.fork_options(&source_id, 21).await?;
        assert_eq!(
            options.len(),
            2,
            "the picker must include both inherited exchanges"
        );
        assert_eq!(options[0]["id"], exchanges[0].id);
        assert_eq!(options[1]["id"], exchanges[1].id);
        assert!(options[0].get("fork_unavailable").is_none());
        let (_, nested_id) = fixture
            .fork_with(json!({
                "session_id": source_id,
                "exchange_id": options[0]["id"],
                "turn_id": options[0]["turn_id"],
            }))
            .await?;
        assert_eq!(
            fixture.native_checkpoints(&nested_id).await?,
            checkpoints[..1]
        );
        assert_eq!(fixture.fork_options(&nested_id, 22).await?, options[..1]);

        let refusal = super::super::start_session_fork(
            fixture.service.registry().await?,
            nested_id.clone(),
            json!({"exchange_id": options[1]["id"], "turn_id": options[1]["turn_id"]}),
            None,
            crate::broker::ForkTarget::Conversation,
            &fixture.sink,
        )
        .await
        .err()
        .context("a later source turn must be invisible in the fork")?;
        assert!(
            refusal.to_string().contains("outside session"),
            "{refusal:#}"
        );
        assert_eq!(fixture.native_checkpoints(&source_id).await?, checkpoints);
        Ok(())
    }
    .await;
    fixture.finish(scenario).await
}

impl RunningSourceFixture {
    async fn start() -> Result<Self> {
        let root = tempfile::tempdir()?;
        crate::checks::configure_fixture(root.path());
        let service = super::bootstrap::service();
        service.open_session(1, initialize(&root, "mock")).await?;
        let registry = service.registry().await?;
        let session_id = registry.initial_session_id().to_owned();
        let controller = registry.resolve(&session_id).await?;
        let script = controller
            .provider_handle()
            .mock_response_control()
            .context("mock controls missing")?;
        let (sink, mut output) = forge_protocol::outbound::channel();
        let outbound_frames = Arc::new(std::sync::Mutex::new(Vec::new()));
        let received_frames = Arc::clone(&outbound_frames);
        let reader = tokio::spawn(async move {
            while let Some(frame) = output.recv().await? {
                received_frames
                    .lock()
                    .unwrap()
                    .push(serde_json::from_slice(frame.bytes())?);
            }
            Ok::<(), anyhow::Error>(())
        });
        finish_first_exchange(&service, &controller, &session_id, &sink).await?;
        let mut fixture = Self {
            service,
            controller,
            session_id,
            script,
            hold_id: String::new(),
            sink,
            outbound_frames,
            reader,
            _root: root,
        };
        fixture.hold_id = fixture
            .hold_turn(
                &fixture.controller,
                &fixture.session_id,
                11,
                "Keep working on the task",
            )
            .await?;
        Ok(fixture)
    }

    /// Submit one input and return the hold's identity once the provider holds its turn open.
    async fn hold_turn(
        &self,
        controller: &SessionController,
        session_id: &str,
        request_id: u64,
        text: &str,
    ) -> Result<String> {
        use crate::provider::mock_response::MockResponseCommand;
        let hold = self
            .script
            .dispatch(
                session_id,
                MockResponseCommand::Hold {
                    mode: None,
                    any_session: false,
                },
            )
            .await?;
        let hold_id = hold["id"].as_str().context("hold id missing")?.to_owned();
        submit_input(
            &self.service,
            controller,
            session_id,
            request_id,
            &format!("held-{request_id}"),
            text,
            &self.sink,
        )
        .await?;
        self.script
            .dispatch(
                session_id,
                MockResponseCommand::Wait {
                    id: hold_id.clone(),
                },
            )
            .await?;
        Ok(hold_id)
    }

    /// Let a held turn answer and finish.
    async fn release(&self, session_id: &str, hold_id: &str) -> Result<()> {
        use crate::provider::mock_response::MockResponseCommand;
        self.script
            .dispatch(
                session_id,
                MockResponseCommand::Release {
                    id: hold_id.to_owned(),
                },
            )
            .await?;
        Ok(())
    }

    async fn native_checkpoints(&self, session_id: &str) -> Result<Vec<serde_json::Value>> {
        use crate::provider::mock_response::MockResponseCommand;
        self.script
            .dispatch(session_id, MockResponseCommand::History)
            .await?["checkpoints"]
            .as_array()
            .cloned()
            .context("history checkpoints missing")
    }

    async fn transcript(&self, session_id: &str) -> Result<String> {
        fork_transcript(&self.service, session_id, &self.sink).await
    }

    async fn fork(&self) -> Result<(Arc<SessionController>, String)> {
        self.fork_with(json!({"session_id": self.session_id})).await
    }

    /// Fork the running source with explicit `session.fork` parameters.
    async fn fork_with(
        &self,
        params: serde_json::Value,
    ) -> Result<(Arc<SessionController>, String)> {
        let (child, gate) = super::super::start_session_fork(
            self.service.registry().await?,
            self.session_id.clone(),
            params,
            None,
            crate::broker::ForkTarget::Conversation,
            &self.sink,
        )
        .await?;
        gate.wait().await?;
        let child_id = child.broker.lock().await.snapshot()?.session.id;
        Ok((child, child_id))
    }

    /// Read the exchange picker through the host's saved history route.
    async fn fork_options(&self, session_id: &str, id: u64) -> Result<Vec<serde_json::Value>> {
        self.service
            .dispatch(
                Some(session_id.to_owned()),
                Request {
                    id,
                    method: "session.fork.turn.list".into(),
                    params: json!({}),
                },
                &self.sink,
            )
            .await?;
        let listed = tokio::time::timeout(Duration::from_secs(4), self.response(id)).await?;
        listed["result"]
            .as_array()
            .cloned()
            .with_context(|| format!("missing fork options: {listed}"))
    }

    /// Wait for the host's response to one request.
    async fn response(&self, request_id: u64) -> serde_json::Value {
        loop {
            let response = self
                .outbound_frames
                .lock()
                .unwrap()
                .iter()
                .find(|frame| frame["id"] == request_id)
                .cloned();
            if let Some(response) = response {
                return response;
            }
            tokio::task::yield_now().await;
        }
    }

    /// Reopen a failed child's fork against the source's live conversation, as a fork that found
    /// its source idle would have attempted it, and wait for the attempt to settle.
    async fn fork_from_live_conversation(
        &self,
        child: &Arc<SessionController>,
        child_id: &str,
    ) -> Result<()> {
        let registry = self.service.registry().await?;
        let mut live_request = child
            .broker
            .lock()
            .await
            .retry_provider_fork()?
            .context("a failed fork has a next attempt")?;
        live_request.checkpoint_id = None;
        let gate = super::super::ProviderForkGate::new();
        registry
            .provider_fork_by_id
            .write()
            .await
            .insert(child_id.to_owned(), Arc::clone(&gate));
        registry
            .fork_task
            .lock()
            .await
            .spawn(super::super::run_provider_fork(
                Arc::clone(&registry),
                Arc::clone(child),
                Arc::clone(&gate),
                live_request,
                None,
                Ok(None),
                self.sink.clone(),
            ));
        gate.wait().await?;
        Ok(())
    }

    /// Shut the host down and report the scenario's failure ahead of any shutdown failure, because
    /// a scenario that stopped midway is usually what left the host unable to quiesce.
    async fn finish(self, scenario: Result<()>) -> Result<()> {
        let shutdown = self.service.shutdown(Duration::from_secs(5)).await;
        self.reader.abort();
        scenario?;
        shutdown
    }
}

/// A fork taken while the source executes copies the last completed turn without waiting for the
/// running one.
#[tokio::test]
async fn fork_of_a_running_session_uses_the_last_completed_turn() -> Result<()> {
    let fixture = RunningSourceFixture::start().await?;
    let scenario = assert_last_completed_turn_fork(&fixture).await;
    fixture.finish(scenario).await
}

#[tokio::test]
async fn inline_discussion_opens_fresh_when_the_origin_has_not_run_a_turn() -> Result<()> {
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = super::bootstrap::service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let origin_id = registry.initial_session_id().to_owned();
    let origin = registry.resolve(&origin_id).await?;
    let origin_provider_id = "unused-native-origin";
    // MockProvider does not persist a native ID at startup, unlike Copilot.
    crate::storage::test::raw_connection(&origin.data_root)?.execute(
        "UPDATE session SET provider_thread_id = ?2 WHERE id = ?1",
        rusqlite::params![origin_id, origin_provider_id],
    )?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let origin_session = registry.saved_root(&origin_id)?;
    assert_eq!(
        origin_session.provider_session_id.as_deref(),
        Some(origin_provider_id)
    );

    let discussion_id = uuid::Uuid::new_v4().to_string();
    service
        .dispatch(
            Some(origin_id.clone()),
            Request {
                id: 21,
                method: "thread.open".into(),
                params: json!({
                    "fork_session_id": discussion_id,
                    "source_label": "Diff discussion",
                    "reservation": {
                        "scope": {"kind": "status", "workspace": root.path(), "base": "base"},
                        "anchor": {"kind": "status", "path": "src/lib.rs", "fingerprint": "raw:new:0"},
                        "opening_input_id": "discussion-opening",
                    },
                }),
            },
            &sink,
        )
        .await?;
    let opened = super::response_for(&mut output, 21).await?;
    assert_eq!(
        opened["result"]["fork_session_id"], discussion_id,
        "{opened}"
    );
    let saved = registry.saved_root(&discussion_id)?;
    assert_eq!(
        saved.purpose,
        crate::session::SessionPurpose::InlineDiscussion
    );
    assert_eq!(saved.access.write_access, crate::session::WriteScope::Off);
    assert_eq!(saved.provider, origin_session.provider);
    assert_eq!(
        saved.provider_fork_state,
        crate::session::ProviderForkState::Ready
    );
    assert!(saved.provider_session_id.is_none());

    let discussion = registry.resolve(&discussion_id).await?;
    submit_input(
        &service,
        &discussion,
        &discussion_id,
        22,
        "discussion-opening",
        "Explain this change.",
        &sink,
    )
    .await?;
    let submission = super::response_for(&mut output, 22).await?;
    assert!(
        submission["error"].is_null() && submission["result"]["error"].is_null(),
        "{submission}"
    );
    settle_exchanges(&discussion, &discussion_id, 1).await?;
    let saved = registry.saved_root(&discussion_id)?;
    assert_ne!(
        saved
            .provider_session_id
            .as_deref()
            .context("discussion provider ID")?,
        origin_provider_id
    );
    service.shutdown(Duration::from_secs(5)).await
}

/// Retry a standalone reservation with no fork lineage or selected chat.
#[tokio::test]
async fn standalone_discussion_reuses_the_read_only_reservation() -> Result<()> {
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = super::bootstrap::service();
    service
        .initialize_services(1, initialize(&root, "mock"))
        .await?;
    let registry = service.registry().await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let id = uuid::Uuid::new_v4().to_string();
    let scope = json!({"kind": "status", "workspace": root.path(), "base": "base"});
    let opening = json!({
        "fork_session_id": id,
        "source_label": "Standalone discussion",
        "reservation": {
            "scope": scope,
            "anchor": {"kind": "status", "path": "source.txt", "fingerprint": "raw:new:0", "line_range": [12, 14]},
            "opening_input_id": "standalone-opening",
        },
    });
    for request_id in [2, 3] {
        service
            .dispatch(
                None,
                Request {
                    id: request_id,
                    method: "thread.open".into(),
                    params: opening.clone(),
                },
                &sink,
            )
            .await?;
        assert_eq!(
            super::response_for(&mut output, request_id).await?["result"]["fork_session_id"],
            id
        );
    }
    let saved = registry.saved_root(&id)?;
    assert_eq!(saved.provider, "mock");
    assert_eq!(saved.access.write_access, crate::session::WriteScope::Off);
    assert_eq!(
        saved.purpose,
        crate::session::SessionPurpose::InlineDiscussion
    );
    assert!(registry.initial_session_id.get().is_none());
    let data_root = std::path::Path::new(&registry.initialize.data_root);
    let lineage = crate::storage::test::raw_connection(data_root)?.query_row(
        "SELECT parent_id, EXISTS(SELECT 1 FROM fork WHERE session_id = session.id)
         FROM session WHERE id = ?1",
        [&id],
        |row| Ok((row.get::<_, Option<String>>(0)?, row.get::<_, bool>(1)?)),
    )?;
    assert_eq!(lineage, (None, false));
    let mut conflicting = opening;
    conflicting["reservation"]["opening_input_id"] = json!("different-opening");
    let refusal = service
        .dispatch(
            None,
            Request {
                id: 4,
                method: "thread.open".into(),
                params: conflicting,
            },
            &sink,
        )
        .await
        .err()
        .context("conflicting standalone reservation was accepted")?;
    assert!(
        refusal.to_string().contains("conflicts with the existing"),
        "{refusal:#}"
    );
    let child = registry.resolve(&id).await?;
    submit_input(
        &service,
        &child,
        &id,
        5,
        "standalone-opening",
        "Explain the changed line.",
        &sink,
    )
    .await?;
    let submitted = super::response_for(&mut output, 5).await?;
    assert!(
        submitted["error"].is_null() && submitted["result"]["error"].is_null(),
        "{submitted}"
    );
    settle_exchanges(&child, &id, 1).await?;
    service
        .dispatch(
            None,
            Request {
                id: 6,
                method: "thread.list".into(),
                params: scope,
            },
            &sink,
        )
        .await?;
    let listed = super::response_for(&mut output, 6).await?;
    assert_eq!(listed["result"][0]["fork_session_id"], id);
    forge_protocol_fixtures::assert_matches_recording(
        "standalone-thread-link.json",
        &listed["result"],
    );
    service
        .dispatch(
            Some(id.clone()),
            Request {
                id: 7,
                method: "session.active.permission.set".into(),
                params: json!({"operation_id":"enable-discussion-writes",
                    "change":{"kind":"enable_workspace_writes"}}),
            },
            &sink,
        )
        .await?;
    let enabled = super::response_for(&mut output, 7).await?;
    assert_eq!(enabled["result"]["state"], "completed", "{enabled}");
    let writable = registry.saved_root(&id)?;
    assert_eq!(
        writable.access.write_access,
        crate::session::WriteScope::Workspace
    );
    assert_eq!(writable.approval_mode, saved.approval_mode);
    service.shutdown(Duration::from_secs(5)).await?;

    let reopened = super::bootstrap::service();
    reopened
        .initialize_services(1, initialize(&root, "mock"))
        .await?;
    reopened
        .dispatch(
            Some(id.clone()),
            Request {
                id: 8,
                method: "session.resume".into(),
                params: json!({"session_id": id}),
            },
            &sink,
        )
        .await?;
    let resumed = super::response_for(&mut output, 8).await?;
    assert_eq!(
        resumed["result"]["session"]["access"]["write_access"], "workspace",
        "{resumed}"
    );
    reopened.shutdown(Duration::from_secs(5)).await
}

/// Surface the native provider's rejected checkpoint instead of starting fresh.
#[tokio::test]
async fn inline_discussion_reports_native_fork_failure() -> Result<()> {
    let fixture = RunningSourceFixture::start().await?;
    let scenario = async {
        let root = &fixture.controller.data_root;
        let changed = crate::storage::test::raw_connection(root)?.execute(
            "UPDATE turn SET provider_boundary_id = 'missing-native-checkpoint'
             WHERE provider_boundary_id IS NOT NULL AND exchange_id IN
                 (SELECT id FROM exchange WHERE session_id = ?1)",
            [&fixture.session_id],
        )?;
        assert_eq!(changed, 1);
        let fork_id = uuid::Uuid::new_v4().to_string();
        let failure = fixture.service.dispatch(
            Some(fixture.session_id.clone()),
            Request { id: 21, method: "thread.open".into(), params: json!({
                "fork_session_id": fork_id,
                "source_label": "Diff discussion",
                "reservation": {
                    "scope": {"kind": "status", "workspace": root, "base": "base"},
                    "anchor": {"kind": "status", "path": "source.txt", "fingerprint": "raw:new:0"},
                    "opening_input_id": "opening",
                },
            }) },
            &fixture.sink,
        ).await.err().context("the failed native fork opened a fresh conversation")?;
        let registry = fixture.service.registry().await?;
        let saved = registry.saved_root(&fork_id)?;
        let crate::session::ProviderForkState::Failed { message, .. } = saved.provider_fork_state
        else {
            anyhow::bail!("native failure was not stored: {failure:#}");
        };
        assert!(failure.to_string().contains(&message), "{failure:#}");
        assert!(saved.provider_session_id.is_none());
        fixture
            .release(&fixture.session_id, &fixture.hold_id)
            .await?;
        Ok(())
    }
    .await;
    fixture.finish(scenario).await
}

#[tokio::test]
async fn inline_discussion_reuses_its_reserved_fork_at_the_committed_boundary() -> Result<()> {
    let fixture = RunningSourceFixture::start().await?;
    let scenario = async {
        let fork_id = uuid::Uuid::new_v4().to_string();
        let opening = json!({
            "fork_session_id": fork_id,
            "source_label": "Diff discussion · src/lib.rs",
            "reservation": {
                "scope": {"kind": "status", "workspace": fixture.controller.data_root, "base": "base"},
                "anchor": {"kind": "status", "path": "src/lib.rs", "fingerprint": "raw:new:0"},
                "opening_input_id": "discussion-opening",
            },
        });
        for request_id in [21, 22] {
            fixture.service.dispatch(
                Some(fixture.session_id.clone()),
                Request { id: request_id, method: "thread.open".into(), params: opening.clone() },
                &fixture.sink,
            ).await?;
            assert_eq!(fixture.response(request_id).await["result"]["fork_session_id"], fork_id);
        }
        let registry = fixture.service.registry().await?;
        let saved = registry.saved_root(&fork_id)?;
        assert_eq!(saved.purpose, crate::session::SessionPurpose::InlineDiscussion);
        assert_eq!(saved.access.write_access, crate::session::WriteScope::Off);
        assert_ne!(saved.provider_session_id, registry.saved_root(&fixture.session_id)?.provider_session_id);
        assert_eq!(fixture.native_checkpoints(&fork_id).await?, fixture.native_checkpoints(&fixture.session_id).await?);
        let fork = registry.resolve(&fork_id).await?;
        {
            // A discussion opens read-only, and the user may still turn writes on.
            let broker = fork.broker.lock().await;
            broker.prepare_permission_configuration(&json!({
                "change": {"kind": "toggle_write_enabled"},
            })).context("a discussion refused a user's write permission change")?;
        }
        let control = fork.coordinator.submissions.snapshot()?.control_revision;
        fixture.service.dispatch(
            Some(fork_id.clone()),
            Request { id: 23, method: "session.active.input.apply".into(), params: json!({
                "id": "discussion-submit", "control_revision": control,
                "action": {"kind": "submit", "message": {
                    "id": "discussion-opening", "text": "Explain this change.\n\nSource context\n+example",
                    "authored": {"text": "Explain this change.", "attachments": []},
                    "intent": "auto", "attachments": []
                }}
            }) },
            &fixture.sink,
        ).await?;
        let submission = fixture.response(23).await;
        assert!(submission["error"].is_null(), "{submission}");
        settle_exchanges(&fork, &fork_id, 1).await?;
        fixture.service.dispatch(
            Some(fork_id.clone()),
            Request { id: 24, method: "thread.exchange.list".into(), params: json!({}) },
            &fixture.sink,
        ).await?;
        let payload = fixture.response(24).await;
        assert_eq!(payload["result"][0]["input_id"], "discussion-opening", "{payload}");
        assert_eq!(payload["result"][0]["prompt"], "Explain this change.");
        assert!(payload["result"][0]["opening_context"].is_null());
        fixture.service.dispatch(
            Some(fork_id.clone()),
            Request { id: 31, method: "thread.exchange.list".into(), params: json!({"include_handoff":true}) },
            &fixture.sink,
        ).await?;
        let context = fixture.response(31).await;
        assert_eq!(context["result"][0]["opening_context"], "+example", "{context}");
        let follow_up = fixture.hold_turn(&fork, &fork_id, 28, "Review the edge case.").await?;
        fixture.service.dispatch(
            Some(fork_id.clone()),
            Request { id: 29, method: "thread.exchange.list".into(), params: json!({}) },
            &fixture.sink,
        ).await?;
        let active = fixture.response(29).await;
        assert_eq!(active["result"][1]["prompt"], "Review the edge case.", "{active}");
        assert_eq!(active["result"][1]["active_state"], "running");
        fixture.service.dispatch(
            Some(fork_id.clone()),
            Request { id: 32, method: "thread.status.get".into(), params: json!({
                "width": forge_buffer::width::WidthProfile::default(),
            }) },
            &fixture.sink,
        ).await?;
        let status = fixture.response(32).await;
        assert_eq!(status["result"]["exchange_id"], active["result"][1]["exchange_id"], "{status}");
        assert!(status["result"]["block"]["text"][0].as_str().is_some_and(|line| line.starts_with("Working")), "{status}");
        fixture.release(&fork_id, &follow_up).await?;
        settle_exchanges(&fork, &fork_id, 2).await?;
        let workspace = &fixture.controller.data_root;
        fixture.service.dispatch(
            Some(fixture.session_id.clone()),
            Request { id: 25, method: "session.active.input.apply".into(), params: json!({
                "id": "change-submit",
                "control_revision": fixture.controller.coordinator.submissions.snapshot()?.control_revision,
                "target": { "owner": "status_diff", "action": "request_changes", "context": {
                    "location": "src/lib.rs", "excerpt": ["+example"],
                    "thread": [{ "request": "Explain this change.", "replies": ["Explanation"] }],
                    "source": { "workspace": workspace, "base": "base", "path": "src/lib.rs",
                        "fingerprint": "raw:new:0", "discussion_session_id": fork_id },
                }},
                "action": { "kind": "submit", "message": {
                    "id": "status-change", "text": "Make the change.", "intent": "queue", "attachments": [],
                    "authored": { "text": "Make the change.", "attachments": [] }
                }}
            }) },
            &fixture.sink,
        ).await?;
        let submitted = fixture.response(25).await;
        assert!(submitted["error"].is_null() && submitted["result"]["error"].is_null(), "{submitted}");
        assert!(fixture.controller.coordinator.submissions.snapshot()?.messages.iter()
            .any(|message| message.id == "status-change"));
        let scope = json!({ "kind": "status", "workspace": workspace, "base": "base" });
        fixture.service.dispatch(
            None,
            Request { id: 30, method: "status.change.list".into(), params: scope.clone() },
            &fixture.sink,
        ).await?;
        let queued = fixture.response(30).await;
        assert_eq!(queued["result"][0]["input_id"], "status-change", "{queued}");
        assert!(queued["result"][0]["exchange_id"].is_null(), "{queued}");
        let history = crate::storage::HistoryReader::current(workspace)?;
        let retained = history.load_view_inputs(&fixture.session_id)?;
        assert_eq!(retained.len(), 1);
        assert_eq!(retained[0].id, "status-change");
        assert!(retained[0].prompt_id().is_some());
        drop(history);
        fixture.release(&fixture.session_id, &fixture.hold_id).await?;
        settle_exchanges(&fixture.controller, &fixture.session_id, 3).await?;
        fixture.service.dispatch(
            None,
            Request { id: 26, method: "status.change.list".into(), params: scope },
            &fixture.sink,
        ).await?;
        let link = fixture.response(26).await;
        assert_eq!(link["result"][0]["session_id"], fixture.session_id, "{link}");
        assert_eq!(link["result"][0]["source"]["discussion_session_id"], fork_id);
        assert_eq!(link["result"][0]["prompt"], "Make the change.");
        assert_eq!(link["result"].as_array().context("missing Status links")?.len(), 1);
        {
        let history = fixture.service.history(&fixture.sink).await?;
        let transcript = history.transcript(
            fixture.session_id.clone(),
            Request { id: 27, method: "session.transcript.get".into(), params: json!({
                "focus": {
                    "exchange_id": link["result"][0]["exchange_id"],
                    "stream_id": link["result"][0]["stream_id"]
                }
            }) },
        ).await?;
        fixture.sink.send_response(transcript).await?;
        }
        let timeline = fixture.response(27).await;
        assert!(timeline["result"]["focus_block"].is_string(), "{timeline}");
        Ok(())
    }.await;
    fixture.finish(scenario).await
}

/// Fork while the source turn is still held by the mock provider, and expect the child to copy the
/// last completed turn before the held turn finishes.
async fn assert_last_completed_turn_fork(fixture: &RunningSourceFixture) -> Result<()> {
    use crate::session::ProviderForkState;

    let completed = fixture.native_checkpoints(&fixture.session_id).await?;
    assert_eq!(completed.len(), 1);
    let registry = fixture.service.registry().await?;
    let (child, gate) = super::super::start_session_fork(
        registry,
        fixture.session_id.clone(),
        json!({"session_id": fixture.session_id}),
        Some(20),
        crate::broker::ForkTarget::Conversation,
        &fixture.sink,
    )
    .await?;
    let child_id = child.observer.session_id().to_owned();
    let response = fixture.response(20).await;
    assert_eq!(response["result"]["session"]["id"], child_id);
    let pending = child.broker.lock().await.provider_fork_state();
    assert!(
        !matches!(pending, ProviderForkState::WaitingForTurn { .. }),
        "{pending:?}"
    );

    // The source turn stays held: the fork settles without it.
    gate.wait().await?;
    assert_eq!(
        child.broker.lock().await.provider_fork_state(),
        ProviderForkState::Ready
    );
    assert_eq!(fixture.native_checkpoints(&child_id).await?, completed);

    fixture
        .release(&fixture.session_id, &fixture.hold_id)
        .await?;
    settle_exchanges(&fixture.controller, &fixture.session_id, 2).await?;
    assert_eq!(fixture.native_checkpoints(&child_id).await?, completed);
    let ready = fixture.transcript(&child_id).await?;
    assert!(!ready.contains("Keep working on the task"), "{ready}");
    Ok(())
}

/// Branch again before the first copy finishes, even after the original chat advances.
#[tokio::test]
async fn fork_of_a_preparing_fork_copies_the_pinned_turn() -> Result<()> {
    let fixture = RunningSourceFixture::start().await?;
    let scenario = async {
        let registry = fixture.service.registry().await?;
        let (child, child_id) =
            interrupted_fork(&registry, &fixture.session_id, true, json!({})).await?;
        child
            .broker
            .lock()
            .await
            .retry_provider_fork()?
            .context("missing retry")?;
        fixture
            .release(&fixture.session_id, &fixture.hold_id)
            .await?;
        settle_exchanges(&fixture.controller, &fixture.session_id, 2).await?;
        let checkpoints = fixture.native_checkpoints(&fixture.session_id).await?;
        assert_eq!(checkpoints.len(), 2);
        let (_, nested_id) = fixture.fork_with(json!({"session_id": child_id})).await?;
        assert_eq!(
            fixture.native_checkpoints(&nested_id).await?,
            checkpoints[..1]
        );
        let transcript = fixture.transcript(&nested_id).await?;
        assert!(transcript.contains("Remember the word harbor"));
        assert!(!transcript.contains("Keep working on the task"));
        Ok(())
    }
    .await;
    fixture.finish(scenario).await
}

/// Reuse the original checkpoint until the fork finishes its first turn.
#[tokio::test]
async fn fork_of_a_fork_uses_the_inherited_checkpoint_until_its_first_finish() -> Result<()> {
    let fixture = RunningSourceFixture::start().await?;
    let scenario = async {
        let registry = fixture.service.registry().await?;

        {
            fixture
                .release(&fixture.session_id, &fixture.hold_id)
                .await?;
            settle_exchanges(&fixture.controller, &fixture.session_id, 2).await?;
        }
        let (child, child_id) = fixture.fork().await?;
        let hold = fixture
            .hold_turn(&child, &child_id, 30, "Start the forked work")
            .await?;
        let forked = super::super::start_session_fork(
            registry,
            child_id.clone(),
            json!({"session_id": child_id}),
            None,
            crate::broker::ForkTarget::Conversation,
            &fixture.sink,
        )
        .await;

        fixture.release(&child_id, &hold).await?;
        let (before, gate) = forked.context("fork from the inherited checkpoint")?;
        gate.wait().await?;
        assert_eq!(
            fixture
                .native_checkpoints(before.observer.session_id())
                .await?,
            fixture.native_checkpoints(&fixture.session_id).await?
        );

        // Once that turn completes, its own checkpoint is the last completed turn.
        settle_exchanges(&child, &child_id, 1).await?;
        let options = fixture.fork_options(&child_id, 31).await?;
        assert_eq!(options.len(), 3);
        assert_eq!(options[2]["prompt"], "Start the forked work");
        let (nested, gate) = super::super::start_session_fork(
            fixture.service.registry().await?,
            child_id.clone(),
            json!({"session_id": child_id}),
            None,
            crate::broker::ForkTarget::Conversation,
            &fixture.sink,
        )
        .await?;
        gate.wait().await?;
        assert_eq!(
            fixture
                .native_checkpoints(nested.observer.session_id())
                .await?,
            fixture.native_checkpoints(&child_id).await?
        );
        Ok(())
    }
    .await;
    fixture.finish(scenario).await
}

/// Undo in the original chat leaves a native branch's checkpoints intact.
#[tokio::test]
async fn fork_at_copies_a_retained_checkpoint_after_source_undo() -> Result<()> {
    let fixture = RunningSourceFixture::start().await?;
    let scenario = async {
        fixture.release(&fixture.session_id, &fixture.hold_id).await?;
        settle_exchanges(&fixture.controller, &fixture.session_id, 2).await?;
        let hold = fixture
            .hold_turn(&fixture.controller, &fixture.session_id, 30, "Later work")
            .await?;
        fixture.release(&fixture.session_id, &hold).await?;
        settle_exchanges(&fixture.controller, &fixture.session_id, 3).await?;
        let expected = fixture.native_checkpoints(&fixture.session_id).await?;
        let (branch, branch_id) = fixture.fork().await?;
        assert_child_connected(&branch).await?;
        let options = fixture.fork_options(&branch_id, 31).await?;
        fixture
            .service
            .dispatch(
                Some(fixture.session_id.clone()),
                Request {
                    id: 32,
                    method: "session.active.command.apply".into(),
                    params: json!({"operation_id":"undo-32","action":"undo","rollback":{
                        "scope":"conversation","exchange_id":options[1]["id"],
                        "latest_exchange_id":options[2]["id"]}}),
                },
                &fixture.sink,
            )
            .await?;
        let reply = tokio::time::timeout(Duration::from_secs(4), fixture.response(32)).await?;
        assert!(reply.get("error").is_none(), "{reply}");
        assert_eq!(
            fixture.native_checkpoints(&fixture.session_id).await?,
            expected[..1]
        );
        assert_eq!(fixture.fork_options(&branch_id, 34).await?, options);
        let (_, nested) = fixture
            .fork_with(json!({
                "session_id":branch_id,"exchange_id":options[1]["id"],"turn_id":options[1]["turn_id"]
            }))
            .await?;
        assert_eq!(fixture.native_checkpoints(&nested).await?, expected[..2]);
        assert_eq!(fixture.fork_options(&nested, 35).await?, options[..2]);
        let transcript = fixture.transcript(&nested).await?;
        assert!(transcript.contains("Keep working on the task"), "{transcript}");
        assert!(!transcript.contains("Later work"), "{transcript}");
        let (_, next) = fixture.fork_with(json!({"session_id": nested})).await?;
        assert_eq!(fixture.native_checkpoints(&next).await?, expected[..2]);
        assert_eq!(fixture.fork_options(&next, 36).await?, options[..2]);
        Ok(())
    }
    .await;
    fixture.finish(scenario).await
}

#[tokio::test]
async fn fork_at_keeps_the_native_copy_after_deleting_a_grandparent() -> Result<()> {
    let fixture = RunningSourceFixture::start().await?;
    let scenario = async {
        let (branch, branch_id) = fixture.fork().await?;
        fixture
            .release(&fixture.session_id, &fixture.hold_id)
            .await?;
        settle_exchanges(&fixture.controller, &fixture.session_id, 2).await?;
        let hold = fixture
            .hold_turn(&branch, &branch_id, 30, "Branch work")
            .await?;
        fixture.release(&branch_id, &hold).await?;
        settle_exchanges(&branch, &branch_id, 1).await?;
        let (_, nested_id) = fixture.fork_with(json!({"session_id": branch_id})).await?;
        let options = fixture.fork_options(&nested_id, 31).await?;
        assert_eq!(options.len(), 2);
        assert_eq!(options[0]["prompt"], "Remember the word harbor");
        assert_eq!(options[1]["prompt"], "Branch work");
        let selection = json!({
            "session_id": nested_id,
            "exchange_id": options[0]["id"],
            "turn_id": options[0]["turn_id"],
        });
        let (_, selected) = fixture.fork_with(selection.clone()).await?;
        assert_eq!(
            fixture.native_checkpoints(&selected).await?,
            fixture.native_checkpoints(&fixture.session_id).await?[..1]
        );

        fixture
            .service
            .dispatch(
                Some(nested_id.clone()),
                Request {
                    id: 32,
                    method: "session.delete".into(),
                    params: json!({"session_id": fixture.session_id}),
                },
                &fixture.sink,
            )
            .await?;
        let after = fixture.fork_options(&nested_id, 33).await?;
        assert_eq!(after.len(), 2);
        assert_eq!(after[0]["id"], options[0]["id"]);
        assert!(after[0].get("fork_unavailable").is_none());
        assert!(after[1].get("fork_unavailable").is_none());
        let (_, retained) = fixture.fork_with(selection).await?;
        assert_eq!(
            fixture.native_checkpoints(&retained).await?,
            fixture.native_checkpoints(&selected).await?
        );
        Ok(())
    }
    .await;
    fixture.finish(scenario).await
}

/// A child whose fork failed starts a new native attempt on its next input. The attempt reads the
/// recorded checkpoint, so it succeeds while the source is still executing.
#[tokio::test]
async fn failed_fork_retries_on_the_next_input() -> Result<()> {
    let fixture = RunningSourceFixture::start().await?;
    let scenario = async {
        let registry = fixture.service.registry().await?;
        let (child, child_id) =
            interrupted_fork(&registry, &fixture.session_id, true, json!({})).await?;

        submit_input(
            &fixture.service,
            &child,
            &child_id,
            30,
            "forked-input",
            "What word did I ask you to remember?",
            &fixture.sink,
        )
        .await?;
        settle_exchanges(&child, &child_id, 1).await?;

        assert_eq!(
            child.broker.lock().await.provider_fork_state(),
            crate::session::ProviderForkState::Ready
        );
        let source_checkpoints = fixture.native_checkpoints(&fixture.session_id).await?;
        let child_checkpoints = fixture.native_checkpoints(&child_id).await?;
        assert_eq!(child_checkpoints.len(), 2);
        assert_eq!(child_checkpoints[0], source_checkpoints[0]);
        Ok(())
    }
    .await;
    fixture.finish(scenario).await
}

/// A source that starts a turn after the fork selected its live conversation rejects that copy.
/// The fork task then reads the recorded checkpoint instead of failing the child.
#[tokio::test]
async fn fork_reads_the_checkpoint_when_the_live_conversation_is_executing() -> Result<()> {
    let fixture = RunningSourceFixture::start().await?;
    let scenario = async {
        let registry = fixture.service.registry().await?;
        let (child, child_id) =
            interrupted_fork(&registry, &fixture.session_id, true, json!({})).await?;

        fixture
            .fork_from_live_conversation(&child, &child_id)
            .await?;

        assert_eq!(
            fixture.native_checkpoints(&child_id).await?,
            fixture.native_checkpoints(&fixture.session_id).await?
        );
        assert!(
            !registry
                .provider_fork_by_id
                .read()
                .await
                .contains_key(&child_id)
        );
        Ok(())
    }
    .await;
    fixture.finish(scenario).await
}

/// Cancelling a source after a fork was taken from its running turn stops that turn cleanly.
///
/// The fork first asks for the live conversation, which the provider refuses because the source
/// is executing, and then reads the settled checkpoint. Neither attempt may leave the source's
/// provider conversation in a state the stop cannot collect: the cancel succeeds, and the
/// source's next input runs on the same conversation.
#[tokio::test]
async fn cancelling_a_forked_source_stops_its_turn_cleanly() -> Result<()> {
    let fixture = RunningSourceFixture::start().await?;
    let scenario = async {
        let registry = fixture.service.registry().await?;
        let source_id = fixture.session_id.clone();
        let (child, child_id) = interrupted_fork(&registry, &source_id, true, json!({})).await?;
        fixture
            .fork_from_live_conversation(&child, &child_id)
            .await?;
        let provider_session_id = fixture
            .controller
            .broker
            .lock()
            .await
            .snapshot()?
            .session
            .provider_session_id;

        fixture
            .service
            .dispatch(
                Some(source_id.clone()),
                Request {
                    id: 40,
                    method: "session.active.turn.cancel".into(),
                    params: json!({}),
                },
                &fixture.sink,
            )
            .await?;
        let cancelled = fixture.response(40).await;
        anyhow::ensure!(
            cancelled.get("error").is_none(),
            "cancel failed: {cancelled}"
        );
        settle_exchanges(&fixture.controller, &source_id, 2).await?;
        let store = crate::storage::SqliteStore::open(&fixture.controller.data_root)?;
        assert_eq!(
            store.list_exchange(&source_id)?[1].state(),
            crate::exchange::ExchangeState::Cancelled
        );

        submit_input(
            &fixture.service,
            &fixture.controller,
            &source_id,
            41,
            "after-cancel",
            "Continue after the cancel",
            &fixture.sink,
        )
        .await?;
        settle_exchanges(&fixture.controller, &source_id, 3).await?;
        assert_eq!(
            store.list_exchange(&source_id)?[2].state(),
            crate::exchange::ExchangeState::Complete
        );
        assert_eq!(
            fixture
                .controller
                .broker
                .lock()
                .await
                .snapshot()?
                .session
                .provider_session_id,
            provider_session_id,
            "the stop kept the source's provider conversation"
        );
        Ok(())
    }
    .await;
    fixture.finish(scenario).await
}

/// An aside reads its origin's running exchange and queues a labeled message that the origin runs
/// after its current turn.
///
/// The mock provider rejects a tool its turn was not offered, so both calls succeeding also proves
/// that an aside's turn offers the session-history tools and `origin_message`.
#[tokio::test]
async fn aside_inspects_and_messages_its_running_origin() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestInputAcceptance, TestPromptScript, TestPromptStep, TestPromptTerminal,
    };
    let fixture = RunningSourceFixture::start().await?;
    let scenario = async {
        let origin_id = fixture.session_id.clone();

        {
            fixture.release(&origin_id, &fixture.hold_id).await?;
            settle_exchanges(&fixture.controller, &origin_id, 2).await?;
        }
        let (aside, aside_id) = fixture
            .fork_with(json!({"session_id": origin_id, "aside": true}))
            .await?;
        assert_eq!(
            aside
                .broker
                .lock()
                .await
                .snapshot()?
                .session
                .aside
                .map(|origin| origin.session_id),
            Some(origin_id.clone())
        );

        let (hold, running_index) = {
            (
                fixture
                    .hold_turn(
                        &fixture.controller,
                        &origin_id,
                        30,
                        "Keep working on the task",
                    )
                    .await?,
                2,
            )
        };
        let store = crate::storage::SqliteStore::open(&aside.data_root)?;
        let running_exchange_id = store.list_exchange(&origin_id)?[running_index].id.clone();
        fixture
            .script
            .dispatch(
                &aside_id,
                MockResponseCommand::Script {
                    script: TestPromptScript {
                        acceptance: TestInputAcceptance::BeforeResponse,
                        steps: vec![
                            TestPromptStep::ToolCall {
                                name: "harness_session_exchange".into(),
                                arguments: json!({
                                    "session_id": origin_id,
                                    "exchange_id": running_exchange_id,
                                }),
                            },
                            TestPromptStep::ToolCall {
                                name: "origin_message".into(),
                                arguments: json!({"message": "Use the settled cache key."}),
                            },
                        ],
                        terminal: TestPromptTerminal::Completed,
                    },
                },
            )
            .await?;
        submit_input(
            &fixture.service,
            &aside,
            &aside_id,
            31,
            "report-back",
            "Tell the origin what you found",
            &fixture.sink,
        )
        .await?;
        settle_exchanges(&aside, &aside_id, 1).await?;
        let aside_exchange = store.list_exchange(&aside_id)?.remove(0);
        let tools = aside_exchange
            .turn
            .iter()
            .flat_map(|turn| aside_exchange.tools_for_turn(turn.id()))
            .map(|tool| (tool.title.clone(), tool.failed))
            .collect::<Vec<_>>();
        assert_eq!(
            tools,
            [
                ("harness_session_exchange".to_owned(), false),
                ("origin_message".to_owned(), false)
            ]
        );

        // The origin is still inside its held turn, so the message waits behind that turn.
        let inputs = fixture
            .controller
            .coordinator
            .submissions
            .snapshot()?
            .messages;
        let [running, queued] = inputs.as_slice() else {
            anyhow::bail!("the origin holds its running input and the aside's message: {inputs:?}");
        };
        assert_eq!(running.text, "Keep working on the task");
        assert!(
            queued.text.starts_with("Message from aside session")
                && queued.text.contains(&aside_id)
                && queued.text.ends_with("Use the settled cache key."),
            "{}",
            queued.text
        );
        assert_eq!(queued.intent, crate::input::InputIntent::Queue);
        // The origin's model receives the aside's words as a `<session_message>` naming the aside,
        // never as its own user's text; the queue shows only the label.
        let Some(forge_provider_api::forge::TurnKind::SessionMessage { message }) = queued
            .turn()
            .map(forge_provider_api::forge::TurnInput::kind)
        else {
            anyhow::bail!("the aside's message is not a typed session message: {queued:?}");
        };
        assert_eq!(message.from_session_id, aside_id);
        assert_eq!(message.text, "Use the settled cache key.");
        assert_eq!(
            queued
                .turn()
                .and_then(forge_provider_api::forge::TurnInput::user_input),
            None
        );

        fixture.release(&origin_id, &hold).await?;
        let message_index = running_index + 1;
        settle_exchanges(&fixture.controller, &origin_id, message_index + 1).await?;
        assert!(
            store.list_exchange(&origin_id)?[message_index]
                .prompt
                .ends_with("Use the settled cache key.")
        );
        Ok(())
    }
    .await;
    fixture.finish(scenario).await
}

/// Verify an aside and a subsequent user steer both reach the held invocation.
#[tokio::test]
async fn aside_steers_its_running_origin() -> Result<()> {
    use crate::provider::mock_response::MockResponseCommand;
    use forge_provider_api::testing::{
        TestInputAcceptance, TestPromptScript, TestPromptStep, TestPromptTerminal,
    };
    let fixture = RunningSourceFixture::start().await?;
    let scenario = async {
        let origin = &fixture.session_id;
        let (aside, aside_id) = fixture
            .fork_with(json!({"session_id": origin, "aside": true}))
            .await?;
        fixture
            .script
            .dispatch(
                &aside_id,
                MockResponseCommand::Script {
                    script: TestPromptScript {
                        acceptance: TestInputAcceptance::BeforeResponse,
                        steps: vec![TestPromptStep::ToolCall {
                            name: "origin_message".into(),
                            arguments: json!({"message": "Check the cache.", "delivery": "steer"}),
                        }],
                        terminal: TestPromptTerminal::Completed,
                    },
                },
            )
            .await?;
        submit_input(
            &fixture.service,
            &aside,
            &aside_id,
            31,
            "report-back",
            "Steer the origin",
            &fixture.sink,
        )
        .await?;
        settle_exchanges(&aside, &aside_id, 1).await?;
        submit_input(
            &fixture.service,
            &fixture.controller,
            origin,
            32,
            "next-steer",
            "Check the index.",
            &fixture.sink,
        )
        .await?;

        // Releasing early would let a deferred message arrive through a new turn.
        let history = crate::storage::test::raw_connection(&fixture.controller.data_root)?;
        let accepted = tokio::time::timeout(Duration::from_secs(2), async {
            loop {
                let count: usize = history.query_row(
                    "SELECT count(*) FROM steer WHERE session_id = ?1",
                    [origin],
                    |row| row.get(0),
                )?;
                if count == 2 {
                    return Ok::<_, anyhow::Error>(());
                }
                tokio::task::yield_now().await;
            }
        })
        .await;
        fixture.release(origin, &fixture.hold_id).await?;
        accepted.context("the held turn did not accept both steers")??;
        settle_exchanges(&fixture.controller, origin, 2).await?;
        let store = crate::storage::SqliteStore::open(&fixture.controller.data_root)?;
        let exchanges = store.list_exchange(origin)?;
        assert_eq!(exchanges[1].turn.len(), 1);
        Ok(())
    }
    .await;
    fixture.finish(scenario).await
}

/// A fork of an aside keeps the aside's origin, and an ordinary fork names none.
///
/// The aside has run no turn, so forking it opens its provider binding only as a fork source and
/// no owner ever reads that binding's events. The host must still close the binding at shutdown,
/// which `finish` verifies.
#[tokio::test]
async fn fork_of_an_unused_aside_keeps_its_origin_and_closes_cleanly() -> Result<()> {
    let fixture = RunningSourceFixture::start().await?;
    let scenario = async {
        let origin_id = fixture.session_id.clone();
        {
            fixture.release(&origin_id, &fixture.hold_id).await?;
            settle_exchanges(&fixture.controller, &origin_id, 2).await?;
        }
        let (plain, _) = fixture.fork().await?;
        assert_eq!(plain.broker.lock().await.snapshot()?.session.aside, None);

        let (_, aside_id) = fixture
            .fork_with(json!({"session_id": origin_id, "aside": true}))
            .await?;
        let (nested, gate) = super::super::start_session_fork(
            fixture.service.registry().await?,
            aside_id.clone(),
            json!({"session_id": aside_id}),
            None,
            crate::broker::ForkTarget::Conversation,
            &fixture.sink,
        )
        .await?;
        gate.wait().await?;
        assert_eq!(
            fixture
                .native_checkpoints(nested.observer.session_id())
                .await?,
            fixture.native_checkpoints(&aside_id).await?,
        );
        assert_eq!(
            nested
                .broker
                .lock()
                .await
                .snapshot()?
                .session
                .aside
                .map(|origin| origin.session_id),
            Some(origin_id)
        );
        Ok(())
    }
    .await;
    fixture.finish(scenario).await
}

/// A provider writes a conversation when its first turn runs, so a session that ran no turn has
/// none to copy: the Claude CLI and the Codex app-server both reject a native fork of one. The
/// fork of such a session, and the fork of that fork, therefore open fresh provider history
/// without asking the provider for a copy, and run input.
#[tokio::test]
async fn fork_of_a_session_that_ran_no_turn_opens_fresh_provider_history() -> Result<()> {
    let root = tempfile::tempdir()?;
    crate::checks::configure_fixture(root.path());
    let service = super::bootstrap::service();
    service.open_session(1, initialize(&root, "mock")).await?;
    let registry = service.registry().await?;
    let session_id = registry.initial_session_id().to_owned();
    let controller = registry.resolve(&session_id).await?;
    let (sink, mut output) = forge_protocol::outbound::channel();
    let reader = tokio::spawn(async move { while let Ok(Some(_)) = output.recv().await {} });
    controller.start_provider(&sink).await;
    controller.attach_input(&sink).await?;
    let scenario = async {
        let mut source_id = session_id.clone();
        let mut forks = Vec::new();
        for _ in 0..2 {
            let (fork, gate) = super::super::start_session_fork(
                registry.clone(),
                source_id.clone(),
                json!({"session_id": source_id}),
                None,
                crate::broker::ForkTarget::Conversation,
                &sink,
            )
            .await?;
            gate.wait().await?;
            let session = fork.broker.lock().await.snapshot()?.session;
            assert_eq!(
                session.provider_fork_state,
                crate::session::ProviderForkState::Ready
            );
            assert_child_connected(&fork).await?;
            assert!(
                crate::storage::SqliteStore::read_only(&fork.data_root)?
                    .list_exchange(&session.id)?
                    .is_empty()
            );
            source_id = session.id;
            forks.push(fork);
        }
        let nested = forks.last().context("the nested fork exists")?;
        submit_input(
            &service,
            nested,
            &source_id,
            30,
            "forked-input",
            "Start the forked work",
            &sink,
        )
        .await?;
        settle_exchanges(nested, &source_id, 1).await?;
        Ok::<(), anyhow::Error>(())
    }
    .await;
    let shutdown = service.shutdown(Duration::from_secs(5)).await;
    reader.abort();
    scenario?;
    shutdown
}

/// Read the phase of a session's status entry.
async fn status_phase(
    controller: &SessionController,
) -> Result<crate::session::state_machine::SessionPhase> {
    controller
        .broker
        .lock()
        .await
        .snapshot()?
        .timeline
        .into_iter()
        .find_map(|entry| match entry {
            crate::timeline::TimelineEntry::Status { status, .. } => Some(status),
            _ => None,
        })
        .context("the session has no status entry")
}

/// A fork whose provider copy is still being prepared says so in its status, so a prompt sent
/// meanwhile, which waits on that copy, never sits under an empty status; the row leaves when the
/// attempt ends.
#[tokio::test]
async fn a_preparing_fork_names_its_preparation_in_the_status() -> Result<()> {
    use crate::session::state_machine::SessionPhase;
    let fixture = RunningSourceFixture::start().await?;
    let scenario = async {
        let registry = fixture.service.registry().await?;
        let (child, _child_id) =
            interrupted_fork(&registry, &fixture.session_id, true, json!({})).await?;
        assert_eq!(status_phase(&child).await?, SessionPhase::Idle);

        let reopened = {
            let mut broker = child.broker.lock().await;
            broker
                .retry_provider_fork()?
                .context("a failed fork has a next attempt")?;
            broker.provider_fork_status_events()?
        };
        assert_eq!(status_phase(&child).await?, SessionPhase::PreparingFork);
        assert!(
            reopened
                .iter()
                .any(|event| event.event == "document_changed"),
            "the editor is not told to redraw the preparing status"
        );

        let ended = {
            let mut broker = child.broker.lock().await;
            broker.complete_provider_fork(Err("native fork failed".into()))?;
            broker.provider_fork_status_events()?
        };
        assert_eq!(status_phase(&child).await?, SessionPhase::Idle);
        assert!(
            ended.iter().any(|event| event.event == "document_changed"),
            "the editor is not told to remove the preparing status"
        );
        Ok(())
    }
    .await;
    fixture.finish(scenario).await
}
