use super::super::{
    Exchange, HarnessBroker, InitializeRequest, ProviderEvent, ProviderLaunch, SessionEvent,
};
use super::{FixedClock, PlanFixtureBehavior, git, plan_fixture_provider};
use anyhow::{Context, Result};
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::sync::atomic::Ordering;
use tokio::sync::Notify;

/// Control native preparation and rejection barriers without timing-dependent assertions.
pub(super) struct PreparationProbe {
    pub(super) started: Notify,
    pub(super) release: Notify,
    pub(super) fail: bool,
}

/// Create normalized completed message observations for a supplied turn.
pub(super) fn completed_message(
    turn: &crate::provider::TurnAddress,
    id: impl Into<String>,
    role: crate::provider::TestMessageContent,
    text: impl Into<String>,
) -> Vec<ProviderEvent> {
    crate::provider::test_support::message(
        turn,
        format!("{}:{}", turn.turn_id.as_str(), id.into()),
        Some(role),
        text,
    )
}

/// Create native input with independently controlled checkpoint, execution, and cleanup barriers.
#[expect(
    clippy::too_many_arguments,
    reason = "The fixture accepts independent preparation, native start, tool, and cleanup probes."
)]
pub(super) fn checkpoint_fixture(
    broker: &HarnessBroker,
    workspace: PathBuf,
    preparation: Option<Arc<PreparationProbe>>,
    started: Arc<tokio::sync::Notify>,
    tool_ran: Arc<std::sync::atomic::AtomicBool>,
    active: Arc<std::sync::atomic::AtomicUsize>,
    native_rejection: Option<Arc<PreparationProbe>>,
    cleanup_error: bool,
) -> Arc<crate::provider::Provider> {
    struct ActiveProbe(Arc<std::sync::atomic::AtomicUsize>);
    impl Drop for ActiveProbe {
        fn drop(&mut self) {
            self.0.fetch_sub(1, Ordering::SeqCst);
        }
    }
    let descriptor = crate::provider::ProviderDescriptor {
        kind: forge_provider_fixtures::catalog()
            .nonselectable_id()
            .expect("registry supplies a nonselectable fixture identity"),
        label: "Normalized checkpoint fixture".into(),
        capability: crate::provider::test_support::fixture_capability(),
    };
    let fixture = crate::provider::test_support::EventFixtureProvider::new(descriptor.clone(), {
        let started = started.clone();
        let tool_ran = tool_ran.clone();
        let active = active.clone();
        move |request, _writer, start, _cancelled| {
            let started = started.clone();
            let tool_ran = tool_ran.clone();
            let active = active.clone();
            let workspace = workspace.clone();
            async move {
                active.fetch_add(1, Ordering::SeqCst);
                let _active = ActiveProbe(active);
                start.observed(0).await?;
                started.notify_one();
                if let Err(error) = request.turn_control.before_send(&request.scope).await {
                    if matches!(error, crate::provider::ProviderError::Cancelled) {
                        return Ok(forge_provider_api::TurnResult::new(
                            forge_provider_api::turn::TurnOutcome::Interrupted,
                            1,
                            None,
                            vec![forge_provider_api::CoveredInput::new(
                                request.submission_id,
                                request.attempt_id,
                            )],
                            Vec::new(),
                            Some(
                                forge_provider_api::CheckpointId::new("fixture-native-boundary")
                                    .unwrap(),
                            ),
                        )
                        .expect("fixture has one admitted input and no conflicting accounting"));
                    }
                    return Err(error);
                }
                tool_ran.store(true, Ordering::SeqCst);
                std::fs::write(workspace.join("seed.txt"), "tool changed workspace\n").map_err(
                    |_| {
                        crate::provider::ProviderError::failure(
                            forge_provider_api::ProviderOperation::TurnStart,
                            forge_provider_api::ProviderFailureKind::Unknown,
                        )
                    },
                )?;
                Ok(forge_provider_api::TurnResult::new(
                    forge_provider_api::turn::TurnOutcome::Completed {
                        stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
                    },
                    2,
                    None,
                    vec![forge_provider_api::CoveredInput::new(
                        request.submission_id,
                        request.attempt_id,
                    )],
                    Vec::new(),
                    None,
                )
                .expect("fixture has one admitted input and no conflicting accounting"))
            }
        }
    });
    let fixture = fixture.with_pre_dispatch(move |_request| {
        let preparation = preparation.clone();
        let native_rejection = native_rejection.clone();
        async move {
            let (probe, kind) = match (preparation, native_rejection) {
                (Some(probe), _) => (
                    Some(probe),
                    Some(forge_provider_api::ProviderFailureKind::Runtime),
                ),
                (_, Some(probe)) => (
                    Some(probe),
                    Some(forge_provider_api::ProviderFailureKind::Rejected),
                ),
                _ => (None, None),
            };
            if let (Some(probe), Some(kind)) = (probe, kind) {
                probe.started.notify_one();
                probe.release.notified().await;
                if probe.fail || kind == forge_provider_api::ProviderFailureKind::Rejected {
                    return Err(crate::provider::ProviderError::failure(
                        forge_provider_api::ProviderOperation::TurnStart,
                        kind,
                    ));
                }
            }
            Ok(())
        }
    });
    let fixture = if cleanup_error {
        fixture.with_cleanup(|_| async {
            Err(crate::provider::ProviderError::failure(
                forge_provider_api::ProviderOperation::TurnInterrupt,
                forge_provider_api::ProviderFailureKind::Transport,
            ))
        })
    } else {
        fixture
    };
    super::workflow_fixture_bridge(broker, fixture)
}

/// Drain managed child commands through the coordinator completion notification.
pub(super) async fn settle_managed_children(
    broker: &mut HarnessBroker,
) -> Result<Vec<SessionEvent>> {
    let mut revision = broker.agent_coordinator.subscribe();
    let mut event = Vec::new();
    async {
        loop {
            while broker.drain_next_agent_command(None, &mut event).await {}
            if broker.agent_coordinator.active_count() == 0 {
                return Ok::<_, anyhow::Error>(());
            }
            revision.changed().await.context("child lane closed")?;
        }
    }
    .await?;
    Ok(event)
}

/// Create a plain workspace directory holding the seed file. The broker opens a non-Git workspace
/// without checkpoints, so tests that do not exercise checkpoints, rollback, or workspace changes
/// avoid every Git process launch.
pub(in crate::broker) fn repository() -> tempfile::TempDir {
    let temporary = tempfile::tempdir().unwrap();
    std::fs::write(
        temporary.path().join("seed.txt"),
        "seed
",
    )
    .unwrap();
    temporary
}

/// Create a committed Git repository with deterministic fixture identity and line endings, for
/// tests that exercise checkpoints, rollback, or workspace changes. Under nextest the
/// `fixture-root` setup script builds this repository once per run and exports its path, so each
/// test copies it instead of launching Git. Other runners build it directly.
pub(crate) fn git_repository() -> tempfile::TempDir {
    let temporary = tempfile::tempdir().unwrap();
    if let Some(template) = std::env::var_os("FORGE_TEST_GIT_TEMPLATE") {
        copy_directory_tree(Path::new(&template), temporary.path());
        return temporary;
    }
    git(temporary.path(), &["init", "-q"]);
    // Appending the fixture identity directly avoids three `git config` process launches.
    let config_path = temporary.path().join(".git").join("config");
    let mut config = std::fs::read_to_string(&config_path).unwrap();
    config.push_str(
        "[core]
	autocrlf = false
	fsmonitor = false
[user]
	email = harness@example.invalid
	name = Harness Test
",
    );
    std::fs::write(&config_path, config).unwrap();
    std::fs::write(
        temporary.path().join("seed.txt"),
        "seed
",
    )
    .unwrap();
    git(temporary.path(), &["add", "."]);
    git(temporary.path(), &["commit", "-qm", "seed"]);
    temporary
}

/// Copy every file and directory below `source` into the existing `destination`.
fn copy_directory_tree(source: &Path, destination: &Path) {
    for entry in std::fs::read_dir(source).unwrap() {
        let entry = entry.unwrap();
        let target = destination.join(entry.file_name());
        if entry.file_type().unwrap().is_dir() {
            std::fs::create_dir(&target).unwrap();
            copy_directory_tree(&entry.path(), &target);
        } else {
            std::fs::copy(entry.path(), &target).unwrap();
        }
    }
}

/// Submit through the session owner and wait for its exchange, including deliverables, to settle.
pub(super) async fn settle_fixture_prompt(broker: HarnessBroker, text: &str) -> Result<()> {
    use crate::input::{
        InputAction, InputDraft, InputIntent, InputMessage, InputOperation, InputPurpose,
    };

    let session_id = broker.observer().session_id().to_owned();
    let data_root = broker.data_root().to_owned();
    let (sink, mut output) = forge_protocol::outbound::channel();
    let owner = crate::service::tests::InputOwner::start(broker, &sink).await?;
    let drain =
        tokio::spawn(
            async move { while output.recv().await.is_ok_and(|message| message.is_some()) {} },
        );
    owner.submit(InputOperation {
        id: "fixture-submit".into(),
        control_revision: 0,
        after_control: None,
        action: InputAction::Submit {
            message: Box::new(InputMessage::queued(InputDraft {
                id: "fixture-prompt".into(),
                purpose: InputPurpose::User,
                text: text.into(),
                attachments: Vec::new(),
                config: None,
                intent: InputIntent::Auto,
            })),
        },
    })?;
    let history = crate::storage::SqliteStore::read_only(&data_root)?;
    loop {
        if history
            .list_exchange(&session_id)?
            .first()
            .is_some_and(|exchange| exchange.is_finished())
        {
            break;
        }
        tokio::task::yield_now().await;
    }
    let result = owner.finish().await;
    drain.abort();
    result
}

/// Create a persisted broker with normalized planning and question behavior.
pub(in crate::broker) fn planning_question_broker(
    repository: &Path,
    data_root: &Path,
    structured: bool,
) -> HarnessBroker {
    crate::checks::configure_fixture(repository);
    let definitions = repository.join(".rulesync/subagents");
    std::fs::create_dir_all(&definitions).unwrap();
    for (name, access) in [("write-required", "write"), ("code-explorer", "read")] {
        std::fs::write(
            definitions.join(format!("{name}.md")),
            format!("---\nname: {name}\nforge:\n  write_access: {access}\n---\nComplete the fixture task.\n"),
        ).unwrap();
    }
    let mut broker = HarnessBroker::initialize_with_clock(
        forge_provider_fixtures::catalog(),
        InitializeRequest {
            background: false,
            provider_launch_by_provider: Default::default(),
            config_dir: None,
            data_root: data_root.to_string_lossy().into_owned(),
            permission_file: None,
            workspace: repository.to_string_lossy().into_owned(),
            client_id: "planning-question-client".into(),
            provider: ProviderLaunch {
                kind: forge_provider_fixtures::catalog()
                    .nonselectable_id()
                    .expect("registry supplies a nonselectable fixture identity"),
                command: vec!["mock".into()],
            },
            model: "mock-model".into(),
            effort: "low".into(),
            session_id: None,
            new_session_name: None,
            goal_max_turns: 20,
        },
        Box::new(FixedClock(100)),
    )
    .unwrap();
    broker.provider = plan_fixture_provider(&broker, PlanFixtureBehavior::Questions { structured });
    broker
}

/// Save the record a stopped host leaves behind: a primary exchange over a freshly captured
/// workspace baseline whose provider turn never finished.
pub(crate) async fn save_host_interrupted_exchange(
    broker: &mut HarnessBroker,
    id: &str,
) -> Exchange {
    let mut baseline = broker
        .checkpoint
        .as_ref()
        .expect("the fixture workspace is a Git repository")
        .capture(
            &broker.store.objects,
            &broker.repositories,
            &broker.session.id,
            1,
        )
        .await
        .unwrap();
    let mut exchange = super::completed_interaction(id, &broker.session.id, Vec::new());
    exchange.phase = crate::exchange::ExchangePhase::Running;
    exchange.resume(50).unwrap();
    {
        use forge_provider_api::{ProviderEvent, TurnEvent, turn::TurnStarted};

        broker
            .store
            .save_allocated_exchange_opening(&mut exchange, None, None)
            .unwrap();
        let check_owner = format!("{id}:check");
        baseline.id = broker.store.checkpoint_identity(&baseline).unwrap();
        exchange.checkpoint_before = Some(
            broker
                .store
                .save_initial_checkpoint(&baseline, &exchange, &check_owner)
                .unwrap(),
        );
        broker.resident_workspace_baseline = Some(std::sync::Arc::new(baseline));
        exchange.check_owner = Some(check_owner);
        let address =
            crate::storage::test::allocate_fixture_turn(&broker.store, &exchange, 50).unwrap();
        let start = crate::exchange::fixture::start(
            &mut exchange,
            &address.scope.clone().into(),
            &ProviderEvent::Turn {
                thread_id: address.thread_id,
                turn_id: address.turn_id,
                event: TurnEvent::Started(TurnStarted::new(60)),
            },
        )
        .unwrap()
        .unwrap();
        assert!(
            broker
                .store
                .save_native_turn_start(&exchange, &start, &[])
                .unwrap()
        );
    }
    exchange
}

/// Commit one child admission and its durable parent reference.
pub(super) fn admit_child_fixture(
    broker: &mut HarnessBroker,
    name: &str,
) -> Result<crate::agent::AgentWork> {
    let mut parent = Exchange::agent_admission(
        &broker.session.id,
        broker.store.next_exchange_ordinal(&broker.session.id)?,
        "Admission".into(),
        100,
    );
    let spawn = crate::agent::SpawnAgentRequest {
        profile: Some(name.into()),
        access: None,
        text: "Inspect".into(),
    };
    let request = crate::agent::AgentRequest {
        selection: None,
        operation_id: name.into(),
        source: crate::agent::AgentSource::User,
        operation: crate::agent::AgentOperation::Spawn(spawn.clone()),
    };
    let selection = crate::agent::AgentSelection {
        builtin: None,
        forked: false,
        profile: "worker".into(),
        instructions: String::new(),
        provider: forge_provider_fixtures::catalog()
            .nonselectable_id()
            .expect("registry supplies a nonselectable fixture identity"),
        model: "mock".into(),
        reasoning_effort: "low".into(),
        context_window: None,
        service_tier: Default::default(),
        access: broker.session.access.clone(),
        approval_mode: broker.session.approval_mode,
    };
    let admission = broker.agent_coordinator.reserve_spawn(
        &request,
        &spawn,
        crate::agent::PreparedAgentSpawn::fresh(selection),
        &parent.id,
        100,
    )?;
    let admission = match broker.commit_agent_reservation(
        &mut parent,
        admission,
        crate::storage::SqliteStore::admit_manual_agent_task,
    )? {
        crate::agent::AgentCommit::Admitted(work) => work,
        crate::agent::AgentCommit::Existing(_) => anyhow::bail!("fixture reused a child admission"),
    };
    broker.agent_registry.insert(admission.agent.clone());
    Ok(admission)
}

/// Address the fixture invocation to the child's provider owner.
pub(super) fn child_address(
    broker: &HarnessBroker,
    owner: &crate::provider::ThreadOwner,
    task_id: &str,
) -> crate::provider::TurnAddress {
    let reader = crate::storage::test::raw_connection(&broker.data_root)
        .expect("open child fixture history");
    let turn_id: i64 = reader
        .query_row(
            "SELECT COALESCE(
            (SELECT id FROM turn WHERE exchange_id = ?1 ORDER BY id DESC LIMIT 1),
            (SELECT seq + 1 FROM sqlite_sequence WHERE name = 'turn'),
            1
         )",
            [task_id],
            |row| row.get(0),
        )
        .expect("resolve child fixture turn");
    crate::provider::test_support::address(&crate::provider::InvocationScope {
        thread_id: broker.managed_execution_owner(owner).thread_id(),
        exchange_id: task_id.into(),
        turn_id: forge_provider_api::TurnId::new(turn_id.to_string()).unwrap(),
    })
}

/// Create a child turn observation for the shared fixture address.
pub(super) fn child_event(
    address: &crate::provider::TurnAddress,
    update: crate::provider::TurnEvent,
) -> ProviderEvent {
    ProviderEvent::Turn {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        event: update,
    }
}

/// Collect a native child outcome through the shared runner for reducer fixtures.
pub(super) fn child_completed(
    address: &crate::provider::TurnAddress,
    outcome: forge_provider_api::turn::TurnOutcome,
    completed_at_ms: i64,
) -> ProviderEvent {
    let result = forge_provider_api::TurnResult::new(
        outcome,
        completed_at_ms,
        None,
        Vec::new(),
        Vec::new(),
        None,
    )
    .expect("fixture has no conflicting input or accounting records");
    let completed = crate::provider::test_support::completed_turn(address.scope.clone(), result)
        .expect("deterministic fixture native resources collect successfully");
    child_event(address, crate::provider::TurnEvent::Completed(completed))
}

impl HarnessBroker {
    /// Retain the indexed assignment and dispatch before fixtures send native observations.
    pub(super) async fn prepare_child_fixture(
        &mut self,
        owner: &crate::provider::ThreadOwner,
        scope: &crate::provider::InvocationScope,
    ) -> Result<()> {
        use crate::provider::{ProviderInput, ScopeOwner};

        let agent_id = owner.agent_id().as_str();
        let task_id = scope.exchange_id.as_str();
        let mut task = self
            .agent_coordinator
            .task(task_id)
            .context("fixture task was not admitted")?;
        if task.completed_at_ms.is_some()
            || self.child_exchange_runtime_by_agent.contains_key(agent_id)
        {
            return Ok(());
        }
        anyhow::ensure!(
            task.agent_id == agent_id && scope.owner() == self.managed_execution_owner(owner),
            "fixture turn belongs to another assignment",
        );
        let mut agent = self.agent_coordinator.resolve(agent_id)?;
        let provider = agent
            .selection
            .as_ref()
            .context("fixture child has no provider")?
            .provider
            .clone();
        let child = self
            .store
            .acquire_session_lease(agent_id, &self.client_id)?;
        let mut input = forge_provider_api::forge::AgentTask {
            sent_at_ms: Some(task.created_at_ms),
            builtin_prompt: None,
            task_id: task.id.clone(),
            from: forge_provider_api::forge::ROOT_AGENT_PATH.into(),
            text: task.message.clone(),
            messages: Vec::new(),
        };
        let mut attached = Vec::new();
        for message in agent
            .inbox
            .iter_mut()
            .filter(|message| message.delivery == crate::agent::MessageDelivery::Queued)
        {
            input.messages.push(message.provider_message());
            message.delivery = crate::agent::MessageDelivery::Attached;
            message.attached_task_id = Some(task.id.clone());
            attached.push(crate::agent::AgentMessage::pending_id(
                &agent.id,
                &message.id,
            ));
        }
        let mut request = self.provider_request(
            ProviderInput::kind(forge_provider_api::forge::TurnKind::AgentTask { task: input }),
            self.child_access_mode()?,
        )?;
        request.harness_session_id = child.id;
        request.execution_owner = Some(scope.owner());
        request.workspace = child.workspace;
        request.model = child.model;
        request.effort = child.effort;
        request.context_window = child.context_window;
        request.service_tier = child.service_tier;
        request.provider_session_id = child
            .provider_session_id
            .map(TryInto::try_into)
            .transpose()?;
        request.pending_message_ids = attached.clone();
        request.submission = Some(self.submission_store.prepare(&request, provider.clone())?);
        let now = self.clock.now_ms();

        agent.updated_at_ms = now;
        self.store.start_managed_task(&agent, task_id)?;
        let allocated = self.store.admit_provider_scope(
            &request,
            provider.as_str(),
            scope.exchange_id.clone(),
            None,
            now,
        )?;
        assert_eq!(allocated, *scope);
        let mut exchange = self
            .store
            .load_exchange(task_id)?
            .context("fixture child exchange was not started")?;
        exchange.resume(now)?;
        self.child_exchange_runtime_by_agent.insert(
            agent.id.clone(),
            super::super::ChildExchangeRuntime {
                identity_source: None,
                exchange,
                pending: crate::storage::writer::HistoryWriter::for_root(&self.data_root)?
                    .attach_pending(&agent.id, Arc::new(tokio::sync::Notify::new()))?,
                pending_offer: Some((scope.clone(), attached.into())),
                background_settled: None,
            },
        );
        task.state = crate::exchange::ExchangeState::Running;
        self.agent_registry.insert(agent.clone());
        self.agent_coordinator.retain(agent, task)?;
        Ok(())
    }

    /// Bind normalized fixture content to the admitted child before applying its observations.
    pub(super) async fn observe_child_fixture(
        &mut self,
        owner: crate::provider::ThreadOwner,
        task_id: &str,
        batch: impl Into<crate::provider::test_support::FixtureBatch>,
        event: &mut Vec<SessionEvent>,
    ) -> Result<()> {
        use crate::provider::session_execution::OwnerObservation;
        use crate::provider::test_support::FixtureBatch;
        let scope = child_address(self, &owner, task_id).scope;
        let updates = match batch.into() {
            FixtureBatch::Event(event) => {
                vec![crate::provider::session_execution::OwnerObservation::Event(
                    crate::provider::test_support::native_event(scope.clone(), *event),
                )]
            }
            FixtureBatch::Sequence(events) => events
                .into_iter()
                .map(|event| {
                    crate::provider::session_execution::OwnerObservation::Event(
                        crate::provider::test_support::native_event(scope.clone(), event),
                    )
                })
                .collect(),
            FixtureBatch::Observation(event) => vec![*event],
            FixtureBatch::Observations(events) => events,
        };
        for update in updates {
            if let OwnerObservation::Event(crate::provider::HarnessEvent::Native {
                scope: event_scope,
                event,
                ..
            }) = &update
                && event_scope.invocation() == Some(&scope)
                && matches!(event.as_ref(), ProviderEvent::Turn {
                    thread_id, turn_id, event: crate::provider::TurnEvent::Started(_),
                } if *thread_id == scope.thread_id && *turn_id == scope.turn_id)
            {
                self.prepare_child_fixture(&owner, &scope).await?;
            }
            self.observe_managed_agent(owner.clone(), task_id, None, update, event)
                .await?;
        }
        Ok(())
    }
}
