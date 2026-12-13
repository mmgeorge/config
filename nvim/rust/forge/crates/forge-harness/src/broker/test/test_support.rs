use super::super::{
    Exchange, HarnessBroker, InitializeRequest, ProviderEvent, ProviderLaunch, SessionEvent,
};
use super::FixedClock;
use anyhow::{Context, Result};
use std::path::Path;
use std::sync::Arc;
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

pub(crate) use forge_test_support::git_repository;

/// Open a mock-backed owner with a fixed clock, deterministic profiles and no check commands.
pub(in crate::broker) fn fixture_broker(repository: &Path, data_root: &Path) -> HarnessBroker {
    crate::checks::configure_fixture(repository);
    let definitions = repository.join(".rulesync/subagents");
    std::fs::create_dir_all(&definitions).unwrap();
    for (name, access) in [("write-required", "write"), ("code-explorer", "read")] {
        std::fs::write(
            definitions.join(format!("{name}.md")),
            format!("---\nname: {name}\nforge:\n  write_access: {access}\n---\nComplete the fixture task.\n"),
        ).unwrap();
    }
    HarnessBroker::initialize_with_clock(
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
    .unwrap()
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
