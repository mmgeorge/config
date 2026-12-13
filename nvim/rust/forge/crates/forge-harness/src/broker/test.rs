use super::*;

mod admission;
mod agent;
mod input;
mod test_support;

pub(crate) use test_support::git_repository;
pub(super) use test_support::{fixture_broker, repository};

pub(crate) fn execute_owner_fixture_sql(broker: &HarnessBroker, sql: &str) -> rusqlite::Result<()> {
    crate::storage::test::execute_fixture_sql(&broker.store, sql)
}

pub(crate) fn park_fixture_exchange(broker: &mut HarnessBroker, exchange: &Exchange) -> Result<()> {
    broker.resume_exchange_runtime(exchange)?;
    broker
        .exchange_runtime
        .as_mut()
        .context("fixture exchange runtime")?
        .waiting = Some(Box::new(exchange.clone()));
    Ok(())
}

/// Access the broker's live database handle without opening another connection.
pub(crate) fn owner_fixture_connection(broker: &HarnessBroker) -> &rusqlite::Connection {
    crate::storage::test::fixture_connection(&broker.store)
}

pub(super) fn completed_interaction(
    id: &str,
    session_id: &str,
    node_list: Vec<ExchangeNode>,
) -> Exchange {
    let mut exchange = Exchange {
        opening_access_label: None,
        approval_mode: None,
        finalization_error: None,
        collection: None,
        cancellation_requested: false,
        stop_unrecorded_provider_work: false,
        check_owner: None,
        input_message_id: None,
        provider_retry: None,
        agent_id: forge_thread_identity::primary_agent_id(session_id),
        id: id.into(),
        session_id: session_id.into(),
        ordinal: 1,
        prompt: "test interaction".into(),
        opening: crate::exchange::ExchangeOpening::user_text("test interaction".into()),

        phase: crate::exchange::ExchangePhase::fixture(ExchangeState::Complete, Some(2), None),
        checkpoint_before: None,
        checkpoint_after: None,
        attributed_diff_text: None,
        checkpoint_diff_text: None,
        attributed_matches_checkpoint: false,
        provider_checkpoint_id: None,
        approval_resolution: Vec::new(),
        tool_timeout: Vec::new(),
        host_file_changes: Vec::new(),
        check_setup: None,
        turn: Vec::new(),
        turn_by_invocation: Default::default(),
        created_at_ms: 1,
        entry: Default::default(),
        tool_counter: Default::default(),
        content_index: Default::default(),
        node_list: node_list.into(),
        metrics: crate::exchange::ExchangeMetrics::default(),
        comment: Vec::new(),
        closed_input_consumption: Vec::new(),

        question: crate::exchange::ExchangeQuestion::None,
        clock: crate::exchange::ExchangeClock::Paused { elapsed_ms: 1 },
    };
    exchange.index_content();
    exchange
}

/// Persist only the completed message and preserve the resident prefix on write failure.
#[test]
fn failed_live_commit_never_publishes_dependent_observations() -> Result<()> {
    use forge_provider_api::{
        AgentMessageRole, AgentMessageStart, InspectableArguments, ItemCompletion, ItemEvent,
        ItemId, ItemStart, MessageClassification, MessageCompletion, MessageItemEvent,
        MessageOutcome, ToolDescriptor,
    };

    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let mut broker = fixture_broker(workspace.path(), data.path());
    broker.clock = Arc::new(FixedClock(80));
    let mut exchange = crate::storage::test::running_exchange("stream-rejection");
    exchange.session_id.clone_from(&broker.session.id);
    exchange
        .agent_id
        .clone_from(&broker.session.primary_agent_id);
    let mut address = crate::turn::test_support::address(&exchange, "message-turn");
    open_indexed_historical_fixture(
        &mut broker.store,
        &mut exchange,
        Some((&mut address, "stream-message")),
    )?;
    let projected = broker
        .store
        .load_exchange(&exchange.id)?
        .context("projected fixture exchange")?;
    broker.present_admitted_interaction(projected)?;
    let mut runtime = ExchangeRuntime {
        access_label: None,
        task_permit: None,
        checkpoint: None,
        tool_gate: None,
        exchange_id: exchange.id.clone(),
        waiting: None,
        last_turn_input: None,
        retraction_eligibility: RetractionEligibility::output_free(),
        invocation_output: None,
        active_wait: None,
    };
    let item_id = ItemId::new("stream-message")?;
    let suffix = " λ";
    let observe = |event| {
        crate::provider::test_support::native_event(
            address.scope.clone(),
            ProviderEvent::Item {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                item_id: item_id.clone(),
                event,
            },
        )
    };
    let append = || {
        observe(ItemEvent::Message {
            event: MessageItemEvent::Delta(suffix.into()),
        })
    };
    let prefix = exchange.turn[0]
        .provider_message(&item_id)
        .context("resident message")?
        .text()
        .to_owned();
    let writer = crate::storage::writer::HistoryWriter::for_root(data.path())?;
    let exchange_id = exchange.id.clone();
    let read_body = || -> Result<Option<String>> {
        Ok(writer.connection()?.query_row(
            "SELECT body FROM exchange_text WHERE exchange_id = ?1 AND native_item_id = ?2",
            rusqlite::params![exchange_id, item_id.as_str()],
            |row| row.get(0),
        )?)
    };
    let visible_revision = broker.presentation.lock().unwrap().revision();
    let elapsed = exchange.metrics.observed_elapsed_ms;
    let new_message = ItemId::new("new-message")?;
    let new_tool = ItemId::new("new-tool")?;
    let admission = |id: &ItemId, item| {
        crate::provider::test_support::native_event(
            address.scope.clone(),
            ProviderEvent::Item {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                item_id: id.clone(),
                event: ItemEvent::Started(item),
            },
        )
    };
    let message_start = || {
        admission(
            &new_message,
            ItemStart::AgentMessage(AgentMessageStart {
                text: Arc::new("Uncommitted commentary".into()),
                classification: MessageClassification::Known(AgentMessageRole::Commentary),
            }),
        )
    };
    let tool_start = || {
        admission(
            &new_tool,
            ItemStart::CommandExecution(ToolDescriptor {
                name: "fixture-tool".into(),
                title: "Fixture tool".into(),
                semantics: Default::default(),
                arguments: InspectableArguments::absent(),
            }),
        )
    };
    let before_admission = exchange.clone();
    writer.connection()?.execute_batch(
        "CREATE TEMP TRIGGER reject_initial_message_body BEFORE INSERT ON main.exchange_text
         BEGIN SELECT RAISE(ABORT,'initial message refused'); END;
         CREATE TEMP TRIGGER reject_initial_tool BEFORE INSERT ON main.tool_call
         BEGIN SELECT RAISE(ABORT,'initial tool refused'); END;",
    )?;
    for (event, diagnostic) in [
        (message_start(), "initial message refused"),
        (tool_start(), "initial tool refused"),
    ] {
        let error = broker
            .apply_exchange_content(&mut runtime, &mut exchange, event, None, &[])
            .err()
            .context("initial content rejection did not reach the live owner")?;
        assert!(format!("{error:#}").contains(diagnostic), "{error:#}");
        assert_eq!(exchange, before_admission);
        assert_eq!(exchange.metrics.observed_elapsed_ms, elapsed);
        assert_eq!(
            broker.presentation.lock().unwrap().revision(),
            visible_revision
        );
        assert!(runtime.retraction_eligibility.is_output_free());
    }
    assert!(exchange.turn[0].provider_message(&new_message).is_none());
    assert!(exchange.tool(exchange.turn[0].id(), &new_tool).is_none());
    let admitted: usize = writer.connection()?.query_row(
        "SELECT (SELECT count(*) FROM exchange_text WHERE exchange_id = ?1 AND native_item_id = ?2)
              + (SELECT count(*) FROM tool_call WHERE exchange_id = ?1 AND item_id = ?3)",
        rusqlite::params![exchange_id, new_message.as_str(), new_tool.as_str()],
        |row| row.get(0),
    )?;
    assert_eq!(admitted, 0);
    writer.connection()?.execute_batch(
        "DROP TRIGGER reject_initial_message_body; DROP TRIGGER reject_initial_tool;",
    )?;

    let before_live = *writer.commits().borrow();
    broker.apply_exchange_content(&mut runtime, &mut exchange, append(), None, &[])?;
    assert_eq!(read_body()?, None);
    assert!(broker.presentation.lock().unwrap().revision() > visible_revision);
    assert!(!runtime.retraction_eligibility.is_output_free());
    broker.apply_exchange_content(
        &mut runtime,
        &mut exchange,
        observe(ItemEvent::Message {
            event: MessageItemEvent::Classified(MessageClassification::Known(
                AgentMessageRole::Response,
            )),
        }),
        None,
        &[],
    )?;
    assert_eq!(*writer.commits().borrow(), before_live);

    let visible_revision = broker.presentation.lock().unwrap().revision();
    let streamed = format!("{prefix}{suffix}");
    let completed = || {
        observe(ItemEvent::Completed(ItemCompletion::AgentMessage(
            MessageCompletion {
                text: Arc::new("Authoritative replacement".to_owned()),
                outcome: MessageOutcome::Completed,
            },
        )))
    };
    writer.connection()?.execute_batch(
        "CREATE TEMP TRIGGER reject_stream_completion BEFORE UPDATE OF body ON main.exchange_text
         BEGIN SELECT RAISE(ABORT,'completion text refused'); END;",
    )?;
    let error = broker
        .apply_exchange_content(&mut runtime, &mut exchange, completed(), None, &[])
        .err()
        .context("completion rejection did not reach the live owner")?;
    assert!(format!("{error:#}").contains("completion text refused"));
    assert_eq!(read_body()?, None);
    let message = exchange.turn[0]
        .provider_message(&item_id)
        .context("restored completion")?;
    assert_eq!(message.state(), crate::turn::MessageState::Streaming);
    assert_eq!(message.text(), streamed);
    assert_eq!(
        broker.presentation.lock().unwrap().revision(),
        visible_revision
    );
    writer
        .connection()?
        .execute_batch("DROP TRIGGER reject_stream_completion")?;
    broker.apply_exchange_content(&mut runtime, &mut exchange, completed(), None, &[])?;
    assert_eq!(read_body()?.as_deref(), Some("Authoritative replacement"));
    assert_eq!(
        exchange.turn[0]
            .provider_message(&item_id)
            .context("committed completion")?
            .text(),
        "Authoritative replacement"
    );

    let report = forge_provider_api::TurnUsageReport::accounting(
        forge_provider_api::UsageReportId::new("rejected-usage")?,
        80,
        Some(forge_provider_api::usage::TokenUsage {
            input: Some(12),
            output: Some(4),
            ..Default::default()
        }),
        Some(8),
    )?;
    let usage = || {
        crate::provider::test_support::native_event(
            address.scope.clone(),
            ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: forge_provider_api::TurnEvent::Usage(report.clone()),
            },
        )
    };
    let before_usage = *writer.commits().borrow();
    broker.apply_exchange_content(&mut runtime, &mut exchange, usage(), None, &[])?;
    assert_eq!(*writer.commits().borrow(), before_usage);
    assert_eq!(
        exchange.turn[0].usage().and_then(|usage| usage.input),
        Some(12)
    );
    assert_eq!(exchange.turn[0].duration_ms(), Some(8));
    broker.apply_exchange_content(&mut runtime, &mut exchange, message_start(), None, &[])?;
    broker.apply_exchange_content(&mut runtime, &mut exchange, tool_start(), None, &[])?;
    assert!(exchange.turn[0].provider_message(&new_message).is_some());
    assert!(exchange.tool(exchange.turn[0].id(), &new_tool).is_some());
    Ok(())
}

struct FixedClock(i64);
impl Clock for FixedClock {
    fn now_ms(&self) -> i64 {
        self.0
    }
}

fn open_indexed_historical_fixture(
    store: &mut SqliteStore,
    exchange: &mut Exchange,
    turn: Option<(&mut crate::provider::TurnAddress, &str)>,
) -> Result<()> {
    use forge_provider_api::{
        AgentMessageStart, ItemEvent, ItemId, ItemStart, MessageClassification, TurnEvent,
        turn::TurnStarted,
    };

    exchange.phase = crate::exchange::ExchangePhase::Running;
    exchange.clock = crate::exchange::ExchangeClock::Running {
        elapsed_ms: 0,
        started_at_ms: 1,
    };
    store.save_allocated_exchange_opening(exchange, None, None)?;
    if let Some((address, message_id)) = turn {
        *address = crate::storage::test::allocate_fixture_turn(store, exchange, 1)?;
        let scope = address.scope.clone().into();
        let start = crate::exchange::fixture::start(
            exchange,
            &scope,
            &ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Started(TurnStarted::new(1)),
            },
        )?
        .context("fixture native turn start")?;
        assert!(store.save_native_turn_start(exchange, &start, &[])?);
        let admitted = crate::exchange::fixture::message(exchange.observe_provider_evidence(
            &scope,
            &ProviderEvent::Item {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                item_id: ItemId::new(message_id)?,
                event: ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
                    text: "Retained transcript text".to_owned().into(),
                    classification: MessageClassification::Unclassified,
                })),
            },
            1,
            Vec::new(),
        )?)
        .context("fixture native message admission")?;
        assert!(store.save_addressed_item_admission(exchange, Some(&admitted), None)?);
    }
    Ok(())
}

fn complete_indexed_fixture_message(
    store: &mut SqliteStore,
    exchange: &mut Exchange,
    address: &crate::provider::TurnAddress,
    message_id: &str,
) -> Result<()> {
    let completed = crate::turn::test_support::message_completed(
        address,
        message_id,
        "Retained transcript text",
    );
    let HarnessEvent::Native { scope, event, .. } = &completed else {
        unreachable!("fixture completion is native");
    };
    let completion = exchange.observe_provider_evidence(scope, event, 1, Vec::new())?;
    assert!(crate::storage::test::save_addressed_message_lifecycle(
        store,
        exchange,
        crate::exchange::fixture::message(completion).as_ref()
    )?);
    Ok(())
}

fn close_indexed_historical_fixture(
    store: &mut SqliteStore,
    exchange: &mut Exchange,
    native: Option<&crate::provider::TurnAddress>,
) -> Result<()> {
    if let Some(address) = native {
        let result = forge_provider_api::TurnResult::new(
            crate::turn::TurnOutcome::Completed {
                stop_reason: forge_provider_api::turn::TurnCompletionReason::Normal,
            },
            3,
            None,
            Vec::new(),
            Vec::new(),
            None,
        )?;
        let receipt = crate::provider::test_support::completed_turn(address.scope.clone(), result)?;
        let terminal = exchange
            .prepare_terminal_turn(address, &receipt, 3)?
            .context("fixture provider completion")?;
        store.save_terminal_turn(exchange, &terminal, &[])?;
        exchange.apply_terminal_turn(&terminal);
    }
    exchange.finish(crate::exchange::ExchangeOutcome::Complete, 4)?;
    store.save_event_exchange_close(exchange)
}

fn corrupt_indexed_fixture_message(
    database: &rusqlite::Connection,
    exchange_id: &str,
) -> Result<(i64, String)> {
    let body: (i64, String) = database.query_row(
        "SELECT id, body FROM exchange_text
         WHERE exchange_id = ?1 AND body IS NOT NULL ORDER BY id LIMIT 1",
        [exchange_id],
        |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    assert!(body.1.len() > 1);
    let changed = database.execute(
        "UPDATE exchange_text SET body = CAST(x'ff' AS TEXT) WHERE id = ?1",
        [body.0],
    )?;
    assert_eq!(changed, 1);
    Ok(body)
}

fn restore_indexed_fixture_message(
    database: &rusqlite::Connection,
    body: (i64, String),
) -> Result<()> {
    let changed = database.execute(
        "UPDATE exchange_text SET body = ?2 WHERE id = ?1 AND hex(body) = 'FF'",
        rusqlite::params![body.0, body.1],
    )?;
    assert_eq!(
        changed, 1,
        "historical callback must leave the independent damaged text untouched"
    );
    Ok(())
}

#[tokio::test]
async fn historical_read_rows_patch_only_the_original_turn_without_hydration() -> Result<()> {
    use crate::provider::HostEvent;
    use forge_provider_api::{
        InspectableArguments, InstructionRead, ItemEvent, ItemId, ItemStart, ToolDescriptor,
        TurnEvent,
    };

    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = fixture_broker(repository.path(), data.path());
    broker.clock = Arc::new(FixedClock(10));

    let mut prior = completed_interaction("late-reads", &broker.session.id, Vec::new());
    let mut address = crate::turn::test_support::address(&prior, "original");
    {
        open_indexed_historical_fixture(
            &mut broker.store,
            &mut prior,
            Some((&mut address, "prior-prose")),
        )?;
        complete_indexed_fixture_message(&mut broker.store, &mut prior, &address, "prior-prose")?;
        let tool = prior.observe_provider_evidence(
            &address.scope.clone().into(),
            &ProviderEvent::Item {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                item_id: ItemId::new("read-skill")?,
                event: ItemEvent::Started(ItemStart::ToolCall(ToolDescriptor {
                    name: "read_skill".into(),
                    title: "Read skill".into(),
                    semantics: Default::default(),
                    arguments: InspectableArguments::empty(),
                })),
            },
            2,
            Vec::new(),
        )?;
        assert!(broker.store.save_addressed_item_admission(
            &prior,
            None,
            crate::exchange::fixture::lifecycle(tool).as_ref(),
        )?);
        let clock = prior.clock;
        prior.pause_for_restart(3)?;
        broker.store.save_event_restart_pause(&prior, clock, 3)?;
        close_indexed_historical_fixture(&mut broker.store, &mut prior, None)?;
    }
    let turn_id = prior.turn[0].id().to_owned();
    let original_nodes = prior.source_node_count();
    let mut current = completed_interaction("newer-exchange", &broker.session.id, Vec::new());
    current.ordinal = 2;
    {
        open_indexed_historical_fixture(&mut broker.store, &mut current, None)?;
        close_indexed_historical_fixture(&mut broker.store, &mut current, None)?;
    }
    broker.reconcile_timeline()?;
    {
        let retained = broker
            .store
            .load_exchange(&prior.id)?
            .context("retained read projection")?;
        assert_eq!(retained.source_node_count(), original_nodes);
        broker.present_admitted_interaction(retained)?;
    }

    let database = crate::storage::test::raw_connection(data.path())?;
    let body = corrupt_indexed_fixture_message(&database, &prior.id)?;
    assert!(broker.store.load_exchange(&prior.id).is_err());

    let started = |started_at_ms| {
        crate::provider::test_support::native_event(
            address.scope.clone(),
            ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: forge_provider_api::TurnEvent::Started(
                    forge_provider_api::turn::TurnStarted::new(started_at_ms),
                ),
            },
        )
    };
    assert!(matches!(
        broker.apply_settled_parent_event(&current, &started(1))?,
        Some(AppliedProviderEvent::None)
    ));
    observe_idle(&mut broker, started(1))?;

    let conflict = broker
        .apply_settled_parent_event(&current, &started(2))
        .err()
        .context("historical start accepted a changed timestamp")?;
    assert_eq!(conflict.to_string(), "native start timestamp cannot change");
    let conflict = broker
        .observe_session_event(super::OwnerObservation::Event(started(2)))
        .err()
        .context("idle historical start accepted a changed timestamp")?;
    assert_eq!(conflict.to_string(), "native start timestamp cannot change");
    let warning = crate::provider::test_support::native_event(
        address.scope.clone(),
        ProviderEvent::Provider {
            event: forge_provider_api::ProviderConnectionEvent::Warning(
                forge_provider_api::ProviderWarning {
                    scope: forge_provider_api::WarningScope::Provider,
                    kind: forge_provider_api::ProviderWarningKind::UnsupportedNativeEvent,
                    message: forge_provider_api::SanitizedMessage::new("Native notice")?,
                },
            ),
        },
    );
    let events = broker.observe_session_event(super::OwnerObservation::Event(warning))?;
    assert_eq!(events.len(), 1);
    assert_eq!(events[0].event, "provider_event");
    #[derive(Deserialize)]
    struct ProviderNotice<'a> {
        kind: &'a str,
        text: &'a str,
    }
    let notice = events[0].decode_payload::<ProviderNotice>()?;
    assert_eq!(notice.kind, "error");
    assert_eq!(notice.text, "Native notice");

    let instruction = |turn_id| {
        crate::provider::test_support::native_event(
            address.scope.clone(),
            ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id,
                event: TurnEvent::InstructionRead(InstructionRead {
                    path: "/workspace/team/AGENTS.md".into(),
                    file_name: "AGENTS.md".into(),
                }),
            },
        )
    };
    let foreign = forge_provider_api::TurnId::new("foreign-native-turn")?;
    observe_idle(&mut broker, instruction(foreign))?;
    let event = instruction(address.turn_id.clone());
    let updates = settled_events(&mut broker, &current, &event).await?;
    assert_eq!(updates.len(), 1);
    assert_eq!(updates[0].event, "document_changed");
    #[derive(Deserialize)]
    struct DocumentUpdate {
        #[serde(default, deserialize_with = "present")]
        status: bool,
    }
    fn present<'de, D: serde::Deserializer<'de>>(input: D) -> std::result::Result<bool, D::Error> {
        serde::de::IgnoredAny::deserialize(input).map(|_| true)
    }
    assert!(!updates[0].decode_payload::<DocumentUpdate>()?.status);
    observe_idle(&mut broker, event)?;

    let skill = crate::provider::HarnessEvent::Host {
        scope: address.scope.clone().into(),
        event: HostEvent::SkillRead {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: ItemId::new("read-skill")?,
            read: vec![crate::skill::SkillRead {
                resource_id: "recipe".into(),
                name: "Recipe".into(),
                path: "/workspace/recipe/SKILL.md".into(),
                tool_id: "read-skill".into(),
            }],
        },
    };
    let updates = broker.observe_session_event(super::OwnerObservation::Event(skill.clone()))?;
    assert_eq!(updates.len(), 1);
    assert_eq!(updates[0].event, "document_changed");
    assert!(!updates[0].decode_payload::<DocumentUpdate>()?.status);
    observe_idle(&mut broker, skill)?;
    restore_indexed_fixture_message(&database, body)?;
    let loaded = broker
        .store
        .load_exchange(&prior.id)?
        .context("original read owner")?;
    assert_eq!(loaded.source_node_count(), original_nodes + 2);
    assert!(
        matches!(loaded.source_node(original_nodes), Some(crate::exchange::ExchangeNode::InstructionRead { id, turn_id: read_turn, read })
        if *id == format!("{turn_id}:instruction:/workspace/team/AGENTS.md") && read_turn == &turn_id
            && read.file_name == "AGENTS.md")
    );
    assert!(
        matches!(loaded.source_node(original_nodes + 1), Some(crate::exchange::ExchangeNode::SkillRead { id, turn_id: read_turn, read })
        if *id == format!("{turn_id}:skill:recipe") && read_turn == &turn_id
            && read.name == "Recipe" && read.tool_id == "read-skill")
    );
    assert_eq!(
        broker
            .store
            .load_exchange(&current.id)?
            .context("newer exchange")?
            .source_node_count(),
        0
    );
    Ok(())
}

#[test]
fn tool_output_stays_resident_until_settlement() -> Result<()> {
    use forge_provider_api::{
        InspectableArguments, ItemEvent, ItemId, ItemStart, TextUpdate, ToolDescriptor,
        ToolItemEvent,
    };

    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let mut broker = fixture_broker(workspace.path(), data.path());
    broker.clock = Arc::new(FixedClock(80));
    let mut exchange = crate::storage::test::running_exchange("resident-tool-rejection");
    exchange.session_id.clone_from(&broker.session.id);
    exchange
        .agent_id
        .clone_from(&broker.session.primary_agent_id);
    exchange.resume(30)?;
    let mut address = crate::turn::test_support::address(&exchange, "tool-turn");

    {
        open_indexed_historical_fixture(
            &mut broker.store,
            &mut exchange,
            Some((&mut address, "resident-prose")),
        )?;
    }
    let mut runtime = ExchangeRuntime {
        access_label: None,
        task_permit: None,
        checkpoint: None,
        tool_gate: None,
        exchange_id: exchange.id.clone(),
        waiting: None,
        last_turn_input: None,
        retraction_eligibility: RetractionEligibility::output_free(),
        invocation_output: None,
        active_wait: None,
    };
    let item = ItemId::new("resident-tool")?;
    let call = crate::turn::ToolAddress {
        turn: address.clone(),
        item_id: item.clone(),
    };
    let provider = |event| ProviderEvent::Item {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        item_id: item.clone(),
        event,
    };
    let native =
        |event| crate::provider::test_support::native_event(address.scope.clone(), provider(event));
    let start = || {
        ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
            name: "question_ask".into(),
            title: "question_ask".into(),
            semantics: Default::default(),
            arguments: InspectableArguments::absent(),
        }))
    };
    let append = |text: &str| ItemEvent::Tool {
        event: ToolItemEvent::Output(TextUpdate::Append(text.into())),
    };
    broker.reconcile_timeline()?;
    broker.present_admitted_interaction(exchange.clone())?;
    broker.apply_exchange_content(&mut runtime, &mut exchange, native(start()), None, &[])?;
    broker.present_admitted_interaction(exchange.clone())?;

    fn deny_history_observation(
        context: rusqlite::hooks::AuthContext<'_>,
    ) -> rusqlite::hooks::Authorization {
        use rusqlite::hooks::{AuthAction, Authorization};

        match context.action {
            AuthAction::Select
            | AuthAction::Insert { .. }
            | AuthAction::Update { .. }
            | AuthAction::Delete { .. } => Authorization::Deny,
            _ => Authorization::Allow,
        }
    }
    let writer = crate::storage::writer::HistoryWriter::for_root(data.path())?;
    let connection = writer.connection()?;
    connection.flush_prepared_statement_cache();
    connection.authorizer(Some(deny_history_observation))?;
    drop(connection);
    owner_fixture_connection(&broker).flush_prepared_statement_cache();
    owner_fixture_connection(&broker).authorizer(Some(deny_history_observation))?;

    for event in [
        append("prefix λ"),
        ItemEvent::Tool {
            event: ToolItemEvent::Output(TextUpdate::Replace("replacement".into())),
        },
        append(" suffix"),
    ] {
        broker.apply_exchange_content(&mut runtime, &mut exchange, native(event), None, &[])?;
    }
    let (_, tool, _) = exchange
        .tool_history_record(&call)
        .context("resident tool")?;
    assert_eq!(tool.output, "replacement suffix");
    assert!(!runtime.retraction_eligibility.is_output_free());

    writer.connection()?.authorizer(
        None::<fn(rusqlite::hooks::AuthContext<'_>) -> rusqlite::hooks::Authorization>,
    )?;
    owner_fixture_connection(&broker).authorizer(
        None::<fn(rusqlite::hooks::AuthContext<'_>) -> rusqlite::hooks::Authorization>,
    )?;
    let receipt = crate::provider::test_support::completed_turn(
        address.scope.clone(),
        forge_provider_api::TurnResult::new(
            crate::turn::TurnOutcome::Interrupted,
            81,
            None,
            vec![],
            vec![],
            None,
        )?,
    )?;
    let terminal = exchange
        .prepare_terminal_turn(&address, &receipt, 81)?
        .context("resident terminal evidence")?;
    broker.store.save_terminal_turn(&exchange, &terminal, &[])?;

    let reopened = broker
        .store
        .load_exchange(&exchange.id)?
        .context("settled owner")?;
    let (_, retained_tool, _) = reopened
        .tool_history_record(&call)
        .context("settled tool")?;
    assert!(retained_tool.output.is_empty());
    Ok(())
}

/// Route late accounting, diagnostics, and completion to the original admitted turn.
fn settled_usage_owner(
    broker: &mut HarnessBroker,
) -> Result<(Exchange, crate::provider::TurnAddress, Exchange)> {
    broker.clock = Arc::new(FixedClock(10));
    broker.session.purpose = crate::session::SessionPurpose::InlineDiscussion;
    broker.trace.configure(forge_trace::LogLevel::Info)?;

    let mut settled = completed_interaction("usage-owner", &broker.session.id, Vec::new());
    let mut address = crate::turn::test_support::address(&settled, "usage-turn");
    open_indexed_historical_fixture(
        &mut broker.store,
        &mut settled,
        Some((&mut address, "usage-prose")),
    )?;
    complete_indexed_fixture_message(&mut broker.store, &mut settled, &address, "usage-prose")?;
    let clock = settled.clock;
    settled.pause_for_restart(3)?;
    broker.store.save_event_restart_pause(&settled, clock, 3)?;
    close_indexed_historical_fixture(&mut broker.store, &mut settled, None)?;
    let mut current = completed_interaction("current-usage", &broker.session.id, Vec::new());
    current.ordinal = 2;
    {
        open_indexed_historical_fixture(&mut broker.store, &mut current, None)?;
        close_indexed_historical_fixture(&mut broker.store, &mut current, None)?;
    }
    broker.reconcile_timeline()?;
    let retained = broker
        .store
        .load_exchange(&settled.id)?
        .context("retained usage projection")?;
    broker.present_admitted_interaction(retained)?;
    Ok((settled, address, current))
}

#[tokio::test]
async fn late_usage_is_charged_and_logged_once_for_the_original_exchange() -> Result<()> {
    use forge_provider_api::{TurnEvent, TurnUsageReport, UsageReportId, usage::TokenUsage};

    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = fixture_broker(repository.path(), data.path());
    let (settled, address, current) = settled_usage_owner(&mut broker)?;
    let database = crate::storage::test::raw_connection(data.path())?;
    let damaged = corrupt_indexed_fixture_message(&database, &settled.id)?;
    assert!(broker.store.load_exchange(&settled.id).is_err());

    let observation = crate::provider::test_support::native_event(
        address.scope.clone(),
        ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Usage(TurnUsageReport::tokens(
                UsageReportId::new("late")?,
                None,
                5,
                Some(TokenUsage {
                    input: Some(128),
                    cached_input: Some(96),
                    output: Some(37),
                    ..Default::default()
                }),
                None,
                None,
            )?),
        },
    );
    assert_eq!(
        settled_events(&mut broker, &current, &observation)
            .await?
            .len(),
        1
    );
    let usage_count = "SELECT count(*) FROM turn, json_each(turn.usage_reports_json)
                       WHERE turn.exchange_id = ?1";
    let count: i64 = database.query_row(usage_count, [&settled.id], |row| row.get(0))?;
    assert_eq!(count, 1);
    assert_eq!(
        broker
            .store
            .load_exchange(&current.id)?
            .context("foreground exchange")?
            .usage(),
        current.usage(),
    );
    observe_idle(&mut broker, observation)?;
    broker.trace.flush()?;
    let log = std::fs::read_to_string(broker.trace.session_status(&broker.session.id).path)?;
    #[derive(Deserialize)]
    struct Inspection {
        payload: ModelUsage,
    }
    #[derive(Deserialize)]
    struct ModelUsage {
        exchange_id: String,
        turn_id: String,
        input_tokens: u64,
        cached_input_tokens: u64,
        cached: bool,
    }
    let mut cache_records = Vec::new();
    for line in log.lines() {
        let record: forge_trace::InspectionRecord = crate::codec::from_str(line)?;
        if record.event.as_deref() == Some("discussion.model_usage") {
            assert!(record.belongs_to(&settled.id));
            cache_records.push(line);
        }
    }
    assert_eq!(cache_records.len(), 1, "replayed usage must not log twice");
    let Inspection { payload } = crate::codec::from_str(cache_records[0])?;
    assert_eq!(payload.exchange_id, settled.id);
    assert_eq!(payload.turn_id, address.turn_id.as_str());
    assert_eq!(payload.input_tokens, 128);
    assert_eq!(payload.cached_input_tokens, 96);
    assert!(payload.cached);
    restore_indexed_fixture_message(&database, damaged)
}

#[tokio::test]
async fn late_diagnostics_and_completion_preserve_the_original_turn_boundary() -> Result<()> {
    use forge_provider_api::TurnEvent;
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = fixture_broker(repository.path(), data.path());
    let (settled, address, current) = settled_usage_owner(&mut broker)?;
    let database = crate::storage::test::raw_connection(data.path())?;
    let damaged = corrupt_indexed_fixture_message(&database, &settled.id)?;
    let diagnostic = |message| {
        crate::provider::test_support::native_event(
            address.scope.clone(),
            ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Error {
                    error: forge_provider_api::ProviderFailure::new(
                        forge_provider_api::ProviderOperation::TurnStart,
                        forge_provider_api::ProviderFailureKind::Rejected,
                    ),
                    message,
                },
            },
        )
    };
    let original = diagnostic(Some("late rejection".into()));
    assert_eq!(
        settled_events(&mut broker, &current, &original)
            .await?
            .len(),
        2
    );
    for replay in [original, diagnostic(None)] {
        assert!(
            settled_events(&mut broker, &current, &replay)
                .await?
                .is_empty()
        );
    }
    let terminal = crate::turn::test_support::completed_event(
        &address,
        crate::turn::TurnOutcome::Interrupted,
        8,
    );
    settled_events(&mut broker, &current, &terminal).await?;
    let completed_at_ms = {
        let (finished_at, native_completed_at): (i64, i64) = database.query_row(
            "SELECT finished_at_ms, native_completed_at_ms FROM turn WHERE exchange_id = ?1",
            [&settled.id],
            |row| Ok((row.get(0)?, row.get(1)?)),
        )?;
        assert_eq!(
            finished_at, 3,
            "late collection must preserve the original turn boundary"
        );
        native_completed_at
    };
    assert_eq!(completed_at_ms, 8);
    observe_idle(&mut broker, terminal)?;
    assert!(broker.store.load_exchange(&settled.id).is_err());
    restore_indexed_fixture_message(&database, damaged)
}

/// Deliver evidence while another exchange owns the foreground. Keep each delivery isolated so
/// a replay cannot pass by consuming or reusing a previous notification.
async fn settled_events(
    broker: &mut HarnessBroker,
    current: &Exchange,
    event: &HarnessEvent,
) -> Result<Vec<SessionEvent>> {
    let mut updates = Vec::new();
    assert!(
        broker
            .test_apply_settled_parent_event(current, event, &mut updates)
            .await?
    );
    Ok(updates)
}

fn observe_idle(broker: &mut HarnessBroker, event: HarnessEvent) -> Result<()> {
    assert!(
        broker
            .observe_session_event(OwnerObservation::Event(event))?
            .is_empty(),
        "late evidence unexpectedly changed the idle timeline"
    );
    Ok(())
}

fn background_tool(
    broker: &mut HarnessBroker,
) -> Result<(Exchange, Exchange, crate::turn::ToolAddress)> {
    use forge_provider_api::{
        InspectableArguments, ItemEvent, ItemStart, TextUpdate, ToolDescriptor, ToolItemEvent,
    };
    broker.clock = Arc::new(FixedClock(10));

    let mut settled = completed_interaction("background-owner", &broker.session.id, Vec::new());
    let mut provider = crate::turn::test_support::address(&settled, "background-provider-turn");
    let tool_events = [
        ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
            name: "exec".into(),
            title: "Background command".into(),
            semantics: Default::default(),
            arguments: InspectableArguments::absent(),
        })),
        ItemEvent::Tool {
            event: ToolItemEvent::ExecutionStarted,
        },
        ItemEvent::Tool {
            event: ToolItemEvent::Output(TextUpdate::Append("START\n".into())),
        },
        ItemEvent::Tool {
            event: ToolItemEvent::Backgrounded,
        },
    ];
    let item_id = forge_provider_api::ItemId::new("background")?;
    {
        open_indexed_historical_fixture(
            &mut broker.store,
            &mut settled,
            Some((&mut provider, "settled-prose")),
        )?;
        let scope = provider.scope.clone().into();
        for event in tool_events {
            let observed = settled.observe_provider_evidence(
                &scope,
                &ProviderEvent::Item {
                    thread_id: provider.thread_id.clone(),
                    turn_id: provider.turn_id.clone(),
                    item_id: item_id.clone(),
                    event,
                },
                2,
                Vec::new(),
            )?;
            if !matches!(
                observed,
                crate::exchange::ExchangeChange::Tool(crate::exchange::ToolEdit::Append(_))
            ) {
                let lifecycle = crate::exchange::fixture::lifecycle(observed)
                    .context("background tool lifecycle")?;
                if lifecycle.updates_existing_tool() {
                    broker.store.save_tool_lifecycle(&settled, &lifecycle)?;
                } else {
                    assert!(broker.store.save_addressed_item_admission(
                        &settled,
                        None,
                        Some(&lifecycle)
                    )?);
                }
            }
        }
        close_indexed_historical_fixture(&mut broker.store, &mut settled, Some(&provider))?;
    }

    let mut current = completed_interaction("foreground-owner", &broker.session.id, Vec::new());
    current.ordinal = 2;
    {
        let mut foreground =
            crate::turn::test_support::address(&current, "foreground-provider-turn");
        open_indexed_historical_fixture(
            &mut broker.store,
            &mut current,
            Some((&mut foreground, "foreground-prose")),
        )?;
        close_indexed_historical_fixture(&mut broker.store, &mut current, Some(&foreground))?;
    }
    broker.reconcile_timeline()?;
    Ok((
        settled,
        current,
        crate::turn::ToolAddress {
            turn: provider,
            item_id,
        },
    ))
}

#[tokio::test]
async fn collapsed_history_drops_background_output_even_when_foreground_hydration_fails()
-> Result<()> {
    use crate::buffer::{
        nodes::{NodeAction, NodeRequest},
        session::PresentationRequest,
    };
    use forge_buffer::{
        identity::{DocumentId, ViewId},
        node::{NodeDisplay, NodeKind},
        width::WidthProfile,
    };
    use forge_provider_api::{ItemEvent, TextUpdate, ToolItemEvent};
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = fixture_broker(repository.path(), data.path());
    let (settled, current, tool) = background_tool(&mut broker)?;
    let document = DocumentId("background-tool-history".into());
    let view = ViewId("background-tool-history-view".into());
    let mut sequence = 0;
    let mut expansion = |node: &forge_buffer::node::NodeState, expanded| {
        sequence += 1;
        PresentationRequest::Node {
            request: NodeRequest {
                document: document.clone(),
                view: view.clone(),
                sequence,
                node: node.id.0.clone(),
                generation: node.generation,
                action: NodeAction::SetExpansion { expanded },
                rows: 64,
                width: WidthProfile::default(),
            },
        }
    };
    {
        let mut presentation = broker.presentation.lock().unwrap();
        assert!(presentation.live_root_exchange_ids().is_empty());
        let width = WidthProfile::default();
        let mut snapshot = presentation
            .open_with_history(&broker.store, document.clone(), view.clone(), width.clone())?
            .transcript;
        let mut expanded = std::collections::HashSet::new();
        while let Some(node) = snapshot
            .block
            .iter()
            .filter_map(|block| {
                let node = block.metadata.node.as_ref()?;
                if node.kind == NodeKind::Exchange
                    && block.metadata.transcript_exchange.as_deref() != Some(settled.id.as_str())
                {
                    return None;
                }
                Some(node)
            })
            .find(|node| {
                matches!(
                    node.kind,
                    NodeKind::Exchange | NodeKind::Thought | NodeKind::ToolGroup | NodeKind::Tool
                ) && node.display != NodeDisplay::Full
                    && expanded.insert(node.id.clone())
            })
        {
            presentation.dispatch(expansion(node, true))?;
            snapshot = presentation.snapshot(&document)?;
        }
        assert!(
            snapshot
                .block
                .iter()
                .all(|block| { block.text.rows().all(|row| !row.contains("START")) })
        );
    }
    let database = crate::storage::test::raw_connection(data.path())?;
    let body = corrupt_indexed_fixture_message(&database, &current.id)?;
    assert!(broker.store.load_exchange(&current.id).is_err());
    let late = crate::turn::test_support::item_event(
        &tool.turn,
        tool.item_id.as_str(),
        ItemEvent::Tool {
            event: ToolItemEvent::Output(TextUpdate::Append("λ ".into())),
        },
    );
    observe_idle(&mut broker, late)?;
    {
        let mut presentation = broker.presentation.lock().unwrap();
        let snapshot = presentation.snapshot(&document)?;
        assert!(
            snapshot
                .block
                .iter()
                .all(|block| { block.text.rows().all(|row| !row.contains('λ')) })
        );
        let tools = snapshot
            .block
            .iter()
            .filter_map(|block| block.metadata.node.as_ref())
            .find(|node| node.kind == NodeKind::ToolGroup)
            .context("expanded background tool group")?;
        presentation.dispatch(expansion(tools, false))?;
        let collapsed = presentation.snapshot(&document)?;
        assert!(
            collapsed.block.iter().all(|block| {
                block
                    .metadata
                    .node
                    .as_ref()
                    .is_none_or(|node| node.kind != NodeKind::Tool)
                    && block
                        .text
                        .rows()
                        .all(|row| !row.contains("START") && !row.contains('λ'))
            }),
            "collapsing Tools removes both the materialized call and its output"
        );
        presentation.close(&document)?;
    }
    restore_indexed_fixture_message(&database, body)
}

#[tokio::test]
async fn historical_tool_lifecycle_keeps_original_owner_without_output() -> Result<()> {
    use forge_provider_api::{
        InspectableArguments, ItemCompletion, ItemEvent, TextUpdate, ToolCompletion,
        ToolDescriptor, ToolInputUpdate, ToolItemEvent, ToolOutcome,
        change::{ProviderChangeKind, ProviderChangeSet, ProviderFileChange},
    };
    let repository = repository();
    let data = tempfile::tempdir()?;
    let mut broker = fixture_broker(repository.path(), data.path());
    let (settled, current, call) = background_tool(&mut broker)?;
    let crate::turn::ToolAddress {
        turn: provider,
        item_id,
    } = &call;
    let current_before = broker
        .store
        .load_exchange(&current.id)?
        .context("saved current exchange")?;
    let completion = |outcome| {
        ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
            outcome,
            descriptor: None,
            output: None,
            changes: Default::default(),
        }))
    };
    let update = |event| {
        crate::turn::test_support::item_event(provider, item_id.as_str(), ItemEvent::Tool { event })
    };
    let append = |text: &str| update(ToolItemEvent::Output(TextUpdate::Append(text.into())));
    let replace = |text: &str| update(ToolItemEvent::Output(TextUpdate::Replace(text.into())));
    let database = crate::storage::test::raw_connection(data.path())?;
    let saved_tool_duration = || -> Result<Option<u64>> {
        Ok(database.query_row(
            "SELECT tool_duration_ms FROM exchange_summary WHERE exchange_id = ?1",
            [&settled.id],
            |row| row.get(0),
        )?)
    };
    let committed_tool_duration = saved_tool_duration()?;
    let closed_at_ms = settled.completed_at_ms().context("saved owner closed")?;
    assert_eq!(committed_tool_duration, settled.tool_duration(closed_at_ms));
    assert!(committed_tool_duration.is_some());
    // Late evidence uses the original tool even when its transcript cannot be hydrated.
    let settled_body = corrupt_indexed_fixture_message(&database, &settled.id)?;
    assert!(broker.store.load_exchange(&settled.id).is_err());
    let stale_message = crate::turn::test_support::item_event(
        provider,
        "settled-prose",
        ItemEvent::Message {
            event: forge_provider_api::MessageItemEvent::Delta("late".into()),
        },
    );
    assert!(
        settled_events(&mut broker, &current, &stale_message)
            .await?
            .is_empty()
    );
    observe_idle(&mut broker, stale_message)?;
    observe_idle(&mut broker, append("END\n"))?;
    assert!(
        settled_events(&mut broker, &current, &append("queued"))
            .await?
            .is_empty()
    );
    let changes = ProviderChangeSet::from(vec![ProviderFileChange {
        path: "out.txt".into(),
        move_path: None,
        kind: ProviderChangeKind::Update,
        diff: "recorded native patch".into(),
    }]);
    let arguments = InspectableArguments::capture({
        #[derive(Serialize)]
        struct Command<'a> {
            command: &'a str,
        }
        Command { command: "record" }
    })?;
    let mut descriptor = ToolDescriptor {
        name: "refined".into(),
        title: "Intermediate title".into(),
        semantics: Default::default(),
        arguments: InspectableArguments::absent(),
    };
    let refined = update(ToolItemEvent::DescriptorUpdated(descriptor.clone()));
    assert!(
        settled_events(&mut broker, &current, &refined)
            .await?
            .is_empty()
    );
    for metadata in [
        ToolItemEvent::TitleChanged("Final command title".into()),
        ToolItemEvent::Input(ToolInputUpdate::Text(TextUpdate::Replace(
            "existing".into(),
        ))),
        ToolItemEvent::Input(ToolInputUpdate::Text(TextUpdate::Append(" input".into()))),
        ToolItemEvent::Input(ToolInputUpdate::Arguments(arguments.clone())),
        ToolItemEvent::Changes(changes.clone()),
        ToolItemEvent::ExecutionStarted,
        ToolItemEvent::Backgrounded,
    ] {
        observe_idle(&mut broker, update(metadata))?;
    }
    descriptor.title = "Final command title".into();
    descriptor.arguments = arguments;
    assert!(
        settled_events(&mut broker, &current, &replace(""))
            .await?
            .is_empty()
    );
    observe_idle(&mut broker, replace(""))?;
    observe_idle(&mut broker, append("ν\n"))?;
    let finish = crate::turn::test_support::item_event(
        provider,
        item_id.as_str(),
        completion(ToolOutcome::Succeeded),
    );
    assert!(
        settled_events(&mut broker, &current, &finish)
            .await?
            .is_empty()
    );
    observe_idle(&mut broker, finish)?;
    let contradictory = crate::turn::test_support::item_event(
        provider,
        item_id.as_str(),
        completion(ToolOutcome::Interrupted),
    );
    assert!(
        broker
            .test_apply_settled_parent_event(&current, &contradictory, &mut Vec::new())
            .await
            .is_err()
    );
    assert!(
        broker
            .observe_session_event(super::OwnerObservation::Event(update(
                ToolItemEvent::TitleChanged("After completion".into())
            ),))
            .is_err()
    );
    restore_indexed_fixture_message(&database, settled_body)?;
    let saved = broker.store.load_exchange(&settled.id)?.unwrap();
    let (_, tool, execution) = saved
        .tool_history_record(&call)
        .expect("original background tool");
    assert_eq!(tool.state(), crate::turn::ToolState::Completed);
    assert_eq!(tool.title, "Final command title");
    assert_eq!(tool.change, changes);
    assert_eq!(execution.descriptor.as_ref(), &descriptor);
    assert_eq!(execution.input, "existing input");
    assert!(tool.output.is_empty());
    assert_eq!(tool.completed_active_ms, Some(9));
    assert_eq!(saved_tool_duration()?, committed_tool_duration);
    for output in [append("late"), replace("late")] {
        assert!(
            settled_events(&mut broker, &current, &output)
                .await?
                .is_empty()
        );
    }
    assert_eq!(saved.state(), ExchangeState::Complete);
    assert_eq!(
        broker.store.load_exchange(&current.id)?.unwrap(),
        current_before
    );
    let unknown = forge_provider_api::ItemId::new("unknown")?;
    assert!(!saved.accepts_settled_tool_update(
        provider,
        &unknown,
        &completion(ToolOutcome::Succeeded)
    ));
    assert!(!saved.accepts_settled_tool_update(
        provider,
        item_id,
        &completion(ToolOutcome::Failed {
            diagnostic: crate::provider::ToolDiagnostic {
                kind: forge_provider_api::ProviderFailureKind::Unknown,
                message: forge_provider_api::SanitizedMessage::new("late contradiction")?
            },
        })
    ));
    Ok(())
}

/// Prepare a local mock initialization request for Harness unit tests.
pub(crate) fn initialize_request(
    workspace: &std::path::Path,
    data_root: &std::path::Path,
    client: &str,
) -> InitializeRequest {
    InitializeRequest {
        background: false,
        provider_launch_by_provider: Default::default(),
        config_dir: None,
        data_root: data_root.to_string_lossy().into_owned(),
        permission_file: None,
        workspace: workspace.to_string_lossy().into_owned(),
        client_id: client.into(),
        provider: ProviderLaunch {
            kind: forge_test::provider::catalog()
                .nonselectable_id()
                .expect("mock provider"),
            command: Vec::new(),
        },
        model: default_model(),
        effort: default_effort(),
        session_id: None,
        new_session_name: None,
        goal_max_turns: default_goal_max_turns(),
    }
}
