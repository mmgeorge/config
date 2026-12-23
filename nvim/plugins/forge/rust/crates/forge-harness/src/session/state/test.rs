use super::*;

mod admission;
mod input;
mod test_support;

pub(crate) use test_support::git_repository;
pub(super) use test_support::{fixture_state, repository};

pub(super) struct FixedClock(pub(super) i64);

impl Clock for FixedClock {
    fn now_ms(&self) -> i64 {
        self.0
    }
}

pub(crate) fn execute_owner_fixture_sql(
    session_state: &SessionState,
    sql: &str,
) -> rusqlite::Result<()> {
    crate::history::test::execute_fixture_sql(&session_state.store, sql)
}

pub(crate) fn park_fixture_exchange(
    session_state: &mut SessionState,
    exchange: &Exchange,
) -> Result<()> {
    session_state.resume_exchange_runtime(exchange)?;
    session_state
        .exchange_runtime
        .as_mut()
        .context("fixture exchange runtime")?
        .waiting = Some(Box::new(exchange.clone()));
    Ok(())
}

/// Access the session state's live database handle without opening another connection.
pub(crate) fn owner_fixture_connection(session_state: &SessionState) -> &rusqlite::Connection {
    crate::history::test::fixture_connection(&session_state.store)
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
        opening: crate::session::ExchangeOpening::user_text("test interaction".into()),

        phase: crate::session::ExchangePhase::fixture(ExchangeState::Complete, Some(2), None),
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
        metrics: crate::session::ExchangeMetrics::default(),
        comment: Vec::new(),
        closed_input_consumption: Vec::new(),

        question: crate::session::ExchangeQuestion::None,
        clock: crate::session::ExchangeClock::Paused { elapsed_ms: 1 },
    };
    exchange.index_content();
    exchange
}

fn deny_all_sqlite(context: rusqlite::hooks::AuthContext<'_>) -> rusqlite::hooks::Authorization {
    use rusqlite::hooks::{AuthAction, Authorization};

    match context.action {
        AuthAction::Select
        | AuthAction::Insert { .. }
        | AuthAction::Update { .. }
        | AuthAction::Delete { .. } => Authorization::Deny,
        _ => Authorization::Allow,
    }
}

#[test]
fn native_notice_preserves_category_and_severity() {
    use forge_provider_api::{
        AdapterActivity, ProviderFailureKind, ProviderNoticeSeverity, ProviderWarning,
        ProviderWarningKind, SanitizedMessage, WarningScope,
    };
    for severity in [
        ProviderNoticeSeverity::Info,
        ProviderNoticeSeverity::Warning,
        ProviderNoticeSeverity::Error,
    ] {
        let warning = AdapterActivity::Warning(ProviderWarning {
            severity,
            scope: WarningScope::Provider,
            kind: ProviderWarningKind::NativeNotice {
                category: ProviderFailureKind::Policy,
            },
            message: SanitizedMessage::new("Access policy updated").unwrap(),
        });
        let event = crate::session::provider::test_support::native_event(
            forge_provider_api::EventScope::Binding {
                thread_id: forge_provider_api::testing::root_thread("catalog"),
            },
            warning.into(),
        );
        let update = SessionUpdate::from_observation(&event).expect("diagnostic");
        let payload = serde_json::to_value(update).unwrap();
        assert_eq!(payload["data"]["kind"], "policy");
        assert_eq!(
            payload["data"]["severity"],
            serde_json::to_value(severity).unwrap()
        );
    }
}

#[test]
fn live_exchange_performs_zero_mid_exchange_sqlite_commits_and_flushes_at_settlement() -> Result<()>
{
    use forge_provider_api::{
        AgentMessageRole, AgentMessageStart, InspectableArguments, ItemCompletion, ItemEvent,
        ItemId, ItemStart, MessageClassification, MessageCompletion, MessageItemEvent,
        MessageOutcome, TextUpdate, ToolCompletion, ToolDescriptor, ToolItemEvent, ToolOutcome,
        TurnEvent, TurnResult,
        turn::{TurnCompletionReason, TurnStarted},
    };

    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let mut session_state = fixture_state(workspace.path(), data.path());
    session_state.clock = Arc::new(FixedClock(80));
    let mut exchange = crate::history::test::running_exchange("observer-live");
    exchange.session_id.clone_from(&session_state.session.id);
    exchange
        .agent_id
        .clone_from(&session_state.session.primary_agent_id);
    exchange.resume(30)?;
    session_state
        .store
        .save_allocated_exchange_opening(&mut exchange, None, None)?;
    let address = crate::history::test::allocate_fixture_turn(&session_state.store, &exchange, 30)?;
    session_state.reconcile_timeline()?;
    session_state.present_admitted_interaction(exchange.clone())?;

    let mut runtime = ExchangeRuntime {
        turn_status: None,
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

    // Deny ALL SQLite reads and writes across the entire live turn lifecycle.
    let writer = crate::history::writer::HistoryWriter::for_root(data.path())?;
    let commits_before = *writer.commits().borrow();
    {
        let connection = writer.connection()?;
        connection.flush_prepared_statement_cache();
        connection.authorizer(Some(deny_all_sqlite))?;
    }
    owner_fixture_connection(&session_state).flush_prepared_statement_cache();
    owner_fixture_connection(&session_state).authorizer(Some(deny_all_sqlite))?;

    let native =
        |event| crate::session::provider::test_support::native_event(address.scope.clone(), event);
    let item = |item_id: &ItemId, event| {
        native(ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: item_id.clone(),
            event,
        })
    };

    let pause = || {
        native(ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Status(Some(
                forge_provider_api::SanitizedMessage::new("Waiting for capacity").unwrap(),
            )),
        })
    };
    assert!(matches!(
        session_state.apply_exchange_content(&mut runtime, &mut exchange, pause(), None, &[])?,
        AppliedProviderEvent::Update(SessionUpdate::TurnStatus { message: Some(_) })
    ));
    assert!(!exchange.has_turn(&address));

    // 1. Root turn start
    session_state.apply_exchange_content(
        &mut runtime,
        &mut exchange,
        native(ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Started(TurnStarted::new(35)),
        }),
        None,
        &[],
    )?;

    let AppliedProviderEvent::Update(paused) =
        session_state.apply_exchange_content(&mut runtime, &mut exchange, pause(), None, &[])?
    else {
        panic!("missing turn status");
    };

    // 2. Tool start, execution, output, completion
    let tool_id = ItemId::new("resident-tool")?;
    let call = forge_exchange::turn::ToolAddress {
        turn: address.clone(),
        item_id: tool_id.clone(),
    };
    let mut statuses = vec![paused];
    for event in [
        ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
            name: "exec".into(),
            title: "Run check".into(),
            semantics: Default::default(),
            arguments: InspectableArguments::absent(),
        })),
        ItemEvent::Tool {
            event: ToolItemEvent::ExecutionStarted,
        },
        ItemEvent::Tool {
            event: ToolItemEvent::Output(TextUpdate::Append("prefix λ".into())),
        },
        ItemEvent::Tool {
            event: ToolItemEvent::Output(TextUpdate::Replace("replacement".into())),
        },
        ItemEvent::Tool {
            event: ToolItemEvent::Output(TextUpdate::Append(" suffix".into())),
        },
        ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
            outcome: ToolOutcome::Succeeded,
            descriptor: None,
            output: None,
            changes: Default::default(),
        })),
    ] {
        if let AppliedProviderEvent::Effects(effects) = session_state.apply_exchange_content(
            &mut runtime,
            &mut exchange,
            item(&tool_id, event),
            None,
            &[],
        )? {
            for effect in effects {
                if let AppliedProviderEvent::Update(update @ SessionUpdate::TurnStatus { .. }) =
                    effect
                {
                    statuses.push(update);
                }
            }
        }
    }
    forge_test_support::protocol::assert_matches_recording("turn-status.json", &statuses);
    let (_, tool, _) = exchange
        .tool_history_record(&call)
        .context("resident tool")?;
    assert_eq!(tool.output, "replacement suffix");

    let interaction = forge_provider_api::AgentInteraction {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        sender_label: None,
        target_label: Some("Scout".into()),
        summary: forge_provider_api::SanitizedMessage::new("Interacted with Scout").unwrap(),
        detail: Some("Survey the trail".into()),
    };
    session_state.apply_provider_event(
        &mut runtime,
        &mut exchange,
        native(ProviderEvent::Agent {
            agent_id: forge_provider_api::AgentId::new("scout").unwrap(),
            event: forge_provider_api::AgentEvent::Interaction(interaction),
        }),
        &mut Vec::new(),
        None,
        &[],
    )?;

    // 3. Message start, delta, completion
    let msg_id = ItemId::new("reply")?;
    for event in [
        ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
            text: Arc::new("Final ".into()),
            classification: MessageClassification::Known(AgentMessageRole::Response),
        })),
        ItemEvent::Message {
            event: MessageItemEvent::Delta("answer.".into()),
        },
        ItemEvent::Completed(ItemCompletion::AgentMessage(MessageCompletion {
            text: Arc::new("Final answer.".into()),
            outcome: MessageOutcome::Completed,
        })),
    ] {
        session_state.apply_exchange_content(
            &mut runtime,
            &mut exchange,
            item(&msg_id, event),
            None,
            &[],
        )?;
    }

    // 4. Turn completion
    session_state.apply_exchange_content(&mut runtime, &mut exchange, pause(), None, &[])?;
    let completed = crate::session::provider::test_support::completed_turn(
        address.scope.clone(),
        TurnResult::new(
            forge_exchange::turn::TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
            81,
            Some(46),
            vec![],
            vec![],
            None,
        )?,
    )?;
    let settlement = session_state.apply_exchange_content(
        &mut runtime,
        &mut exchange,
        native(ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Completed(completed),
        }),
        None,
        &[],
    )?;
    assert!(matches!(settlement, AppliedProviderEvent::Effects(effects)
        if effects.iter().any(|effect| matches!(effect,
            AppliedProviderEvent::Update(SessionUpdate::TurnStatus { message: None })
        ))
    ));
    assert_eq!(*writer.commits().borrow(), commits_before);

    // Re-enable SQLite for the single batched settlement commit.
    writer.connection()?.authorizer(
        None::<fn(rusqlite::hooks::AuthContext<'_>) -> rusqlite::hooks::Authorization>,
    )?;
    owner_fixture_connection(&session_state).authorizer(
        None::<fn(rusqlite::hooks::AuthContext<'_>) -> rusqlite::hooks::Authorization>,
    )?;

    exchange.finish(crate::session::ExchangeOutcome::Complete, 82)?;
    session_state.store.save_event_exchange_close(&exchange)?;
    assert_eq!(*writer.commits().borrow(), commits_before + 1);
    let notices = forge_history::notice::current_for_exchanges(
        owner_fixture_connection(&session_state),
        &[exchange.id.parse().unwrap()],
    )?;
    let notice = notices
        .iter()
        .find(|notice| notice.heading == "Interacted with Scout")
        .context("missing settled interaction")?;
    assert_eq!(
        notice.turn_id,
        Some(address.scope.turn_id.as_str().parse().unwrap())
    );
    assert!(notice.body.is_some());

    let reopened = session_state
        .store
        .load_exchange(&exchange.id)?
        .context("settled exchange")?;
    assert_eq!(reopened.state(), ExchangeState::Complete);
    let (_, retained_tool, _) = reopened
        .tool_history_record(&call)
        .context("settled tool")?;
    assert_eq!(retained_tool.title, "Run check");
    assert_eq!(
        retained_tool.state(),
        forge_exchange::turn::ToolState::Completed
    );
    assert!(retained_tool.output.is_empty());
    let (_, response) = reopened.response().context("settled response")?;
    assert_eq!(response.text(), "Final answer.");
    Ok(())
}

#[test]
fn post_settlement_native_events_are_dropped_cleanly_without_patching_sqlite() -> Result<()> {
    use forge_provider_api::{
        InspectableArguments, ItemCompletion, ItemEvent, ItemId, ItemStart, TextUpdate,
        ToolCompletion, ToolDescriptor, ToolItemEvent, ToolOutcome, TurnEvent, TurnResult,
        turn::{TurnCompletionReason, TurnStarted},
    };

    let workspace = tempfile::tempdir()?;
    let data = tempfile::tempdir()?;
    let mut session_state = fixture_state(workspace.path(), data.path());
    session_state.clock = Arc::new(FixedClock(10));

    let mut settled = crate::history::test::running_exchange("settled");
    settled.session_id.clone_from(&session_state.session.id);
    settled
        .agent_id
        .clone_from(&session_state.session.primary_agent_id);
    session_state
        .store
        .save_allocated_exchange_opening(&mut settled, None, None)?;
    let address = crate::history::test::allocate_fixture_turn(&session_state.store, &settled, 1)?;
    let scope = address.scope.clone().into();
    let start = crate::session::fixture::start(
        &mut settled,
        &scope,
        &ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Started(TurnStarted::new(1)),
        },
    )?
    .context("start")?;
    session_state
        .store
        .stage_root_native_turn_start(&mut settled, &start, &[], None, None)?;
    let receipt = crate::session::provider::test_support::completed_turn(
        address.scope.clone(),
        TurnResult::new(
            forge_exchange::turn::TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
            5,
            None,
            vec![],
            vec![],
            None,
        )?,
    )?;
    let terminal = settled
        .prepare_terminal_turn(&address, &receipt, 5)?
        .context("terminal")?;
    settled.apply_terminal_turn(&terminal);
    settled.finish(crate::session::ExchangeOutcome::Complete, 6)?;
    session_state.store.save_event_exchange_close(&settled)?;
    session_state.reconcile_timeline()?;

    let writer = crate::history::writer::HistoryWriter::for_root(data.path())?;
    let commits_before = *writer.commits().borrow();

    // Late tool/item/turn events for the settled exchange must not fail or commit to SQLite.
    let late_item = ItemId::new("late-tool")?;
    for event in [
        ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: late_item.clone(),
            event: ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                name: "exec".into(),
                title: "Late tool".into(),
                semantics: Default::default(),
                arguments: InspectableArguments::absent(),
            })),
        },
        ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: late_item.clone(),
            event: ItemEvent::Tool {
                event: ToolItemEvent::Output(TextUpdate::Append("late".into())),
            },
        },
        ProviderEvent::Item {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            item_id: late_item,
            event: ItemEvent::Completed(ItemCompletion::CommandExecution(ToolCompletion {
                outcome: ToolOutcome::Succeeded,
                descriptor: None,
                output: None,
                changes: Default::default(),
            })),
        },
        ProviderEvent::Turn {
            thread_id: address.thread_id.clone(),
            turn_id: address.turn_id.clone(),
            event: TurnEvent::Started(TurnStarted::new(999)),
        },
    ] {
        let native =
            crate::session::provider::test_support::native_event(address.scope.clone(), event);
        assert!(
            session_state
                .observe_session_event(QueueItem::Event(native))?
                .is_empty()
        );
    }

    assert_eq!(*writer.commits().borrow(), commits_before);
    let reopened = session_state
        .store
        .load_exchange(&settled.id)?
        .context("settled exchange")?;
    assert_eq!(reopened.tools().count(), 0);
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
        source_locations: Default::default(),
        data_root: data_root.to_string_lossy().into_owned(),
        permission_file: None,
        workspace: workspace.to_string_lossy().into_owned(),
        client_id: client.into(),
        provider: ProviderLaunch {
            kind: forge_provider_fixtures::catalog()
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
