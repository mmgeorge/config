use forge_provider_api::{
    AgentMessageStart, CheckpointId, ItemEvent, ItemId, ItemStart, MessageClassification,
    MessageItemEvent, ProviderEvent, TurnEvent, TurnId, TurnResult, TurnUsageReport, UsageReportId,
    turn::{TurnCompletionReason, TurnStarted},
};

use crate::{
    exchange::{ExchangeOutcome, ExchangeState},
    storage::test::session as fixture_session,
    turn::{TurnOutcome, test_support},
};

use super::super::{
    exchange::ExchangeOwner,
    fork::{self, Boundary},
    schema,
    session::{self, ForkState, SessionRow},
    turn::resolve_native,
};
use super::*;

#[test]
fn ordinary_message_writes_use_the_same_version_as_the_exchange() -> Result<()> {
    use crate::session::SessionStore;

    let directory = tempfile::tempdir()?;
    let root = directory.path();
    let mut store = SqliteStore::open(root)?;
    store.save_session(&fixture_session("session", "/workspace"))?;
    store.lock_session("session", "owner")?;
    let mut exchange = crate::storage::test::running_exchange("1");
    store.save_event_exchange_opening(&exchange)?;
    assert!(store.has_current_root_exchange("session")?);
    assert_eq!(
        store
            .exchange_id_in_state("session", ExchangeState::Running)?
            .as_deref(),
        Some("1")
    );

    let address = first_turn_address(&exchange)?;
    let owner = TurnOwner {
        session_id: "session",
        exchange_id: "1",
        turn_id: address.scope.turn_id.as_str(),
    };
    let transaction = store.connection_mut().transaction()?;
    owner.request(&transaction, 9)?;
    transaction.commit()?;
    let frontier = store
        .latest_exchange_frontier("session")?
        .context("exchange frontier missing")?;
    assert_eq!(frontier.turn_count, 0);
    assert!(frontier.last_turn.is_none());

    let scope = address.scope.clone().into();
    let start = exchange
        .observe_provider_evidence(
            &scope,
            &ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Started(TurnStarted::new(10)),
            },
            10,
            Vec::new(),
        )?
        .turn_start
        .context("missing initial start")?;
    assert!(store.save_native_turn_start(&exchange, &start)?);
    let frontier = store
        .latest_exchange_frontier("session")?
        .context("exchange frontier missing")?;
    assert_eq!(frontier.turn_count, 1);
    assert_eq!(frontier.last_turn.as_ref(), Some(&address));
    let failure = forge_provider_api::ProviderFailure::new(
        forge_provider_api::ProviderOperation::TurnStart,
        forge_provider_api::ProviderFailureKind::RateLimited,
    );
    let metadata = exchange
        .observe_provider_evidence(
            &scope,
            &ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Error { error: failure },
            },
            10,
            Vec::new(),
        )?
        .turn_metadata
        .context("missing turn diagnostic")?;
    store.save_turn_metadata(&exchange, &metadata)?;
    let item_id = ItemId::new("message")?;
    let event = |event| ProviderEvent::Item {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        item_id: item_id.clone(),
        event,
    };
    let started = exchange
        .observe_provider_evidence(
            &scope,
            &event(ItemEvent::Started(ItemStart::AgentMessage(
                AgentMessageStart {
                    text: "first".to_owned().into(),
                    classification: MessageClassification::Unclassified,
                },
            ))),
            11,
            Vec::new(),
        )?
        .message
        .context("missing message start")?;
    assert!(store.save_addressed_item_admission(&exchange, Some(&started), None)?);
    let appended = exchange
        .observe_provider_evidence(
            &scope,
            &event(ItemEvent::Message {
                event: MessageItemEvent::Delta(" second".to_owned()),
            }),
            12,
            Vec::new(),
        )?
        .message
        .context("missing message append")?;
    store.save_message_append(
        &exchange,
        appended.append().context("append missing body")?.clone(),
    )?;
    store.settle_write_behind();
    assert!(store.write_behind_failure("session").is_none());
    let item =
        item::resolve(store.connection(), owner, &item_id)?.context("missing retained item")?;
    let message = MessageOwner {
        turn: owner,
        item_id: &item.id,
    };
    assert_eq!(
        message.body(store.connection(), i64::MAX)?.byte_end,
        "first second".len()
    );

    let completed = crate::provider::test_support::completed_turn(
        address.scope.clone(),
        TurnResult::new(
            TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
            18,
            None,
            Vec::new(),
            Vec::new(),
            None,
        )?,
    )?;
    let terminal = exchange
        .prepare_terminal_turn(&address, &completed, 19)?
        .context("missing prepared terminal edit")?;
    store.save_terminal_turn(&exchange, &terminal)?;
    assert!(store.settled_terminal_replay("session", &address, &completed)?);
    exchange.apply_terminal_turn(&terminal);
    exchange.commit_begin_finalization(ExchangeOutcome::Complete, 20, |exchange, _| {
        store.save_event_finalization(exchange, 20)
    })?;
    assert_eq!(
        store
            .exchange_id_in_state("session", ExchangeState::Finalizing)?
            .as_deref(),
        Some("1")
    );
    exchange.commit_finish(ExchangeOutcome::Complete, 21, |exchange, _| {
        store.save_event_exchange_close(exchange)
    })?;
    assert_eq!(
        store
            .exchange_id_in_state("session", ExchangeState::Complete)?
            .as_deref(),
        Some("1")
    );
    let recovered = store
        .load_exchange(&exchange.id)?
        .context("missing finished exchange")?;
    let recovered_turn = recovered
        .turn_by_address(&address)
        .context("missing finished turn")?;
    assert_eq!(recovered_turn.errors(), &[failure]);
    assert_eq!(recovered_turn.completed(), Some(&completed));
    assert_eq!(recovered_turn.messages()[0].text(), "first second");
    assert!(store.provider_turn_settled("session", &address)?);
    assert_eq!(
        store.settled_turn_owner("session", &address)?.as_deref(),
        Some("1")
    );
    assert!(store.load_provider_exchange("session", &address)?.is_some());
    let late_failure = forge_provider_api::ProviderFailure::new(
        forge_provider_api::ProviderOperation::TurnStart,
        forge_provider_api::ProviderFailureKind::Protocol,
    );
    let event = TurnEvent::Error {
        error: late_failure,
    };
    assert!(matches!(
        store.save_settled_turn_metadata("session", &address, &event, 22)?,
        crate::storage::SettledTurnMetadata::Committed { exchange_id, turn_id, .. }
            if exchange_id == "1" && turn_id == recovered_turn.id()
    ));
    assert!(matches!(
        store.save_settled_turn_metadata("session", &address, &event, 23)?,
        crate::storage::SettledTurnMetadata::Duplicate
    ));
    let recovered = store
        .load_exchange_metadata(&exchange.id)?
        .context("missing finished exchange")?;
    assert_eq!(
        recovered.turn_by_address(&address).unwrap().errors(),
        &[failure, late_failure]
    );
    let projected = store
        .indexed_transcript_summary("session", &exchange.id, &Default::default())?
        .context("missing refreshed closed summary")?;
    let notice_ids: Vec<_> = projected
        .entry
        .block
        .iter()
        .filter_map(|block| {
            block
                .text
                .rows()
                .any(|line| line.contains("Provider turn error:"))
                .then_some(block.id.0.as_str())
        })
        .collect();
    let mut notices = store.connection().prepare(
        "SELECT 'notice:' || id FROM notice WHERE exchange_id = ?1 AND kind = 5
         ORDER BY source_event_id, source_relative_position, introduction_event_id",
    )?;
    let stored_ids = notices
        .query_map([super::super::admission::row_id(&exchange.id)?], |row| {
            row.get::<_, String>(0)
        })?
        .collect::<rusqlite::Result<Vec<_>>>()?;
    assert_eq!(stored_ids.len(), 2);
    assert_eq!(notice_ids, stored_ids);
    drop(notices);
    let usage = TurnUsageReport::timing(UsageReportId::new("late-native-usage")?, 23, 3);
    assert!(matches!(
        store.save_settled_usage("session", &address, &usage, 23, None)?,
        crate::storage::SettledUsage::Committed { exchange_id, turn_count: 1, .. } if exchange_id == "1"
    ));
    assert!(matches!(
        store.save_settled_usage("session", &address, &usage, 24, None)?,
        crate::storage::SettledUsage::Duplicate
    ));
    let recovered = store
        .load_exchange_metadata(&exchange.id)?
        .context("missing finished exchange")?;
    assert_eq!(recovered.metrics.history_reports().count(), 1);
    assert!(
        !crate::storage::state::version_directory(root, 106)
            .join("harness.sqlite3")
            .exists()
    );
    Ok(())
}

#[test]
fn late_native_collection_keeps_the_fork_cutoff() -> Result<()> {
    use crate::session::SessionStore;
    use crate::storage::SettledTerminal;

    let directory = tempfile::tempdir()?;
    let mut store = SqliteStore::open(directory.path())?;
    store.save_session(&fixture_session("session", "/workspace"))?;
    let mut exchange = crate::storage::test::running_exchange("1");
    store.save_event_exchange_opening(&exchange)?;
    let address = first_turn_address(&exchange)?;
    let scope = address.scope.clone().into();
    let start = exchange
        .observe_provider_evidence(
            &scope,
            &ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Started(TurnStarted::new(10)),
            },
            10,
            Vec::new(),
        )?
        .turn_start
        .context("missing native start")?;
    let owner = TurnOwner {
        session_id: "session",
        exchange_id: "1",
        turn_id: address.turn_id.as_str(),
    };
    let transaction = store.connection_mut().transaction()?;
    owner.request(&transaction, 9)?;
    commit_native_start(&transaction, owner.session_id, &start, None)?;
    let cutoff = owner.finish(
        &transaction,
        15,
        &TurnFinish {
            outcome: TurnOutcome::Interrupted,
            checkpoint_id: None,
            observed_duration_ms: Some(5),
            reported_duration_ms: None,
            cause: Some(super::super::turn::InterruptionCause::OwnerLost),
        },
    )?;
    transaction.commit()?;

    let receipt = crate::provider::test_support::completed_turn(
        address.scope.clone(),
        TurnResult::new(
            TurnOutcome::Interrupted,
            13,
            Some(3),
            Vec::new(),
            Vec::new(),
            None,
        )?,
    )?;
    assert!(matches!(
        store.save_settled_terminal_turn("session", &address, &receipt, 16)?,
        SettledTerminal::Committed { .. }
    ));
    assert!(store.settled_terminal_replay("session", &address, &receipt)?);
    let retained =
        lineage::turn_finish(store.connection(), owner.turn_id)?.context("turn finish was lost")?;
    assert_eq!(retained.event_id, cutoff);
    let recovered = store
        .load_exchange_metadata("1")?
        .context("exchange was lost")?;
    let turn = recovered
        .turn_by_address(&address)
        .context("missing original turn")?;
    assert_eq!(turn.completed_at_ms(), Some(15));
    assert_eq!(turn.completed(), Some(&receipt));
    Ok(())
}

#[test]
fn terminal_cutoff_commits_with_item_and_usage_evidence() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let objects = crate::storage::objects::ObjectStore::open(directory.path())?;
    let mut connection = Connection::open_in_memory()?;
    schema::initialize_current(&mut connection)?;
    let mut exchange = crate::storage::test::running_exchange("1");
    let address = first_turn_address(&exchange)?;
    let native_turn_id = TurnId::new("provider-turn-id")?;
    let start = exchange
        .observe_provider_evidence(
            &address.scope.clone().into(),
            &ProviderEvent::Turn {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                event: TurnEvent::Started(TurnStarted {
                    started_at_ms: 10,
                    native_turn_id: Some(native_turn_id.clone()),
                }),
            },
            10,
            Vec::new(),
        )?
        .turn_start
        .context("missing positive turn start")?;
    let native_item = ItemId::new("native-message")?;
    let item_event = |event| ProviderEvent::Item {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        item_id: native_item.clone(),
        event,
    };
    let owner = TurnOwner {
        session_id: "session",
        exchange_id: "1",
        turn_id: address.scope.turn_id.as_str(),
    };

    let transaction = connection.transaction()?;
    let mut source = fixture_session(owner.session_id, "/workspace");
    source.provider_session_id = Some("native-source".to_owned());
    session::create(&transaction, &SessionRow::from_session(&source, None))?;
    ExchangeOwner {
        session_id: owner.session_id,
        exchange_id: owner.exchange_id,
    }
    .open(&transaction, 1, ExchangeState::Running)?;
    owner.request(&transaction, 9)?;
    commit_native_start(&transaction, owner.session_id, &start, None)?;
    let resolved = resolve_native(&transaction, owner.session_id, &native_turn_id)?
        .context("missing native turn mapping")?;
    assert_eq!(resolved.turn_id, owner.turn_id);
    assert!(resolve_native(&transaction, owner.session_id, &address.turn_id)?.is_none());
    let opening = exchange
        .observe_provider_evidence(
            &address.scope.clone().into(),
            &item_event(ItemEvent::Started(ItemStart::AgentMessage(
                AgentMessageStart {
                    text: Default::default(),
                    classification: MessageClassification::Unclassified,
                },
            ))),
            11,
            Vec::new(),
        )?
        .message
        .context("missing accepted message opening")?;
    commit_message(&transaction, &exchange, 11, &opening)?;
    let mut child = SessionRow::from_session(&fixture_session("child", "/workspace"), None);
    child.parent = session::SessionParent::Fork(owner.session_id.to_owned());
    let admitted = fork::admit(
        &transaction,
        &objects,
        owner.session_id,
        child,
        Boundary::Latest,
        None,
    )?;
    let pin = admitted.fork.and_then(|fork| fork.state);
    assert!(matches!(pin, Some(ForkState::WaitingForTurn { turn_id }) if turn_id == owner.turn_id));
    transaction.commit()?;

    let append = exchange
        .observe_provider_evidence(
            &address.scope.clone().into(),
            &item_event(ItemEvent::Message {
                event: MessageItemEvent::Delta("partial answer".into()),
            }),
            12,
            Vec::new(),
        )?
        .message
        .context("missing accepted message append")?;
    let checkpoint_id = CheckpointId::new("checkpoint")?;
    let completed = crate::provider::test_support::completed_turn(
        address.scope.clone(),
        TurnResult::new(
            TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
            18,
            Some(7),
            Vec::new(),
            vec![TurnUsageReport::timing(UsageReportId::new("final")?, 18, 7)],
            Some(checkpoint_id.clone()),
        )?,
    )?;
    let terminal = exchange
        .prepare_terminal_turn(&address, &completed, 20)?
        .context("missing prepared terminal edit")?;
    let edit = terminal
        .turn
        .streaming_messages()
        .next()
        .context("missing streaming message")?;
    let message = MessageOwner {
        turn: owner,
        item_id: &edit.id,
    };
    let transaction = connection.transaction()?;
    let error = commit_terminal(&transaction, owner.session_id, &terminal).unwrap_err();
    assert!(
        error
            .to_string()
            .contains("terminal message changed its retained predecessor")
    );
    transaction.rollback()?;
    assert!(lineage::turn_finish(&connection, owner.turn_id)?.is_none());
    assert!(usage::reports(&connection, owner, i64::MAX)?.is_empty());

    let transaction = connection.transaction()?;
    commit_message(&transaction, &exchange, 12, &append)?;
    let cutoff = commit_terminal(&transaction, owner.session_id, &terminal)?;
    assert_eq!(
        commit_terminal(&transaction, owner.session_id, &terminal)?,
        cutoff
    );
    super::super::timeline_manifest::seal(
        &transaction,
        &objects,
        1,
        &super::super::timeline_manifest::TimelineManifest {
            entries: Vec::new(),
        },
    )?;
    transaction.commit()?;
    let retained = lineage::turn_finish(&connection, owner.turn_id)?.context("missing finish")?;
    assert_eq!(retained.event_id, cutoff);
    assert_eq!(
        retained
            .details
            .context("missing finish details")?
            .checkpoint_id,
        Some(checkpoint_id.clone())
    );
    assert_eq!(usage::reports(&connection, owner, cutoff)?.len(), 1);
    assert!(message.verify_streaming(&connection, edit).is_err());
    let transaction = connection.transaction()?;
    let child = fork::advance_waiting(&transaction, &objects, "child", 21)?;
    let fork = child.fork.context("child lost its durable pin")?;
    assert_eq!(fork.event_id, Some(cutoff));
    assert!(matches!(fork.state, Some(ForkState::Preparing { point })
        if point.checkpoint_id.as_deref() == Some(checkpoint_id.as_str())));
    transaction.commit()?;
    Ok(())
}

fn first_turn_address(
    exchange: &crate::exchange::Exchange,
) -> Result<forge_provider_api::TurnAddress> {
    let mut address = test_support::address(exchange, "turn");
    address.scope.turn_id = TurnId::new("1")?;
    address.turn_id = address.scope.turn_id()?;
    Ok(address)
}
