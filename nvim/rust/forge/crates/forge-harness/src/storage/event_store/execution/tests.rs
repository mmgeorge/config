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
    fork,
    schema,
    session::{self, ForkState, SessionRow},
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
    super::super::turn::fixture::admit(&transaction, owner, 9)?;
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
    assert!(store.save_native_turn_start(&exchange, &start, &[])?);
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
                event: TurnEvent::Error {
                    error: failure,
                    message: None,
                },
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
    assert!(appended.append().is_some());
    assert!(store.history_write_failure("session").is_none());
    let byte_end: usize = store.connection().query_row(
        "SELECT text_end_byte FROM exchange_text WHERE turn_id = ?1 AND native_item_id = ?2",
        rusqlite::params![owner.turn_id, item_id.as_str()],
        |row| row.get(0),
    )?;
    assert_eq!(byte_end, 0);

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
    store.save_terminal_turn(&exchange, &terminal, &[])?;
    assert!(store.settled_terminal_replay("session", &address, &completed)?);
    exchange.apply_terminal_turn(&terminal);
    exchange.commit_begin_finalization(ExchangeOutcome::Complete, 20, |exchange, _| {
        store.save_event_finalization(exchange, 20)
    })?;
    assert_eq!(
        store
            .exchange_id_in_state("session", ExchangeState::Running)?
            .as_deref(),
        Some("1")
    );
    let finalizing = store
        .load_exchange_metadata("1")?
        .context("closing exchange is missing")?;
    assert_eq!(finalizing.state(), ExchangeState::Finalizing);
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
    assert_eq!(
        recovered_turn.state(),
        crate::turn::TurnState::Finished {
            outcome: completed.result().outcome(),
        }
    );
    assert_eq!(
        recovered_turn.completed_at_ms(),
        Some(completed.result().completed_at_ms())
    );
    assert_eq!(
        recovered_turn.provider_boundary(),
        completed.result().checkpoint_id()
    );
    assert_eq!(recovered_turn.messages()[0].text(), "first second");
    assert!(store.provider_turn_settled("session", &address)?);
    assert_eq!(
        store
            .event_settled_turn_owner("session", &address)?
            .as_deref(),
        Some("1")
    );
    assert!(store.load_exchange_metadata(&exchange.id)?.is_some());
    let late_failure = forge_provider_api::ProviderFailure::new(
        forge_provider_api::ProviderOperation::TurnStart,
        forge_provider_api::ProviderFailureKind::Protocol,
    );
    let event = TurnEvent::Error {
        error: late_failure,
        message: Some("first live diagnostic".into()),
    };
    assert!(matches!(
        store.save_settled_turn_metadata("session", &address, &event, 22)?,
        crate::storage::SettledTurnMetadata::Committed { exchange_id, turn_id, .. }
            if exchange_id == "1" && turn_id == recovered_turn.id()
    ));
    let reworded = TurnEvent::Error {
        error: late_failure,
        message: Some("reworded live diagnostic".into()),
    };
    assert!(matches!(
        store.save_settled_turn_metadata("session", &address, &reworded, 23)?,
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
         ORDER BY display_at_ms, id",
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
        store.save_settled_usage("session", &address, &usage)?,
        crate::storage::SettledUsage::Committed { exchange_id, turn_count: 1, .. } if exchange_id == "1"
    ));
    assert!(matches!(
        store.save_settled_usage("session", &address, &usage)?,
        crate::storage::SettledUsage::Duplicate
    ));
    let retained_reports = super::super::usage::reports(store.connection(), owner)?;
    assert_eq!(retained_reports, [usage]);
    assert!(
        !crate::storage::state::version_directory(root, 106)
            .join("harness.sqlite3")
            .exists()
    );
    Ok(())
}

/// Settle a started turn before the provider collects its native receipt.
fn settle_before_collection(
    store: &mut SqliteStore,
    outcome: TurnOutcome,
    cause: Option<super::super::turn::InterruptionCause>,
) -> Result<forge_provider_api::TurnAddress> {
    use crate::session::SessionStore;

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
    super::super::turn::fixture::admit(&transaction, owner, 9)?;
    commit_native_start(&transaction, owner.session_id, &start, None)?;
    assert!(super::super::turn::record::settle(
        &transaction,
        owner,
        15,
        None,
        &TurnFinish {
            outcome,
            checkpoint_id: None,
            observed_duration_ms: Some(5),
            reported_duration_ms: None,
            cause,
        },
    )?);
    transaction.commit()?;
    Ok(address)
}

/// Keep live failure wording outside the receipt digest and persisted retry facts.
#[tokio::test]
async fn provider_error_message_does_not_change_late_settlement() -> Result<()> {
    use forge_provider_api::{
        BindingId, CompletedTurn, ProviderFailure, ProviderFailureKind, ProviderOperation,
        events, turn::RetryDecision,
    };
    use crate::storage::SettledTerminal;

    let directory = tempfile::tempdir()?;
    let mut store = SqliteStore::open(directory.path())?;
    let error = ProviderFailure::new(ProviderOperation::TurnStart, ProviderFailureKind::Unknown);
    let retry = RetryDecision::NotAllowed;
    let outcome = TurnOutcome::Failed { error, retry };
    let address = settle_before_collection(&mut store, outcome, None)?;
    let receipt = async |message: &str| -> Result<CompletedTurn> {
        let (sink, mut stream) = events::channel(BindingId::new("test")?, address.scope.clone());
        let publisher = sink.turn_publisher(address.clone())?;
        publisher.start_handle().observed(10).await?;
        stream.recv().await?.context("missing turn start")?;
        let result = TurnResult::new(outcome, 13, Some(3), vec![], vec![], None)?
            .with_failure_message(Some(message.to_owned()));
        Ok(publisher.completed(result, 16).await?)
    };
    let first = receipt("unfamiliar Ω").await?;
    let second = receipt("reworded failure").await?;
    assert_eq!(first.result().failure_message(), Some("unfamiliar Ω"));
    assert_eq!(second.result().failure_message(), Some("reworded failure"));
    assert_eq!(first, second);
    let bytes = serde_json::to_vec(&first)?;
    assert_eq!(bytes, serde_json::to_vec(&second)?);
    let saved: CompletedTurn = serde_json::from_slice(&bytes)?;
    assert_eq!(saved.result().failure_message(), None);
    assert_eq!(saved.result().outcome(), outcome);

    let failure_json = |store: &SqliteStore| {
        store.connection().query_row(
            "SELECT failure_json FROM turn WHERE id = 1",
            [],
            |row| row.get::<_, String>(0),
        )
    };
    let expected = serde_json::to_string(&(error, retry))?;
    assert_eq!(failure_json(&store)?, expected);
    assert!(matches!(
        store.save_settled_terminal_turn("session", &address, &first, 16)?,
        SettledTerminal::Committed { .. }
    ));
    assert!(store.settled_terminal_replay("session", &address, &second)?);
    assert!(store.settled_terminal_replay("session", &address, &saved)?);
    assert_eq!(failure_json(&store)?, expected);
    Ok(())
}

#[test]
fn late_native_collection_keeps_the_finish_and_adds_the_fork_boundary() -> Result<()> {
    use crate::storage::SettledTerminal;

    let directory = tempfile::tempdir()?;
    let mut store = SqliteStore::open(directory.path())?;
    let address = settle_before_collection(
        &mut store,
        TurnOutcome::Interrupted,
        Some(super::super::turn::InterruptionCause::OwnerLost),
    )?;
    let owner = TurnOwner {
        session_id: "session",
        exchange_id: "1",
        turn_id: address.turn_id.as_str(),
    };

    let checkpoint = CheckpointId::new("late-native-boundary")?;
    let receipt = crate::provider::test_support::completed_turn(
        address.scope.clone(),
        TurnResult::new(
            TurnOutcome::Interrupted,
            13,
            Some(3),
            Vec::new(),
            Vec::new(),
            Some(checkpoint.clone()),
        )?,
    )?;
    assert!(matches!(
        store.save_settled_terminal_turn("session", &address, &receipt, 16)?,
        SettledTerminal::Committed { .. }
    ));
    assert!(store.settled_terminal_replay("session", &address, &receipt)?);
    let (finished_at_ms, finish) =
        super::super::turn::record::retained_finish(store.connection(), owner)?
            .context("turn finish was lost")?;
    assert_eq!(finished_at_ms, 15);
    assert_eq!(finish.outcome, TurnOutcome::Interrupted);
    assert_eq!(
        finish.cause,
        Some(super::super::turn::InterruptionCause::OwnerLost)
    );
    assert_eq!(finish.observed_duration_ms, Some(5));
    assert_eq!(finish.reported_duration_ms, Some(3));
    let recovered = store
        .load_exchange_metadata("1")?
        .context("exchange was lost")?;
    let turn = recovered
        .turn_by_address(&address)
        .context("missing original turn")?;
    assert_eq!(turn.completed_at_ms(), Some(15));
    assert_eq!(turn.provider_boundary(), Some(&checkpoint));
    assert_eq!(turn.duration_ms(), Some(3));
    Ok(())
}

#[test]
fn terminal_writes_and_confirmed_sends_commit_together() -> Result<()> {
    use super::super::{pending_messages, turn::record};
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
    super::super::turn::fixture::admit(&transaction, owner, 9)?;
    commit_native_start(&transaction, owner.session_id, &start, None)?;
    let saved_native_turn_id: String = transaction.query_row(
        "SELECT native_turn_id FROM turn WHERE id = ?1 AND exchange_id = ?2",
        [owner.turn_id, owner.exchange_id],
        |row| row.get(0),
    )?;
    assert_eq!(saved_native_turn_id, native_turn_id.as_str());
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
    // Admission no longer pins a running turn; save the waiting child an earlier host admitted.
    let mut child = SessionRow::from_session(&fixture_session("child", "/workspace"), None);
    child.parent = session::SessionParent::Fork(owner.session_id.to_owned());
    child.fork = Some(session::ForkLineage {
        parent_id: owner.session_id.to_owned(),
        source_turn_id: Some(owner.turn_id.parse()?),
        copied_native_history: false,
        state: Some(ForkState::WaitingForTurn {
            turn_id: owner.turn_id.to_owned(),
        }),
    });
    session::create(&transaction, &child)?;
    let pending = pending_messages::PendingMessage::prepare(
        "owed-input".into(),
        owner.session_id.into(),
        &crate::provider::ProviderInput::from_user_text("continued work"),
    )?;
    pending_messages::enqueue(&transaction, &pending)?;
    transaction.commit()?;

    exchange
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
    let checkpoint_id = CheckpointId::new(native_turn_id.as_str())?;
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
    let transaction = connection.transaction()?;
    pending_messages::remove(&transaction, owner.session_id, "owed-input")?;
    transaction.execute(
        "UPDATE exchange_text SET native_item_id = 'different-item' WHERE item_id = ?1",
        [&edit.id],
    )?;
    let error = commit_terminal(&transaction, owner.session_id, &terminal).unwrap_err();
    assert!(
        error
            .to_string()
            .contains("terminal message changed its committed predecessor")
    );
    transaction.rollback()?;
    assert!(record::retained_finish(&connection, owner)?.is_none());
    assert!(usage::reports(&connection, owner)?.is_empty());
    assert_eq!(
        pending_messages::load_for_recipient(&connection, owner.session_id)?.len(),
        1
    );

    let transaction = connection.transaction()?;
    pending_messages::remove(&transaction, owner.session_id, "owed-input")?;
    commit_terminal(&transaction, owner.session_id, &terminal)?;
    transaction.commit()?;
    let (finished_at, retained) =
        record::retained_finish(&connection, owner)?.context("missing finish")?;
    assert_eq!(finished_at, 18);
    assert_eq!(retained.checkpoint_id, Some(checkpoint_id.clone()));
    assert_eq!(usage::reports(&connection, owner)?.len(), 1);
    assert!(pending_messages::load_for_recipient(&connection, owner.session_id)?.is_empty());
    let (state, body): (i64, String) = connection.query_row(
        "SELECT state, body FROM exchange_text WHERE turn_id = ?1 AND item_id = ?2",
        rusqlite::params![owner.turn_id, edit.id],
        |row| Ok((row.get(0)?, row.get(1)?)),
    )?;
    assert_eq!((state, body.as_str()), (1, "partial answer"));
    let transaction = connection.transaction()?;
    let child = fork::advance_waiting(&transaction, "child", 21, false)?;
    let fork = child.fork.context("child lost its durable pin")?;
    assert_eq!(fork.source_turn_id, Some(owner.turn_id.parse()?));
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
