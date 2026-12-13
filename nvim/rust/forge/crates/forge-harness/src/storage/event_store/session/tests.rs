#[cfg(test)]
use crate::storage::event_store::exchange::ExchangeFixture as _;
use forge_provider_api::{
    CheckpointId, TurnId,
    turn::{TurnCompletionReason, TurnOutcome},
};

use super::super::turn;
use super::*;
use crate::{
    session::{ContextUsage, SessionStore},
    storage::{SqliteStore, test::session},
};
use forge_harness_storage::session::row::publish_fork_boundary;

#[test]
fn ordinary_session_operations_use_current_history() -> Result<()> {
    let root = tempfile::tempdir()?;
    let workspace = root.path().to_str().context("fixture workspace is UTF-8")?;
    let mut events = SqliteStore::open(root.path())?;

    let mut original = session("shared-id", workspace);
    original.name.clear();
    events.lock_session(&original.id, "owner")?;
    events.save_session(&original)?;
    assert_eq!(events.list_session(Some(workspace))?.len(), 1);
    assert_eq!(events.list_user_session(Some(workspace))?.len(), 1);

    let mut owned = events.acquire_session_lease(&original.id, "owner")?;
    assert_eq!(owned.lease_owner.as_deref(), Some("owner"));
    let mut other = SqliteStore::open(root.path())?;
    assert!(other.acquire_session_lease(&original.id, "other").is_err());
    assert!(events.save_owned_session(&owned, "other").is_err());
    assert!(events.delete_session(&original.id).is_err());

    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    let history = crate::storage::writer::HistoryWriter::for_root(root.path())?;
    let deny_select = |request: AuthContext<'_>| {
        if request.action == AuthAction::Select {
            Authorization::Deny
        } else {
            Authorization::Allow
        }
    };
    let metadata = events.session_metadata_writer(&original.id, "owner")?;
    assert_eq!(metadata.published_name().as_deref(), Some(""));
    history.connection()?.authorizer(Some(deny_select))?;
    assert_eq!(
        events
            .change_automatic_session_name(&original.id, "owner", "", "automatic", 1)?
            .0,
        "automatic",
    );
    assert_eq!(metadata.published_name().as_deref(), Some("automatic"));
    history
        .connection()?
        .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
    assert_eq!(
        metadata.rename("user name", Some("automatic"), 2)?.name,
        "user name"
    );
    assert!(
        metadata
            .rename("stale generated name", Some("automatic"), 3)
            .is_err()
    );
    assert_eq!(metadata.published_name().as_deref(), Some("user name"));
    history.connection()?.authorizer(Some(deny_select))?;
    assert_eq!(
        events
            .change_automatic_session_name(&original.id, "owner", "automatic", "", 3)?
            .0,
        "user name",
    );
    assert_eq!(metadata.published_name().as_deref(), Some("user name"));
    history
        .connection()?
        .authorizer(None::<fn(AuthContext<'_>) -> Authorization>)?;
    owned.model = "new-model".into();
    owned.context_usage = ContextUsage::reported(15, 100);
    owned.updated_at_ms = 3;
    events.save_owned_session(&owned, "owner")?;
    let loaded = other
        .load_session(&original.id)?
        .context("event session is available")?;
    assert_eq!(loaded.name, "user name");
    assert_eq!(loaded.model, "new-model");
    assert!(loaded.context_usage.is_none());
    assert!(loaded.lease_owner.is_none());

    events.release_session_lease(&original.id, "owner")?;
    let claimed = other.acquire_session_lease(&original.id, "other")?;
    assert!(events.save_owned_session(&owned, "owner").is_err());
    assert!(metadata.rename("stale rename", None, 4).is_err());
    assert_eq!(claimed.lease_owner.as_deref(), Some("other"));
    other.release_session_lease(&original.id, "other")?;
    events.delete_session(&original.id)?;
    assert!(other.load_session(&original.id)?.is_none());
    assert!(other.list_session(None)?.is_empty());
    {
        assert!(events.event_session_tombstones()?.is_empty());
    }

    Ok(())
}

#[test]
fn subagent_task_name_survives_session_name_commands() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let workspace = directory
        .path()
        .to_str()
        .context("fixture workspace is UTF-8")?;
    let mut store = SqliteStore::open(directory.path())?;
    store.save_session(&session("root", workspace))?;
    let mut child = SessionRow::from_session(&session("child", workspace), None);
    child.name = "worker-1".into();
    child.parent = SessionParent::Subagent("root".into());
    {
        let transaction = store.connection.transaction()?;
        create(&transaction, &child)?;
        record::create_subagent(
            &transaction,
            &child,
            &record::tests::captured_profile(&child.provider)?,
        )?;
        transaction.commit()?;
    }
    store.acquire_session_lease("child", "owner")?;

    let error = store
        .session_metadata_writer("child", "owner")?
        .rename("user name", None, 2)
        .expect_err("subagent rename should preserve its task address");
    assert!(format!("{error:#}").contains("subagent task names are fixed at admission"));
    assert_eq!(
        store
            .change_automatic_session_name("child", "owner", "worker-1", "", 3)?
            .0,
        "worker-1"
    );
    Ok(())
}

#[test]
fn aside_forks_resolve_their_origin_name_when_reopened() -> Result<()> {
    use crate::session::ForkCreation;

    let directory = tempfile::tempdir()?;
    let workspace = directory
        .path()
        .to_str()
        .context("fixture workspace is UTF-8")?;
    let mut store = SqliteStore::open(directory.path())?;
    store.save_session(&session("source", workspace))?;
    let aside = store.event_session_fork(
        "source",
        &session("aside", workspace),
        ForkCreation::Aside {
            stops_at_compaction: false,
        },
        None,
        || Ok(()),
    )?;
    let fork = store.event_session_fork(
        &aside.id,
        &session("fork", workspace),
        ForkCreation::Fork {
            stops_at_compaction: false,
        },
        None,
        || Ok(()),
    )?;
    store.acquire_session_lease("source", "owner")?;
    store
        .session_metadata_writer("source", "owner")?
        .rename("Renamed origin", None, 2)?;

    let origin = store
        .load_session(&fork.id)?
        .and_then(|session| session.aside)
        .context("fork lost its aside origin")?;
    assert_eq!(origin.session_id, "source");
    assert_eq!(origin.session_name, "Renamed origin");
    Ok(())
}

#[test]
fn historical_fork_uses_committed_boundary_without_leasing_its_source() -> Result<()> {
    let root = tempfile::tempdir()?;
    let workspace = root.path().to_str().context("fixture workspace is UTF-8")?;
    let mut source_owner = SqliteStore::open(root.path())?;
    let mut source = session("source", workspace);
    source.provider_session_id = Some("native-source".into());
    source_owner.save_session(&source)?;
    source_owner.acquire_session_lease("source", "other-editor")?;
    source_owner.save_session(&session("unrelated", workspace))?;
    source_owner.save_session(&session("worker", workspace))?;
    let transaction = source_owner.connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, assigning_exchange_id) VALUES
           (1, 'source', 1, 1, 0, NULL), (2, 'unrelated', 1, 1, 0, NULL),
           (3, 'worker', 1, 1, 1, 2);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms,
                           finished_at_ms, provider_boundary_id)
           VALUES (1, 1, 'codex', 2, 2, 3, 'pinned-checkpoint');",
    )?;
    transaction.execute(
        "UPDATE exchange SET state = 3, closed_at_ms = 3 WHERE id = 1",
        [],
    )?;
    transaction.commit()?;

    let mut admission = SqliteStore::open(root.path())?;
    assert!(admission.acquire_session_lease("source", "editor").is_err());
    let child = session("fork", workspace);
    let admitted = admission.event_session_fork(
        "source",
        &child,
        crate::session::ForkCreation::Fork {
            stops_at_compaction: false,
        },
        Some(("1", "1", false)),
        || anyhow::bail!("checkpoint admission must not reserve live execution"),
    )?;
    let ProviderForkState::Preparing { point, .. } = admitted.provider_fork_state else {
        anyhow::bail!("the fork should prepare from its committed checkpoint");
    };
    assert_eq!(point.checkpoint_id.as_deref(), Some("pinned-checkpoint"));
    let child_exchanges: i64 = admission.connection.query_row(
        "SELECT count(*) FROM exchange WHERE session_id = ?1",
        [&child.id],
        |row| row.get(0),
    )?;
    assert_eq!(child_exchanges, 0);

    source_owner.connection.execute(
        "UPDATE exchange SET assigning_exchange_id = 1 WHERE id = 3",
        [],
    )?;
    // A running child agent never blocks a fork at a finished turn's checkpoint.
    let alongside = admission.event_session_fork(
        "source",
        &session("alongside", workspace),
        crate::session::ForkCreation::Fork {
            stops_at_compaction: false,
        },
        Some(("1", "1", false)),
        || anyhow::bail!("checkpoint admission must not reserve live execution"),
    )?;
    assert!(matches!(
        alongside.provider_fork_state,
        ProviderForkState::Preparing { .. }
    ));

    admission.acquire_session_lease("fork", "editor")?;
    admission.event_session_settle_fork("fork", "editor", &point, Ok("native-fork"), 4)?;
    let overrides = PortableSettings {
        lsp_tools: Some(false),
        ..PortableSettings::default()
    };
    let transaction = admission.connection.transaction()?;
    set_settings_overrides(&transaction, "fork", &overrides)?;
    transaction.commit()?;
    let idle = admission.event_session_fork(
        "fork",
        &session("idle", workspace),
        crate::session::ForkCreation::Fork {
            stops_at_compaction: false,
        },
        None,
        || anyhow::bail!("the original checkpoint is available while the fork is idle"),
    )?;
    assert_eq!(
        idle.provider_fork_state,
        ProviderForkState::Preparing {
            source_session_id: "source".into(),
            point: point.clone(),
        }
    );
    assert_eq!(
        settings_overrides(&admission.connection, "idle")?.and_then(|settings| settings.lsp_tools),
        Some(false)
    );
    admission.connection.execute_batch(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
         VALUES (4, 'fork', 1, 5, 0);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms,
                           started_at_ms, finished_at_ms)
         VALUES (2, 4, 'codex', 2, 5, 6, 7);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms,
                           finished_at_ms, provider_boundary_id)
         VALUES (3, 2, 'codex', 2, 2, 3, 'unrelated-checkpoint');
         UPDATE exchange SET state = 3, closed_at_ms = 3 WHERE id = 2;
         UPDATE turn SET started_at_ms = 2 WHERE id = 1;",
    )?;
    let mut usage_owners = Vec::new();
    admission.usage_turns("fork", false, |turn| {
        usage_owners.push((turn.session_id.to_owned(), turn.forked));
        Ok(())
    })?;
    assert_eq!(usage_owners, [("fork".to_owned(), true)]);
    let grandchild = session("grandchild", workspace);
    let error = admission
        .event_session_fork(
            "fork",
            &grandchild,
            crate::session::ForkCreation::Fork {
                stops_at_compaction: false,
            },
            Some(("2", "3", false)),
            || anyhow::bail!("a foreign address must not reserve the native head"),
        )
        .unwrap_err();
    assert!(
        error.to_string().contains("outside session fork"),
        "{error:#}"
    );
    assert!(admission.load_session("grandchild")?.is_none());
    let nested = admission.event_session_fork(
        "fork",
        &grandchild,
        crate::session::ForkCreation::Fork {
            stops_at_compaction: false,
        },
        Some(("1", "1", false)),
        || anyhow::bail!("an inherited checkpoint must not reserve live execution"),
    )?;
    assert_eq!(
        nested.provider_fork_state,
        ProviderForkState::Preparing {
            source_session_id: "fork".into(),
            point: crate::session::ProviderForkPoint {
                provider_session_id: Some("native-fork".into()),
                checkpoint_id: point.checkpoint_id,
            },
        }
    );
    Ok(())
}

#[test]
fn observations_use_only_current_session_evidence_and_honor_explicit_clears() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

    let source = session("source", "/workspace");
    create(&transaction, &SessionRow::from_session(&source, None))?;
    transaction.execute(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
         VALUES (1, 'source', 0, 1, 0), (2, 'source', 0, 2, 0)",
        [],
    )?;
    transaction.execute(
        "INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (1, 1, 'mock', 0, 1)",
        [],
    )?;
    transaction.authorizer(Some(|request: AuthContext<'_>| match request.action {
        AuthAction::Read {
            table_name: "session_event",
            ..
        } => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;

    let finish = |connection: &Connection, id: &str, boundary: &str| -> Result<()> {
        let finish = turn::TurnFinish {
            outcome: TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
            checkpoint_id: Some(CheckpointId::new(boundary)?),
            observed_duration_ms: None,
            reported_duration_ms: None,
            cause: None,
        };
        assert!(turn::record::settle(
            connection,
            turn::TurnOwner {
                session_id: "source",
                exchange_id: id,
                turn_id: id
            },
            3,
            Some(&turn::fixture::collected(&finish, 3)?),
            &finish,
        )?);
        Ok(())
    };
    finish(&transaction, "1", "first")?;
    observation::set_compaction_attempt(&transaction, "source", Some("1"))?;
    let fork = ForkLineage {
        parent_id: source.id.clone(),
        source_turn_id: Some(1),
        copied_native_history: false,
        state: Some(ForkState::Preparing {
            point: ProviderForkPoint {
                provider_session_id: Some("native".into()),
                checkpoint_id: Some("first".into()),
            },
        }),
    };
    create(
        &transaction,
        &SessionRow::from_session(&session("child", "/workspace"), Some(fork)),
    )?;
    let child = observation::load(&transaction, "child", Some("child-editor".into()))?;
    assert_eq!(child.lease_owner.as_deref(), Some("child-editor"));
    assert!(child.provider_checkpoint_id.is_none());
    assert!(child.last_compaction_turn.is_none());

    let current = observation::load(&transaction, "source", None)?;
    assert_eq!(current.provider_checkpoint_id.as_deref(), Some("first"));
    assert_eq!(current.last_compaction_turn.as_deref(), Some("1"));
    observation::set_checkpoint(&transaction, "source", None, 5)?;
    observation::set_compaction_attempt(&transaction, "source", None)?;
    assert!(
        observation::load(&transaction, "source", None)?
            .provider_checkpoint_id
            .is_none()
    );

    transaction.execute(
        "INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (2, 2, 'mock', 0, 6)",
        [],
    )?;
    finish(&transaction, "2", "after-rewind")?;
    assert_eq!(
        observation::load(&transaction, "source", None)?
            .provider_checkpoint_id
            .as_deref(),
        Some("after-rewind")
    );
    transaction.execute("UPDATE exchange SET retracted_at_ms = 7 WHERE id = 2", [])?;
    transaction.commit()?;

    let current = observation::load(&connection, "source", None)?;
    assert!(current.provider_checkpoint_id.is_none());
    assert!(current.last_compaction_turn.is_none());
    Ok(())
}

#[test]
fn settings_can_replace_only_a_provisional_native_conversation() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    let mut original = session("source", "/workspace");
    original.provider_session_id = Some("provisional".into());
    create(&transaction, &SessionRow::from_session(&original, None))?;
    let settings = SessionSettings::from(&original);
    set_settings(&transaction, "source", &settings, Some("native"), 2)?;
    admit_source_exchange(&transaction)?;
    let turn = turn::TurnOwner {
        session_id: "source",
        exchange_id: "1",
        turn_id: "1",
    };
    turn::fixture::admit(&transaction, turn, 3)?;
    turn::record::start(
        &transaction,
        turn,
        4,
        Some(&TurnId::new("native-turn")?),
        None,
    )?;
    assert!(set_settings(&transaction, "source", &settings, Some("replacement"), 5).is_err());
    assert!(set_settings(&transaction, "source", &settings, None, 5).is_err());
    set_settings(&transaction, "source", &settings, Some("native"), 6)?;
    transaction.commit()?;

    let row = get(&connection, "source")?.context("session should be active")?;
    assert_eq!(row.provider_thread_id.as_deref(), Some("native"));
    assert_eq!(row.updated_at_ms, 6);
    Ok(())
}

#[test]
fn targeted_updates_preserve_the_projection_and_tombstone() -> Result<()> {
    let mut connection = database()?;
    let mut original = session("source", "/workspace");
    original.model_label = Some("Selected model".into());
    original.resolved_model = Some("model-version".into());
    original.provider_session_id = Some("native".into());
    original.provider_checkpoint_id = Some("checkpoint".into());
    original.lease_owner = Some("editor".into());
    original.last_compaction_turn = Some("compacted-turn".into());

    let transaction = connection.transaction()?;
    create(&transaction, &SessionRow::from_session(&original, None))?;
    let other = session("other", "/other");
    create(&transaction, &SessionRow::from_session(&other, None))?;
    let task = Task::goal("Finish the work".into(), Default::default(), 2);
    set_task(&transaction, "source", Some(&task), 2)?;
    transaction.commit()?;

    rename(&connection, "source", "Renamed", 3)?;
    original.name = "Renamed".into();
    original.active_task = Some(task);
    original.effort = "high".into();
    original.updated_at_ms = 4;
    set_settings(
        &connection,
        "source",
        &SessionSettings::from(&original),
        original.provider_session_id.as_deref(),
        4,
    )?;
    assert_eq!(list(&connection, None)?[0].id, "source");
    assert_eq!(list(&connection, Some("/workspace"))?.len(), 1);

    let stored = get(&connection, "source")?.context("session should be active")?;
    let without_observations = stored.clone().into_session(
        SessionObservations::default(),
        record::InheritedContext::default(),
    );
    assert!(without_observations.lease_owner.is_none());
    assert!(without_observations.provider_checkpoint_id.is_none());
    assert!(without_observations.context_usage.is_none());
    assert!(without_observations.last_compaction_turn.is_none());
    let projected = stored.into_session(
        SessionObservations {
            lease_owner: original.lease_owner.clone(),
            provider_checkpoint_id: original.provider_checkpoint_id.clone(),
            last_compaction_turn: original.last_compaction_turn.clone(),
        },
        record::InheritedContext::default(),
    );
    assert_eq!(
        serde_json::to_value(projected)?,
        serde_json::to_value(original)?
    );

    assert!(mark_deleted(&connection, "source", 5)?);
    assert!(!mark_deleted(&connection, "source", 6)?);
    assert!(get(&connection, "source")?.is_none());
    assert!(list(&connection, Some("/workspace"))?.is_empty());
    assert!(rename(&connection, "source", "Stale name", 7).is_err());
    let tombstone: (bool, String, i64) = connection.query_row(
        "SELECT deleted, name, updated_at_ms FROM session WHERE id = 'source'",
        [],
        |row| Ok((row.get(0)?, row.get(1)?, row.get(2)?)),
    )?;
    assert_eq!(tombstone, (true, "Renamed".into(), 5));
    Ok(())
}

#[test]
fn fork_publishes_only_the_pinned_finish_and_retries_native_failure() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    let mut source = session("source", "/workspace");
    source.provider_session_id = Some("native".into());
    create(&transaction, &SessionRow::from_session(&source, None))?;
    transaction.execute_batch(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
           VALUES (1, 'source', 1, 1, 0);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
           VALUES (1, 1, 'codex', 1, 2);",
    )?;
    let fork = ForkLineage {
        parent_id: "source".into(),
        source_turn_id: Some(1),
        copied_native_history: false,
        state: Some(ForkState::WaitingForTurn {
            turn_id: "1".into(),
        }),
    };
    create(
        &transaction,
        &SessionRow::from_session(&session("child", "/workspace"), Some(fork)),
    )?;
    transaction.commit()?;

    let transaction = connection.transaction()?;
    let waiting = super::super::fork::advance_waiting(&transaction, "child", 3, false)?;
    assert!(matches!(
        waiting.fork.and_then(|fork| fork.state),
        Some(ForkState::WaitingForTurn { turn_id }) if turn_id == "1"
    ));
    transaction.execute_batch(
        "UPDATE turn SET state = 2, finished_at_ms = 4,
            provider_boundary_id = 'pinned-checkpoint' WHERE id = 1;
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms,
                           provider_boundary_id)
           VALUES (2, 1, 'codex', 2, 5, 6, 'newer-checkpoint');",
    )?;
    let point = ProviderForkPoint {
        provider_session_id: Some("native".into()),
        checkpoint_id: Some("pinned-checkpoint".into()),
    };
    assert!(publish_fork_boundary(&transaction, "child", 2, point.clone(), 6).is_err());
    let child = super::super::fork::advance_waiting(&transaction, "child", 6, false)?;
    let fork = child.fork.context("child should have lineage")?;
    assert_eq!(fork.source_turn_id, Some(1));
    assert_eq!(
        fork.state,
        Some(ForkState::Preparing {
            point: point.clone()
        })
    );
    transaction.commit()?;
    let transaction = connection.transaction()?;
    settle_native_fork(
        &transaction,
        "child",
        &point,
        NativeForkOutcome::Failed {
            message: "Provider disconnected".into(),
        },
        7,
    )?;
    transaction.commit()?;
    let child = get(&connection, "child")?.context("child should be active")?;
    assert_eq!(
        child.fork.and_then(|fork| fork.state),
        Some(ForkState::Failed {
            point: point.clone(),
            message: "Provider disconnected".into()
        }),
    );
    let transaction = connection.transaction()?;
    assert!(
        settle_native_fork(
            &transaction,
            "child",
            &ProviderForkPoint::default(),
            NativeForkOutcome::Ready {
                provider_thread_id: "stale-native"
            },
            8,
        )
        .is_err()
    );
    settle_native_fork(
        &transaction,
        "child",
        &point,
        NativeForkOutcome::Ready {
            provider_thread_id: "child-native",
        },
        8,
    )?;
    mark_deleted(&transaction, "source", 9)?;
    transaction.commit()?;

    let child = get(&connection, "child")?.context("child should be active")?;
    assert_eq!(child.provider_thread_id.as_deref(), Some("child-native"));
    let fork = child
        .fork
        .context("child should retain its native-copy status")?;
    assert_eq!(fork.source_turn_id, Some(1));
    assert!(fork.copied_native_history);
    let copied_count: i64 = connection.query_row(
        "SELECT count(*) FROM exchange WHERE session_id = 'child'",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(copied_count, 0);
    Ok(())
}

fn admit_source_exchange(connection: &Connection) -> Result<()> {
    super::super::exchange::ExchangeOwner {
        session_id: "source",
        exchange_id: "1",
    }
    .open(connection, 1, crate::exchange::ExchangeState::Running)?;
    Ok(())
}

#[expect(
    clippy::disallowed_methods,
    reason = "exercise session rows against an isolated event database"
)]
fn database() -> Result<Connection> {
    let mut connection = Connection::open_in_memory()?;
    connection.pragma_update(None, "foreign_keys", true)?;
    super::super::schema::initialize_current(&mut connection)?;
    Ok(connection)
}
