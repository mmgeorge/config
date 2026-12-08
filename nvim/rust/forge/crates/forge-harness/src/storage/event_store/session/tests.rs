use forge_provider_api::{
    CheckpointId, TurnId,
    turn::{TurnCompletionReason, TurnOutcome},
};

use super::*;
use crate::{
    session::SessionStore,
    storage::{SqliteStore, test::session},
};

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

    events.initialize_session_name(&original.id, "owner", "automatic")?;
    let metadata = events.session_metadata_writer(&original.id, "owner")?;
    assert_eq!(
        metadata.rename("user name", Some("automatic"), 2)?.name,
        "user name"
    );
    assert_eq!(
        events
            .release_session_name(&original.id, "owner", "automatic")?
            .name,
        "user name",
    );
    owned.model = "new-model".into();
    owned.context_usage = ContextUsage::reported(15, 100);
    owned.updated_at_ms = 3;
    events.save_owned_session(&owned, "owner")?;
    let loaded = other
        .load_session(&original.id)?
        .context("event session is available")?;
    assert_eq!(loaded.name, "user name");
    let rename_events: i64 = events.connection.query_row(
        "SELECT count(*) FROM session_event WHERE session_id = ?1 AND kind = 'session_renamed'",
        [&original.id],
        |row| row.get(0),
    )?;
    assert_eq!(rename_events, 0);
    assert_eq!(loaded.model, "new-model");
    assert_eq!(loaded.context_usage, owned.context_usage);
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
            "child",
            &record::SubagentSelection {
                profile: "worker".into(),
                model_id: "mock".into(),
                service_tier: ServiceTier::Standard,
            },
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
            .release_session_name("child", "owner", "worker-1")?
            .name,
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
        ForkCreation::Aside,
        None,
        || Ok(()),
        None,
    )?;
    let fork = store.event_session_fork(
        &aside.id,
        &session("fork", workspace),
        ForkCreation::Fork,
        None,
        || Ok(()),
        None,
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
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, opening_source_event_id, assigning_exchange_id) VALUES
           (1, 'source', 1, 1, 0, 1, NULL), (2, 'unrelated', 1, 1, 0, 1, NULL),
           (3, 'worker', 1, 1, 1, 1, 2);
         INSERT INTO session_event (session_id, exchange_id, kind, occurred_at_ms)
           VALUES ('source', 1, 'exchange_opened', 1);",
    )?;
    let turn = turn::TurnOwner {
        session_id: "source",
        exchange_id: "1",
        turn_id: "1",
    };
    turn.request(&transaction, 2)?;
    let finish_id = turn.finish(
        &transaction,
        3,
        &turn::TurnFinish {
            outcome: TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
            checkpoint_id: Some(CheckpointId::new("pinned-checkpoint")?),
            observed_duration_ms: None,
            reported_duration_ms: None,
            cause: None,
        },
    )?;
    use super::super::timeline_manifest::{TimelineManifest, seal};
    seal(
        &transaction,
        &source_owner.objects,
        1,
        &TimelineManifest {
            entries: Vec::new(),
        },
    )?;
    transaction.commit()?;

    let mut admission = SqliteStore::open(root.path())?;
    assert!(admission.acquire_session_lease("source", "editor").is_err());
    let child = session("fork", workspace);
    let admitted = admission.event_session_fork(
        "source",
        &child,
        crate::session::ForkCreation::Fork,
        Some(("1", "1", false)),
        || anyhow::bail!("checkpoint admission must not reserve live execution"),
        None,
    )?;
    let ProviderForkState::Preparing { point, .. } = admitted.provider_fork_state else {
        anyhow::bail!("the fork should prepare from its committed checkpoint");
    };
    assert_eq!(point.checkpoint_id.as_deref(), Some("pinned-checkpoint"));
    let child_events: i64 = admission.connection.query_row(
        "SELECT count(*) FROM session_event WHERE session_id = ?1",
        [&child.id],
        |row| row.get(0),
    )?;
    assert_eq!(child_events, 0);

    source_owner.connection.execute(
        "UPDATE exchange SET assigning_exchange_id = 1 WHERE id = 3",
        [],
    )?;
    let blocked = session("blocked", workspace);
    let error = admission
        .event_session_fork(
            "source",
            &blocked,
            crate::session::ForkCreation::Fork,
            Some(("1", "1", false)),
            || Ok(()),
            None,
        )
        .unwrap_err();
    assert!(error.to_string().contains("child agents are running"));
    assert!(admission.load_session("blocked")?.is_none());

    admission.acquire_session_lease("fork", "editor")?;
    admission.event_session_settle_fork("fork", "editor", &point, Ok("native-fork"), 4)?;
    let grandchild = session("grandchild", workspace);
    let error = admission
        .event_session_fork(
            "fork",
            &grandchild,
            crate::session::ForkCreation::Fork,
            Some(("1", "1", false)),
            || anyhow::bail!("no idle source reservation"),
            None,
        )
        .unwrap_err();
    assert!(error.to_string().contains("no idle source reservation"));
    assert!(admission.load_session("grandchild")?.is_none());

    let transaction = admission.connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, opening_source_event_id)
           VALUES (4, 'fork', 1, 5, 0, 4);
         INSERT INTO session_event (session_id, exchange_id, kind, occurred_at_ms)
           VALUES ('fork', 4, 'exchange_opened', 5);",
    )?;
    let local = turn::TurnOwner {
        session_id: "fork",
        exchange_id: "4",
        turn_id: "2",
    };
    local.request(&transaction, 6)?;
    transaction.commit()?;
    let error = admission
        .event_session_fork(
            "fork",
            &grandchild,
            crate::session::ForkCreation::Fork,
            Some(("1", "1", false)),
            || anyhow::bail!("older inherited checkpoints require an adapter mapping"),
            None,
        )
        .unwrap_err();
    assert!(error.to_string().contains("checkpoint is unavailable"));
    let mapped = CheckpointId::new("mapped-in-fork")?;
    let admitted = admission.event_session_fork(
        "fork",
        &grandchild,
        crate::session::ForkCreation::Fork,
        Some(("1", "1", false)),
        || anyhow::bail!("mapped checkpoint admission must not reserve live execution"),
        Some(InheritedForkCheckpoint {
            event_id: finish_id,
            thread_id: "native-fork",
            checkpoint_id: &mapped,
        }),
    )?;
    assert!(matches!(
        admitted.provider_fork_state,
        ProviderForkState::Preparing { point, .. }
            if point.checkpoint_id.as_deref() == Some("mapped-in-fork")
    ));
    Ok(())
}

#[test]
fn observations_use_only_current_session_evidence_and_honor_explicit_clears() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    let mut source = session("source", "/workspace");
    create(&transaction, &SessionRow::from_session(&source, None))?;
    admit_source_exchange(&transaction)?;
    let owner = turn::TurnOwner {
        session_id: "source",
        exchange_id: "1",
        turn_id: "1",
    };
    owner.request(&transaction, 2)?;
    let cutoff = owner.finish(
        &transaction,
        3,
        &turn::TurnFinish {
            outcome: TurnOutcome::Completed {
                stop_reason: TurnCompletionReason::Normal,
            },
            checkpoint_id: Some(CheckpointId::new("finish")?),
            observed_duration_ms: None,
            reported_duration_ms: None,
            cause: None,
        },
    )?;
    source.context_usage = ContextUsage::reported(50, 100);
    source.last_compaction_turn = Some("compaction-turn".into());
    source.updated_at_ms = 4;
    observation::retain(&transaction, &source)?;
    observation::retain(&transaction, &source)?;
    let fork = ForkLineage {
        parent_id: source.id.clone(),
        event_id: Some(cutoff),
        state: Some(ForkState::Preparing {
            point: ProviderForkPoint {
                provider_session_id: Some("native".into()),
                checkpoint_id: Some("finish".into()),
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
    assert!(child.context_usage.is_none());
    assert!(child.last_compaction_turn.is_none());

    let current = observation::load(&transaction, "source", None)?;
    assert_eq!(current.provider_checkpoint_id.as_deref(), Some("finish"));
    assert_eq!(current.context_usage, source.context_usage);
    assert_eq!(current.last_compaction_turn, source.last_compaction_turn);
    let count: i64 = transaction.query_row(
        "SELECT count(*) FROM session_event WHERE kind = 'session_context_usage'",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(count, 1);
    observation::set_checkpoint(&transaction, "source", None, 5)?;
    source.context_usage = None;
    source.last_compaction_turn = None;
    source.updated_at_ms = 5;
    observation::retain(&transaction, &source)?;
    transaction.commit()?;

    let current = observation::load(&connection, "source", None)?;
    assert!(current.provider_checkpoint_id.is_none());
    assert!(current.context_usage.is_none());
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
    turn.request(&transaction, 3)?;
    turn.resolve(&transaction, 4, &TurnId::new("native-turn")?)?;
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
    original.context_usage = ContextUsage::reported(10, 100);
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
            context_usage: original.context_usage.clone(),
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
    let source = session("source", "/workspace");
    create(&transaction, &SessionRow::from_session(&source, None))?;
    admit_source_exchange(&transaction)?;
    let owner = turn::TurnOwner {
        session_id: "source",
        exchange_id: "1",
        turn_id: "1",
    };
    owner.request(&transaction, 2)?;
    let fork = ForkLineage {
        parent_id: "source".into(),
        event_id: None,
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
    assert!(publish_fork_cutoff(&transaction, "child", "1", "native", 3).is_err());
    fail_pending_fork(&transaction, "child", "1", "Source unavailable".into(), 3)?;
    let finish = turn::TurnFinish {
        outcome: TurnOutcome::Completed {
            stop_reason: TurnCompletionReason::Normal,
        },
        checkpoint_id: Some(CheckpointId::new("pinned-checkpoint")?),
        observed_duration_ms: None,
        reported_duration_ms: None,
        cause: None,
    };
    let cutoff = owner.finish(&transaction, 4, &finish)?;
    let newer = turn::TurnOwner {
        turn_id: "2",
        ..owner
    };
    newer.request(&transaction, 5)?;
    newer.finish(&transaction, 6, &finish)?;
    assert!(publish_fork_cutoff(&transaction, "child", "2", "native", 6).is_err());
    assert_eq!(
        publish_fork_cutoff(&transaction, "child", "1", "native", 6)?,
        cutoff
    );
    transaction.commit()?;

    let child = get(&connection, "child")?.context("child should be active")?;
    let fork = child.fork.context("child should have lineage")?;
    assert_eq!(fork.event_id, Some(cutoff));
    let point = ProviderForkPoint {
        provider_session_id: Some("native".into()),
        checkpoint_id: Some("pinned-checkpoint".into()),
    };
    assert_eq!(
        fork.state,
        Some(ForkState::Preparing {
            point: point.clone()
        })
    );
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
    assert_eq!(child.fork.and_then(|fork| fork.event_id), Some(cutoff));
    let inherited = lineage::visible_ranges(&connection, "child")?;
    assert_eq!(inherited[1].through_event_id, cutoff);
    let copied_count: i64 = connection.query_row(
        "SELECT count(*) FROM session_event WHERE session_id = 'child'",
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
