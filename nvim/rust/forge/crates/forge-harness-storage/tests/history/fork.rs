use forge_harness_storage::Result;

/// Retain the ancestor's reported patch only while a visible fork needs that exchange.
#[test]
fn fork_holds_reported_edits_until_its_last_reference_is_gone() -> Result<()> {
    use forge_exchange::ExchangeOutcome;
    use forge_harness_storage::{
        database::HistoryConnection, exchange_summary::record::CompletedExchangeSummary,
        fork_lineage::inherited_exchange_ids, objects, projection::exchange,
        retention::{graph::retained_history, objects::{WorkflowObjects, reclaim_idle_objects}, prune::prune_reachable},
    };
    use std::path::Path;

    struct NoWorkflows;
    impl WorkflowObjects for NoWorkflows {
        fn task_report(_: &str) -> Result<Option<String>> {
            unreachable!()
        }

        fn visit_captures(
            _: &Path,
            _: &mut dyn FnMut() -> Result<()>,
            _: impl FnMut(&str) -> Result<()>,
        ) -> Result<()> {
            Ok(())
        }
    }

    let directory = tempfile::tempdir()?;
    let root = directory.path();
    #[expect(clippy::disallowed_methods, reason = "exercise disposable history and idle reclamation")]
    let mut history = HistoryConnection::open(root)?;
    let store = objects::open(root)?;
    let retained = store.put(b"first exchange patch")?;
    let later = store.put(b"later exchange patch")?;
    drop(store);
    let transaction = history.transaction()?;
    transaction.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider, settings,
                              deleted, created_at_ms, updated_at_ms)
         VALUES ('source', '.', 'Deleted source', 0, NULL, 'mock', '{}', 1, 1, 1),
                ('fork', '.', 'Live fork', 5, 'source', 'mock', '{}', 0, 3, 3);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, closed_at_ms)
         VALUES (1, 'source', 3, 1, 0, 2), (2, 'source', 3, 4, 0, 5);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms)
         VALUES (1, 1, 'mock', 2, 1, 2);
         INSERT INTO fork (session_id, state, source_turn_id) VALUES ('fork', 5, 1);",
    )?;
    super::deny_selects(&transaction)?;
    for (id, object) in [(1, &retained), (2, &later)] {
        let mut summary = CompletedExchangeSummary::new(id, ExchangeOutcome::Complete);
        summary.edit_file_count = Some(1);
        summary.edit_added_line_count = Some(3);
        summary.edit_deleted_line_count = Some(2);
        summary.edit_comparison = Some("differs".into());
        summary.edit_object_id = Some(object.clone());
        summary.write(&transaction)?;
    }
    super::allow_reads(&transaction)?;
    let graph = retained_history(&transaction, &["source".into()].into(), |_, _| unreachable!())?;
    prune_reachable(&transaction, &graph)?;
    transaction.commit()?;
    drop(history);
    let collect = || reclaim_idle_objects::<NoWorkflows>(root, || Ok(()), || Ok(()));
    assert_eq!(collect()?, Some(1));
    let store = objects::open(root)?;
    assert_eq!(store.get(&retained)?, b"first exchange patch");
    assert!(store.get(&later).is_err());
    drop(store);

    #[expect(clippy::disallowed_methods, reason = "reopen the fork after idle object reclamation")]
    let mut history = HistoryConnection::open(root)?;
    let inherited = inherited_exchange_ids(&history, "fork")?;
    let visible = exchange::collapsed_exchanges(&history, "fork", &inherited)?;
    assert_eq!(visible.len(), 1);
    let summary = &visible[0].summary;
    assert_eq!(summary.edit_object_id.as_ref(), Some(&retained));
    assert_eq!(summary.edit_file_count, Some(1));
    assert_eq!(summary.edit_added_line_count, Some(3));
    assert_eq!(summary.edit_deleted_line_count, Some(2));
    assert_eq!(summary.edit_comparison.as_deref(), Some("differs"));
    let addressed = exchange::saved_exchange(&history, "fork", 1, &inherited)?
        .context("missing inherited patch")?;
    assert_eq!(&addressed.summary, summary);
    let transaction = history.transaction()?;
    transaction.execute("UPDATE session SET deleted = 1 WHERE id = 'fork'", [])?;
    let deleting = ["source".into(), "fork".into()].into();
    let graph = retained_history(&transaction, &deleting, |_, _| unreachable!())?;
    prune_reachable(&transaction, &graph)?;
    transaction.commit()?;
    drop(history);
    assert_eq!(collect()?, Some(1));
    assert!(objects::open(root)?.get(&retained).is_err());
    Ok(())
}

#[test]
fn settings_can_replace_only_a_provisional_native_conversation() -> Result<()> {
    use forge_harness_storage::turn;
    use forge_provider_api::TurnId;
    use row::set_settings;
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    let settings = Settings {};
    set_settings(&transaction, "source", &settings, Some("native"), 2)?;
    let turn = turn::TurnOwner {
        session_id: "source",
        exchange_id: "1",
        turn_id: "1",
    };
    transaction.execute(
        "INSERT INTO turn (id,exchange_id,provider,state,requested_at_ms) VALUES (1,1,'codex',0,3)",
        [],
    )?;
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

    let row =
        row::get::<(), Settings>(&connection, "source")?.context("session should be active")?;
    assert_eq!(row.provider_thread_id.as_deref(), Some("native"));
    assert_eq!(row.updated_at_ms, 6);
    row::rename(&connection, "source", "Renamed", None, 7)?;
    assert!(row::mark_deleted(&connection, "source", 8)?);
    assert!(!row::mark_deleted(&connection, "source", 9)?);
    assert!(row::get::<(), Settings>(&connection, "source")?.is_none());
    assert!(row::rename(&connection, "source", "Stale name", None, 10).is_err());
    Ok(())
}

#[test]
fn observations_use_only_current_session_evidence_and_honor_explicit_clears() -> Result<()> {
    use forge_harness_storage::session::observation;
    let mut connection = super::database(&["source"])?;
    let transaction = connection.transaction()?;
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
        connection.execute(
            "UPDATE turn SET state=2, finished_at_ms=3, provider_boundary_id=?2 WHERE id=?1",
            [id, boundary],
        )?;
        Ok(())
    };
    finish(&transaction, "1", "first")?;
    observation::set_compaction_attempt(&transaction, "source", Some("1"))?;
    let fork = ForkLineage {
        parent_id: "source".into(),
        source_turn_id: Some(1),
        copied_native_history: false,
        state: Some(ForkState::Preparing {
            point: ProviderForkPoint {
                provider_session_id: Some("native".into()),
                checkpoint_id: Some("first".into()),
            },
        }),
    };
    let mut pending = child("child");
    pending.fork = Some(fork);
    row::create(&transaction, &pending)?;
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
use forge_harness_storage::{
    continuation::{child_history, continuation_source, has_started_turn, read_exchange},
    objects::ObjectStore,
};
use forge_provider_api::forge::HandoffEntry;

fn add_handoff_evidence(connection: &Connection) -> Result<()> {
    connection.execute_batch(
        "INSERT INTO exchange_text (exchange_id, turn_id, item_id, native_item_id,
                                    display_at_ms, kind, content_json, pending_check_ids_json,
                                    state, finished_at_ms, stream_id, body, text_end_byte)
         VALUES (1, 10, 'r', 'r', 13, 1, '{}', '[]', 2, 13, 's2', 'stopped answer', 0),
                (1, 10, 'u', 'u', 14, 0, '{}', '[]', 0, NULL, 's3', 'unfinished', 0),
                (1, 10, 'n', 'n', 15, NULL, '{}', '[]', 1, 15, 's4', 'no role', 0);",
    )?;
    // One transaction, because a question and its selected option reference each other.
    connection.execute_batch(
        "BEGIN;
         INSERT INTO prompt (id, recall_eligible, session_id, authored_text)
         VALUES (5, 1, 'source', 'also check the docs');
         INSERT INTO steer (session_id, exchange_id, turn_id, prompt_id, input_id, display_at_ms)
         VALUES ('source', 1, 10, 5, 'steer-1', 11);
         INSERT INTO tool_call (session_id, exchange_id, turn_id, item_id, display_at_ms, kind,
                                title, outcome, file_paths_json, input_text)
         VALUES ('source', 1, 10, 'tool', 11, 1, 'edit', 0, '[\"src/lib.rs\"]',
                 'secret tool input');
         INSERT INTO question (id, exchange_id, question_set_id, ordinal, display_at_ms, revision,
                               header, stream_id, body, text_end_byte, requirement,
                               allow_freeform, state, selected_option_id)
         VALUES ('q1', 1, 'set', 0, 11, 1, 'Scope', 'qs', 'Which scope?', 0, 1, 0, 1, 'o1');
         INSERT INTO question_option (id, question_id, ordinal, label, description, recommended)
         VALUES ('o1', 'q1', 0, 'Narrow', '', 1);
         INSERT INTO \"check\" (id, exchange_id, name, state, admitted_at_ms)
         VALUES ('run-1', 1, 'rust-test', 3, 11);
         INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
                              settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('kid', '/workspace', 'explorer', 4, 'source', 'mock', '{}', 0, 11, 11);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind,
                               opening_text, assigning_exchange_id, assigning_session_id)
         VALUES (7, 'kid', 3, 11, 12, 1, 'look around', 1, 'source');
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (70, 7, 'mock', 1, 11);
         INSERT INTO exchange_text (exchange_id, turn_id, item_id, native_item_id,
                                    display_at_ms, kind, content_json, pending_check_ids_json,
                                    state, finished_at_ms, stream_id, body, text_end_byte)
         VALUES (7, 70, 'a', 'a', 12, 1, '{}', '[]', 1, 12, 'resp', 'found it', 0);
         INSERT INTO exchange_summary (exchange_id, thinking_has_detail, response_stream_id,
             response_text_end_byte, response_at_ms, tool_count, tool_success_count,
             tool_failure_count, tool_denial_count, check_has_detail, check_run_count,
             check_definition_count, check_definition_passed_count, check_case_count,
             check_case_passed_count, timeline_has_notices)
         VALUES (7, 0, 'resp', 0, 12, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0);
         COMMIT;",
    )?;
    Ok(())
}

fn continued() -> Result<(Connection, tempfile::TempDir, ObjectStore)> {
    let mut connection = super::database(&["source"])?;
    let directory = tempfile::tempdir()?;
    let objects = forge_harness_storage::objects::open(directory.path())?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind,
                               opening_text)
         VALUES (1, 'source', 3, 10, 12, 0, 'first prompt');
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms, model_id)
         VALUES (10, 1, 'mock', 2, 10, 12, 'pinned-model');
         INSERT INTO exchange_text (exchange_id, turn_id, item_id, native_item_id,
                                    display_at_ms, kind, content_json, pending_check_ids_json,
                                    state, finished_at_ms, stream_id, body, text_end_byte)
         VALUES (1, 10, 'c', 'c', 11, 0, '{}', '[]', 1, 11, 's', 'working on it', 0);",
    )?;
    let mut child = child("child");
    child.provider = "other-provider".to_owned();
    child.created_at_ms = 100;
    child.parent = SessionParent::Fork("source".to_owned());
    admit(&transaction, "source", child, Boundary::Continuation)?;
    transaction.commit()?;
    Ok((connection, directory, objects))
}

#[test]
fn managed_history_respects_lineage_closed_rows_and_equal_clocks() -> Result<()> {
    let (connection, _directory, _objects) = continued()?;
    assert!(child_history(&connection, "source", "1")?.is_none());
    let inherited = child_history(&connection, "child", "")?.unwrap();
    assert_eq!(inherited.through_session_id, "source");
    connection.execute_batch(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind, opening_text)
         VALUES (2, 'child', 3, 101, 101, 0, 'second'),
                (3, 'child', 3, 101, 101, 0, 'third'),
                (4, 'child', 3, 101, 101, 0, 'removed'),
                (5, 'child', 3, 101, 101, 0, 'rolled back'),
                (6, 'child', 1, 101, NULL, 0, 'active');
         UPDATE exchange SET retracted_at_ms = 102 WHERE id = 4;
         UPDATE exchange SET history_disposition = 1 WHERE id = 5;",
    )?;
    let history = child_history(&connection, "child", "")?.unwrap();
    assert_eq!(history.through_session_id, "child");
    assert_eq!(history.through_exchange_id, 3);
    assert_eq!(history.history.len(), 3);
    assert_eq!(history.history[0], inherited.history[0]);
    Ok(())
}

#[test]
fn handoff_preserves_post_fork_rollback_and_pinned_model() -> Result<()> {
    let (connection, _directory, _objects) = continued()?;
    connection.execute_batch(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind,
                               opening_text, history_disposition, rolled_back_at_ms)
         VALUES (2, 'source', 3, 5, 6, 0, 'undone before fork', 1, 50),
                (3, 'source', 3, 200, 210, 0, 'after fork', 0, NULL);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms,
                           model_id)
         VALUES (30, 3, 'mock', 2, 200, 210, 'later-model');
         UPDATE exchange SET history_disposition = 1, rolled_back_at_ms = 150 WHERE id = 1;",
    )?;
    let source = continuation_source(&connection, "child")?.context("missing parent")?;
    assert_eq!(source.from_model, "pinned-model");
    let inherited = forge_harness_storage::fork_lineage::inherited_exchanges(&connection, "child")?;
    assert_eq!(inherited, [("source".to_owned(), 1)]);
    assert!(!has_started_turn(&connection, "child")?);
    connection.execute_batch(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind,
                               history_disposition)
         VALUES (4, 'child', 1, 200, 0, 0);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, started_at_ms)
         VALUES (1, 4, 'other-provider', 1, 200, 201);",
    )?;
    assert!(has_started_turn(&connection, "child")?);

    connection.execute("UPDATE exchange SET retracted_at_ms = 202 WHERE id = 4", [])?;
    assert!(!has_started_turn(&connection, "child")?);
    Ok(())
}

#[test]
fn session_name_includes_inherited_answers_but_skips_steering() -> Result<()> {
    use forge_harness_storage::transcript::{Role, session_name_lines};

    let (connection, _directory, _objects) = continued()?;
    add_handoff_evidence(&connection)?;
    connection.execute(
        "INSERT INTO exchange (session_id, state, opened_at_ms, opening_kind, opening_text)
         VALUES ('child', 1, 101, 0, 'a new task')",
        [],
    )?;
    super::deny_event_reads(&connection)?;
    let mut lines = Vec::new();
    session_name_lines(&connection, "child", |role, text| {
        lines.push((matches!(role, Role::User), text.to_owned()));
    })?;
    assert_eq!(
        lines,
        [
            (true, "first prompt".to_owned()),
            (false, "stopped answer".to_owned()),
            (false, "no role".to_owned()),
            (true, "a new task".to_owned()),
        ]
    );
    Ok(())
}

#[test]
fn session_name_keeps_the_last_sixteen_exchanges_across_a_fork() -> Result<()> {
    let (connection, _directory, _objects) = continued()?;
    for index in 1..=17 {
        connection.execute(
            "INSERT INTO exchange (session_id, state, opened_at_ms, opening_kind, opening_text)
             VALUES ('child', 1, 101, 0, ?1)",
            [index.to_string()],
        )?;
    }
    let mut lines = Vec::new();
    forge_harness_storage::transcript::session_name_lines(&connection, "child", |_, text| {
        lines.push(text.to_owned());
    })?;
    let expected = (2..=17).map(|index| index.to_string()).collect::<Vec<_>>();
    assert_eq!(lines, expected);
    Ok(())
}

#[test]
fn handoff_records_conversation_without_tools_or_event_reads() -> Result<()> {
    let (connection, _directory, objects) = continued()?;
    add_handoff_evidence(&connection)?;
    super::deny_event_reads(&connection)?;
    let exchange = read_exchange(&connection, &objects, "source", 1)?;
    let has = |wanted: &dyn Fn(&HandoffEntry) -> bool| exchange.entries.iter().any(wanted);
    assert!(has(
        &|entry| matches!(entry, HandoffEntry::Prompt { text, .. } if text == "first prompt")
    ));
    assert!(has(
        &|entry| matches!(entry, HandoffEntry::Steer { text } if text == "also check the docs")
    ));
    assert!(has(
        &|entry| matches!(entry, HandoffEntry::Commentary { text } if text == "working on it")
    ));
    assert!(has(&|entry| matches!(
        entry,
        HandoffEntry::Question { header, answer: Some(answer), .. }
            if header == "Scope" && answer == "Narrow"
    )));
    assert!(has(&|entry| matches!(
        entry,
        HandoffEntry::AgentSpawned { name, task, .. } if name == "explorer" && task == "look around"
    )));
    assert!(has(
        &|entry| matches!(entry, HandoffEntry::AgentResult { text, .. } if text == "found it")
    ));
    assert!(has(&|entry| matches!(
        entry,
        HandoffEntry::CheckResult { name, outcome, run_id }
            if name == "rust-test" && outcome == "failed" && run_id == "run-1"
    )));
    let entries = &exchange.entries;
    assert!(entries.iter().any(|entry| matches!(
        entry,
        HandoffEntry::Response { text, interrupted: true } if text == "stopped answer"
    )));
    assert!(entries.iter().any(|entry| matches!(
        entry,
        HandoffEntry::Unclassified { text } if text == "no role"
    )));
    assert!(!entries.iter().any(|entry| matches!(
        entry,
        HandoffEntry::Commentary { text } | HandoffEntry::Response { text, .. } if text == "unfinished"
    )));
    assert_eq!(exchange.changed_files, ["src/lib.rs"]);
    let serialized = serde_json::to_string(&exchange)?;
    assert!(!serialized.contains("secret tool input"), "{serialized}");
    Ok(())
}

#[test]
fn handoff_follows_fork_and_continuation_lineage() -> Result<()> {
    let (mut connection, _directory, _objects) = continued()?;
    connection.execute_batch(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind,
                               opening_text)
         VALUES (2, 'child', 3, 150, 151, 0, 'child own'),
                (4, 'child', 3, 220, 221, 0, 'child after the native fork');
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, started_at_ms)
         VALUES (20, 2, 'other-provider', 1, 150, 150),
                (40, 4, 'other-provider', 1, 220, 220);",
    )?;
    let transaction = connection.transaction()?;
    let mut native = child("native");
    native.provider = "other-provider".to_owned();
    native.created_at_ms = 200;
    native.parent = SessionParent::Fork("child".to_owned());
    native.fork = Some(ForkLineage {
        parent_id: "child".to_owned(),
        source_turn_id: Some(20),
        copied_native_history: false,
        state: Some(ForkState::Preparing {
            point: ProviderForkPoint {
                provider_session_id: Some("native-child".to_owned()),
                checkpoint_id: Some("checkpoint".to_owned()),
            },
        }),
    });
    row::create(&transaction, &native)?;
    // The native copy finished, so the fork keeps only its selected turn.
    transaction.execute_batch(
        "UPDATE fork SET state = 5, provider_session_id = NULL, provider_checkpoint_id = NULL
         WHERE session_id = 'native';
         INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind,
                               opening_text)
         VALUES (3, 'native', 3, 210, 211, 0, 'native own');",
    )?;
    let mut last = child("last");
    last.created_at_ms = 300;
    last.parent = SessionParent::Fork("native".to_owned());
    admit(&transaction, "native", last, Boundary::Continuation)?;
    transaction.commit()?;

    let sequence = forge_harness_storage::fork_lineage::inherited_exchanges(&connection, "last")?;
    assert_eq!(
        sequence,
        [
            ("source".to_owned(), 1),
            ("child".to_owned(), 2),
            ("native".to_owned(), 3)
        ]
    );
    Ok(())
}

#[test]
fn a_provider_continuation_owns_a_fresh_usage_history() -> Result<()> {
    let mut connection = super::database(&["source"])?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind)
         VALUES (1, 'source', 3, 1, 3, 0);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms,
                           started_at_ms, finished_at_ms)
         VALUES (1, 1, 'codex', 2, 1, 2, 3);",
    )?;
    let mut child = child("child");
    child.provider = "other-provider".to_owned();
    child.parent = SessionParent::Fork("source".to_owned());
    admit(&transaction, "source", child, Boundary::Continuation)?;
    transaction.execute_batch(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
         VALUES (2, 'child', 1, 4, 0);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, started_at_ms)
         VALUES (2, 2, 'other-provider', 1, 4, 5);",
    )?;
    transaction.commit()?;

    let mut owners = Vec::new();
    forge_harness_storage::usage::usage_turns(&connection, "child", false, |turn| {
        owners.push((turn.session_id.to_owned(), turn.forked));
        Ok(())
    })?;
    assert_eq!(owners, [("child".to_owned(), false)]);
    Ok(())
}

#[test]
fn fork_publishes_only_the_pinned_finish_and_retries_native_failure() -> Result<()> {
    use row::{NativeForkOutcome, mark_deleted, settle_native_fork};
    let mut connection = waiting_fork()?;
    let point = finish_pinned_turn(&mut connection)?;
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
    let child =
        row::get::<(), Settings>(&connection, "child")?.context("child should be active")?;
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

    let child =
        row::get::<(), Settings>(&connection, "child")?.context("child should be active")?;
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

fn waiting_fork() -> Result<Connection> {
    let mut connection = super::database(&["source"])?;
    let transaction = connection.transaction()?;
    transaction.execute("UPDATE session SET provider_thread_id = 'native'", [])?;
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
    let mut pending = child("child");
    pending.fork = Some(fork);
    row::create(&transaction, &pending)?;
    transaction.commit()?;

    Ok(connection)
}

fn finish_pinned_turn(connection: &mut Connection) -> Result<ProviderForkPoint> {
    use row::publish_fork_boundary;
    let transaction = connection.transaction()?;
    let waiting = advance_waiting::<(), Settings>(&transaction, "child", 3, false)?;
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
    let child = advance_waiting::<(), Settings>(&transaction, "child", 6, false)?;
    let fork = child.fork.context("child should have lineage")?;
    assert_eq!(fork.source_turn_id, Some(1));
    assert_eq!(
        fork.state,
        Some(ForkState::Preparing {
            point: point.clone()
        })
    );
    transaction.commit()?;
    Ok(point)
}
use forge_harness_storage::Context;
use forge_harness_storage::{
    fork::{Boundary, admit, advance_waiting},
    session::{
        SessionParent,
        row::{self, ForkLineage, ForkState, SessionConfiguration, SessionRow},
    },
};
use rusqlite::{
    Connection,
    hooks::{AuthAction, AuthContext, Authorization},
};
use serde::{Deserialize, Serialize};

/// The fork boundary depends on session identity and completion, independently of settings.
#[derive(Clone, Deserialize, Serialize)]
struct Settings {}

impl SessionConfiguration for Settings {
    type Overrides = ();
    type Applied = Self;
    fn applied(&self) -> &Self {
        self
    }
    fn inherit(&mut self, _: Option<()>) {}
}

fn child(id: &str) -> SessionRow<(), Settings> {
    SessionRow {
        repository_id: None,
        id: id.into(),
        workspace_path: ".".into(),
        name: id.into(),
        parent: SessionParent::Fork("source".into()),
        fork: None,
        task: None,
        provider: "codex".into(),
        provider_thread_id: None,
        settings: Settings {},
        deleted: false,
        created_at_ms: 1,
        updated_at_ms: 1,
    }
}

fn seed_running_successor(transaction: &Connection) -> Result<()> {
    transaction.execute_batch(
        "INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms,
                           finished_at_ms, provider_boundary_id)
         VALUES (1, 1, 'codex', 2, 2, 3, 'previous-checkpoint'),
                (2, 1, 'codex', 1, 4, NULL, NULL);",
    )?;
    Ok(())
}

fn database() -> Result<Connection> {
    let connection = super::database(&["source"])?;
    connection.execute_batch(
        "UPDATE session SET provider_thread_id = 'native-source';
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
         VALUES (1, 'source', 1, 1, 0);",
    )?;
    connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
        AuthAction::Read {
            table_name: "session_event" | "artifact",
            ..
        } => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;
    Ok(connection)
}

#[test]
fn historical_fork_requires_the_final_completed_turn_of_a_finished_exchange() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms,
                           finished_at_ms, provider_boundary_id)
         VALUES (1, 1, 'codex', 2, 2, 3, 'selected-checkpoint'),
                (2, 1, 'codex', 2, 4, 5, 'later-checkpoint');
         UPDATE exchange SET state = 3, closed_at_ms = 5 WHERE id = 1;
         INSERT INTO compaction (
            session_id, item_id, provider_thread_id, provider_operation_id,
            display_at_ms, observed_at_ms, result_json, state, manual, turn_restarted
         ) VALUES ('source', 'compact', 'native-source', 'compact', 6, 6, '{}', 1, 1, 0);",
    )?;
    let boundary = |turn_id, stops_at_compaction| Boundary::FinishedExchange {
        exchange_id: "1",
        turn_id,
        stops_at_compaction,
    };
    let earlier = admit(&transaction, "source", child("child"), boundary("1", false))
        .err()
        .context("an earlier turn must not create a child")?;
    assert!(earlier.to_string().contains("final completed turn"));
    let error = admit(&transaction, "source", child("child"), boundary("2", true))
        .err()
        .context("a replaced native boundary must not create a child")?;
    assert!(error.to_string().contains("context was compacted"));
    assert!(row::get::<(), Settings>(&transaction, "child")?.is_none());

    let mut discussion = child("discussion");
    discussion.parent = SessionParent::InlineDiscussion(Some("source".to_owned()));
    let discussion = admit(
        &transaction,
        "source",
        discussion,
        Boundary::LatestCommitted {
            stops_at_compaction: true,
        },
    )?;
    let lineage = discussion.fork.context("discussion lost its origin")?;
    assert_eq!(lineage.parent_id, "source");
    assert!(lineage.source_turn_id.is_none());
    assert!(lineage.state.is_none());

    let row = admit(&transaction, "source", child("child"), boundary("2", false))?;
    let fork = row.fork.context("child should pin the selected turn")?;
    assert_eq!(fork.source_turn_id, Some(2));
    assert!(matches!(fork.state, Some(ForkState::Preparing { point })
        if point.checkpoint_id.as_deref() == Some("later-checkpoint")));
    let child_exchanges: i64 = transaction.query_row(
        "SELECT count(*) FROM exchange WHERE session_id = 'child'",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(child_exchanges, 0);
    Ok(())
}

#[test]
fn latest_fork_uses_the_last_completed_turn_while_a_later_turn_runs() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    seed_running_successor(&transaction)?;
    let latest = Boundary::Latest {
        stops_at_compaction: true,
    };
    let admitted = admit(&transaction, "source", child("child"), latest)?;
    let fork = admitted.fork.context("child lost its fork boundary")?;
    assert_eq!(fork.source_turn_id, Some(1));
    assert_eq!(
        fork.state,
        Some(ForkState::Preparing {
            point: ProviderForkPoint {
                provider_session_id: Some("native-source".to_owned()),
                checkpoint_id: Some("previous-checkpoint".to_owned()),
            },
        })
    );

    // A compaction after the last completed turn makes its checkpoint unreachable.
    transaction.execute_batch(
        "INSERT INTO compaction (
            session_id, item_id, provider_thread_id, provider_operation_id,
            display_at_ms, observed_at_ms, result_json, state, manual, turn_restarted
         ) VALUES ('source', 'compact', 'native-source', 'compact', 5, 5, '{}', 1, 0, 0);",
    )?;
    let refused = admit(
        &transaction,
        "source",
        child("compacted"),
        Boundary::Latest {
            stops_at_compaction: true,
        },
    )
    .err()
    .context("a compacted checkpoint must not create a child")?;
    assert!(
        refused.to_string().contains("compacted its context"),
        "{refused:#}"
    );
    assert!(row::get::<(), Settings>(&transaction, "compacted")?.is_none());
    let unaffected = admit(
        &transaction,
        "source",
        child("unaffected"),
        Boundary::Latest {
            stops_at_compaction: false,
        },
    )?;
    assert_eq!(
        unaffected.fork.and_then(|fork| fork.source_turn_id),
        Some(1)
    );
    Ok(())
}

#[test]
fn a_waiting_fork_from_an_earlier_host_resumes_from_its_pinned_finish() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    seed_running_successor(&transaction)?;
    // Admission no longer pins a running turn; build the row an earlier host saved.
    let expected = Some(ForkState::WaitingForTurn {
        turn_id: "2".to_owned(),
    });
    let mut waiting = child("child");
    waiting.fork = Some(ForkLineage {
        parent_id: "source".to_owned(),
        source_turn_id: Some(2),
        copied_native_history: false,
        state: expected.clone(),
    });
    row::create(&transaction, &waiting)?;
    assert_eq!(
        advance_waiting::<(), Settings>(&transaction, "child", 5, false)?
            .fork
            .and_then(|fork| fork.state),
        expected
    );
    transaction.commit()?;

    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "UPDATE turn SET state = 4, finished_at_ms = 6,
            provider_boundary_id = 'selected-checkpoint' WHERE id = 2;
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms,
                           finished_at_ms, provider_boundary_id)
         VALUES (3, 1, 'codex', 2, 7, 8, 'later-checkpoint');",
    )?;
    row::mark_deleted(&transaction, "source", 8)?;
    transaction.commit()?;

    let transaction = connection.transaction()?;
    let child = advance_waiting::<(), Settings>(&transaction, "child", 9, false)?;
    let fork = child.fork.context("child lost its fork boundary")?;
    assert_eq!(fork.source_turn_id, Some(2));
    assert_eq!(
        fork.state,
        Some(ForkState::Preparing {
            point: ProviderForkPoint {
                provider_session_id: Some("native-source".to_owned()),
                checkpoint_id: Some("selected-checkpoint".to_owned()),
            },
        })
    );
    transaction.commit()?;
    Ok(())
}

#[test]
fn continuation_admits_a_ready_fork_on_a_different_provider() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    let mut fresh = child("fresh");
    fresh.provider = "other-provider".to_owned();
    let admitted = admit(&transaction, "source", fresh, Boundary::Continuation)?;
    let fork = admitted
        .fork
        .context("continuation lost its fork lineage")?;
    assert_eq!(
        fork.source_turn_id, None,
        "a source without a finished turn bounds nothing"
    );

    // The bound is the last finished turn, even without a native checkpoint.
    transaction.execute_batch(
        "INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms,
                           finished_at_ms, provider_boundary_id)
         VALUES (1, 1, 'codex', 2, 2, 3, 'checkpoint'), (2, 1, 'codex', 2, 4, 5, NULL);",
    )?;
    let mut other = child("child");
    other.provider = "other-provider".to_owned();
    let admitted = admit(&transaction, "source", other, Boundary::Continuation)?;
    let fork = admitted
        .fork
        .context("continuation lost its fork lineage")?;
    assert_eq!(fork.parent_id, "source");
    assert_eq!(fork.source_turn_id, Some(2));
    assert!(fork.state.is_none(), "a continuation is saved Ready");
    let saved =
        row::get::<(), Settings>(&transaction, "child")?.context("continuation was not saved")?;
    assert_eq!(saved.fork.and_then(|fork| fork.source_turn_id), Some(2));

    let same = admit(
        &transaction,
        "source",
        child("same"),
        Boundary::Continuation,
    )
    .err()
    .context("a continuation onto the same provider must be refused")?;
    assert!(same.to_string().contains("different provider"));
    assert!(row::get::<(), Settings>(&transaction, "same")?.is_none());

    // An aside shares its origin's provider and is admitted as a fresh history-inheriting child.
    let mut aside = child("aside");
    aside.parent = SessionParent::Aside("source".to_owned());
    admit(&transaction, "source", aside, Boundary::Fresh)?;
    let mut from_aside = child("from-aside");
    from_aside.parent = SessionParent::Fork("aside".to_owned());
    from_aside.provider = "other-provider".to_owned();
    let refused = admit(&transaction, "aside", from_aside, Boundary::Continuation)
        .err()
        .context("a continuation from an aside must be refused")?;
    assert!(refused.to_string().contains("root chat or a fork"));
    Ok(())
}

#[test]
fn background_catalog_selects_active_workspace_conversations_by_activity() -> Result<()> {
    use forge_harness_storage::session::background::background_catalog;
    let connection = super::database(&["first", "newest", "another-workspace", "deleted", "chat"])?;
    let (background, _) = SessionParent::Background.columns();
    connection.execute(
        "UPDATE session SET session_type = ?1 WHERE id != 'chat'",
        [background],
    )?;
    connection.execute_batch(
        "UPDATE session SET updated_at_ms = 5 WHERE id = 'newest';
         UPDATE session SET workspace_path = 'other' WHERE id = 'another-workspace';
         UPDATE session SET deleted = 1 WHERE id = 'deleted';",
    )?;
    let catalog = background_catalog::<Settings>(&connection, ".")?;
    let ids = catalog
        .iter()
        .map(|row| row.id.as_str())
        .collect::<Vec<_>>();
    assert_eq!(ids, ["newest", "first"]);
    Ok(())
}

#[test]
fn nested_subagent_stops_at_the_first_non_subagent() -> Result<()> {
    use forge_harness_storage::session::record::{subagent_root, subagent_tree};
    let mut connection = super::database(&["source"])?;
    let transaction = connection.transaction()?;
    admit(&transaction, "source", child("fork"), Boundary::Fresh)?;
    for (id, parent) in [("first", "fork"), ("nested", "first")] {
        let mut agent = child(id);
        agent.parent = SessionParent::Subagent(parent.into());
        row::create(&transaction, &agent)?;
    }
    use forge_harness_storage::{
        delegation::{
            Admission, Assignment,
            runtime::{operations, task_operation},
        },
        exchange::ExchangeOwner,
        state_code::StoredState,
    };
    transaction.execute(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind) VALUES (1, 'first', ?1, 1, 0)",
        [forge_exchange::ExchangeState::Running.storage_code()],
    )?;
    let assignment = Assignment {
        parent: ExchangeOwner {
            session_id: "first",
            exchange_id: "1",
        },
        child_session_id: "nested",
        operation_id: "nested-work",
        source: forge_exchange::agent::AgentSource::Model,
        instruction: "Inspect the changes",
    };
    let Admission::Inserted { child_exchange_id } =
        assignment.admit::<(), Settings>(&transaction, 2, 1, None, None)?
    else {
        forge_harness_storage::bail!("fresh assignment was replayed");
    };
    let tasks = operations(&transaction, "fork")?;
    assert_eq!(tasks, [("first".to_owned(), "nested-work".to_owned())]);
    assert!(operations(&transaction, "source")?.is_empty());
    let task =
        task_operation(&transaction, "first", "nested-work")?.context("missing assignment")?;
    assert_eq!(task.id, child_exchange_id);
    assert_eq!(task.agent_id, "nested");
    assert_eq!(task.session_id, "fork");
    assert_eq!(task.parent_exchange_id, "1");
    transaction.execute("UPDATE session SET deleted = 1 WHERE id = 'first'", [])?;
    transaction.commit()?;
    assert_eq!(subagent_root(&connection, "nested")?, "fork");
    assert_eq!(subagent_tree(&connection, "fork")?, ["nested"]);
    assert!(subagent_tree(&connection, "source")?.is_empty());
    Ok(())
}
use forge_harness_storage::session::{
    record::{ForkRecord, create_fork, fork, session_parent, update_fork},
    row::ProviderForkPoint,
};

/// Keep a completed fork's source turn across a persisted state transition.
#[test]
fn fork_record_keeps_the_selected_turn_after_native_success() -> Result<()> {
    let mut connection = super::database(&[])?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
                              settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('source', '.', 'source', 0, NULL, 'mock', '{}', 0, 0, 0),
                ('fork', '.', 'fork', 5, 'source', 'mock', '{}', 0, 0, 0);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
         VALUES (1, 'source', 1, 0, 0);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (7, 1, 'mock', 0, 0);",
    )?;
    let waiting = ForkRecord::WaitingForTurn { source_turn_id: 7 };
    create_fork(&transaction, "fork", &waiting)?;
    assert_eq!(fork(&transaction, "fork")?, Some(waiting));
    let point = ProviderForkPoint {
        provider_session_id: Some("native-thread".into()),
        checkpoint_id: Some("native-checkpoint".into()),
    };
    let preparing = ForkRecord::Preparing {
        source_turn_id: Some(7),
        point: point.clone(),
    };
    update_fork(&transaction, "fork", &preparing)?;
    let failed = ForkRecord::Failed {
        source_turn_id: Some(7),
        point,
        error: "provider refused".into(),
    };
    update_fork(&transaction, "fork", &failed)?;
    assert_eq!(fork(&transaction, "fork")?, Some(failed));
    assert!(
        update_fork(
            &transaction,
            "fork",
            &ForkRecord::Ready {
                source_turn_id: None
            }
        )
        .is_err()
    );
    assert!(
        update_fork(
            &transaction,
            "fork",
            &ForkRecord::ReadyCopied {
                source_turn_id: None
            },
        )
        .is_err()
    );
    let copied = ForkRecord::ReadyCopied {
        source_turn_id: Some(7),
    };
    update_fork(&transaction, "fork", &copied)?;
    transaction.commit()?;
    assert_eq!(fork(&connection, "fork")?, Some(copied));
    assert_eq!(
        session_parent(&connection, "fork")?.0.history_source(),
        Some("source")
    );
    Ok(())
}
