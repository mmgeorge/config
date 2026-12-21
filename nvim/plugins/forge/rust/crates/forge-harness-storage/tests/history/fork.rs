use forge_harness_storage::Result;

/// Retain the ancestor's reported patch only while a visible fork needs that exchange.
#[test]
fn fork_holds_reported_edits_until_its_last_reference_is_gone() -> Result<()> {
    use forge_exchange::ExchangeOutcome;
    use forge_harness_storage::{
        database::HistoryConnection,
        exchange_summary::record::CompletedExchangeSummary,
        fork_lineage::inherited_exchange_ids,
        objects,
        projection::exchange,
        retention::{
            graph::retained_history,
            objects::{WorkflowObjects, reclaim_idle_objects},
            prune::prune_reachable,
        },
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
    #[expect(
        clippy::disallowed_methods,
        reason = "exercise disposable history and idle reclamation"
    )]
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
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, closed_at_ms, workspace_path)
         VALUES (1, 'source', 3, 1, 0, 2, '.'), (2, 'source', 3, 4, 0, 5, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1), (2);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms)
         VALUES (1, 1, 'mock', 2, 1, 2);
         UPDATE session SET source_turn_id = 1, provider_thread_id = 'copied' WHERE id = 'fork';",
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
    let graph = retained_history(
        &transaction,
        &["source".into()].into(),
        |_, _| unreachable!(),
    )?;
    prune_reachable(&transaction, &graph)?;
    transaction.commit()?;
    drop(history);
    let collect = || reclaim_idle_objects::<NoWorkflows>(root, || Ok(()), || Ok(()));
    assert_eq!(collect()?, Some(1));
    let store = objects::open(root)?;
    assert_eq!(store.get(&retained)?, b"first exchange patch");
    assert!(store.get(&later).is_err());
    drop(store);

    #[expect(
        clippy::disallowed_methods,
        reason = "reopen the fork after idle object reclamation"
    )]
    let mut history = HistoryConnection::open(root)?;
    let inherited = inherited_exchange_ids(&history, "fork")?;
    let visible = exchange::collapsed_exchanges(&history, "fork", &inherited, 0)?;
    assert_eq!(visible.len(), 1);
    let summary = visible[0]
        .summary
        .as_ref()
        .context("missing inherited summary")?;
    assert_eq!(summary.edit_object_id.as_ref(), Some(&retained));
    assert_eq!(summary.edit_file_count, Some(1));
    assert_eq!(summary.edit_added_line_count, Some(3));
    assert_eq!(summary.edit_deleted_line_count, Some(2));
    assert_eq!(summary.edit_comparison.as_deref(), Some("differs"));
    let addressed = exchange::saved_exchange(&history, "fork", 1, &inherited)?
        .context("missing inherited patch")?;
    assert_eq!(addressed.summary.as_ref(), Some(summary));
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
    row::rename(&connection, "source", "Renamed", None, None, 7)?;
    assert!(row::mark_deleted(&connection, "source", 8)?);
    assert!(!row::mark_deleted(&connection, "source", 9)?);
    assert!(row::get::<(), Settings>(&connection, "source")?.is_none());
    assert!(row::rename(&connection, "source", "Stale name", None, None, 10).is_err());
    Ok(())
}

#[test]
fn observations_use_only_current_session_evidence_and_honor_explicit_clears() -> Result<()> {
    use forge_harness_storage::session::observation;
    use forge_harness_storage::session::row::SessionObservations;

    fn load_observations(
        connection: &Connection,
        id: &str,
        owner: Option<String>,
    ) -> Result<SessionObservations> {
        connection.authorizer(Some(|request: AuthContext<'_>| match request.action {
            AuthAction::Read {
                table_name: "session" | "exchange" | "turn",
                ..
            } => Authorization::Allow,
            AuthAction::Read { .. } => Authorization::Deny,
            _ => Authorization::Allow,
        }))?;
        let result = (|| {
            let row = row::get::<(), Settings>(connection, id)?.context("missing session")?;
            observation::resolve(
                connection,
                id,
                owner,
                row.provider_resume_json.as_deref(),
                row.auto_compaction_attempt_turn_id.map(|id| id.to_string()),
            )
        })();
        super::allow_reads(connection)?;
        result
    }

    let mut connection = super::database(&["source"])?;
    let transaction = connection.transaction()?;
    transaction.execute(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (1, 'source', 0, 1, 0, '.'), (2, 'source', 0, 2, 0, '.')",
        [],
    )?;
    transaction.execute(
        "INSERT INTO exchange_summary (exchange_id) VALUES (1), (2)",
        [],
    )?;
    transaction.execute(
        "INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (1, 1, 'mock', 0, 1)",
        [],
    )?;
    let finish = |connection: &Connection, id: &str, boundary: &str| -> Result<()> {
        connection.execute(
            "UPDATE turn SET state=2, finished_at_ms=3, provider_boundary_id=?2 WHERE id=?1",
            [id, boundary],
        )?;
        Ok(())
    };
    finish(&transaction, "1", "first")?;
    observation::set_compaction_attempt(&transaction, "source", Some("1"))?;
    let mut pending = child("child");
    pending.source_turn_id = Some(1);
    pending.provider_thread_id = Some("native-child".into());
    row::create(&transaction, &pending)?;
    let child = load_observations(&transaction, "child", Some("child-editor".into()))?;
    assert_eq!(child.lease_owner.as_deref(), Some("child-editor"));
    assert!(child.provider_checkpoint_id.is_none());
    assert!(child.last_compaction_turn.is_none());

    let current = load_observations(&transaction, "source", None)?;
    assert_eq!(current.provider_checkpoint_id.as_deref(), Some("first"));
    assert_eq!(current.last_compaction_turn.as_deref(), Some("1"));
    observation::set_checkpoint(&transaction, "source", None, 5)?;
    observation::set_compaction_attempt(&transaction, "source", None)?;
    assert!(
        load_observations(&transaction, "source", None)?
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
        load_observations(&transaction, "source", None)?
            .provider_checkpoint_id
            .as_deref(),
        Some("after-rewind")
    );
    transaction.execute("UPDATE exchange SET retracted_at_ms = 7 WHERE id = 2", [])?;
    transaction.commit()?;

    let current = load_observations(&connection, "source", None)?;
    assert!(current.provider_checkpoint_id.is_none());
    assert!(current.last_compaction_turn.is_none());
    Ok(())
}
use forge_harness_storage::{
    continuation::{continuation_source, has_started_turn, read_exchange},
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
         INSERT INTO agent (
             exchange_id, id, origin_turn_id, invocation_key, native_id, identity_json,
             nickname, definition, task, state, started_at_ms, finished_at_ms
         ) VALUES (1, 'child-agent', 10, 'invocation', 'native-agent', '{}',
                   'explorer', 'explore', 'look around', 'completed', 11, 12);
         INSERT INTO turn (id, exchange_id, provider, agent_id, state, requested_at_ms, finished_at_ms)
         VALUES (70, 1, 'mock', 'child-agent', 2, 11, 12);
         INSERT INTO exchange_text (exchange_id, turn_id, item_id, native_item_id,
                                    display_at_ms, kind, content_json, pending_check_ids_json,
                                    state, finished_at_ms, stream_id, body, text_end_byte)
         VALUES (1, 70, 'a', 'a', 12, 1, '{}', '[]', 1, 12, 'resp', 'found it', 0);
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
                               opening_text, workspace_path)
         VALUES (1, 'source', 3, 10, 12, 0, 'first prompt', '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1);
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
fn handoff_preserves_post_fork_rollback_and_pinned_model() -> Result<()> {
    let (connection, _directory, _objects) = continued()?;
    connection.execute_batch(
        "BEGIN;
         INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind,
                               opening_text, history_disposition, rolled_back_at_ms, workspace_path)
         VALUES (2, 'source', 3, 5, 6, 0, 'undone before fork', 1, 50, '.'),
                (3, 'source', 3, 200, 210, 0, 'after fork', 0, NULL, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (2), (3);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms,
                           model_id)
         VALUES (30, 3, 'mock', 2, 200, 210, 'later-model');
         UPDATE exchange SET history_disposition = 1, rolled_back_at_ms = 150 WHERE id = 1;
         COMMIT;",
    )?;
    let source = continuation_source(&connection, "child")?.context("missing parent")?;
    assert_eq!(source.from_model, "pinned-model");
    let inherited = forge_harness_storage::fork_lineage::inherited_exchanges(&connection, "child")?;
    assert_eq!(inherited, [("source".to_owned(), 1)]);
    assert!(!has_started_turn(&connection, "child")?);
    connection.execute_batch(
        "BEGIN;
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind,
                               history_disposition, workspace_path)
         VALUES (4, 'child', 1, 200, 0, 0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (4);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, started_at_ms)
         VALUES (1, 4, 'other-provider', 1, 200, 201);
         COMMIT;",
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
    connection.execute_batch(
        "BEGIN;
         INSERT INTO exchange (session_id, state, opened_at_ms, opening_kind, opening_text, workspace_path)
         VALUES ('child', 1, 101, 0, 'a new task', '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (last_insert_rowid());
         COMMIT;",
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
    let transaction = connection.unchecked_transaction()?;
    for index in 1..=17 {
        transaction.execute(
            "INSERT INTO exchange (session_id, state, opened_at_ms, opening_kind, opening_text, workspace_path)
             VALUES ('child', 1, 101, 0, ?1, '.')",
            [index.to_string()],
        )?;
        transaction.execute(
            "INSERT INTO exchange_summary (exchange_id) VALUES (last_insert_rowid())",
            [],
        )?;
    }
    transaction.commit()?;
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
        "BEGIN;
         INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind,
                               opening_text, workspace_path)
         VALUES (2, 'child', 3, 150, 151, 0, 'child own', '.'),
                (4, 'child', 3, 220, 221, 0, 'child after the native fork', '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (2), (4);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, started_at_ms)
         VALUES (20, 2, 'other-provider', 1, 150, 150),
                (40, 4, 'other-provider', 1, 220, 220);
         COMMIT;",
    )?;
    let transaction = connection.transaction()?;
    let mut native = child("native");
    native.provider = "other-provider".to_owned();
    native.created_at_ms = 200;
    native.parent = SessionParent::Fork("child".to_owned());
    native.source_turn_id = Some(20);
    native.provider_thread_id = Some("native-copy".into());
    row::create(&transaction, &native)?;
    transaction.execute_batch(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind,
                               opening_text, workspace_path)
         VALUES (3, 'native', 3, 210, 211, 0, 'native own', '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (3);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms)
         VALUES (30, 3, 'other-provider', 2, 210, 211);",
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
    use forge_harness_storage::{
        activity::{DisplayKind, DisplayOrder},
        fork_lineage::inherited_exchange_window,
    };
    assert_eq!(
        inherited_exchange_window(&connection, "last", None, 2)?,
        [2, 3]
    );
    assert_eq!(
        inherited_exchange_window(
            &connection,
            "last",
            Some(DisplayOrder(150, DisplayKind::Exchange, 2)),
            2
        )?,
        [1]
    );
    assert_eq!(
        inherited_exchange_window(
            &connection,
            "last",
            Some(DisplayOrder(150, DisplayKind::Notice, 1)),
            2
        )?,
        [1, 2]
    );
    Ok(())
}

#[test]
fn a_provider_continuation_owns_a_fresh_usage_history() -> Result<()> {
    let mut connection = super::database(&["source"])?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, closed_at_ms, opening_kind, workspace_path)
         VALUES (1, 'source', 3, 1, 3, 0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms,
                           started_at_ms, finished_at_ms)
         VALUES (1, 1, 'codex', 2, 1, 2, 3);",
    )?;
    let mut child = child("child");
    child.provider = "other-provider".to_owned();
    child.parent = SessionParent::Fork("source".to_owned());
    admit(&transaction, "source", child, Boundary::Continuation)?;
    transaction.execute_batch(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (2, 'child', 1, 4, 0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (2);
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

use forge_harness_storage::Context;
use forge_harness_storage::{
    fork::{Boundary, commit, prepare},
    session::{
        SessionParent,
        row::{self, SessionConfiguration, SessionRow},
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
    fn overrides(&self) -> Option<()> {
        None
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
        source_turn_id: None,
        provider_resume_json: None,
        auto_compaction_attempt_turn_id: None,
        task: None,
        provider: "codex".into(),
        provider_thread_id: None,
        settings: Settings {},
        deleted: false,
        created_at_ms: 1,
        updated_at_ms: 1,
    }
}

fn admit(
    transaction: &Connection,
    parent: &str,
    child: SessionRow<(), Settings>,
    boundary: Boundary<'_>,
) -> Result<SessionRow<(), Settings>> {
    let prepared = prepare(transaction, parent, child, boundary)?;
    let copied = prepared.native.as_ref().map(|_| "native-copy");
    commit(transaction, prepared, copied)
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
        "BEGIN;
         UPDATE session SET provider_thread_id = 'native-source';
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (1, 'source', 1, 1, 0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (1);
         COMMIT;",
    )?;
    connection.authorizer(Some(|context: AuthContext<'_>| match context.action {
        AuthAction::Read {
            table_name: "artifact",
            ..
        } => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;
    Ok(connection)
}

#[test]
fn opening_rename_requires_the_inherited_name_and_first_local_exchange() -> Result<()> {
    use forge_harness_storage::session::row::rename;

    let connection = database()?;
    connection.execute_batch(
        "BEGIN;
         INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider,
                              settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('child', '.', 'Parent', 5, 'source', 'mock', '{}', 0, 2, 2);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, workspace_path)
         VALUES (2, 'child', 1, 3, 0, '.');
         INSERT INTO exchange_summary (exchange_id) VALUES (2);
         COMMIT;",
    )?;
    let save = |expected, opening| {
        rename(&connection, "child", "Topic", Some(expected), Some(opening), 4)
    };
    assert!(save("Parent", "1").is_err());
    assert!(save("Other", "2").is_err());
    save("Parent", "2")?;
    assert!(save("Parent", "2").is_err());
    Ok(())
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
    assert_eq!(
        discussion.parent,
        SessionParent::InlineDiscussion(Some("source".to_owned()))
    );
    assert!(discussion.source_turn_id.is_none());

    let prepared = prepare(&transaction, "source", child("child"), boundary("2", false))?;
    assert_eq!(prepared.child.source_turn_id, Some(2));
    assert_eq!(
        prepared
            .native
            .context("expected native checkpoint")?
            .checkpoint_id.as_deref(),
        Some("later-checkpoint")
    );
    let child_exchanges: i64 = transaction.query_row(
        "SELECT count(*) FROM exchange WHERE session_id = 'child'",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(child_exchanges, 0);
    Ok(())
}

#[test]
fn live_fork_pins_finished_history_without_restricting_the_native_copy() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    seed_running_successor(&transaction)?;
    let prepared = prepare(&transaction, "source", child("child"), Boundary::Live)?;
    assert_eq!(prepared.child.source_turn_id, Some(1));
    let native = prepared.native.context("live fork lost its source")?;
    assert_eq!(native.provider_session_id, "native-source");
    assert_eq!(native.checkpoint_id, None);
    Ok(())
}

#[test]
fn latest_fork_uses_the_last_completed_turn_while_a_later_turn_runs() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    seed_running_successor(&transaction)?;
    transaction.execute_batch(
        "INSERT INTO agent (
             exchange_id, id, origin_turn_id, invocation_key, native_id, identity_json,
             state, started_at_ms, finished_at_ms
         ) VALUES (1, 'native-child', 2, 'fork-test', 'worker', '{}', 'completed', 4, 5);
         INSERT INTO turn (id, exchange_id, provider, agent_id, state, requested_at_ms, finished_at_ms,
                           provider_boundary_id)
         VALUES (3, 1, 'codex', 'native-child', 2, 4, 5, 'child-checkpoint');",
    )?;
    let latest = Boundary::Latest {
        stops_at_compaction: true,
    };
    let prepared = prepare(&transaction, "source", child("child"), latest)?;
    assert_eq!(prepared.child.source_turn_id, Some(1));
    let native = prepared.native.context("child lost its native boundary")?;
    assert_eq!(native.provider_session_id, "native-source");
    assert_eq!(native.checkpoint_id.as_deref(), Some("previous-checkpoint"));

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
        refused.to_string().contains("context was compacted"),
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
    assert_eq!(unaffected.source_turn_id, Some(1));
    Ok(())
}

#[test]
fn continuation_admits_a_ready_fork_on_a_different_provider() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    let mut fresh = child("fresh");
    fresh.provider = "other-provider".to_owned();
    let admitted = admit(&transaction, "source", fresh, Boundary::Continuation)?;

    assert_eq!(
        admitted.source_turn_id, None,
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

    assert_eq!(admitted.parent, SessionParent::Fork("source".to_owned()));
    assert_eq!(admitted.source_turn_id, Some(2));
    assert!(admitted.provider_thread_id.is_none());
    let saved =
        row::get::<(), Settings>(&transaction, "child")?.context("continuation was not saved")?;
    assert_eq!(saved.source_turn_id, Some(2));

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
fn completed_native_fork_inserts_one_session_with_its_immediate_parent() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    seed_running_successor(&transaction)?;
    let select_latest = || Boundary::Latest {
        stops_at_compaction: false,
    };
    let first = prepare(&transaction, "source", child("first"), select_latest())?;
    assert!(row::get::<(), Settings>(&transaction, "first")?.is_none());
    commit(&transaction, first, Some("native-first"))?;
    let mut second = child("second");
    second.parent = SessionParent::Fork("first".to_owned());
    let second = prepare(&transaction, "first", second, select_latest())?;
    let native = second
        .native
        .as_ref()
        .context("nested fork cannot lose its inherited pin")?;
    assert_eq!(native.provider_session_id, "native-first");
    assert_eq!(native.checkpoint_id.as_deref(), Some("previous-checkpoint"));
    commit(&transaction, second, Some("native-second"))?;
    let saved = row::get::<(), Settings>(&transaction, "second")?.context("missing nested fork")?;
    assert_eq!(saved.parent, SessionParent::Fork("first".to_owned()));
    assert_eq!(saved.source_turn_id, Some(1));
    assert_eq!(saved.provider_thread_id.as_deref(), Some("native-second"));
    Ok(())
}

#[test]
fn missing_checkpoint_leaves_no_child_session() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    let error = prepare(
        &transaction,
        "source",
        child("child"),
        Boundary::Latest {
            stops_at_compaction: false,
        },
    )
    .err()
    .context("a missing checkpoint must reject the fork")?;
    assert!(error.to_string().contains("completed native checkpoint"));
    assert!(row::get::<(), Settings>(&transaction, "child")?.is_none());
    Ok(())
}

#[test]
fn nested_fork_preserves_a_partial_pin_without_a_visible_exchange() -> Result<()> {
    use forge_harness_storage::fork_lineage::inherited_exchange_ids;
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms,
                           finished_at_ms, provider_boundary_id)
         VALUES (1, 1, 'codex', 2, 2, 3, 'checkpoint');",
    )?;
    let latest = || Boundary::Latest {
        stops_at_compaction: false,
    };
    let mut first = child("first");
    first.created_at_ms = 4;
    admit(&transaction, "source", first, latest())?;
    transaction.execute(
        "UPDATE exchange SET state = 3, closed_at_ms = 5 WHERE id = 1",
        [],
    )?;
    assert!(inherited_exchange_ids(&transaction, "first")?.is_empty());
    let mut second = child("second");
    second.created_at_ms = 6;
    second.parent = SessionParent::Fork("first".to_owned());
    admit(&transaction, "first", second, latest())?;
    assert!(inherited_exchange_ids(&transaction, "second")?.is_empty());
    Ok(())
}

#[test]
fn fork_settlement_rejects_a_boundary_rolled_back_during_native_copy() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    seed_running_successor(&transaction)?;
    let prepared = prepare(
        &transaction,
        "source",
        child("child"),
        Boundary::Latest {
            stops_at_compaction: false,
        },
    )?;
    transaction.execute(
        "UPDATE exchange SET history_disposition = 1, rolled_back_at_ms = 5 WHERE id = 1",
        [],
    )?;
    assert!(commit(&transaction, prepared, Some("native-copy")).is_err());
    assert!(row::get::<(), Settings>(&transaction, "child")?.is_none());
    Ok(())
}

#[test]
fn fork_session_insert_failure_preserves_the_parent_and_leaves_no_child() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    seed_running_successor(&transaction)?;
    let boundary = || Boundary::Latest {
        stops_at_compaction: false,
    };
    let prepared = prepare(&transaction, "source", child("child"), boundary())?;
    transaction.execute_batch(
        "CREATE TRIGGER refused_fork BEFORE INSERT ON session WHEN NEW.source_turn_id IS NOT NULL
         BEGIN SELECT RAISE(ABORT, 'fork insert refused'); END;",
    )?;
    assert!(commit(&transaction, prepared, Some("native-copy")).is_err());
    assert!(row::get::<(), Settings>(&transaction, "child")?.is_none());
    transaction.execute_batch("DROP TRIGGER refused_fork")?;
    let created = admit(&transaction, "source", child("child"), boundary())?;
    assert_eq!(created.source_turn_id, Some(1));
    Ok(())
}
