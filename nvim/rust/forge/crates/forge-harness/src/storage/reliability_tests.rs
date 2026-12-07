use super::{SqliteStore, test::session};
use crate::session::SessionStore;
use anyhow::Result;

/// A committed deletion leaves object reclamation pending until the version becomes idle.
#[test]
fn deleted_session_requests_reclamation_until_the_idle_sweep_finishes() -> Result<()> {
    if !super::database::EVENT_HISTORY_ACTIVE {
        return Ok(());
    }
    let root = tempfile::tempdir()?;
    let mut store = SqliteStore::open(root.path())?;
    store.save_session(&session("discarded", "workspace"))?;
    let object_id = store.objects.put(b"unreferenced session object")?;
    let object = store.objects.path(&object_id)?;
    let marker = super::state::directory(root.path()).join(super::OBJECT_RECLAMATION_PENDING);

    store.mark_event_session_deleted("discarded", 1)?;
    store.sweep_event_session_deletions([("discarded".into(), || Ok(()))])?;
    assert!(marker.is_file());
    assert!(object.is_file());
    assert_eq!(super::reclaim_pending_objects(root.path())?, None);
    assert!(marker.is_file());
    drop(store);

    assert_eq!(super::reclaim_pending_objects(root.path())?, Some(1));
    assert!(!object.try_exists()?);
    assert!(!marker.try_exists()?);
    assert_eq!(super::reclaim_pending_objects(root.path())?, None);
    Ok(())
}

/// A matching version cannot certify altered table constraints or a missing required index.
#[test]
fn matching_version_rejects_changed_structure() -> Result<()> {
    let legacy = [
        "DROP INDEX session_workspace_activity",
        "DROP INDEX observed_streaming_message",
        "DROP TABLE observed_usage_report; CREATE TABLE observed_usage_report(exchange_id TEXT,position INTEGER,report_id TEXT,payload TEXT)",
        "DROP TABLE setting_application; CREATE TABLE setting_application(session_id TEXT,payload TEXT)",
    ];
    let indexed = [
        "DROP INDEX session_workspace_activity",
        "DROP INDEX event_exchange_opened",
        "DROP TABLE checkpoint; CREATE TABLE checkpoint(id TEXT PRIMARY KEY,manifest_artifact_id TEXT)",
    ];
    let alterations: &[&str] = if super::database::EVENT_HISTORY_ACTIVE {
        &indexed
    } else {
        &legacy
    };
    for alteration in alterations {
        let root = tempfile::tempdir()?;
        let connection = super::database::HistoryConnection::open(root.path())?;
        connection.execute_batch(alteration)?;
        drop(connection);
        for result in [
            super::database::HistoryConnection::open(root.path()),
            super::database::HistoryConnection::read_only(root.path()),
        ] {
            let error = result.err().expect("changed schema must fail");
            assert!(format!("{error:#}").contains("incompatible"));
        }
    }
    Ok(())
}

/// Both readers reject an older or newer version without modifying its records.
#[test]
fn mismatched_versions_reject_both_open_modes() -> Result<()> {
    for version in [super::state::VERSION - 1, super::state::VERSION + 1] {
        let root = tempfile::tempdir()?;
        let connection = super::database::HistoryConnection::open(root.path())?;
        connection.pragma_update(None, "user_version", version)?;
        drop(connection);
        assert!(super::database::HistoryConnection::open(root.path()).is_err());
        assert!(super::database::HistoryConnection::read_only(root.path()).is_err());
        assert_eq!(
            super::test::raw_connection(root.path())?.pragma_query_value(
                None,
                "user_version",
                |row| row.get::<_, u32>(0)
            )?,
            version
        );
    }
    Ok(())
}

/// A version marker cannot certify an incomplete schema or authorize repairing it in place.
#[test]
fn matching_version_missing_table_is_rejected_on_every_open() -> Result<()> {
    let root = tempfile::tempdir()?;
    let connection = super::database::HistoryConnection::open(root.path())?;
    if connection.uses_event_history() {
        connection.execute_batch("DROP TABLE artifact_reference")?;
        drop(connection);
        for result in [
            SqliteStore::open(root.path()),
            SqliteStore::read_only(root.path()),
        ] {
            let error = result.err().expect("incomplete current schema must fail");
            let message = format!("{error:#}");
            assert!(
                message.contains("incompatible") && message.contains("artifact_reference"),
                "{message}"
            );
        }
        let connection = super::test::raw_connection(root.path())?;
        assert_eq!(
            connection.pragma_query_value(None, "user_version", |row| row.get::<_, u32>(0))?,
            super::state::VERSION,
        );
        let table_exists: bool = connection.query_row(
            "SELECT EXISTS(SELECT 1 FROM sqlite_schema WHERE name = 'artifact_reference')",
            [],
            |row| row.get(0),
        )?;
        assert!(
            !table_exists,
            "opening must not repair incompatible disposable state"
        );
        return Ok(());
    }
    connection.execute_batch(
        "DROP TABLE terminal_request;
         DROP TABLE session_question_operation;
         DROP TABLE session_question_revision;
         DROP TABLE session_question_record;
         DROP TABLE session_question_state;
         DROP TABLE check_inbox_session;
         DROP TABLE check_inbox_operation;
         DROP TABLE check_inbox_submitted;
         DROP TABLE exchange_tool_timing;
         DROP TABLE exchange_usage_report;
         DROP TABLE exchange_usage_completion;
         DROP TABLE exchange_usage_fingerprint;
         DROP TABLE exchange_turn_header;
         DROP TABLE exchange_source_node;
         DROP TABLE observed_tool_location;
         DROP TABLE observed_source_node;
         DROP TABLE observed_item_chunk;
         DROP TABLE observed_item_record;
         DROP TABLE observed_usage_report;
         DROP TABLE observed_usage_completion;
         DROP TABLE observed_exchange_record;
         DROP TABLE observed_thread_event;
         DROP TABLE observed_host_event;
         DROP TABLE observed_pending_file;
         DROP TABLE agent_message_record;",
    )?;
    drop(connection);

    for result in [
        super::database::HistoryConnection::open(root.path()),
        super::database::HistoryConnection::read_only(root.path()),
    ] {
        let error = result.err().expect("incomplete current schema must fail");
        let message = format!("{error:#}");
        assert!(
            [
                "terminal_request",
                "session_question_operation",
                "session_question_revision",
                "session_question_record",
                "session_question_state",
                "check_inbox_session",
                "check_inbox_operation",
                "check_inbox_submitted",
                "exchange_tool_timing",
                "exchange_usage_report",
                "exchange_usage_completion",
                "exchange_usage_fingerprint",
                "exchange_turn_header",
                "exchange_source_node",
                "observed_tool_location",
                "observed_source_node",
                "observed_item_chunk",
                "observed_item_record",
                "observed_usage_report",
                "observed_usage_completion",
                "observed_exchange_record",
                "observed_thread_event",
                "observed_host_event",
                "observed_pending_file",
                "agent_message_record",
            ]
            .iter()
            .all(|table| message.contains(table)),
            "{message}"
        );
    }
    let connection = super::test::raw_connection(root.path())?;
    assert_eq!(
        connection.pragma_query_value(None, "user_version", |row| row.get::<_, i64>(0))?,
        super::schema::VERSION,
    );
    let count: i64 = connection.query_row(
        "SELECT COUNT(*) FROM sqlite_master WHERE name='terminal_request'",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(
        count, 0,
        "opening must not repair incompatible disposable state"
    );
    Ok(())
}

#[test]
fn newer_databases_are_preserved_and_obsolete_history_is_deleted() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = SqliteStore::open(root.path())?;
    store.save_session(&session("session", "workspace"))?;
    if store.uses_event_history() {
        let version = super::state::VERSION + 1;
        store
            .connection
            .pragma_update(None, "user_version", version)?;
        for result in [
            SqliteStore::open(root.path()),
            SqliteStore::read_only(root.path()),
        ] {
            let error = result.err().expect("newer schema must fail");
            let message = format!("{error:#}");
            assert!(
                message.contains(&format!("schema version {version} is incompatible")),
                "{message}"
            );
        }
        assert_eq!(
            store
                .connection
                .pragma_query_value(None, "user_version", |row| row.get::<_, u32>(0))?,
            version
        );
        assert!(store.load_session("session")?.is_some());
        return Ok(());
    }
    let payload = r#"{"turn":[{"id":"turn","tool":{"item":{"call":{"output":"retained"}}}}]}"#;
    store.connection.execute(
        "INSERT INTO exchange_record(id,session_id,ordinal,payload) VALUES('old','session',1,?1)",
        [payload],
    )?;
    store.connection.execute_batch("PRAGMA user_version=0; CREATE TRIGGER refuse_conversion BEFORE UPDATE ON exchange_record BEGIN SELECT RAISE(ABORT,'conversion failed'); END;")?;
    assert!(SqliteStore::open(root.path()).is_err());
    assert_eq!(
        store
            .connection
            .pragma_query_value(None, "user_version", |row| row.get::<_, i64>(0))?,
        0
    );
    assert_eq!(
        store
            .connection
            .query_row("SELECT COUNT(*) FROM tool_output_chunk", [], |row| row
                .get::<_, i64>(0))?,
        0
    );
    store
        .connection
        .execute_batch("DROP TRIGGER refuse_conversion")?;
    drop(store);
    std::fs::rename(
        super::state::directory(root.path()),
        root.path().join("state/v0"),
    )?;
    let migrated = SqliteStore::open(root.path())?;
    assert!(migrated.load_exchange("old")?.is_none());
    let mut store = migrated;
    store.save_session(&session("current", "workspace"))?;
    store
        .connection
        .pragma_update(None, "user_version", super::schema::VERSION + 1)?;
    let error = SqliteStore::open(root.path())
        .err()
        .expect("newer schema must fail");
    assert!(format!("{error:#}").contains("newer than supported"));
    assert!(store.load_session("current")?.is_some());
    Ok(())
}
