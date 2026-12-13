use super::{SqliteStore, test::session};
use crate::session::SessionStore;
use anyhow::Result;

/// A committed deletion leaves object reclamation pending until the version becomes idle.
#[test]
fn deleted_session_requests_reclamation_until_the_idle_sweep_finishes() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = SqliteStore::open(root.path())?;
    store.save_session(&session("discarded", "workspace"))?;
    let object_id = store.objects.put(b"unreferenced session object")?;
    let object = crate::storage::objects::path(root.path(), &object_id)?;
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
#[expect(
    clippy::disallowed_methods,
    reason = "verify independent admission of altered disposable history"
)]
fn matching_version_rejects_changed_structure() -> Result<()> {
    let alterations = [
        "DROP INDEX session_workspace_activity",
        "DROP INDEX exchange_session_opening",
        "DROP TABLE checkpoint; CREATE TABLE checkpoint(id TEXT PRIMARY KEY,manifest_artifact_id TEXT)",
    ];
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
#[expect(
    clippy::disallowed_methods,
    reason = "verify independent admission of altered disposable history"
)]
fn mismatched_versions_reject_both_open_modes() -> Result<()> {
    for version in [
        super::event_store::REVISION - 2,
        super::event_store::REVISION + 1,
    ] {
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
#[expect(
    clippy::disallowed_methods,
    reason = "verify independent admission of altered disposable history"
)]
fn matching_version_missing_table_is_rejected_on_every_open() -> Result<()> {
    let root = tempfile::tempdir()?;
    let connection = super::database::HistoryConnection::open(root.path())?;
    {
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
            super::event_store::REVISION,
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
        Ok(())
    }
}

#[test]
fn newer_databases_are_preserved_and_obsolete_history_is_deleted() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = SqliteStore::open(root.path())?;
    store.save_session(&session("session", "workspace"))?;
    {
        let version = super::event_store::REVISION + 1;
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
        Ok(())
    }
}
