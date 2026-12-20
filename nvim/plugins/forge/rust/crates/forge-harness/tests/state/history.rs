//! Exercise independent history opens and ownership against disposable state roots.
#![allow(
    clippy::disallowed_methods,
    reason = "these fixtures own their SQLite handles and verify store admission directly"
)]

use std::fs::{self, OpenOptions};

use forge_harness::error::Result;
use forge_harness::{
    session::{HarnessSession, SessionStore},
    storage::{SqliteStore, objects, prune_history, state},
};
use forge_harness_storage::{schema::REVISION, session::metadata::tombstones};
use rusqlite::Connection;

/// Refuse incompatible revisions before decoding session fields and leave their contents intact.
#[test]
fn unsupported_history_preserves_the_original_revision_and_session() -> Result<()> {
    // Revisions 118 and 119 are both supported migration inputs.
    for version in [117, REVISION + 1] {
        let root = tempfile::tempdir()?;
        SqliteStore::open(root.path())?.save_session(&session()?)?;
        let connection = Connection::open(state::database(root.path()))?;
        connection.execute("UPDATE session SET settings='unknown-shape'", [])?;
        connection.pragma_update(None, "user_version", version)?;
        drop(connection);

        for result in [
            SqliteStore::open(root.path()),
            SqliteStore::read_only(root.path()),
        ] {
            let error = result.err().expect("accepted incompatible history");
            let message = forge_harness::storage::distinct_cause_message(&error);
            assert!(
                message.contains(&format!("schema version {version} is incompatible")),
                "{message}"
            );
        }
        let connection = Connection::open(state::database(root.path()))?;
        assert_eq!(
            connection.pragma_query_value(None, "user_version", |row| row.get::<_, u32>(0))?,
            version
        );
        let settings: String = connection.query_row(
            "SELECT settings FROM session WHERE id = 'session'",
            [],
            |row| row.get(0),
        )?;
        assert_eq!(settings, "unknown-shape");
    }
    Ok(())
}

/// A failed claim leaves no owner and a stale release cannot revoke its successor.
#[test]
fn session_lease_survives_failed_claims_and_stale_releases() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = SqliteStore::open(root.path())?;
    assert!(store.acquire_session_lease("session", "previous").is_err());
    store.save_session(&session()?)?;
    let mut current = store.acquire_session_lease("session", "current")?;
    assert_eq!(current.lease_owner.as_deref(), Some("current"));
    let mut other = SqliteStore::open(root.path())?;
    assert!(
        other
            .acquire_session_lease("session", "competitor")
            .is_err()
    );
    assert!(store.release_session_lease("session", "previous").is_err());
    assert!(store.save_owned_session(&current, "previous").is_err());
    assert!(store.delete_session("session").is_err());
    current.model = "updated".into();
    store.save_owned_session(&current, "current")?;
    store.release_session_lease("session", "current")?;
    other.acquire_session_lease("session", "successor")?;
    assert!(store.save_owned_session(&current, "current").is_err());
    other.release_session_lease("session", "successor")?;
    drop(other);
    drop(store);

    let reopened = SqliteStore::open(root.path())?;
    let resumed = reopened.load_session("session")?.unwrap();
    assert_eq!(resumed.model, "updated");
    assert_eq!(
        resumed.provider_session_id.as_deref(),
        Some("native-history")
    );
    assert_eq!(reopened.list_session(None)?.len(), 1);
    Ok(())
}

/// A committed deletion stays logical until explicit pruning owns the version.
#[test]
fn deleted_session_stays_hidden_until_explicit_prune() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = SqliteStore::open(root.path())?;
    store.save_session(&session()?)?;
    let object_id = objects::open(root.path())?.put(b"unreferenced session object")?;
    let object = forge_checkpoint::object_path(
        &state::directory(root.path()).join("objects/sha256"),
        &object_id,
    )?;
    store.delete_session("session")?;
    assert!(store.load_session("session")?.is_none());
    assert!(object.is_file());
    assert_eq!(prune_history(root.path())?, None);
    drop(store);

    let reopened = SqliteStore::open(root.path())?;
    assert!(reopened.list_session(None)?.is_empty());
    let connection = Connection::open(state::database(root.path()))?;
    assert_eq!(tombstones(&connection)?, ["session"]);
    drop(connection);
    drop(reopened);
    assert!(object.is_file());

    assert_eq!(prune_history(root.path())?, Some(1));
    assert!(!object.try_exists()?);
    let connection = Connection::open(state::database(root.path()))?;
    assert!(tombstones(&connection)?.is_empty());
    drop(connection);
    assert_eq!(prune_history(root.path())?, Some(0));
    Ok(())
}

/// A legacy-only lease protects its whole version while unlocked siblings can be removed.
#[test]
fn legacy_lease_retains_only_its_version() -> Result<()> {
    let root = tempfile::tempdir()?;
    forge_harness_storage::layout::prepare(root.path())?;
    fs::create_dir_all(root.path().join("state/v1"))?;
    fs::create_dir_all(root.path().join("state/v2"))?;
    fs::create_dir_all(root.path().join("state-locks"))?;
    let owner = OpenOptions::new()
        .read(true)
        .write(true)
        .create_new(true)
        .open(root.path().join("state-locks/v1.lock"))?;
    owner.lock_shared()?;
    fs::write(root.path().join("state/v1/retained"), "keep")?;
    let report = state::clear(root.path())?;
    assert_eq!(report.retained.len(), 1);
    assert!(root.path().join("state/v1/retained").is_file());
    assert!(!root.path().join("state/v2").exists());
    Ok(())
}

/// Create a resumable conversation with an existing native thread.
fn session() -> Result<HarnessSession> {
    let mut session = super::persistence::session("session", "workspace")?;
    session.name = "Session".into();
    session.provider = "fixture-beta".into();
    session.provider_session_id = Some("native-history".into());
    Ok(session)
}
