//! Open saved sessions and check their leases across history connections.

#![allow(
    clippy::disallowed_methods,
    reason = "these fixtures own their SQLite handles and verify store admission directly"
)]

use super::fixtures::session;
use std::fs::{self, OpenOptions};

use forge_harness::error::Result;
use forge_harness::history::{HistoryStore, prune_history, state};
use forge_harness::session::SessionInfo;
use forge_history::{objects, schema::REVISION, session::metadata::tombstones};
use rusqlite::Connection;

/// Reopen a goal with its accepted entry, pending continuation, and progress evidence.
#[test]
fn saved_goal_preserves_pending_work_and_checkpoint() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = HistoryStore::open(root.path())?;
    store.save_session(&saved_session()?)?;

    let legacy = serde_json::json!({
        "id": "catalog-task",
        "revision": "catalog-revision",
        "observation_revision": "catalog-turn-revision",
        "auto_accept_plan": false,
        "plan_execution": null,
        "created_at_ms": 1,
        "updated_at_ms": 3,
        "kind": "goal",
        "phase": "work",
        "status": "running",
        "goal": {
            "objective": "Index the seed library",
            "state": "active",
            "continuation": {
                "turn_count": 1,
                "max_turn_count": 4,
                "consecutive_no_progress": 0,
                "max_consecutive_no_progress": 2
            },
            "observed_checkpoint": "seed-catalog-checkpoint"
        },
        "entry": {
            "id": "catalog-entry",
            "instruction": { "kind": { "kind": "task_step", "step": { "step": "goal_start" } } },
            "delivery": "accepted"
        },
        "turn": {
            "id": { "exchange_ordinal": 1, "turn_ordinal": 0 },
            "continuation": {
                "id": "catalog-continuation",
                "reason": "Index the next shelf",
                "display": null,
                "delivery": "pending",
                "work": {
                    "kind": "provider",
                    "instruction": { "kind": { "kind": "task_step", "step": { "step": "goal_continue" } } }
                }
            }
        },
        "observed_turn": { "exchange_ordinal": 2, "turn_ordinal": 0 },
        "exchange_progress": {
            "exchange_id": "catalog-exchange",
            "observation_revision": "catalog-turn-revision",
            "task_kind": "goal",
            "progressed": true,
            "refusal": null
        }
    });
    let mut connection = Connection::open(state::database(root.path()))?;
    let transaction = connection.transaction()?;
    forge_history::session::row::set_task(&transaction, "session", Some(&legacy), 3)?;
    transaction.commit()?;
    drop(connection);
    drop(store);

    let store = HistoryStore::read_only(root.path())?;
    let task = store
        .load_session("session")?
        .expect("saved session")
        .active_task
        .expect("saved goal");
    let saved = serde_json::to_value(task)?;
    assert_eq!(saved["entry"], legacy["entry"]);
    assert_eq!(saved["turn"], legacy["turn"]);
    assert_eq!(saved["goal"], legacy["goal"]);
    assert_eq!(saved["exchange_progress"], legacy["exchange_progress"]);
    Ok(())
}

/// Refuse incompatible revisions before decoding session fields and leave their contents intact.
#[test]
fn unsupported_history_preserves_the_original_revision_and_session() -> Result<()> {
    // Revisions 118 and 119 are both supported migration inputs.
    for version in [117, REVISION + 1] {
        let root = tempfile::tempdir()?;
        HistoryStore::open(root.path())?.save_session(&saved_session()?)?;
        let connection = Connection::open(state::database(root.path()))?;
        connection.execute("UPDATE session SET settings='unknown-shape'", [])?;
        connection.pragma_update(None, "user_version", version)?;
        drop(connection);

        for result in [
            HistoryStore::open(root.path()),
            HistoryStore::read_only(root.path()),
        ] {
            let error = result.err().expect("accepted incompatible history");
            let message = format!("{error:#}");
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

/// A failed claim leaves the lease free. A stale release cannot revoke its successor.
#[test]
fn session_lease_survives_failed_claims_and_stale_releases() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = HistoryStore::open(root.path())?;
    assert!(store.acquire_session_lease("session", "previous").is_err());
    store.save_session(&saved_session()?)?;
    let mut current = store.acquire_session_lease("session", "current")?;
    assert_eq!(current.lease_owner.as_deref(), Some("current"));
    let mut other = HistoryStore::open(root.path())?;
    assert!(
        other
            .acquire_session_lease("session", "competitor")
            .is_err()
    );
    assert!(store.release_session_lease("session", "previous").is_err());
    assert!(store.save_leased_session(&current, "previous").is_err());
    assert!(store.delete_session("session").is_err());
    current.model = "updated".into();
    store.save_leased_session(&current, "current")?;
    store.release_session_lease("session", "current")?;
    other.acquire_session_lease("session", "successor")?;
    assert!(store.save_leased_session(&current, "current").is_err());
    other.release_session_lease("session", "successor")?;
    drop(other);
    drop(store);

    let reopened = HistoryStore::open(root.path())?;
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
    let mut store = HistoryStore::open(root.path())?;
    store.save_session(&saved_session()?)?;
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

    let reopened = HistoryStore::open(root.path())?;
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
    forge_history::layout::prepare(root.path())?;
    fs::create_dir_all(root.path().join("state/v1"))?;
    fs::create_dir_all(root.path().join("state/v2"))?;
    fs::create_dir_all(root.path().join("state-locks"))?;
    let lease = OpenOptions::new()
        .read(true)
        .write(true)
        .create_new(true)
        .open(root.path().join("state-locks/v1.lock"))?;
    lease.lock_shared()?;
    fs::write(root.path().join("state/v1/retained"), "keep")?;
    let report = state::clear(root.path())?;
    assert_eq!(report.retained.len(), 1);
    assert!(root.path().join("state/v1/retained").is_file());
    assert!(!root.path().join("state/v2").exists());
    Ok(())
}

/// Create a resumable conversation with an existing native thread.
fn saved_session() -> Result<SessionInfo> {
    let mut session = session("session", "workspace")?;
    session.name = "Session".into();
    session.provider = "fixture-beta".into();
    session.provider_session_id = Some("native-history".into());
    Ok(session)
}

#[test]
fn aside_context_uses_current_origin_and_plan_view_clears_it() -> Result<()> {
    use forge_harness::history::state;
    use forge_history::session::SessionParent;
    let root = tempfile::tempdir()?;
    let mut store = HistoryStore::open(root.path())?;
    let database = rusqlite::Connection::open(state::database(root.path()))?;
    for (id, origin) in [
        ("workspace", SessionParent::Background),
        ("aside", SessionParent::Aside("workspace".into())),
        ("fork", SessionParent::Fork("aside".into())),
        ("nested", SessionParent::Aside("fork".into())),
        (
            "review",
            SessionParent::InlineDiscussion(Some("fork".into())),
        ),
    ] {
        store.save_session(&session(id, "/workspace")?)?;
        let (kind, parent) = origin.columns();
        database.execute(
            "UPDATE session SET session_type = ?1, parent_id = ?2 WHERE id = ?3",
            rusqlite::params![kind, parent, id],
        )?;
    }
    database.execute(
        "UPDATE session SET name = 'renamed' WHERE id = 'workspace'",
        [],
    )?;
    let fork = store.load_session("fork")?.unwrap();
    assert!(fork.background);
    let origin = fork.aside.unwrap();
    assert_eq!(origin.session_id, "workspace");
    assert_eq!(origin.session_name, "renamed");
    let nested = store.load_session("nested")?.unwrap();
    assert!(nested.background);
    assert_eq!(nested.aside.unwrap().session_id, "fork");
    let review = store.load_session("review")?.unwrap();
    assert!(review.background);
    assert!(review.aside.is_none());
    Ok(())
}
