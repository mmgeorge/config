use crate::error::Result;
use rusqlite::{Connection, params};

use super::{graph::retained_history, prune_history};
use crate::storage::SqliteStore;
use forge_harness_storage::retention::sweep;
use forge_harness_storage::session::metadata::tombstones;
use crate::{
    provider::ProviderInput,
    storage::event_store::{
        notice::{self, NoticeKind, NoticeOwner, NoticeRowWrite, PlanNotice},
        pending_messages::{self, PendingMessage},
    },
};

#[test]
fn deletion_sweep_resumes_failed_cleanup_and_preserves_other_tombstones() -> Result<()> {
    let root = tempfile::tempdir()?;
    let mut store = crate::storage::SqliteStore::open(root.path())?;
    session(&store.connection, "source", None)?;
    store.connection.execute(
        "INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, opening_stream_id, opening_text_end_byte, opening_text)
         VALUES (1, 'source', 1, 0, 0, 'opening', 3, 'abc')",
        [],
    )?;
    let transaction = store.connection.transaction()?;
    transaction.execute_batch(
        "INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms, finished_at_ms)
         VALUES (1, 1, 'mock', 4, 1, 2);",
    )?;
    session(&transaction, "child", Some(("source", Some(1))))?;
    session(&transaction, "grandchild", Some(("child", None)))?;
    for (id, recipient) in [("dead-message", "source"), ("live-message", "grandchild")] {
        let input = PendingMessage::prepare(
            id.into(),
            recipient.into(),
            &ProviderInput::from_user_text(id),
        )?;
        pending_messages::enqueue(&transaction, &input)?;
    }
    transaction.commit()?;
    store.mark_event_session_deleted("source", 4)?;
    store.mark_event_session_deleted("child", 5)?;
    sweep_candidates(&mut store, [("source".into(), || {
        forge_harness_storage::bail!("reachable source must keep its files")
    })])?;
    let transaction = store.connection.transaction()?;
    let retained = retained_history(&transaction, &["source".into()].into())?;
    assert!(retained.exchanges.contains(&1));
    let pending: String =
        transaction.query_row("SELECT id FROM pending_messages", [], |row| row.get(0))?;
    assert_eq!(pending, "live-message");
    transaction.commit()?;

    store.mark_event_session_deleted("grandchild", 6)?;
    assert!(
        sweep_candidates(&mut store, [("grandchild".into(), || {
                forge_harness_storage::bail!("interrupted file cleanup")
            })])
            .is_err()
    );
    drop(store);

    let mut reopened = crate::storage::SqliteStore::open(root.path())?;
    assert_eq!(
        tombstones(&reopened.connection)?,
        ["child", "grandchild", "source"]
    );
    sweep_candidates(&mut reopened, [("grandchild".into(), || Ok(()))])?;
    assert_eq!(tombstones(&reopened.connection)?, ["child", "source"]);
    sweep_candidates(&mut reopened,
        ["child", "source"]
            .into_iter()
            .map(|id| (id.to_owned(), || Ok(()))),
    )?;
    assert!(tombstones(&reopened.connection)?.is_empty());
    let exists: bool = reopened.connection.query_row(
        "SELECT EXISTS(SELECT 1 FROM exchange WHERE opening_text = 'abc')",
        [],
        |row| row.get(0),
    )?;
    assert!(!exists);
    Ok(())
}

#[test]
fn deletion_reclaims_only_unreachable_submitted_revision_files_after_retry() -> Result<()> {
    use std::fs;

    let root = tempfile::tempdir()?;
    let mut store = crate::storage::SqliteStore::open(root.path())?;
    let files = store.event_plan_files()?;
    session(&store.connection, "source", None)?;
    session(&store.connection, "sibling", None)?;
    let transaction = store.connection.transaction()?;
    for (owner, plan, revision, overview) in [
        ("source", "plan", 1, "Referenced revision"),
        ("source", "plan", 2, "Clipped revision"),
        ("source", "plan", 3, "Current submitted revision"),
        ("sibling", "sibling-plan", 1, "Independent revision"),
    ] {
        let mut document = crate::plan::test_fixture(plan, overview);
        document.version = revision.into();
        if revision == 1 {
            files.create_working_document(owner, plan, &document)?;
        } else {
            files.write_working_document(owner, plan, &document)?;
        }
        files.submit_document_revision(owner, plan, revision, document.version)?;
    }
    transaction.execute_batch(
        r#"INSERT INTO plan (id, session_id, title, state, draft_revision, submitted_revision,
                          accepted_revision, frozen_revisions_json)
         VALUES ('plan', 'source', 'Plan', 5, 3, 3, 3, '{"1":1,"2":2,"3":3}'),
                ('sibling-plan', 'sibling', 'Sibling', 5, 1, 1, 1, '{"1":1}');"#,
    )?;
    session(&transaction, "child", Some(("source", None)))?;
    notice::insert_row(
        &transaction,
        NoticeRowWrite {
            owner: NoticeOwner::Session("sibling"),
            item_id: None,
            detail_json: None,
            display_at_ms: 1,
            heading: "Submitted the first revision",
            body: None,
            kind: NoticeKind::Plan {
                activity: PlanNotice::Submitted,
                plan_id: "plan".into(),
                revision: 1,
                review: None,
            },
        },
    )?;
    transaction.commit()?;

    let working = files.working_path("source", "plan");
    let directory = working.parent().unwrap().join("revisions");
    let clipped_json = directory.join("submitted-0002.json");
    let clipped_rendered = directory.join("submitted-0002.md");
    let clipped_navigation = directory.join("submitted-0002.index.json");
    let unknown = directory.join("unrecognized");
    fs::write(&unknown, "untracked")?;
    let rendered = fs::read(&clipped_rendered)?;
    fs::remove_file(&clipped_rendered)?;
    fs::create_dir(&clipped_rendered)?;

    store.mark_event_session_deleted("source", 4)?;
    drop(files);
    drop(store);
    let error = prune_history(root.path()).unwrap_err();
    assert!(
        crate::storage::distinct_cause_message(&error)
            .contains("submitted revision artifact is not a regular file")
    );
    assert!(!clipped_json.exists());
    assert!(clipped_navigation.is_file());
    let store = SqliteStore::open(root.path())?;
    assert_eq!(tombstones(&store.connection)?, ["source"]);
    drop(store);

    fs::remove_dir(&clipped_rendered)?;
    fs::write(&clipped_rendered, rendered)?;
    prune_history(root.path())?.expect("unowned fixture");
    let reopened = SqliteStore::open(root.path())?;
    let files = reopened.event_plan_files()?;
    for path in [clipped_json, clipped_rendered, clipped_navigation] {
        assert!(!path.exists(), "{} was not reclaimed", path.display());
    }
    assert!(unknown.is_file());
    assert_eq!(
        files.read_submitted_document("source", "plan", 1)?.overview,
        "Referenced revision"
    );
    assert_eq!(
        files.read_submitted_document("source", "plan", 3)?.overview,
        "Current submitted revision"
    );
    assert_eq!(
        files
            .read_submitted_document("sibling", "sibling-plan", 1)?
            .overview,
        "Independent revision"
    );
    let revisions: String = reopened.connection.query_row(
        "SELECT frozen_revisions_json FROM plan WHERE id = 'plan'",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(
        serde_json::from_str::<std::collections::BTreeMap<u32, u32>>(&revisions)?,
        std::collections::BTreeMap::from([(1, 1), (3, 3)])
    );
    Ok(())
}

fn sweep_candidates<Cleanup: FnOnce() -> forge_harness_storage::Result<()>>(
    store: &mut SqliteStore,
    candidates: impl IntoIterator<Item = (String, Cleanup)>,
) -> Result<()> {
    sweep::sweep(
        &mut store.connection,
        candidates,
        super::graph::task_checkpoints,
        |_, _, _| Ok(false),
    )?;
    Ok(())
}

fn session(connection: &Connection, id: &str, fork: Option<(&str, Option<i64>)>) -> Result<()> {
    connection.execute(
        "INSERT INTO session (id, workspace_path, name, session_type, parent_id, provider, settings,
                              deleted, created_at_ms, updated_at_ms)
         VALUES (?1, '.', ?1, ?2, ?3, 'mock', '{}', 0, 1, 1)",
        params![id, if fork.is_some() { 5 } else { 0 }, fork.map(|(parent, _)| parent)],
    )?;
    if let Some((_, turn_id)) = fork {
        connection.execute(
            "INSERT INTO fork (session_id, state, source_turn_id) VALUES (?1, ?2, ?3)",
            params![id, if turn_id.is_some() { 1 } else { 5 }, turn_id],
        )?;
    }
    Ok(())
}
