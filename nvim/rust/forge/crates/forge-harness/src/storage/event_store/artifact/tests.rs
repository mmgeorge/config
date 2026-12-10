use anyhow::Result;
use rusqlite::Connection;

use super::{
    CheckpointRecord, ObjectStore, checkpoint_get, checkpoint_put, record::checkpoint_manifest,
};

#[test]
fn checkpoints_share_matching_snapshots_and_keep_the_first_manifest() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let objects = ObjectStore::open(directory.path())?;
    #[expect(
        clippy::disallowed_methods,
        reason = "exercise artifact writes against a disposable schema"
    )]
    let mut connection = Connection::open_in_memory()?;
    connection.pragma_update(None, "foreign_keys", "ON")?;
    connection.execute_batch(include_str!("../schema_v114.sql"))?;
    let mut manifest = CheckpointRecord {
        id: "capture".into(),
        session_id: "first-session".into(),
        workspace: "workspace".into(),
        head: "UNBORN".into(),
        tree: None,
        retained: None,
        file: Vec::new(),
        deleted: Vec::new(),
        checkout: Default::default(),
        excluded: Default::default(),
        created_at_ms: 19,
    };
    let transaction = connection.transaction()?;
    let first = checkpoint_put(&transaction, &objects, &manifest)?;
    let first_artifact = checkpoint_manifest(&transaction, &first)?.unwrap();
    manifest.id = "recapture".into();
    manifest.session_id = "second-session".into();
    manifest.created_at_ms = 29;
    assert_eq!(checkpoint_put(&transaction, &objects, &manifest)?, first);
    assert_eq!(
        checkpoint_manifest(&transaction, &first)?,
        Some(first_artifact)
    );

    manifest.head = "different-head".into();
    assert_ne!(checkpoint_put(&transaction, &objects, &manifest)?, first);
    manifest.head = "UNBORN".into();
    manifest.deleted.push("removed.txt".into());
    let changed = checkpoint_put(&transaction, &objects, &manifest)?;
    assert_ne!(first, changed);
    transaction.commit()?;

    let restored = checkpoint_get(&connection, &objects, &first)?.unwrap();
    assert_eq!(restored.created_at_ms, 19);
    assert_eq!(restored.id, "capture");
    assert_eq!(
        checkpoint_get(&connection, &objects, &changed)?
            .unwrap()
            .deleted,
        vec!["removed.txt".to_owned()]
    );
    assert!(checkpoint_get(&connection, &objects, "missing")?.is_none());
    Ok(())
}
