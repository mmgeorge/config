use anyhow::Result;
use rusqlite::Connection;
use serde_json::json;

use super::{
    Artifact, ArtifactReference, CheckpointRecord, ObjectStore, ReferenceScope, StorageKind,
    artifact_get, artifact_insert, artifact_put, checkpoint_get, checkpoint_manifest,
    checkpoint_put, reference_insert, reference_list,
};
use crate::{
    exchange::ExchangeState,
    storage::event_store::{checkpoint, exchange::ExchangeOwner, schema},
};

#[test]
fn references_list_in_order_without_resolving_retained_bytes() -> Result<()> {
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    let scope = ReferenceScope {
        owner_kind: "prompt",
        owner_id: "prompt-id",
        role: "attachment",
    };
    let artifact = Artifact {
        id: "retained-file".into(),
        storage_kind: StorageKind::Git,
        object_key: "unopened-blob".into(),
        byte_length: 9,
    };
    let later = ArtifactReference {
        ordinal: 1,
        artifact,
        details: Some(json!({ "filename": "later.txt" })),
    };
    assert!(reference_insert(&transaction, scope, &later).is_err());
    artifact_insert(&transaction, &later.artifact)?;
    artifact_insert(&transaction, &later.artifact)?;
    let conflicting = Artifact {
        id: later.artifact.id.clone(),
        storage_kind: later.artifact.storage_kind,
        object_key: later.artifact.object_key.clone(),
        byte_length: 10,
    };
    assert!(artifact_insert(&transaction, &conflicting).is_err());
    reference_insert(&transaction, scope, &later)?;
    reference_insert(&transaction, scope, &later)?;
    let first = ArtifactReference {
        ordinal: 0,
        artifact: artifact_get(&transaction, &later.artifact.id)?.unwrap(),
        details: Some(json!({ "filename": "first.txt" })),
    };
    reference_insert(&transaction, scope, &first)?;
    let conflicting = ArtifactReference {
        ordinal: later.ordinal,
        artifact: artifact_get(&transaction, &later.artifact.id)?.unwrap(),
        details: None,
    };
    assert!(reference_insert(&transaction, scope, &conflicting).is_err());
    transaction.commit()?;

    assert_eq!(reference_list(&connection, scope)?, vec![first, later]);
    let other_owner = ReferenceScope {
        owner_kind: "check",
        ..scope
    };
    assert!(reference_list(&connection, other_owner)?.is_empty());
    Ok(())
}

#[test]
fn rollback_discards_metadata_but_stored_bytes_can_be_reused() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let objects = ObjectStore::open(directory.path())?;
    let mut connection = database()?;
    let transaction = connection.transaction()?;
    let artifact = artifact_put(&transaction, &objects, b"some bytes")?;
    transaction.rollback()?;
    assert!(artifact_get(&connection, &artifact.id)?.is_none());

    let transaction = connection.transaction()?;
    assert_eq!(
        artifact_put(&transaction, &objects, b"some bytes")?,
        artifact
    );
    transaction.commit()?;
    let restored = artifact_get(&connection, &artifact.id)?.unwrap();
    assert_eq!(restored.read(&objects, None)?, b"some bytes");
    Ok(())
}

#[test]
fn checkpoints_share_matching_snapshots_and_keep_the_first_manifest() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let objects = ObjectStore::open(directory.path())?;
    let mut connection = database()?;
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
        checkpoint_manifest(&transaction, &first)?.as_deref(),
        Some(first_artifact.as_str())
    );
    transaction.execute(
        "INSERT INTO session (id, workspace_path, name, purpose, provider, settings, deleted, created_at_ms, updated_at_ms)
         VALUES ('second-session', 'workspace', 'Second session', '{}', 'mock', '{}', 0, 21, 21)",
        [],
    )?;
    let owner = ExchangeOwner {
        session_id: "second-session",
        exchange_id: "exchange",
    };
    owner.open(&transaction, 22, ExchangeState::Running)?;
    let capture = checkpoint::capture(&transaction, owner, checkpoint::Role::Initial, &first, 29)?;
    let snapshot = checkpoint::load(
        &transaction,
        &objects,
        owner,
        checkpoint::Role::Initial,
        capture,
    )?
    .expect("the checkpoint should be visible");
    assert_eq!(snapshot.session_id, "second-session");
    assert_eq!(snapshot.id, first);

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

fn database() -> Result<Connection> {
    let mut connection = Connection::open_in_memory()?;
    connection.pragma_update(None, "foreign_keys", "ON")?;
    schema::initialize(&mut connection, 1)?;
    Ok(connection)
}
