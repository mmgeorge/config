use std::path::Path;

use anyhow::{Context, Result, anyhow, ensure};
use rusqlite::{Connection, OptionalExtension, Row, params};
use serde_json::Value;

use crate::{checkpoint::CheckpointRecord, plan::digest, storage::objects::ObjectStore};

/// Selects the reader for retained bytes.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum StorageKind {
    /// Forge's SHA-256 object store.
    Object,
    /// A Git blob in a retained object repository.
    Git,
}

/// Identifies retained bytes without opening their storage.
#[derive(Debug, Eq, PartialEq)]
pub(super) struct Artifact {
    /// Stable ID referenced by owners.
    pub(super) id: String,
    /// Reader that resolves the object key.
    pub(super) storage_kind: StorageKind,
    /// Verified content identity in the reader's format.
    pub(super) object_key: String,
    /// Size of the original bytes.
    pub(super) byte_length: u64,
}

impl Artifact {
    /// Read and verify the retained bytes. Git reads require the owning repository.
    pub(super) fn read(
        &self,
        objects: &ObjectStore,
        git_repository: Option<&Path>,
    ) -> Result<Vec<u8>> {
        let bytes = match self.storage_kind {
            StorageKind::Object => objects.get(&self.object_key)?,
            StorageKind::Git => {
                let repository =
                    git_repository.context("Git artifact requires its retained repository")?;
                let file = forge_git::checkpoint::BaseFile {
                    object_id: self.object_key.clone(),
                    mode: 0o100644,
                    checkout: Default::default(),
                };
                forge_git::checkpoint::read_blob(repository, &file)?
            }
        };
        ensure!(
            u64::try_from(bytes.len())? == self.byte_length,
            "artifact {} length differs from stored metadata",
            self.id
        );
        Ok(bytes)
    }
}

/// Scopes ordered references to one owner and one use.
#[derive(Clone, Copy)]
pub(super) struct ReferenceScope<'a> {
    /// Kind of record that retains the artifact.
    pub(super) owner_kind: &'a str,
    /// Identity of the retaining record.
    pub(super) owner_id: &'a str,
    /// Use of the reference within the owner.
    pub(super) role: &'a str,
}

/// Resolves an ordered reference to metadata and its retained artifact.
#[derive(Debug, Eq, PartialEq)]
pub(super) struct ArtifactReference {
    /// Position among references of the same owner and role.
    pub(super) ordinal: u64,
    /// Retained file metadata.
    pub(super) artifact: Artifact,
    /// Reference-specific facts, such as the original filename.
    pub(super) details: Option<Value>,
}

/// Store bytes by content identity and register their metadata in the caller's transaction.
///
/// A rollback may leave unreachable bytes for object cleanup.
pub(super) fn artifact_put(
    connection: &Connection,
    objects: &ObjectStore,
    bytes: &[u8],
) -> Result<Artifact> {
    let object_key = objects.put(bytes)?;
    let artifact = Artifact {
        id: object_key.clone(),
        storage_kind: StorageKind::Object,
        object_key,
        byte_length: u64::try_from(bytes.len())?,
    };
    artifact_insert(connection, &artifact)?;
    Ok(artifact)
}

/// Register already retained bytes. An exact retry reuses the metadata.
pub(super) fn artifact_insert(connection: &Connection, artifact: &Artifact) -> Result<()> {
    let storage_kind = match artifact.storage_kind {
        StorageKind::Object => "object",
        StorageKind::Git => "git",
    };
    let inserted = connection.execute(
        "INSERT INTO artifact (id, storage_kind, object_key, byte_length)
         VALUES (?1, ?2, ?3, ?4) ON CONFLICT(id) DO NOTHING",
        params![
            artifact.id,
            storage_kind,
            artifact.object_key,
            i64::try_from(artifact.byte_length)?,
        ],
    )?;
    ensure!(
        inserted != 0 || artifact_get(connection, &artifact.id)?.as_ref() == Some(artifact),
        "artifact {} already identifies different retained bytes",
        artifact.id
    );
    Ok(())
}

/// Look up metadata without reading the object. An absent row yields `None`.
pub(super) fn artifact_get(connection: &Connection, id: &str) -> Result<Option<Artifact>> {
    let mut statement = connection
        .prepare("SELECT id, storage_kind, object_key, byte_length FROM artifact WHERE id = ?1")?;
    let mut rows = statement.query([id])?;
    rows.next()?.map(|row| decode_artifact(row, 0)).transpose()
}

/// Attach already registered bytes. Commit the reference with its owner.
///
/// An exact retry preserves the existing position and details. A conflicting
/// use of the same position fails.
pub(super) fn reference_insert(
    connection: &Connection,
    scope: ReferenceScope<'_>,
    reference: &ArtifactReference,
) -> Result<()> {
    let ordinal = i64::try_from(reference.ordinal)?;
    let details = reference
        .details
        .as_ref()
        .map(serde_json::to_string)
        .transpose()?;
    let artifact_id = &reference.artifact.id;
    ensure!(
        artifact_get(connection, artifact_id)?.as_ref() == Some(&reference.artifact),
        "artifact reference requires registered metadata for {artifact_id}"
    );
    let inserted = connection.execute(
        "INSERT INTO artifact_reference (owner_kind, owner_id, role, ordinal, artifact_id, details)
         VALUES (?1, ?2, ?3, ?4, ?5, ?6)
         ON CONFLICT(owner_kind, owner_id, role, ordinal) DO NOTHING",
        params![
            scope.owner_kind,
            scope.owner_id,
            scope.role,
            ordinal,
            artifact_id,
            details,
        ],
    )?;
    if inserted == 0 {
        let mut statement = connection.prepare(
            "SELECT artifact_reference.ordinal, artifact_reference.details,
                    artifact.id, artifact.storage_kind, artifact.object_key, artifact.byte_length
             FROM artifact_reference JOIN artifact ON artifact_reference.artifact_id = artifact.id
             WHERE owner_kind = ?1 AND owner_id = ?2 AND role = ?3 AND ordinal = ?4",
        )?;
        let mut rows = statement.query(params![
            scope.owner_kind,
            scope.owner_id,
            scope.role,
            ordinal
        ])?;
        let existing = rows.next()?.map(decode_reference).transpose()?;
        ensure!(
            existing.as_ref() == Some(reference),
            "artifact reference for {} {} role {} at ordinal {ordinal} conflicts",
            scope.owner_kind,
            scope.owner_id,
            scope.role
        );
    }
    Ok(())
}

/// List references in ordinal order using SQLite metadata alone.
pub(super) fn reference_list(
    connection: &Connection,
    scope: ReferenceScope<'_>,
) -> Result<Vec<ArtifactReference>> {
    let mut statement = connection.prepare(
        "SELECT artifact_reference.ordinal, artifact_reference.details,
                artifact.id, artifact.storage_kind, artifact.object_key, artifact.byte_length
         FROM artifact_reference JOIN artifact ON artifact_reference.artifact_id = artifact.id
         WHERE owner_kind = ?1 AND owner_id = ?2 AND role = ?3 ORDER BY ordinal",
    )?;
    let mut rows = statement.query(params![scope.owner_kind, scope.owner_id, scope.role])?;
    let mut references = Vec::new();
    while let Some(row) = rows.next()? {
        references.push(decode_reference(row)?);
    }
    Ok(references)
}

/// Register a workspace snapshot and return the ID to store in its capturing event.
///
/// Matching snapshots retain the first manifest and capture time. Commit the
/// row with the event in the caller's transaction.
pub(super) fn checkpoint_put(
    connection: &Connection,
    objects: &ObjectStore,
    manifest: &CheckpointRecord,
) -> Result<String> {
    let id = checkpoint_identity(manifest)?;
    if checkpoint_manifest(connection, &id)?.is_none() {
        let artifact = artifact_put(connection, objects, &serde_json::to_vec(manifest)?)?;
        connection.execute(
            "INSERT INTO checkpoint (id, manifest_artifact_id) VALUES (?1, ?2)
             ON CONFLICT(id) DO NOTHING",
            params![id, artifact.id],
        )?;
    }
    Ok(id)
}

/// Look up a checkpoint's manifest artifact without opening it.
pub(super) fn checkpoint_manifest(connection: &Connection, id: &str) -> Result<Option<String>> {
    Ok(connection
        .query_row(
            "SELECT manifest_artifact_id FROM checkpoint WHERE id = ?1",
            [id],
            |row| row.get(0),
        )
        .optional()?)
}

/// Open and verify the manifest when a checkpoint consumer needs it.
pub(super) fn checkpoint_get(
    connection: &Connection,
    objects: &ObjectStore,
    id: &str,
) -> Result<Option<CheckpointRecord>> {
    checkpoint_get_using(connection, id, |artifact| artifact.read(objects, None))
}

/// Validate a checkpoint through the caller's leased object reader.
pub(super) fn checkpoint_get_using(
    connection: &Connection,
    id: &str,
    read: impl FnOnce(&Artifact) -> Result<Vec<u8>>,
) -> Result<Option<CheckpointRecord>> {
    let Some(artifact_id) = checkpoint_manifest(connection, id)? else {
        return Ok(None);
    };
    let artifact = artifact_get(connection, &artifact_id)?
        .with_context(|| format!("checkpoint {id} is missing manifest artifact {artifact_id}"))?;
    let manifest = serde_json::from_slice(&read(&artifact)?)
        .with_context(|| format!("decode checkpoint {id} manifest"))?;
    ensure!(
        checkpoint_identity(&manifest)? == id,
        "checkpoint {id} does not match its manifest"
    );
    Ok(Some(manifest))
}

impl crate::storage::SqliteStore {
    pub(in crate::storage) fn save_event_checkpoint(
        &mut self,
        checkpoint: &CheckpointRecord,
    ) -> Result<String> {
        let transaction = self
            .connection
            .transaction_with_behavior(rusqlite::TransactionBehavior::Immediate)?;
        let checkpoint_id = checkpoint_put(&transaction, &self.objects, checkpoint)?;
        transaction.commit()?;
        Ok(checkpoint_id)
    }

    pub(in crate::storage) fn load_event_checkpoint(
        &self,
        id: &str,
    ) -> Result<Option<CheckpointRecord>> {
        self.read_snapshot(|| {
            let mut manifest = checkpoint_get(&self.connection, &self.objects, id)?;
            if let Some(manifest) = &mut manifest {
                manifest.id = id.to_owned();
            }
            Ok(manifest)
        })
    }
}

fn decode_artifact(row: &Row<'_>, start: usize) -> Result<Artifact> {
    let storage_kind = match row.get::<_, String>(start + 1)?.as_str() {
        "object" => StorageKind::Object,
        "git" => StorageKind::Git,
        kind => return Err(anyhow!("unknown artifact storage kind {kind}")),
    };
    Ok(Artifact {
        id: row.get(start)?,
        storage_kind,
        object_key: row.get(start + 2)?,
        byte_length: u64::try_from(row.get::<_, i64>(start + 3)?)?,
    })
}

fn decode_reference(row: &Row<'_>) -> Result<ArtifactReference> {
    let details = row.get::<_, Option<String>>(1)?;
    Ok(ArtifactReference {
        ordinal: u64::try_from(row.get::<_, i64>(0)?)?,
        artifact: decode_artifact(row, 2)?,
        details: details.as_deref().map(serde_json::from_str).transpose()?,
    })
}

/// Compute the canonical workspace snapshot key before its owning transaction is committed.
pub(in crate::storage) fn checkpoint_identity(manifest: &CheckpointRecord) -> Result<String> {
    let git_files = manifest.retained.as_ref().map(|retained| &retained.files);
    Ok(digest(&serde_json::to_vec(&(
        &manifest.workspace,
        &manifest.head,
        &manifest.tree,
        &manifest.file,
        git_files,
        &manifest.deleted,
        &manifest.checkout,
        &manifest.excluded,
    ))?))
}

#[cfg(test)]
mod tests;
