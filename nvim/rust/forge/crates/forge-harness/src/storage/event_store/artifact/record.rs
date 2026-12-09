use std::fmt;
use std::path::Path;

use anyhow::{Context, Result, ensure};
use rusqlite::{
    Connection, OptionalExtension, Row, ToSql, params,
    types::{FromSql, FromSqlError, FromSqlResult, ToSqlOutput, ValueRef},
};
use serde::{Deserialize, Serialize};
use serde_json::Value;

use super::{CheckpointRecord, ObjectStore, ReferenceScope, StorageKind, checkpoint_identity};

/// Identify the SQLite row holding artifact metadata.
#[derive(Clone, Copy, Debug, Deserialize, Eq, Hash, Ord, PartialEq, PartialOrd, Serialize)]
#[serde(try_from = "i64", into = "i64")]
pub(in crate::storage::event_store) struct ArtifactId(i64);

impl TryFrom<i64> for ArtifactId {
    type Error = FromSqlError;

    fn try_from(id: i64) -> Result<Self, Self::Error> {
        if id <= 0 {
            return Err(FromSqlError::OutOfRange(id));
        }
        Ok(Self(id))
    }
}

impl From<ArtifactId> for i64 {
    fn from(id: ArtifactId) -> Self {
        id.0
    }
}

impl fmt::Display for ArtifactId {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.0.fmt(formatter)
    }
}

impl ToSql for ArtifactId {
    fn to_sql(&self) -> rusqlite::Result<ToSqlOutput<'_>> {
        self.0.to_sql()
    }
}

impl FromSql for ArtifactId {
    fn column_result(value: ValueRef<'_>) -> FromSqlResult<Self> {
        Self::try_from(i64::column_result(value)?)
    }
}

/// Locate the retained bytes independently of any owning row.
#[derive(Debug, Eq, PartialEq)]
pub(in crate::storage::event_store) struct ArtifactContent {
    /// Reader that resolves the content key.
    pub(in crate::storage::event_store) storage_kind: StorageKind,
    /// Content address to verify on read.
    pub(in crate::storage::event_store) object_key: String,
    /// Number of retained bytes.
    pub(in crate::storage::event_store) byte_length: u64,
}

/// Identify one artifact row and its content address.
#[derive(Debug, Eq, PartialEq)]
pub(in crate::storage::event_store) struct Artifact {
    /// Row identity carried by the owning records.
    pub(in crate::storage::event_store) id: ArtifactId,
    /// Location and byte length of the retained content.
    pub(in crate::storage::event_store) content: ArtifactContent,
}

impl Artifact {
    /// Load and verify the retained bytes, using the supplied repository for Git blobs.
    pub(in crate::storage::event_store) fn read(
        &self,
        objects: &ObjectStore,
        git_repository: Option<&Path>,
    ) -> Result<Vec<u8>> {
        let bytes = match self.content.storage_kind {
            StorageKind::Object => objects.get(&self.content.object_key)?,
            StorageKind::Git => {
                let repository =
                    git_repository.context("Git artifact requires its retained repository")?;
                let file = forge_git::checkpoint::BaseFile {
                    object_id: self.content.object_key.clone(),
                    mode: 0o100644,
                    checkout: Default::default(),
                };
                forge_git::checkpoint::read_blob(repository, &file)?
            }
        };
        ensure!(
            u64::try_from(bytes.len())? == self.content.byte_length,
            "artifact {} length differs from stored metadata",
            self.id
        );
        Ok(bytes)
    }
}

/// Resolve an ordered reference to metadata and its retained artifact.
#[derive(Debug, Eq, PartialEq)]
pub(in crate::storage::event_store) struct ArtifactReference {
    /// Position among references of the same owner and role.
    pub(in crate::storage::event_store) ordinal: u64,
    /// Referenced artifact row and content address.
    pub(in crate::storage::event_store) artifact: Artifact,
    /// Reference-specific facts.
    pub(in crate::storage::event_store) details: Option<Value>,
}

/// Store content and allocate an artifact for a direct owner in its transaction.
pub(in crate::storage::event_store) fn artifact_put(
    connection: &Connection,
    objects: &ObjectStore,
    bytes: &[u8],
) -> Result<Artifact> {
    artifact_replace(connection, objects, None, bytes)
}

/// Reuse an unchanged direct owner reference or allocate its replacement.
///
/// Commit the returned artifact ID to the owner in the same transaction.
pub(in crate::storage::event_store) fn artifact_replace(
    connection: &Connection,
    objects: &ObjectStore,
    previous: Option<ArtifactId>,
    bytes: &[u8],
) -> Result<Artifact> {
    ensure!(
        !connection.is_autocommit(),
        "artifact writes require an owner transaction"
    );
    let content = store_content(objects, bytes)?;
    if let Some(id) = previous {
        let artifact = artifact_get(connection, id)?
            .with_context(|| format!("owner is missing artifact {id}"))?;
        if artifact.content == content {
            return Ok(artifact);
        }
    }
    artifact_insert(connection, content)
}

/// Resolve a row without reading its content.
pub(in crate::storage::event_store) fn artifact_get(
    connection: &Connection,
    id: ArtifactId,
) -> Result<Option<Artifact>> {
    let mut statement = connection.prepare_cached(
        "SELECT id, storage_kind, object_key, byte_length FROM artifact WHERE id = ?1",
    )?;
    let mut rows = statement.query([id])?;
    rows.next()?.map(|row| decode_artifact(row, 0)).transpose()
}

/// Store bytes and write a reference at the owner's immutable role and ordinal.
pub(in crate::storage::event_store) fn reference_put(
    connection: &Connection,
    objects: &ObjectStore,
    scope: ReferenceScope<'_>,
    ordinal: u64,
    details: Option<&Value>,
    bytes: &[u8],
) -> Result<Artifact> {
    ensure!(
        !connection.is_autocommit(),
        "artifact writes require an owner transaction"
    );
    reference_record(
        connection,
        scope,
        ordinal,
        details,
        store_content(objects, bytes)?,
    )
}

/// Register already retained bytes for one owner and reuse an exact retry.
pub(in crate::storage::event_store) fn reference_record(
    connection: &Connection,
    scope: ReferenceScope<'_>,
    ordinal: u64,
    details: Option<&Value>,
    content: ArtifactContent,
) -> Result<Artifact> {
    ensure!(
        !connection.is_autocommit(),
        "artifact writes require an owner transaction"
    );
    let ordinal = i64::try_from(ordinal)?;
    let serialized_details = details.map(serde_json::to_string).transpose()?;
    let mut statement = connection.prepare_cached(
        "SELECT reference.ordinal, reference.details, artifact.id, artifact.storage_kind,
                artifact.object_key, artifact.byte_length
           FROM artifact_reference AS reference JOIN artifact ON artifact.id = reference.artifact_id
          WHERE reference.owner_kind = ?1 AND reference.owner_id = ?2
            AND reference.role = ?3 AND reference.ordinal = ?4",
    )?;
    let mut rows = statement.query(params![
        scope.owner_kind,
        scope.owner_id,
        scope.role,
        ordinal
    ])?;
    if let Some(row) = rows.next()? {
        let existing = decode_reference(row)?;
        ensure!(
            existing.artifact.content == content && existing.details.as_ref() == details,
            "artifact reference for {} {} role {} at ordinal {ordinal} conflicts",
            scope.owner_kind,
            scope.owner_id,
            scope.role
        );
        return Ok(existing.artifact);
    }
    reference_insert(
        connection,
        scope,
        ordinal,
        serialized_details.as_deref(),
        content,
    )
}

/// Write content metadata and its new reference at the addressed owner and ordinal.
///
/// The caller owns the transaction and has established that this reference is new.
/// A duplicate ordinal fails and the caller rolls back the transaction.
pub(in crate::storage::event_store) fn reference_insert(
    connection: &Connection,
    scope: ReferenceScope<'_>,
    ordinal: i64,
    details: Option<&str>,
    content: ArtifactContent,
) -> Result<Artifact> {
    ensure!(
        !connection.is_autocommit(),
        "artifact writes require an owner transaction"
    );
    let artifact = artifact_insert(connection, content)?;
    connection.execute(
        "INSERT INTO artifact_reference (owner_kind, owner_id, role, ordinal, artifact_id, details)
         VALUES (?1, ?2, ?3, ?4, ?5, ?6)",
        params![
            scope.owner_kind,
            scope.owner_id,
            scope.role,
            ordinal,
            artifact.id,
            details
        ],
    )?;
    Ok(artifact)
}

/// List references in ordinal order using SQLite metadata.
pub(in crate::storage::event_store) fn reference_list(
    connection: &Connection,
    scope: ReferenceScope<'_>,
) -> Result<Vec<ArtifactReference>> {
    let mut statement = connection.prepare_cached(
        "SELECT reference.ordinal, reference.details, artifact.id, artifact.storage_kind,
                artifact.object_key, artifact.byte_length
           FROM artifact_reference AS reference JOIN artifact ON artifact.id = reference.artifact_id
          WHERE reference.owner_kind = ?1 AND reference.owner_id = ?2 AND reference.role = ?3
          ORDER BY reference.ordinal",
    )?;
    let mut rows = statement.query(params![scope.owner_kind, scope.owner_id, scope.role])?;
    let mut references = Vec::new();
    while let Some(row) = rows.next()? {
        references.push(decode_reference(row)?);
    }
    Ok(references)
}

/// Persist a checkpoint manifest with its digest-addressed owner row.
pub(in crate::storage::event_store) fn checkpoint_put(
    connection: &Connection,
    objects: &ObjectStore,
    manifest: &CheckpointRecord,
) -> Result<String> {
    ensure!(
        !connection.is_autocommit(),
        "checkpoint writes require an owner transaction"
    );
    let id = checkpoint_identity(manifest)?;
    let artifact = artifact_put(connection, objects, &serde_json::to_vec(manifest)?)?;
    let inserted = connection.execute(
        "INSERT INTO checkpoint (id, manifest_artifact_id) VALUES (?1, ?2)
         ON CONFLICT(id) DO NOTHING",
        params![id, artifact.id],
    )?;
    if inserted == 0 {
        // A prior capture of the same workspace state still owns its original manifest.
        connection.execute("DELETE FROM artifact WHERE id = ?1", [artifact.id])?;
    }
    Ok(id)
}

/// Locate the typed manifest artifact through the checkpoint's content-derived key.
pub(in crate::storage::event_store) fn checkpoint_manifest(
    connection: &Connection,
    id: &str,
) -> Result<Option<ArtifactId>> {
    Ok(connection
        .query_row(
            "SELECT manifest_artifact_id FROM checkpoint WHERE id = ?1",
            [id],
            |row| row.get(0),
        )
        .optional()?)
}

/// Load and verify the stored checkpoint manifest.
pub(in crate::storage::event_store) fn checkpoint_get(
    connection: &Connection,
    objects: &ObjectStore,
    id: &str,
) -> Result<Option<CheckpointRecord>> {
    checkpoint_get_using(connection, id, |artifact| artifact.read(objects, None))
}

/// Decode and verify a manifest using the caller's existing object-store lease.
pub(in crate::storage::event_store) fn checkpoint_get_using(
    connection: &Connection,
    id: &str,
    read: impl FnOnce(&Artifact) -> Result<Vec<u8>>,
) -> Result<Option<CheckpointRecord>> {
    let Some(artifact_id) = checkpoint_manifest(connection, id)? else {
        return Ok(None);
    };
    let artifact = artifact_get(connection, artifact_id)?
        .with_context(|| format!("checkpoint {id} is missing manifest artifact {artifact_id}"))?;
    let manifest = serde_json::from_slice(&read(&artifact)?)
        .with_context(|| format!("decode checkpoint {id} manifest"))?;
    ensure!(
        checkpoint_identity(&manifest)? == id,
        "checkpoint {id} does not match its manifest"
    );
    Ok(Some(manifest))
}

fn store_content(objects: &ObjectStore, bytes: &[u8]) -> Result<ArtifactContent> {
    Ok(ArtifactContent {
        storage_kind: StorageKind::Object,
        object_key: objects.put(bytes)?,
        byte_length: u64::try_from(bytes.len())?,
    })
}

fn artifact_insert(connection: &Connection, content: ArtifactContent) -> Result<Artifact> {
    let id = connection.query_row(
        "INSERT INTO artifact (storage_kind, object_key, byte_length)
         VALUES (?1, ?2, ?3) RETURNING id",
        params![
            content.storage_kind.code(),
            content.object_key,
            i64::try_from(content.byte_length)?
        ],
        |row| row.get(0),
    )?;
    Ok(Artifact { id, content })
}

fn decode_artifact(row: &Row<'_>, start: usize) -> Result<Artifact> {
    let storage_kind = StorageKind::decode(row.get_ref(start + 1)?.as_str()?)?;
    Ok(Artifact {
        id: row.get(start)?,
        content: ArtifactContent {
            storage_kind,
            object_key: row.get(start + 2)?,
            byte_length: u64::try_from(row.get::<_, i64>(start + 3)?)?,
        },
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn retries_reuse_owner_rows_while_separate_owners_share_bytes() -> Result<()> {
        let mut connection = database()?;
        let directory = tempfile::tempdir()?;
        let objects = ObjectStore::open(directory.path())?;
        let transaction = connection.transaction()?;
        let scope = ReferenceScope {
            owner_kind: "check",
            owner_id: "first-check",
            role: "stdout",
        };
        let other = ReferenceScope {
            owner_id: "second-check",
            ..scope
        };
        let first = reference_put(&transaction, &objects, scope, 0, None, b"shared log")?;
        assert_eq!(
            first,
            reference_put(&transaction, &objects, scope, 0, None, b"shared log")?
        );
        assert!(reference_put(&transaction, &objects, scope, 0, None, b"changed log").is_err());
        let second = reference_put(&transaction, &objects, other, 0, None, b"shared log")?;
        assert_ne!(first.id, second.id);
        assert_eq!(first.content, second.content);
        let count: i64 =
            transaction.query_row("SELECT COUNT(*) FROM artifact", [], |row| row.get(0))?;
        assert_eq!(count, 2);
        transaction.commit()?;
        let references = reference_list(&connection, other)?;
        assert_eq!(references[0].artifact, second);
        assert_eq!(references[0].artifact.read(&objects, None)?, b"shared log");
        Ok(())
    }

    #[test]
    fn rolling_back_owner_write_drops_the_artifact_row() -> Result<()> {
        let mut connection = database()?;
        let directory = tempfile::tempdir()?;
        let objects = ObjectStore::open(directory.path())?;
        let scope = ReferenceScope {
            owner_kind: "check",
            owner_id: "check",
            role: "stdout",
        };
        assert!(artifact_put(&connection, &objects, b"missing owner transaction").is_err());
        let transaction = connection.transaction()?;
        let retained = reference_put(&transaction, &objects, scope, 0, None, b"orphan")?;
        transaction.rollback()?;
        assert!(reference_list(&connection, scope)?.is_empty());
        assert!(artifact_get(&connection, retained.id)?.is_none());
        assert_eq!(retained.read(&objects, None)?, b"orphan");
        Ok(())
    }

    #[test]
    fn direct_owner_reuses_the_same_content_and_allocates_for_changes() -> Result<()> {
        let mut connection = database()?;
        let directory = tempfile::tempdir()?;
        let objects = ObjectStore::open(directory.path())?;
        let transaction = connection.transaction()?;
        let first = artifact_put(&transaction, &objects, b"first")?;
        assert_eq!(
            artifact_replace(&transaction, &objects, Some(first.id), b"first")?,
            first
        );
        let second = artifact_replace(&transaction, &objects, Some(first.id), b"second")?;
        assert_ne!(first.id, second.id);
        assert_eq!(artifact_get(&transaction, first.id)?, Some(first));
        assert_eq!(artifact_get(&transaction, second.id)?, Some(second));
        Ok(())
    }

    fn database() -> Result<Connection> {
        let connection = Connection::open_in_memory()?;
        connection.pragma_update(None, "foreign_keys", "ON")?;
        connection.execute_batch(include_str!("../schema_v111.sql"))?;
        Ok(connection)
    }
}
