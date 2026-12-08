use anyhow::Result;

use crate::{checkpoint::CheckpointRecord, plan::digest, storage::objects::ObjectStore};

pub(super) mod record;

pub(super) use record::{
    checkpoint_get, checkpoint_get_using, checkpoint_manifest, checkpoint_put,
};

/// Select the reader for retained bytes.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum StorageKind {
    /// Forge's SHA-256 object store.
    Object,
    /// A Git blob in a retained object repository.
    Git,
}

impl StorageKind {
    /// Encode the reader as its persisted text tag.
    fn code(self) -> &'static str {
        match self {
            Self::Object => "object",
            Self::Git => "git",
        }
    }

    /// Decode the reader selected at artifact registration.
    pub(super) fn decode(code: &str) -> Result<Self> {
        match code {
            "object" => Ok(Self::Object),
            "git" => Ok(Self::Git),
            _ => anyhow::bail!("unknown artifact storage kind {code}"),
        }
    }
}

/// Scope ordered references to one owner and one use.
#[derive(Clone, Copy)]
pub(super) struct ReferenceScope<'a> {
    /// Kind of record that retains the artifact.
    pub(super) owner_kind: &'a str,
    /// Identity of the retaining record.
    pub(super) owner_id: &'a str,
    /// Use of the reference within the owner.
    pub(super) role: &'a str,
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
