use anyhow::Result;

use forge_checkpoint::{CheckpointRecord, ObjectStore, digest};

pub mod record;

pub use record::{checkpoint_get, checkpoint_get_using, checkpoint_put};

/// Select the reader for retained bytes.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum StorageKind {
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
    pub fn decode(code: &str) -> Result<Self> {
        match code {
            "object" => Ok(Self::Object),
            "git" => Ok(Self::Git),
            _ => anyhow::bail!("unknown artifact storage kind {code}"),
        }
    }
}

/// Scope ordered references to one owner and one use.
#[derive(Clone, Copy)]
pub struct ReferenceScope<'a> {
    /// Kind of record that retains the artifact.
    pub owner_kind: &'a str,
    /// Identity of the retaining record.
    pub owner_id: &'a str,
    /// Use of the reference within the owner.
    pub role: &'a str,
}

/// Compute the canonical workspace snapshot key before its owning transaction is committed.
pub fn checkpoint_identity(manifest: &CheckpointRecord) -> Result<String> {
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
