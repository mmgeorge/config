use crate::Result;

use forge_checkpoint::{CheckpointRecord, ObjectStore};

pub mod record;

pub use record::checkpoint_get;
pub(crate) use record::checkpoint_get_using;
pub use record::checkpoint_put;

/// Select the reader for retained bytes.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum StorageKind {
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
    pub(crate) fn decode(code: &str) -> Result<Self> {
        match code {
            "object" => Ok(Self::Object),
            "git" => Ok(Self::Git),
            _ => crate::bail!("unknown artifact storage kind {code}"),
        }
    }
}

/// Scope ordered references to one owner and one use.
#[derive(Clone, Copy)]
pub(crate) struct ReferenceScope<'a> {
    /// Kind of record that retains the artifact.
    pub(crate) owner_kind: &'a str,
    /// Identity of the retaining record.
    pub(crate) owner_id: &'a str,
    /// Use of the reference within the owner.
    pub(crate) role: &'a str,
}

/// Compute the canonical workspace snapshot key before its owning transaction is committed.
pub fn checkpoint_identity(manifest: &CheckpointRecord) -> Result<String> {
    let git_files = manifest.retained.as_ref().map(|retained| &retained.files);
    Ok(forge_plan::digest_serialized(&(
        &manifest.workspace,
        &manifest.head,
        &manifest.tree,
        &manifest.file,
        git_files,
        &manifest.deleted,
        &manifest.checkout,
        &manifest.excluded,
    ))?)
}

#[cfg(test)]
mod tests;
