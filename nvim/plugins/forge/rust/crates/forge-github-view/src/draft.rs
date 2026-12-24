//! Shared storage envelope for issue and review documents.

/// Preserve every persisted PR field when either document saves a draft.
pub type DraftFields = forge_github::draft::DraftFields<crate::review::ReviewFields>;
