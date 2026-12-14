//! Encode the native history and attempted input identity used for recovery.

use super::session::CodexBinding;
use crate::error::failure;
use forge_provider_api::ProviderError;
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};

/// Name the native history and exact input attempt for the live callback.
pub(super) fn delivery_token(
    session: &CodexBinding,
    submission: &forge_provider_api::SubmissionId,
    attempt: &forge_provider_api::DeliveryAttemptId,
    operation: ProviderOperation,
) -> Result<forge_provider_api::RecoveryToken, ProviderError> {
    let thread = session.history_id();
    let bytes = serde_json::to_vec(&[
        "codex-input-v2",
        thread.as_str(),
        submission.as_str(),
        attempt.as_str(),
    ])
    .map_err(|source| failure(operation, ProviderFailureKind::Protocol).with_source(source))?;
    forge_provider_api::RecoveryToken::new(bytes)
        .map_err(|source| failure(operation, ProviderFailureKind::Protocol).with_source(source))
}
