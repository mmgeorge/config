//! Coordinate native sends and cancelled callbacks with the session.

use crate::ProviderError;
use async_trait::async_trait;

/// Check the live invocation before a provider sends input or accepts a callback.
#[async_trait]
pub trait TurnControl: Send + Sync {
    /// Wait for the session to admit this send and reject a stale or cancelled turn.
    async fn before_send(&self, scope: &crate::InvocationScope) -> Result<(), ProviderError>;

    /// Check cancellation without waiting, rejecting a different invocation.
    fn is_cancelled(&self, scope: &crate::InvocationScope) -> Result<bool, ProviderError>;
}
