//! Retain the durable identity and requested tier of an admitted turn.

use crate::storage::PromptId;
use forge_provider_api::ServiceTier;

/// Identify the original submitted input without retaining its prepared payload.
#[derive(Default)]
pub(super) struct AdmittedTurnInput {
    pub(super) authored_prompt_id: Option<PromptId>,
    pub(super) input_id: Option<String>,
    pub(super) requested_service_tier: Option<ServiceTier>,
}
