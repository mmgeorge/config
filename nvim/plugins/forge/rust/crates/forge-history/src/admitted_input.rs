//! Retain the durable identity and requested tier of an admitted turn.

use forge_exchange::input::PromptId;
use forge_provider_api::ServiceTier;

/// Identify the original submitted input without retaining its prepared payload.
#[derive(Default)]
pub struct AdmittedTurnInput {
    pub authored_prompt_id: Option<PromptId>,
    pub input_id: Option<String>,
    pub requested_service_tier: Option<ServiceTier>,
}
